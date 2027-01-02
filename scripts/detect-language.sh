#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# detect-language.sh — figure out a project's language from evidence, then
# select the Scaffoldia archetype and language overlay that fit it.
#
#   scripts/detect-language.sh --dir DIR [--intent LANGUAGE]
#                              [--allow-overlay-only]
#
# Evidence, strongest first: language manifests (Project.toml, Cargo.toml,
# *.ipkg, lakefile.*, _CoqProject, mix.exs, gleam.toml, build.zig, ...),
# then source-file extensions (counted, .git and vendor trees excluded).
# Proof languages (Idris 2, Agda, Lean, Coq, ATS2) select the
# proof-project archetype, whose ruleset requires a proof checker
# (config/archetype-rulesets.json).
#
# Fail closed (exit 10, JSON reason on stdout, nothing written):
#   - empty directory with no --intent: a future language cannot be
#     inferred; declare intent instead of guessing;
#   - ambiguous: manifests for two languages, or extension evidence with
#     no clear winner;
#   - unknown: no manifest and no recognised source files;
#   - intent conflict: --intent contradicts manifest evidence;
#   - no archetype: language recognised but the spine has no archetype
#     for it (override with --allow-overlay-only to get the overlay only).
#
# Success (exit 0): one JSON object: status detected|declared, language,
# archetype, overlay, evidence[], scores{}.
set -uo pipefail

usage() { echo "usage: detect-language.sh --dir DIR [--intent LANGUAGE] [--allow-overlay-only]" >&2; exit 2; }
DIR="" INTENT="" OVERLAY_ONLY=0
while [ $# -gt 0 ]; do
    case "$1" in
        --allow-overlay-only) OVERLAY_ONLY=1; shift ;;
        --dir) [ $# -ge 2 ] || usage; DIR="$2"; shift 2 ;;
        --intent) [ $# -ge 2 ] || usage; INTENT="$2"; shift 2 ;;
        *) usage ;;
    esac
done
[ -n "$DIR" ] && [ -d "$DIR" ] || usage

refuse() { # REASON DETAIL
    jq -cn --arg r "$1" --arg d "$2" \
        '{status:"refused", reason:$r, detail:$d}'
    exit 10
}

# language -> archetype (spine archetypes; empty = overlay only)
archetype_for() {
    case "$1" in
        julia) echo "julia-library" ;;
        rust) echo "rust-cli" ;;
        docs) echo "docs" ;;
        idris2|agda|lean|coq|ats2) echo "proof-project" ;;
        *) echo "" ;;
    esac
}
known_language() {
    case "$1" in
        julia|rust|docs|idris2|agda|lean|coq|ats2|elixir|gleam|zig|haskell|ocaml|erlang) return 0 ;;
        *) return 1 ;;
    esac
}

declare -A score=() manifest=()
evidence=()
add() { # LANGUAGE POINTS EVIDENCE IS_MANIFEST
    score["$1"]=$(( ${score["$1"]:-0} + $2 ))
    [ "$4" = 1 ] && manifest["$1"]=1
    evidence+=("$3")
}

# --- manifests (root and one level down; deeper is somebody else's project)
while IFS= read -r f; do
    base="$(basename "$f")"
    case "$base" in
        Project.toml|JuliaProject.toml) add julia 100 "manifest:$f" 1 ;;
        Cargo.toml) add rust 100 "manifest:$f" 1 ;;
        *.ipkg|pack.toml) add idris2 100 "manifest:$f" 1 ;;
        *.agda-lib) add agda 100 "manifest:$f" 1 ;;
        lakefile.lean|lakefile.toml|lean-toolchain) add lean 100 "manifest:$f" 1 ;;
        _CoqProject) add coq 100 "manifest:$f" 1 ;;
        mix.exs) add elixir 100 "manifest:$f" 1 ;;
        gleam.toml) add gleam 100 "manifest:$f" 1 ;;
        build.zig|build.zig.zon) add zig 100 "manifest:$f" 1 ;;
        *.cabal|stack.yaml) add haskell 100 "manifest:$f" 1 ;;
        dune-project) add ocaml 100 "manifest:$f" 1 ;;
        rebar.config) add erlang 100 "manifest:$f" 1 ;;
    esac
done < <(cd "$DIR" && find . -maxdepth 2 \
    \( -path './.git' -o -path './vendor' -o -path './node_modules' \) -prune \
    -o -type f -print | sed 's|^\./||' | sort)

# --- extensions
declare -A extcount=()
total_files=0
while IFS= read -r f; do
    total_files=$((total_files + 1))
    case "$f" in
        *.jl) lang=julia ;; *.rs) lang=rust ;;
        *.idr|*.lidr) lang=idris2 ;; *.agda|*.lagda) lang=agda ;;
        *.lean) lang=lean ;; *.v) lang=coq ;;
        *.dats|*.sats|*.hats) lang=ats2 ;;
        *.ex|*.exs) lang=elixir ;; *.gleam) lang=gleam ;;
        *.zig) lang=zig ;; *.hs) lang=haskell ;;
        *.ml|*.mli) lang=ocaml ;; *.erl|*.hrl) lang=erlang ;;
        *.adoc|*.md|*.rst|*.tex) lang=docs ;;
        *) continue ;;
    esac
    extcount["$lang"]=$(( ${extcount["$lang"]:-0} + 1 ))
done < <(cd "$DIR" && find . \
    \( -path './.git' -o -path './vendor' -o -path './node_modules' \
       -o -path './_build' -o -path './target' \) -prune \
    -o -type f -print | sed 's|^\./||' | sort)

for lang in "${!extcount[@]}"; do
    n=${extcount[$lang]}; pts=$n; [ "$pts" -gt 40 ] && pts=40
    # Docs evidence never outvotes code: cap it low.
    [ "$lang" = docs ] && { pts=$n; [ "$pts" -gt 10 ] && pts=10; }
    add "$lang" "$pts" "extensions:$lang=$n" 0
done

scores_json() {
    local out='{}' lang
    for lang in "${!score[@]}"; do
        out="$(jq -cn --argjson o "$out" --arg k "$lang" \
            --argjson v "${score[$lang]}" '$o + {($k): $v}')"
    done
    echo "$out"
}
evidence_json() { printf '%s\n' "${evidence[@]:-}" | jq -R . | jq -sc 'map(select(length>0))'; }

emit() { # STATUS LANGUAGE
    local arch; arch="$(archetype_for "$2")"
    if [ -z "$arch" ] && [ "$OVERLAY_ONLY" = 0 ]; then
        refuse "no-archetype" "language $2 recognised but the spine has no archetype for it yet; re-run with --allow-overlay-only for the language overlay alone"
    fi
    jq -cn --arg st "$1" --arg lang "$2" --arg arch "$arch" \
        --argjson ev "$(evidence_json)" --argjson sc "$(scores_json)" \
        '{status:$st, language:$lang,
          archetype:(if $arch=="" then null else $arch end),
          overlay:$lang, evidence:$ev, scores:$sc}'
    exit 0
}

# --- declared intent
if [ -n "$INTENT" ]; then
    known_language "$INTENT" || refuse "unknown-intent" "intent language '$INTENT' is not a recognised language/overlay"
    for lang in "${!manifest[@]}"; do
        [ "$lang" = "$INTENT" ] || refuse "intent-conflict" "declared intent $INTENT contradicts manifest evidence for $lang"
    done
    evidence+=("declared-intent:$INTENT")
    emit declared "$INTENT"
fi

# --- empty / no evidence
if [ "$total_files" = 0 ]; then
    refuse "empty-no-intent" "directory is empty: a future language cannot be inferred; declare it with --intent LANGUAGE"
fi
[ "${#score[@]}" -gt 0 ] || refuse "unknown" "no language manifest and no recognised source files"

# --- ambiguity: two manifest languages
if [ "${#manifest[@]}" -gt 1 ]; then
    refuse "ambiguous" "manifests for multiple languages: ${!manifest[*]}; declare the primary with --intent"
fi

# --- winner must be clear
best="" best_score=0 second=0
for lang in "${!score[@]}"; do
    s=${score[$lang]}
    if [ "$s" -gt "$best_score" ]; then
        second=$best_score; best_score=$s; best=$lang
    elif [ "$s" -gt "$second" ]; then
        second=$s
    fi
done
# A manifest (100) always beats extension-only evidence (<=40). Without a
# manifest, require the winner to lead the runner-up by at least half again.
if [ "${#manifest[@]}" = 0 ] && [ "$second" -gt 0 ] \
   && [ $(( best_score * 2 )) -lt $(( second * 3 )) ]; then
    refuse "ambiguous" "extension evidence has no clear winner (best $best=$best_score, runner-up=$second); declare the primary with --intent"
fi
emit detected "$best"

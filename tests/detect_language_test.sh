#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
# detect_language_test.sh — manifest/extension detection, declared intent
# for empty projects, ambiguity and conflict fail closed. bash + jq only.
set -uo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
work="$(mktemp -d)"; trap 'rm -rf -- "$work"' EXIT
pass=0; failed=0
ok()  { pass=$((pass + 1)); echo "  PASS: $*"; }
bad() { failed=$((failed + 1)); echo "  FAIL: $*" >&2; }
detect() { bash "$root/scripts/detect-language.sh" "$@" 2>/dev/null; }

mkdir -p "$work/julia/src"; echo 'name="X"' > "$work/julia/Project.toml"
echo 'module X end' > "$work/julia/src/X.jl"
out="$(detect --dir "$work/julia")"; rc=$?
[ $rc = 0 ] && [ "$(echo "$out" | jq -r .archetype)" = julia-library ] \
    && ok "julia manifest -> julia-library" || bad "julia: rc=$rc $out"

mkdir -p "$work/rust/src"; echo '[package]' > "$work/rust/Cargo.toml"
touch "$work/rust/src/main.rs"
out="$(detect --dir "$work/rust")"; rc=$?
[ $rc = 0 ] && [ "$(echo "$out" | jq -r .archetype)" = rust-cli ] \
    && ok "rust manifest -> rust-cli" || bad "rust: rc=$rc $out"

mkdir -p "$work/proof"; echo 'package x' > "$work/proof/x.ipkg"
touch "$work/proof/Main.idr"
out="$(detect --dir "$work/proof")"; rc=$?
[ $rc = 0 ] && [ "$(echo "$out" | jq -r .archetype)" = proof-project ] \
    && [ "$(echo "$out" | jq -r .language)" = idris2 ] \
    && ok "idris2 manifest -> proof-project" || bad "proof: rc=$rc $out"

mkdir -p "$work/extonly"; touch "$work/extonly/a.jl" "$work/extonly/b.jl" "$work/extonly/c.jl"
out="$(detect --dir "$work/extonly")"; rc=$?
[ $rc = 0 ] && [ "$(echo "$out" | jq -r .language)" = julia ] \
    && ok "extensions only -> julia" || bad "extonly: rc=$rc $out"

mkdir -p "$work/empty"
out="$(detect --dir "$work/empty")"; rc=$?
[ $rc = 10 ] && [ "$(echo "$out" | jq -r .reason)" = empty-no-intent ] \
    && ok "empty without intent refused" || bad "empty: rc=$rc $out"

out="$(detect --dir "$work/empty" --intent lean)"; rc=$?
[ $rc = 0 ] && [ "$(echo "$out" | jq -r .status)" = declared ] \
    && [ "$(echo "$out" | jq -r .archetype)" = proof-project ] \
    && ok "empty with intent lean -> declared proof-project" || bad "intent: rc=$rc $out"

mkdir -p "$work/ambig"; echo x > "$work/ambig/Project.toml"; echo x > "$work/ambig/Cargo.toml"
out="$(detect --dir "$work/ambig")"; rc=$?
[ $rc = 10 ] && [ "$(echo "$out" | jq -r .reason)" = ambiguous ] \
    && ok "two manifests ambiguous, refused" || bad "ambig: rc=$rc $out"

out="$(detect --dir "$work/julia" --intent rust)"; rc=$?
[ $rc = 10 ] && [ "$(echo "$out" | jq -r .reason)" = intent-conflict ] \
    && ok "intent contradicting manifest refused" || bad "conflict: rc=$rc $out"

mkdir -p "$work/elixir"; echo x > "$work/elixir/mix.exs"
out="$(detect --dir "$work/elixir")"; rc=$?
[ $rc = 10 ] && [ "$(echo "$out" | jq -r .reason)" = no-archetype ] \
    && ok "recognised language, no archetype, refused" || bad "elixir: rc=$rc $out"
out="$(detect --dir "$work/elixir" --allow-overlay-only)"; rc=$?
[ $rc = 0 ] && [ "$(echo "$out" | jq -r .overlay)" = elixir ] \
    && [ "$(echo "$out" | jq -r .archetype)" = null ] \
    && ok "overlay-only explicit" || bad "overlay: rc=$rc $out"

mkdir -p "$work/docs"; touch "$work/docs/a.adoc" "$work/docs/b.adoc"
out="$(detect --dir "$work/docs")"; rc=$?
[ $rc = 0 ] && [ "$(echo "$out" | jq -r .archetype)" = docs ] \
    && ok "docs only -> docs archetype" || bad "docs: rc=$rc $out"

mkdir -p "$work/unknown"; echo hi > "$work/unknown/file.xyz"
out="$(detect --dir "$work/unknown")"; rc=$?
[ $rc = 10 ] && [ "$(echo "$out" | jq -r .reason)" = unknown ] \
    && ok "unknown refused" || bad "unknown: rc=$rc $out"

echo "detect_language_test: $pass passed, $failed failed"
[ "$failed" = 0 ]

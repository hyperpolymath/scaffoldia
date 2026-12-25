#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# mint-planner.sh — the Tier 1 planner that computes a mint plan by running the
# spine's own mint (ADR-0002, ADR-0003).
#
#   mint-planner.sh plan --inputs D --out F --out-blobs D
#
# D holds two inputs:
#   request.deed   a deed with (provenance :template-repo :template-commit) and
#                  (mint-answers …): the clauses the spine writes into every repo
#                  it mints. A minted repo's own <repo>_chora.deed is therefore a
#                  valid request, and there is no Scaffoldia-specific format.
#   spine          a git checkout (or a symlink to one) holding :template-commit
#
# It mints nothing itself. scripts/replay-mint.sh and scripts/deed-field.sh are
# read from the PINNED spine commit; the replay runs the spine's repo-init in a
# scratch directory (overlay, prune, lock merge, placeholders, deed clauses).
# The planner then describes the tree that came out as a plan v0.1
# (verification/conformance/README.adoc), which the kernel checks and applies.
# It writes only F and the blob directory.
#
# Exit 0: planned. Exit 10: refused, with {"detail":…,"refused":CODE} on standard
# output. Exit 2: usage. Exit 1: the mint itself failed (its log on stderr).
set -euo pipefail
export LC_ALL=C
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
unset GIT_DIR GIT_WORK_TREE GIT_COMMON_DIR GIT_INDEX_FILE GIT_OBJECT_DIRECTORY \
      GIT_ALTERNATE_OBJECT_DIRECTORIES GIT_PREFIX GIT_NAMESPACE

usage() { echo "usage: mint-planner.sh plan --inputs D --out F --out-blobs D" >&2; exit 2; }
refuse() {
    jq -cnS --arg c "$1" --arg d "$2" '{refused: $c, detail: $d}'
    echo "mint-planner: refused ($1): $2" >&2
    exit 10
}

[ "${1:-}" = plan ] || usage
shift
INPUTS="" OUT="" BLOBS=""
while [ $# -gt 0 ]; do
    [ $# -ge 2 ] || usage
    case "$1" in
        --inputs) INPUTS="$2" ;;
        --out) OUT="$2" ;;
        --out-blobs) BLOBS="$2" ;;
        *) usage ;;
    esac
    shift 2
done
{ [ -n "$INPUTS" ] && [ -n "$OUT" ] && [ -n "$BLOBS" ]; } || usage
command -v jq >/dev/null 2>&1 || { echo "mint-planner: jq is required" >&2; exit 1; }

REQUEST="$INPUTS/request.deed"
[ -f "$REQUEST" ] || refuse MALFORMED "no request.deed in the inputs"
SPINE="$(cd "$INPUTS/spine" 2>/dev/null && pwd -P)" || refuse PIN_INVALID "no spine checkout in the inputs"
git -C "$SPINE" rev-parse --git-dir >/dev/null 2>&1 || refuse PIN_INVALID "the spine is not a git repository"

WORK="$(mktemp -d)"
trap 'rm -rf -- "$WORK"' EXIT

# The pin is read before any spine script is trusted, so it cannot come from the
# spine's own reader. A bootstrap reader finds it; the pinned reader must agree.
PIN="$(sed -e 's/^[[:space:]]*;.*//' "$REQUEST" | grep -oE ':template-commit[[:space:]]+"[^"]*"' | sed -E 's/.*"([^"]*)"/\1/' || true)"
[[ "$PIN" =~ ^[0-9a-f]{40}$ ]] || refuse PIN_INVALID "(provenance :template-commit) must be one full 40-hex commit, got '${PIN}'"
git -C "$SPINE" cat-file -e "${PIN}^{commit}" 2>/dev/null || refuse PIN_INVALID "the spine checkout does not contain commit $PIN"

for s in replay-mint.sh deed-field.sh; do
    git -C "$SPINE" show "${PIN}:scripts/$s" > "$WORK/$s" 2>/dev/null \
        || refuse PIN_INVALID "the spine at $PIN has no scripts/$s, so it cannot be minted by this planner"
done
field() { bash "$WORK/deed-field.sh" "$REQUEST" "$1" "$2" 2>/dev/null || true; }
bash "$WORK/deed-field.sh" --strict "$REQUEST" >&2 || refuse MALFORMED "request.deed is not one balanced deed form"
[ "$(field provenance template-commit)" = "$PIN" ] || refuse MALFORMED "request.deed does not record :template-commit in (provenance …)"
bash "$WORK/deed-field.sh" --has "$REQUEST" mint-answers || refuse MALFORMED "request.deed has no (mint-answers …) clause"

SLUG="$(field provenance template-repo)"
[[ "$SLUG" =~ ^[A-Za-z0-9._-]+/[A-Za-z0-9._-]+$ ]] || refuse PIN_INVALID "(provenance :template-repo) must be owner/name, got '${SLUG}'"

# The answers the spine's replay reads (scripts/replay-mint.sh --answers-from).
# The replay ignores a key it does not know; here a misspelt answer is refused.
KNOWN=" schema-version project-name repo owner author author-email author-org author-email-alt author-orcid
 description forge security-email conduct-email project-type website openssf-bp-id service-name port registry
 archetype package-uuid mint-date "
while IFS= read -r key; do
    case "${KNOWN//$'\n'/ }" in *" $key "*) continue ;; esac
    [ "$key" != features ] \
        || refuse CAPABILITY_UNKNOWN "features cannot be selected: the spine defines no feature contract (its features/ directory goes to every mint)"
    refuse HOLE_UNKNOWN "(mint-answers :$key) is not an answer the spine reads"
done < <(bash "$WORK/deed-field.sh" --kv "$REQUEST" mint-answers | cut -f1 | sort -u)
for key in schema-version project-name repo owner author author-email description archetype mint-date; do
    [ -n "$(field mint-answers "$key")" ] || refuse HOLE_UNFILLED "(mint-answers :$key) is missing or empty"
done

ARCH="$(field mint-answers archetype)"
[[ "$ARCH" =~ ^[a-z][a-z0-9-]*$ ]] || refuse CAPABILITY_UNKNOWN "'$ARCH' is not an archetype name"
if ! git -C "$SPINE" cat-file -e "${PIN}:archetypes/${ARCH}/${ARCH}_praxis.deed" 2>/dev/null; then
    have="$(git -C "$SPINE" ls-tree -d --name-only "${PIN}:archetypes" 2>/dev/null | paste -sd' ' -)"
    refuse CAPABILITY_UNKNOWN "unknown archetype '$ARCH'; the spine at $PIN has: ${have:-none}"
fi

for tool in just rustc nickel yq bun sha256sum; do
    command -v "$tool" >/dev/null 2>&1 || refuse TOOLCHAIN_MISSING "$tool is required to run the spine's mint"
done

bash "$WORK/replay-mint.sh" "$SPINE" "$PIN" "$WORK/tree" --answers-from "$REQUEST" >&2 \
    || { echo "mint-planner: the spine's mint failed (above); nothing was planned" >&2; exit 1; }

# ── Case collisions the spine ships ─────────────────────────────────────────
# Dropped by exact, listed name and declared in the deed, never silently. The
# drift gate reads the declaration, and a request made from that deed drops the
# same path again.
T="$WORK/tree"
while IFS=$'\t' read -r drop keep; do
    case "$drop" in ''|'#'*) continue ;; esac
    { [ -f "$T/$drop" ] && [ -f "$T/$keep" ]; } || continue
    [ ! "$T/$drop" -ef "$T/$keep" ] || continue            # one file: this filesystem already folded them
    deed="$(bash "$WORK/deed-field.sh" --find "$T")"
    paths="$(bash "$T/scripts/deed-clause.sh" get "$deed" variant/paths)"
    [[ "$paths" == *":removed ("* ]] \
        || { echo "mint-planner: the deed's (variant (paths …)) has no :removed list to declare $drop in" >&2; exit 1; }
    sep=" "; [[ "$paths" != *":removed ()"* ]] || sep=""
    printf '%s\n' "${paths/":removed ("/":removed (\"$drop\"$sep"}" \
        | bash "$T/scripts/deed-clause.sh" replace "$deed" variant/paths -
    rm -f -- "$T/$drop"
    echo "mint-planner: dropped $drop (collides with $keep by case); declared in the deed" >&2
done < "$HERE/case-collisions.tsv"

# ── The minted tree, described as a plan ────────────────────────────────────
# What belongs to the repository: tracked, or untracked and not ignored.
mapfile -d '' -t PATHS < <(git -C "$T" ls-files -z --cached --others --exclude-standard | sort -zu)
git -C "$SPINE" ls-tree -r -z --name-only "$PIN" > "$WORK/spine-paths"
declare -A IN_SPINE=()
while IFS= read -r -d '' p; do IN_SPINE["$p"]=1; done < "$WORK/spine-paths"

mkdir -p "$WORK/blobs/sha256"
FILES=()
for p in "${PATHS[@]}"; do
    [ -e "$T/$p" ] || [ -L "$T/$p" ] || continue           # removed by the mint
    if [ -L "$T/$p" ] || [ ! -f "$T/$p" ]; then
        refuse MALFORMED "the mint produced '$p', which is not a regular file; plan v0.1 cannot express it"
    fi
    case "$p" in *[[:cntrl:]]*) refuse PATH_UNSAFE "the mint produced a path with a control character" ;; esac
    FILES+=("$p")
done
[ "${#FILES[@]}" -gt 0 ] || { echo "mint-planner: the mint produced no files" >&2; exit 1; }
# One hashing process for all files; -z keeps every path literal.
(cd "$T" && printf '%s\0' "${FILES[@]}" | xargs -0 sha256sum -z --) > "$WORK/sums"
while IFS= read -r -d '' line; do
    h="${line%% *}"; p="${line#*  }"
    [ -e "$WORK/blobs/sha256/$h" ] || cp -- "$T/$p" "$WORK/blobs/sha256/$h"
    mode=644; [ ! -x "$T/$p" ] || mode=755
    # Provenance: the overlay file, the spine file, or the recipe that wrote it.
    src="build/just/repo-init.just"
    for c in "archetypes/$ARCH/overlay/$p" "archetypes/$ARCH/overlay/$p.in" "$p"; do
        [ -z "${IN_SPINE[$c]:-}" ] || { src="$c"; break; }
    done
    printf '%s\t%s\t%s\t%s\n' "$h" "$mode" "$src" "$p"
done < "$WORK/sums" > "$WORK/ops.tsv"
[ "$(wc -l < "$WORK/ops.tsv")" -eq "${#FILES[@]}" ] || { echo "mint-planner: not every file was hashed" >&2; exit 1; }

jq -cRnS --arg repo "$SLUG" --arg rev "$PIN" '
    {holes: [], inputs: [{name: "spine", repo: $repo, rev: $rev}], plan_version: "0.1",
     ops: [inputs | split("\t")
           | {blob: ("sha256:" + .[0]), expect: "absent", mode: .[1], op: "write",
              path: .[3], source: {input: "spine", path: .[2]}}]}' \
    "$WORK/ops.tsv" > "$WORK/plan.json"

mkdir -p "$BLOBS"
cp -R "$WORK/blobs/." "$BLOBS/"
cp "$WORK/plan.json" "$OUT"
echo "mint-planner: planned $(wc -l < "$WORK/ops.tsv") files from ${SLUG}@${PIN:0:12} as $ARCH" >&2

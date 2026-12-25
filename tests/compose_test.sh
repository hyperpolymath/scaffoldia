#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# compose_test.sh — scripts/compose.sh generates real repositories from the pinned
# spine. For each example request (examples/requests/*.deed) it asserts:
#   1. a repository is generated, and the kernel accepted its plan;
#   2. generating again, from the deed the FIRST run wrote, gives an identical tree
#      and an identical plan (so the recorded inputs are enough);
#   3. the generated repo passes the spine's own checks, run from the generated
#      repo: placeholders, root shape, identity, and the mint drift gate;
#   4. the generated package's own build and tests pass (Rust; Julia needs julia,
#      and without it that leg is reported NOT RUN, never as a pass).
# Refusals are asserted by code: an unknown archetype, a missing answer, a misspelt
# answer, a feature, a bad pin and a target that is not empty, each writing nothing.
#
# Usage: compose_test.sh [--refusals]   (--refusals: only the refusals; seconds)
#   SCAFFOLDIA_SPINE  a checkout of the spine that holds the pinned commit; without
#                     it the spine is cloned from GitHub.
# Needs git, jq, cargo, just >= 1.42, rustc, nickel, yq (mikefarah), bun. A missing
# tool is a failure, not a skip. The full run mints six times: several minutes.
set -uo pipefail
unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf -- "$work"' EXIT
pass=0; failed=0; notrun=0
ok()  { pass=$((pass + 1)); echo "  PASS: $*"; }
bad() { failed=$((failed + 1)); echo "  FAIL: $*" >&2; }
yes() { local d="$1"; shift; if "$@" > "$work/last.log" 2>&1; then ok "$d"; else bad "$d"; tail -15 "$work/last.log" >&2; fi; }

for t in git jq cargo just rustc nickel yq bun; do
    command -v "$t" >/dev/null 2>&1 || { echo "FAIL: $t is required (not skipping)" >&2; exit 1; }
done
spine="${SCAFFOLDIA_SPINE:-}"
if [ -z "$spine" ]; then
    spine="$work/spine"
    git clone -q https://github.com/hyperpolymath/rsr-template-repo.git "$spine" \
        || { echo "FAIL: cannot clone the spine (set SCAFFOLDIA_SPINE)" >&2; exit 1; }
fi
cargo build -q --release --locked --manifest-path "$root/src/kernel/Cargo.toml" || exit 1
export SCAFFOLDIA_KERNEL="$root/src/kernel/target/release/scaffoldia-kernel"
compose() { "$root/scripts/compose.sh" --spine "$spine" "$@"; }

echo "── refusals ──"
base="$root/examples/requests/rust-cli.deed"
# refused CODE DESC SED-EXPRESSION — the edited request is refused with CODE and writes nothing.
refused() {
    local code="$1" desc="$2" rc=0 out
    sed -E "$3" "$base" > "$work/bad.deed"
    ! cmp -s "$base" "$work/bad.deed" || { bad "$desc: the edit changed nothing"; return; }
    out="$(compose --request "$work/bad.deed" --out "$work/refused" 2>/dev/null)" || rc=$?
    if [ "$rc" = 10 ] && [ "$(jq -r .refused <<<"$out" 2>/dev/null)" = "$code" ] \
        && [ -z "$(compgen -G "$work/refused*")" ]; then ok "$desc: refused ($code), nothing written"
    else bad "$desc: exit $rc, output '$out' (wanted 10, $code, nothing written)"; rm -rf "$work"/refused*; fi
}
refused CAPABILITY_UNKNOWN "unknown archetype"  's/:archetype "rust-cli"/:archetype "no-such-kind"/'
refused HOLE_UNFILLED      "missing answer"     '/:author-email /d'
refused HOLE_UNFILLED      "empty answer"       's/:owner "[^"]*"/:owner ""/'
refused HOLE_UNKNOWN       "misspelt answer"    's/:description /:descripton /'
refused CAPABILITY_UNKNOWN "a feature"          's/:archetype /:features "ssg" :archetype /'
refused PIN_INVALID        "a branch as pin"    's/:template-commit "[^"]*"/:template-commit "main"/'
refused PIN_INVALID        "an absent commit"   's/:template-commit "[^"]*"/:template-commit "0000000000000000000000000000000000000001"/'
mkdir "$work/full"; echo mine > "$work/full/keep"
rc=0; compose --request "$base" --out "$work/full" >/dev/null 2>&1 || rc=$?
if [ "$rc" = 2 ] && [ "$(ls -A "$work/full")" = keep ]; then ok "a target that is not empty: refused, untouched"
else bad "a target that is not empty: exit $rc"; fi

if [ "${1:-}" != "--refusals" ]; then
    same_tree() { diff -r --no-dereference "$1" "$2" \
        && diff <(cd "$1" && find . -type f -perm -u+x | sort) <(cd "$2" && find . -type f -perm -u+x | sort); }
    drift() { (cd "$1" && bash scripts/check-mint-drift.sh "$spine" .); }
    # one ARCHETYPE — the two generations and the drift gate; logs and exit codes in $work.
    one() {
        local a="$1" d
        compose --request "$root/examples/requests/$a.deed" --out "$work/$a-1" || return 1
        d="$(ls "$work/$a-1"/*_chora.deed)" || return 1
        compose --request "$d" --out "$work/$a-2" || return 1
        cp -R "$work/$a-1" "$work/$a-git"
        git -C "$work/$a-git" init -qb main && git -C "$work/$a-git" add -A \
            && git -C "$work/$a-git" -c user.name=t -c user.email=t@example.org -c commit.gpgsign=false commit -qm generated || return 1
        drift "$work/$a-git" > "$work/$a.drift" 2>&1; echo $? > "$work/$a.drift.rc"
    }
    for a in julia-library rust-cli; do one "$a" > "$work/$a.log" 2>&1 & done
    wait
    for a in julia-library rust-cli; do
        echo "── $a ──"
        c="$work/$a-git"
        if [ ! -f "$work/$a.drift.rc" ]; then bad "generation failed"; tail -25 "$work/$a.log" >&2; continue; fi
        ok "generated $(jq '.ops | length' "$work/$a-1.plan.json") files; the kernel accepted the plan"
        yes "generated again from its own deed: identical tree" same_tree "$work/$a-1" "$work/$a-2"
        yes "generated again from its own deed: identical plan" cmp "$work/$a-1.plan.json" "$work/$a-2.plan.json"
        deed="$(ls "$c"/*_chora.deed)"
        [ "$(bash "$c/scripts/deed-field.sh" "$deed" mint-answers archetype)" = "$a" ] \
            && ok "the deed records the archetype" || bad "the deed does not record the archetype"
        yes "spine check: no placeholders"  env -C "$c" bash scripts/check-no-placeholders.sh
        yes "spine check: root shape"       env -C "$c" bash scripts/check-root-shape.sh
        yes "spine check: identity"         env -C "$c" bash scripts/check-identity.sh "$deed"
        if [ "$(cat "$work/$a.drift.rc")" = 0 ]; then ok "spine check: mint drift"
        else bad "spine check: mint drift"; tail -25 "$work/$a.drift" >&2; fi
    done
    [ ! -f "$work/rust-cli-git/Cargo.toml" ] \
        || yes "rust-cli: cargo test in the generated repo" env -C "$work/rust-cli-git" cargo test --locked --all-targets
    if ! command -v julia >/dev/null 2>&1; then
        notrun=$((notrun + 1)); echo "  NOT RUN: julia-library: Pkg.test() in the generated repo (julia is absent)"
    else
        yes "julia-library: Pkg.test() in the generated repo" \
            env -C "$work/julia-library-git" julia --project=. -e 'using Pkg; Pkg.test()'
    fi
fi
echo "compose: $pass passed, $failed failed, $notrun not run"
[ "$failed" = 0 ]

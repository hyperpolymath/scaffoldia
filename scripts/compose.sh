#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# compose.sh — generate a repository from the RSR spine: planner, then kernel.
#
#   scripts/compose.sh --request DEED --spine DIR-or-URL --out DIR [--plan-only]
#
# DEED names the spine commit, the archetype and the answers, in the spine's own
# clauses (examples/requests/, or the deed of any repo minted this way). DIR must
# not exist, or be empty. The plan and the kernel's receipt are written beside it,
# as DIR.plan.json and DIR.receipt.json. --plan-only stops after the plan.
# No git repository is created in DIR and no forge is contacted.
#
# The planner is replaceable: SCAFFOLDIA_PLANNER names another program with the
# same command line (verification/conformance/README.adoc).
# Exit: 0 done; 10 refused (reason on stdout); 2 usage; 1 failed.
set -euo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

usage() { echo "usage: compose.sh --request DEED --spine DIR-or-URL --out DIR [--plan-only]" >&2; exit 2; }
REQUEST="" SPINE="" OUT="" PLAN_ONLY=0
while [ $# -gt 0 ]; do
    case "$1" in
        --plan-only) PLAN_ONLY=1; shift; continue ;;
        --request|--spine|--out) [ $# -ge 2 ] || usage ;;
        *) usage ;;
    esac
    case "$1" in --request) REQUEST="$2" ;; --spine) SPINE="$2" ;; --out) OUT="$2" ;; esac
    shift 2
done
{ [ -n "$REQUEST" ] && [ -n "$SPINE" ] && [ -n "$OUT" ]; } || usage
[ -f "$REQUEST" ] || { echo "compose: no such request: $REQUEST" >&2; exit 2; }
OUT="${OUT%/}"
if [ -e "$OUT" ] && { [ ! -d "$OUT" ] || [ -n "$(ls -A "$OUT")" ]; }; then
    echo "compose: $OUT exists and is not an empty directory; nothing was written" >&2; exit 2
fi

KERNEL="${SCAFFOLDIA_KERNEL:-$root/src/kernel/target/release/scaffoldia-kernel}"
if [ "$PLAN_ONLY" = 0 ] && [ -z "${SCAFFOLDIA_KERNEL:-}" ]; then
    cargo build -q --release --locked --manifest-path "$root/src/kernel/Cargo.toml"
fi

work="$(mktemp -d)"
trap 'rm -rf -- "$work"' EXIT
mkdir -p "$work/inputs"
cp -- "$REQUEST" "$work/inputs/request.deed"
if [ -d "$SPINE" ]; then
    ln -s "$(cd "$SPINE" && pwd -P)" "$work/inputs/spine"
else
    git clone -q --no-checkout -- "$SPINE" "$work/inputs/spine"
fi

"${SCAFFOLDIA_PLANNER:-$root/src/planner/mint-planner.sh}" plan \
    --inputs "$work/inputs" --out "$work/plan.json" --out-blobs "$work/blobs"
mkdir -p "$(dirname "$OUT")"
cp "$work/plan.json" "$OUT.plan.json"
if [ "$PLAN_ONLY" = 1 ]; then echo "compose: plan written to $OUT.plan.json; nothing applied"; exit 0; fi

"$KERNEL" check --plan "$work/plan.json" --blobs "$work/blobs"
mkdir -p "$OUT"
"$KERNEL" apply --plan "$work/plan.json" --blobs "$work/blobs" --target "$OUT" --receipt "$OUT.receipt.json"
echo "compose: wrote $(jq '.ops | length' "$work/plan.json") files to $OUT"

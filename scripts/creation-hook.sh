#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# creation-hook.sh — prototype creation-time entry point (slice 1).
#
#   scripts/creation-hook.sh --request DEED --spine DIR-or-URL --out DIR
#                            [--registry FILE] [--now RFC3339] [--plan-only]
#
# Order of operations, fail closed at each step:
#   1. Resolve the current approved spine/standards pins
#      (scripts/resolve-approved-pins.sh). Candidate, expired, unknown or
#      mismatched pins refuse here; nothing is created.
#   2. Compose from the resolved request with the existing engine
#      (scripts/compose.sh). The generated deed records the approved pin, so
#      replay and mint-drift checks keep working unchanged.
#   3. Leave the pin-resolution receipt beside the target as
#      DIR.pin-receipt.json, next to DIR.plan.json / DIR.receipt.json.
#
# This hook does not contact a forge, create a remote repository, or change
# any settings: forge setup is a later, operator-approved slice. It also does
# not instantiate placeholders itself — composition runs the spine's own
# mint. The rsr-template-repo first-run mint hook is the separate fallback
# for repositories created by copying the GitHub template; the two paths must
# not both instantiate the same repository.
#
# Exit: compose.sh codes pass through (0 done, 10 refused, 2 usage, 1 failed).
set -uo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

usage() { echo "usage: creation-hook.sh --request DEED --spine DIR-or-URL --out DIR [--registry FILE] [--now RFC3339] [--plan-only]" >&2; exit 2; }
REQUEST="" SPINE="" OUT="" REGISTRY="$root/config/approved-pins.json" NOW="" PLAN_ONLY=0
while [ $# -gt 0 ]; do
    case "$1" in
        --plan-only) PLAN_ONLY=1; shift; continue ;;
        --request|--spine|--out|--registry|--now) [ $# -ge 2 ] || usage ;;
        *) usage ;;
    esac
    case "$1" in
        --request) REQUEST="$2" ;; --spine) SPINE="$2" ;; --out) OUT="$2" ;;
        --registry) REGISTRY="$2" ;; --now) NOW="$2" ;;
    esac
    shift 2
done
{ [ -n "$REQUEST" ] && [ -n "$SPINE" ] && [ -n "$OUT" ]; } || usage
OUT="${OUT%/}"

work="$(mktemp -d)"
trap 'rm -rf -- "$work"' EXIT

resolve_args=(--registry "$REGISTRY" --request "$REQUEST"
              --receipt "$work/pin-receipt.json"
              --resolved-request "$work/resolved.deed")
[ -z "$NOW" ] || resolve_args+=(--now "$NOW")
"$root/scripts/resolve-approved-pins.sh" "${resolve_args[@]}" > "$work/resolve.out"
rc=$?
if [ "$rc" != 0 ]; then cat "$work/resolve.out"; exit "$rc"; fi

compose_args=(--request "$work/resolved.deed" --spine "$SPINE" --out "$OUT")
[ "$PLAN_ONLY" = 0 ] || compose_args+=(--plan-only)
"$root/scripts/compose.sh" "${compose_args[@]}"
rc=$?
if [ "$rc" = 0 ]; then
    mkdir -p "$(dirname "$OUT")"
    cp "$work/pin-receipt.json" "$OUT.pin-receipt.json"
    echo "creation-hook: pin receipt written to $OUT.pin-receipt.json"
fi
exit "$rc"

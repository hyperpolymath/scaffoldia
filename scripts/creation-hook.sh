#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# creation-hook.sh — prototype creation-time entry point (slice 1).
#
#   scripts/creation-hook.sh --request DEED --spine DIR-or-URL --out DIR
#                            [--registry FILE] [--now RFC3339] [--plan-only]
#                            [--detect-dir DIR] [--intent LANGUAGE]
#                            [--ruleset-out FILE]
#
# With --detect-dir/--intent, language detection (scripts/detect-language.sh)
# runs first: ambiguous, unknown, empty-without-intent or archetype-mismatch
# with the request deed all refuse before anything is created. The derived
# archetype ruleset (scripts/derive-required-checks.sh) is written to
# --ruleset-out, or beside the target as DIR.ruleset.json, for the
# operator-approved forge-setup step; it is never applied here. A proof
# project therefore carries its proof-checker gate from creation.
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

usage() { echo "usage: creation-hook.sh --request DEED --spine DIR-or-URL --out DIR [--registry FILE] [--now RFC3339] [--plan-only] [--detect-dir DIR] [--intent LANGUAGE] [--ruleset-out FILE]" >&2; exit 2; }
REQUEST="" SPINE="" OUT="" REGISTRY="$root/config/approved-pins.json" NOW="" PLAN_ONLY=0 DETECT_DIR="" INTENT="" RULESET_OUT=""
while [ $# -gt 0 ]; do
    case "$1" in
        --plan-only) PLAN_ONLY=1; shift; continue ;;
        --request|--spine|--out|--registry|--now|--detect-dir|--intent|--ruleset-out) [ $# -ge 2 ] || usage ;;
        *) usage ;;
    esac
    case "$1" in
        --request) REQUEST="$2" ;; --spine) SPINE="$2" ;; --out) OUT="$2" ;;
        --registry) REGISTRY="$2" ;; --now) NOW="$2" ;;
        --detect-dir) DETECT_DIR="$2" ;; --intent) INTENT="$2" ;;
        --ruleset-out) RULESET_OUT="$2" ;;
    esac
    shift 2
done
{ [ -n "$REQUEST" ] && [ -n "$SPINE" ] && [ -n "$OUT" ]; } || usage
OUT="${OUT%/}"

work="$(mktemp -d)"
trap 'rm -rf -- "$work"' EXIT

if [ -n "$DETECT_DIR" ] || [ -n "$INTENT" ]; then
    detect_args=(--dir "${DETECT_DIR:-$work}")
    [ -z "$INTENT" ] || detect_args+=(--intent "$INTENT")
    bash "$root/scripts/detect-language.sh" "${detect_args[@]}" > "$work/detection.json"
    rc=$?
    if [ "$rc" != 0 ]; then cat "$work/detection.json"; exit "$rc"; fi
    detected_arch="$(jq -r '.archetype // empty' "$work/detection.json")"
    detected_lang="$(jq -r '.language' "$work/detection.json")"
    deed_arch="$(grep -oE ':archetype[[:space:]]+"[^"]+"' "$REQUEST" | head -1 | sed -E 's/.*"([^"]+)"/\1/')"
    if [ -n "$deed_arch" ] && [ "$deed_arch" != "$detected_arch" ]; then
        jq -cn --arg d "$deed_arch" --arg a "$detected_arch" \
            '{status:"refused", reason:"archetype-mismatch",
              detail:("request deed archetype " + $d + " != detected " + $a)}'
        exit 10
    fi
    bash "$root/scripts/derive-required-checks.sh" --archetype "$detected_arch" \
        --language "$detected_lang" > "$work/ruleset.json"
    rc=$?
    if [ "$rc" != 0 ]; then cat "$work/ruleset.json"; exit "$rc"; fi
fi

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
    if [ -f "$work/detection.json" ]; then
        cp "$work/detection.json" "$OUT.detection.json"
        cp "$work/ruleset.json" "${RULESET_OUT:-$OUT.ruleset.json}"
        echo "creation-hook: detection + derived ruleset written beside $OUT (applying the ruleset is an operator-approved settings step)"
    fi
fi
exit "$rc"

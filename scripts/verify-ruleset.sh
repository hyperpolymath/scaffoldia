#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# verify-ruleset.sh — check an actual forge ruleset (exported JSON, e.g.
# from the rulesets API) against the checks derived for an archetype.
# Read-only: this verifies, it never applies settings.
#
#   scripts/verify-ruleset.sh --archetype ARCHETYPE [--language LANG]
#                             --actual RULESET.json [--config FILE]
#
# Exit 0: every derived required check is present as a required status
# check in an active ruleset, and no bypass actors are configured.
# Exit 10 (JSON reason): anything missing — above all a proof project
# whose "proof / checker" is not required. Missing means not authorised
# to merge or release; there is no warning-only path.
set -uo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

usage() { echo "usage: verify-ruleset.sh --archetype ARCHETYPE [--language LANG] --actual RULESET.json [--config FILE]" >&2; exit 2; }
ARCH="" LANG="" ACTUAL="" CONFIG=""
while [ $# -gt 0 ]; do
    case "$1" in
        --archetype) [ $# -ge 2 ] || usage; ARCH="$2"; shift 2 ;;
        --language) [ $# -ge 2 ] || usage; LANG="$2"; shift 2 ;;
        --actual) [ $# -ge 2 ] || usage; ACTUAL="$2"; shift 2 ;;
        --config) [ $# -ge 2 ] || usage; CONFIG="$2"; shift 2 ;;
        *) usage ;;
    esac
done
{ [ -n "$ARCH" ] && [ -n "$ACTUAL" ] && [ -f "$ACTUAL" ]; } || usage

derive_args=(--archetype "$ARCH")
[ -z "$LANG" ] || derive_args+=(--language "$LANG")
[ -z "$CONFIG" ] || derive_args+=(--config "$CONFIG")
derived="$(bash "$root/scripts/derive-required-checks.sh" "${derive_args[@]}")"
rc=$?
[ "$rc" = 0 ] || { echo "$derived"; exit "$rc"; }

jq -e . "$ACTUAL" >/dev/null 2>&1 || {
    jq -cn '{status:"refused", reason:"malformed-actual", detail:"actual ruleset is not valid JSON"}'
    exit 10
}

result="$(jq -cn --argjson d "$derived" --slurpfile a "$ACTUAL" '
    ($a[0]) as $actual
    | (if ($actual | type) == "array" then $actual else [$actual] end) as $sets
    | ([$sets[] | select(.enforcement == "active")]) as $active
    | ([$active[].rules[]? | select(.type == "required_status_checks")
        | .parameters.required_status_checks[]?.context] | unique) as $present
    | ([$active[].bypass_actors[]?] | length) as $bypass
    | ($d.required_checks - $present) as $missing
    | {archetype: $d.archetype, language: $d.language,
       required_checks: $d.required_checks, present: $present,
       missing: $missing, bypass_actors: $bypass,
       proof_checker_required: ($d.proof_checker != null)}
')"

missing="$(echo "$result" | jq -c '.missing')"
bypass="$(echo "$result" | jq -r '.bypass_actors')"
if [ "$missing" != "[]" ]; then
    echo "$result" | jq -c '{status:"refused", reason:"required-checks-missing",
        detail:("ruleset is missing required checks: " + (.missing | join(", "))),
        missing, present, archetype, language}'
    exit 10
fi
if [ "$bypass" != "0" ]; then
    echo "$result" | jq -c '{status:"refused", reason:"bypass-actors-present",
        detail:"active ruleset has bypass actors; required checks can be skipped",
        bypass_actors, archetype, language}'
    exit 10
fi
echo "$result" | jq -c '{status:"verified", archetype, language,
    required_checks, present}'

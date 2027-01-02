#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# derive-required-checks.sh — derive an archetype's required status checks
# and branch ruleset from config/archetype-rulesets.json. Derived, never
# hand-maintained per repository.
#
#   scripts/derive-required-checks.sh --archetype ARCHETYPE [--language LANG]
#                                      [--config FILE]
#
# Output (exit 0): JSON {archetype, language, overlay, required_checks[],
# release_requires[], proof_checker|null, ruleset{...}} where ruleset is a
# forge ruleset payload with required_status_checks filled in. Generating
# the payload changes no settings: applying it is an operator-approved
# step (docs/architecture/ARCHETYPE-RULESETS.adoc).
#
# Proof projects: the proof checker ("proof / checker") is always in both
# required_checks (merge gate) and release_requires (release
# authorisation gate). Fail closed (exit 10, JSON reason) when:
#   - the archetype is unknown;
#   - a proof project names no language, or a language with no proof
#     checker mapping — a proof project without a checker must not be
#     authorised by silence;
#   - the language does not belong to the archetype;
#   - the config is malformed or a required check list is empty.
set -uo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

usage() { echo "usage: derive-required-checks.sh --archetype ARCHETYPE [--language LANG] [--config FILE]" >&2; exit 2; }
ARCH="" LANG="" CONFIG="$root/config/archetype-rulesets.json"
while [ $# -gt 0 ]; do
    case "$1" in
        --archetype) [ $# -ge 2 ] || usage; ARCH="$2"; shift 2 ;;
        --language) [ $# -ge 2 ] || usage; LANG="$2"; shift 2 ;;
        --config) [ $# -ge 2 ] || usage; CONFIG="$2"; shift 2 ;;
        *) usage ;;
    esac
done
[ -n "$ARCH" ] || usage

refuse() { jq -cn --arg r "$1" --arg d "$2" '{status:"refused", reason:$r, detail:$d}'; exit 10; }

jq -e . "$CONFIG" >/dev/null 2>&1 || refuse "malformed-config" "$CONFIG is not valid JSON"
jq -e --arg a "$ARCH" '.archetypes | has($a)' "$CONFIG" >/dev/null \
    || refuse "unknown-archetype" "archetype '$ARCH' is not in $CONFIG"

if [ -n "$LANG" ]; then
    jq -e --arg a "$ARCH" --arg l "$LANG" \
        '.archetypes[$a].languages | index($l)' "$CONFIG" >/dev/null \
        || refuse "language-not-in-archetype" "language $LANG does not belong to archetype $ARCH"
fi

proof_required="$(jq -r --arg a "$ARCH" '.archetypes[$a].proof_checker_required // false' "$CONFIG")"
if [ "$proof_required" = true ]; then
    [ -n "$LANG" ] || refuse "proof-language-missing" "proof project must name its language so the proof checker can be derived; refusing to authorise without one"
    jq -e --arg a "$ARCH" --arg l "$LANG" \
        '.archetypes[$a].proof_checkers | has($l)' "$CONFIG" >/dev/null \
        || refuse "proof-checker-missing" "no proof checker mapping for language $LANG; a proof project without a checker fails closed"
fi

out="$(jq -c --arg a "$ARCH" --arg l "$LANG" '
    .archetypes[$a] as $arch
    | ((.base_required_checks + $arch.required_checks) | unique) as $required
    | {status: "derived",
       archetype: $a,
       language: (if $l == "" then null else $l end),
       overlay: $arch.overlay,
       required_checks: $required,
       release_requires: ($arch.release_requires | unique),
       proof_checker: (if $arch.proof_checker_required
                       then $arch.proof_checkers[$l] + {language: $l}
                       else null end),
       ruleset: (.base_ruleset
           | .name = ("scaffoldia/" + $a)
           | .rules |= map(
               if .type == "required_status_checks"
               then .parameters.required_status_checks =
                      ($required | map({context: .}))
               else . end))}
' "$CONFIG")"

# Fail closed on any derivation that lost a gate.
echo "$out" | jq -e '.required_checks | length > 0' >/dev/null \
    || refuse "empty-required-checks" "derived required check list is empty"
if [ "$proof_required" = true ]; then
    echo "$out" | jq -e '
        (.required_checks | index("proof / checker")) and
        (.release_requires | index("proof / checker")) and
        (.proof_checker.command | length > 0)' >/dev/null \
        || refuse "proof-gate-lost" "proof checker missing from merge or release gates after derivation"
fi
echo "$out"

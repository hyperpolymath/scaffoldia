#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
# archetype_rulesets_test.sh — derived required checks; a proof project
# requires its proof checker for merge and release, fail closed when the
# checker, language or ruleset entry is missing. bash + jq only.
set -uo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
work="$(mktemp -d)"; trap 'rm -rf -- "$work"' EXIT
pass=0; failed=0
ok()  { pass=$((pass + 1)); echo "  PASS: $*"; }
bad() { failed=$((failed + 1)); echo "  FAIL: $*" >&2; }
derive() { bash "$root/scripts/derive-required-checks.sh" "$@" 2>/dev/null; }
verify() { bash "$root/scripts/verify-ruleset.sh" "$@" 2>/dev/null; }

out="$(derive --archetype proof-project --language idris2)"; rc=$?
[ $rc = 0 ] \
  && echo "$out" | jq -e '.required_checks | index("proof / checker")' >/dev/null \
  && echo "$out" | jq -e '.release_requires | index("proof / checker")' >/dev/null \
  && echo "$out" | jq -e '.proof_checker.command | length > 0' >/dev/null \
  && echo "$out" | jq -e '[.ruleset.rules[] | select(.type=="required_status_checks")
       | .parameters.required_status_checks[].context] | index("proof / checker")' >/dev/null \
  && echo "$out" | jq -e '.ruleset.bypass_actors | length == 0' >/dev/null \
  && ok "proof-project/idris2 derives proof checker merge+release gate" \
  || bad "proof derive: rc=$rc $out"

for lang in agda lean coq ats2; do
    out="$(derive --archetype proof-project --language "$lang")"; rc=$?
    [ $rc = 0 ] && echo "$out" | jq -e '.proof_checker.command | length > 0' >/dev/null \
        && ok "proof checker mapped: $lang" || bad "proof $lang: rc=$rc $out"
done

out="$(derive --archetype proof-project)"; rc=$?
[ $rc = 10 ] && [ "$(echo "$out" | jq -r .reason)" = proof-language-missing ] \
    && ok "proof project without language refused" || bad "no-lang: rc=$rc $out"

out="$(derive --archetype proof-project --language julia)"; rc=$?
[ $rc = 10 ] && ok "julia is not a proof-project language, refused" \
    || bad "julia-proof: rc=$rc $out"

out="$(derive --archetype nope)"; rc=$?
[ $rc = 10 ] && [ "$(echo "$out" | jq -r .reason)" = unknown-archetype ] \
    && ok "unknown archetype refused" || bad "unknown: rc=$rc $out"

out="$(derive --archetype julia-library --language julia)"; rc=$?
[ $rc = 0 ] && echo "$out" | jq -e '.required_checks | index("CI / gate")' >/dev/null \
  && echo "$out" | jq -e '.proof_checker == null' >/dev/null \
  && ok "julia-library derives base+test checks, no proof checker" \
  || bad "julia derive: rc=$rc $out"

# verify: complete ruleset passes, missing proof checker fails closed
derive --archetype proof-project --language lean | jq '.ruleset' > "$work/good.json"
out="$(verify --archetype proof-project --language lean --actual "$work/good.json")"; rc=$?
[ $rc = 0 ] && [ "$(echo "$out" | jq -r .status)" = verified ] \
    && ok "complete proof ruleset verified" || bad "verify good: rc=$rc $out"

jq '(.rules[] | select(.type=="required_status_checks")
     | .parameters.required_status_checks) |=
    map(select(.context != "proof / checker"))' "$work/good.json" > "$work/bad.json"
out="$(verify --archetype proof-project --language lean --actual "$work/bad.json")"; rc=$?
[ $rc = 10 ] && [ "$(echo "$out" | jq -r .reason)" = required-checks-missing ] \
  && echo "$out" | jq -e '.missing | index("proof / checker")' >/dev/null \
    && ok "missing proof checker fails closed" || bad "verify bad: rc=$rc $out"

jq '.bypass_actors = [{actor_id: 1, actor_type: "Team", bypass_mode: "always"}]' \
    "$work/good.json" > "$work/bypass.json"
out="$(verify --archetype proof-project --language lean --actual "$work/bypass.json")"; rc=$?
[ $rc = 10 ] && [ "$(echo "$out" | jq -r .reason)" = bypass-actors-present ] \
    && ok "bypass actors refused" || bad "verify bypass: rc=$rc $out"

jq '.enforcement = "disabled"' "$work/good.json" > "$work/disabled.json"
out="$(verify --archetype proof-project --language lean --actual "$work/disabled.json")"; rc=$?
[ $rc = 10 ] && ok "disabled ruleset does not count" || bad "verify disabled: rc=$rc $out"

echo "archetype_rulesets_test: $pass passed, $failed failed"
[ "$failed" = 0 ]

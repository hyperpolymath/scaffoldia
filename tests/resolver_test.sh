#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# resolver_test.sh — scripts/resolve-approved-pins.sh refuses anything that is
# not a current, operator-approved pin set, and resolves CURRENT in a request
# deed to the approved spine pin with a provenance receipt.
# Needs bash and jq only; no network, no spine checkout.
set -uo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf -- "$work"' EXIT
pass=0; failed=0
ok()  { pass=$((pass + 1)); echo "  PASS: $*"; }
bad() { failed=$((failed + 1)); echo "  FAIL: $*" >&2; }

SPINE=0b45f4cf790b884ab56cfbef85e93005ebda55b5
STANDARDS=fe1656a2e400e3da04e8308e9d8430f3b9b27609
NOW=2026-12-28T15:00:00Z

registry() { # FILE STATUS APPROVED_BY APPROVED_AT EXPIRES_AT SPINE_COMMIT
    jq -cn --arg st "$2" --arg by "$3" --arg at "$4" --arg exp "$5" --arg sc "$6" \
        --arg tc "$STANDARDS" \
        '{schema: "scaffoldia/approved-pins/1", status: $st,
          approved_by: (if $by == "" then null else $by end),
          approved_at: (if $at == "" then null else $at end),
          expires_at: (if $exp == "" then null else $exp end),
          pins: {spine: {repo: "hyperpolymath/rsr-template-repo", commit: $sc},
                 standards: {repo: "metadatastician/standards", commit: $tc}}}' > "$1"
}
request() { # FILE COMMIT [REPO]
    cat > "$1" <<EOF
(repo-deed
  :canonical-name "example-cli"
  (provenance
    :template-repo "${3:-hyperpolymath/rsr-template-repo}"
    :template-commit "$2")
  (mint-answers :archetype "rust-cli"))
EOF
}
resolve() { "$root/scripts/resolve-approved-pins.sh" --now "$NOW" "$@"; }

# refused CODE DESC REGISTRY [REQUEST] — refusal writes no receipt/resolved file.
refused() {
    local code="$1" desc="$2" reg="$3" req="${4:-}" rc=0 out
    local args=(--registry "$reg" --receipt "$work/r.json")
    [ -z "$req" ] || args+=(--request "$req" --resolved-request "$work/resolved.deed")
    out="$(resolve "${args[@]}" 2>/dev/null)" || rc=$?
    if [ "$rc" = 10 ] && [ "$(jq -r .refused <<<"$out" 2>/dev/null)" = "$code" ] \
        && [ ! -e "$work/r.json" ] && [ ! -e "$work/resolved.deed" ]; then
        ok "$desc: refused ($code), nothing written"
    else
        bad "$desc: exit $rc, output '$out' (wanted 10, $code, nothing written)"
    fi
    rm -f "$work/r.json" "$work/resolved.deed"
}

echo "── refusals ──"
registry "$work/candidate.json" candidate "" "" "" "$SPINE"
refused PINS_UNAPPROVED "candidate registry (as shipped)" "$work/candidate.json"
refused PINS_UNAPPROVED "the shipped config/approved-pins.json" "$root/config/approved-pins.json"
registry "$work/no-approver.json" approved "" 2026-12-28T14:00:00Z 2027-01-28T14:00:00Z "$SPINE"
refused PINS_UNAPPROVED "approved without an approver" "$work/no-approver.json"
registry "$work/expired.json" approved operator 2026-11-01T00:00:00Z 2026-12-01T00:00:00Z "$SPINE"
refused PINS_STALE "expired approval" "$work/expired.json"
registry "$work/future.json" approved operator 2027-01-01T00:00:00Z 2027-02-01T00:00:00Z "$SPINE"
refused PINS_UNAPPROVED "approval dated in the future" "$work/future.json"
registry "$work/branch.json" approved operator 2026-12-28T14:00:00Z 2027-01-28T14:00:00Z main
refused PIN_INVALID "a branch as spine pin" "$work/branch.json"
registry "$work/good.json" approved operator 2026-12-28T14:00:00Z 2027-01-28T14:00:00Z "$SPINE"
request "$work/stale.deed" b5da33658c0484643062086ee51779cd1175e0b5
refused PIN_STALE "request pinning an older spine commit" "$work/good.json" "$work/stale.deed"
request "$work/foreign.deed" CURRENT example-org/other-template
refused PIN_UNKNOWN "request naming another spine" "$work/good.json" "$work/foreign.deed"
echo 'not json' > "$work/broken.json"
refused REGISTRY_INVALID "registry that is not JSON" "$work/broken.json"

echo "── resolution ──"
request "$work/current.deed" CURRENT
if resolve --registry "$work/good.json" --request "$work/current.deed" \
        --receipt "$work/r.json" --resolved-request "$work/resolved.deed" > "$work/out.json" \
    && [ "$(jq -r .pins.spine.commit "$work/r.json")" = "$SPINE" ] \
    && [ "$(jq -r .pins.standards.commit "$work/r.json")" = "$STANDARDS" ] \
    && [ "$(jq -r .approved_by "$work/r.json")" = operator ] \
    && grep -q ":template-commit \"$SPINE\"" "$work/resolved.deed" \
    && [ "$(jq -r .request_sha256 "$work/r.json")" != "$(jq -r .resolved_request_sha256 "$work/r.json")" ] \
    && cmp -s "$work/out.json" "$work/r.json"; then
    ok "CURRENT resolves to the approved pin; receipt records both hashes"
else
    bad "CURRENT resolution"; cat "$work/out.json" >&2
fi
request "$work/pinned.deed" "$SPINE"
if resolve --registry "$work/good.json" --request "$work/pinned.deed" \
        --resolved-request "$work/resolved2.deed" >/dev/null \
    && cmp -s "$work/pinned.deed" "$work/resolved2.deed"; then
    ok "an already-approved pin passes through unchanged"
else
    bad "already-approved pin pass-through"
fi

echo "resolver: $pass passed, $failed failed"
[ "$failed" = 0 ]

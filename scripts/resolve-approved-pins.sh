#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# resolve-approved-pins.sh — resolve the current approved spine/standards pins.
#
#   scripts/resolve-approved-pins.sh --registry FILE [--request DEED]
#                                    [--now RFC3339] [--receipt FILE]
#                                    [--resolved-request FILE]
#
# The registry is the only source of "current": a pin is usable only when the
# registry says status=approved, names who approved it and when, has not
# expired, and pins full 40-hex commits for exactly the spine and standards.
# Anything else — candidate, stale, unknown, malformed — is refused and
# nothing is written. This is deliberate: a stale pin must never silently
# produce a stale repository.
#
# With --request, the deed's provenance must name the approved spine repo.
# Its template-commit may be the approved pin or the literal CURRENT, which
# --resolved-request rewrites to the approved pin (the only edit made; the
# deed clauses remain the spine's own, no parallel schema). Any other commit
# is refused as unknown/stale rather than quietly honoured.
#
# Exit: 0 resolved (receipt JSON on stdout, and to --receipt if given);
#       10 refused (JSON {"refused": CODE, "reason": ...} on stdout);
#       2 usage; 1 failed.
set -uo pipefail

usage() { echo "usage: resolve-approved-pins.sh --registry FILE [--request DEED] [--now RFC3339] [--receipt FILE] [--resolved-request FILE]" >&2; exit 2; }
REGISTRY="" REQUEST="" NOW="" RECEIPT="" RESOLVED=""
while [ $# -gt 0 ]; do
    case "$1" in
        --registry|--request|--now|--receipt|--resolved-request) [ $# -ge 2 ] || usage ;;
        *) usage ;;
    esac
    case "$1" in
        --registry) REGISTRY="$2" ;; --request) REQUEST="$2" ;;
        --now) NOW="$2" ;; --receipt) RECEIPT="$2" ;;
        --resolved-request) RESOLVED="$2" ;;
    esac
    shift 2
done
[ -n "$REGISTRY" ] || usage
[ -z "$RESOLVED" ] || [ -n "$REQUEST" ] || usage
command -v jq >/dev/null 2>&1 || { echo "resolve: jq is required" >&2; exit 1; }
[ -f "$REGISTRY" ] || { echo "resolve: no such registry: $REGISTRY" >&2; exit 2; }
[ -z "$REQUEST" ] || [ -f "$REQUEST" ] || { echo "resolve: no such request: $REQUEST" >&2; exit 2; }
[ -n "$NOW" ] || NOW="$(date -u +%Y-%m-%dT%H:%M:%SZ)"

refuse() { # CODE REASON
    jq -cn --arg c "$1" --arg r "$2" '{refused: $c, reason: $r}'
    exit 10
}
sha256_of() { # FILE — portable enough for the estate's Linux/macOS hosts
    if command -v sha256sum >/dev/null 2>&1; then sha256sum "$1" | cut -d' ' -f1
    else shasum -a 256 "$1" | cut -d' ' -f1; fi
}
epoch() { # RFC3339 UTC -> epoch seconds, or empty
    date -u -d "$1" +%s 2>/dev/null || date -u -j -f %Y-%m-%dT%H:%M:%SZ "$1" +%s 2>/dev/null || true
}

jq -e . "$REGISTRY" >/dev/null 2>&1 || refuse REGISTRY_INVALID "registry is not JSON"
[ "$(jq -r '.schema // ""' "$REGISTRY")" = "scaffoldia/approved-pins/1" ] \
    || refuse REGISTRY_INVALID "unknown registry schema"
[ "$(jq -r '.status // ""' "$REGISTRY")" = "approved" ] \
    || refuse PINS_UNAPPROVED "registry status is not approved; an operator must approve the pins"
approved_by="$(jq -r '.approved_by // ""' "$REGISTRY")"
approved_at="$(jq -r '.approved_at // ""' "$REGISTRY")"
expires_at="$(jq -r '.expires_at // ""' "$REGISTRY")"
[ -n "$approved_by" ] && [ -n "$approved_at" ] && [ -n "$expires_at" ] \
    || refuse PINS_UNAPPROVED "approved_by, approved_at and expires_at are all required"
now_e="$(epoch "$NOW")"; exp_e="$(epoch "$expires_at")"; app_e="$(epoch "$approved_at")"
[ -n "$now_e" ] && [ -n "$exp_e" ] && [ -n "$app_e" ] \
    || refuse REGISTRY_INVALID "timestamps must be RFC3339 UTC"
[ "$app_e" -le "$now_e" ] || refuse PINS_UNAPPROVED "approval is dated in the future"
[ "$now_e" -lt "$exp_e" ] || refuse PINS_STALE "approved pins expired at $expires_at; re-approve before creating repositories"

# Exactly the two known pins, full commits, owner/repo shape. Unknown keys refuse.
[ "$(jq -r '.pins | keys | join(",")' "$REGISTRY")" = "spine,standards" ] \
    || refuse REGISTRY_INVALID "registry must pin exactly spine and standards"
for k in spine standards; do
    repo="$(jq -r ".pins.$k.repo // \"\"" "$REGISTRY")"
    commit="$(jq -r ".pins.$k.commit // \"\"" "$REGISTRY")"
    case "$repo" in */*) ;; *) refuse REGISTRY_INVALID "$k repo is not owner/name" ;; esac
    case "$commit" in *[!0-9a-f]*|"") refuse PIN_INVALID "$k pin is not a full lowercase commit id" ;; esac
    [ "${#commit}" = 40 ] || refuse PIN_INVALID "$k pin is not a full 40-hex commit id"
done
spine_repo="$(jq -r '.pins.spine.repo' "$REGISTRY")"
spine_commit="$(jq -r '.pins.spine.commit' "$REGISTRY")"
standards_repo="$(jq -r '.pins.standards.repo' "$REGISTRY")"
standards_commit="$(jq -r '.pins.standards.commit' "$REGISTRY")"

request_sha="" resolved_sha=""
if [ -n "$REQUEST" ]; then
    req_repo="$(sed -n 's/.*:template-repo[[:space:]]*"\([^"]*\)".*/\1/p' "$REQUEST" | head -1)"
    req_commit="$(sed -n 's/.*:template-commit[[:space:]]*"\([^"]*\)".*/\1/p' "$REQUEST" | head -1)"
    [ -n "$req_repo" ] && [ -n "$req_commit" ] \
        || refuse REQUEST_INVALID "request deed has no provenance template-repo/template-commit"
    [ "$req_repo" = "$spine_repo" ] \
        || refuse PIN_UNKNOWN "request names spine $req_repo, approved spine is $spine_repo"
    case "$req_commit" in
        "$spine_commit"|CURRENT) ;;
        *) refuse PIN_STALE "request pin $req_commit is not the approved spine pin; refusing a stale or unknown pin" ;;
    esac
    request_sha="$(sha256_of "$REQUEST")"
    if [ -n "$RESOLVED" ]; then
        tmp="$(mktemp)"
        sed "s/:template-commit[[:space:]]*\"[^\"]*\"/:template-commit \"$spine_commit\"/" "$REQUEST" > "$tmp"
        grep -q ":template-commit \"$spine_commit\"" "$tmp" \
            || { rm -f "$tmp"; refuse REQUEST_INVALID "could not resolve template-commit in request"; }
        mv "$tmp" "$RESOLVED"
        resolved_sha="$(sha256_of "$RESOLVED")"
    fi
fi

receipt="$(jq -cn \
    --arg now "$NOW" --arg by "$approved_by" --arg at "$approved_at" --arg exp "$expires_at" \
    --arg sr "$spine_repo" --arg sc "$spine_commit" \
    --arg tr "$standards_repo" --arg tc "$standards_commit" \
    --arg reg "$(sha256_of "$REGISTRY")" --arg req "$request_sha" --arg res "$resolved_sha" \
    '{schema: "scaffoldia/pin-resolution-receipt/1", resolved_at: $now,
      approved_by: $by, approved_at: $at, expires_at: $exp,
      pins: {spine: {repo: $sr, commit: $sc}, standards: {repo: $tr, commit: $tc}},
      registry_sha256: $reg,
      request_sha256: (if $req == "" then null else $req end),
      resolved_request_sha256: (if $res == "" then null else $res end)}')"
[ -z "$RECEIPT" ] || printf '%s\n' "$receipt" > "$RECEIPT"
printf '%s\n' "$receipt"

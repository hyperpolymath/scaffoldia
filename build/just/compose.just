# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# COMPOSE — generate a repository from the RSR spine (ADR-0002, ADR-0003)
#
# Imported by ../../Justfile via `import? "build/just/compose.just"`.
# Needs: git, jq, cargo, just >= 1.42, rustc, nickel, yq (mikefarah), bun.

# Generate a repository: REQUEST deed, SPINE checkout or URL, OUT directory
compose request spine out:
    scripts/compose.sh --request "{{request}}" --spine "{{spine}}" --out "{{out}}"

# Write only the plan of a generation (OUT.plan.json); apply nothing
compose-plan request spine out:
    scripts/compose.sh --request "{{request}}" --spine "{{spine}}" --out "{{out}}" --plan-only

# Generate two archetypes twice each, run the spine's checks on them, and check refusals
compose-test:
    bash tests/compose_test.sh

# Only the refusals of compose-test (seconds, no mint)
compose-refusals:
    bash tests/compose_test.sh --refusals

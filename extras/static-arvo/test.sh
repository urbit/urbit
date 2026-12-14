#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
result=$(python3 eval.py | "${URBIT:-urbit}" eval --loom 32)
printf '%s\n' "$result"
grep -Fq '%static-arvo-ok' <<<"$result"

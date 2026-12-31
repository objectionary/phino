#!/usr/bin/env bash
# SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
# SPDX-License-Identifier: MIT
set -euo pipefail

sample() {
  local name=$1
  shift
  local timing
  for timing in "$@"; do
    printf '=== %s ===\n  avg: %s μs\n' "$name" "$timing"
  done
}

check() {
  local expected=$1
  local report
  report=$(bash "$(dirname "${BASH_SOURCE[0]}")/bench-compare.sh" <(printf '%s\n' "$2") <(printf '%s\n' "$3") 0.20)
  if ! grep -Fxq -- "$expected" <<<"$report"; then
    printf 'Comparison omitted the expected row %s\n' "$expected" >&2
    return 1
  fi
}

check "| \`print/sweet/multiline\` | 0.00 | 0.10 | n/a | n/a |" \
  "$(sample print/sweet/multiline 0.000)" "$(sample print/sweet/multiline 0.100)"
check "| \`print/salty/multiline\` | 0.10 | 0.00 | -100.0% | n/a |" \
  "$(sample print/salty/multiline 0.090 0.100 0.110)" "$(sample print/salty/multiline 0.000 0.000 0.200)"
check "| \`morph/12\` | \`morph/0\` | 2.00× | n/a |" \
  "$(sample morph/0 0.100; sample morph/12 0.200)" "$(sample morph/0 0.000; sample morph/12 0.150)"
check "| \`morph/app\` | 1.00 | 2.00 | +100.0% **slower** | n/a |" \
  "$(sample morph/app 1.000)" "$(sample morph/app 2.000)"

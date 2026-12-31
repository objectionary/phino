#!/usr/bin/env bash
# SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
# SPDX-License-Identifier: MIT
set -euo pipefail

usage() {
  cat <<'EOF'
Compare two benchmark runs and report the deltas.

Usage: bench-compare.sh BASE.txt HEAD.txt THRESHOLD

BASE/HEAD: stdout captures of the bench binary (it prints `=== name ===`
blocks with an `avg: X.YYY us` line per case). Either file may hold several
rounds appended one after another; every round counts as one sample, and the
median of the samples is what gets reported.

THRESHOLD: how far a case has to move to be called out, as a fraction, e.g.
0.20 for 20%. A case is called out only when it also moves further than the
noise measured across its own rounds.

A case whose name ends in a number, such as `morph/symbolic/accum/400`, is one
size of a family whose `/0` case is the same work over nothing extra; each
such case is also reported as a ratio to its `/0` sibling on either side, so
the growth a size costs reads as one number that stays near 1 while the extra
weight is free.

Prints a markdown comparison table to stdout. A delta never fails the run:
shared CI runners are too noisy to gate on, so the report is informational.
EOF
}

if [ "$#" -ne 3 ]; then
  usage >&2
  exit 2
fi

base=$1
head=$2
threshold=$3

# Extract one "<name> <avg-us>" line per case per round from a bench output file.
extract() {
  awk '
    /^=== .* ===$/ {
      name = $0
      sub(/^=== /, "", name)
      sub(/ ===$/, "", name)
      next
    }
    /^[[:space:]]*avg:/ { if (name != "") { print name, $2; name = "" } }
  ' "$1"
}

# Build the table body as "<name>\t<row>" lines, one row per case, the scaling
# rows as "SCALE\t<name>\t<row>" lines, plus trailing "CALLED=N" and "ROUNDS=N"
# lines for the summary.
body=$(
  {
    extract "$base" | awk '{ print "base", $1, $2 }'
    extract "$head" | awk '{ print "head", $1, $2 }'
  } | awk -v threshold="$threshold" '
    function sorted(side, name, out,   total, idx, pos, held) {
      total = count[side, name]
      for (idx = 1; idx <= total; idx++) { out[idx] = sample[side, name, idx] + 0 }
      for (idx = 2; idx <= total; idx++) {
        held = out[idx]
        for (pos = idx - 1; pos >= 1 && out[pos] > held; pos--) { out[pos + 1] = out[pos] }
        out[pos + 1] = held
      }
      return total
    }
    function median(values, total) {
      if (total % 2 == 0) { return (values[total / 2] + values[total / 2 + 1]) / 2 }
      return values[int((total + 1) / 2)]
    }
    function spread(values, total,   center) {
      if (total < 2) { return 0 }
      center = median(values, total)
      return center == 0 ? "" : (values[total] - values[1]) / center
    }
    function noiseText(value, total) { return total > 1 && value != "" ? sprintf("±%.1f%%", value * 100) : "n/a" }
    function ratio(side, name, zero,   total, ztotal, values, zvalues, reference) {
      total = sorted(side, name, values)
      ztotal = sorted(side, zero, zvalues)
      if (total == 0 || ztotal == 0) { return "-" }
      reference = median(zvalues, ztotal)
      return reference == 0 ? "n/a" : sprintf("%.2f×", median(values, total) / reference)
    }
    { count[$1, $2]++; sample[$1, $2, count[$1, $2]] = $3; names[$2] = 1 }
    END {
      called = 0
      rounds = 0
      for (name in names) {
        bases = sorted("base", name, low)
        heads = sorted("head", name, high)
        if (bases > rounds) { rounds = bases }
        if (heads > rounds) { rounds = heads }
        if (bases == 0) {
          printf "%s\t| `%s` | - | %.2f | new | %s |\n", name, name, median(high, heads), noiseText(spread(high, heads), heads)
          continue
        }
        if (heads == 0) {
          printf "%s\t| `%s` | %.2f | - | removed | %s |\n", name, name, median(low, bases), noiseText(spread(low, bases), bases)
          continue
        }
        baseline = median(low, bases)
        candidate = median(high, heads)
        lowNoise = spread(low, bases)
        highNoise = spread(high, heads)
        noise = lowNoise == "" || highNoise == "" ? "" : (lowNoise > highNoise ? lowNoise : highNoise)
        samples = bases > heads ? bases : heads
        change = "n/a"
        if (baseline != 0) {
          delta = (candidate - baseline) / baseline
          change = sprintf("%+.1f%%", delta * 100)
          if (noise != "" && delta > threshold && delta > noise) {
            change = change " **slower**"
            called++
          } else if (noise != "" && -delta > threshold && -delta > noise) {
            change = change " **faster**"
          }
        }
        printf "%s\t| `%s` | %.2f | %.2f | %s | %s |\n", name, name, baseline, candidate, change, noiseText(noise, samples)
      }
      for (name in names) {
        if (name !~ /\/[1-9][0-9]*$/) { continue }
        zero = name
        sub(/\/[0-9]+$/, "/0", zero)
        if (!(zero in names)) { continue }
        printf "SCALE\t%s\t| `%s` | `%s` | %s | %s |\n", name, name, zero, ratio("base", name, zero), ratio("head", name, zero)
      }
      print "CALLED=" called
      print "ROUNDS=" rounds
    }
  '
)

called=$(awk -F= '/^CALLED=/ { print $2 }' <<<"$body")
rounds=$(awk -F= '/^ROUNDS=/ { print $2 }' <<<"$body")
rows=$(awk '!/^(CALLED|ROUNDS)=/ && !/^SCALE\t/' <<<"$body" | sort | cut -f2-)
scales=$(awk '/^SCALE\t/' <<<"$body" | cut -f2- | sort | cut -f2-)
pct=$(awk -v t="$threshold" 'BEGIN { printf "%d", t * 100 }')

printf '## Benchmark comparison\n\n'
printf 'Median of %s round(s) per side, interleaved on the same runner against the PR merge-base, with the bench fixture frozen across both builds. Noise is the spread between the fastest and the slowest round, taken from the noisier side.\n\n' "$rounds"
printf '| Bench | base (μs) | head (μs) | delta | noise |\n'
printf '|---|---:|---:|---:|---:|\n'
printf '%s\n\n' "$rows"

if [ -n "$scales" ]; then
  printf '### Scaling\n\n'
  printf "Each sized case against its \`/0\` sibling, the same work over nothing extra: a ratio near 1 means the extra size is free.\n\n"
  printf '| Bench | against | base | head |\n'
  printf '|---|---|---:|---:|\n'
  printf '%s\n\n' "$scales"
fi

if [ "$called" -gt 0 ]; then
  printf 'Worth a look: %s case(s) moved by more than %s%% and by more than their own noise.\n' "$called" "$pct"
else
  printf 'No case moved by more than %s%% beyond its own noise.\n' "$pct"
fi
printf 'This report is informational, a delta never fails the build.\n'

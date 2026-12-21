#!/usr/bin/env bash
# Dhrystone across core configurations; writes build/bench/results.csv.
#   scripts/bench.sh                                      # default matrix
#   scripts/bench.sh "--regCount=16 --syncRF=true --zba=true"
set -uo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
source "$ROOT/env.sh"
cd "$ROOT"

if [ $# -gt 0 ]; then
  CONFIGS=("$@")
else
  CONFIGS=(
    "--issueWidth=1 --regCount=32 --dualPort=false --syncRF=false --zba=false"
    "--issueWidth=1 --regCount=32 --dualPort=false --syncRF=true  --zba=false"
    "--issueWidth=1 --regCount=32 --dualPort=true  --syncRF=false --zba=false"
    "--issueWidth=1 --regCount=32 --dualPort=true  --syncRF=true  --zba=false"
    "--issueWidth=1 --regCount=32 --dualPort=false --syncRF=false --zba=true"
    "--issueWidth=1 --regCount=32 --dualPort=true  --syncRF=true  --zba=true"
    "--issueWidth=1 --regCount=16 --dualPort=false --syncRF=false --zba=false"
    "--issueWidth=1 --regCount=16 --dualPort=false --syncRF=true  --zba=true"
    "--issueWidth=1 --regCount=16 --dualPort=true  --syncRF=true  --zba=true"
    "--issueWidth=2 --regCount=32 --dualPort=true  --syncRF=true  --zba=true"
    "--issueWidth=4 --regCount=32 --dualPort=true  --syncRF=true  --zba=true"
  )
fi

OUT="$ROOT/build/bench"
mkdir -p "$OUT"
CSV="$OUT/results.csv"
echo "config,benchmark,arch,runs,cycles,instret,cpi,dmips_per_mhz,status" > "$CSV"
printf "%-26s %-22s %8s %8s %6s %10s %s\n" config arch cycles instret CPI DMIPS/MHz status

for cfg in "${CONFIGS[@]}"; do
  regs=$(sed -n 's/.*--regCount=\([0-9]*\).*/\1/p' <<< "$cfg"); regs=${regs:-32}
  base=$([ "$regs" = 16 ] && echo rv32e || echo rv32i)
  arch="${base}_zicsr"
  [[ "$cfg" != *"--zmmul=false"* ]] && arch="${arch}_zmmul"
  [[ "$cfg" == *"--zba=true"* ]] && arch="${arch}_zba"

  make -s -C sw dhrystone ARCH="$arch" > /dev/null 2>&1 || { echo "build failed for $arch"; continue; }
  elf="build/sw/bench/dhrystone-$arch.elf"
  # shellcheck disable=SC2086
  log=$(scripts/sim.sh $cfg "$elf" 2>&1)
  name=$(grep -m1 '^Config:' <<< "$log" | awk '{print $2}')
  line=$(grep -m1 '^BENCH dhrystone' <<< "$log")
  if [ -z "$line" ] || ! grep -q "^RESULT PASS" <<< "$log"; then
    printf "%-26s %-22s %s\n" "${name:-?}" "$arch" "FAIL"
    echo "$name,dhrystone,$arch,,,,,,FAIL" >> "$CSV"
    continue
  fi
  runs=$(sed 's/.*runs=\([0-9]*\).*/\1/' <<< "$line")
  cycles=$(sed 's/.*cycles=\([0-9]*\).*/\1/' <<< "$line")
  instret=$(sed 's/.*instret=\([0-9]*\).*/\1/' <<< "$line")
  read -r cpi dmips < <(awk -v r="$runs" -v c="$cycles" -v n="$instret" \
    'BEGIN { printf "%.3f %.3f\n", c / n, r * 1e6 / (1757 * c) }')
  printf "%-26s %-22s %8s %8s %6s %10s %s\n" "$name" "$arch" "$cycles" "$instret" "$cpi" "$dmips" OK
  echo "$name,dhrystone,$arch,$runs,$cycles,$instret,$cpi,$dmips,OK" >> "$CSV"
done
echo "results: $CSV"

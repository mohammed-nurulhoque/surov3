#!/usr/bin/env bash
# Synthesize surov3 variants and reference cores with the same flow.
# Output: build/synth/results.csv (+ per-core logs in build/synth/<name>/).
set -uo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
source "$ROOT/env.sh"
cd "$ROOT"

R=third_party/refcores
[ -f "$R/picorv32.v" ] || { echo "run scripts/fetch-deps.sh first"; exit 1; }
rm -f build/synth/results.csv
mkdir -p build/synth

# name : generator options
VARIANTS=(
  "surov3_sync:--syncRF=true --zmmul=false"
  "surov3_sync_nocnt:--syncRF=true --counters=false --zmmul=false"
  "surov3_sync_nocnt_x0g:--syncRF=true --counters=false --x0Guard=true --zmmul=false"
  "surov3_async_nocnt:--syncRF=false --counters=false --zmmul=false"
  "surov3e_sync_nocnt:--syncRF=true --counters=false --regCount=16 --zmmul=false"
  "surov3e_sync_nocnt_zmmul:--syncRF=true --counters=false --regCount=16 --zmmul=true"
  "surov3_sync_trap:--syncRF=true --traps=true --zmmul=false"
)
for v in "${VARIANTS[@]}"; do
  name="${v%%:*}"
  # shellcheck disable=SC2086
  scripts/sim.sh --main=surov3.Surov3CoreVerilog ${v#*:} --out="build/gen/$name" > /dev/null || exit 1
done

S="python3 scripts/synth/synth.py"
for v in "${VARIANTS[@]}"; do
  name="${v%%:*}"
  $S "$name" Surov3_RF_Top "build/gen/$name/Surov3_RF_Top.v" > "build/synth/$name.out" 2>&1 &
done
$S picorv32_small picorv32 $R/picorv32.v \
  --chparam "ENABLE_COUNTERS=0,ENABLE_COUNTERS64=0,LATCHED_MEM_RDATA=1,TWO_STAGE_SHIFT=0,CATCH_MISALIGN=0,CATCH_ILLINSN=0" \
  > build/synth/picorv32_small.out 2>&1 &
$S femtorv32_quark FemtoRV32 $R/femtorv32_quark.v > build/synth/femtorv32_quark.out 2>&1 &
$S vexriscv_min VexRiscv $R/VexRiscv_Min.v > build/synth/vexriscv_min.out 2>&1 &
# shellcheck disable=SC2046
$S serv serv_rf_top $(ls $R/serv/rtl/*.v | grep -v synth_wrapper) > build/synth/serv.out 2>&1 &
wait

grep -h "n/a" build/synth/*.out
column -s, -t < build/synth/results.csv

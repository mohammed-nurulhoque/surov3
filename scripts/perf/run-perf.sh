#!/usr/bin/env bash
# Dhrystone and CoreMark on surov3 and the reference cores, all on the same testbench
# (hw/tb/perf_tb.sv: 64 KB RAM, single-cycle synchronous reads) and the same RV32I binaries.
#   scripts/perf/run-perf.sh [core...]      cores: picorv32 femtorv32 serv vexriscv surov3*
# Output: build/perf/results.csv
set -uo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
source "$ROOT/env.sh"
cd "$ROOT"

RUNS=${PERF_RUNS:-100}
ITER=${CM_ITERATIONS:-2}
make -s -C sw perf PERF_RUNS="$RUNS" CM_ITERATIONS="$ITER" || exit 1

R=third_party/refcores
# name : define : isa : sources (surov3 variants: generator options)
CORES=(
  "picorv32:PICORV32:rv32i:$R/picorv32.v"
  "femtorv32:FEMTORV32:rv32i:$R/femtorv32_quark.v"
  "serv:SERV:rv32i:$(ls $R/serv/rtl/*.v | grep -v synth_wrapper | tr '\n' ' ')"
  "vexriscv:VEXRISCV:rv32i:$R/VexRiscv_Min.v"
  "surov3_sync:SUROV3:rv32i:--syncRF=true --zmmul=false"
  "surov3_async:SUROV3:rv32i:--syncRF=false --zmmul=false"
  "surov3_dp_sync:SUROV3:rv32i:--syncRF=true --dualPort=true --zmmul=false"
  "surov3_dp_async:SUROV3:rv32i:--syncRF=false --dualPort=true --zmmul=false"
  "surov3e_sync:SUROV3:rv32e:--syncRF=true --regCount=16 --zmmul=false"
  "surov3e_async:SUROV3:rv32e:--syncRF=false --regCount=16 --zmmul=false"
)
[ $# -gt 0 ] && SEL=" $* " || SEL=""

OUT=build/perf
mkdir -p "$OUT"
CSV=$OUT/results.csv
echo "core,isa,dhrystone_cycles,dmips_per_mhz,dhry_mem_reads_per_iter,dhry_mem_writes_per_iter,coremark_cycles,coremark_per_mhz,cm_mem_reads_per_iter,cm_mem_writes_per_iter" > "$CSV"
printf "%-16s %6s %10s %10s %12s %12s\n" core isa DMIPS/MHz CM/MHz "dhry rd/it" "dhry wr/it"

for entry in "${CORES[@]}"; do
  IFS=: read -r name def isa src <<< "$entry"
  [ -n "$SEL" ] && [[ "$SEL" != *" $name "* ]] && continue
  obj=$OUT/obj_$name
  if [ "$def" = SUROV3 ]; then
    gen=$OUT/gen_$name
    # shellcheck disable=SC2086
    scripts/sim.sh --main=surov3.Surov3CoreVerilog $src --resetVector=0 --counters=false --x0Guard=true \
      --out="$gen" > "$OUT/gen_$name.log" 2>&1 || { echo "$name: generation failed"; continue; }
    src="$gen/Surov3_RF_Top.v"
  fi
  # shellcheck disable=SC2086
  verilator --binary --timing -O3 -j 8 -Wno-fatal -Wno-lint -Wno-style -Wno-MULTIDRIVEN -Wno-UNOPTFLAT \
    --top-module tb -DCORE_$def -Mdir "$obj" -o Vtb hw/tb/perf_tb.sv $src > "$OUT/build_$name.log" 2>&1 \
    || { echo "$name: verilator build failed (see $OUT/build_$name.log)"; continue; }

  d=$("$obj/Vtb" +prog=build/sw/perf/$isa/dhrystone.hex 2>&1)
  c=$("$obj/Vtb" +prog=build/sw/perf/$isa/coremark.hex 2>&1)
  echo "$d" > "$OUT/dhrystone_$name.log"
  echo "$c" > "$OUT/coremark_$name.log"
  # CoreMark flags runs shorter than 10 s as errors; in simulation only its CRC checks matter.
  if ! grep -q "PERF exit=0" <<< "$d" || ! grep -q "seedcrc          : 0xe9f5" <<< "$c" \
     || grep -q "should be" <<< "$c"; then
    echo "$name: run failed (see $OUT/dhrystone_$name.log, $OUT/coremark_$name.log)"
    continue
  fi
  field() { sed -n "s/.*PERF cycles=\([0-9]*\) reads=\([0-9]*\) writes=\([0-9]*\).*/\\$2/p" <<< "$1" | head -1; }
  dc=$(field "$d" 1); dr=$(field "$d" 2); dw=$(field "$d" 3)
  cc=$(field "$c" 1); cr=$(field "$c" 2); cw=$(field "$c" 3)
  read -r dmips cm drpi dwpi crpi cwpi < <(awk -v r="$RUNS" -v i="$ITER" -v dc="$dc" -v dr="$dr" -v dw="$dw" \
    -v cc="$cc" -v cr="$cr" -v cw="$cw" \
    'BEGIN { printf "%.3f %.3f %.0f %.0f %.0f %.0f\n", r*1e6/(1757*dc), i*1e6/cc, dr/r, dw/r, cr/i, cw/i }')
  printf "%-16s %6s %10s %10s %12s %12s\n" "$name" "$isa" "$dmips" "$cm" "$drpi" "$dwpi"
  echo "$name,$isa,$dc,$dmips,$drpi,$dwpi,$cc,$cm,$crpi,$cwpi" >> "$CSV"
done
echo "results: $CSV"

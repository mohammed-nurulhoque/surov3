#!/usr/bin/env bash
# Activity-based power on Nangate45: synthesize each core to gates, simulate the gate
# netlist on Dhrystone (hw/tb/perf_tb.sv), and run OpenSTA report_power with the SAIF
# switching activity of the timed loop at 100 MHz and at the highest clock every core
# reaches (ABC critical-path estimate of each netlist, rounded down to 50 MHz; override
# with COMMON_MHZ). Memory power is excluded (the RAM is testbench-behavioral); memory
# accesses are reported per iteration instead.
#   scripts/perf/power.sh [core...]
# Needs OpenSTA (STA=path, default ~/tools/opensta-build/sta). Output: build/power/results.csv
set -uo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
source "$ROOT/env.sh"
cd "$ROOT"

STA=${STA:-$HOME/tools/opensta-build/sta}
LIB=$ROOT/third_party/lib/NangateOpenCellLibrary_typical.lib
RUNS=${PERF_RUNS:-100}
SIM_PERIOD_NS=10
make -s -C sw perf PERF_RUNS="$RUNS" || exit 1

R=$ROOT/third_party/refcores
PICO_PARAMS="chparam -set ENABLE_COUNTERS 0 -set ENABLE_COUNTERS64 0 -set LATCHED_MEM_RDATA 1 -set TWO_STAGE_SHIFT 0 -set CATCH_MISALIGN 0 -set CATCH_ILLINSN 0 picorv32;"
# name : define : isa : top : sources | surov3 generator options
CORES=(
  "picorv32:PICORV32:rv32i:picorv32:$R/picorv32.v"
  "femtorv32:FEMTORV32:rv32i:FemtoRV32:$R/femtorv32_quark.v"
  "serv:SERV:rv32i:serv_rf_top:$(ls $R/serv/rtl/*.v | grep -v synth_wrapper | tr '\n' ' ')"
  "vexriscv:VEXRISCV:rv32i:VexRiscv:$R/VexRiscv_Min.v"
  "surov3_sync:SUROV3:rv32i:Surov3_RF_Top:--syncRF=true --zmmul=false"
  "surov3_async:SUROV3:rv32i:Surov3_RF_Top:--syncRF=false --zmmul=false"
  "surov3_dp_async:SUROV3:rv32i:Surov3_RF_Top:--syncRF=false --dualPort=true --zmmul=false"
  "surov3e_sync:SUROV3:rv32e:Surov3_RF_Top:--syncRF=true --regCount=16 --zmmul=false"
  "surov3e_async:SUROV3:rv32e:Surov3_RF_Top:--syncRF=false --regCount=16 --zmmul=false"
)
[ $# -gt 0 ] && SEL=" $* " || SEL=""

OUT=$ROOT/build/power
mkdir -p "$OUT/cells"
[ -f "$OUT/cells/cells.v" ] || yosys -q -p "read_liberty -ignore_miss_func -ignore_miss_dir $LIB; write_verilog -noattr $OUT/cells/cells.v"

# report_power at a clock period, from the window SAIF retimed to that period.
# Prints "internal switching leakage" in watts.
sta_power() {
  local W=$1 top=$2 period=$3
  python3 scripts/perf/saif_window.py "$W/activity.saif" "$W/p$period.saif" "$(cat "$W/window_ps")" \
    --scale "$(awk -v p="$period" -v s="$SIM_PERIOD_NS" 'BEGIN { print p / s }')"
  cat > "$W/power_$period.tcl" <<EOF
read_liberty $LIB
read_verilog $W/netlist.v
link_design $top
create_clock -name clk -period $period [get_ports clk]
read_saif -scope tb/core $W/p$period.saif
report_power
EOF
  "$STA" -no_init -exit "$W/power_$period.tcl" > "$W/power_$period.log" 2>&1
  awk '/^Total/ { print $2, $3, $4; exit }' "$W/power_$period.log"
}

declare -a DONE
for entry in "${CORES[@]}"; do
  IFS=: read -r name def isa top src <<< "$entry"
  [ -n "$SEL" ] && [[ "$SEL" != *" $name "* ]] && continue
  W=$OUT/$name
  mkdir -p "$W"
  params=""
  if [ "$def" = SUROV3 ]; then
    # shellcheck disable=SC2086
    scripts/sim.sh --main=surov3.Surov3CoreVerilog $src --resetVector=0 --counters=false --x0Guard=true \
      --out="$W/rtl" > "$W/gen.log" 2>&1 || { echo "$name: generation failed"; continue; }
    src="$W/rtl/Surov3_RF_Top.v"
  fi
  [ "$def" = PICORV32 ] && params=$PICO_PARAMS

  printf "read_lib -w %s\nstrash\ndch -f\nmap -p\ntopo\nbuffer -N 8\ntopo\nupsize\ndnsize\nstime -p\n" "$LIB" > "$W/abc.script"
  # shellcheck disable=SC2086
  yosys -q -l "$W/yosys.log" -p "read_verilog -sv -defer $src; $params hierarchy -top $top; synth -flatten -top $top;
    dfflibmap -liberty $LIB; abc -liberty $LIB -script $W/abc.script; opt_clean -purge;
    tee -q -o $W/stat.json stat -json -liberty $LIB; write_verilog -noattr -noexpr $W/netlist.v" \
    || { echo "$name: synthesis failed"; continue; }
  python3 -c "import json; print(round(json.load(open('$W/stat.json'))['design']['area']))" > "$W/area"
  grep -oE "Delay = +[0-9.]+ ps" "$W/yosys.log" | awk '{ if ($3 > d) d = $3 } END { printf "%.0f\n", 1e6 / d }' > "$W/fmax_mhz"

  rm -rf "$W/obj"
  verilator --binary --timing --trace-saif --trace-underscore -O3 -j 8 -Wno-fatal -Wno-lint -Wno-style \
    -Wno-MULTIDRIVEN -Wno-UNOPTFLAT --top-module tb -DCORE_$def -DGATELEVEL -DPOWER -Mdir "$W/obj" -o Vtb \
    hw/tb/perf_tb.sv "$W/netlist.v" "$OUT/cells/cells.v" > "$W/verilator.log" 2>&1 \
    || { echo "$name: verilator build failed (see $W/verilator.log)"; continue; }
  run=$("$W/obj/Vtb" +prog=build/sw/perf/$isa/dhrystone.hex +saif="$W/activity.saif" 2>&1)
  line=$(grep -m1 "PERF cycles" <<< "$run")
  [ -n "$line" ] || { echo "$name: gate-level run failed"; echo "$run" > "$W/run.log"; continue; }
  sed 's/.*cycles=\([0-9]*\) reads=\([0-9]*\) writes=\([0-9]*\).*/\1 \2 \3/' <<< "$line" > "$W/counts"
  echo $(( $(cut -d' ' -f1 "$W/counts") * SIM_PERIOD_NS * 1000 )) > "$W/window_ps"
  echo "$isa" > "$W/isa"
  DONE+=("$name:$top")
done

[ ${#DONE[@]} -gt 0 ] || exit 1
if [ -n "${COMMON_MHZ:-}" ]; then
  common=$COMMON_MHZ
else
  common=$(for d in "${DONE[@]}"; do cat "$OUT/${d%%:*}/fmax_mhz"; done | sort -n | head -1 | awk '{ print int($1 / 50) * 50 }')
fi
cperiod=$(awk -v f="$common" 'BEGIN { printf "%.4f", 1000 / f }')

CSV=$OUT/results.csv
echo "core,isa,area_um2,fmax_est_mhz,cycles_per_iter,dmips_per_mhz,mem_reads_per_iter,mem_writes_per_iter,power_mw_100mhz,energy_nj_100mhz,dmips_per_mw_100mhz,common_mhz,power_mw_common,energy_nj_common,dmips_per_mw_common,leakage_share_common" > "$CSV"
printf "%-15s %5s %6s %6s %6s %9s | %7s %6s %7s | %7s %6s %7s %5s | %5s\n" core isa "µm²" "Fmax" "cyc/it" "DMIPS/MHz" \
  "mW@100" "nJ/it" "DMIPS/mW" "mW@$common" "nJ/it" "DMIPS/mW" leak "rd/it"
for d in "${DONE[@]}"; do
  name=${d%%:*}; top=${d#*:}; W=$OUT/$name
  read -r cycles reads writes < "$W/counts"
  read -r i1 s1 l1 < <(sta_power "$W" "$top" "$SIM_PERIOD_NS")
  read -r i2 s2 l2 < <(sta_power "$W" "$top" "$cperiod")
  [ -n "$l1" ] && [ -n "$l2" ] || { echo "$name: OpenSTA failed (see $W/power_*.log)"; continue; }
  awk -v n="$name" -v isa="$(cat "$W/isa")" -v a="$(cat "$W/area")" -v fm="$(cat "$W/fmax_mhz")" -v c="$cycles" \
    -v r="$RUNS" -v rd="$reads" -v wr="$writes" -v i1="$i1" -v s1="$s1" -v l1="$l1" -v i2="$i2" -v s2="$s2" \
    -v l2="$l2" -v fc="$common" -v csv="$CSV" 'BEGIN {
      cpi = c / r; dm = r * 1e6 / (1757 * c)
      p1 = (i1 + s1 + l1) * 1e3; p2 = (i2 + s2 + l2) * 1e3
      e1 = p1 * 1e-3 * cpi / 100e6 * 1e9; e2 = p2 * 1e-3 * cpi / (fc * 1e6) * 1e9
      d1 = dm * 100 / p1; d2 = dm * fc / p2; lk = l2 * 1e3 / p2
      printf "%-15s %5s %6d %6d %6.0f %9.3f | %7.2f %6.2f %7.1f | %7.2f %6.2f %7.1f %4.0f%% | %5.0f\n",
        n, isa, a, fm, cpi, dm, p1, e1, d1, p2, e2, d2, lk * 100, rd / r
      printf "%s,%s,%d,%d,%.0f,%.3f,%.0f,%.0f,%.3f,%.2f,%.1f,%d,%.3f,%.2f,%.1f,%.3f\n",
        n, isa, a, fm, cpi, dm, rd / r, wr / r, p1, e1, d1, fc, p2, e2, d2, lk >> csv }'
done
echo "common clock: $common MHz (slowest core by ABC estimate, no wire delay). results: $CSV"

#!/usr/bin/env bash
# Formal verification of surov3 with riscv-formal (SymbiYosys + boolector).
#   scripts/formal/riscv-formal.sh [variant...]     see VARIANTS below
# Each variant is generated with --rvfi=true into third_party/riscv-formal/cores/surov3_<variant>,
# then every check (one instruction model per integer instruction, register / PC / ordering
# consistency, and illegal-instruction and liveness checks with traps) runs as a bounded
# proof. DEPTH (default 20) bounds the per-instruction checks.
set -uo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
source "$ROOT/env.sh"
cd "$ROOT"

RF=$ROOT/third_party/riscv-formal
[ -f "$RF/checks/genchecks.py" ] || { echo "run scripts/fetch-deps.sh first"; exit 1; }
DEPTH=${DEPTH:-20}
DEPTH2=${DEPTH2:-$DEPTH}
JOBS=${JOBS:-8}

# name : generator options : isa : traps
VARIANTS=(
  "async:--syncRF=false:rv32i:0"
  "sync:--syncRF=true:rv32i:0"
  "dp_sync_zba:--syncRF=true --dualPort=true --zba=true:rv32iZba:0"
  "traps:--syncRF=false --traps=true:rv32i:1"
  "rv64_zba:--xlen=64 --syncRF=true --zba=true:rv64iZba:0"
  "forward:--forward=true --syncRF=true --traps=true:rv32i:1"
  "rv64_forward:--forward=true --xlen=64 --syncRF=false --zba=true --barrelShifter=true:rv64iZba:0"
)
[ $# -gt 0 ] && SEL=" $* " || SEL=""

status=0
for v in "${VARIANTS[@]}"; do
  IFS=: read -r name opts isa traps <<< "$v"
  [ -n "$SEL" ] && [[ "$SEL" != *" $name "* ]] && continue
  core=surov3_$name
  dir=$RF/cores/$core
  rm -rf "$dir"
  mkdir -p "$dir"
  # shellcheck disable=SC2086
  scripts/sim.sh --main=surov3.Surov3CoreVerilog $opts --zmmul=false --rvfi=true --x0Guard=true --out="$dir/gen" \
    > "$dir/gen.log" 2>&1 || { echo "$name: generation failed (see $dir/gen.log)"; status=1; continue; }
  cp "$dir/gen/Surov3_RF_Top.v" "$dir/surov3.v"
  cp formal/wrapper.sv "$dir/"
  trapsub=$([ "$traps" = 1 ] && echo "" || echo "#")
  sed -e "s/@ISA@/$isa/" -e "s/@DEPTH@/$DEPTH/" -e "s/@DEPTH2@/$DEPTH2/" -e "s/@TRAPS@/$trapsub/" \
    formal/checks.cfg.in > "$dir/checks.cfg"

  (cd "$dir" && python3 ../../checks/genchecks.py > genchecks.log 2>&1) \
    || { echo "$name: genchecks failed (see $dir/genchecks.log)"; status=1; continue; }
  make -C "$dir/checks" -j"$JOBS" -k > "$dir/make.log" 2>&1
  pass=$(find "$dir/checks" -maxdepth 2 -name PASS | wc -l | tr -d ' ')
  fail=$(find "$dir/checks" -maxdepth 2 -name FAIL | wc -l | tr -d ' ')
  total=$(find "$dir/checks" -maxdepth 1 -name "*.sby" | wc -l | tr -d ' ')
  echo "$name ($isa): $pass/$total passed"
  if [ "$total" = 0 ] || [ "$pass" != "$total" ]; then
    status=1
    for f in "$dir"/checks/*.sby; do
      c=$(basename "$f" .sby)
      [ -f "$dir/checks/$c/PASS" ] || echo "    $c: $(cat "$dir/checks/$c/status" 2>/dev/null || echo 'no result')"
    done
  fi
done
exit $status

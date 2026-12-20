#!/usr/bin/env bash
# Build an iCEBreaker bitstream of SuroSoc running sw/soc/<PROG>.c (default: hello).
#   scripts/fpga/icebreaker.sh [PROG]        -> build/fpga/icebreaker/surosoc.bin
#   iceprog build/fpga/icebreaker/surosoc.bin   (or: openFPGALoader -b ice40_generic ...)
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
source "$ROOT/env.sh"
cd "$ROOT"

PROG=${1:-hello}
RAM=${RAM:-4096}
OUT=build/fpga/icebreaker
mkdir -p "$OUT"

make -s -B -C sw soc PROG="$PROG" SOC_RAM="$RAM" SOC_CLOCK_HZ=12000000
scripts/sim.sh --main=surov3.soc.SuroSocVerilog --board=icebreaker --ramBytes="$RAM" \
  --ramInit="$ROOT/build/sw/soc/$PROG.bin" --out="$OUT" > "$OUT/spinal.log"

cd "$OUT"
yosys -q -l yosys.log -p "read_verilog SuroIceBreaker.v; synth_ice40 -top SuroIceBreaker -json surosoc.json"
nextpnr-ice40 --up5k --package sg48 --pcf "$ROOT/hw/fpga/icebreaker.pcf" --json surosoc.json \
  --asc surosoc.asc --freq 12 > nextpnr.log 2>&1 || { tail -30 nextpnr.log; exit 1; }
icepack surosoc.asc surosoc.bin

grep -A12 "Device utilisation" nextpnr.log | grep -E "ICESTORM_LC|ICESTORM_RAM|SB_IO|ICESTORM_SPRAM"
grep "Max frequency" nextpnr.log | tail -1
echo "bitstream: $OUT/surosoc.bin"

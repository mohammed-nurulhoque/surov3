#!/usr/bin/env bash
# Build a Colorlight (ECP5) bitstream of SuroSoc running sw/soc/<PROG>.c (default: hello).
#   BOARD=5a-75b-v8.0 scripts/fpga/colorlight.sh [PROG]  -> build/fpga/colorlight-<BOARD>/surosoc.bit
#   openFPGALoader -c esp32s3 build/fpga/colorlight-<BOARD>/surosoc.bit    (SRAM; -f: SPI flash)
# BOARD is the model and the PCB revision printed on the board; pins follow litex-boards.
# ISA=rv32i (default), rv32e, rv64i or rv64e selects both the firmware ABI and CPU.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
source "$ROOT/env.sh"
cd "$ROOT"

PROG=${1:-hello}
oled=false
ext=_zmmul
ZMMUL=${ZMMUL:-true}
case "$ZMMUL" in
  true) ;;
  false) ext= ;;
  *) echo "ZMMUL must be true or false" >&2; exit 1 ;;
esac
if [[ "$PROG" == oled ]]; then
  BOARD=${BOARD:-5a-75b-v8.2}
  ISA=${ISA:-rv32e}
  [[ "$BOARD/$ISA" == 5a-75b-v8.2/rv32e ]] || { echo "oled requires 5a-75b-v8.2 and rv32e" >&2; exit 1; }
  oled=true
  [[ "$ZMMUL" == true ]] || { echo "oled requires ZMMUL=true" >&2; exit 1; }
fi
BOARD=${BOARD:-5a-75b-v8.0}
RAM=${RAM:-16384}

# nextpnr device, package, speed grade; pins: 25 MHz clock, UART TX, UART RX, user LED
# ("-": none, TX/RX are the LED and button pins on header J19)
case "$BOARD" in
  5a-75b-v6.1)             board="25k CABGA381 6 P3 U16 R16 -" ;;
  5a-75b-v7.0|5a-75e-v7.1) board="25k CABGA256 6 P6 P11 M13 -" ;;
  5a-75b-v8.0|5a-75e-v6.0) board="25k CABGA256 6 P6 T6 R7 -" ;;
  5a-75b-v8.2|5a-75e-v8.2) board="25k CABGA256 7 P6 T6 R7 -" ;;
  i5-v7.0)                 board="25k CABGA381 6 P3 J17 H18 U16" ;;
  i9-v7.2)                 board="45k CABGA381 6 P3 J17 H18 L2" ;;
  *) echo "unknown BOARD=$BOARD: 5a-75b-v{6.1,7.0,8.0,8.2} 5a-75e-v{6.0,7.1,8.2} i5-v7.0 i9-v7.2"; exit 1 ;;
esac
read -r size pkg speed clk tx rx led <<< "$board"
OUT=build/fpga/colorlight-$BOARD
ISA=${ISA:-rv32i}
case "$ISA" in
  rv32i|rv32e|rv64i|rv64e) ;;
  *) echo "unsupported ISA=$ISA" >&2; exit 1 ;;
esac
regs=32
[[ "$ISA" == *e ]] && regs=16
[[ "$ISA" == rv32i ]] || OUT="$OUT-$ISA"
if $oled; then OUT="$OUT-zmmul-oled"; fi
mkdir -p "$OUT"

make -s -B -C sw soc PROG="$PROG" SOC_RAM="$RAM" SOC_CLOCK_HZ=25000000 \
  BUILD="$ROOT/$OUT/sw" ARCH="${ISA}_zicsr${ext}"
scripts/sim.sh --main=surov3.soc.SuroSocVerilog --board=colorlight --led="$([ "$led" = - ] && echo false || echo true)" \
  --xlen="${ISA:2:2}" --regCount="$regs" --ramBytes="$RAM" --oled="$oled" --zmmul="$ZMMUL" \
  --ramInit="$ROOT/$OUT/sw/soc/$PROG.bin" --out="$OUT" > "$OUT/spinal.log"

{
  echo "LOCATE COMP \"clk25\" SITE \"$clk\";"
  echo "IOBUF PORT \"clk25\" IO_TYPE=LVCMOS33;"
  echo "FREQUENCY PORT \"clk25\" 25 MHZ;"
  echo "LOCATE COMP \"uart_tx\" SITE \"$tx\";"
  echo "IOBUF PORT \"uart_tx\" IO_TYPE=LVCMOS33;"
  echo "LOCATE COMP \"uart_rx\" SITE \"$rx\";"
  echo "IOBUF PORT \"uart_rx\" IO_TYPE=LVCMOS33 PULLMODE=UP;"
  if $oled; then
    # J1 pins 1, 2, 3, 5, 6; pin 4 is ground.
    for pair in din:C4 clk:D4 cs_n:E4 dc:D3 rst_n:F5; do
      echo "LOCATE COMP \"oled_${pair%:*}\" SITE \"${pair#*:}\";"
      echo "IOBUF PORT \"oled_${pair%:*}\" IO_TYPE=LVCMOS33;"
    done
  fi
  if [ "$led" != - ]; then
    echo "LOCATE COMP \"led_n\" SITE \"$led\";"
    echo "IOBUF PORT \"led_n\" IO_TYPE=LVCMOS33;"
  fi
} > "$OUT/board.lpf"

cd "$OUT"
yosys -q -l yosys.log -p "read_verilog SuroColorlight.v; synth_ecp5 -top SuroColorlight -json surosoc.json"
nextpnr-ecp5 --"$size" --package "$pkg" --speed "$speed" --lpf board.lpf --json surosoc.json \
  --textcfg surosoc.config > nextpnr.log 2>&1 || { tail -30 nextpnr.log; exit 1; }
ecppack --compress --input surosoc.config --bit surosoc.bit

awk '/Device utilisation/ { f = 1 } f && /TRELLIS_(COMB|FF|IO):|DP16KD:/' nextpnr.log | head -4
grep "Max frequency" nextpnr.log | tail -1
echo "bitstream: $OUT/surosoc.bit"

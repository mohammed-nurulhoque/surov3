#!/usr/bin/env bash
# Colorlight 5A-75B v8.2 + Waveshare SSD1315. No persistent writes to either board.
set -euo pipefail
cd "$(dirname "$0")/../.."
source env.sh
out=build/fpga/colorlight-5a-75b-v8.2-rv32e-zmmul-oled
bridge=build/fpga/esp32s3
loader=(openFPGALoader -c esp32s3 --freq "${JTAG_HZ:-2000000}")
case "${1:-build}" in
  build) scripts/fpga/colorlight.sh oled ;;
  detect) "${loader[@]}" --detect ;;
  load) "${loader[@]}" "$out/surosoc.bit" ;;
  test)
    cd "$out"
    verilator --binary --timing -j 4 -Wno-WIDTHTRUNC --top-module oled_tb \
      SuroColorlight.v ../../../hw/tb/oled_tb.sv
    obj_dir/Voled_tb
    ;;
  bridge)
    # Prepare only. Installing this replaces any existing ESP application.
    python3 -m venv "$bridge/venv"
    "$bridge/venv/bin/python" -m pip install 'esptool==4.8.1'
    cd "$bridge"
    curl -fsSL https://raw.githubusercontent.com/emard/esp32s3-jtag/master/binary/esp32s3-jtag.ino.merged.bin.gz -o bridge.bin.gz
    [[ $(git hash-object bridge.bin.gz) == 41fe8a9a0b1d316e49777c1e46205b95de8dff34 ]] ||
      { echo "Upstream bridge image changed; verify it before use." >&2; exit 1; }
    gzip -dc bridge.bin.gz > bridge.bin
    venv/bin/python -m esptool --chip esp32s3 image_info bridge.bin
    ;;
  *) echo "usage: bash scripts/fpga/oled.sh [build|test|bridge|detect|load]" >&2; exit 2 ;;
esac

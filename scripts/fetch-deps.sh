#!/usr/bin/env bash
# Populate third_party/: riscv-tests (ISA tests + Dhrystone), reference cores for the
# area/timing comparison, and the Nangate45 liberty used for ASIC estimates.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
TP="$ROOT/third_party"
mkdir -p "$TP/refcores" "$TP/lib"
cd "$TP"

RISCV_TESTS_REV=5cb0e0fb635eb5d5507850b5b7b9aaf807bc9040
if [ ! -d riscv-tests ]; then
  git clone https://github.com/riscv-software-src/riscv-tests.git
  git -C riscv-tests checkout -q "$RISCV_TESTS_REV"
  git -C riscv-tests submodule update --init env
fi

RISCV_FORMAL_REV=c992aa61fdfe0846c5ed90324c596202a1c69b76
if [ ! -d riscv-formal ]; then
  git clone https://github.com/YosysHQ/riscv-formal.git
  git -C riscv-formal checkout -q "$RISCV_FORMAL_REV"
fi

if [ ! -d coremark ]; then
  curl -sfL https://codeload.github.com/eembc/coremark/tar.gz/refs/heads/main | tar xz
  mv coremark-main coremark
fi

# Optional workloads for scripts/perf/mul.py. Keep the upstream verification
# routines and their inputs together at the Embench-IoT 1.0 release.
EMBENCH_REV=0466a18e4f6b47e19598d7c6ba72916d54b68f65
if [ "${1:-}" = --embench ] && [ ! -d embench-iot ]; then
  curl -sfL "https://codeload.github.com/embench/embench-iot/tar.gz/$EMBENCH_REV" | tar xz
  mv "embench-iot-$EMBENCH_REV" embench-iot
fi

cd refcores
if [ "${1:-}" = --machine ]; then
  fetch_core() {
    if [ ! -d "$1" ]; then
      git init -q "$1"
      git -C "$1" remote add origin "https://github.com/$2.git"
      git -C "$1" fetch --depth 1 origin "$3"
      git -C "$1" checkout -q --detach FETCH_HEAD
    fi
  }
  fetch_core cve2 openhwfoundation/cve2 48e6c278868278fe24e8f7d7bfd7a1dff4d10e8e
  fetch_core hazard-stock Wren6991/Hazard3 8af992930f71a69b0e06c38734c1094f41a05ca0
  fetch_core ibex-stock lowRISC/ibex refs/tags/v2.1.0:refs/tags/v2.1.0
fi
[ -f picorv32.v ] || curl -sfL -o picorv32.v https://raw.githubusercontent.com/YosysHQ/picorv32/main/picorv32.v
[ -f femtorv32_quark.v ] || curl -sfL -o femtorv32_quark.v \
  https://raw.githubusercontent.com/BrunoLevy/learn-fpga/master/FemtoRV/RTL/PROCESSOR/femtorv32_quark.v
[ -f VexRiscv_Min.v ] || curl -sfL -o VexRiscv_Min.v \
  https://raw.githubusercontent.com/litex-hub/pythondata-cpu-vexriscv/master/pythondata_cpu_vexriscv/verilog/VexRiscv_Min.v
if [ ! -d serv ]; then
  curl -sfL https://codeload.github.com/olofk/serv/tar.gz/refs/heads/main | tar xz
  mv serv-main serv
fi

cd ../lib
[ -f NangateOpenCellLibrary_typical.lib ] || curl -sfL -o NangateOpenCellLibrary_typical.lib \
  https://raw.githubusercontent.com/mohammed-nurulhoque/surov/master/hw/lib/NangateOpenCellLibrary_typical.lib
echo "third_party ready"

# Getting started

Tools: JDK 21, sbt, Verilator, [OSS CAD Suite](https://github.com/YosysHQ/oss-cad-suite-build) (Yosys, nextpnr), and a RISC-V GCC with newlib ([xPack riscv-none-elf-gcc](https://github.com/xpack-dev-tools/riscv-none-elf-gcc-xpack)). `env.sh` finds them (defaults: Homebrew `openjdk@21`, `~/tools/oss-cad-suite`, `~/tools/xpack-riscv-none-elf-gcc-*`; override with `JAVA_HOME`, `OSS_CAD_SUITE`, `RISCV_GCC_HOME`).

```bash
source env.sh
scripts/fetch-deps.sh                 # riscv-tests, reference cores, Nangate45 liberty -> third_party/
scripts/run-isa-tests.sh              # both ISA matrices
XLEN=64 scripts/run-isa-tests.sh      # RV64 only; use XLEN=32 for RV32 only
scripts/bench.sh                      # Dhrystone over configurations -> build/bench/results.csv
scripts/synth/compare.sh              # area/timing vs. reference cores -> build/synth/results.csv
scripts/perf/run-perf.sh              # Dhrystone/CoreMark on all cores, same binary per ISA and memory model
scripts/fetch-deps.sh --embench       # optional Embench-IoT sources for the multiplier study
python3 scripts/perf/mul.py           # RV32E software vs. Zmmul + operand profiles; --isa rv32i for I
scripts/perf/power.sh                 # gate-level activity + OpenSTA power (needs OpenSTA, see below)
scripts/formal/riscv-formal.sh        # all configurations (DEPTH=20 by default)
DEPTH=12 scripts/formal/riscv-formal.sh forward rv64_forward  # rd -> rs1 bypass
DEPTH=14 scripts/formal/riscv-formal.sh rv64_zba  # RV64I + Zba only
scripts/formal/rvfi-equiv.sh          # proves the --rvfi build equals the normal build
scripts/formal/cex.py <check-dir>     # retired instructions of a failing proof's counterexample
```

`power.sh` uses [OpenSTA](https://github.com/parallaxsw/OpenSTA) (`STA=/path/to/sta`, default `~/tools/opensta-build/sta`). On macOS: `brew install tcl-tk swig bison flex eigen`, build [CUDD](https://github.com/ivmai/cudd) 3.0, then configure OpenSTA with CMake (`-DCUDD_DIR=...` and the keg-only Homebrew `bison`/`flex` paths).

`scripts/sim.sh` runs any main class from the compiled classpath without sbt startup cost:

```bash
make -C sw dhrystone ARCH=rv32i_zicsr_zba
scripts/sim.sh --syncRF=false --zba=true build/sw/bench/dhrystone-rv32i_zicsr_zba.elf
scripts/sim.sh --main=surov3.Surov3CoreVerilog --syncRF=true --out=build/gen/mycore   # Verilog
scripts/sim.sh --main=surov3.Surov3CoreVerilog --xlen=64 --regCount=16 --out=build/gen/rv64e
```

The default core, `make -C sw` firmware architecture and `scripts/bench.sh` enable
Zmmul. For a software multiply baseline, pass `--zmmul=false` to the generator
and omit `_zmmul` from `ARCH`. Use `make -B` when changing SoC firmware flags.
The cross-core performance and synthesis scripts pin their named baseline
variants explicitly, as do the base-ISA formal checks.

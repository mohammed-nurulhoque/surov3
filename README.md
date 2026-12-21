# SuroV3: A Tiny Configurable RISC-V Core (SpinalHDL)

SuroV3 is a compact, parameterizable RV32I/E and RV64I/E core written in SpinalHDL. This project is a successor to the SystemVerilog-based [Suro-V](https://github.com/mohammed-nurulhoque/surov) core.

SuroV3 introduces a thin abstraction layer for the instruction definitions (Check out [InstImpl.scala](hw/spinal/surov3/InstImpl.scala)) (kind of like stageables in VexRiscv, but simpler). Each instruction is microcode over up to three stages that share one ALU (adder + 3-bit/cycle shifter) and one register-file port.

## Running on a Colorlight 5A-75B v8.2

[![SuroV3 rendering rotating cubes, a mountain sunset and a trefoil knot on a 128×64 OLED](docs/colorlight-oled.gif)](docs/colorlight-oled.mp4)

At 25 MHz, SuroV3 (RV32E + Zmmul) renders all three scenes in software using 16 KiB of on-chip RAM. The OLED counter reports **39–40 FPS** with a 40 FPS cap. The FPGA's SPI serializer sends the pixels; the ESP32-S3 is the JTAG programmer.

[Full recording (31 s, MP4)](docs/colorlight-oled.mp4) · [Firmware](sw/soc/oled.c) · [Wiring and build instructions](docs/colorlight-oled.md)

## Features

- RV32I (default), RV32E, RV64I or RV64E, cycle/instret counters, Zifencei and optional Zba and Zmmul. RV64 includes the sign-extending W operations, 6-bit shift amounts, LD/SD and LWU. E builds have only x0–x15; reserved upper-register encodings are not checked.
- [Iterative Zmmul](docs/zmmul.md): radix-4 Booth with a dedicated add/subtract path and one early exit. On RV32, `MUL` takes 11 cycles when `rs1` fits signed 16 bits, otherwise 19. Compile for e.g. `rv32e_zmmul`; division and remainder are still software operations.
- Optional machine mode (`enableTraps`): Zicsr, `mstatus/mie/mip/mtvec/mepc/mcause/mscratch/misa`, ECALL/EBREAK/MRET/WFI, illegal-instruction traps (undefined opcodes, unknown SYSTEM encodings, unimplemented or read-only CSR writes), timer/external/software interrupts. Not implemented: misaligned-access traps, reserved funct3/funct7 encodings of defined opcodes as illegal, PMP, debug triggers, writable counters. Without traps, undefined opcodes have no effect and raise the `trap` output.
- The ISA matrix runs [riscv-tests](https://github.com/riscv-software-src/riscv-tests) integer, Zba and multiply suites, plus stock `env/p` integer and supported machine tests on I builds with traps. E builds assemble with the E ISA to catch accidental use of x16–x31. Directed tests cover 1,000 multiply input pairs per width, illegal M encodings, RV64I/E traps and CSRs at `0x8000000000001000`, and self-modifying code with a store and `FENCE.I` in the same issue group. In total: 1,112 runs across 24 RV32 configurations and 1,102 across 20 RV64 configurations.
- Bounded [riscv-formal](https://github.com/YosysHQ/riscv-formal) checks through `--rvfi`: instruction models and register/PC/ordering consistency for RV32I + Zba (20 cycles from reset) and RV64I + Zba (14 cycles). These bounds do not cover every long shift. With RV32 traps and random interrupts, checks also cover the all-zero illegal instruction and retirement within 35 cycles. Formal builds use `x0Guard`, arbitrary initial register contents and aligned accesses and control transfers. A separate RV32 equivalence check compares the core with and without RVFI instrumentation.
- **SuroSoc**: core + RAM + UART + GPIO + CLINT-style timer, a cycle-accurate testbench, and bitstream builds for [iCEBreaker](https://1bitsquared.com/products/icebreaker) and Colorlight.

**Parameters** (`SurovConfig`, also accepted as `--name=value` by all tools):

| Parameter | Option | Default | |
|---|---|---|---|
| `xlen` | `--xlen` | 32 | 32 or 64 (PC, GPRs and data bus) |
| `issueWidth` | `--issueWidth` | 1 | 1, 2 or 4 (aligned issue groups; area-expensive) |
| `regCount` | `--regCount` | 32 | 32 (I) or 16 (E), independent of XLEN |
| `enableDualPort` | `--dualPort` | false | second RF read port |
| `syncRF` | `--syncRF` | true | synchronous (block RAM) or asynchronous (LUT RAM) RF reads |
| `enableZba` | `--zba` | false | sh1add/sh2add/sh3add; RV64 also supports add.uw, sh{1,2,3}add.uw and slli.uw |
| `enableZmmul` | `--zmmul` | false | mul, mulh, mulhsu, mulhu and RV64 mulw |
| `enableCounters` | `--counters` | true | 64-bit cycle/instret (128 flops) |
| `x0Guard` | `--x0Guard` | false | mask x0 reads instead of relying on RF initialization (ASIC) |
| `resetVector` | `--resetVector` | 0x1000 | |
| `enableTraps` | `--traps` | false | machine mode (issueWidth = 1 only) |
| `rvfi` | `--rvfi` | false | RISC-V Formal Interface trace port (issueWidth = 1 only) |

## Getting started

Tools: JDK 21, sbt, Verilator, [OSS CAD Suite](https://github.com/YosysHQ/oss-cad-suite-build) (Yosys, nextpnr), and a RISC-V GCC with newlib ([xPack riscv-none-elf-gcc](https://github.com/xpack-dev-tools/riscv-none-elf-gcc-xpack)). `env.sh` finds them (defaults: Homebrew `openjdk@21`, `~/tools/oss-cad-suite`, `~/tools/xpack-riscv-none-elf-gcc-*`; override with `JAVA_HOME`, `OSS_CAD_SUITE`, `RISCV_GCC_HOME`).

```bash
source env.sh
scripts/fetch-deps.sh                 # riscv-tests, reference cores, Nangate45 liberty -> third_party/
scripts/run-isa-tests.sh              # both ISA matrices
XLEN=64 scripts/run-isa-tests.sh      # RV64 only; use XLEN=32 for RV32 only
scripts/bench.sh                      # Dhrystone over configurations -> build/bench/results.csv
scripts/synth/compare.sh              # area/timing vs. reference cores -> build/synth/results.csv
scripts/perf/run-perf.sh              # Dhrystone/CoreMark on all cores, same binary and memory model
scripts/fetch-deps.sh --embench       # optional Embench-IoT sources for the multiplier study
python3 scripts/perf/mul.py           # RV32E software vs. Zmmul + operand profiles; --isa rv32i for I
scripts/perf/power.sh                 # gate-level activity + OpenSTA power (needs OpenSTA, see below)
scripts/formal/riscv-formal.sh        # 5 configurations (DEPTH=20 by default)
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

**Core ports:** each instruction remains 32 bits, so the fetch port is `32 × issueWidth` bits. The data port is XLEN bits. Both ports use word indices in units of their own port width. RV64 `dmemIF.wmask` selects byte lanes on reads as well as writes, so MMIO can distinguish adjacent 32-bit registers.

**Simulation** (`Surov3CoreSim`): RAM has 16K lines of `max(4 × issueWidth, XLEN / 8)` bytes each (64 KiB at single-issue RV32, 128 KiB at single-issue RV64). Link programs at the reset vector; see `sw/common/link.ld`. Programs exit and print through ECALL with the syscall number in `a5` (E has no `a7`): `exit` (93) and `write` (64); `sw/common/syscalls.c` provides the newlib stubs. With `--traps=true`, ECALL enters the trap handler instead and tests end through riscv-tests' `tohost` store. `--trace` writes a per-cycle JSON log for `Surov3TraceTui`, `--wave` dumps FST waves.

## SuroSoc

| Address | |
|---|---|
| `0x0000_0000` | RAM (instructions + data, 4 KB default), reset vector |
| `0x1000_0000` | UART data (W: TX byte; R: RX byte, bit 31 = empty) |
| `0x1000_0004` | UART status (bit 0: TX ready, bit 1: RX available) |
| `0x1000_0008` / `0C` | GPIO out / in |
| `0x1000_0010` / `14` | `mtime` low / high |
| `0x1000_0018` / `1C` | `mtimecmp` low / high (drives the machine timer interrupt) |
| `0x1000_0020` | simulation exit code (no effect in hardware) |

```bash
make -C sw soc PROG=hello             # sw/soc/hello.c -> build/sw/soc/hello{,_sim}.elf
scripts/sim.sh --main=surov3.soc.SuroSocSim build/sw/soc/hello_sim.elf    # UART output on stdout
scripts/fpga/icebreaker.sh hello      # -> build/fpga/icebreaker/surosoc.bin (iceprog to flash)

make -B -C sw soc ARCH=rv64e_zicsr PROG=irq BUILD="$PWD/build/sw/rv64e"
scripts/sim.sh --main=surov3.soc.SuroSocSim --xlen=64 --regCount=16 build/sw/rv64e/soc/irq_sim.elf
```

The SoC demos use 32-bit MMIO registers on both widths. `ARCH=rv64i_zicsr` selects LP64; `ARCH=rv64e_zicsr` selects LP64E. xPack GCC 15.2 accepts LP64E with a deprecation warning but lacks matching runtime libraries. The freestanding `hello` and `irq` demos avoid those helpers; newlib benchmarks require matching libraries.

`sw/soc/irq.c` exercises timer interrupts and ECALL exceptions. Before the ALU timing changes, the iCEBreaker SoC used 54% of the UP5K (2876 LCs, 18 BRAMs) and closed at 16.5 MHz against the 12 MHz oscillator.

### Colorlight (ECP5)

**5A-75B v8.2 graphics demo:** [Waveshare OLED wiring, ESP32-S3 JTAG and quick start](docs/colorlight-oled.md).
Run `bash scripts/fpga/oled.sh build` for the RV32E + Zmmul bitstream. This demo reserves KEY+ for scene selection; leave ESP GPIO43 disconnected.

`scripts/fpga/colorlight.sh` builds for the Colorlight 5A-75B (`BOARD=5a-75b-v6.1|v7.0|v8.0|v8.2`), 5A-75E (`5a-75e-v6.0|v7.1|v8.2`) and the i5/i9 modules (`i5-v7.0`, `i9-v7.2`); use the model and revision printed on the PCB. Pins follow [litex-boards](https://github.com/litex-hub/litex-boards). The SoC runs from the 25 MHz oscillator with 16 KB of RAM (`RAM=`), and the program is part of the bitstream. On the 5A-75B v8.0, the default RV32I `hello` build uses 3354 `TRELLIS_COMB` cells, 854 FFs and 16 of 56 block RAMs. Median post-route Fmax rose from 55.45 to 68.09 MHz with the ALU changes (nextpnr seeds 1–13); the oscillator is unchanged.

```bash
BOARD=5a-75b-v8.0 scripts/fpga/colorlight.sh hello   # -> build/fpga/colorlight-5a-75b-v8.0/surosoc.bit
openFPGALoader -c esp32s3 build/fpga/colorlight-5a-75b-v8.0/surosoc.bit       # SRAM; -f writes the SPI flash
ISA=rv64e BOARD=5a-75b-v8.0 scripts/fpga/colorlight.sh hello  # -> build/fpga/colorlight-5a-75b-v8.0-rv64e/surosoc.bit
```

`ISA=rv32i` (default), `rv32e`, `rv64i` or `rv64e` selects both CPU and firmware. Before the ALU changes, nextpnr reported 49.52 MHz for RV64I and 49.92 MHz for RV64E on the 5A-75B v8.0 with `hello` and 16 KiB RAM. These are post-route estimates, not measurements on a board.

The 5A-75B/E have no USB and their connector pins are buffered outputs, so the UART (115200 8N1) uses the two plain FPGA pins on header J19: the SoC transmits on DATA_LED- (the user-LED pin) and receives on KEY+ (the button pin). An ESP32-S3 running [esp32s3-jtag](https://github.com/emard/esp32s3-jtag) provides both the JTAG cable (openFPGALoader's `esp32s3`) and a USB serial port:

| ESP32-S3 | Colorlight |
|---|---|
| GPIO1 / GPIO2 / GPIO3 | JTAG TCK / TMS / TDI |
| GPIO4 | JTAG TDO |
| GPIO44 (RX) | J19 DATA_LED- (SoC TX) |
| GPIO43 (TX) | J19 KEY+ (SoC RX) |
| GND | GND |

Open the serial port before loading the bitstream: `hello` prints its greeting once after configuration, then echoes what you type.

## RV32 results

### Dhrystone (`scripts/bench.sh`, GCC 15.2 `-O3`, newlib-nano, 200 runs)

| Config | CPI | DMIPS/MHz |
|--------|-----|-----------|
| w1_r32_sp_async | 2.490 | 0.557 |
| w1_r32_sp_sync | 2.637 | 0.526 |
| w1_r32_dp_async | 2.361 | 0.588 |
| w1_r32_dp_sync | 2.507 | 0.554 |
| w1_r32_sp_async_zba | 2.511 | 0.560 |
| w1_r16_sp_async (RV32E) | 2.495 | 0.535 |
| w1_r16_sp_sync_zba (RV32E) | 2.671 | 0.507 |
| w2_r32_dp_sync_zba | 1.916 | 0.733 |
| w4_r32_dp_sync_zba | 1.644 | 0.854 |

Config naming: `w{issueWidth}_r{regCount}_{sp|dp}_{async|sync}[_zba][_zmmul]`. About 410 instructions per Dhrystone iteration on RV32I, including software multiply/divide. These results predate Zmmul; see the [six-way multiplier comparison and workload profiles](docs/zmmul.md) for measurements with hardware multiply.

### Area and timing (`scripts/synth/compare.sh`)

Timing changes relative to [0e83fb2](https://github.com/mohammed-nurulhoque/surov3/commit/0e83fb2), single issue, synchronous single-port RF, counters off. Fmax is the median across nextpnr seeds 1–13 on ECP5-25F and 1–5 on iCE40 UP5K. Yosys cell counts exclude the three-pin timing wrapper.

- RV32E: 65.56 → **86.66 MHz** on ECP5 (1588 → 1650 LUT4, 227 → 204 FF); 17.77 → 21.43 MHz on UP5K.
- RV32E + Zmmul: 65.29 → **86.81 MHz** on ECP5 (2254 → 1847 LUT4, 234 → 241 FF); 18.27 → 21.89 MHz on UP5K.

On RV32E + Zmmul, bypassing the result mux for addresses and isolating shifter feedback reached 70.22 MHz on ECP5. Selecting operands by stage made the biggest difference (83.07 MHz): the ALU now computes branch targets in S1 and synchronous store addresses in S2. Registered controls and flatter writeback reached 87.14 MHz. A separate branch comparator added 15 carry cells for 87.01 MHz, so branches still share the adder. The last change, [Booth digit predecode](docs/zmmul.md#timing-follow-up), targets ASIC timing. None of these changes adds instruction cycles.

The cross-core comparisons below predate these changes. All cores include their register file and use the same flow. ASIC: Yosys + ABC on Nangate45 (cell area; delay = ABC critical path after buffering, no wires). FPGA: Yosys cell counts; Fmax from nextpnr through the timing wrapper.

| Core | µm² | delay | iCE40 LUT/FF/BRAM | iCE40 MHz | ECP5 MHz | Xilinx-7 LUT/FF |
|---|---|---|---|---|---|---|
| surov3 sync | 15952 | 1.04 ns | 1376/395/2 | 16.3 | 65.3 | 873/357 |
| surov3 sync, no counters | 14053 | 1.04 ns | 1211/265/2 | 18.2 | 66.0 | 895/227 |
| surov3 sync, no counters, x0Guard | 13670 | 1.05 ns | 1158/266/2 | 17.1 | 62.8 | 928/228 |
| surov3 RV32E sync, no counters | 9407 | 1.02 ns | 1177/264/2 | 17.1 | 70.4 | 875/227 |
| surov3 sync + traps | 17626 | 1.11 ns | 1970/501/2 | 17.4 | 66.1 | 1194/463 |
| PicoRV32 (small config) | 16268 | 0.87 ns | 1258/461/4 | 29.8 | 99.8 | 812/437 |
| FemtoRV32 Quark | 13870 | 0.98 ns | 814/126/4 | 22.6 | 86.8 | 554/191 |
| SERV (bit-serial) | 12285 | 0.43 ns | 280/182/1 | 33.1 | 79.7 | 264/185 |
| VexRiscv (LiteX "min") | 19598 | 0.93 ns | 1444/856/4 | 22.0 | 93.8 | 1061/857 |

### Performance, energy and area on a common testbench

`scripts/perf/run-perf.sh` runs the same Dhrystone and CoreMark binaries on every core in `hw/tb/perf_tb.sv` (64 KB RAM, reads return data the cycle after the request; cores with separate instruction/data buses get one port each). `scripts/perf/power.sh` synthesizes each core to Nangate45 gates, simulates the gate netlist on Dhrystone, and runs OpenSTA `report_power` with the recorded switching activity (core + flop register file, typical corner, no wire parasitics or clock gating; memory excluded) at 100 MHz and at 900 MHz, the highest clock every core reaches by the ABC estimate. surov3 rows are built without counters (the testbench provides the cycle count); FemtoRV32 includes its 32-bit cycle counter.

| Core | ISA | µm² | DMIPS/MHz | CoreMark/MHz | DMIPS/mW @ 100 MHz | DMIPS/mW @ 900 MHz | memory reads / Dhrystone |
|---|---|---|---|---|---|---|---|
| surov3 async RF | RV32I | 13179 | 0.525 | 0.519 | 37.7 | 45.3 | 625 |
| surov3 sync RF | RV32I | 14100 | 0.496 | 0.516 | 34.5 | 41.8 | 625 |
| surov3 dual-port async | RV32I | 15434 | 0.556 | 0.564 | 36.3 | 44.5 | 625 |
| FemtoRV32 Quark | RV32I | 13870 | 0.377 | 0.365 | 30.9 | 38.6 | 538 |
| VexRiscv (LiteX "min") | RV32I | 19598 | 0.419 | 0.394 | 21.4 | 25.9 | 598 |
| PicoRV32 (small config) | RV32I | 16267 | 0.238 | 0.261 | 15.8 | 19.5 | 567 |
| SERV (bit-serial) | RV32I | 12285 | 0.023 | 0.024 | 1.6 | 1.9 | 538 |
| surov3 async RF | RV32E | 8723 | 0.506 | 0.488 | 57.3 | 69.8 | 650 |
| surov3 sync RF | RV32E | 9573 | 0.477 | 0.481 | 49.7 | 60.6 | 650 |

RV32E rows run RV32E builds of the same benchmarks. Leakage is ~20% of power at 100 MHz and ~3% at 900 MHz, which is the whole difference between the two DMIPS/mW columns.

On ASIC area, surov3 is on the Pareto front for both performance per MHz and energy per benchmark: it dominates FemtoRV32, PicoRV32 and VexRiscv, and only SERV is smaller. Its per-clock lead (1.3x FemtoRV32, 2.1x PicoRV32) also outweighs its slower clock, so it delivers the most DMIPS per mm² of this set at each core's own Fmax. Counting memory too, it stays below FemtoRV32's energy per benchmark unless an SRAM read costs more than ~38 pJ (async RF) / ~22 pJ (sync RF). On FPGAs FemtoRV32 remains the most LUT-efficient core.

## Roadmap

* Keep `mepc/mtvec/mscratch/mcause` in spare register-file entries and execute CSR set/clear on the ALU, to make machine mode nearly free on block-RAM FPGAs.
* Single-port memory: with one instruction fetch per group, instruction and data accesses never fall in the same cycle at `issueWidth = 1`; holding the prefetched word in a register (e.g. `ir2`) would let both share one SRAM/SPRAM port.
* Memory-port handshake (wait states) for external memory and XIP flash; Wishbone/AXI-Lite bridges for LiteX and other SoC frameworks.
* C extension for code density.
* Misaligned load/store and instruction-address exceptions (with traps), which would drop the formal assumption above and fix rv32mi `ma_addr`/`ma_fetch`; RVFI CSR outputs for riscv-formal's CSR checks; random-initialized RF in simulation to exercise `x0Guard`.

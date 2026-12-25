# SuroV3: a tiny configurable RISC-V core

The [single-issue RV32E + Zmmul build](#rv32e-power-and-performance) reaches **1.474 CoreMark/MHz** in simulation with one register-file port and an iterative multiplier. It maps to **12.91 kGE** in Nangate45, or **15.34 kGE with machine-mode traps**.

SuroV3, the successor to [Suro-V](https://github.com/mohammed-nurulhoque/surov), is a multicycle RISC-V core written in [SpinalHDL](https://github.com/SpinalHDL/SpinalHDL). The default **RV32I + Zmmul** core shares an ALU and a synchronous, single-read-port register file across three stages. Select RV32E, RV64I or RV64E, or disable hardware multiply with `--zmmul=false`. Division and remainder stay in software.

## Running on a Colorlight 5A-75B v8.2

[![SuroV3 rendering rotating cubes, a mountain sunset and a trefoil knot on a 128×64 OLED](docs/colorlight-oled.gif)](docs/colorlight-oled.mp4)

At 25 MHz, SuroV3 (RV32E + Zmmul) renders all three scenes in software using 16 KiB of on-chip RAM. The OLED counter reports **39–40 FPS** with a 40 FPS cap. The FPGA's SPI serializer sends the pixels; the ESP32-S3 is the JTAG programmer.

[Full recording (31 s, MP4)](docs/colorlight-oled.mp4) · [Firmware](sw/soc/oled.c) · [Wiring and build instructions](docs/colorlight-oled.md)

## RV32E power and performance

We compared 15 RV32E configurations of SuroV3, PicoRV32, Hazard3, Ibex and CV32E20 in Nangate45. For every target from **0.5 to 1.798 CoreMark/MHz**, the smallest core in this comparison that met it was a SuroV3.

- **Single issue:** With forwarding and a full barrel shifter, the build without a multiplier reaches 0.613 CoreMark/MHz in 11.10 kGE. The 12.91 kGE Zmmul build leads this comparison in both CoreMark/MHz per kGE and estimated CoreMark/mW (139.9 at 100 MHz).
- **With traps:** At 15.34 kGE, SuroV3 is 19% smaller than the smallest reference core with machine traps, Hazard3 without M (18.96 kGE). At the same clock speed, Hazard3 wins on Dhrystone and the 19-kernel Embench geomean.
- **[Two-wide issue](docs/nangate45.md#two-wide-surov3):** The two slots share one multiplier. Forwarding within a pair gives 1.696 CoreMark/MHz in 21.17 kGE. Adding forwarding between pairs raises that to 1.798 in 23.35 kGE but [lowers the estimated maximum clock speed](docs/benchmarks.md#two-wide-forwarding-and-multiplier-sharing) from 665 to 614 MHz.

Red rings mark cores without machine-mode traps, including both two-wide builds, which require 64-bit instruction fetches. All plotted SuroV3 builds omit counters. The benchmarks use neither compressed instructions nor hardware division, even on cores that support them.

![CoreMark/MHz and DMIPS/MHz by core area in kGE](docs/nangate45-area.svg)

![Power and throughput per milliwatt on both workloads](docs/nangate45-power.svg)

![Embench-IoT geomean and throughput per kGE relative to Ibex micro](docs/nangate45-embench.svg)

*Simulated results, not official scores. CoreMark ran for two CRC-checked iterations. Each core gets the faster of GCC 15.2 and Clang 23.1.8 (`-O3`) per benchmark, with one compiler for the entire Embench suite. Power follows the selected binary. Area and 100 MHz power estimates cover the core and flop register file before layout, excluding the one-cycle memory.* [Method and raw results](docs/nangate45.md)

## Quick start

To step through assembly in a browser, run `python3 -m http.server 8033 --bind 127.0.0.1 --directory web/datapath` and open [the datapath explorer](http://127.0.0.1:8033/). This standalone teaching model follows the single-issue RV32I + Zmmul core with a synchronous register file. No toolchain is needed. See [embedding and tests](web/datapath/README.md).

Install JDK 21 and sbt, then generate Verilog:

```bash
source env.sh
scripts/sim.sh --main=surov3.Surov3CoreVerilog --out=build/gen/mycore
```

[Core and ISA options](docs/core.md) · [Toolchain and tests](docs/tools.md) · [SoC and FPGA builds](docs/soc.md) · [Multiplier design](docs/zmmul.md) · [Timing and benchmarks](docs/benchmarks.md)

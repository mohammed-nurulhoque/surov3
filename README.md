# SuroV3: a tiny configurable RISC-V core

SuroV3 is a [SpinalHDL](https://github.com/SpinalHDL/SpinalHDL) successor to [Suro-V](https://github.com/mohammed-nurulhoque/surov). The default **RV32I + Zmmul** core shares an ALU and a synchronous, single-read-port register file across three stages. Select RV32E, RV64I or RV64E, or disable hardware multiply with `--zmmul=false`. Division and remainder stay in software.

## Running on a Colorlight 5A-75B v8.2

[![SuroV3 rendering rotating cubes, a mountain sunset and a trefoil knot on a 128×64 OLED](docs/colorlight-oled.gif)](docs/colorlight-oled.mp4)

At 25 MHz, SuroV3 (RV32E + Zmmul) renders all three scenes in software using 16 KiB of on-chip RAM. The OLED counter reports **39–40 FPS** with a 40 FPS cap. The FPGA's SPI serializer sends the pixels; the ESP32-S3 is the JTAG programmer.

[Full recording (31 s, MP4)](docs/colorlight-oled.mp4) · [Firmware](sw/soc/oled.c) · [Wiring and build instructions](docs/colorlight-oled.md)

## Power and performance

On RV32E with a synchronous register file, Zmmul adds **13.8% cell area** and delivers **2.29× CoreMark throughput** but only **1.02× Dhrystone throughput** versus software multiply.

![CoreMark and Dhrystone throughput by cell area at 100 MHz](docs/nangate45-area.svg)

![Power and throughput per milliwatt on both workloads](docs/nangate45-power.svg)

Nangate45 estimates at 100 MHz, core + register file only. Different ISAs use different binaries. The short CoreMark simulation is not a reportable score. [Measurement details and data](docs/nangate45.md)

## Quick start

Install JDK 21 and sbt, then generate Verilog:

```bash
source env.sh
scripts/sim.sh --main=surov3.Surov3CoreVerilog --out=build/gen/mycore
```

[Core and ISA options](docs/core.md) · [Toolchain and tests](docs/tools.md) · [SoC and FPGA builds](docs/soc.md) · [Multiplier design](docs/zmmul.md) · [Timing and benchmarks](docs/benchmarks.md)

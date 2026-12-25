# RV32 results

## Embench-IoT 1.0 across RV32E cores

![Best whole-suite geomean and throughput per kGE relative to Ibex micro](nangate45-embench.svg)

Each configuration runs all 19 kernels under both GCC 15.2 and Clang 23.1.8
at `-O3`. The bars use the faster **complete suite**, normalized to Ibex
micro's faster suite. [Per-kernel cycles](embench.csv) · [Method and other charts](nangate45.md)

## Two-wide forwarding and multiplier sharing

RV32E + Zmmul, full barrel, one synchronous RF port per slot, `x0Guard`,
no traps or counters. Each compiler's binaries are identical across designs.
The 64 KiB testbench returns one aligned issue group per fetch in one cycle;
the data port stays 32 bits. These short simulations use Clang 23.1.8
`-mtune=surov3` for CoreMark (two CRC-checked iterations), GCC 15.2 for
Dhrystone (100 iterations) and GCC for the faster whole 19-kernel Embench
suite. They are not official benchmark scores.

- Plain two-wide scores 1.559 CoreMark/MHz and 0.640 DMIPS/MHz.
  [Local forwarding](core.md) alone reaches 1.696 and 0.657; next-group
  forwarding alone reaches 1.650 and 0.657. Together they reach **1.798
  and 0.674**. Four-wide without forwarding reaches 1.703 and 0.735.
  Local forwarding saves one cycle per accepted read on Clang CoreMark
  (1,282,683 → 1,179,561 cycles). Adding next-group forwarding saves
  67,258 more cycles from 125,059 forwarded operands: the other slot can
  still determine when the group finishes.
- [Sharing one multiplier](zmmul.md#two-wide-multiplier-sharing) changes
  neither control benchmark. With both bypasses, Embench gains 9.36% over
  plain two-wide at equal clocks with private multipliers, 8.90% with one.
  Only `edn` (+7.20% cycles) and `aha-mont64` (+0.93%) slow down on GCC
  when sharing, costing 0.41% on the geomean.
- Nangate45 typical, core plus flop RF, no RAM or wiring: plain two-wide
  maps to 21.188 kGE. Local bypass plus sharing costs 21.166 kGE and gains
  8.74% on CoreMark/MHz and 4.25% on Embench. Adding next-group forwarding
  speeds up all 19 kernels (geomean +4.46%) but raises area to 23.355 kGE
  and lowers the OpenSTA estimate from 665 to 614 MHz. The longest path
  now runs from slot 0's stage register to slot 1's `r1`. At each design's
  estimated maximum clock, adding this bypass reduces CoreMark by 2.1%.
- ECP5-25F speed grade 7: plain two-wide uses 7,171 LUT4 at 54.45 MHz,
  local plus shared uses 6,615 at 55.92 MHz, and all three options use
  6,379 at 47.59 MHz. LUT4 counts exclude the wrapper. Frequencies are
  nextpnr medians across seeds 1–5 with registered I/O, not SoC measurements.

After `source env.sh` and `scripts/fetch-deps.sh --embench`, run
`python3 scripts/perf/issue_width.py --clang ../llvm-project/build-surov3/bin/clang`.
Omit `--clang` for GCC only or add `--quick` for just the controls.
`build/perf/issue-width/cycles.csv` (`quick.csv` for the short run) contains
per-compiler cycle counts. Embench ratios there use **plain two-wide with
the same compiler**, not Ibex, as the reference.

## Earlier Clang tuning study (23.1.8, before forwarding-aware scheduling)

On the synchronous single-port SuroV3 with Zmmul, `-mtune=surov3` versus
generic Clang gave **1.0146× on RV32E** and **1.0173× on RV32I**. Each is
the equal-weight geometric mean of generic cycles divided by tuned cycles
over all 19 kernels, not an official reference-board score. Both builds use
the same ISA, ABI, GCC 15.2 linker/runtime, newlib-nano and 64 KiB perf bench.
Only the trigger interval counts (`CPU_MHZ=1`, one warmup); all 76 runs
passed the upstream checks.

SuroV3 keeps LLVM's default loop unrolling. The more aggressive RISC-V
policy gave 1.0220× and 1.0322× respectively, but increased RV32I CoreMark
text from 17,136 to 30,384 bytes. The perf bench has no instruction-cache
miss penalty.

Use a Clang build with the SuroV3 scheduling model and tuning patches:

```bash
source env.sh
scripts/fetch-deps.sh --embench
python3 scripts/perf/embench.py --clang ../llvm-project/build-surov3/bin/clang
```

Pass `--isa rv32e` or `--isa rv32i` to run just one configuration.
Per-kernel results are in `build/embench/<isa>/cycles.csv`. This is separate
from the [multiplier study](zmmul.md), which uses a ten-kernel subset.

## Dhrystone (`scripts/bench.sh`, GCC 15.2 `-O3`, newlib-nano, 200 runs)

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

Config naming: `w{issueWidth}_r{regCount}_{sp|dp}_{async|sync}[_zba][_zmmul]`. About 410 instructions per Dhrystone iteration on RV32I, including software multiply/divide. These results predate Zmmul; see the [six-way multiplier comparison and workload profiles](zmmul.md) for measurements with hardware multiply.

## Area and timing (`scripts/synth/compare.sh`)

Timing changes relative to [0e83fb2](https://github.com/mohammed-nurulhoque/surov3/commit/0e83fb2), single issue, synchronous single-port RF, counters off. Fmax is the median across nextpnr seeds 1–13 on ECP5-25F and 1–5 on iCE40 UP5K. Yosys cell counts exclude the three-pin timing wrapper.

- RV32E: 65.56 → **86.66 MHz** on ECP5 (1588 → 1650 LUT4, 227 → 204 FF); 17.77 → 21.43 MHz on UP5K.
- RV32E + Zmmul: 65.29 → **86.81 MHz** on ECP5 (2254 → 1847 LUT4, 234 → 241 FF); 18.27 → 21.89 MHz on UP5K.

On RV32E + Zmmul, bypassing the result mux for addresses and isolating shifter feedback reached 70.22 MHz on ECP5. Selecting operands by stage made the biggest difference (83.07 MHz): the ALU now computes branch targets in S1 and synchronous store addresses in S2. Registered controls and flatter writeback reached 87.14 MHz. A separate branch comparator added 15 carry cells for 87.01 MHz, so branches still share the adder. The last change, [Booth digit predecode](zmmul.md#timing-follow-up), targets ASIC timing. None of these changes adds instruction cycles.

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

## Historical power comparison (before Zmmul and timing changes)

See the [newer 100 MHz comparison](nangate45.md) for the expanded configuration set.

`scripts/perf/run-perf.sh` uses one Dhrystone and CoreMark binary per ISA in `hw/tb/perf_tb.sv` (64 KB RAM, reads return data the cycle after the request; cores with separate instruction/data buses get one port each). `scripts/perf/power.sh` synthesizes each core to Nangate45 gates, simulates the gate netlist on Dhrystone, and runs OpenSTA `report_power` with the recorded switching activity (core + flop register file, typical corner, no wire parasitics or clock gating; memory excluded) in this run at 100 MHz and at 900 MHz, the highest clock these configurations reached by the ABC estimate. surov3 rows are built without counters (the testbench provides the cycle count); FemtoRV32 includes its 32-bit cycle counter.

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

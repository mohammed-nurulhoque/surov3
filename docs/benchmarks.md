# RV32 results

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

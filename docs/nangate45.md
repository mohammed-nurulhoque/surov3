# Nangate45: area, throughput and energy

The [December 2026 measurements](nangate45.csv) cover 21 cacheless configurations
at [414848e](https://github.com/mohammed-nurulhoque/surov3/commit/414848e).
Run `python3 scripts/perf/graphs.py` from the repository root to redraw both
README graphs from the CSV. This regenerates the figures, not the simulations.

![Throughput versus cell area](nangate45-area.svg)

## What the labels mean

- I and E mean 32 and 16 integer registers respectively. Unmarked references
  run RV32I. Z means Zmmul; Hazard3 IM and EM include the full M extension,
  including division, but run the same Zmmul binaries as the corresponding I
  and E multiplier configurations. Compare rows with the same `isa` in the
  CSV for identical code. The mixed plot compares implementations, not IPC.
- SuroV3 uses one issue slot, explicit x0 masking and no counters or traps
  in the plotted rows. Dual means two asynchronous read ports; other rows
  have one read port. `im`, `idm`, `ism` are I + Zmmul with single async,
  dual async and single sync RF. `surov3e_mul` uses a single synchronous RF.
  The plots are not area estimates for the complete OLED SoC.
- SERV and QERV use upstream 1-bit and 4-bit datapaths. PicoRV32 E disables
  registers 16–31. Hazard3 (`8af9929`) uses two AHB ports, prediction, traps
  and counters, with A and C off. Ibex v2.1.0 uses a flop RF, branch target
  ALU, static prediction and writeback stage; its C decoder is present.

![Power and throughput per milliwatt](nangate45-power.svg)

## Measurement boundaries

GCC 15.2 `-O3`, 64 KiB memory with one-cycle read response, separate instruction
and data paths when supported. Native bus protocols still affect throughput.
The area and power boundary is the CPU plus flop register file, excluding
testbench adapters, memory, peripherals and caches. Yosys/ABC mapped the
designs to typical Nangate45 cells. OpenSTA used Verilator gate activity
for internal, switching and leakage power, without extracted wiring or a
clock tree. These are estimates, not silicon measurements. The CSV's 500 MHz
column is a fixed-voltage power scenario, not a timing-closure claim.

For each workload, throughput is `iterations × 100,000,000 / cycles`, divided
by 1,757 for DMIPS. Efficiency divides that rate by estimated mW. Each bar
column starts at zero and scales to its own maximum. Dhrystone ran 100
iterations; CoreMark ran two with CRC checks, too short for a reportable score.

The same 15 rows appear on both plots. UltraEmbedded is omitted in favor of
Hazard3 I, which is smaller, faster and lower power on both workloads.
A SuroV3 row is hidden if dominated on **both** workloads, possibly by different
cores. For each workload the alternative must be no worse in area, power and
throughput and better in at least one, or within a factor of 1.05 on all three
and better by more than that factor on one. Extra features are not scored.

The matched E sync comparison in the README uses the unfiltered rows
`surov3e_sync` and `surov3e_mul`: 8,964 → 10,201 µm², 4,160,473 → 1,820,273
CoreMark cycles and 119,242 → 116,642 Dhrystone cycles. It includes the
effect of compiling for hardware multiply, not just adding the circuit.

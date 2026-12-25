# Nangate45: RV32E core area, performance per MHz and power

December 2026 results: [GCC gate runs](nangate45.csv) ·
[Clang gate runs](nangate45-clang.csv) · [Embench cycles](embench.csv).
Run `python3 scripts/perf/graphs.py` from the repository root to redraw the
three figures from these files without rerunning the simulations.

![CoreMark/MHz and DMIPS/MHz versus core area in kGE](nangate45-area.svg)

## Reading the RV32E comparison

All entries have 16 architectural integer registers. **A** and **S** mean
asynchronous and synchronous RF reads, not ISA extensions or storage cell
types. Hazard3 registers both read outputs; Ibex, CV32E20 and PicoRV32
use combinational reads. All four reference designs use two read ports.
**Z** means multiply without division; **M** includes hardware division.
The CSV's `isa` is the **binary**: uncompressed RV32E_Zmmul for Z and M
entries, uncompressed RV32E otherwise. The ABI is always `ilp32e`.
A **red ring** means no standard machine-mode trap handler. Interrupts
aren't exercised during timing. A point without a ring includes the area
and power of trap support, not necessarily the same counters or CSRs.

**Compiler selection.** For each configuration we ran GCC 15.2 and Clang
23.1.8 at `-O3` with the same startup, GCC linker, newlib-nano and libgcc.
GCC uses its default tuning. Clang uses `-mtune=surov3` (local backend),
`-mtune=rp2350-hazard3` for Hazard3, and generic tuning for the other
cores, which lack dedicated models. Tuning does not change `-march`.
This compares two software builds on each core, not always identical
instruction streams across different cores.

CoreMark and Dhrystone each use the faster binary per core, including
that binary's power and efficiency. Clang won CoreMark and GCC won
Dhrystone on every tested configuration. The gate simulations used the
same netlist for both compilers, with independent switching traces.

![Power and throughput per milliwatt](nangate45-power.svg)

## Embench-IoT 1.0

![Embench relative throughput and throughput per kGE](nangate45-embench.svg)

Each compiler runs all 19 kernels using the upstream inputs, scale factors
and result checks. Timing covers `benchmark()` only (`CPU_MHZ=1`, one
warmup), not verification. The RTL simulations use the same core parameters
and bus adapters as synthesis. CoreMark and Dhrystone cycles, reads and
writes must match the gate runs for both compilers before accepting a row.

These programs take no traps or interrupts. The SuroV3 full-barrel trap
build and the two PicoRV32 IRQ builds reuse the corresponding non-trap
or non-IRQ Embench timings (`timing_core` in the CSV). We check CoreMark
and Dhrystone against each distinct netlist with both compilers before
reusing those timings. Area and switching power are never copied.

The baseline is **Ibex micro's faster complete suite**. Divide each of its
19 cycle counts by the corresponding count for the candidate and take the
equal-weight geometric mean. Pick the higher geomean of GCC and Clang per
core, never the best compiler per kernel. A value of 1.20× means 20% more
throughput at equal clock speed. The second bar multiplies this ratio by
`Ibex micro kGE / candidate kGE`. Both columns therefore use 1.00× for
Ibex micro. These are relative simulation results, not official Embench
scores or Embench power estimates.

GCC won the complete suite on all 15 plotted configurations.
The single-issue S + Z full-barrel pair scores **0.848×** Ibex micro at equal
clock speed. Relative throughput per kGE is **1.543×** without traps and
**1.298×** with traps. Hazard3 without M, which includes machine traps,
scores **1.547×** per kGE.

## Forwarding and shifts

On single-issue SuroV3, **Fwd** reuses the previous writeback as `rs1`
(`--forward=true`). **Bar** adds the full barrel shifter
(`--barrelShifter=true`).

**A Fwd → A Fwd Bar** (`ea_fwd` → `eab_fwd`): with asynchronous reads and
no hardware multiply, the full barrel raises area from **10.85 to 11.10 kGE** (+2.3%).
On the same RV32E binaries, CoreMark/MHz rises from **0.549 to 0.613**
(+11.8%), DMIPS/MHz from **0.519 to 0.522** (+0.55%) and the Embench
geomean from **0.541× to 0.621×** (+14.9%). Both builds use the same RTL
revision. At 100 MHz, power rises from 0.944 to 0.995 mW on CoreMark and
from 0.955 to 0.976 mW on Dhrystone. That improves CoreMark/mW by 6.0%
but reduces DMIPS/mW by 1.6%.

**S + Z**: on the same RV32E_Zmmul Clang binary, synchronous SuroV3 measured 1.145
CoreMark/MHz without forwarding, 1.245 with forwarding, and 1.474 with
both features. With the faster compiler selected separately for each
build, the barrel shifter increases the Embench geomean by 12.3%.

The charted trap pair is `ezb_fwd` and `ezbt_fwd`. Both use the full
barrel shifter, forwarding and no counters. Adding machine traps raises
area from **12.91 to 15.34 kGE** (+18.8%). The two full-barrel netlists
were remapped together with the two-wide designs. The S + Z iterative
control (`ez_fwd`) retains its earlier mapping, so its area difference
from `ezb_fwd` does not isolate the shifter.

### Two-wide SuroV3

**2 · Local, shared** (`w2_local_shared`) and **2 · Both, shared**
(`w2_both_shared`) issue two instructions from one stream. Both use a full
barrel shifter, a synchronous RF, and one shared Zmmul unit, with no traps
or counters. They fetch 64 bits per request instead of 32; the data port
is still 32 bits. The area and power of the wider instruction memory are
outside the comparison.

- **Local** forwards slot 0's writeback to slot 1's `rs1` or `rs2` in
  the same pair (`--forward=true --sharedMul=true`).
- **Both** also forwards the newest matching result from either slot to
  either `rs1` in the next pair (`--groupForward=true`).

Machine traps currently require single issue, so neither two-wide point
includes them. See the
[issue-width study](benchmarks.md#two-wide-forwarding-and-multiplier-sharing)
for the other forwarding and multiplier combinations.

## SuroV3: synchronous vs. asynchronous

All SuroV3 configurations in this comparison use one shared read/write
port per issue slot and explicit x0 masking. With synchronous reads
the RF returns the operand next cycle; asynchronous reads return it
combinationally. Most instructions already have a stage to hide the wait.
For a store, async reads `rs2` while computing the address and writes in
S2. Sync saves the address in S2 and writes in S3. In the archived
non-forwarding GCC runs, the cycle difference matches the store count
to within one cycle on both benchmarks.

Synchronous reads suit FPGA block RAM; these Nangate45 numbers instead
map **both** styles to flops. Performance per MHz doesn't measure maximum
clock speed.

**T** adds [machine traps](core.md), interrupts and CSRs. The charts omit
SuroV3's counters to match Hazard3. In the older GCC comparison without
forwarding, sync + Z measured **12.78 kGE** without traps, **14.94 kGE** with
traps and **17.00 kGE** with traps and 64-bit cycle and retirement counters
(`et`, archived only). Removing the counters saved 130 flops and 2.06 kGE
(12.1%). All three ran at 1.099 CoreMark/MHz and 0.488 DMIPS/MHz. In the
counter-free machine-mode build, counter CSR reads raise illegal-instruction
traps. The testbench measures elapsed cycles externally.

### Timing at the same Nangate45 corner

Single-issue OpenSTA setup estimates with forwarding: **875.9 MHz** for
async without Zmmul and **874.8 MHz** with the full barrel shifter.
Sync + Z measures **745 MHz** for the earlier iterative build, **749 MHz**
with full barrel and **736 MHz** with full barrel and traps.
Two-wide with a shared multiplier: **665 MHz** for Local and **614 MHz** for Both.
For the earlier non-forwarding netlists, **sync vs. async**:

- Base: 762 vs. 862 MHz; with traps and counters: 699 vs. 879 MHz.
- Zmmul: 723 vs. 604 MHz; with traps and counters: 676 vs. 566 MHz.
- Sync + Z with traps but no counters: 689 MHz (1.452 ns).

The older nine worst paths were internal register-to-register paths. These
numbers describe the resulting mapped logic, not an isolated RF delay.
With Zmmul and no T, async uses 0.8% more area and gains 1.9% CoreMark/MHz
and 6.2% DMIPS/MHz. If each core could run at its estimated limit with
one-cycle memory, **sync** would instead deliver 17.5% more CoreMark and
12.8% more DMIPS. At the same clock, async still wins on throughput.
The charts use S + Z as the representative Zmmul build because A + Z
nearly overlaps it. Both measurements remain in the CSV.

## Reference configurations

We vary upstream parameters, not RTL. Unless explicitly named, these are
parameter combinations, not claimed vendor presets. Other settings stay
at the pinned defaults.

- [Ibex v2.1.0](https://github.com/lowRISC/ibex/tree/v2.1.0): `RV32E=1`
  with `RV32MNone` (README **micro**) or `RV32MFast` (+ M). Both have traps.
- [OpenHW CV32E20](https://github.com/openhwfoundation/cve2/blob/48e6c278868278fe24e8f7d7bfd7a1dff4d10e8e/cve2_configs.yaml):
  the same E and M choices with traps and ten 40-bit performance counters.
  Neither E row is the upstream RV32I **small** preset.
- [Hazard3](https://github.com/Wren6991/Hazard3/blob/8af992930f71a69b0e06c38734c1094f41a05ca0/hdl/hazard3_config.vh):
  two-port CPU with `EXTENSION_E=1`, `EXTENSION_M=0/1`, machine traps,
  no optional counters. Like Ibex and CV32E20 it has no independent Zmmul
  switch in this revision.
- [PicoRV32](https://github.com/YosysHQ/picorv32): `ENABLE_REGS_16_31=0`
  selects the reduced RF, not enforcement of illegal upper-register access.
  We cross `ENABLE_MUL=0/1` (no divider) with `ENABLE_IRQ=0/1`. Its `trap`
  output signals a fault. Even with custom IRQ handling and four extra
  q-registers, it has no standard machine-mode trap CSRs, so all four
  points are ringed.
- The archived VexRiscv Min and FemtoRV32 Quark RTL have fixed 32-register
  files; neither is relabeled as an E core by running an E binary.
- [WCH QingKe V2A and V2C](https://file.wch.cn/download/file?id=425) are
  two-stage RV32E cores with compressed instructions and hardware interrupt
  stacking. V2C adds hardware multiplication. No public RTL or comparable
  core-only kGE and power data were found; whole-MCU figures are excluded.

## Historical RV32I comparison: why does OpenHW report 26.60 kGE for small?

The [CV32E20 README](https://github.com/openhwfoundation/cve2/blob/48e6c278868278fe24e8f7d7bfd7a1dff4d10e8e/README.md#configuration)
reports **16.85 / 26.60 kGE** for micro / small and says the RF is latch-based.
These are also the values in the [Ibex v2.1.0 table](https://github.com/lowRISC/ibex/blob/v2.1.0/README.md#configuration).
At the pinned CVE2 revision, however, `rtl/cve2_core.sv` instantiates
`cve2_register_file_ff` directly, and `syn/syn_yosys.sh` removes the latch RF.
The YAML specifies only small. We cannot reconstruct the published build
from those settings, so we do not mix its figures into these plots.

Our CV32E20 small netlist contains 24,187 mapped cells, not 24,187 equivalent
gates. Their combined area is 37,592.184 µm², or **47.11 kGE**. Running
[OpenHW's own calculator](https://github.com/openhwfoundation/cve2/blob/48e6c278868278fe24e8f7d7bfd7a1dff4d10e8e/syn/python/get_kge.py)
on that histogram gives the same result. Cell mapping, buffering, RF design
and enabled features all matter. CV32E20 small has 2,343 flops versus
1,939 for Ibex small here; the 400 extra counter bits are one difference,
not an attribution of the full gap to the published number.

To check the conversion after running synthesis, feed OpenHW's script the
cell counts, independently of the total area field:

```sh
python3 -c 'import json
d = json.load(open("build/compare23/cve2_small/stat.json"))["design"]
for name, count in d["num_cells_by_type"].items(): print(name, count)' |
  python3 third_party/refcores/cve2/syn/python/get_kge.py \
    third_party/lib/NangateOpenCellLibrary_typical.lib /dev/stdin
```

## Measurement boundaries

All cores use 64 KiB memory with one-cycle read response and separate instruction
and data paths when supported. Native bus protocols still affect throughput.
The area and power boundary is the CPU plus flop register file, excluding
testbench adapters, memory, peripherals and caches. Yosys/ABC mapped the
designs to typical Nangate45 cells. OpenSTA used Verilator gate activity
for internal, switching and leakage power, without extracted wiring or a
clock tree. These are estimates, not silicon measurements. The CSV's 500 MHz
column is a fixed-voltage power scenario, not a timing-closure claim.

Area in kGE is mapped cell area in µm² divided by 798 (1,000 Nangate45
`NAND2_X1` cells at 0.798 µm² each). CoreMark/MHz is
`iterations × 1,000,000 / cycles`; DMIPS/MHz additionally divides the
Dhrystone rate by 1,757. Efficiency multiplies the normalized score by
100 MHz and divides by estimated mW. Each bar
column starts at zero and scales to its own maximum. Dhrystone ran 100
iterations; CoreMark ran two with CRC checks, too short for a reportable score.

All three figures use the same rows. The GCC archive retains earlier runs at
[414848e](https://github.com/mohammed-nurulhoque/surov3/commit/414848e) and
`f452481`, including superseded configurations, SERV, QERV and UltraEmbedded.
A candidate SuroV3 row is hidden if dominated on **both CoreMark and Dhrystone**, possibly by different
cores. For each workload the alternative must be no worse in area, power and
throughput and better in at least one, or within a factor of 1.05 on all three
and better by more than that factor on one. Any E entry can displace a
SuroV3 entry, regardless of trap support. We keep the matched S + Z Fwd Bar
pair with and without traps. To avoid near-duplicate points, the charts show
the full-barrel versions of A Fwd and S + Z Fwd. Both iterative controls
remain in the CSVs. Reference entries are not pruned.

The earlier GCC-only E sync comparison uses the unfiltered rows
`surov3e_sync` and `surov3e_mul`: 8,964 → 10,201 µm², 4,160,473 → 1,820,273
CoreMark cycles and 119,242 → 116,642 Dhrystone cycles. It includes the
effect of compiling for hardware multiply, not just adding the circuit.

## Reproducing the additional runs

```sh
source env.sh
scripts/fetch-deps.sh --machine
scripts/fetch-deps.sh --embench
clang=../llvm-project/build-surov3/bin/clang
python3 scripts/perf/machine.py --rv32e
python3 scripts/perf/machine.py --timing
python3 scripts/perf/embench_matrix.py --clang "$clang" --power
python3 scripts/perf/embench_matrix.py
python3 scripts/perf/embench_matrix.py --clang "$clang"
python3 scripts/perf/embench_matrix.py --collect docs
python3 scripts/perf/graphs.py
```

Requires Yosys with Slang, Verilator with SAIF and OpenSTA (`STA` overrides
`~/tools/opensta-build/sta`) and Clang with the SuroV3 scheduling model.
Run GCC synthesis first; `--power` reuses those gate simulators. Supply a
subset such as `hazard_e ez_fwd` for a partial measurement. Logs go under
`build/compare23`; only `embench_matrix.py --collect docs` replaces the
chart CSVs, after validating the complete matrix. Verification and activity runs must
agree on the timed window. The short CoreMark run checks five CRCs despite
the expected minimum-duration warning. `--timing` reads the mapped
SuroV3 netlists and saves the critical paths in each `timing.log`. OpenSTA
uses a 10 ns reference clock and subtracts setup slack to estimate minimum
period. We set zero external delay, 50 ps data input slew and 5 fF output
load, exclude reset, and separately check register-to-register paths.
These are estimates before layout, with ideal clock and no wire parasitics
or external memory delay, not achieved chip or FPGA clocks.

The OBI and AHB adapters are outside synthesis. Ibex starts at a single
boot jump to zero before timing. The Ibex synthesis copy drops an unused
lint-only declaration whose initializer Slang cannot elaborate; its generic
clock-gate latch maps to `DLL_X1`. Neither change modifies the preset.

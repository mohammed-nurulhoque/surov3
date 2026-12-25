# SuroV3 iterative multiply

Each issue slot includes a radix-4 Booth unit by default. Use `--zmmul=false`
to omit it. Compile firmware for the default multiplier with
`-march=rv32e_zmmul` (or the corresponding I/64 base), **not** `-march=rv32em`:
there is no divider. DIV/REM and unsupported OP-32 M encodings go to the existing
illegal-instruction handler when Zmmul is enabled. `misa.M` stays clear.

## What was kept

[Mul.scala](../hw/spinal/surov3/Mul.scala) reuses `r1` for the high accumulator H,
`r2` for the multiplier/low product Q, and the synchronous RF output for M. S1 reads
`rs1`; S2 loads Q, clears H and requests `rs2`. S3 repeats a two-bit step using a
dedicated XLEN+2-bit add/subtract path. A separate writeback cycle frees the same
RF port for `rd`. Single-issue asynchronous RF holds the read address instead;
multi-issue asynchronous RF captures M so a younger write cannot change it.

Each digit is `lo + prev - 2*hi`. S2 decodes the first `(hi, lo, prev)` from
`(rs1[1], rs1[0], 0)` into three controls: `one`, `two`, `sub`. S3 adds
0, ±M or ±2M to H and shifts the packed result right by two using fixed wires.
In parallel it decodes the next digit from **pre-shift** `Q[3:1]`, so no
history flop or digit decoder sits in front of the adder. The last step prepares
`+M` instead. Only `MULHU` with the original `rs1` top bit set consumes it:
the same adder adds M back to H without shifting. S2 records that condition.

S2 checks whether `rs1` is the sign extension of its low half. For a qualifying
`MUL`, preloading the counter skips the second half of the iterations. The result
straddles H and Q: `{H[15:0], Q[31:16]}` on RV32. No CTZ, barrel shifter, operand
swap, or result cache. RV64 `MULW` always stops halfway and sign-extends bit 31.

Unstalled cycles from S1 through writeback, including the two setup cycles:

| Operation | RV32 | RV64 |
|---|---:|---:|
| MUL, `rs1` fits signed XLEN/2 | 11 | 19 |
| MUL, otherwise | 19 | 35 |
| MULH, MULHSU | 19 | 35 |
| MULHU, initial `rs1` MSB clear / set | 19 / 20 | 35 / 36 |
| MULW | — | 19 |

## Two-wide multiplier sharing

With `--issueWidth=2 --sharedMul=true` both slots keep their own H and Q,
but use one Booth adder, round counter and correction state. The registered
`one` and `two` controls each have a bit per slot. This selects ±M or ±2M
from the owner directly, without putting another XLEN-wide selector in
front of the digit mux. Only the accumulator needs a separate slot mux.

If both instructions multiply, both can read `rs1`. Slot 0 takes priority
even when a next-group bypass lets slot 1 reach S2 first. Slot 1 waits in
S2 and can initialize the unit on slot 0's writeback cycle, after any
unsigned correction. This also works when slot 0 discards its result in x0.
Unrelated instructions need not wait for the multiplier.

With both slots starting in S1, the [pair test](../sw/isa-env/issue-pair.S)
checks that two independent short RV32 `MUL`s take 11 cycles with private
units or 20 with one. When the second multiply needs the first product, the
latency is the same for either unit count: 22 cycles for an `rs1` dependency
or 21 for `rs2`, reduced to 21 or 20 respectively with `--forward=true`.
See the [workload comparison](benchmarks.md#two-wide-forwarding-and-multiplier-sharing)
for how often this matters in compiled code.

## Original design experiment

These synthesis results predate the ALU and Booth timing changes. The selected
design below is the baseline at [0e83fb2](https://github.com/mohammed-nurulhoque/surov3/commit/0e83fb2);
the instruction latencies are unchanged.

All six prototypes ran the same Zmmul binaries. RV32E, single issue, single
synchronous RF port, no counters, Zba or traps. Logic = `Surov3Core` alone;
total = `Surov3_RF_Top` including the RF. Yosys 0.71+220 / Nangate45 typical
cell area; delay is the RF-inclusive ABC estimate without wires. FPGA frequencies
are medians of nextpnr seeds 1–5 on the three-pin timing wrapper. Speedup is the
geometric mean over all 14 workloads vs. recompiled software at the **same** clock.

| Prototype | Signed-16 exit | Logic µm² | Total µm² | Delay ps | UP5K MHz | ECP5-25F MHz | Speedup |
|---|:---:|---:|---:|---:|---:|---:|---:|
| Shared radix-2 | no | 4963.0 | 9939.6 | 1376 | 15.92 | 57.25 | 1.824× |
| Shared radix-2 | yes | 5013.3 | 9950.5 | 1326 | 16.66 | 55.40 | 2.024× |
| Shared Booth | no | 5013.3 | 9721.2 | 1335 | 16.05 | 57.61 | 2.104× |
| Shared Booth | yes | 5237.3 | 10026.9 | 1338 | 15.83 | 57.01 | 2.248× |
| Dedicated Booth | no | 5325.9 | 10338.9 | 1187 | 15.56 | 58.28 | 2.104× |
| Dedicated Booth | yes | 5297.9 | 10203.5 | 1196 | 15.57 | 58.27 | 2.248× |

The shared Booth checkpoint design saved only 60.6 µm² of logic vs. dedicated
at identical cycle counts, but the RF-inclusive path was 142 ps longer.
Radix-2 needed twice the iterations. The selected design keeps the checkpoint,
uses the Booth adder for unsigned correction too, and restricts the `funct7`
decode dependency to OP/OP-32. The experimental selectors and other datapaths
were removed. The baseline builds were synthesized again:

| Baseline RV32E | Logic µm² | Total µm² | FF | Delay ps | UP5K LUT / MHz | ECP5 LUT / MHz |
|---|---:|---:|---:|---:|---:|---:|
| No Zmmul | 4387.9 | 9646.2 | 738 | 1020 | 1171 / 17.77 | 1588 / 65.39 |
| Control: S2 short decision tied low | 5042.6 | 9679.5 | 744 | 1219 | 1487 / 17.71 | 2093 / 62.19 |
| Zmmul | 5110.1 | 9982.4 | 745 | 1189 | 1517 / 18.27 | 2254 / 66.78 |

The checkpoint itself adds one flop and 67.5 µm² of logic. For the whole extension
the estimates are **+16.5% logic, +3.5% including RF**, or +4.3% including a
guarded-x0 synchronous RF. The RF and core map differently when synthesized together;
these deltas are not additive. With asynchronous RF the total went from 8607.8 to
9826.6 µm² (+14.2%). FPGA LUT cost is substantial even though the median routed
frequency held up. These are mapping estimates, not chip or board measurements.
The 16.6% increase in estimated synchronous ASIC delay can outweigh a small
cycle saving on a frequency-limited design. Leave Zmmul off for code that rarely multiplies.

## Timing follow-up

With all [timing changes](benchmarks.md#area-and-timing-scriptssynthcomparesh),
Nangate45 logic area is 4189.0 µm² without Zmmul and 5187.5 µm² with it
(+23.8%). Including the RF, the same builds map to 9133.4 and 9836.4 µm²
(+7.7%). These are whole-extension costs, not the cost of the checkpoint.

After the shared ALU changes, the Booth history bit was on the longest path
when heavily loaded flop outputs were buffered. Registering the next digit
costs three net flops per slot. In the same RV32E + Zmmul configuration, this
last change alone reduced RF-inclusive Nangate45 area from 9965.7 to 9836.4 µm²
and the OpenSTA path from 1.485 to 1.333 ns (1.316 to 1.202 ns with buffers on
overloaded flop outputs). These estimates include clock-to-Q and setup but no
interconnect parasitics; the unbuffered maps exceed library load limits.

The tradeoff is target-specific. On ECP5 (median of seeds 1–13), digit predecode
barely changed core Fmax (87.14 to 86.81 MHz) and reduced the RV32I + Zmmul
Colorlight SoC estimate from 69.18 to 66.45 MHz. The latter started at 58.05 MHz
before the ALU changes. With Zmmul disabled the digit logic is absent.

## Measured workloads

GCC 15.2 `-O3`, RV32E/ILP32E, 64 KiB synchronous RAM, guarded x0. Software and
Zmmul columns use separate builds; fixed and checkpoint use **identical** binaries.
`MUL` counts only low products; hits are `-32768 <= signed(rs1) <= 32767`.
Every row saved exactly eight cycles per hit against the fixed Booth control.

| Timed region | MUL | Hits | Software cycles | Fixed cycles | Checkpoint cycles | vs. software |
|---|---:|---:|---:|---:|---:|---:|
| ADC calibration + PI | 768 | 768 | 247803 | 38185 | 32041 | 7.734× |
| Q31 low-pass | 256 | 0 | 420836 | 20254 | 20254 | 20.778× |
| Dhrystone | 200 | 200 | 119242 | 118242 | 116642 | 1.022× |
| CoreMark | 18792 | 18792 | 4160473 | 1970609 | 1820273 | 2.286× |
| crc32 | 174080 | 340 | 17412321 | 14452961 | 14450241 | 1.205× |
| edn | 573417 | 573243 | 199216451 | 19224839 | 14638895 | 13.609× |
| huffbench | 0 | 0 | 6217518 | 6217518 | 6217518 | 1.000× |
| matmult-int | 368000 | 368000 | 78377325 | 13595516 | 10651516 | 7.358× |
| picojpeg | 105528 | 104028 | 12909493 | 12961483 | 12129259 | 1.064× |
| qrduino | 78530 | 78530 | 14860388 | 9398493 | 8770253 | 1.694× |
| sglib-combined | 5800 | 5800 | 6586908 | 6471952 | 6425552 | 1.025× |
| slre | 0 | 0 | 6620076 | 6620076 | 6620076 | 1.000× |
| statemate | 0 | 0 | 4375860 | 4375860 | 4375860 | 1.000× |
| wikisort | 2000 | 2 | 9319947 | 9285947 | 9285931 | 1.004× |

- Of 1,327,371 dynamic `MUL`s, 14.24% fit signed 8 bits, 40.90% fit 12,
  86.43% fit 14, **86.62% fit 16**, 86.74% fit 18 and 86.84% fit 24.
  Zero alone accounts for 5.68%. A 14-bit checkpoint models slightly faster
  on these inputs (1.078× vs. 1.069× for 16, relative to fixed), but misses
  much of the `int16_t` range. A positive `0x00008000` does not fit signed 16.
- `rs2` fits signed 16 in 86.26%; either side in 86.73%. A swap could help
  just 1,500 additional `MUL`s. Only the Q31 kernel had adjacent low/high
  pairs on the same unmodified sources (256, low first). There were also
  6,056 `MULH`, 2,900 `MULHU` and no `MULHSU` in the timed bodies.
- EDN and matrix multiply account for 70.9% of `MUL`s. Exclude those two and
  the hit rate falls to 54.01%. Embench crc32 includes its full-width
  `rand_beebs()` input generator. These are workload counts, not a population
  estimate for MCU firmware.
- At equal clock the checkpoint saved 9,197,624 of 104,751,935 pooled cycles
  (8.78%). Giving each workload equal weight, speedup was **1.069× vs. fixed
  Booth** and **2.248× vs. software**. Excluding the two purpose-built control
  kernels, speedup vs. software was 1.685×. The RV32I repeat gave the same
  signed-16 hit count and 2.224× / 1.660× vs. software respectively.

## Reproduce

From the repository root:

```bash
source env.sh
scripts/fetch-deps.sh --embench
python3 scripts/perf/mul.py                 # RV32E
python3 scripts/perf/mul.py --isa rv32i
scripts/run-isa-tests.sh
scripts/formal/rvfi-equiv.sh --regCount=16 --zmmul=true --counters=false
scripts/synth/compare.sh                   # baseline and selected design, seed 1
```

`build/mul/<isa>/profile.csv` contains the timed cycles, retirements and counts.
`widths.csv` gives the joint distribution of minimum signed widths, instruction
and latency. The [profiler](../scripts/perf/mul.py) observes RVFI retirement only
between markers, checks each product against Python integer arithmetic and
checks S1-to-writeback timing. The software control must retire no multiplies.
The harness uses Dhrystone 100 runs, CoreMark 2 iterations (CRC check, **not**
a reportable score), ten Embench-IoT 1.0 kernels at `CPU_MHZ=1` with warmup and
verification outside the markers, and two deterministic, checksum-checked
[fixed-point loops](../sw/perf/fixed.c). Historical prototypes are not build options.

ISA coverage includes upstream `um-mul*` tests, 1,000 deterministic boundary
and random operand pairs per width with independent expected answers,
register aliasing and younger writes, and machine-mode illegal encodings.
The RVFI equivalence check verifies the instrumentation, not the arithmetic.

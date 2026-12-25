# Core configuration and verification

- RV32I (default base), RV32E, RV64I or RV64E, cycle/instret counters, Zifencei and optional Zba and default-on Zmmul. RV64 includes the sign-extending W operations, 6-bit shift amounts, LD/SD and LWU. E builds have only x0–x15; reserved upper-register encodings are not checked.
- [Iterative Zmmul](zmmul.md): radix-4 Booth with a dedicated add/subtract path and one early exit. On RV32, unstalled `MUL` takes 11 cycles when `rs1` fits signed 16 bits, otherwise 19 (one fewer if `rs1` is forwarded at dispatch). Compile for e.g. `rv32e_zmmul`; division and remainder are still software operations.
- Optional machine mode (`enableTraps`): Zicsr, `mstatus/mie/mip/mtvec/mepc/mcause/mscratch/misa`, ECALL/EBREAK/MRET/WFI, illegal-instruction traps (undefined opcodes, unknown SYSTEM encodings, unimplemented or read-only CSR writes), timer/external/software interrupts. Not implemented: misaligned-access traps, reserved funct3/funct7 encodings of defined opcodes as illegal, PMP, debug triggers, writable counters. Without traps, undefined opcodes have no effect and raise the `trap` output.
- The ISA matrix runs [riscv-tests](https://github.com/riscv-software-src/riscv-tests) integer, Zba and multiply suites, plus stock `env/p` integer and supported machine tests on I builds with traps. E builds assemble with the E ISA to catch accidental use of x16–x31. Directed tests cover forwarding and its cycle savings, shared multiplier arbitration, 1,000 multiply input pairs per width, illegal M encodings, RV64I/E traps and CSRs at `0x8000000000001000`, and self-modifying code with a store and `FENCE.I` in the same issue group. The matrix includes 2,107 runs across 44 RV32 configurations and 2,398 across 40 RV64 configurations.
- Bounded [riscv-formal](https://github.com/YosysHQ/riscv-formal) checks through `--rvfi`: instruction models and register/PC/ordering consistency for RV32I + Zba (20 cycles from reset) and RV64I + Zba (14 cycles). These bounds do not cover every long shift. With RV32 traps and random interrupts, checks also cover the all-zero illegal instruction and retirement within 35 cycles. Formal builds use `x0Guard`, arbitrary initial register contents and aligned accesses and control transfers. A separate RV32 equivalence check compares the core with and without RVFI instrumentation.
- **SuroSoc**: core + RAM + UART + GPIO + CLINT-style timer, a cycle-accurate testbench, and bitstream builds for [iCEBreaker](https://1bitsquared.com/products/icebreaker) and Colorlight.

**Parameters** (`SurovConfig`, also accepted as `--name=value` by all tools):

| Parameter | Option | Default | |
|---|---|---|---|
| `xlen` | `--xlen` | 32 | 32 or 64 (PC, GPRs and data bus) |
| `issueWidth` | `--issueWidth` | 1 | 1, 2 or 4 (aligned issue groups; area-expensive) |
| `regCount` | `--regCount` | 32 | 32 (I) or 16 (E), independent of XLEN |
| `enableDualPort` | `--dualPort` | false | second RF read port |
| `syncRF` | `--syncRF` | true | one-cycle synchronous or combinational RF reads; physical mapping depends on the target and port count |
| `enableForward` | `--forward` | false | sequential `rs1` bypass at width 1; slot 0 → 1 `rs1`/`rs2` at width 2. Requires `--dualPort=false` |
| `enableGroupForward` | `--groupForward` | false | either slot's `rd` → either next-group `rs1`. Requires width 2 and `--dualPort=false` |
| `enableBarrelShifter` | `--barrelShifter` | false | full-width barrel instead of the iterative 1/2/3-bit shifter |
| `enableZba` | `--zba` | false | sh1add/sh2add/sh3add; RV64 also supports add.uw, sh{1,2,3}add.uw and slli.uw |
| `enableZmmul` | `--zmmul` | true | mul, mulh, mulhsu, mulhu and RV64 mulw |
| `enableSharedMul` | `--sharedMul` | false | one Booth multiplier for both issue slots (width 2 with Zmmul) |
| `enableCounters` | `--counters` | true | 64-bit cycle/instret (128 flops) |
| `x0Guard` | `--x0Guard` | false | mask x0 reads instead of relying on RF initialization (ASIC) |
| `resetVector` | `--resetVector` | 0x1000 | |
| `enableTraps` | `--traps` | false | machine mode (issueWidth = 1 only) |
| `rvfi` | `--rvfi` | false | RISC-V Formal Interface trace port (issueWidth = 1 only) |

**Single-issue forwarding:** `--forward=true` saves the final writeback in the existing `r1` operand register. If the next sequential instruction needs that nonzero destination as `rs1`, an ALU operation, multiply, load, store (base address) or JALR starts in S2, saving one cycle. For example, dependent `addi` instructions run at one cycle each after the first. The successor fetch moves up to the producer's last cycle. A matching branch still calculates its target in S1, but reads `rs2` there and can finish in S2 if not taken. Taken branches still take three cycles. There is no `rs2` bypass or forwarding across redirects or interrupts.

**Two-wide issue:** `--issueWidth=2` fetches an aligned pair from a single instruction stream. The following three switches are independent. Register write ordering, memory conflicts, SYSTEM serialization and kills still apply.

- `--forward=true`: slot 1 can read `rs1` in S1 or `rs2` in S2 on the cycle slot 0 writes it. A dependent `addi` pair takes three cycles instead of four; `lb` → `addi` takes four instead of five. The synchronous RF path holds the result in slot 0's now-idle `r1`; the asynchronous path selects writeback directly.
- `--groupForward=true`: a write to any register other than `x0` by either slot can supply either or both `rs1` operands of the next group. An early result stays in `r1` until the group finishes. The youngest writer wins. If the incoming slot 0 rewrites the register, slot 1 must use the new value via the local bypass or the RF. Killed and skipped slots do not count. A slot behind a branch can reuse the operand only on fall-through. Two dependent chains of `addi` can sustain one pair per cycle; a single hit may save no group cycles if the other slot takes longer.
- `--sharedMul=true`: use [one Booth unit](zmmul.md#two-wide-multiplier-sharing) instead of one per slot. Only two multiplies in the same group contend.

Run the [pair](../sw/isa-env/issue-pair.S) and [group](../sw/isa-env/group-forward.S) cycle assertions with `scripts/run-isa-tests.sh '--issueWidth=2 --regCount=16 --barrelShifter=true --forward=true --groupForward=true --sharedMul=true'`. Keep counters enabled for these tests. See [two-wide measurements](benchmarks.md#two-wide-forwarding-and-multiplier-sharing) for the cost of each option.

**Shifts:** `--barrelShifter=true` selects a shared barrel at elaboration, without changing the ISA. SLL, SRL, SRA and their immediate and RV64 word forms finish in one execute step. Without stalls or forwarding, that is two cycles per immediate shift and three per register shift (two with `--dualPort=true`). The default iterative shifter feeds the partial result and remaining count back through `r1` and `r2`; the barrel omits that path. With either shifter, Zba `shNadd` still saves the shifted operand in `r1` and adds `rs2` on the next step.

**Core ports:** each instruction remains 32 bits, so the fetch port is `32 × issueWidth` bits. The data port is XLEN bits. Both ports use word indices in units of their own port width. RV64 `dmemIF.wmask` selects byte lanes on reads as well as writes, so MMIO can distinguish adjacent 32-bit registers.

**Simulation** (`Surov3CoreSim`): RAM has 16K lines of `max(4 × issueWidth, XLEN / 8)` bytes each (64 KiB at single-issue RV32, 128 KiB at single-issue RV64). Link programs at the reset vector; see `sw/common/link.ld`. Programs exit and print through ECALL with the syscall number in `a5` (E has no `a7`): `exit` (93) and `write` (64); `sw/common/syscalls.c` provides the newlib stubs. With `--traps=true`, ECALL enters the trap handler instead and tests end through riscv-tests' `tohost` store. `--trace` writes a per-cycle JSON log for `Surov3TraceTui`, `--wave` dumps FST waves.

## Roadmap

* Keep `mepc/mtvec/mscratch/mcause` in spare register-file entries and execute CSR set/clear on the ALU, to make machine mode nearly free on block-RAM FPGAs.
* Single-port memory: with one instruction fetch per group, instruction and data accesses never fall in the same cycle at `issueWidth = 1`; holding the prefetched word in a register (e.g. `ir2`) would let both share one SRAM/SPRAM port.
* Memory-port handshake (wait states) for external memory and XIP flash; Wishbone/AXI-Lite bridges for LiteX and other SoC frameworks.
* C extension for code density.
* Misaligned load/store and instruction-address exceptions (with traps), which would drop the formal assumption above and fix rv32mi `ma_addr`/`ma_fetch`; RVFI CSR outputs for riscv-formal's CSR checks; random-initialized RF in simulation to exercise `x0Guard`.

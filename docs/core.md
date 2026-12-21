# Core configuration and verification

- RV32I (default base), RV32E, RV64I or RV64E, cycle/instret counters, Zifencei and optional Zba and default-on Zmmul. RV64 includes the sign-extending W operations, 6-bit shift amounts, LD/SD and LWU. E builds have only x0–x15; reserved upper-register encodings are not checked.
- [Iterative Zmmul](zmmul.md): radix-4 Booth with a dedicated add/subtract path and one early exit. On RV32, `MUL` takes 11 cycles when `rs1` fits signed 16 bits, otherwise 19. Compile for e.g. `rv32e_zmmul`; division and remainder are still software operations.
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
| `enableZmmul` | `--zmmul` | true | mul, mulh, mulhsu, mulhu and RV64 mulw |
| `enableCounters` | `--counters` | true | 64-bit cycle/instret (128 flops) |
| `x0Guard` | `--x0Guard` | false | mask x0 reads instead of relying on RF initialization (ASIC) |
| `resetVector` | `--resetVector` | 0x1000 | |
| `enableTraps` | `--traps` | false | machine mode (issueWidth = 1 only) |
| `rvfi` | `--rvfi` | false | RISC-V Formal Interface trace port (issueWidth = 1 only) |

**Core ports:** each instruction remains 32 bits, so the fetch port is `32 × issueWidth` bits. The data port is XLEN bits. Both ports use word indices in units of their own port width. RV64 `dmemIF.wmask` selects byte lanes on reads as well as writes, so MMIO can distinguish adjacent 32-bit registers.

**Simulation** (`Surov3CoreSim`): RAM has 16K lines of `max(4 × issueWidth, XLEN / 8)` bytes each (64 KiB at single-issue RV32, 128 KiB at single-issue RV64). Link programs at the reset vector; see `sw/common/link.ld`. Programs exit and print through ECALL with the syscall number in `a5` (E has no `a7`): `exit` (93) and `write` (64); `sw/common/syscalls.c` provides the newlib stubs. With `--traps=true`, ECALL enters the trap handler instead and tests end through riscv-tests' `tohost` store. `--trace` writes a per-cycle JSON log for `Surov3TraceTui`, `--wave` dumps FST waves.

## Roadmap

* Keep `mepc/mtvec/mscratch/mcause` in spare register-file entries and execute CSR set/clear on the ALU, to make machine mode nearly free on block-RAM FPGAs.
* Single-port memory: with one instruction fetch per group, instruction and data accesses never fall in the same cycle at `issueWidth = 1`; holding the prefetched word in a register (e.g. `ir2`) would let both share one SRAM/SPRAM port.
* Memory-port handshake (wait states) for external memory and XIP flash; Wishbone/AXI-Lite bridges for LiteX and other SoC frameworks.
* C extension for code density.
* Misaligned load/store and instruction-address exceptions (with traps), which would drop the formal assumption above and fix rv32mi `ma_addr`/`ma_fetch`; RVFI CSR outputs for riscv-formal's CSR checks; random-initialized RF in simulation to exercise `x0Guard`.

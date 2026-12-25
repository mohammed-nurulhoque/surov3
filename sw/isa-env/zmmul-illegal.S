// Zmmul must not advertise M or turn unsupported M operations into ALU ops.
    .section .text.init, "ax"
    .globl _start
    .option norelax
_start:
    la t0, handler
    csrw mtvec, t0
    csrr t0, misa
    li t1, 1 << 12
    and t0, t0, t1
    bnez t0, fail
    li a0, 6
    li a1, 3
    mul a2, a0, a1
    li a3, 18
    bne a2, a3, fail

    .macro illegal opcode, funct3
    // Match the preceding rd: lookahead must not skip the illegal-op check.
    la a4, 1f
1:  .insn r \opcode, \funct3, 1, a2, a4, a1
    j fail
    .endm
    illegal 0x33, 4       // DIV, DIVU, REM, REMU
    illegal 0x33, 5
    illegal 0x33, 6
    illegal 0x33, 7
#if __riscv_xlen == 64
    illegal 0x3b, 1       // OP-32 only admits MULW
    illegal 0x3b, 2
    illegal 0x3b, 3
    illegal 0x3b, 4
    illegal 0x3b, 5
    illegal 0x3b, 6
    illegal 0x3b, 7
#endif
    li a0, 1
    j done
handler:
    csrr t0, mcause
    li t1, 2
    bne t0, t1, fail
    csrr t0, mepc
    bne t0, a4, fail
    bne a2, a3, fail
    addi t0, t0, 8        // skip both the illegal instruction and j fail
    csrw mepc, t0
    mret
fail:
    li a0, 3
done:
    la t0, tohost
    sw a0, 0(t0)
    j .
    .section .tohost,"aw",@progbits
    .balign 8
    .globl tohost
tohost:
    .dword 0

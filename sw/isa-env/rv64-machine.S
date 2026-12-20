// Run at 0x8000000000001000, aliased into SimDUT RAM. No x16-x31 (even
// during trap entry): the upstream env/p startup code requires all 32 GPRs.
    .section .text.init, "ax"
    .globl _start
    .option norelax
_start:
    auipc t0, 0
    li t1, 0x8000000000001000
    bne t0, t1, fail
    la t0, handler
    csrw mtvec, t0
    csrr t1, mtvec
    bne t0, t1, fail
    csrr t0, misa
#ifdef __riscv_abi_rve
    li t1, 0x8000000000000010
#else
    li t1, 0x8000000000000100
#endif
    bne t0, t1, fail
    li t0, 0x8123456789abcdef
    csrw mscratch, t0
    csrr t1, mscratch
    bne t0, t1, fail
    li a0, 0
    li a1, 11
    la a2, call_site
call_site:
    ecall
    li a1, 2
    la a2, high_csr
high_csr:
    .word 0xc80022f3  // csrr t0, cycleh: RV32 only
    li t0, 2
    bne a0, t0, fail
    li a0, 1
    j done
handler:
    csrr t0, mcause
    bne t0, a1, fail
    csrr t0, mepc
    bne t0, a2, fail
    addi t0, t0, 4
    csrw mepc, t0
    addi a0, a0, 1
    mret
fail:
    li a0, 3
done:
    la t0, tohost
    sd a0, 0(t0)
    j .
    .section .tohost,"aw",@progbits
    .balign 8
    .globl tohost
tohost:
    .dword 0

// Put the store and FENCE.I in the last two slots of both 2- and 4-wide
// groups. The first instruction in the next group must be the new one.
    .section .text.init, "ax"
    .globl _start
    .option norelax
_start:
    la t0, target
    li t1, 0x00000513  // addi a0, zero, 0
    .balign 16
    nop
    nop
    sw t1, 0(t0)
    fence.i
target:
    li a0, 1
    li a5, 93
    ecall
    j .

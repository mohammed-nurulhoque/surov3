// Single-port forwarding, with counters. Runs on RV32E through RV64I.
#include "riscv_test.h"

    RVTEST_RV32U
    RVTEST_CODE_BEGIN
    .option norelax

    // Same instruction count and rdcycle overhead. Only the seven internal
    // dependencies in the second window should skip a register read.
    li TESTNUM, 1
    li a1, 0
    rdcycle t0
    .rept 8
    addi a0, a1, 1
    .endr
    rdcycle t1
    .rept 8
    addi a0, a0, 1
    .endr
    rdcycle t2
    li a2, 9
    bne a0, a2, fail
    sub t0, t1, t0
    sub t2, t2, t1
    sub t2, t0, t2
    addi t2, t2, -7
    bnez t2, fail

    // Change ALU control on successive hits. A write to x0 is not a producer.
    li TESTNUM, 2
    addi zero, a0, 3
    addi a2, zero, -1
    slti a2, a2, 0
    xori a2, a2, 3
    sub a2, a2, a0
    sltiu a2, a2, -6
    addi a2, a2, -1
    bnez a2, fail

    // AUIPC -> ADDI -> store base. Forward the aligned, sign-extended load,
    // not its address. A taken branch must discard its prefetched successor.
    li TESTNUM, 3
    li a0, -5
    la a1, scratch
    sb a0, 1(a1)
    lb a2, 1(a1)
    addi a2, a2, 5
    beqz a2, 1f
    j fail
1:  li TESTNUM, 4
    la a1, 2f
    jalr zero, 0(a1)
    j fail
2:  RVTEST_PASS
fail:
    RVTEST_FAIL
    RVTEST_CODE_END

    .data
    .balign 8
scratch:
    .dword 0

// Two-wide, one RF port per slot. Each timed pair occupies one fetch group.
// The leading rdcycle + nop group adds exactly two cycles to every window.
#include "riscv_test.h"
#define SHORT_MUL (__riscv_xlen / 4 + 3)

    .macro begin_pair
    .balign 8
    rdcycle t0
    nop
    .endm

    .macro end_pair cycles
    rdcycle t1
    nop
    sub t1, t1, t0
    addi t1, t1, -(2 + \cycles)
    bnez t1, fail
    .endm

    // Disable relaxation before the entry alignment so it cannot shift
    // the pairs by one instruction at link time.
    .option norelax
    RVTEST_RV32U
    RVTEST_CODE_BEGIN

    // Hit on S1 (rs1), then on S2 (rs2). No ALU-to-ALU chaining.
    li TESTNUM, 1
    li a0, -3
    li a1, 7
    begin_pair
    addi a2, a0, 4
    addi a3, a2, 6
    end_pair (4-FWD)
    bne a3, a1, fail

    li TESTNUM, 2
    begin_pair
    addi a2, a1, 3
    sub a3, a1, a2
    end_pair (4-FWD)
    bne a3, a0, fail

    // SYS advertises an all-register barrier. It is not a producer of a1.
    .balign 8
    rdcycle t0
    addi a3, a1, 0
    bne a3, a1, fail

    // Forward the aligned, signed value, never the load address. Exercise
    // rd == rs1 == rd' as well as both address and data dependencies.
    li TESTNUM, 3
    la s0, scratch
    sb a0, 1(s0)
    begin_pair
    lb a2, 1(s0)
    addi a2, a2, 3
    end_pair (5-FWD)
    bnez a2, fail
    .balign 8
    addi a2, a1, 4
    sw a2, 4(s0)
    addi s1, s0, 4
    lw a3, 0(s1)
    bne a3, a2, fail

    // x0, taken/not-taken branches, and discarding a younger instruction.
    li TESTNUM, 4
    .balign 8
    addi zero, a1, 2
    addi a3, zero, 0
    addi a2, a0, 1
    blt a2, zero, 1f
    j fail
    .balign 8
1:  addi a2, a1, 1
    bge a1, a2, fail
    beq zero, zero, 2f
    addi a3, a3, 1
2:  bnez a3, fail

    // Independent short MULs overlap completely with two units. A shared
    // unit accepts the second S2 on the first writeback, not one cycle later.
    li TESTNUM, 5
    begin_pair
    mul a2, a0, a1
    mul a3, a1, a1
    end_pair (SHORT_MUL+SHARED*(SHORT_MUL-2))
    li t2, -21
    bne a2, t2, fail
    li t2, 49
    bne a3, t2, fail

    // A dependency already serializes the pair. A forwarded rs2 must be
    // held for the whole Booth loop, not just its first iteration.
    li TESTNUM, 6
    begin_pair
    mul a2, a1, a1
    mul a3, a2, a0
    end_pair (2*SHORT_MUL-FWD)
    li t2, -147
    bne a3, t2, fail
    begin_pair
    mul a2, a1, a0
    mul a3, a0, a2
    end_pair (2*SHORT_MUL-1-FWD)
    li t2, 63
    bne a3, t2, fail
    // rs1 may bypass, but the next read of the same source uses the RF.
    .balign 8
    addi a2, a1, -4
    mul a3, a2, a2
    li t2, 9
    bne a3, t2, fail

    // Wait through the unsigned correction, including when rd is x0.
    // Verify write ordering when both slots target the same register.
    li TESTNUM, 7
    li a0, -1
    .balign 8
    mulhu a2, a0, a1
    mulhsu a3, a0, a2
    li t2, 6
    bne a2, t2, fail
    bne a3, a0, fail
    .balign 8
    mulhu zero, a0, a1
    mul a2, a1, a0
    li t2, -7
    bne a2, t2, fail
    mulhu a2, a0, a1
    mul a2, a1, a1
    li t2, 49
    bne a2, t2, fail

    // With group forwarding only slot 1 enters in S2. A shared unit must
    // still reserve slot 0's turn, including MULHU's correction step.
    // Consume both results across slots, one held and one just written.
    li TESTNUM, 8
    li t2, -1
    .balign 8
    li a0, 3
    li a1, -1
    mulhu a2, t2, a1
    mul a3, a0, a1
    addi a4, a3, 3
    addi a5, a2, 2
    bnez a4, fail
    bnez a5, fail

#if __riscv_xlen == 64
    li TESTNUM, 9
    li a0, 1
    slli a1, a0, 31
    .balign 8
    mulw a2, a0, a1
    add a3, a1, a2
    bnez a3, fail
#endif
    RVTEST_PASS
fail:
    RVTEST_FAIL
    RVTEST_CODE_END

    .data
    .balign 8
scratch:
    .dword 0

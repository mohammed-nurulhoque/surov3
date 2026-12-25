// Width 2, --groupForward=true, either RF timing. Each pair of instructions
// following begin_groups is one aligned fetch. No dependence on local bypass.
#include "riscv_test.h"

    .macro begin_groups
    .balign 8
    rdcycle t0
    nop
    .endm

    .macro end_groups cycles
    rdcycle t1
    nop
    sub t1, t1, t0
    addi t1, t1, -(2 + \cycles)   // exclude the leading rdcycle + nop
    bnez t1, fail
    .endm

    .option norelax
    RVTEST_RV32U
    RVTEST_CODE_BEGIN

    // Swap, then keep both values in their own slots. Two consecutive
    // single-cycle groups also exercise the early instruction fetch.
    li TESTNUM, 1
    begin_groups
    li a0, 7
    li a1, 11
    addi a2, a1, 5
    addi a3, a0, 6
    addi a4, a2, -2
    addi a5, a3, 1
    end_groups 4
    li t2, 14
    bne a4, t2, fail
    bne a5, t2, fail

    // Both consumers read the same register, first from slot 1 then slot 0.
    li TESTNUM, 2
    begin_groups
    li a0, 10
    li a1, 17
    addi a2, a1, -4
    addi a3, a1, 2
    addi a4, a2, 6
    addi a5, a2, 4
    end_groups 4
    bne a4, a3, fail
    bne a5, a1, fail

    // Both previous slots wrote a0: choose the younger one, even when
    // WAW delayed it. Then an intervening slot 0 invalidates the old a0.
    li TESTNUM, 3
    begin_groups
    li a0, 7
    li a0, 15
    addi a1, a0, -15
    addi a2, a0, -15
    end_groups 4
    bnez a1, fail
    bnez a2, fail
    .balign 8
    li a0, 9
    li a1, 4
    addi a0, a0, 2
    addi a2, a0, -11
    bnez a2, fail

    // Capture signed load WB and hold the earlier LUI in either slot.
    li TESTNUM, 4
    la s0, scratch
    li t2, -3
    sb t2, 1(s0)
    begin_groups
    lui a0, 1
    lb a1, 1(s0)
    addi a2, a1, 3
    addi a3, a0, 1
    end_groups 4
    bnez a2, fail
    begin_groups
    lb a0, 1(s0)
    lui a1, 1
    addi a4, a1, 1
    addi a5, a0, 3
    end_groups 4
    bnez a5, fail
    bne a3, a4, fail

    // Retain the forwarded base through a memory stall. A store's low
    // immediate bits (10 = a0) are not a destination register.
    li TESTNUM, 5
    .balign 8
    mv a0, s0
    li a1, 17
    sb a1, 10(s0)
    lb a2, 10(a0)
    bne a2, a1, fail
    .balign 8
    li a0, 7
    sb a1, 10(s0)
    addi a2, a0, -7
    addi a3, a0, -7
    bnez a2, fail
    bnez a3, fail

    // Forwarded rs1, but rs2 is still pending. The branch must check
    // that dependency in S1; the SUB checks it in S2.
    li TESTNUM, 6
    .balign 8
    li a0, 7
    li a1, 18
    addi a2, a0, 11
    sub a3, a1, a2
    bnez a3, fail
    .balign 8
    li a0, 9
    li a1, 18
    addi a2, a0, 9
    bne a1, a2, fail
    li a0, 8
    li a1, 18
    addi a2, a0, 10
    beq a1, a2, 1f
    j fail

    // WAR: slot 1 enters S2 before slot 0 has read its second source.
1:  li TESTNUM, 7
    .balign 8
    li a4, 38
    li a5, 7
    add a2, t2, a5
    addi a5, a4, 8
    li a0, 4
    bne a2, a0, fail
    li a0, 46
    bne a5, a0, fail

    // Slot 1 resolves a forwarded branch before slot 0's load finishes.
    // Dispatch must use the buffered fall-through, not the fetched target.
    li TESTNUM, 8
    .balign 8
    li a0, 5
    li a1, 3
    lb a2, 1(s0)
    beq a1, zero, fail
    addi a3, a2, 3
    nop
    bnez a3, fail

    // Slot 0 resolves not taken in two cycles. Reviving slot 1 with
    // the previous result takes just one cycle. Taken must discard it.
    begin_groups
    li a0, 1
    li a1, 4
    beq a0, zero, fail
    addi a1, a1, -4
    end_groups 5
    bnez a1, fail
    .balign 8
    li a0, 0
    li a1, 4
    beq a0, zero, 1f
    addi a1, a1, 99
    j fail
1:  mv a2, zero
    bnez a2, fail
    addi a1, a1, -4
    bnez a1, fail

    // Neither a killed writer nor a skipped slot at an odd-word target
    // can hide the link. The one live target ADDI takes just one cycle.
    li TESTNUM, 9
    begin_groups
    jal a0, 2f
1:  li a0, -1
    li a0, -2
2:  mv a1, a0
    end_groups 3
    la t2, 1b
    bne a1, t2, fail

    // x0 never produces a value, even on a simultaneous real write.
    li TESTNUM, 10
    .balign 8
    li zero, 99
    li a1, 12
    addi a0, a1, -12
    mv a2, zero
    bnez a0, fail
    bnez a2, fail

    // JALR consumes a forwarded target, then supplies its link alongside
    // the earlier result held in slot 0. Both are used at the target.
    li TESTNUM, 11
    la s1, 2f
    begin_groups
    mv a0, s1
    li a1, 21
    addi a2, a1, 3
    jalr a0, 0(a0)
1:  j fail
    nop
2:  mv a3, a0
    addi a4, a2, -24
    end_groups 5
    la t2, 1b
    bne a3, t2, fail
    bnez a4, fail

    // The rdcycle in the marker actually writes t0. Its all-register
    // barrier must not prevent reuse in the following group.
    li TESTNUM, 12
    begin_groups
    mv a0, t0
    mv a1, t0
    end_groups 1
    bne a0, t0, fail
    bne a1, t0, fail

#if __riscv_xlen == 64
    li TESTNUM, 13
    li t2, 1
    slli t2, t2, 31
    .balign 8
    addiw a0, t2, 0
    addiw a1, t2, -1
    addi a2, a1, 1
    add a3, a0, t2
    bne a2, t2, fail
    bnez a3, fail
#endif
    RVTEST_PASS
fail:
    RVTEST_FAIL
    RVTEST_CODE_END

    .data
    .balign 8
scratch:
    .zero 16

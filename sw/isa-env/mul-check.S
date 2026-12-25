// Same image for I and E. TESTNUM reports the failing row (one-based).
#include "riscv_test.h"
#if __riscv_xlen == 64
#define LOAD ld
#define W 8
#define STRIDE 56
#else
#define LOAD lw
#define W 4
#define STRIDE 24
#endif

    // Keep the .balign 16 multiply groups aligned after linking.
    .option norelax
RVTEST_RV32U
RVTEST_CODE_BEGIN
    la s0, vectors
    la s1, end_vectors
loop:
    addi TESTNUM, TESTNUM, 1
    LOAD a0, 0(s0)
    LOAD a1, W(s0)
    .balign 16
    mulh   a2, a0, a1
    mul    a3, a0, a1
    mulhsu a4, a0, a1
    mulhu  a5, a0, a1
    LOAD t2, 2*W(s0)
    bne a3, t2, fail
    LOAD t0, 3*W(s0)
    bne a2, t0, fail
    LOAD t0, 4*W(s0)
    bne a4, t0, fail
    LOAD t0, 5*W(s0)
    bne a5, t0, fail
#if __riscv_xlen == 64
    mulw t1, a0, a1
    LOAD t0, 6*W(s0)
    bne t1, t0, fail
#endif
    // Aliased destination, younger write to rs2 and an immediate consumer.
    .balign 16
    mul a0, a0, a1
    li a1, 0
    bne a0, t2, fail
    addi s0, s0, STRIDE
    bne s0, s1, loop
    mul zero, a0, a0
    mul t0, zero, a0
    bnez t0, fail
    mulhu t0, a0, zero
    bnez t0, fail
    RVTEST_PASS
fail:
    RVTEST_FAIL
RVTEST_CODE_END

    .section .rodata
    .balign 8
vectors:
#if __riscv_xlen == 64
#include "rv64-mul.inc"
#else
#include "rv32-mul.inc"
#endif
end_vectors:

// riscv-tests environment for the surov3 simulation harness: no privileged
// setup, exit through ECALL with the syscall number in a5 (exit code = failing
// TESTNUM, 0 on pass).
#ifndef _ENV_SUROV_H
#define _ENV_SUROV_H

#define RVTEST_RV32U .macro init; .endm
#define RVTEST_RV64U RVTEST_RV32U
#define RVTEST_RV32M RVTEST_RV32U
#define RVTEST_RV64M RVTEST_RV32U

#define TESTNUM gp

#define RVTEST_CODE_BEGIN                                               \
        .section .text.init;                                            \
        .align  6;                                                      \
        .globl _start;                                                  \
_start:                                                                 \
        li TESTNUM, 0;                                                  \
        init;

#define RVTEST_CODE_END                                                 \
        unimp

// No local labels here: tests reference numeric labels (e.g. `2f`) across these macros.
#define RVTEST_PASS                                                     \
        fence;                                                          \
        li a0, 0;                                                       \
        li a5, 93;                                                      \
        ecall;                                                          \
        j .

// Exit code is the failing TESTNUM, or 1 if no test number was set yet.
#define RVTEST_FAIL                                                     \
        fence;                                                          \
        mv a0, TESTNUM;                                                 \
        seqz t0, a0;                                                    \
        or a0, a0, t0;                                                  \
        li a5, 93;                                                      \
        ecall;                                                          \
        j .

#define EXTRA_DATA

#define RVTEST_DATA_BEGIN                                               \
        EXTRA_DATA                                                      \
        .pushsection .tohost,"aw",@progbits;                            \
        .align 6; .global tohost; tohost: .dword 0; .size tohost, 8;    \
        .align 6; .global fromhost; fromhost: .dword 0; .size fromhost, 8;\
        .popsection;                                                    \
        .align 4; .global begin_signature; begin_signature:

#define RVTEST_DATA_END .align 4; .global end_signature; end_signature:

#endif

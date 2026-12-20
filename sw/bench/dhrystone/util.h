// Replacement for riscv-tests' benchmarks/common/util.h.
#ifndef __UTIL_H
#define __UTIL_H

#include <stdint.h>
#include <stdio.h>

#define read_csr(reg) ({ unsigned long __tmp; asm volatile ("csrr %0, " #reg : "=r"(__tmp)); __tmp; })

void setStats(int enable);

#endif

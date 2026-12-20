// Replacement for riscv-tests' benchmarks/common/util.h on the perf testbench:
// "CSR" reads come from the testbench cycle counter, setStats() brackets the timed loop.
#ifndef __UTIL_H
#define __UTIL_H

#include <stdio.h>
#include "perf_io.h"

#define read_csr(reg) ((unsigned long)PERF_CYCLES)

static inline void setStats(int enable) { PERF_MARKER = enable ? 1 : 2; }

#endif

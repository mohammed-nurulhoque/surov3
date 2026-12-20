#include <stdio.h>
#include "surov.h"

static uint32_t cycle0, instret0;

// Prints raw counters; scripts/bench.sh derives CPI and DMIPS/MHz.
void setStats(int enable) {
  if (enable) {
    cycle0 = rdcycle();
    instret0 = rdinstret();
    return;
  }
  uint32_t cycles = rdcycle() - cycle0;
  uint32_t instret = rdinstret() - instret0;
  printf("BENCH dhrystone runs=%d cycles=%lu instret=%lu\n", NUMBER_OF_RUNS,
         (unsigned long)cycles, (unsigned long)instret);
}

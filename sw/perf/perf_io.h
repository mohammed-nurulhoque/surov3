// I/O block of hw/tb/perf_tb.sv, shared by every core in the comparison.
#ifndef PERF_IO_H
#define PERF_IO_H

#include <stdint.h>

#define PERF_IO(off) (*(volatile uint32_t *)(0x00F00000u + (off)))
#define PERF_PUTCHAR PERF_IO(0x00)
#define PERF_EXIT    PERF_IO(0x04)
#define PERF_MARKER  PERF_IO(0x08) // 1 = start, 2 = stop
#define PERF_CYCLES  PERF_IO(0x0C)

#endif

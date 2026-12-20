// Embench-IoT board hooks for the common Verilator performance testbench.
#include "perf_io.h"

void initialise_board(void) {}
void start_trigger(void) { PERF_MARKER = 1; }
void stop_trigger(void) { PERF_MARKER = 2; }

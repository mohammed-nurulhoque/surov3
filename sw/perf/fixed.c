// Small control kernels. Generate the input trace outside the timed region;
// read gains like runtime configuration, not compiler-foldable constants.
#include "perf_io.h"

static uint32_t samples[256];

#ifdef FILTER_Q31
static volatile int32_t alpha = 386547057;  // 0.18 in Q1.31

static uint32_t run(void) {
  int32_t a = alpha, y = 0;
  uint32_t sum = 0;
  for (unsigned i = 0; i < 256; ++i) {
    // Leave headroom so that the difference also fits in int32_t.
    int32_t x = (int32_t)(samples[i] & 0x3fffffff) - 0x20000000;
    y += (int32_t)(((int64_t)(x - y) * a) >> 31);
    sum += (uint32_t)y;
  }
  return sum;
}
#define EXPECTED 0x4e1af4aeu
#else
static volatile int32_t gain = 4148, kp = 653, ki = 11;

static int32_t clip(int32_t x, int32_t limit) {
  return x < 0 ? 0 : (x > limit ? limit : x);
}

static uint32_t run(void) {
  int32_t g = gain, p = kp, k = ki, integral = 0;
  uint32_t sum = 0;
  for (unsigned i = 0; i < 256; ++i) {
    int32_t adc = samples[i] & 4095;
    int32_t measured = ((adc - 33) * g + 2048) >> 12;
    int32_t error = 2048 - measured;
    integral = clip(integral + k * error, 4095 << 10);
    sum += clip((p * error + integral) >> 10, 4095);
  }
  return sum;
}
#define EXPECTED 0x1b856u
#endif

int main(void) {
  uint32_t s = 0x12345678;
  for (unsigned i = 0; i < 256; ++i) {
    s ^= s << 13;
    s ^= s >> 17;
    s ^= s << 5;
    samples[i] = s;
  }
  PERF_MARKER = 1;
  __asm__ volatile ("" ::: "memory");
  uint32_t sum = run();
  __asm__ volatile ("" : "+r"(sum) :: "memory");
  PERF_MARKER = 2;
  return sum != EXPECTED;
}

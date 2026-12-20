#ifndef SUROV_H
#define SUROV_H

#include <stdint.h>

static inline uint32_t rdcycle(void) {
  uint32_t v;
  asm volatile("rdcycle %0" : "=r"(v));
  return v;
}

static inline uint32_t rdinstret(void) {
  uint32_t v;
  asm volatile("rdinstret %0" : "=r"(v));
  return v;
}

#endif

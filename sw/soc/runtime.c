// Freestanding runtime for SuroSoc programs (no newlib, fits in a few hundred bytes).
#include <stddef.h>
#include "soc.h"

void uart_puts(const char *s) {
  while (*s) uart_putc(*s++);
}

void uart_puthex(uint32_t v) {
  for (int i = 28; i >= 0; i -= 4) uart_putc("0123456789abcdef"[(v >> i) & 0xf]);
}

void uart_putdec(uint32_t v) {
#if __riscv_xlen == 64 && defined(__riscv_abi_rve)
  // xPack GCC supports LP64E but ships no matching libgcc division helpers.
  static const uint32_t places[] = {
    1000000000, 100000000, 10000000, 1000000, 100000, 10000, 1000, 100, 10, 1
  };
  int started = 0;
  for (unsigned i = 0; i < sizeof(places) / sizeof(*places); ++i) {
    char digit = '0';
    while (v >= places[i]) { v -= places[i]; ++digit; }
    if (started || digit != '0' || places[i] == 1) {
      uart_putc(digit);
      started = 1;
    }
  }
#else
  char buf[10];
  int n = 0;
  do {
    buf[n++] = '0' + v % 10;
    v /= 10;
  } while (v);
  while (n) uart_putc(buf[--n]);
#endif
}

void exit(int code) {
  while (!(UART_STATUS & 1)) {}  // TX FIFO has room: earlier bytes are on their way
  SIM_HALT = (uint32_t)code;
  for (;;) {}
}

// The compiler may emit calls to these for struct copies and zeroing.
void *memset(void *d, int c, size_t n) {
  unsigned char *p = d;
  while (n--) *p++ = (unsigned char)c;
  return d;
}

void *memcpy(void *d, const void *s, size_t n) {
  unsigned char *p = d;
  const unsigned char *q = s;
  while (n--) *p++ = *q++;
  return d;
}

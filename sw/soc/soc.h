// SuroSoc register map (hw/spinal/surov3/soc/SuroSoc.scala).
#ifndef SOC_H
#define SOC_H

#include <stdint.h>

#define SOC_IO_BASE 0x10000000u
#define SOC_REG(off) (*(volatile uint32_t *)(SOC_IO_BASE + (off)))

#define UART_DATA   SOC_REG(0x00) // W: TX byte. R: RX byte, bit 31 set if empty
#define UART_STATUS SOC_REG(0x04) // bit 0: TX ready, bit 1: RX available
#define GPIO_OUT    SOC_REG(0x08)
#define GPIO_IN     SOC_REG(0x0C)
#define MTIME       SOC_REG(0x10)
#define MTIMEH      SOC_REG(0x14)
#define MTIMECMP    SOC_REG(0x18)
#define MTIMECMPH   SOC_REG(0x1C)
#define SIM_HALT    SOC_REG(0x20) // simulation exit code

#ifndef SOC_CLOCK_HZ
#define SOC_CLOCK_HZ 12000000u
#endif

static inline void uart_putc(char c) {
  while (!(UART_STATUS & 1)) {}
  UART_DATA = (uint8_t)c;
}

// Returns -1 when no byte is available.
static inline int uart_getc(void) {
  uint32_t v = UART_DATA;
  return (v & 0x80000000u) ? -1 : (int)(v & 0xff);
}

void uart_puts(const char *s);
void uart_puthex(uint32_t v);
void uart_putdec(uint32_t v);
void exit(int code) __attribute__((noreturn));

#endif

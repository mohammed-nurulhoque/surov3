// Hello world for SuroSoc. Built with -DSIM it halts the simulation (exit 0 on
// success); on hardware it keeps blinking the LEDs and echoing UART input.
#include "soc.h"
#include "surov.h"

static uint32_t fib(uint32_t n) { return n < 2 ? n : fib(n - 1) + fib(n - 2); }

int main(void) {
  uart_puts("Hello from SuroV3!\r\n");

  uint32_t c0 = rdcycle(), i0 = rdinstret();
  uint32_t f = fib(15);
  uint32_t cycles = rdcycle() - c0, insts = rdinstret() - i0;
  uart_puts("fib(15) = ");
  uart_putdec(f);
  uart_puts(" in ");
  uart_putdec(cycles);
  uart_puts(" cycles / ");
  uart_putdec(insts);
  uart_puts(" instructions\r\n");

#ifdef SIM
  for (uint32_t i = 0; i < 8; i++) GPIO_OUT = 1u << i;
  return f == 610 ? 0 : 1;
#else
  uint32_t leds = 1, next = MTIME;
  for (;;) {
    if ((int32_t)(MTIME - next) >= 0) {
      next += SOC_CLOCK_HZ / 2;
      GPIO_OUT = leds;
      leds = ((leds << 1) | (leds >> 6)) & 0x7f;
    }
    int c = uart_getc();
    if (c >= 0) uart_putc((char)c);
  }
#endif
}

// Machine-timer interrupt and ECALL exception test for SuroSoc (core built with traps).
#include "soc.h"

#define TICK_CYCLES 3000u
#define WANT_TICKS 5u

static volatile uint32_t ticks, ecalls;

static void arm_timer(void) {
  MTIMECMPH = 0xffffffffu;  // no spurious match while the low word changes
  MTIMECMP = MTIME + TICK_CYCLES;
  MTIMECMPH = MTIMEH;
}

void __attribute__((interrupt("machine"), aligned(4))) trap_handler(void) {
  uintptr_t cause, epc;
  asm volatile("csrr %0, mcause" : "=r"(cause));
  if (cause == ((UINTPTR_MAX / 2 + 1) | 7)) {
    ticks++;
    arm_timer();
  } else if (cause == 11) {
    asm volatile("csrr %0, mepc" : "=r"(epc));
    asm volatile("csrw mepc, %0" ::"r"(epc + 4));
    ecalls++;
  } else {
    uart_puts("unexpected trap, mcause=");
    uart_puthex(cause);
    uart_puts("\r\n");
    exit(2);
  }
}

int main(void) {
  uart_puts("interrupt test\r\n");
  asm volatile("csrw mtvec, %0" ::"r"(trap_handler));

  asm volatile("ecall");
  asm volatile("ecall");

  arm_timer();
  asm volatile("csrs mie, %0" ::"r"(1u << 7));      // MTIE
  asm volatile("csrs mstatus, %0" ::"r"(1u << 3));  // MIE
  uint32_t spins = 0;
  while (ticks < WANT_TICKS) spins++;
  asm volatile("csrc mstatus, %0" ::"r"(1u << 3));

  uart_puts("ecalls=");
  uart_putdec(ecalls);
  uart_puts(" ticks=");
  uart_putdec(ticks);
  uart_puts(" spins=");
  uart_putdec(spins);
  uart_puts("\r\n");
  return (ecalls == 2 && ticks == WANT_TICKS && spins > 0) ? 0 : 1;
}

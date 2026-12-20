// newlib stubs over the perf testbench I/O block (no CSRs or ECALL needed).
#include <errno.h>
#include <stddef.h>
#include <sys/stat.h>
#include "perf_io.h"

int _write(int fd, const void *buf, size_t count) {
  (void)fd;
  const char *p = buf;
  for (size_t i = 0; i < count; i++) PERF_PUTCHAR = (uint8_t)p[i];
  return (int)count;
}

void _exit(int status) {
  PERF_EXIT = (uint32_t)status;
  for (;;) {}
}

void *_sbrk(ptrdiff_t incr) {
  extern char _end[];
  static char *heap = _end;
  char *prev = heap;
  heap += incr;
  return prev;
}

int _close(int fd) { (void)fd; return -1; }
int _fstat(int fd, struct stat *st) { (void)fd; st->st_mode = S_IFCHR; return 0; }
int _isatty(int fd) { (void)fd; return 1; }
int _lseek(int fd, int off, int whence) { (void)fd; (void)off; (void)whence; return 0; }
int _read(int fd, void *buf, size_t n) { (void)fd; (void)buf; (void)n; return 0; }
int _kill(int pid, int sig) { (void)pid; (void)sig; errno = EINVAL; return -1; }
int _getpid(void) { return 1; }

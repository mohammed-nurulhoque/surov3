// Minimal newlib stubs. The simulator intercepts ECALL with the syscall number
// in a5 (RV32E has no a7) and implements write(64) and exit(93).
#include <errno.h>
#include <stddef.h>
#include <sys/stat.h>

#define SYS_write 64
#define SYS_exit  93

static long surov_syscall(long n, long a0, long a1, long a2) {
  register long r_a0 asm("a0") = a0;
  register long r_a1 asm("a1") = a1;
  register long r_a2 asm("a2") = a2;
  register long r_a5 asm("a5") = n;
  asm volatile("ecall" : "+r"(r_a0) : "r"(r_a1), "r"(r_a2), "r"(r_a5) : "memory");
  return r_a0;
}

int _write(int fd, const void *buf, size_t count) {
  surov_syscall(SYS_write, fd, (long)buf, (long)count);
  return (int)count;
}

void _exit(int status) {
  surov_syscall(SYS_exit, status, 0, 0);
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

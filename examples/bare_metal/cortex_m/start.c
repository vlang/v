/* The C half of the Cortex-M platform module.
 *
 * V's C backend has no ARM inline assembly, so the leaves that need it stay
 * here: ARM semihosting, the linker-script symbols Reset_Handler reads, and the
 * newlib system-call stubs. The vector table, Reset_Handler and the V runtime
 * hooks are in start.v.
 */

#include <errno.h>
#include <stdint.h>
#include <sys/stat.h>

/* ARM semihosting: r0 = operation, r1 = argument, then BKPT 0xAB. */
static int semihost(int op, void *arg) {
    register int r0 __asm__("r0") = op;
    register void *r1 __asm__("r1") = arg;
    __asm__ volatile("bkpt 0xAB" : "+r"(r0) : "r"(r1) : "memory");
    return r0;
}

void semihost_write0(const char *s) {
    semihost(0x04, (void *)s);
}

void semihost_exit(int code) {
    /* SYS_EXIT_EXTENDED takes an ADP_Stopped_ApplicationExit reason and the
     * exit code. */
    struct { int reason; int code; } args = { 0x20026, code };
    semihost(0x20, &args);
    for (;;) {
    }
}

/* ---- linker script symbols ---- */

extern uint32_t _sidata, _sdata, _edata, _sbss, _ebss, _estack, _end;

uint32_t *platform_sidata(void) { return &_sidata; }
uint32_t *platform_sdata(void) { return &_sdata; }
uint32_t *platform_edata(void) { return &_edata; }
uint32_t *platform_sbss(void) { return &_sbss; }
uint32_t *platform_ebss(void) { return &_ebss; }

/* ---- newlib system call stubs ---- */

static char *heap_end;

void *_sbrk(int incr) {
    if (heap_end == 0) {
        heap_end = (char *)&_end;
    }
    char *previous = heap_end;
    if (heap_end + incr > (char *)&_estack) {
        errno = ENOMEM;
        return (void *)-1;
    }
    heap_end += incr;
    return previous;
}

int _write(int fd, const void *buf, unsigned len) {
    (void)fd;
    (void)buf;
    return (int)len;
}

int _read(int fd, char *buf, unsigned len) {
    (void)fd;
    (void)buf;
    (void)len;
    return 0;
}

int _close(int fd) {
    (void)fd;
    return -1;
}

int _lseek(int fd, int offset, int whence) {
    (void)fd;
    (void)offset;
    (void)whence;
    return 0;
}

int _fstat(int fd, struct stat *st) {
    (void)fd;
    st->st_mode = S_IFCHR;
    return 0;
}

int _isatty(int fd) {
    (void)fd;
    return 1;
}

int _getpid(void) {
    return 1;
}

int _kill(int pid, int sig) {
    (void)pid;
    (void)sig;
    errno = EINVAL;
    return -1;
}

void _exit(int code) {
    semihost_exit(code);
}

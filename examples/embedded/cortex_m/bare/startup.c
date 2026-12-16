/* Startup code for the Cortex-M example: the vector table, the reset handler,
 * ARM semihosting output and the newlib system call stubs.
 *
 * V's generated program is an ordinary C `main`, so the reset handler only has
 * to initialise the C runtime data and call it. Newlib supplies memcpy, memset,
 * strlen and friends; the stubs below are the platform side of its libc.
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

void semihost_write(int fd, void *buf, unsigned len) {
    /* SYS_WRITE parameter block: handle, buffer, length. */
    struct { int fd; void *buf; unsigned len; } args = { fd, buf, len };
    semihost(0x05, &args);
}

void semihost_write0(const char *s) {
    semihost(0x04, (void *)s);
}

void semihost_exit(int code) {
    /* SYS_EXIT_EXTENDED takes an ADP_Stopped_ApplicationExit reason and exit code. */
    struct { int reason; int code; } args = { 0x20026, code };
    semihost(0x20, &args);
    for (;;) {
    }
}

/* Linker script symbols. */
extern uint32_t _estack;
extern uint32_t _sidata, _sdata, _edata, _sbss, _ebss, _end;
extern int main(int argc, char **argv);

void Reset_Handler(void);
void Default_Handler(void);
void semihost_exit(int code);

__attribute__((section(".vectors"), used))
void (*const vector_table[16])(void) = {
    (void (*)(void))&_estack,
    Reset_Handler,
    Default_Handler, /* NMI */
    Default_Handler, /* HardFault */
    Default_Handler, /* MemManage */
    Default_Handler, /* BusFault */
    Default_Handler, /* UsageFault */
    0,
    0,
    0,
    0,
    Default_Handler, /* SVCall */
    Default_Handler, /* DebugMonitor */
    0,
    Default_Handler, /* PendSV */
    Default_Handler, /* SysTick */
};

void Default_Handler(void) {
    /* A fault must not hang the emulator: exit with a distinct status. */
    semihost_exit(2);
    for (;;) {
    }
}

void Reset_Handler(void) {
    uint32_t *src = &_sidata;
    for (uint32_t *dst = &_sdata; dst < &_edata;) {
        *dst++ = *src++;
    }
    for (uint32_t *dst = &_sbss; dst < &_ebss;) {
        *dst++ = 0;
    }
    main(0, 0);
    semihost_exit(0);
}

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
    semihost_write(fd, (void *)buf, len);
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

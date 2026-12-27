// Compile separately from the snapshot so FTLC owns the stdio declarations.
#include <stdio.h>
#include <stdarg.h>

FILE *__stdinp, *__stdoutp, *__stderrp;

__attribute__((constructor)) static void init_streams(void) {
    __stdinp = (void *)stdin;
    __stdoutp = (void *)stdout;
    __stderrp = (void *)stderr;
}

// The thread attributes belong to FTLC. Report ENOTSUP for the optional
// Darwin scheduling hint instead of passing them to libSystem.
int vmac_qos(void *attr, unsigned qos, int priority) {
    return 45;
}

// Darwin arm64 puts variadic arguments on the stack. FTLC only imports fixed
// signatures, so consume the eight argument registers before the stack slot.
// The flags passed by the snapshot are already Darwin flags.
__attribute__((import_name("open")))
int native_open(const char *, int, long, long, long, long, long, long, long);
__attribute__((import_name("openat")))
int native_openat(int, const char *, int, long, long, long, long, long, long);
__attribute__((import_name("fcntl")))
int native_fcntl(int, int, long, long, long, long, long, long, long);

enum { darwin_o_creat = 0x200, darwin_f_setlk = 8, darwin_f_setlkw = 9 };

int vmac_open(const char *path, int flags, ...) {
    va_list args;
    va_start(args, flags);
    int mode = (flags & darwin_o_creat) ? va_arg(args, int) : 0;
    va_end(args);
    return native_open(path, flags, 0, 0, 0, 0, 0, 0, mode);
}

int vmac_openat(int dir, const char *path, int flags, ...) {
    va_list args;
    va_start(args, flags);
    int mode = (flags & darwin_o_creat) ? va_arg(args, int) : 0;
    va_end(args);
    return native_openat(dir, path, flags, 0, 0, 0, 0, 0, mode);
}

int vmac_fcntl(int fd, int cmd, ...) {
    va_list args;
    va_start(args, cmd);
    long arg = cmd == darwin_f_setlk || cmd == darwin_f_setlkw
        ? (long)va_arg(args, void *) : va_arg(args, int);
    va_end(args);
    return native_fcntl(fd, cmd, 0, 0, 0, 0, 0, 0, arg);
}

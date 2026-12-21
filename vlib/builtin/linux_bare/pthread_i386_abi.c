// C runtime shims for the i386 bare runtime. Threads, mutexes, rwlocks and
// semaphores are implemented by V's bare runtime itself; this file keeps the
// pieces the C ABI still calls: the shared errno cell, strerror and the
// 32-bit timespec conversion for clock_gettime/nanosleep.
#include <errno.h>
#include <signal.h>
#include <stdint.h>
#include <string.h>
#include <sys/types.h>
#include <time.h>
#include <unistd.h>

// The C ABI uses the native errno cell, as on the other freestanding targets;
// bf_* wrappers keep their own normalized cell. The V runtime declares it
// thread-local once freestanding threads are enabled, so the C reference must
// be thread-local too.
extern __thread int bf_native_errno_cell;

int *__errno_location(void) {
    return &bf_native_errno_cell;
}

// The i386 runtime has no signal-driven cancellation: the shield is a no-op and
// a caller-requested cancel type is accepted but never acted on.
uint32_t v_cancel_shield_enter(void) {
    return 0;
}

void v_cancel_shield_leave(uint32_t state) {
    (void)state;
}

int pthread_setcanceltype(int type, int *oldtype) {
    (void)type;
    if (oldtype != 0) {
        *oldtype = 0; /* PTHREAD_CANCEL_DEFERRED */
    }
    return 0;
}

// Thread identity for stdio's recursive stream locks: the TLS self pointer.
uintptr_t v_pthread_tls_identity(void) {
    uintptr_t self;
    __asm__ volatile("movl %%gs:0, %0" : "=r"(self));
    return self;
}

char *strerror(int code) {
    (void)code;
    return (char *)"error";
}

// The libc signal-set helpers. Only the first 64 signals reach the kernel.
int sigemptyset(sigset_t *set) {
    memset(set, 0, sizeof *set);
    return 0;
}

int sigaddset(sigset_t *set, int number) {
    if (number < 1 || number > 64) {
        errno = EINVAL;
        return -1;
    }
    ((unsigned long long *)set)[0] |= 1ULL << (number - 1);
    return 0;
}

int sigprocmask(int how, const sigset_t *set, sigset_t *oldset) {
    unsigned long long newmask = set ? *(const unsigned long long *)set : 0;
    unsigned long long oldmask = 0;
    long result;
    __asm__ volatile ("int $0x80"
                      : "=a"(result)
                      : "a"(175 /* __NR_rt_sigprocmask */), "b"(how), "c"(set ? &newmask : 0),
                        "d"(oldset ? &oldmask : 0), "S"(8)
                      : "memory");
    if (result < 0) {
        errno = (int)-result;
        return -1;
    }
    if (oldset) {
        memset(oldset, 0, sizeof *oldset);
        *(unsigned long long *)oldset = oldmask;
    }
    return 0;
}

// The kernel's time64 timespec. The C header's `struct timespec` is only
// 8 bytes on i386 unless the build defines _TIME_BITS=64, so the shims
// convert between the two instead of passing the caller's struct through.
struct v_i386_kernel_timespec {
    long long tv_sec;
    long long tv_nsec;
};

// The native 32-bit timespec for the legacy syscalls on kernels before 5.1.
struct v_i386_old_timespec {
    long tv_sec;
    long tv_nsec;
};

static long v_i386_syscall4(long number, long a, long b, long c, long d) {
    long result;
    __asm__ volatile ("int $0x80"
                      : "=a"(result)
                      : "a"(number), "b"(a), "c"(b), "d"(c), "S"(d)
                      : "memory");
    return result;
}

static int v_i386_syscall_result(long result) {
    if ((unsigned long)result >= (unsigned long)-4095) {
        errno = (int)-result;
        return -1;
    }
    return (int)result;
}

int clock_gettime(clockid_t clock, struct timespec *tp) {
    struct v_i386_kernel_timespec ts64 = {0, 0};
    // clock_gettime64
    long result = v_i386_syscall4(403, (long)clock, (long)&ts64, 0, 0);
    if (result == -ENOSYS) {
        struct v_i386_old_timespec ts32 = {0, 0};
        // clock_gettime
        result = v_i386_syscall4(265, (long)clock, (long)&ts32, 0, 0);
        ts64.tv_sec = ts32.tv_sec;
        ts64.tv_nsec = ts32.tv_nsec;
    }
    if (result == 0 && tp != 0) {
        tp->tv_sec = (time_t)ts64.tv_sec;
        tp->tv_nsec = (long)ts64.tv_nsec;
    }
    return v_i386_syscall_result(result);
}

// The id accessors are libc ABI symbols that os.getuid() and friends call.
// The 32-bit variants return the full id on every i386 kernel.
uid_t getuid(void) {
    return (uid_t)v_i386_syscall4(199, 0, 0, 0, 0);
}

gid_t getgid(void) {
    return (gid_t)v_i386_syscall4(200, 0, 0, 0, 0);
}

uid_t geteuid(void) {
    return (uid_t)v_i386_syscall4(201, 0, 0, 0, 0);
}

gid_t getegid(void) {
    return (gid_t)v_i386_syscall4(202, 0, 0, 0, 0);
}

int nanosleep(const struct timespec *request, struct timespec *remaining) {
    struct v_i386_kernel_timespec req64 = {0, 0};
    struct v_i386_kernel_timespec rem64 = {0, 0};
    if (request == 0) {
        errno = EFAULT;
        return -1;
    }
    req64.tv_sec = (long long)request->tv_sec;
    req64.tv_nsec = (long long)request->tv_nsec;
    // clock_nanosleep_time64(CLOCK_MONOTONIC, 0, ...)
    long result = v_i386_syscall4(407, 1, 0, (long)&req64, (long)&rem64);
    if (result == -ENOSYS) {
        struct v_i386_old_timespec req32 = {(long)request->tv_sec, request->tv_nsec};
        struct v_i386_old_timespec rem32 = {0, 0};
        // nanosleep
        result = v_i386_syscall4(162, (long)&req32, (long)&rem32, 0, 0);
        rem64.tv_sec = rem32.tv_sec;
        rem64.tv_nsec = rem32.tv_nsec;
    }
    if (result == -EINTR && remaining != 0) {
        remaining->tv_sec = (time_t)rem64.tv_sec;
        remaining->tv_nsec = (long)rem64.tv_nsec;
    }
    return v_i386_syscall_result(result);
}

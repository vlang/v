// Single-threaded i386 bring-up shims for the sync module's libc fallback.
// There is no bare thread runtime on i386 yet: these entry points only make
// the global mutexes and semaphores link and behave correctly while one
// thread runs. Mutex and rwlock operations are no-ops because a single
// thread can always acquire them; the semaphore keeps its count in a static
// word because glibc's sem_t layout is private.
#include <errno.h>
#include <pthread.h>
#include <semaphore.h>
#include <signal.h>
#include <string.h>
#include <time.h>

int pthread_mutex_init(pthread_mutex_t *mutex, const pthread_mutexattr_t *attr) {
    (void)attr;
    memset(mutex, 0, sizeof(*mutex));
    return 0;
}

int pthread_mutex_lock(pthread_mutex_t *mutex) {
    (void)mutex;
    return 0;
}

int pthread_mutex_trylock(pthread_mutex_t *mutex) {
    (void)mutex;
    return 0;
}

int pthread_mutex_unlock(pthread_mutex_t *mutex) {
    (void)mutex;
    return 0;
}

int pthread_mutex_destroy(pthread_mutex_t *mutex) {
    (void)mutex;
    return 0;
}

int pthread_rwlockattr_init(pthread_rwlockattr_t *attr) {
    (void)attr;
    return 0;
}

int pthread_rwlockattr_destroy(pthread_rwlockattr_t *attr) {
    (void)attr;
    return 0;
}

int pthread_rwlock_init(pthread_rwlock_t *rwlock, const pthread_rwlockattr_t *attr) {
    (void)attr;
    memset(rwlock, 0, sizeof(*rwlock));
    return 0;
}

int pthread_rwlock_rdlock(pthread_rwlock_t *rwlock) {
    (void)rwlock;
    return 0;
}

int pthread_rwlock_tryrdlock(pthread_rwlock_t *rwlock) {
    (void)rwlock;
    return 0;
}

int pthread_rwlock_wrlock(pthread_rwlock_t *rwlock) {
    (void)rwlock;
    return 0;
}

int pthread_rwlock_trywrlock(pthread_rwlock_t *rwlock) {
    (void)rwlock;
    return 0;
}

int pthread_rwlock_unlock(pthread_rwlock_t *rwlock) {
    (void)rwlock;
    return 0;
}

int pthread_rwlock_destroy(pthread_rwlock_t *rwlock) {
    (void)rwlock;
    return 0;
}

static unsigned v_i386_sem_value = 0;

int sem_init(sem_t *sem, int pshared, unsigned value) {
    (void)sem;
    (void)pshared;
    v_i386_sem_value = value;
    return 0;
}

int sem_post(sem_t *sem) {
    (void)sem;
    v_i386_sem_value++;
    return 0;
}

int sem_wait(sem_t *sem) {
    (void)sem;
    if (v_i386_sem_value == 0) {
        errno = EAGAIN;
        return -1;
    }
    v_i386_sem_value--;
    return 0;
}

int sem_trywait(sem_t *sem) {
    return sem_wait(sem);
}

int sem_timedwait(sem_t *sem, const struct timespec *timeout) {
    (void)timeout;
    return sem_wait(sem);
}

int sem_destroy(sem_t *sem) {
    (void)sem;
    return 0;
}

// The runtime and the C ABI share one errno cell in a standalone build.
// The C ABI uses the native errno cell, as on the other freestanding targets;
// bf_* wrappers keep their own normalized cell.
extern int bf_native_errno_cell;

int *__errno_location(void) {
    return &bf_native_errno_cell;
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

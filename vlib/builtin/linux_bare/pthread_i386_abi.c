// i386 bare-runtime pthread and semaphore ABI.
//
// The bare thread core provides threads, but the sync module's C fallback
// still calls the pthread entry points, so this file implements them on top
// of the kernel futex (240). Opaque libc objects are treated as storage: word
// 0 (and word 1 for rwlocks) is ours, and the zeroed static initializers mean
// "unlocked".
#include <errno.h>
#include <limits.h>
#include <pthread.h>
#include <semaphore.h>
#include <string.h>
#include <time.h>

// ---- kernel entry points -------------------------------------------------

static int v_i386_futex(int *address, int operation, int value, const struct timespec *timeout) {
    int result;
    __asm__ volatile ("int $0x80"
                      : "=a" (result)
                      : "a" (240), "b" (address), "c" (operation), "d" (value), "S" (timeout)
                      : "memory");
    return result;
}

// The runtime and the C ABI share one errno cell in a standalone build.
extern int bf_last_errno_cell;

int *__errno_location(void) {
    return &bf_last_errno_cell;
}

char *strerror(int code) {
    (void)code;
    return (char *)"error";
}

// i386 uses the native 32-bit time ABI: its glibc timespec has 32-bit fields.
int clock_gettime(clockid_t clock, struct timespec *tp) {
    long result;
    __asm__ volatile ("int $0x80"
                      : "=a" (result)
                      : "a" (265), "b" ((long)clock), "c" (tp)
                      : "memory");
    if ((unsigned long)result >= (unsigned long)-4095) {
        errno = (int)-result;
        return -1;
    }
    return (int)result;
}

int nanosleep(const struct timespec *request, struct timespec *remaining) {
    long result;
    __asm__ volatile ("int $0x80"
                      : "=a" (result)
                      : "a" (162), "b" (request), "c" (remaining)
                      : "memory");
    if ((unsigned long)result >= (unsigned long)-4095) {
        errno = (int)-result;
        return -1;
    }
    return (int)result;
}

// v_i386_relative turns an absolute CLOCK_REALTIME deadline into a duration.
// Returns 1 while time remains, 0 after the deadline, -1 on a clock error.
static int v_i386_relative(const struct timespec *deadline, struct timespec *relative) {
    struct timespec now;
    if (clock_gettime(CLOCK_REALTIME, &now) != 0) {
        return -1;
    }
    relative->tv_sec = deadline->tv_sec - now.tv_sec;
    relative->tv_nsec = deadline->tv_nsec - now.tv_nsec;
    if (relative->tv_nsec < 0) {
        relative->tv_sec--;
        relative->tv_nsec += 1000000000;
    }
    return relative->tv_sec < 0 || (relative->tv_sec == 0 && relative->tv_nsec <= 0) ? 0 : 1;
}

// ---- mutex ---------------------------------------------------------------

// 0 unlocked, 1 locked, 2 locked with possible waiters.
static int v_i386_mutex_lock(int *word) {
    int expected = 0;
    if (__atomic_compare_exchange_n(word, &expected, 1, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)) {
        return 0;
    }
    for (;;) {
        // Exchange leaves the waiters bit set while the lock is held, so the
        // next unlock still wakes the threads that stayed parked.
        if (__atomic_exchange_n(word, 2, __ATOMIC_ACQUIRE) == 0) {
            return 0;
        }
        v_i386_futex(word, 0, 2, NULL);
    }
}

static int v_i386_mutex_unlock(int *word) {
    if (__atomic_exchange_n(word, 0, __ATOMIC_RELEASE) == 2) {
        v_i386_futex(word, 1, 1, NULL);
    }
    return 0;
}

int pthread_mutex_init(pthread_mutex_t *mutex, const pthread_mutexattr_t *attr) {
    (void)attr;
    memset(mutex, 0, sizeof(*mutex));
    return 0;
}

int pthread_mutex_lock(pthread_mutex_t *mutex) {
    return v_i386_mutex_lock((int *)mutex);
}

int pthread_mutex_trylock(pthread_mutex_t *mutex) {
    int expected = 0;
    if (__atomic_compare_exchange_n((int *)mutex, &expected, 1, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)) {
        return 0;
    }
    return EBUSY;
}

int pthread_mutex_unlock(pthread_mutex_t *mutex) {
    return v_i386_mutex_unlock((int *)mutex);
}

int pthread_mutex_destroy(pthread_mutex_t *mutex) {
    (void)mutex;
    return 0;
}

// ---- read/write lock -----------------------------------------------------

// word 0 counts readers, word 1 is the writer flag.
int pthread_rwlockattr_init(pthread_rwlockattr_t *attr) {
    memset(attr, 0, sizeof(*attr));
    return 0;
}

int pthread_rwlockattr_destroy(pthread_rwlockattr_t *attr) {
    (void)attr;
    return 0;
}

int pthread_rwlockattr_setkind_np(pthread_rwlockattr_t *attr, int kind) {
    (void)attr;
    (void)kind;
    return 0;
}

int pthread_rwlock_init(pthread_rwlock_t *rwlock, const pthread_rwlockattr_t *attr) {
    (void)attr;
    memset(rwlock, 0, sizeof(*rwlock));
    return 0;
}

int pthread_rwlock_rdlock(pthread_rwlock_t *rwlock) {
    int *readers = (int *)rwlock;
    int *writer = readers + 1;
    for (;;) {
        while (__atomic_load_n(writer, __ATOMIC_ACQUIRE) != 0) {
            v_i386_futex(writer, 0, 1, NULL);
        }
        __atomic_add_fetch(readers, 1, __ATOMIC_ACQUIRE);
        if (__atomic_load_n(writer, __ATOMIC_ACQUIRE) == 0) {
            return 0;
        }
        __atomic_sub_fetch(readers, 1, __ATOMIC_RELEASE);
        v_i386_futex(readers, 1, 1, NULL);
    }
}

int pthread_rwlock_tryrdlock(pthread_rwlock_t *rwlock) {
    int *readers = (int *)rwlock;
    int *writer = readers + 1;
    if (__atomic_load_n(writer, __ATOMIC_ACQUIRE) != 0) {
        return EBUSY;
    }
    __atomic_add_fetch(readers, 1, __ATOMIC_ACQUIRE);
    if (__atomic_load_n(writer, __ATOMIC_ACQUIRE) != 0) {
        __atomic_sub_fetch(readers, 1, __ATOMIC_RELEASE);
        v_i386_futex(readers, 1, 1, NULL);
        return EBUSY;
    }
    return 0;
}

int pthread_rwlock_wrlock(pthread_rwlock_t *rwlock) {
    int *readers = (int *)rwlock;
    int *writer = readers + 1;
    for (;;) {
        int expected = 0;
        if (__atomic_compare_exchange_n(writer, &expected, 1, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)) {
            break;
        }
        v_i386_futex(writer, 0, 1, NULL);
    }
    int count;
    while ((count = __atomic_load_n(readers, __ATOMIC_ACQUIRE)) != 0) {
        v_i386_futex(readers, 0, count, NULL);
    }
    return 0;
}

int pthread_rwlock_trywrlock(pthread_rwlock_t *rwlock) {
    int *readers = (int *)rwlock;
    int *writer = readers + 1;
    int expected = 0;
    if (!__atomic_compare_exchange_n(writer, &expected, 1, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)) {
        return EBUSY;
    }
    if (__atomic_load_n(readers, __ATOMIC_ACQUIRE) != 0) {
        __atomic_store_n(writer, 0, __ATOMIC_RELEASE);
        v_i386_futex(writer, 1, 1, NULL);
        return EBUSY;
    }
    return 0;
}

int pthread_rwlock_unlock(pthread_rwlock_t *rwlock) {
    int *readers = (int *)rwlock;
    int *writer = readers + 1;
    if (__atomic_load_n(writer, __ATOMIC_ACQUIRE) != 0) {
        __atomic_store_n(writer, 0, __ATOMIC_RELEASE);
        v_i386_futex(writer, 1, 1, NULL);
        v_i386_futex(readers, 1, INT_MAX, NULL);
        return 0;
    }
    if (__atomic_sub_fetch(readers, 1, __ATOMIC_RELEASE) == 0) {
        v_i386_futex(readers, 1, INT_MAX, NULL);
    }
    return 0;
}

int pthread_rwlock_destroy(pthread_rwlock_t *rwlock) {
    (void)rwlock;
    return 0;
}

// ---- condition variable --------------------------------------------------

int pthread_condattr_init(pthread_condattr_t *attr) {
    memset(attr, 0, sizeof(*attr));
    return 0;
}

int pthread_condattr_destroy(pthread_condattr_t *attr) {
    (void)attr;
    return 0;
}

int pthread_condattr_setpshared(pthread_condattr_t *attr, int pshared) {
    (void)attr;
    (void)pshared;
    return 0;
}

int pthread_cond_init(pthread_cond_t *cond, const pthread_condattr_t *attr) {
    (void)attr;
    memset(cond, 0, sizeof(*cond));
    return 0;
}

int pthread_cond_wait(pthread_cond_t *cond, pthread_mutex_t *mutex) {
    int *sequence = (int *)cond;
    int value = __atomic_load_n(sequence, __ATOMIC_ACQUIRE);
    pthread_mutex_unlock(mutex);
    v_i386_futex(sequence, 0, value, NULL);
    pthread_mutex_lock(mutex);
    return 0;
}

int pthread_cond_timedwait(pthread_cond_t *cond, pthread_mutex_t *mutex, const struct timespec *deadline) {
    int *sequence = (int *)cond;
    int value = __atomic_load_n(sequence, __ATOMIC_ACQUIRE);
    pthread_mutex_unlock(mutex);
    int result = 0;
    for (;;) {
        if (__atomic_load_n(sequence, __ATOMIC_ACQUIRE) != value) {
            break;
        }
        struct timespec slice;
        int state = v_i386_relative(deadline, &slice);
        if (state <= 0) {
            result = ETIMEDOUT;
            break;
        }
        if (slice.tv_sec > 0 || slice.tv_nsec > 1000000) {
            slice.tv_sec = 0;
            slice.tv_nsec = 1000000;
        }
        nanosleep(&slice, NULL);
    }
    pthread_mutex_lock(mutex);
    if (result != 0) {
        errno = result;
        return -1;
    }
    return 0;
}

int pthread_cond_signal(pthread_cond_t *cond) {
    int *sequence = (int *)cond;
    __atomic_add_fetch(sequence, 1, __ATOMIC_RELEASE);
    v_i386_futex(sequence, 1, 1, NULL);
    return 0;
}

int pthread_cond_broadcast(pthread_cond_t *cond) {
    int *sequence = (int *)cond;
    __atomic_add_fetch(sequence, 1, __ATOMIC_RELEASE);
    v_i386_futex(sequence, 1, INT_MAX, NULL);
    return 0;
}

int pthread_cond_destroy(pthread_cond_t *cond) {
    (void)cond;
    return 0;
}

// ---- semaphore -----------------------------------------------------------

// word 0 is the permit count; it is also the futex word.
int sem_init(sem_t *sem, int pshared, unsigned value) {
    (void)pshared;
    __atomic_store_n((unsigned *)sem, value, __ATOMIC_RELEASE);
    return 0;
}

int sem_post(sem_t *sem) {
    unsigned *count = (unsigned *)sem;
    __atomic_add_fetch(count, 1, __ATOMIC_RELEASE);
    v_i386_futex((int *)count, 1, 1, NULL);
    return 0;
}

int sem_wait(sem_t *sem) {
    unsigned *count = (unsigned *)sem;
    for (;;) {
        unsigned value = __atomic_load_n(count, __ATOMIC_RELAXED);
        if (value != 0) {
            if (__atomic_compare_exchange_n(count, &value, value - 1, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)) {
                return 0;
            }
            continue;
        }
        v_i386_futex((int *)count, 0, 0, NULL);
    }
}

int sem_trywait(sem_t *sem) {
    unsigned *count = (unsigned *)sem;
    unsigned value = __atomic_load_n(count, __ATOMIC_RELAXED);
    for (;;) {
        if (value == 0) {
            errno = EAGAIN;
            return -1;
        }
        if (__atomic_compare_exchange_n(count, &value, value - 1, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)) {
            return 0;
        }
    }
}

int sem_timedwait(sem_t *sem, const struct timespec *deadline) {
    unsigned *count = (unsigned *)sem;
    for (;;) {
        unsigned value = __atomic_load_n(count, __ATOMIC_RELAXED);
        if (value != 0) {
            if (__atomic_compare_exchange_n(count, &value, value - 1, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)) {
                return 0;
            }
            continue;
        }
        struct timespec relative;
        int state = v_i386_relative(deadline, &relative);
        if (state < 0) {
            return -1;
        }
        if (state == 0) {
            errno = ETIMEDOUT;
            return -1;
        }
        int result = v_i386_futex((int *)count, 0, 0, &relative);
        if (result == -ETIMEDOUT) {
            errno = ETIMEDOUT;
            return -1;
        }
    }
}

int sem_destroy(sem_t *sem) {
    (void)sem;
    return 0;
}

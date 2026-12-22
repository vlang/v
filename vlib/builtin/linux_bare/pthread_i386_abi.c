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
#include <signal.h>
#include <stdint.h>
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

// C code has its own thread-local errno, separate from V's bf errno cells
// (libc_services.c does the same for the 64-bit ABI).
static __thread int v_i386_c_errno;

int *__errno_location(void) {
    return &v_i386_c_errno;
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

ssize_t write(int fd, const void *buffer, size_t count) {
    long result = v_i386_syscall4(4, (long)fd, (long)buffer, (long)count, 0);
    return (ssize_t)v_i386_syscall_result(result);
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

// ---- thread identity and TLS keys ---------------------------------------

// The TCB starts at %gs:0. Word 0 is the self pointer; words 1.. are the
// pthread key slots. V reserves the same space in bare_i386_tcb_size.
#define V_I386_KEY_COUNT 64

static struct {
    int used;
    void (*destructor)(void *);
} v_i386_keys[V_I386_KEY_COUNT];
static int v_i386_key_lock;

static void *v_i386_tcb(void) {
    void *tcb;
    __asm__ volatile ("movl %%gs:0, %0" : "=r" (tcb));
    return tcb;
}

static void **v_i386_key_slot(unsigned int key) {
    return &((void **)v_i386_tcb())[1 + key];
}

pthread_t pthread_self(void) {
    return (pthread_t)v_i386_tcb();
}

int pthread_equal(pthread_t first, pthread_t second) {
    return first == second;
}

int pthread_key_create(pthread_key_t *key, void (*destructor)(void *)) {
    v_i386_mutex_lock(&v_i386_key_lock);
    for (unsigned int i = 0; i < V_I386_KEY_COUNT; i++) {
        if (!v_i386_keys[i].used) {
            v_i386_keys[i].used = 1;
            v_i386_keys[i].destructor = destructor;
            *key = i;
            v_i386_mutex_unlock(&v_i386_key_lock);
            return 0;
        }
    }
    v_i386_mutex_unlock(&v_i386_key_lock);
    return EAGAIN;
}

int pthread_key_delete(pthread_key_t key) {
    if (key >= V_I386_KEY_COUNT) {
        return EINVAL;
    }
    v_i386_mutex_lock(&v_i386_key_lock);
    int result = v_i386_keys[key].used ? 0 : EINVAL;
    v_i386_keys[key].used = 0;
    v_i386_keys[key].destructor = NULL;
    v_i386_mutex_unlock(&v_i386_key_lock);
    return result;
}

void *pthread_getspecific(pthread_key_t key) {
    if (key >= V_I386_KEY_COUNT || !v_i386_keys[key].used) {
        return NULL;
    }
    return *v_i386_key_slot(key);
}

int pthread_setspecific(pthread_key_t key, const void *value) {
    if (key >= V_I386_KEY_COUNT || !v_i386_keys[key].used) {
        return EINVAL;
    }
    *v_i386_key_slot(key) = (void *)value;
    return 0;
}

// v_i386_thread_cleanup runs key destructors when a bare thread exits.
void v_i386_thread_cleanup(void) {
    for (int round = 0; round < 4; round++) {
        int invoked = 0;
        for (unsigned int i = 0; i < V_I386_KEY_COUNT; i++) {
            void **slot = v_i386_key_slot(i);
            void *value = *slot;
            if (value == NULL) {
                continue;
            }
            *slot = NULL;
            void (*destructor)(void *) = v_i386_keys[i].destructor;
            if (destructor != NULL) {
                destructor(value);
                invoked = 1;
            }
        }
        if (!invoked) {
            break;
        }
    }
}

int pthread_once(pthread_once_t *once, void (*initializer)(void)) {
    int *word = (int *)once;
    int value = __atomic_load_n(word, __ATOMIC_ACQUIRE);
    if (value == 2) {
        return 0;
    }
    if (value == 0
        && __atomic_compare_exchange_n(word, &value, 1, 0, __ATOMIC_ACQUIRE, __ATOMIC_ACQUIRE)) {
        initializer();
        __atomic_store_n(word, 2, __ATOMIC_RELEASE);
        v_i386_futex(word, 1, INT_MAX, NULL);
        return 0;
    }
    while (__atomic_load_n(word, __ATOMIC_ACQUIRE) != 2) {
        v_i386_futex(word, 0, 1, NULL);
    }
    return 0;
}

// The sync module's TLS wrapper: thread_helper.o is 64-bit only, so the i386
// bare runtime supplies the same four entry points here.
int v_sync_tls_create(void *storage) {
    pthread_key_t key;
    int result = pthread_key_create(&key, NULL);
    if (result == 0) {
        unsigned long long value = (unsigned long long)key;
        memcpy(storage, &value, sizeof(value));
    }
    return result;
}

int v_sync_tls_delete(const void *storage) {
    unsigned long long key;
    memcpy(&key, storage, sizeof(key));
    return pthread_key_delete((pthread_key_t)key);
}

int v_sync_tls_set(const void *storage, const void *value) {
    unsigned long long key;
    memcpy(&key, storage, sizeof(key));
    return pthread_setspecific((pthread_key_t)key, value);
}

void *v_sync_tls_get(const void *storage) {
    unsigned long long key;
    memcpy(&key, storage, sizeof(key));
    return pthread_getspecific((pthread_key_t)key);
}

// ---- thread lifecycle ---------------------------------------------------

// The i386 bare thread runtime owns the mappings and TLS; these entry points
// only adapt the pthread lifecycle to it.
extern void *v_bare_thread_create(void *(*start)(void *), void *argument,
                                  unsigned int requested_stack, int detached, int *error_code);
extern void *v_bare_thread_join(void *handle);
extern void v_bare_thread_detach(void *handle);

int pthread_create(pthread_t *handle, const pthread_attr_t *attributes, void *(*start)(void *), void *argument) {
    (void)attributes;
    int code = 0;
    void *thread = v_bare_thread_create(start, argument, 0, 0, &code);
    if (thread == NULL) {
        return code != 0 ? code : EAGAIN;
    }
    *handle = (pthread_t)thread;
    return 0;
}

int pthread_join(pthread_t handle, void **result) {
    if (handle == (pthread_t)0) {
        return ESRCH;
    }
    void *value = v_bare_thread_join((void *)handle);
    if (result != NULL) {
        *result = value;
    }
    return 0;
}

int pthread_detach(pthread_t handle) {
    if (handle == (pthread_t)0) {
        return ESRCH;
    }
    v_bare_thread_detach((void *)handle);
    return 0;
}

// pthread_exit cannot return through the worker's context bookkeeping, so it
// runs the key destructors and ends only this thread. A detached thread that
// calls it leaves its context to the process (the joined case is reclaimed by
// pthread_join).
void pthread_exit(void *result) {
    (void)result;
    v_i386_thread_cleanup();
    long number = 1;
    long status = 0;
    __asm__ volatile ("int $0x80" : : "a" (number), "b" (status) : "memory");
    __builtin_unreachable();
}

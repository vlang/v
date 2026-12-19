// Single-threaded i386 bring-up shims for the sync module's libc fallback.
// There is no bare thread runtime on i386 yet: these entry points only make
// the global mutexes and semaphores link and behave correctly while one
// thread runs. Mutex and rwlock operations are no-ops because a single
// thread can always acquire them; the semaphore keeps its count in a static
// word because glibc's sem_t layout is private.
#include <errno.h>
#include <pthread.h>
#include <semaphore.h>
#include <string.h>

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
extern int bf_last_errno_cell;

int *__errno_location(void) {
    return &bf_last_errno_cell;
}

char *strerror(int code) {
    (void)code;
    return (char *)"error";
}

// i386 keeps its native 32-bit file ABI but uses the time64 syscalls, so
// V's 64-bit timespec stays correct.
int clock_gettime(clockid_t clock, struct timespec *tp) {
    long result;
    __asm__ volatile ("int $0x80"
                      : "=a"(result)
                      : "a"(403), "b"((long)clock), "c"(tp)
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
                      : "=a"(result)
                      : "a"(407), "b"(1), "c"(0), "d"(request), "S"(remaining)
                      : "memory");
    if ((unsigned long)result >= (unsigned long)-4095) {
        errno = (int)-result;
        return -1;
    }
    return (int)result;
}

#ifndef V_LINUX_BARE_ENVIRONMENT_H
#define V_LINUX_BARE_ENVIRONMENT_H
#include <stdint.h>
#include <string.h>
void v_freestanding_environment_startup(char **envp);
void v_freestanding_environment_lock(void);
void v_freestanding_environment_unlock(void);
char *v_freestanding_environment_get_locked(const char *name);
/* Copy into caller-provided storage. A short buffer reports the required size
 * so the caller can allocate outside the lock, where Boehm may call getenv. */
static inline size_t v_freestanding_environment_copy(const char *name,
                                                     unsigned char *out, size_t capacity) {
    extern char **environ;
    char *single[2] = {NULL, NULL};
    size_t size = 0;
    v_freestanding_environment_lock();
    char **entries = environ;
    if (name) {
        single[0] = v_freestanding_environment_get_locked(name);
        entries = single;
    }
    for (; entries && *entries; ++entries) {
        size_t n = strlen(*entries) + 1;
        if (n > SIZE_MAX - size) {
            size = SIZE_MAX;
            break;
        }
        if (size + n <= capacity)
            memcpy(out + size, *entries, n);
        size += n;
    }
    v_freestanding_environment_unlock();
    return size;
}
#endif

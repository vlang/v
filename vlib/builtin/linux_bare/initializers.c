#include "initializers.h"
#include "libc_environment.h"
#include <stddef.h>
#include <stdbool.h>
#include <stdint.h>

typedef void (*v_bare_initializer)(int, char **, char **);
typedef void (*v_bare_finalizer)(void);

/* GNU ELF linkers synthesize these bounds when the corresponding input
 * sections exist. Weak references also support images without callbacks. */
extern v_bare_initializer __preinit_array_start[] __attribute__((weak));
extern v_bare_initializer __preinit_array_end[] __attribute__((weak));
extern v_bare_initializer __init_array_start[] __attribute__((weak));
extern v_bare_initializer __init_array_end[] __attribute__((weak));
extern v_bare_finalizer __fini_array_start[] __attribute__((weak));
extern v_bare_finalizer __fini_array_end[] __attribute__((weak));

static int v_bare_preinitialized, v_bare_startup_running;
static v_bare_finalizer v_bare_loader_fini;
extern void v_bare_tls_init(void *);

#if defined(__aarch64__)
/* GCC and Clang read the stack canary of arm64 from this variable, while x86 keeps
 * it in the TCB. Objects built by a distribution, such as the ones in libstdc++.a,
 * refer to it. It is weak, so that a libc linked explicitly can supply its own. */
uintptr_t __stack_chk_guard __attribute__((weak));

/* No frame with a canary may be active here: the guard changes. The low byte stays
 * zero, as in glibc, so that reading a string past its end cannot copy the canary. */
static void v_bare_seed_stack_guard(char **envp) {
    while (*envp) ++envp;
    for (uintptr_t *entry = (uintptr_t *)(envp + 1); entry[0]; entry += 2) {
        if (entry[0] == 25) { /* AT_RANDOM: the address of 16 random bytes. */
            const unsigned char *random = (const unsigned char *)entry[1];
            uintptr_t guard = 0;
            for (int i = 1; i < 8; ++i) guard |= (uintptr_t)random[i] << (8 * i);
            __stack_chk_guard = guard;
            return;
        }
    }
}
#else
static void v_bare_seed_stack_guard(char **envp) { (void)envp; }
#endif

/* The ELF loader calls the main preinit array before DSO constructors. Those
 * constructors already need the process environment and V's TLS ownership. */
static void v_bare_preinitialize(int argc, char **argv, char **envp) {
    extern void v_freestanding_program_names(int32_t, uintptr_t);
    v_freestanding_program_names(argc, (uintptr_t)argv);
    if (!v_bare_startup_running) {
        v_bare_seed_stack_guard(envp);
        v_freestanding_environment_startup(envp);
        v_bare_tls_init((uintptr_t *)argv - 1);
    }
    v_bare_preinitialized = 1;
}
__attribute__((used, section(".preinit_array")))
static v_bare_initializer v_bare_preinit_entry = v_bare_preinitialize;

/* GNU's no-libc loader keeps its startup bump allocator: per-thread calls to
 * _dl_allocate_tls/_dl_deallocate_tls cannot reclaim arbitrary allocations.
 * Keep one loader-owned sizing probe, and initialize caller-owned TLS/DTV
 * mappings instead. Each mapping is then reclaimed by the ordinary join or
 * detached register-only munmap path. GNU ABI: sysdeps/generic/dl-dtv.h and
 * sysdeps/{x86_64,aarch64}/nptl/tls.h. These interfaces are GNU-private. */
#include <errno.h>
#include <sys/mman.h>
#ifdef V_BARE_DYNAMIC_LOADER
extern uintptr_t v_bare_loader_symbol(const char *);
#if defined(__x86_64__)
/* DSOs compiled with the general dynamic TLS model call this entry. Use
 * the interpreter's installed DTV, including during DSO construction. */
void *__tls_get_addr(void *index) {
    typedef void *(*resolver)(void *);
    static resolver cached;
    resolver resolve = __atomic_load_n(&cached, __ATOMIC_ACQUIRE);
    if (!resolve) {
        resolve = (resolver)v_bare_loader_symbol("__tls_get_addr");
        if (!resolve) __builtin_trap();
        __atomic_store_n(&cached, resolve, __ATOMIC_RELEASE);
    }
    return resolve(index);
}
#endif
union v_bare_gnu_dtv {
    size_t count;
    struct { void *value, *to_free; } pointer;
};
_Static_assert(sizeof(union v_bare_gnu_dtv) == 2 * sizeof(void *), "GNU ELF DTV ABI");
static int v_bare_loader_tls_lock;
static void *v_bare_loader_tls_probe;
static union v_bare_gnu_dtv *v_bare_get_dtv(void *pointer) {
#if defined(__x86_64__)
    return ((union v_bare_gnu_dtv **)pointer)[1];
#else
    return ((union v_bare_gnu_dtv **)pointer)[0];
#endif
}
void *v_bare_loader_tls_allocate(void **thread_pointer, size_t *mapping_size) {
    static void *(*allocate_tls)(void *);
    static void *(*initialize_tls)(void *, bool);
    static void (*static_info)(size_t *, size_t *);
    while (__atomic_exchange_n(&v_bare_loader_tls_lock, 1, __ATOMIC_ACQUIRE)) {}
    if (!allocate_tls) {
        allocate_tls = (void *(*)(void *))v_bare_loader_symbol("_dl_allocate_tls");
        initialize_tls = (void *(*)(void *, bool))v_bare_loader_symbol("_dl_allocate_tls_init");
        static_info = (void (*)(size_t *, size_t *))v_bare_loader_symbol("_dl_get_tls_static_info");
    }
    if (!allocate_tls || !initialize_tls || !static_info) {
        __atomic_store_n(&v_bare_loader_tls_lock, 0, __ATOMIC_RELEASE);
        errno = ENOTSUP;
        return NULL;
    }
    if (!v_bare_loader_tls_probe) v_bare_loader_tls_probe = allocate_tls(NULL);
    if (!v_bare_loader_tls_probe) {
        __atomic_store_n(&v_bare_loader_tls_lock, 0, __ATOMIC_RELEASE);
        errno = ENOMEM;
        return NULL;
    }
    size_t size, alignment;
    static_info(&size, &alignment);
    size_t capacity = v_bare_get_dtv(v_bare_loader_tls_probe)[-1].count;
    if (alignment < 16) alignment = 16;
    size_t dtv_bytes = 0, total = 0;
    if ((alignment & (alignment - 1)) ||
        capacity > SIZE_MAX / sizeof(union v_bare_gnu_dtv) - 2) goto overflow;
    dtv_bytes = (capacity + 2) * sizeof(union v_bare_gnu_dtv);
    if (dtv_bytes > SIZE_MAX - alignment ||
        size > (SIZE_MAX - dtv_bytes - alignment) / 2) goto overflow;
    /* Reserving SIZE on both sides of TP covers either ELF TLS variant,
     * without guessing the loader's private sizeof(struct pthread). */
    total = dtv_bytes + size * 2 + alignment;
    void *mapping = mmap(NULL, total, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (mapping == MAP_FAILED) {
        __atomic_store_n(&v_bare_loader_tls_lock, 0, __ATOMIC_RELEASE);
        return NULL;
    }
    union v_bare_gnu_dtv *dtv = (union v_bare_gnu_dtv *)mapping + 1;
    dtv[-1].count = capacity;
    uintptr_t tp = ((uintptr_t)mapping + dtv_bytes + size + alignment - 1) & ~(alignment - 1);
#if defined(__x86_64__)
    /* GNU x86-64 needs both its ABI TCB pointer and pthread self pointer. */
    ((void **)tp)[0] = (void *)tp;
    ((void **)tp)[1] = dtv;
    ((void **)tp)[2] = (void *)tp;
#else
    ((void **)tp)[0] = dtv;
#endif
    initialize_tls((void *)tp, false);
    /* All supported modules are linked at process startup. A deferred TLS
     * module would require loader-owned allocations with different lifetimes. */
    for (size_t i = 1; i <= capacity; ++i) {
        uintptr_t value = (uintptr_t)dtv[i].pointer.value;
        if ((value && (value < (uintptr_t)mapping || value >= (uintptr_t)mapping + total)) ||
            dtv[i].pointer.to_free) {
            munmap(mapping, total);
            __atomic_store_n(&v_bare_loader_tls_lock, 0, __ATOMIC_RELEASE);
            errno = ENOTSUP;
            return NULL;
        }
    }
    *thread_pointer = (void *)tp;
    *mapping_size = total;
    __atomic_store_n(&v_bare_loader_tls_lock, 0, __ATOMIC_RELEASE);
    return mapping;
overflow:
    __atomic_store_n(&v_bare_loader_tls_lock, 0, __ATOMIC_RELEASE);
    errno = ENOMEM;
    return NULL;
}

#else
void *v_bare_loader_tls_allocate(void **thread_pointer, size_t *mapping_size) {
    (void)thread_pointer;
    (void)mapping_size;
    errno = ENOTSUP;
    return NULL;
}
#endif

void v_bare_run_initializers(int argc, char **argv, void (*loader_fini)(void)) {
    extern void v_freestanding_program_names(int32_t, uintptr_t);
    v_freestanding_program_names(argc, (uintptr_t)argv);
    int loaded = v_bare_preinitialized;
    v_bare_startup_running = 1;
    if (loaded) v_bare_loader_fini = loader_fini;
    char **envp = argv + argc + 1;
    extern char **environ;
    if (!loaded) {
        v_bare_seed_stack_guard(envp);
        v_freestanding_environment_startup(envp);
    }
    if (!loaded && __preinit_array_start != NULL && __preinit_array_end != NULL) {
        for (v_bare_initializer *entry = __preinit_array_start;
             entry != __preinit_array_end; ++entry) {
            (*entry)(argc, argv, envp);
        }
    }
    if (__init_array_start != NULL && __init_array_end != NULL) {
        /* A shared object's constructor or a preinitializer may replace environ. */
        envp = environ;
        for (v_bare_initializer *entry = __init_array_start;
             entry != __init_array_end; ++entry) {
            (*entry)(argc, argv, envp);
        }
    }
}

void v_bare_run_finalizers(void) {
    static int finished;
    if (__atomic_exchange_n(&finished, 1, __ATOMIC_ACQ_REL)) return;
    extern void v_freestanding_exit_callbacks(void);
    extern void v_freestanding_tls_destructors(void);
    v_freestanding_tls_destructors();
    v_freestanding_exit_callbacks();
    if (v_bare_loader_fini) {
#ifdef V_BARE_DYNAMIC_LOADER
        extern int v_dynamic_finalize_without_interpreter(void);
        if (!v_dynamic_finalize_without_interpreter())
#endif
            v_bare_loader_fini();
    } else if (__fini_array_start != NULL && __fini_array_end != NULL) {
        v_bare_finalizer *entry = __fini_array_end;
        while (entry != __fini_array_start) {
            (*--entry)();
        }
    }
    /* Destructors may themselves buffer output; flush after the whole list. */
    extern void v_freestanding_stdio_flush(void);
    v_freestanding_stdio_flush();
}

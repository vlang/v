// Linked into hosted macOS ARM64 executables built with -prealloc.
// Slabs are never recycled: array slices and map aliases can outlive a grow.
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>

// Reserve address space only. A single range lets free and realloc distinguish
// arena pointers from ordinary heap pointers without reading foreign memory.
#define V_ARM64_ARENA_CAPACITY ((size_t)1 << 31)
#define V_ARM64_ARENA_MAX 1024
static unsigned char *v_arm64_arena_base;
#define V_ARM64_SLAB_SIZE ((size_t)1 << 16)
static size_t v_arm64_next_slab;
static size_t v_arm64_cursor[V_ARM64_ARENA_MAX / 16];

__attribute__((constructor))
static void v_arm64_arena_init(void) {
	void *p = mmap(NULL, V_ARM64_ARENA_CAPACITY, PROT_READ | PROT_WRITE,
		MAP_ANON | MAP_PRIVATE, -1, 0);
	if (p != MAP_FAILED) v_arm64_arena_base = p;
}

static inline int v_arm64_arena_owns(const void *p) {
	return v_arm64_arena_base && (uintptr_t)p - (uintptr_t)v_arm64_arena_base
		< V_ARM64_ARENA_CAPACITY;
}

// A slab contains one size class. Keep its stride in the first word so
// realloc can find the usable size without a header on every small object.
static void *v_arm64_arena_refill(size_t *cursor, size_t pos, size_t stride) {
	size_t slab = __atomic_load_n(&v_arm64_next_slab, __ATOMIC_RELAXED);
	do {
		if (slab >= V_ARM64_ARENA_CAPACITY) return NULL;
	} while (!__atomic_compare_exchange_n(&v_arm64_next_slab, &slab,
		slab + V_ARM64_SLAB_SIZE, 1, __ATOMIC_RELAXED, __ATOMIC_RELAXED));
	unsigned char *start = v_arm64_arena_base + slab;
	*(size_t *)start = stride;
	// Publish only after initializing the header. If another worker
	// refilled the class first, this slab still owns its first allocation.
	__atomic_compare_exchange_n(cursor, &pos, slab + 16 + stride,
		0, __ATOMIC_RELEASE, __ATOMIC_RELAXED);
	return start + 16;
}

static inline void *v_arm64_arena_take(size_t n) {
	if (!v_arm64_arena_base || !n || n > V_ARM64_ARENA_MAX) return NULL;
	size_t stride = (n + 15) & ~(size_t)15;
	size_t *cursor = &v_arm64_cursor[(n - 1) / 16];
	size_t pos = __atomic_load_n(cursor, __ATOMIC_ACQUIRE);
	do {
		size_t offset = pos & (V_ARM64_SLAB_SIZE - 1);
		if (!offset || offset + stride > V_ARM64_SLAB_SIZE)
			return v_arm64_arena_refill(cursor, pos, stride);
	} while (!__atomic_compare_exchange_n(cursor, &pos, pos + stride,
		1, __ATOMIC_ACQUIRE, __ATOMIC_ACQUIRE));
	return v_arm64_arena_base + pos;
}

void *v_arm64_arena_malloc(size_t n) {
	void *p = v_arm64_arena_take(n);
	return p ? p : malloc(n);
}

void *v_arm64_arena_calloc(size_t count, size_t size) {
	size_t n;
	if (__builtin_mul_overflow(count, size, &n)) return calloc(count, size);
	void *p = v_arm64_arena_take(n);
	return p ? p : calloc(count, size);
}

void *v_arm64_arena_aligned(size_t n, size_t alignment) {
	if (alignment <= 16) return v_arm64_arena_malloc(n);
	void *p = NULL;
	return posix_memalign(&p, alignment, n) == 0 ? p : NULL;
}

void v_arm64_arena_free(void *p) {
	if (!v_arm64_arena_owns(p)) free(p);
}

void *v_arm64_arena_realloc(void *p, size_t n) {
	if (!v_arm64_arena_owns(p)) return realloc(p, n);
	size_t offset = (uintptr_t)p - (uintptr_t)v_arm64_arena_base;
	size_t old = *(size_t *)(v_arm64_arena_base + (offset & ~(V_ARM64_SLAB_SIZE - 1)));
	if (n && n <= old) return p;
	void *next = v_arm64_arena_malloc(n);
	if (next && n) memcpy(next, p, old);
	return next;
}

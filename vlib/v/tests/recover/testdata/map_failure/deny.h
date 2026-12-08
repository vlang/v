#include <stdlib.h>
#ifdef _WIN32
#include <malloc.h>
#endif

// Fail one allocation; the panic unwinder and subsequent assertions may allocate.
static int map_failure_countdown;
static int map_failure_denied;
static int deny_allocations;
static int refuse_zero_storage;
static void test_deny_allocations(int enabled) { deny_allocations = enabled; }
static void set_refuse_zero_storage(int enabled) { refuse_zero_storage = enabled; }
static void map_fail_on(int n) {
    map_failure_countdown = n;
    map_failure_denied = 0;
}
static int map_fail_disarm(void) {
    map_failure_countdown = 0;
    return map_failure_denied;
}
static int map_should_fail(void) {
    if (map_failure_countdown <= 0 || --map_failure_countdown != 0) return 0;
    map_failure_denied = 1;
    return 1;
}
static void *map_test_malloc(size_t n) { return (deny_allocations || map_should_fail()) ? NULL : malloc(n); }
static void *map_test_calloc(size_t n, size_t size) {
    if (refuse_zero_storage && n == 1 && size == 513) return NULL;
    return map_should_fail() ? NULL : calloc(n, size);
}
static void *map_test_realloc(void *p, size_t n) { return (deny_allocations || map_should_fail()) ? NULL : realloc(p, n); }
#define malloc(n) map_test_malloc(n)
#define calloc(n, size) map_test_calloc(n, size)
#define realloc(p, n) map_test_realloc(p, n)
#ifdef _WIN32
static void *map_test_aligned_malloc(size_t n, size_t a) {
	if (refuse_zero_storage && n == 513) return NULL;
	return (deny_allocations || map_should_fail()) ? NULL : _aligned_malloc(n, a);
}
static void *map_test_aligned_realloc(void *p, size_t n, size_t a) {
	return map_should_fail() ? NULL : _aligned_realloc(p, n, a);
}
#define _aligned_malloc(n, a) map_test_aligned_malloc(n, a)
#define _aligned_realloc(p, n, a) map_test_aligned_realloc(p, n, a)
#endif

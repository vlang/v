#include <stdatomic.h>
static atomic_long hit_total;
static void add_hit(long value) { atomic_fetch_add(&hit_total, value); }
static long hit_count(void) { return atomic_load(&hit_total); }

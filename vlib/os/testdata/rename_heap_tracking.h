#ifndef RENAME_HEAP_TRACKING_H
#define RENAME_HEAP_TRACKING_H

#ifndef CUSTOM_DEFINE_track_heap
#error "os.rename allocation tests require -d track_heap"
#endif

// Keeps the address of every live block of the watched size. The free hook is not told the size,
// so a freed address is looked up in this table. The hooks themselves do not allocate.
#define RENAME_HEAP_SLOTS 4096
static void *rename_heap_live[RENAME_HEAP_SLOTS];
static unsigned long long rename_heap_size;
static int rename_heap_overflow;

void vheap_alloc(void *pointer, unsigned long long size) {
    if (!pointer || rename_heap_size == 0 || size != rename_heap_size) return;
    for (int i = 0; i < RENAME_HEAP_SLOTS; i++) {
        if (!rename_heap_live[i]) {
            rename_heap_live[i] = pointer;
            return;
        }
    }
    rename_heap_overflow = 1;
}

void vheap_free(void *pointer) {
    if (!pointer) return;
    for (int i = 0; i < RENAME_HEAP_SLOTS; i++) {
        if (rename_heap_live[i] == pointer) {
            rename_heap_live[i] = 0;
            return;
        }
    }
}

// rename_heap_watch starts counting live blocks of `size` bytes, forgetting earlier ones.
static void rename_heap_watch(unsigned long long size) {
    for (int i = 0; i < RENAME_HEAP_SLOTS; i++) rename_heap_live[i] = 0;
    rename_heap_overflow = 0;
    rename_heap_size = size;
}

// rename_heap_live_count gives the number of live blocks of the watched size, or -1 when the table
// overflowed and the count is not known.
static int rename_heap_live_count(void) {
    if (rename_heap_overflow) return -1;
    int count = 0;
    for (int i = 0; i < RENAME_HEAP_SLOTS; i++) {
        if (rename_heap_live[i]) count++;
    }
    return count;
}

#endif

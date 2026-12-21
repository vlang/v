#ifndef RENAME_HEAP_TRACKING_H
#define RENAME_HEAP_TRACKING_H

#include <stdint.h>

#ifndef CUSTOM_DEFINE_track_heap
#error "os.rename allocation tests require -d track_heap"
#endif

// Keeps the address of every live block of the watched size. The free hook is not told the size,
// so a freed address is looked up in this table. The hooks themselves do not allocate.
#define RENAME_HEAP_SLOTS 4096
static void *rename_heap_live[RENAME_HEAP_SLOTS];
static unsigned long long rename_heap_size;
static int rename_heap_overflow;
// With a text set (`rename_heap_watch_text`), a live block counts only when it starts with that
// text as UTF-16. A block of the same size that holds something else, such as an error message
// that stays allocated without a collector, is not counted.
#define RENAME_HEAP_TEXT_MAX 1024
static unsigned short rename_heap_text[RENAME_HEAP_TEXT_MAX];
static int rename_heap_text_len;

void vheap_alloc(void *pointer, uint64_t size) {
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
    rename_heap_text_len = 0;
    rename_heap_size = size;
}

// rename_heap_watch_text starts counting live blocks of `size` bytes that start with the ASCII
// text `ascii` as UTF-16, forgetting earlier ones. A text it cannot match makes the count unknown
// (-1), so the caller's assert fails rather than seeing no block: one too long for the table or
// for `size`, or one with a byte that is not ASCII, such as a path in a temporary folder whose
// name is not ASCII.
static void rename_heap_watch_text(const char *ascii, unsigned long long size) {
    rename_heap_watch(size);
    int len = 0;
    int ascii_only = 1;
    while (ascii[len]) {
        if ((unsigned char)ascii[len] >= 0x80) ascii_only = 0;
        len++;
    }
    if (!ascii_only || len > RENAME_HEAP_TEXT_MAX || (unsigned long long)len * 2 > size) {
        rename_heap_size = 0;
        rename_heap_overflow = 1;
        return;
    }
    for (int i = 0; i < len; i++) rename_heap_text[i] = (unsigned char)ascii[i];
    rename_heap_text_len = len;
}

// rename_heap_live_count gives the number of live blocks of the watched size, and with a text set
// only those that start with it, or -1 when the count is not known: the table overflowed, or the
// text cannot be matched.
static int rename_heap_live_count(void) {
    if (rename_heap_overflow) return -1;
    int count = 0;
    for (int i = 0; i < RENAME_HEAP_SLOTS; i++) {
        if (!rename_heap_live[i]) continue;
        const unsigned short *units = (const unsigned short *)rename_heap_live[i];
        int same = 1;
        for (int u = 0; u < rename_heap_text_len && same; u++) same = units[u] == rename_heap_text[u];
        if (same) count++;
    }
    return count;
}

#endif

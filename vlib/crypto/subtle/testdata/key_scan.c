// Test helper for `-gc none -d track_heap` builds: it looks for key material that is left in heap
// memory. Between `key_scan_begin` and `key_scan_end` it records every allocation. It searches each
// of them for the registered patterns right before the memory is released, and searches the ones
// that are still live in `key_scan_end`. The patterns are kept in static memory, which is not searched.
// After `key_scan_keep_released`, it also keeps a copy of each released block and searches the copies in
// `key_scan_end`, for patterns that are only known after the code under test has run.
// A pattern that a block already holds when it is allocated, in bytes that were not released during
// this recording, is left over from memory the test released before: those bytes are zeroed then, so
// that only a copy the code under test writes later is found. Bytes released during this recording
// were searched then, so a copy in them is left as it is.
// V reports a reallocation after it happened, so do not use this for code that reallocates a secret:
// the old block is searched when it is released, but the new one already holds the copy when it is
// reported, and that copy, which is the program's live data, is zeroed as a leftover. A map that grows
// reallocates, so do not keep a secret in a map either.
#include <stdint.h>
#include <string.h>

#define KEY_SCAN_MAX_BLOCKS 8192
#define KEY_SCAN_MAX_PATTERNS 32
#define KEY_SCAN_MAX_PATTERN_SIZE 128
#define KEY_SCAN_KEPT_BYTES (1 << 20)

static struct {
	const unsigned char* data;
	uint64_t size;
} key_scan_blocks[KEY_SCAN_MAX_BLOCKS];
static int key_scan_block_count;
static unsigned char key_scan_patterns[KEY_SCAN_MAX_PATTERNS][KEY_SCAN_MAX_PATTERN_SIZE];
static uint64_t key_scan_pattern_sizes[KEY_SCAN_MAX_PATTERNS];
static int key_scan_pattern_count;
static int key_scan_active;
static int key_scan_failed;
static uint64_t key_scan_found;
static int key_scan_keep;
static unsigned char key_scan_kept[KEY_SCAN_KEPT_BYTES];
static uint64_t key_scan_kept_sizes[KEY_SCAN_MAX_BLOCKS];
static int key_scan_kept_count;
static uint64_t key_scan_kept_used;
// The memory released during this recording.
static struct {
	uintptr_t start;
	uint64_t size;
} key_scan_released[KEY_SCAN_MAX_BLOCKS];
static int key_scan_released_count;

// key_scan_search returns one bit for each pattern that the `size` bytes at `data` hold.
static uint64_t key_scan_search(const unsigned char* data, uint64_t size) {
	uint64_t found = 0;
	for (int i = 0; i < key_scan_pattern_count; i++) {
		uint64_t n = key_scan_pattern_sizes[i];
		for (uint64_t at = 0; at + n <= size; at++) {
			if (memcmp(data + at, key_scan_patterns[i], n) == 0) {
				found |= (uint64_t)1 << i;
				break;
			}
		}
	}
	return found;
}

// key_scan_was_released reports whether any of the `size` bytes at `data` were released during this
// recording.
static int key_scan_was_released(const unsigned char* data, uint64_t size) {
	for (int i = 0; i < key_scan_released_count; i++) {
		uintptr_t start = key_scan_released[i].start;
		if ((uintptr_t)data < start + key_scan_released[i].size && start < (uintptr_t)data + size) {
			return 1;
		}
	}
	return 0;
}

// key_scan_clear zeroes every copy of a pattern in the `size` bytes at `data` that lies in bytes not
// released during this recording.
static void key_scan_clear(unsigned char* data, uint64_t size) {
	for (int i = 0; i < key_scan_pattern_count; i++) {
		uint64_t n = key_scan_pattern_sizes[i];
		for (uint64_t at = 0; at + n <= size; at++) {
			if (memcmp(data + at, key_scan_patterns[i], n) == 0 && !key_scan_was_released(data + at, n)) {
				memset(data + at, 0, n);
			}
		}
	}
}

void vheap_alloc(void* pointer, uint64_t size) {
	if (!key_scan_active) {
		return;
	}
	if (key_scan_block_count == KEY_SCAN_MAX_BLOCKS) {
		key_scan_failed = 1;
		return;
	}
	key_scan_blocks[key_scan_block_count].data = pointer;
	key_scan_blocks[key_scan_block_count].size = size;
	key_scan_clear(pointer, size);
	key_scan_block_count++;
}

void vheap_free(void* pointer) {
	if (!key_scan_active) {
		return;
	}
	for (int i = key_scan_block_count - 1; i >= 0; i--) {
		if (key_scan_blocks[i].data == pointer) {
			key_scan_found |= key_scan_search(key_scan_blocks[i].data, key_scan_blocks[i].size);
			if (key_scan_released_count == KEY_SCAN_MAX_BLOCKS) {
				key_scan_failed = 1;
			} else {
				key_scan_released[key_scan_released_count].start = (uintptr_t)key_scan_blocks[i].data;
				key_scan_released[key_scan_released_count].size = key_scan_blocks[i].size;
				key_scan_released_count++;
			}
			if (key_scan_keep) {
				uint64_t size = key_scan_blocks[i].size;
				if (key_scan_kept_count == KEY_SCAN_MAX_BLOCKS || size > KEY_SCAN_KEPT_BYTES - key_scan_kept_used) {
					key_scan_failed = 1;
				} else {
					memcpy(key_scan_kept + key_scan_kept_used, key_scan_blocks[i].data, size);
					key_scan_kept_sizes[key_scan_kept_count] = size;
					key_scan_kept_count++;
					key_scan_kept_used += size;
				}
			}
			key_scan_block_count--;
			key_scan_blocks[i] = key_scan_blocks[key_scan_block_count];
			return;
		}
	}
}

// key_scan_reset forgets all patterns, and turns off `key_scan_keep_released`.
void key_scan_reset(void) {
	key_scan_active = 0;
	key_scan_keep = 0;
	key_scan_failed = 0;
	key_scan_found = 0;
	key_scan_block_count = 0;
	key_scan_pattern_count = 0;
}

// key_scan_add registers a pattern. Its bit in the result is its number, starting from 0.
// Patterns can be added while recording, for secrets that only exist then.
void key_scan_add(const void* pattern, int size) {
	if (size <= 0 || size > KEY_SCAN_MAX_PATTERN_SIZE || key_scan_pattern_count == KEY_SCAN_MAX_PATTERNS) {
		key_scan_failed = 1;
		return;
	}
	memcpy(key_scan_patterns[key_scan_pattern_count], pattern, size);
	key_scan_pattern_sizes[key_scan_pattern_count] = size;
	key_scan_pattern_count++;
}

// key_scan_keep_released keeps a copy of every block released while recording, so that
// `key_scan_end` can search them for patterns added late. The copies are dropped by the next
// `key_scan_begin`; the setting lasts until `key_scan_reset`.
void key_scan_keep_released(void) {
	key_scan_keep = 1;
}

void key_scan_begin(void) {
	key_scan_released_count = 0;
	key_scan_kept_count = 0;
	key_scan_kept_used = 0;
	key_scan_block_count = 0;
	key_scan_found = 0;
	key_scan_active = 1;
}

// key_scan_is_live reports whether an address saved before a wipe still lies in a live
// allocation. Compare integer addresses because the blocks are unrelated objects.
int key_scan_is_live(uintptr_t address) {
	for (int i = 0; i < key_scan_block_count; i++) {
		uintptr_t start = (uintptr_t)key_scan_blocks[i].data;
		if (address >= start && address - start < key_scan_blocks[i].size) {
			return 1;
		}
	}
	return 0;
}

// key_scan_end stops recording and returns one bit for each pattern that was found,
// or all bits when the helper ran out of space and cannot tell.
uint64_t key_scan_end(void) {
	key_scan_active = 0;
	for (int i = 0; i < key_scan_block_count; i++) {
		key_scan_found |= key_scan_search(key_scan_blocks[i].data, key_scan_blocks[i].size);
	}
	uint64_t at = 0;
	for (int i = 0; i < key_scan_kept_count; i++) {
		key_scan_found |= key_scan_search(key_scan_kept + at, key_scan_kept_sizes[i]);
		at += key_scan_kept_sizes[i];
	}
	return key_scan_failed ? ~(uint64_t)0 : key_scan_found;
}

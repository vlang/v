// Test helper for `-gc none -d track_heap` builds: it looks for key material that is left in heap
// memory. Between `key_scan_begin` and `key_scan_end` it records every allocation. It searches each
// of them for the registered patterns right before the memory is released, and searches the ones
// that are still live in `key_scan_end`. The patterns are kept in static memory, which is not searched.
// V reports a reallocation after it happened, so do not use this for code that reallocates a secret:
// the old block is then searched after its release.
#include <stdint.h>
#include <string.h>

#define KEY_SCAN_MAX_BLOCKS 8192
#define KEY_SCAN_MAX_PATTERNS 32
#define KEY_SCAN_MAX_PATTERN_SIZE 128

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

static void key_scan_search(const unsigned char* data, uint64_t size) {
	for (int i = 0; i < key_scan_pattern_count; i++) {
		uint64_t n = key_scan_pattern_sizes[i];
		for (uint64_t at = 0; at + n <= size; at++) {
			if (memcmp(data + at, key_scan_patterns[i], n) == 0) {
				key_scan_found |= (uint64_t)1 << i;
				break;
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
	key_scan_block_count++;
}

void vheap_free(void* pointer) {
	if (!key_scan_active) {
		return;
	}
	for (int i = key_scan_block_count - 1; i >= 0; i--) {
		if (key_scan_blocks[i].data == pointer) {
			key_scan_search(key_scan_blocks[i].data, key_scan_blocks[i].size);
			key_scan_block_count--;
			key_scan_blocks[i] = key_scan_blocks[key_scan_block_count];
			return;
		}
	}
}

// key_scan_reset forgets all patterns.
void key_scan_reset(void) {
	key_scan_active = 0;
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

void key_scan_begin(void) {
	key_scan_block_count = 0;
	key_scan_found = 0;
	key_scan_active = 1;
}

// key_scan_is_live reports whether `pointer` points into a block that was allocated since
// `key_scan_begin` and not released. An array's data can start after the block's own start.
int key_scan_is_live(const void* pointer) {
	const char* p = (const char*)pointer;
	for (int i = 0; i < key_scan_block_count; i++) {
		const char* start = (const char*)key_scan_blocks[i].data;
		if (p >= start && p < start + key_scan_blocks[i].size) {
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
		key_scan_search(key_scan_blocks[i].data, key_scan_blocks[i].size);
	}
	return key_scan_failed ? ~(uint64_t)0 : key_scan_found;
}

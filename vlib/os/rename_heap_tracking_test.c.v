// vtest vflags: -gc none -d track_heap -nocache
// Tests the allocation-counting header the os allocation tests share, on blocks made here.

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

// The size of every block these tests make. Between a watch and its count they allocate nothing
// else, so a size-only count sees their blocks alone.
const block_size = 1234

// block_with allocates `block_size` bytes that start with `text` as UTF-16.
fn block_with(text string) voidptr {
	p := unsafe { malloc(block_size) }
	units := unsafe { &u16(p) }
	for i, c in text {
		unsafe {
			units[i] = u16(c)
		}
	}
	return p
}

fn test_text_watch_counts_only_blocks_that_start_with_the_whole_text() {
	C.rename_heap_watch_text(c'abc', block_size)
	defer { C.rename_heap_watch(0) }
	same := block_with('abc')
	// Same size, same first unit and first two units: only a whole-text compare leaves them out.
	first_unit := block_with('axy')
	first_two := block_with('abd')
	other := block_with('xyz')
	assert C.rename_heap_live_count() == 1
	unsafe { free(same) }
	assert C.rename_heap_live_count() == 0
	unsafe {
		free(first_unit)
		free(first_two)
		free(other)
	}
}

fn test_text_watch_refuses_a_text_that_is_not_ascii() {
	C.rename_heap_watch_text(c'swéd', block_size)
	defer { C.rename_heap_watch(0) }
	assert C.rename_heap_live_count() == -1
}

fn test_text_watch_refuses_a_text_longer_than_its_table() {
	// 1025 units fit in the block (2050 bytes), so only the table's limit refuses it.
	C.rename_heap_watch_text('a'.repeat(1025).str, 4096)
	defer { C.rename_heap_watch(0) }
	assert C.rename_heap_live_count() == -1
}

fn test_text_watch_refuses_a_text_longer_than_the_block() {
	C.rename_heap_watch_text(c'abcde', 8)
	defer { C.rename_heap_watch(0) }
	assert C.rename_heap_live_count() == -1
}

fn test_size_watch_after_a_text_watch_counts_every_block() {
	C.rename_heap_watch_text(c'abc', block_size)
	C.rename_heap_watch(block_size)
	defer { C.rename_heap_watch(0) }
	other := block_with('xyz')
	assert C.rename_heap_live_count() == 1
	unsafe { free(other) }
	assert C.rename_heap_live_count() == 0
}

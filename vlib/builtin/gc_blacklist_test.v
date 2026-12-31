// vtest build: !windows
// vtest vflags: -gc boehm -d use_bundled_libgc
module builtin

fn C.GC_MALLOC(n uint) voidptr
fn C.GC_gcollect()

const page = u64(4096)

// Words that look like pointers to free heap pages make the collector avoid
// these pages. When they cluster where the heap grows, no new block has a clean
// run that is long enough, although such pages are rare in the heap as a whole.
// It used to abort then, with `Too many retries in GC_alloc_large`.
fn test_large_blocks_when_the_heap_grows_into_blacklisted_pages() {
	mut live := []voidptr{}
	for _ in 0 .. 64 {
		live << C.GC_MALLOC(4 << 20)
	}
	middle := u64(live[32]) / page * page
	// Every 8th page, 2 GB to both sides.
	count := 131072
	mut fakes := unsafe { &u64(C.GC_MALLOC(uint(count) * 8)) }
	for i in 0 .. count {
		unsafe {
			fakes[i] = middle + (u64(i) - u64(count / 2)) * 8 * page + 64
		}
	}
	C.GC_gcollect()
	C.GC_gcollect()
	for _ in 0 .. 4000 {
		p := C.GC_MALLOC(uint(8 * page))
		assert p != unsafe { nil }
		live << p
	}
	assert unsafe { fakes[0] } != 0
	assert live.len == 4064
}

// Verifies that the Linux transparent huge page hint is limited to the main
// thread's arena. Worker arenas request regular pages instead, so worker count
// does not multiply resident memory.
// Run with: v -prealloc -gc none test vlib/builtin/prealloc_hugepage_test.v
// vtest build: linux
// vtest vflags: -prealloc -gc none
module builtin

import os

struct HugepageWorkerProbe {
mut:
	start chan u64
	done  chan bool
}

fn hugepage_worker_probe(p &HugepageWorkerProbe) {
	// Force the worker to map its own multi-megabyte arena block.
	payload := []u8{len: 4 * 1024 * 1024, init: 1}
	if payload[0] != 1 {
		p.start <- 0
	} else {
		p.start <- u64(unsafe { g_memory_block.start })
	}
	_ = <-p.done
}

fn hugepage_parse_hex(value string) u64 {
	mut parsed := u64(0)
	for i in 0 .. value.len {
		c := value[i]
		digit := if c >= `0` && c <= `9` {
			u64(c - `0`)
		} else if c >= `a` && c <= `f` {
			u64(c - `a`) + 10
		} else if c >= `A` && c <= `F` {
			u64(c - `A`) + 10
		} else {
			return 0
		}
		parsed = (parsed << 4) | digit
	}
	return parsed
}

// hugepage_hint_is_visible reports whether /proc/self/smaps shows the huge page hint of
// a new mapping. QEMU's user mode emulation ignores the hint and writes its own smaps.
fn hugepage_hint_is_visible() bool {
	size := 4 * 1024 * 1024
	// The raw mapping is only passed to madvise and munmap, and never accessed.
	unsafe {
		p := C.mmap(nil, uint(size), C.PROT_READ | C.PROT_WRITE, C.MAP_ANONYMOUS | C.MAP_PRIVATE,
			-1, 0)
		if p == voidptr(-1) {
			return false
		}
		C.madvise(p, uint(size), 14) // MADV_HUGEPAGE
		visible := smaps_vmflags(u64(p)).contains(' hg')
		C.munmap(p, uint(size))
		return visible
	}
}

// hugepage_vmflags returns the VmFlags of the mapping that contains `addr`, or
// an empty string when the kernel has no transparent huge page support, or when
// /proc/self/smaps is unavailable, has no match, or does not show the hint.
fn hugepage_vmflags(addr u64) string {
	if !os.exists('/sys/kernel/mm/transparent_hugepage/enabled') {
		// madvise rejects both hints on such kernels, so the flags never appear.
		return ''
	}
	if !hugepage_hint_is_visible() {
		return ''
	}
	return smaps_vmflags(addr)
}

fn smaps_vmflags(addr u64) string {
	smaps := os.read_file('/proc/self/smaps') or { return '' }
	lines := smaps.split_into_lines()
	mut matched := false
	for line in lines {
		if !matched {
			if line.len == 0 || line.starts_with(' ') || !line.contains(' ') {
				continue
			}
			mapping := line.all_before(' ')
			dash := mapping.index('-') or { continue }
			start := hugepage_parse_hex(mapping[..dash])
			stop := hugepage_parse_hex(mapping[dash + 1..])
			if addr >= start && addr < stop {
				matched = true
			}
			continue
		}
		if line.starts_with('VmFlags:') {
			return line
		}
	}
	return ''
}

fn test_prealloc_hugepage_hint_is_main_thread_only() {
	$if prealloc && linux && !freestanding && !vinix {
		main_start := u64(unsafe { g_memory_block.start })
		main_flags := hugepage_vmflags(main_start)
		if main_flags == '' {
			// Without /proc/self/smaps there is no way to observe VMA flags.
			return
		}
		assert main_flags.contains(' hg')

		mut probe := &HugepageWorkerProbe{
			start: chan u64{cap: 1}
			done:  chan bool{cap: 1}
		}
		worker := spawn hugepage_worker_probe(probe)
		worker_start := <-probe.start
		assert worker_start != 0
		worker_flags := hugepage_vmflags(worker_start)
		probe.done <- true
		worker.wait()
		if worker_flags != '' {
			assert !worker_flags.contains(' hg')
			assert worker_flags.contains(' nh')
		}
	}
}

struct HugepageReenterProbe {
	scope voidptr
	start chan u64
	done  chan bool
}

fn hugepage_reenter_worker_probe(p &HugepageReenterProbe) {
	if unsafe { prealloc_scope_reenter(p.scope, 16 * 1024 * 1024) } {
		// The first block is 256 KiB; request more so the allocation lands in
		// the scope's kept multi-megabyte block that the advice applies to.
		grow := []u8{len: prealloc_scope_block_size + 64 * 1024, init: 2}
		if grow[0] != 2 {
			p.start <- 0
		} else {
			p.start <- u64(unsafe { g_memory_block.start })
		}
		unsafe { prealloc_scope_leave(p.scope) }
	} else {
		p.start <- 0
	}
	_ = <-p.done
}

fn test_prealloc_hugepage_hint_follows_scope_reenter() {
	$if prealloc && linux && !freestanding && !vinix {
		scope := unsafe { prealloc_scope_begin() }
		// Make the scope own a multi-megabyte block while the main thread is
		// current, so it starts out with the huge page hint.
		main_payload := []u8{len: 4 * 1024 * 1024, init: 3}
		main_start := u64(unsafe { g_memory_block.start })
		if main_payload[0] != 3 {
			unsafe { prealloc_scope_free_after(scope) }
			return
		}
		unsafe { prealloc_scope_leave(scope) }
		if hugepage_vmflags(main_start) == '' {
			unsafe { prealloc_scope_free_after(scope) }
			return
		}
		assert hugepage_vmflags(main_start).contains(' hg')
		mut probe := &HugepageReenterProbe{
			scope: scope
			start: chan u64{cap: 1}
			done:  chan bool{cap: 1}
		}
		worker := spawn hugepage_reenter_worker_probe(probe)
		worker_start := <-probe.start
		assert worker_start != 0
		worker_flags := hugepage_vmflags(worker_start)
		probe.done <- true
		worker.wait()
		if worker_flags != '' {
			assert !worker_flags.contains(' hg')
			assert worker_flags.contains(' nh')
		}
		// The worker left the scope behind; free it from the main thread.
		unsafe { prealloc_scope_free_after(scope) }
	}
}

fn hugepage_rejoin_worker_probe(p &HugepageReenterProbe) {
	if unsafe { prealloc_scope_rejoin(p.scope) } {
		start := u64(unsafe { g_memory_block.start })
		unsafe { prealloc_scope_leave(p.scope) }
		p.start <- start
	} else {
		p.start <- 0
	}
	_ = <-p.done
}

fn test_prealloc_hugepage_hint_follows_scope_rejoin() {
	$if prealloc && linux && !freestanding && !vinix {
		scope := unsafe { prealloc_scope_begin() }
		payload := []u8{len: 4 * 1024 * 1024, init: 3}
		main_start := u64(unsafe { g_memory_block.start })
		unsafe { prealloc_scope_leave(scope) }
		main_flags := hugepage_vmflags(main_start)
		if main_flags != '' {
			assert main_flags.contains(' hg')
			mut probe := &HugepageReenterProbe{
				scope: scope
				start: chan u64{cap: 1}
				done:  chan bool{cap: 1}
			}
			worker := spawn hugepage_rejoin_worker_probe(probe)
			worker_start := <-probe.start
			worker_flags := hugepage_vmflags(worker_start)
			probe.done <- true
			worker.wait()
			// Rejoining keeps the scope's blocks and their contents.
			assert worker_start == main_start
			assert payload[0] == 3 && payload.last() == 3
			assert worker_flags.contains(' nh')
			// Back on the main thread, the same block requests huge pages again.
			assert unsafe { prealloc_scope_rejoin(scope) }
			unsafe { prealloc_scope_leave(scope) }
			assert hugepage_vmflags(main_start).contains(' hg')
		}
		unsafe { prealloc_scope_free_after(scope) }
	}
}

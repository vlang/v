module builtin

import os

const alloc_roundtrip_source = '
import arena

fn main() {
	mut a := arena.new()
	defer { a.free() }
	a.push()
	// Exercise the allocator entry points directly while the arena is active.
	buf := unsafe { malloc(32) }
	resized := unsafe { v_realloc(buf, 64) }
	noscan := unsafe { malloc_noscan(32) }
	zeroed := unsafe { vcalloc(32) }
	a.pop()
	assert a.owns(buf)
	assert a.owns(resized)
	assert a.owns(noscan)
	assert a.owns(zeroed)
	// Once popped, new heap allocations must still be tracked and releasable.
	raw := unsafe { malloc_uncollectable(32) }
	assert !a.owns(raw)
	unsafe { free(raw) }
	assert isnil(vcalloc_heap_nothrow(max_int))
	data := [u8(1), 2, 3, 4]!
	// A checked, aligned copy must remain releasable and resizable.
	unsafe {
		aligned := &u8(memdup_align(&data[0], data.len, 256))
		assert u64(aligned) % 256 == 0
		grown := v_realloc(aligned, 64)
		assert grown[3] == 4
		free(grown)
	}
	mut p := unsafe { malloc(64) }
	unsafe {
		p[0] = `a`
		p[63] = `z`
	}
	q := unsafe { v_realloc(p, 128) }
	unsafe {
		assert q[0] == `a`
		assert q[63] == `z`
		q[127] = `b`
		free(q)
	}
}
'

const alloc_double_free_source = '
fn main() {
	p := unsafe { malloc(16) }
	unsafe { free(p) }
	unsafe { free(p) }
}
'

const alloc_interior_free_source = '
fn main() {
	p := unsafe { malloc(64) }
	unsafe { free(p + 32) }
}
'

const alloc_poison_source = '
fn main() {
	p := unsafe { malloc(16) }
	unsafe { free(p) }
	unsafe { assert p[0] == 0xFD }
}
'

const alloc_stack_free_source = '
fn main() {
	x := 42
	unsafe { free(&x) }
	println(x)
}
'

const alloc_realloc_freed_source = '
fn main() {
	p := unsafe { malloc(16) }
	unsafe { free(p) }
	unsafe { v_realloc(p, 32) }
}
'

const alloc_calloc_source = '
fn main() {
	p := unsafe { vcalloc(32) }
	unsafe {
		for i in 0 .. 32 {
			assert p[i] == 0
		}
		free(p)
	}
}
'

fn run_checked_alloc(source string, tag string) !os.Result {
	dir := os.join_path(os.vtmp_dir(), 'checked_alloc_${tag}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source)!
	exe := os.join_path(dir, 'main' + if os.user_os() == 'windows' { '.exe' } else { '' })
	compile := os.exec([@VEXE, '-gc', 'none', '-checked-unsafe', '-o', exe, path])
	assert compile.exit_code == 0, compile.output
	return os.exec([exe])
}

fn test_checked_alloc_roundtrip() {
	res := run_checked_alloc(alloc_roundtrip_source, 'roundtrip')!
	assert res.exit_code == 0, res.output
}

fn test_checked_alloc_calloc_is_zeroed() {
	res := run_checked_alloc(alloc_calloc_source, 'calloc')!
	assert res.exit_code == 0, res.output
}

fn test_checked_alloc_double_free_panics() {
	res := run_checked_alloc(alloc_double_free_source, 'double')!
	assert res.exit_code != 0
	assert res.output.contains('checked-unsafe: double free'), res.output
}

fn test_checked_alloc_interior_free_panics() {
	res := run_checked_alloc(alloc_interior_free_source, 'interior')!
	assert res.exit_code != 0
	assert res.output.contains('checked-unsafe: free of an interior pointer'), res.output
}

fn test_checked_alloc_rejects_use_after_free_access() {
	res := run_checked_alloc(alloc_poison_source, 'poison')!
	assert res.exit_code != 0
	assert res.output.contains('checked-unsafe: use of freed memory'), res.output
}

fn test_checked_alloc_rejects_stack_free() {
	res := run_checked_alloc(alloc_stack_free_source, 'stack')!
	assert res.exit_code != 0
	assert res.output.contains('checked-unsafe: free of a pointer that was not allocated by V'), res.output
}

fn test_checked_alloc_realloc_of_freed_panics() {
	res := run_checked_alloc(alloc_realloc_freed_source, 'realloc_freed')!
	assert res.exit_code != 0
	assert res.output.contains('checked-unsafe: realloc of a freed pointer'), res.output
}

const alloc_check_ok_source = '
fn main() {
	p := unsafe { malloc(64) }
	unsafe {
		cu_check_read(p, 64)
		cu_check_write(p, 32)
		free(p)
	}
}
'

const alloc_check_oob_source = '
fn main() {
	p := unsafe { malloc(16) }
	unsafe { cu_check_read(p + 8, 16) }
}
'

const alloc_check_uaf_source = '
fn main() {
	p := unsafe { malloc(16) }
	unsafe {
		free(p)
		cu_check_read(p, 8)
	}
}
'

const alloc_check_null_source = '
fn main() {
	unsafe { cu_check_read(voidptr(0), 8) }
}
'

fn test_checked_alloc_access_check_allows_in_bounds() {
	res := run_checked_alloc(alloc_check_ok_source, 'check_ok')!
	assert res.exit_code == 0, res.output
}

fn test_checked_alloc_access_check_rejects_oob() {
	res := run_checked_alloc(alloc_check_oob_source, 'check_oob')!
	assert res.exit_code != 0
	assert res.output.contains('checked-unsafe: out of bounds memory read'), res.output
}

fn test_checked_alloc_access_check_rejects_uaf() {
	res := run_checked_alloc(alloc_check_uaf_source, 'check_uaf')!
	assert res.exit_code != 0
	assert res.output.contains('checked-unsafe: use of freed memory'), res.output
}

fn test_checked_alloc_access_check_rejects_null() {
	res := run_checked_alloc(alloc_check_null_source, 'check_null')!
	assert res.exit_code != 0
	assert res.output.contains('checked-unsafe: null pointer access'), res.output
}

const alloc_check_zero_source = '
fn main() {
	unsafe {
		cu_check_read(voidptr(0), 0)
		cu_check_write(voidptr(0), 0)
	}
}
'

fn test_checked_alloc_access_check_allows_zero_size() {
	// C permits a null pointer when the length is zero, as in memcpy(d, s, 0).
	res := run_checked_alloc(alloc_check_zero_source, 'check_zero')!
	assert res.exit_code == 0, res.output
}

const alloc_index_oob_source = '
fn main() {
	p := unsafe { malloc(16) }
	unsafe { println(p[16]) }
}
'

const alloc_index_ok_source = '
fn main() {
	p := unsafe { malloc(16) }
	unsafe {
		p[15] = 7
		assert p[15] == 7
	}
}
'

const alloc_index_provenance_source = '
fn main() {
	x := unsafe { malloc(16) }
	y := unsafe { malloc(16) }
	unsafe { println(x[y - x]) }
}
'

const alloc_many_source = '
fn main() {
	mut keep := []&u8{}
	for _ in 0 .. 200_000 {
		keep << unsafe { malloc(16) }
	}
	unsafe {
		for p in keep {
			free(voidptr(p))
		}
	}
}
'

fn test_checked_index_rejects_out_of_bounds() {
	res := run_checked_alloc(alloc_index_oob_source, 'index_oob')!
	assert res.exit_code != 0
	assert res.output.contains('checked-unsafe: out of bounds pointer access'), res.output
}

fn test_checked_index_allows_in_bounds_store() {
	res := run_checked_alloc(alloc_index_ok_source, 'index_ok')!
	assert res.exit_code == 0, res.output
}

fn test_checked_index_rejects_cross_object_provenance() {
	res := run_checked_alloc(alloc_index_provenance_source, 'index_prov')!
	assert res.exit_code != 0
	assert res.output.contains('checked-unsafe: out of bounds pointer access'), res.output
}

fn test_checked_registry_scales_with_many_live_allocations() {
	res := run_checked_alloc(alloc_many_source, 'many')!
	assert res.exit_code == 0, res.output
}

const alloc_deref_ok_source = '
fn main() {
	mut x := 7
	p := &x
	unsafe {
		*p = 9
		assert *p == 9
	}
	println(x)
}
'

const alloc_deref_heap_source = '
fn main() {
	p := unsafe { malloc(8) }
	q := unsafe { &int(p) }
	unsafe {
		*q = 42
		println(*q)
	}
}
'

const alloc_deref_oob_source = '
fn main() {
	p := unsafe { malloc(sizeof(int) * 4) }
	q := unsafe { &int(p) }
	unsafe {
		println(*(q + 4))
	}
}
'

fn test_checked_deref_allows_valid_store_and_load() {
	res := run_checked_alloc(alloc_deref_ok_source, 'deref')!
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '9'
}

fn test_checked_deref_allows_heap_deref() {
	res := run_checked_alloc(alloc_deref_heap_source, 'deref_heap')!
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '42'
}

fn test_checked_deref_rejects_one_past_the_end() {
	res := run_checked_alloc(alloc_deref_oob_source, 'deref_oob')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: out of bounds pointer access'), res.output
}

const alloc_threads_source = '
fn worker() {
	for _ in 0 .. 1000 {
		p := unsafe { malloc(64) }
		unsafe { free(p) }
	}
}

fn main() {
	mut threads := []thread{}
	for _ in 0 .. 4 {
		threads << spawn worker()
	}
	threads.wait()
}
'

fn test_checked_alloc_is_thread_safe() {
	res := run_checked_alloc(alloc_threads_source, 'threads')!
	assert res.exit_code == 0, res.output
}

// A torn header pairs one object's data pointer with another object's length.
// The index check trusts the length, so the allocation check is what rejects it.

const alloc_torn_array_read_source = '
fn main() {
	mut a := [1, 2, 3]
	unsafe { a.len = 1_000_000 }
	println(a[999_999])
}
'

const alloc_torn_array_store_source = '
fn main() {
	mut a := [1, 2, 3]
	unsafe { a.len = 1_000_000 }
	a[999_999] = 7
}
'

const alloc_torn_string_source = '
fn main() {
	original := "abc".clone()
	s := string{
		str: original.str
		len: 1_000_000
	}
	println(s[999_999])
}
'

const alloc_torn_slice_source = '
fn main() {
	a := [1, 2, 3, 4]
	mut s := a[1..3]
	unsafe { s.len = 1_000_000 }
	println(s[999_999])
}
'

const alloc_torn_external_buffer_source = '
fn main() {
	buf := unsafe { malloc(32) }
	mut arr := []u8{}
	unsafe {
		arr.data = buf
		arr.len = 64
		arr.cap = 64
	}
	println(unsafe { arr[32] })
}
'

const alloc_index_valid_source = '
fn main() {
	a := [10, 20, 30]
	println(a[2])
	s := "abc"
	println(s[2])
	lit := "literal"
	println(lit[1])
	f := [1, 2, 3]!
	println(f[2])
	mut sl := a[1..]
	println(sl[1])
	empty := []int{}
	assert empty.len == 0
}
'

fn test_checked_index_rejects_torn_array_length_read() {
	res := run_checked_alloc(alloc_torn_array_read_source, 'torn_read')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: out of bounds memory read'), res.output
}

fn test_checked_index_rejects_torn_array_length_store() {
	res := run_checked_alloc(alloc_torn_array_store_source, 'torn_store')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: out of bounds memory write'), res.output
}

fn test_checked_index_rejects_torn_string_length() {
	res := run_checked_alloc(alloc_torn_string_source, 'torn_string')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: out of bounds memory read'), res.output
}

fn test_checked_index_rejects_torn_slice_length() {
	res := run_checked_alloc(alloc_torn_slice_source, 'torn_slice')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: out of bounds memory read'), res.output
}

fn test_checked_index_rejects_torn_external_buffer_length() {
	res := run_checked_alloc(alloc_torn_external_buffer_source, 'torn_buffer')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: out of bounds memory read'), res.output
}

fn test_checked_index_accepts_untracked_and_valid_bases() {
	res := run_checked_alloc(alloc_index_valid_source, 'index_valid')!
	assert res.exit_code == 0, res.output
}

module builtin

import dlmalloc

// Windows bare libc: memory functions, dlmalloc over VirtualAlloc and process
// exit over kernel32. Pure V; no CRT.

__global global_allocator dlmalloc.Dlmalloc
__global global_allocator_ready bool

// memcpy copies n bytes from const_src into dest and returns dest.
@[export: 'memcpy']
@[unsafe]
pub fn memcpy(dest voidptr, const_src voidptr, n uint) voidptr {
	dest_ := unsafe { &u8(dest) }
	src_ := unsafe { &u8(const_src) }
	unsafe {
		for i in 0 .. int(n) {
			dest_[i] = src_[i]
		}
	}
	return unsafe { dest }
}

@[export: 'strlen']
@[unsafe]
fn strlen(const_s voidptr) uint {
	s := unsafe { &u8(const_s) }
	mut i := 0
	for ; unsafe { s[i] } != 0; i++ {
	}
	return uint(i)
}

@[export: 'realloc']
@[unsafe]
fn realloc(old_area voidptr, new_size uint) voidptr {
	if old_area == 0 {
		return unsafe { __malloc(new_size) }
	}
	if new_size == uint(0) {
		unsafe { __free(old_area) }
		return 0
	}
	bare_heap_lock()
	result := unsafe { global_allocator.realloc(old_area, new_size) }
	bare_heap_unlock()
	return result
}

// memset fills n bytes at s with c and returns s.
@[export: 'memset']
@[unsafe]
pub fn memset(s voidptr, c int, n uint) voidptr {
	mut s_ := unsafe { &char(s) }
	for i in 0 .. int(n) {
		unsafe {
			s_[i] = char(c)
		}
	}
	return unsafe { s }
}

@[export: 'memmove']
@[unsafe]
fn memmove(dest voidptr, const_src voidptr, n uint) voidptr {
	dest_ := unsafe { &u8(dest) }
	src_ := unsafe { &u8(const_src) }
	if uint(dest_) <= uint(src_) || uint(dest_) >= uint(src_) + n {
		for i in 0 .. int(n) {
			unsafe {
				dest_[i] = src_[i]
			}
		}
	} else {
		for i := int(n) - 1; i >= 0; i-- {
			unsafe {
				dest_[i] = src_[i]
			}
		}
	}
	return unsafe { dest }
}

@[export: 'calloc']
@[unsafe]
fn __calloc(nmemb uint, size uint) voidptr {
	if size != 0 && nmemb > ~uint(0) / size {
		return unsafe { nil }
	}
	new_area := unsafe { __malloc(nmemb * size) }
	if new_area != 0 {
		unsafe { memset(new_area, 0, nmemb * size) }
	}
	return new_area
}

@[export: 'strcmp']
fn strcmp(const_s1 &char, const_s2 &char) i32 {
	s1 := unsafe { &u8(const_s1) }
	s2 := unsafe { &u8(const_s2) }
	mut i := 0
	for {
		a := unsafe { s1[i] }
		b := unsafe { s2[i] }
		if a != b {
			return i32(a) - i32(b)
		}
		if a == 0 {
			return 0
		}
		i++
	}
}

// _aligned_malloc backs the hosted Windows allocation convention: every block
// comes from the same dlmalloc heap, and _aligned_free releases it.
@[export: '_aligned_malloc']
fn __aligned_malloc(size uint, align uint) voidptr {
	return __malloc_align(size, if align < uint(sizeof(voidptr)) {
		uint(sizeof(voidptr))
	} else {
		align
	})
}

@[export: '_aligned_free']
fn __aligned_free(ptr voidptr) {
	__free(ptr)
}

@[export: '_aligned_realloc']
fn __aligned_realloc(ptr voidptr, size uint, align uint) voidptr {
	if ptr == 0 {
		return __aligned_malloc(size, align)
	}
	return realloc(ptr, size)
}

@[export: 'memcmp']
fn memcmp(const_a voidptr, const_b voidptr, n uint) int {
	a_ := unsafe { &u8(const_a) }
	b_ := unsafe { &u8(const_b) }
	for i in 0 .. int(n) {
		if unsafe { a_[i] != b_[i] } {
			unsafe {
				return int(a_[i]) - int(b_[i])
			}
		}
	}
	return 0
}

@[export: 'free']
@[unsafe]
fn __free(ptr voidptr) {
	if ptr == 0 {
		return
	}
	bare_heap_lock()
	unsafe { global_allocator.free_(ptr) }
	bare_heap_unlock()
}

fn vsprintf(str &char, format &char, ap &u8) int {
	panic('vsprintf(): string interpolation is not supported in `-freestanding`')
}

fn vsnprintf(str &char, size uint, format &char, ap &u8) int {
	panic('vsnprintf(): string interpolation is not supported in `-freestanding`')
}

// bare_print writes len bytes from buf to standard output.
pub fn bare_print(buf &u8, len u64) {
	v_bare_write(1, buf, int(len))
}

fn bare_eprint(buf &u8, len u64) {
	v_bare_write(2, buf, int(len))
}

// v_bare_write writes to stdout (fd 1) or stderr (fd 2). A console receives
// UTF-16 through WriteConsoleW; a redirected stream receives the bytes as-is.
fn v_bare_write(fd int, buf &u8, len int) {
	if len <= 0 {
		return
	}
	handle := C.GetStdHandle(if fd == 2 { std_error_handle } else { std_output_handle })
	if handle == unsafe { nil } || handle == v_bare_invalid_handle_value {
		return
	}
	mut mode := u32(0)
	if C.GetConsoleMode(handle, &mode) {
		wide_len := C.MultiByteToWideChar(cp_utf8, 0, &char(buf), len, unsafe { nil }, 0)
		if wide_len > 0 {
			wide := &u16(__malloc(uint(wide_len + 1) * uint(sizeof(u16))))
			if wide != unsafe { nil } {
				converted := C.MultiByteToWideChar(cp_utf8, 0, &char(buf), len, wide,
					wide_len)
				if converted > 0 {
					mut written := u32(0)
					C.WriteConsoleW(handle, wide, u32(converted), &written, unsafe { nil })
				}
				__free(wide)
				return
			}
		}
	}
	mut written := u32(0)
	C.WriteFile(handle, buf, u32(len), &written, unsafe { nil })
}

// write writes up to count bytes to fd and returns the number written.
pub fn write(fd i64, buf &u8, count u64) i64 {
	n, _ := bf_write(int(fd), buf, int(count))
	return i64(n)
}

@[noreturn]
fn bare_panic(msg string) {
	eprintln('V panic: ' + msg)
	exit(1)
}

fn bare_backtrace() string {
	return 'backtraces are not available with `-freestanding`'
}

// __malloc sets up the allocator on first use.
@[export: 'malloc']
@[unsafe]
fn __malloc(n uint) voidptr {
	if n == 0 {
		return unsafe { nil }
	}
	bare_heap_lock()
	if !global_allocator_ready {
		init_global_allocator()
	}
	result := unsafe { global_allocator.malloc(n) }
	bare_heap_unlock()
	return result
}

// __malloc_align returns a normal bare-heap allocation with the requested
// power-of-two alignment. Invalid requests and unrepresentable sizes return nil.
// dlmalloc owns the aligned block, so __free and realloc accept its base pointer.
@[markused; unsafe]
fn __malloc_align(size uint, alignment uint) voidptr {
	if alignment == 0 || alignment & (alignment - 1) != 0
		|| alignment > uint(max_int) || size > uint(max_int) - alignment {
		return unsafe { nil }
	}
	if alignment <= 2 * sizeof(uint) {
		return unsafe { __malloc(size) }
	}
	bare_heap_lock()
	if !global_allocator_ready {
		init_global_allocator()
	}
	result := unsafe { global_allocator.memalign(alignment, size) }
	bare_heap_unlock()
	return result
}

@[export: 'exit']
@[noreturn]
fn __exit(code int) {
	C.ExitProcess(u32(code))
}

// qsort_swap exchanges two elements of `size` raw bytes.
fn qsort_swap(first &u8, second &u8, size int) {
	for i in 0 .. size {
		temporary := unsafe { first[i] }
		unsafe {
			first[i] = second[i]
			second[i] = temporary
		}
	}
}

// qsort_sift restores the max-heap property of the subtree rooted at `root`
// within the first `end` elements. Elements are compared through the caller's
// C callback, which receives pointers to the element storage.
fn qsort_sift(base &u8, root int, end int, size int, compare FnSortCB) {
	mut current := root
	for {
		child := 2 * current + 1
		if child > end {
			break
		}
		if child + 1 <= end
			&& compare(voidptr(base + child * size), voidptr(base + (child + 1) * size)) < 0 {
			child++
		}
		if compare(voidptr(base + current * size), voidptr(base + child * size)) >= 0 {
			break
		}
		qsort_swap(base + current * size, base + child * size, size)
		current = child
	}
}

// __qsort is the C qsort ABI over the bare heap. An iterative heapsort keeps
// bounded stack space and needs no allocation, matching the other bare
// runtimes, and the callback is the only thing C supplies.
@[export: 'qsort']
fn __qsort(base voidptr, nmemb uint, size uint, sort_cb C.qsort_callback_func) {
	if nmemb < 2 || size == 0 {
		return
	}
	compare := unsafe { FnSortCB(sort_cb) }
	count := int(nmemb)
	item := int(size)
	bytes := unsafe { &u8(base) }
	mut start := count / 2 - 1
	for start >= 0 {
		qsort_sift(bytes, start, count - 1, item, compare)
		start--
	}
	mut end := count - 1
	for end > 0 {
		qsort_swap(bytes, bytes + end * item, item)
		qsort_sift(bytes, 0, end - 1, item, compare)
		end--
	}
}

// system_alloc backs dlmalloc with VirtualAlloc: reserve and commit in one call,
// and the pages arrive zeroed.
fn system_alloc(_ voidptr, size uint) (voidptr, uint, u32) {
	a := C.VirtualAlloc(unsafe { nil }, C.ptrdiff_t(size), v_bare_mem_commit | v_bare_mem_reserve,
		v_bare_page_readwrite)
	if a != unsafe { nil } {
		return a, size, 0
	}
	return unsafe { nil }, 0, 0
}

fn system_remap(_ voidptr, ptr voidptr, oldsize uint, newsize uint, can_move bool) voidptr {
	return unsafe { nil }
}

fn system_free_part(_ voidptr, ptr voidptr, oldsize uint, newsize uint) bool {
	return false
}

fn system_free(_ voidptr, ptr voidptr, size uint) bool {
	return C.VirtualFree(ptr, 0, v_bare_mem_release) != 0
}

fn system_can_release_part(_ voidptr, _ u32) bool {
	return true
}

fn system_allocates_zeros(_ voidptr) bool {
	return true
}

fn system_page_size(_ voidptr) uint {
	return 4096
}

fn get_windows_allocator() dlmalloc.Allocator {
	return dlmalloc.Allocator{
		alloc:            system_alloc
		remap:            system_remap
		free_part:        system_free_part
		free_:            system_free
		can_release_part: system_can_release_part
		allocates_zeros:  system_allocates_zeros
		page_size:        system_page_size
		data:             unsafe { nil }
	}
}

fn init_global_allocator() {
	global_allocator = dlmalloc.new(get_windows_allocator())
	global_allocator_ready = true
}

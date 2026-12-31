// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module builtin

import strings

// array is a struct, used for denoting all array types in V.
// `.data` is a void pointer to the backing heap memory block,
// which avoids using generics and thus without generating extra
// code for every type.
pub struct array {
pub mut:
	data   voidptr
	offset int // in bytes (should be `uint`), to avoid copying data while making slices, unless it starts changing
	len    int // length of the array in elements.
	cap    int // capacity of the array in elements.
	flags  ArrayFlags
pub:
	element_size int // size in bytes of one element in the array.
}

@[flag]
pub enum ArrayFlags {
	noslices    // when <<, `.noslices` will free the old data block immediately (you have to be sure, that there are *no slices* to that specific array). TODO: integrate with reference counting/compiler support for the static cases.
	noshrink    // kept for compatibility; shrinking array operations preserve capacity by default
	nogrow      // the array will never be allowed to grow past `.cap`
	nofree      // `.data` will never be freed
	managed     // `.data` uses the builtin managed array allocation with a metadata header
	noscan_data // `.data` was allocated in a no-scan heap block and can stay atomic when cloned or resized
	is_slice    // this array is a slice view into another array's managed buffer
}

// Bit 31 is reserved for compiler-owned aligned fixed-array backing. Future
// public ArrayFlags members must leave it unused; it fits the flags' u32 storage.
const array_flag_retained_aligned_fixed = unsafe { ArrayFlags(u32(1) << 31) }

// Bit 30 is reserved too. It marks, together with `.is_slice`, the result of slicing
// a fixed array: the elements still belong to the fixed array, so automatic drops
// treat the result as any other slice, but its buffer is a private copy, which
// `free()` releases.
const array_flag_fixed_slice_copy = unsafe { ArrayFlags(u32(1) << 30) }

@[_packed]
struct ArrayDataHeader {
mut:
	allocation           voidptr
	has_slices           bool
	retained_fixed_views bool
}

// Wide integers require 16-byte alignment, including their portable representation
// on 32-bit targets. Reserve a full header and align the data independently of the
// allocator's alignment. The header retains the original allocation for freeing.
@[inline]
fn array_data_header_size() int {
	return 16
}

// ArrayGrowLink chains the buffers that an array outgrew under -autofree without a
// garbage collector. ensure_cap cannot free an outgrown buffer at once, because
// copies of the array header (function arguments, borrowed locals, boxed values)
// may still read it. The new buffer keeps the old one in its chain instead, and
// array.free() frees the chain together with the buffer. The outgrown buffers so
// live exactly as long as the current buffer would have without the growth.
// The link sits right before the ArrayDataHeader, which keeps its layout.
@[_packed]
struct ArrayGrowLink {
mut:
	prev_allocation voidptr
	prev_link       &ArrayGrowLink = unsafe { nil }
	// superseded is set once a newer buffer holds this one in its chain, so that
	// only the first header copy that grows the buffer takes it over.
	superseded bool
}

// array_grow_links_enabled reports whether managed buffers carry an ArrayGrowLink.
@[inline]
fn array_grow_links_enabled() bool {
	$if autofree ? {
		$if gcboehm ? {
			return false
		} $else $if vgc ? {
			return false
		} $else $if prealloc {
			return false
		} $else {
			return true
		}
	}
	return false
}

// array_grow_link_size is the space reserved for an ArrayGrowLink, a multiple of 16
// so that the header and the data stay aligned.
@[inline]
fn array_grow_link_size() int {
	return if array_grow_links_enabled() { 32 } else { 0 }
}

@[inline; unsafe]
fn array_grow_link(header &ArrayDataHeader) &ArrayGrowLink {
	return unsafe { &ArrayGrowLink(&u8(header) - array_grow_link_size()) }
}

@[inline; unsafe]
fn init_array_grow_link(header &ArrayDataHeader) {
	if array_grow_links_enabled() {
		unsafe {
			link := array_grow_link(header)
			link.prev_allocation = nil
			link.prev_link = nil
			link.superseded = false
		}
	}
}

@[inline]
fn array_data_allocation_size(total_size u64) u64 {
	return u64(array_data_header_size()) + u64(array_grow_link_size()) + 15 +
		__at_least_one(total_size)
}

@[inline]
fn init_array_data(raw voidptr) voidptr {
	// At most 15 bytes of padding keep both the header and element storage aligned.
	prefix := array_data_header_size() + array_grow_link_size()
	padding := (16 - (uint(raw) + uint(prefix)) % 16) % 16
	unsafe {
		data := &u8(raw) + prefix + padding
		header := &ArrayDataHeader(data - array_data_header_size())
		header.allocation = raw
		header.has_slices = false
		header.retained_fixed_views = false
		init_array_grow_link(header)
		return data
	}
}

@[inline]
fn alloc_array_data(total_size u64) voidptr {
	raw := vcalloc(array_data_allocation_size(total_size))
	return init_array_data(raw)
}

@[inline]
fn alloc_array_data_uninit(total_size u64) voidptr {
	raw := unsafe { malloc_uninit(array_data_allocation_size(total_size)) }
	return init_array_data(raw)
}

@[inline]
fn (a &array) uses_noscan_data() bool {
	return a.flags.has(.noscan_data)
}

@[inline]
fn (a &array) alloc_array_data_like(total_size u64) voidptr {
	alignment := a.data_alignment()
	if alignment > 16 {
		return alloc_array_data_aligned(total_size, alignment, true)
	}
	$if gcboehm_opt ? {
		if a.uses_noscan_data() {
			return alloc_array_data_noscan(total_size)
		}
	} $else $if vgc ? {
		if a.uses_noscan_data() {
			raw := vcalloc_noscan(array_data_allocation_size(total_size))
			return init_array_data(raw)
		}
	}
	return alloc_array_data(total_size)
}

@[inline]
fn (a &array) alloc_array_data_like_uninit(total_size u64) voidptr {
	alignment := a.data_alignment()
	if alignment > 16 {
		return alloc_array_data_aligned(total_size, alignment, false)
	}
	$if gcboehm_opt ? {
		if a.uses_noscan_data() {
			return alloc_array_data_noscan_uninit(total_size)
		}
	} $else $if vgc ? {
		if a.uses_noscan_data() {
			raw := unsafe { malloc_noscan_uninit(array_data_allocation_size(total_size)) }
			return init_array_data(raw)
		}
	}
	return alloc_array_data_uninit(total_size)
}

@[inline; unsafe]
fn (a &array) data_header() &ArrayDataHeader {
	if !a.flags.has(.managed) || a.data == unsafe { nil } {
		return unsafe { nil }
	}
	base_data := unsafe { &u8(a.data) - u64(a.offset) }
	return unsafe { &ArrayDataHeader(base_data - array_data_header_size()) }
}

@[noalloc; nosuspend]
fn C.atomic_load_byte(voidptr) u8

@[noalloc; nosuspend]
fn C.atomic_store_byte(voidptr, u8)

@[inline]
fn (a &array) buffer_has_slices() bool {
	if a.flags.has(array_flag_retained_aligned_fixed) {
		return true
	}
	if !a.flags.has(.managed) || a.data == unsafe { nil } {
		return false
	}
	header := unsafe { a.data_header() }
	if header == unsafe { nil } {
		return false
	}
	return unsafe { C.atomic_load_byte(voidptr(&header.has_slices)) != 0 }
}

@[inline]
fn (mut a array) mark_buffer_has_slices() {
	if !a.flags.has(.managed) || a.data == unsafe { nil } {
		return
	}
	// Compute the data-header pointer inline. `data_header()` would redundantly
	// re-check `.managed`/`nil` (already guaranteed above), so skip the call and
	// the now-dead `header != nil` test. Only store when the flag is not already
	// set, to avoid dirtying the buffer's header cache line on every transient
	// slice of the same buffer in a hot loop. See issue #27507.
	// Access `has_slices` atomically because concurrent readers slicing a shared
	// buffer may race on the first false-to-true transition. See issue #39508.
	unsafe {
		base_data := &u8(a.data) - u64(a.offset)
		header := &ArrayDataHeader(base_data - array_data_header_size())
		if C.atomic_load_byte(voidptr(&header.has_slices)) == 0 {
			C.atomic_store_byte(voidptr(&header.has_slices), 1)
		}
	}
}

// Only compiler-generated fixed-element reference escapes retain a buffer.
// Ordinary slices keep their existing owner lifetime and cleanup behavior.
@[inline]
fn (a array) retain_fixed_array_buffer() {
	header := unsafe { a.data_header() }
	if header == unsafe { nil } {
		// Unmanaged fixed-array views borrow roots promoted by the transformer.
		return
	}
	unsafe {
		C.atomic_store_byte(voidptr(&header.has_slices), 1)
		header.retained_fixed_views = true
	}
}

@[inline]
fn (a array) buffer_has_retained_fixed_views() bool {
	header := unsafe { a.data_header() }
	return header != unsafe { nil } && unsafe { header.retained_fixed_views }
}

@[inline]
fn (mut a array) mark_aligned_fixed_array_buffer() {
	unsafe { a.flags.set(.nofree | array_flag_retained_aligned_fixed) }
}

// own_grown_buffers lets ensure_cap free each buffer that `a` outgrows. -autofree
// calls it for a local array that it proved is never copied, sliced or borrowed.
// A garbage collector already reclaims those buffers, so it changes nothing then.
@[inline]
fn (mut a array) own_grown_buffers() {
	$if gcboehm ? {
		return
	} $else $if vgc ? {
		return
	} $else {
		unsafe { a.flags.set(.noslices) }
	}
}

// share_grown_buffers undoes own_grown_buffers before the array is returned.
@[inline]
fn (mut a array) share_grown_buffers() {
	unsafe { a.flags.clear(.noslices) }
}

@[inline]
fn (mut a array) set_managed_flags(is_slice bool) {
	unsafe {
		if a.flags.has(array_flag_retained_aligned_fixed) {
			a.flags.clear(.nofree | array_flag_retained_aligned_fixed)
		}

		a.flags.set(.managed)
		if is_slice {
			a.flags.set(.is_slice)
		} else {
			a.flags.clear(.is_slice | array_flag_fixed_slice_copy)
		}
	}
}

@[inline]
fn (mut a array) clone_shallow_to_cap(new_cap int) {
	if new_cap <= 0 {
		unsafe { a.flags.clear(.managed | .noscan_data | .is_slice) }
		a.data = unsafe { nil }
		a.offset = 0
		a.cap = 0
		return
	}
	use_noscan_data := a.uses_noscan_data()
	total_size := u64(new_cap) * u64(a.element_size)
	new_data := a.alloc_array_data_like_uninit(total_size)
	copy_size := u64(a.len) * u64(a.element_size)
	if a.data != unsafe { nil } && copy_size > 0 {
		unsafe { vmemcpy(new_data, a.data, copy_size) }
	}
	a.data = new_data
	a.offset = 0
	a.cap = new_cap
	unsafe {
		if use_noscan_data {
			a.flags.set(.noscan_data)
		} else {
			a.flags.clear(.noscan_data)
		}
	}
	a.set_managed_flags(false)
}

@[inline]
fn v_ni_index(i int, len int) int {
	return if i < 0 { len + i } else { i }
}

// Internal function, used by V (`nums := []int`)
fn __new_array(mylen int, cap int, elm_size int) array {
	panic_on_negative_len(mylen)
	panic_on_negative_cap(cap)
	cap_ := if cap < mylen { mylen } else { cap }
	total_size := u64(cap_) * u64(elm_size)
	mut data := unsafe { nil }
	if cap_ > 0 && mylen == 0 {
		data = alloc_array_data_uninit(total_size)
	} else if cap_ > 0 {
		data = alloc_array_data(total_size)
	}
	arr := array{
		element_size: elm_size
		data:         data
		len:          mylen
		cap:          cap_
		flags:        .managed
	}
	return arr
}

fn __new_array_with_default(mylen int, cap int, elm_size int, val voidptr) array {
	panic_on_negative_len(mylen)
	panic_on_negative_cap(cap)
	cap_ := if cap < mylen { mylen } else { cap }
	mut arr := array{
		element_size: elm_size
		len:          mylen
		cap:          cap_
		flags:        .managed
	}
	// x := []EmptyStruct{cap:5} ; for clang/gcc with -gc none,
	//    -> sizeof(EmptyStruct) == 0 -> elm_size == 0
	//    -> total_size == 0 -> malloc(0) -> panic;
	//    to avoid it, just allocate a single byte
	total_size := u64(cap_) * u64(elm_size)
	if cap_ > 0 && mylen == 0 {
		arr.data = alloc_array_data_uninit(total_size)
	} else if cap_ > 0 {
		arr.data = alloc_array_data(total_size)
	}
	if val != 0 {
		mut eptr := &u8(arr.data)
		unsafe {
			if eptr != nil {
				if arr.element_size == 1 {
					byte_value := *(&u8(val))
					for i in 0 .. arr.len {
						eptr[i] = byte_value
					}
				} else {
					for _ in 0 .. arr.len {
						vmemcpy(eptr, val, arr.element_size)
						eptr += arr.element_size
					}
				}
			}
		}
	}
	return arr
}

fn __new_array_with_multi_default(mylen int, cap int, elm_size int, val voidptr) array {
	panic_on_negative_len(mylen)
	panic_on_negative_cap(cap)
	cap_ := if cap < mylen { mylen } else { cap }
	mut arr := array{
		element_size: elm_size
		len:          mylen
		cap:          cap_
		flags:        .managed
	}
	// x := []EmptyStruct{cap:5} ; for clang/gcc with -gc none,
	//    -> sizeof(EmptyStruct) == 0 -> elm_size == 0
	//    -> total_size == 0 -> malloc(0) -> panic;
	//    to avoid it, just allocate a single byte
	total_size := u64(cap_) * u64(elm_size)
	if cap_ > 0 {
		arr.data = alloc_array_data(total_size)
	}
	if val != 0 {
		mut eptr := &u8(arr.data)
		unsafe {
			if eptr != nil {
				for i in 0 .. arr.len {
					vmemcpy(eptr, charptr(val) + i * arr.element_size, arr.element_size)
					eptr += arr.element_size
				}
			}
		}
	}
	return arr
}

fn __new_array_with_array_default(mylen int, cap int, elm_size int, val array, depth int) array {
	panic_on_negative_len(mylen)
	panic_on_negative_cap(cap)
	cap_ := if cap < mylen { mylen } else { cap }
	mut arr := array{
		element_size: elm_size
		len:          mylen
		cap:          cap_
		flags:        .managed
	}
	if cap_ > 0 {
		arr.data = alloc_array_data(u64(cap_) * u64(elm_size))
	}
	mut eptr := &u8(arr.data)
	unsafe {
		if eptr != nil {
			for _ in 0 .. arr.len {
				val_clone := val.clone_to_depth(depth)
				vmemcpy(eptr, &val_clone, arr.element_size)
				eptr += arr.element_size
			}
		}
	}
	return arr
}

fn __new_array_with_map_default(mylen int, cap int, elm_size int, val map, free_seed bool) array {
	panic_on_negative_len(mylen)
	panic_on_negative_cap(cap)
	cap_ := if cap < mylen { mylen } else { cap }
	mut arr := array{
		element_size: elm_size
		len:          mylen
		cap:          cap_
		flags:        .managed
	}
	if cap_ > 0 {
		arr.data = alloc_array_data(u64(cap_) * u64(elm_size))
	}
	mut eptr := &u8(arr.data)
	unsafe {
		if eptr != nil {
			for _ in 0 .. arr.len {
				val_clone := val.clone()
				vmemcpy(eptr, &val_clone, arr.element_size)
				eptr += arr.element_size
			}
		}
	}
	if free_seed {
		unsafe { val.free() }
	}
	return arr
}

// Private function, used by V (`nums := [1, 2, 3]`)
fn new_array_from_c_array(len int, cap int, elm_size int, c_array voidptr) array {
	panic_on_negative_len(len)
	panic_on_negative_cap(cap)
	mut cap_ := cap
	if cap < len {
		cap_ = len
	}
	arr := array{
		element_size: elm_size
		data:         alloc_array_data(u64(cap_) * u64(elm_size))
		len:          len
		cap:          cap_
		flags:        .managed
	}
	// TODO: Write all memory functions (like memcpy) in V
	unsafe { vmemcpy(arr.data, c_array, u64(len) * u64(elm_size)) }
	return arr
}

// Private function, used by V (`fixed[start..end]`): a slice whose buffer is a
// private shallow copy of the selected elements of a C array. `free()` releases
// that buffer, unlike the one of a slice of a temporary copy (#35421).
fn new_array_from_c_array_range(len int, elem_size int, c_array voidptr, start int, _end int, alignment uint) array {
	end := if _end == max_i64 || _end == max_i32 { len } else { _end }
	$if !no_bounds_checking {
		if start > end {
			panic('array.slice: invalid slice index (start>end):' + impl_i64_to_string(i64(start)) +
				', ' + impl_i64_to_string(end))
		}
		if end > len {
			panic('array.slice: slice bounds out of range (' + impl_i64_to_string(end) + ' >= ' +
				impl_i64_to_string(len) + ')')
		}
		if start < 0 {
			panic('array.slice: slice bounds out of range (start<0):' + impl_i64_to_string(start))
		}
	}
	selected := end - start
	data := unsafe { &u8(c_array) + u64(start) * u64(elem_size) }
	mut res := if alignment > 16 {
		new_array_from_c_array_aligned(selected, selected, elem_size, data, alignment)
	} else {
		new_array_from_c_array(selected, selected, elem_size, data)
	}
	unsafe { res.flags.set(.is_slice | array_flag_fixed_slice_copy) }
	return res
}

// Private function, used by V (`fixed#[start..end]`): the clamped form of
// new_array_from_c_array_range, matching `slice_ni` (#35421).
fn new_array_from_c_array_range_ni(len int, elem_size int, c_array voidptr, _start int, _end int, alignment uint) array {
	mut end := _end
	mut start := _start
	if start < 0 {
		start = len + start
		if start < 0 {
			start = 0
		}
	}
	if end < 0 {
		end = len + end
		if end < 0 {
			end = 0
		}
	}
	if end >= len {
		end = len
	}
	if start >= len || start > end {
		return array{
			element_size: elem_size
		}
	}
	return new_array_from_c_array_range(len, elem_size, c_array, start, end, alignment)
}

// Private function, used by V (`merged := [...base, 4, 5]`).
// `base` is already an independent (typed/deep) clone produced by the caller
// (cgen emits `array_clone_static_to_depth(base, depth)`), so this helper just
// appends `new_count` additional elements stored contiguously at `c_array`.
fn new_array_from_array_and_c_array(base array, new_count int, elm_size int, c_array voidptr) array {
	panic_on_negative_len(new_count)
	mut arr := base
	if new_count > 0 && c_array != unsafe { nil } {
		unsafe { arr.push_many(c_array, new_count) }
	}
	return arr
}

// Private function, used by V (`nums := [1, 2, 3] !`)
fn new_array_from_c_array_no_alloc(len int, cap int, elm_size int, c_array voidptr) array {
	panic_on_negative_len(len)
	panic_on_negative_cap(cap)
	arr := array{
		element_size: elm_size
		data:         c_array
		len:          len
		cap:          cap
	}
	return arr
}

// ensure_cap increases the `cap` of an array to the required value, if needed.
// It does so by copying the data to a new memory location (creating a clone),
// unless `a.cap` is already large enough.
pub fn (mut a array) ensure_cap(required int) {
	if required <= a.cap {
		return
	}
	if a.flags.has(.nogrow) {
		panic_n('array.ensure_cap: array with the flag `.nogrow` cannot grow in size, array required new size:',
			required)
	}
	mut cap := if a.cap > 0 { i64(a.cap) } else { i64(2) }
	for required > cap {
		cap *= 2
	}
	if cap > max_int {
		if a.cap < max_int {
			// limit the capacity, since bigger values, will overflow the 32bit integer used to store it
			cap = max_int
		} else {
			panic_n('array.ensure_cap: array needs to grow to cap (which is > 2^31):', cap)
		}
	}
	new_size := u64(cap) * u64(a.element_size)
	use_noscan_data := a.uses_noscan_data()
	new_data := a.alloc_array_data_like_uninit(new_size)
	if a.data != unsafe { nil } {
		unsafe { vmemcpy(new_data, a.data, u64(a.len) * u64(a.element_size)) }
		// Without a GC the old data leaks unless the array is `.noslices` (-autofree
		// sets that on local arrays that it proved unshared, see own_grown_buffers),
		// or -autofree chains it to the new buffer (see ArrayGrowLink).
		if a.flags.has(.noslices) && !a.flags.has(.is_slice) && !a.flags.has(.nofree)
			&& !a.buffer_has_slices() {
			unsafe {
				$if prealloc {
					prealloc_discard_pages(a.data, uint(a.cap) * uint(a.element_size))
				}
				if a.flags.has(.managed) {
					header := a.data_header()
					if array_grow_links_enabled() {
						// The new buffer takes over the chain of the freed one.
						old_link := array_grow_link(header)
						new_link := array_grow_link(&ArrayDataHeader(&u8(new_data) - array_data_header_size()))
						new_link.prev_allocation = old_link.prev_allocation
						new_link.prev_link = old_link.prev_link
					}
					free_unaliased(header.allocation)
				} else {
					free_unaliased(a.data)
				}
			}
		} else if array_grow_links_enabled() {
			a.chain_outgrown_buffer(new_data)
		}
	}
	a.data = new_data
	a.offset = 0
	a.cap = int(cap)
	unsafe {
		if use_noscan_data {
			a.flags.set(.noscan_data)
		} else {
			a.flags.clear(.noscan_data)
		}
	}
	a.set_managed_flags(false)
}

// chain_outgrown_buffer adds the current buffer of `a` to the chain of `new_data`,
// which replaces it. Slices do not own their buffer, a `.nofree` buffer is never
// freed, and a buffer with retained element references must outlive its owner,
// so their buffers are left alone, as is a buffer that a header copy already grew.
fn (a &array) chain_outgrown_buffer(new_data voidptr) {
	if !a.flags.has(.managed) || a.flags.has(.is_slice) || a.flags.has(.nofree)
		|| a.flags.has(array_flag_retained_aligned_fixed) {
		return
	}
	unsafe {
		old_header := a.data_header()
		if old_header == nil || old_header.retained_fixed_views {
			return
		}
		old_link := array_grow_link(old_header)
		if old_link.superseded {
			return
		}
		old_link.superseded = true
		new_link := array_grow_link(&ArrayDataHeader(&u8(new_data) - array_data_header_size()))
		new_link.prev_allocation = old_header.allocation
		new_link.prev_link = old_link
	}
}

// free_outgrown_buffers frees the buffers chained to the buffer of `header`.
@[unsafe]
fn free_outgrown_buffers(header &ArrayDataHeader) {
	unsafe {
		link := array_grow_link(header)
		mut allocation := link.prev_allocation
		mut prev := link.prev_link
		link.prev_allocation = nil
		link.prev_link = nil
		for allocation != nil {
			// The link lives inside the allocation: read it before freeing.
			next_allocation := prev.prev_allocation
			next := prev.prev_link
			free(allocation)
			allocation = next_allocation
			prev = next
		}
	}
}

// repeat returns a new array with the given array elements repeated given times.
// `cgen` will replace this with an appropriate call to `repeat_to_depth()`
//
// This is a dummy placeholder that will be overridden by `cgen` with an appropriate
// call to `repeat_to_depth()`. However the `checker` needs it here.
pub fn (a array) repeat(count int) array {
	return unsafe { a.repeat_to_depth(count, 0) }
}

// repeat_to_depth is an unsafe version of `repeat()` that handles
// multi-dimensional arrays.
//
// It is `unsafe` to call directly because `depth` is not checked
@[direct_array_access; unsafe]
pub fn (a array) repeat_to_depth(count int, depth int) array {
	if count < 0 {
		panic_n('array.repeat: count is negative:', count)
	}
	mut size := u64(count) * u64(a.len) * u64(a.element_size)
	if size == 0 {
		size = u64(a.element_size)
	}
	use_noscan_data := depth == 0 && a.uses_noscan_data()
	data := a.alloc_array_data_like(size)
	arr := array{
		element_size: a.element_size
		data:         data
		len:          count * a.len
		cap:          count * a.len
		flags:        a.storage_flags(use_noscan_data)
	}
	if a.len > 0 {
		a_total_size := u64(a.len) * u64(a.element_size)
		arr_step_size := u64(a.len) * u64(arr.element_size)
		mut eptr := &u8(arr.data)
		unsafe {
			if eptr != nil {
				for _ in 0 .. count {
					if depth > 0 {
						ary_clone := a.clone_to_depth(depth)
						vmemcpy(eptr, ary_clone.data, a_total_size)
					} else {
						vmemcpy(eptr, a.data, a_total_size)
					}
					eptr += arr_step_size
				}
			}
		}
	}
	return arr
}

@[inline]
fn (a &array) needs_unique_shift(required int) bool {
	return required <= a.cap && (a.flags.has(.is_slice) || a.buffer_has_slices())
}

@[inline]
fn (a &array) needs_unique_append(required int) bool {
	return required <= a.cap && a.flags.has(.is_slice)
}

@[inline]
fn (a &array) needs_unique_shrink() bool {
	return a.flags.has(.is_slice) || a.buffer_has_slices()
}

@[inline]
fn (a &array) is_slice_view() bool {
	return a.flags.has(.is_slice)
}

// insert inserts a value in the array at index `i` and increases
// the index of subsequent elements by 1.
//
// This function is type-aware and can insert items of the same
// or lower dimensionality as the original array. That is, if
// the original array is `[]int`, then the insert `val` may be
// `int` or `[]int`. If the original array is `[][]int`, then `val`
// may be `[]int` or `[][]int`. Consider the examples.
//
// Example:
// ```v
// mut a := [1, 2, 4]
// a.insert(2, 3)          // a now is [1, 2, 3, 4]
// mut b := [3, 4]
// b.insert(0, [1, 2])     // b now is [1, 2, 3, 4]
// mut c := [[3, 4]]
// c.insert(0, [1, 2])     // c now is [[1, 2], [3, 4]]
// ```
pub fn (mut a array) insert(i int, val voidptr) {
	if i < 0 || i > a.len {
		panic_n2('array.insert: index out of range (i,a.len):', i, a.len)
	}
	if a.len == max_int {
		panic('array.insert: a.len reached max_int')
	}
	required := a.len + 1
	if a.needs_unique_shift(required) {
		a.clone_shallow_to_cap(a.cap)
	} else if required > a.cap {
		a.ensure_cap(required)
	}
	unsafe {
		vmemmove(a.get_unsafe(i + 1), a.get_unsafe(i), u64((a.len - i)) * u64(a.element_size))
		a.set_unsafe(i, val)
	}
	a.len++
}

// try_insert inserts `val` at index `i`, but only when the array already has
// spare capacity. It never allocates: it returns false and leaves the array
// unchanged when `i` is out of range, when `a.len == a.cap`, or when the array
// is a slice sharing its spare capacity with another array.
pub fn (mut a array) try_insert(i int, val voidptr) bool {
	if i < 0 || i > a.len || a.len >= a.cap || a.flags.has(.is_slice) {
		return false
	}
	unsafe {
		vmemmove(a.get_unsafe(i + 1), a.get_unsafe(i), u64(a.len - i) * u64(a.element_size))
		a.set_unsafe(i, val)
	}
	a.len++
	return true
}

// insert_many is used internally to implement inserting many values
// into an the array beginning at `i`.
@[unsafe]
fn (mut a array) insert_many(i int, val voidptr, size int) {
	if i < 0 || i > a.len {
		panic_n2('array.insert_many: index out of range (i,a.len):', i, a.len)
	}
	new_len := i64(a.len) + i64(size)
	if new_len > max_int {
		panic_n('array.insert_many: max_int will be exceeded by a.len:', new_len)
	}
	if a.needs_unique_shift(int(new_len)) {
		a.clone_shallow_to_cap(a.cap)
	} else if int(new_len) > a.cap {
		a.ensure_cap(int(new_len))
	}
	elem_size := a.element_size
	unsafe {
		iptr := a.get_unsafe(i)
		vmemmove(a.get_unsafe(i + size), iptr, u64(a.len - i) * u64(elem_size))
		vmemcpy(iptr, val, u64(size) * u64(elem_size))
	}
	a.len = int(new_len)
}

// prepend prepends one or more elements to an array.
// It is shorthand for `.insert(0, val)`
pub fn (mut a array) prepend(val voidptr) {
	a.insert(0, val)
}

// prepend_many prepends another array to this array.
// NOTE: `.prepend` is probably all you need.
// NOTE: This code is never called in all of vlib
@[unsafe]
fn (mut a array) prepend_many(val voidptr, size int) {
	unsafe { a.insert_many(0, val, size) }
}

// delete deletes array element at index `i`, preserving element order.
// For unique arrays, it shifts elements left in-place, preserves spare
// capacity, and clears the obsolete tail slot.
// If the backing buffer is shared with slices, delete creates a detached
// array, so existing slices keep their view of the old contents.
//
// Example:
// ```v
// mut a := ['0', '1', '2', '3', '4', '5']
// a.delete(1) // a is now ['0', '2', '3', '4', '5']
// ```
pub fn (mut a array) delete(i int) {
	if i < 0 || i >= a.len {
		panic_n2('array.delete: index out of range (i,a.len):', i, a.len)
	}
	if i == a.len - 1 && !a.needs_unique_shrink() {
		a.len--
		unsafe {
			vmemset(&u8(a.data) + u64(a.len) * u64(a.element_size), 0, u64(a.element_size))
		}
		return
	}
	a.delete_many(i, 1)
}

// delete_many deletes `size` elements beginning with index `i`
// For unique arrays, it shifts elements left in-place, preserves spare
// capacity, and clears the obsolete tail range.
// If the backing buffer is shared with slices, delete_many creates a
// detached array, so existing slices keep their view of the old contents.
//
// Example:
// ```v
// mut a := [1, 2, 3, 4, 5, 6, 7, 8, 9]
// b := unsafe { a[..9] } // creates a `slice` of `a`, not a clone
// a.delete_many(4, 3) // replaces `a` with a modified clone
// dump(a) // a: [1, 2, 3, 4, 8, 9] // `a` is now different
// dump(b) // b: [1, 2, 3, 4, 5, 6, 7, 8, 9] // `b` is still the same
// ```
pub fn (mut a array) delete_many(i int, size int) {
	if i < 0 || i64(i) + i64(size) > i64(a.len) {
		if size > 1 {
			panic_n3('array.delete: index out of range (i,i+size,a.len):', i, i + size, a.len)
		} else {
			panic_n2('array.delete: index out of range (i,a.len):', i, a.len)
		}
	}
	if size == 0 {
		if a.needs_unique_shrink() {
			a.clone_shallow_to_cap(a.len)
		}
		return
	}
	if !a.needs_unique_shrink() {
		new_len := a.len - size
		unsafe {
			vmemmove(&u8(a.data) + u64(i) * u64(a.element_size), &u8(a.data) + u64(i +
				size) * u64(a.element_size), u64(a.len - i - size) * u64(a.element_size))
			vmemset(&u8(a.data) + u64(new_len) * u64(a.element_size), 0,
				u64(size) * u64(a.element_size))
		}
		a.len = new_len
		return
	}
	// Note: if a is [12,34], a.len = 2, a.delete(0)
	// should move (2-0-1) elements = 1 element (the 34) forward
	old_data := a.data
	new_size := a.len - size
	if new_size == 0 {
		unsafe { a.flags.clear(.managed | .noscan_data | .is_slice) }
		a.data = unsafe { nil }
		a.offset = 0
		a.len = 0
		a.cap = 0
		return
	}
	new_cap := new_size
	use_noscan_data := a.uses_noscan_data()
	a.data = a.alloc_array_data_like(u64(new_cap) * u64(a.element_size))
	unsafe { vmemcpy(a.data, old_data, u64(i) * u64(a.element_size)) }
	unsafe {
		vmemcpy(&u8(a.data) + u64(i) * u64(a.element_size), &u8(old_data) + u64(i +
			size) * u64(a.element_size), u64(a.len - i - size) * u64(a.element_size))
	}
	if a.flags.has(.noslices) && !a.flags.has(.managed) {
		unsafe {
			free(old_data)
		}
	}
	a.len = new_size
	a.cap = new_cap
	a.offset = 0
	unsafe {
		if use_noscan_data {
			a.flags.set(.noscan_data)
		} else {
			a.flags.clear(.noscan_data)
		}
	}
	a.set_managed_flags(false)
}

// clear clears the array without deallocating the allocated data.
// It does it by setting the array length to `0`
// Example: mut a := [1,2]; a.clear(); assert a.len == 0
pub fn (mut a array) clear() {
	if a.needs_unique_shrink() {
		unsafe { a.flags.clear(.managed | .noscan_data | .is_slice) }
		a.data = unsafe { nil }
		a.offset = 0
		a.cap = 0
	}
	a.len = 0
}

// reset quickly sets the bytes of all elements of the array to 0.
// Useful mainly for numeric arrays. Note, that calling reset()
// is not safe, when your array contains more complex elements,
// like structs, maps, pointers etc, since setting them to 0,
// can later lead to hard to find bugs.
@[unsafe]
pub fn (mut a array) reset() {
	unsafe { vmemset(a.data, 0, a.len * a.element_size) }
}

// trim shortens the array to `index` elements. It panics if `index` is negative.
// If `index` is at least the current length, the array is unchanged.
// Example: mut a := [1,2,3,4]; a.trim(3); assert a.len == 3
pub fn (mut a array) trim(index int) {
	if index < 0 {
		panic('array.trim: negative length')
	}
	if index < a.len {
		if a.needs_unique_shrink() {
			a.delete_many(index, a.len - index)
			return
		}
		a.len = index
	}
}

// drop advances the array past the first `num` elements whilst preserving spare capacity.
// If `num` is greater than `len` the array will be emptied.
// Example:
// ```v
// mut a := [1,2]
// a << 3
// a.drop(2)
// assert a == [3]
// assert a.cap > a.len
// ```
pub fn (mut a array) drop(num int) {
	if num <= 0 {
		return
	}
	n := if num <= a.len { num } else { a.len }
	blen := u64(n) * u64(a.element_size)
	a.data = unsafe { &u8(a.data) + blen }
	a.offset += int(blen) // TODO: offset should become 64bit as well
	a.len -= n
	a.cap -= n
}

// we manually inline this for single operations for performance without -prod
@[inline; unsafe]
fn (a array) get_unsafe(i int) voidptr {
	unsafe {
		return &u8(a.data) + u64(i) * u64(a.element_size)
	}
}

// Private function. Used to implement array[] operator.
fn (a array) get(i int) voidptr {
	$if !no_bounds_checking {
		if _unlikely_(i < 0 || i >= a.len) {
			panic_n2('array.get: index out of range (i,a.len):', i, a.len)
		}
	}
	$if checked_unsafe ? {
		return cu_checked_offset(a.data, u64(i) * u64(a.element_size), u64(a.element_size),
			false)
	}
	unsafe {
		return &u8(a.data) + u64(i) * u64(a.element_size)
	}
}

$if !v3_backend ? {
	@[markused]
	fn (a array) get_i64(i i64) voidptr {
		$if !no_bounds_checking {
			if _unlikely_(i < 0 || i >= i64(a.len)) {
				panic_n2('array.get: index out of range (i,a.len):', i, a.len)
			}
		}
		$if checked_unsafe ? {
			return cu_checked_offset(a.data, u64(i) * u64(a.element_size), u64(a.element_size),
				false)
		}
		unsafe {
			return &u8(a.data) + u64(i) * u64(a.element_size)
		}
	}

	@[markused]
	fn (a array) get_u64(i u64) voidptr {
		$if !no_bounds_checking {
			if _unlikely_(i >= u64(a.len)) {
				panic('array.get: index out of range (i,a.len): ' + i.str() + ', ' +
					impl_i64_to_string(a.len))
			}
		}
		$if checked_unsafe ? {
			return cu_checked_offset(a.data, i * u64(a.element_size), u64(a.element_size), false)
		}
		unsafe {
			return &u8(a.data) + i * u64(a.element_size)
		}
	}

	@[markused]
	fn (a array) get_ni(i int) voidptr {
		return a.get(v_ni_index(i, a.len))
	}
}

// Private function. Used to implement x = a[i] or { ... }
fn (a array) get_with_check(i int) voidptr {
	if i < 0 || i >= a.len {
		return 0
	}
	$if checked_unsafe ? {
		return cu_checked_offset(a.data, u64(i) * u64(a.element_size), u64(a.element_size),
			false)
	}
	unsafe {
		return &u8(a.data) + u64(i) * u64(a.element_size)
	}
}

$if !v3_backend ? {
	@[markused]
	fn (a array) get_with_check_i64(i i64) voidptr {
		if i < 0 || i >= i64(a.len) {
			return 0
		}
		$if checked_unsafe ? {
			return cu_checked_offset(a.data, u64(i) * u64(a.element_size), u64(a.element_size),
				false)
		}
		unsafe {
			return &u8(a.data) + u64(i) * u64(a.element_size)
		}
	}

	@[markused]
	fn (a array) get_with_check_u64(i u64) voidptr {
		if i >= u64(a.len) {
			return 0
		}
		$if checked_unsafe ? {
			return cu_checked_offset(a.data, i * u64(a.element_size), u64(a.element_size), false)
		}
		unsafe {
			return &u8(a.data) + i * u64(a.element_size)
		}
	}

	@[markused]
	fn (a array) get_with_check_ni(i int) voidptr {
		return a.get_with_check(v_ni_index(i, a.len))
	}
}

// first returns the first element of the `array`.
// If the `array` is empty, this will panic.
// However, `a[0]` returns an error object
// so it can be handled with an `or` block.
pub fn (a array) first() voidptr {
	if a.len == 0 {
		panic('array.first: array is empty')
	}
	return a.data
}

// last returns the last element of the `array`.
// If the `array` is empty, this will panic.
pub fn (a array) last() voidptr {
	if a.len == 0 {
		panic('array.last: array is empty')
	}
	$if checked_unsafe ? {
		// The length may be torn: anchor the last element in the allocation.
		cu_checked_index(a.data, i64(a.len - 1), i64(a.element_size))
	}
	unsafe {
		return &u8(a.data) + u64(a.len - 1) * u64(a.element_size)
	}
}

// pop_left returns the first element of the array and removes it by advancing the data pointer.
// If the `array` is empty, this will panic.
// NOTE: This function:
//   - Reduces both length and capacity by 1
//   - Advances the underlying data pointer by one element
//   - Leaves subsequent elements in-place (no memory copying)
// Sliced views will retain access to the original first element position,
// which is now detached from the array's active memory range.
//
// Example:
// ```v
// mut a := [1, 2, 3, 4, 5]
// b := unsafe { a[..5] } // full slice view
// first := a.pop_left()
//
// // Array now starts from second element
// dump(a) // a: [2, 3, 4, 5]
// assert a.len == 4
// assert a.cap == 4
//
// // Slice retains original memory layout
// dump(b) // b: [1, 2, 3, 4, 5]
// assert b.len == 5
//
// assert first == 1
//
// // Modifications affect both array and slice views
// a[0] = 99
// assert b[1] == 99  // changed in both
// ```
pub fn (mut a array) pop_left() voidptr {
	if a.len == 0 {
		panic('array.pop_left: array is empty')
	}
	first_elem := a.data
	unsafe {
		a.data = &u8(a.data) + u64(a.element_size)
	}
	a.offset += a.element_size
	a.len--
	a.cap--
	return first_elem
}

// pop returns the last element of the array, and removes it.
// If the `array` is empty, this will panic.
// NOTE: this function reduces the length of the given array,
// but arrays sliced from this one will not change. They still
// retain their "view" of the underlying memory.
//
// Example:
// ```v
// mut a := [1, 2, 3, 4, 5, 6, 7, 8, 9]
// b := unsafe{ a[..9] } // creates a "view" (also called a slice) into the same memory
// c := a.pop()
// assert c == 9
// a[1] = 5
// dump(a) // a: [1, 5, 3, 4, 5, 6, 7, 8]
// dump(b) // b: [1, 5, 3, 4, 5, 6, 7, 8, 9]
// assert a.len == 8
// assert b.len == 9
// ```
pub fn (mut a array) pop() voidptr {
	// in a sense, this is the opposite of `a << x`
	if a.len == 0 {
		panic('array.pop: array is empty')
	}
	new_len := a.len - 1
	last_elem := unsafe { &u8(a.data) + u64(new_len) * u64(a.element_size) }
	if a.needs_unique_shrink() {
		a.delete_many(new_len, 1)
		return last_elem
	}
	a.len = new_len
	// Note: a.cap is not changed here *on purpose*, so that
	// further << ops on that array will be more efficient.
	return last_elem
}

// delete_last efficiently deletes the last element of the array.
// It does it simply by reducing the length of the array by 1.
// If the array is empty, this will panic.
// For unique arrays, it also clears the obsolete tail slot.
// See also: [trim](#array.trim)
pub fn (mut a array) delete_last() {
	if a.len == 0 {
		panic('array.delete_last: array is empty')
	}
	if a.needs_unique_shrink() {
		a.delete_many(a.len - 1, 1)
		return
	}
	a.len--
	unsafe {
		vmemset(&u8(a.data) + u64(a.len) * u64(a.element_size), 0, u64(a.element_size))
	}
}

// slice returns an array using the same buffer as original array
// but starting from the `start` element and ending with the element before
// the `end` element of the original array with the length and capacity
// set to the number of the elements in the slice.
// It will remain tied to the same memory location until the length increases
// (copy on grow) or `.clone()` is called on it.
// If `start` and `end` are invalid this function will panic.
// Alternative: Slices can also be made with [start..end] notation
// Alternative: `.slice_ni()` will always return an array.
fn (a array) slice(start int, _end int) array {
	// WARNNING: The is a temp solution for bootstrap!
	end := if _end == max_i64 || _end == max_i32 { a.len } else { _end } // max_int
	$if !no_bounds_checking {
		if start > end {
			panic('array.slice: invalid slice index (start>end):' + impl_i64_to_string(i64(start)) +
				', ' + impl_i64_to_string(end))
		}
		if end > a.len {
			panic('array.slice: slice bounds out of range (' + impl_i64_to_string(end) + ' >= ' +
				impl_i64_to_string(a.len) + ')')
		}
		if start < 0 {
			panic('array.slice: slice bounds out of range (start<0):' + impl_i64_to_string(start))
		}
	}
	// TODO: integrate reference counting
	unsafe { a.mark_buffer_has_slices() }
	$if checked_unsafe ? {
		// The header length may be torn: anchor both ends of the new view in
		// the real allocation before deriving its data pointer.
		if end > start {
			cu_checked_index(a.data, i64(start), i64(a.element_size))
			cu_checked_index(a.data, i64(end - 1), i64(a.element_size))
		}
	}
	offset := u64(start) * u64(a.element_size)
	data := unsafe { &u8(a.data) + offset }
	l := end - start
	mut flags := unsafe { ArrayFlags(u32(a.flags) & (array_alignment_mask | u32(ArrayFlags.managed))) }
	unsafe { flags.set(.is_slice) }
	if a.uses_noscan_data() {
		unsafe { flags.set(.noscan_data) }
	}
	res := array{
		element_size: a.element_size
		data:         data
		offset:       a.offset + int(offset) // TODO: offset should become 64bit
		len:          l
		cap:          l
		flags:        flags
	}
	return res
}

// slice_ni returns an array using the same buffer as original array
// but starting from the `start` element and ending with the element before
// the `end` element of the original array.
// This function can use negative indexes `a.slice_ni(-3, a.len)`
// that get the last 3 elements of the array otherwise it return an empty array.
// This function always return a valid array.
fn (a array) slice_ni(_start int, _end int) array {
	unsafe { a.mark_buffer_has_slices() }
	mut flags := unsafe { ArrayFlags(u32(a.flags) & (array_alignment_mask | u32(ArrayFlags.managed))) }
	unsafe { flags.set(.is_slice) }
	if a.uses_noscan_data() {
		unsafe { flags.set(.noscan_data) }
	}
	// WARNNING: The is a temp solution for bootstrap!
	mut end := if _end == max_i64 || _end == max_i32 { a.len } else { _end } // max_int
	mut start := _start

	if start < 0 {
		start = a.len + start
		if start < 0 {
			start = 0
		}
	}

	if end < 0 {
		end = a.len + end
		if end < 0 {
			end = 0
		}
	}
	if end >= a.len {
		end = a.len
	}

	if start >= a.len || start > end {
		res := array{
			element_size: a.element_size
			data:         a.data
			offset:       a.offset
			len:          0
			cap:          0
			flags:        flags
		}
		return res
	}

	$if checked_unsafe ? {
		// The header length may be torn: anchor both ends of the new view in
		// the real allocation before deriving its data pointer.
		if end > start {
			cu_checked_index(a.data, i64(start), i64(a.element_size))
			cu_checked_index(a.data, i64(end - 1), i64(a.element_size))
		}
	}
	offset := u64(start) * u64(a.element_size)
	data := unsafe { &u8(a.data) + offset }
	l := end - start
	res := array{
		element_size: a.element_size
		data:         data
		offset:       a.offset + int(offset) // TODO: offset should be 64bit
		len:          l
		cap:          l
		flags:        flags
	}
	return res
}

// clone_static_to_depth() returns an independent copy of a given array.
// Unlike `clone_to_depth()` it has a value receiver and is used internally
// for slice-clone expressions like `a[2..4].clone()` and in -autofree generated code.
fn (a array) clone_static_to_depth(depth int) array {
	return unsafe { a.clone_to_depth(depth) }
}

// clone returns an independent copy of a given array.
// this will be overwritten by `cgen` with an appropriate call to `.clone_to_depth()`
// However the `checker` needs it here.
pub fn (a &array) clone() array {
	return unsafe { a.clone_to_depth(0) }
}

// recursively clone given array - `unsafe` when called directly because depth is not checked
@[unsafe]
pub fn (a &array) clone_to_depth(depth int) array {
	source_capacity_in_bytes := u64(a.cap) * u64(a.element_size)
	use_noscan_data := depth == 0 && a.uses_noscan_data()
	// Unless nested arrays/strings are cloned element by element below, the
	// whole capacity is copied from `a`, so zeroing the new buffer first is wasted.
	clones_elements := depth > 0 && a.len >= 0 && a.cap >= a.len
		&& (a.element_size == sizeof(array) || a.element_size == sizeof(string))
	copies_capacity := !clones_elements && a.data != 0 && source_capacity_in_bytes > 0
	mut data := unsafe { nil }
	if a.cap > 0 {
		if use_noscan_data {
			if copies_capacity {
				data = a.alloc_array_data_like_uninit(source_capacity_in_bytes)
			} else {
				data = a.alloc_array_data_like(source_capacity_in_bytes)
			}
		} else if copies_capacity {
			data = a.alloc_array_data_like_uninit(source_capacity_in_bytes)
		} else {
			data = a.alloc_array_data_like(source_capacity_in_bytes)
		}
	}
	mut arr := array{
		element_size: a.element_size
		data:         data
		len:          a.len
		cap:          a.cap
		flags:        a.storage_flags(use_noscan_data)
	}
	// Recursively clone-generated elements if array element is array type
	if depth > 0 && a.element_size == sizeof(array) && a.len >= 0 && a.cap >= a.len {
		ar := array{}
		asize := int(sizeof(array))
		for i in 0 .. a.len {
			unsafe { vmemcpy(&ar, a.get_unsafe(i), asize) }
			ar_clone := unsafe { ar.clone_to_depth(depth - 1) }
			unsafe { arr.set_unsafe(i, &ar_clone) }
		}
		return arr
	} else if depth > 0 && a.element_size == sizeof(string) && a.len >= 0 && a.cap >= a.len {
		for i in 0 .. a.len {
			str_ptr := unsafe { &string(a.get_unsafe(i)) }
			str_clone := (*str_ptr).clone()
			unsafe { arr.set_unsafe(i, &str_clone) }
		}
		return arr
	}
	if a.data != 0 && source_capacity_in_bytes > 0 {
		unsafe { vmemcpy(arr.data, a.data, source_capacity_in_bytes) }
	}
	return arr
}

// we manually inline this for single operations for performance without -prod
@[inline; unsafe]
fn (mut a array) set_unsafe(i int, val voidptr) {
	unsafe { vmemcpy(&u8(a.data) + u64(a.element_size) * u64(i), val, a.element_size) }
}

// Private function. Used to implement assignment to the array element.
fn (mut a array) set(i int, val voidptr) {
	$if !no_bounds_checking {
		if _unlikely_(i < 0 || i >= a.len) {
			panic_n2('array.set: index out of range (i,a.len):', i, a.len)
		}
	}
	$if checked_unsafe ? {
		dest := cu_checked_offset(a.data, u64(i) * u64(a.element_size), u64(a.element_size),
			true)
		unsafe { vmemcpy(dest, val, a.element_size) }
	} $else {
		unsafe { vmemcpy(&u8(a.data) + u64(a.element_size) * u64(i), val, a.element_size) }
	}
}

// array_sort_move copies `count` elements of `element_size` bytes from index `si`
// of `src` to index `di` of `dst`. The compiler's lowered stable sort calls it
// with indexes it has already bounded, so it skips the per-element range checks
// of `array.set`.
@[inline; markused; unsafe]
fn array_sort_move(dst voidptr, di int, src voidptr, si int, count int, element_size uint) {
	vmemcpy(&u8(dst) + uint(di) * element_size, &u8(src) + uint(si) * element_size,
		int(uint(count) * element_size))
}

$if !v3_backend ? {
	@[markused]
	fn (mut a array) set_i64(i i64, val voidptr) {
		$if !no_bounds_checking {
			if _unlikely_(i < 0 || i >= i64(a.len)) {
				panic_n2('array.set: index out of range (i,a.len):', i, a.len)
			}
		}
		$if checked_unsafe ? {
			dest := cu_checked_offset(a.data, u64(i) * u64(a.element_size),
				u64(a.element_size), true)
			unsafe { vmemcpy(dest, val, a.element_size) }
		} $else {
			unsafe { vmemcpy(&u8(a.data) + u64(a.element_size) * u64(i), val, a.element_size) }
		}
	}

	@[markused]
	fn (mut a array) set_u64(i u64, val voidptr) {
		$if !no_bounds_checking {
			if _unlikely_(i >= u64(a.len)) {
				panic('array.set: index out of range (i,a.len): ' + i.str() + ', ' +
					impl_i64_to_string(a.len))
			}
		}
		$if checked_unsafe ? {
			dest := cu_checked_offset(a.data, u64(a.element_size) * i, u64(a.element_size),
				true)
			unsafe { vmemcpy(dest, val, a.element_size) }
		} $else {
			unsafe { vmemcpy(&u8(a.data) + u64(a.element_size) * i, val, a.element_size) }
		}
	}

	@[markused]
	fn (mut a array) set_ni(i int, val voidptr) {
		a.set(v_ni_index(i, a.len), val)
	}
}

// copy_element_to copies a single `element_size` byte element from `src` to `dest`.
// It dispatches the common small element sizes to `vmemcpy_unchecked` with a *compile time
// constant* size: since it is inlined and forwards to `C.memcpy`, a literal size lets the C
// backend inline the copy as plain loads/stores instead of a `memcpy` library call, which
// otherwise dominates the cost of single element pushes (`a << x`) in hot loops.
// The copy semantics stay exactly those of `memcpy`, so it is safe for arbitrary element
// types regardless of their alignment, padding or aliasing.
@[inline; unsafe]
fn copy_element_to(dest voidptr, src voidptr, element_size int) {
	unsafe {
		match element_size {
			1 { vmemcpy_unchecked(dest, src, 1) }
			2 { vmemcpy_unchecked(dest, src, 2) }
			4 { vmemcpy_unchecked(dest, src, 4) }
			8 { vmemcpy_unchecked(dest, src, 8) }
			16 { vmemcpy_unchecked(dest, src, 16) }
			else { vmemcpy_unchecked(dest, src, element_size) }
		}
	}
}

// grown returns `a` with room for `required` elements. It is the rare path of
// `push`, which calls it out of line and by value: inlined, the growth makes
// `push` too large for the C compiler to inline that in turn, and a call that
// takes the address of the array keeps the caller's array in memory for every
// `a << x`, where it otherwise stays in registers.
@[noinline]
fn (a array) grown(required int) array {
	mut res := array{
		...a
	}
	res.ensure_cap(required)
	return res
}

// unshared returns `a` with a buffer of its own, for a `push` to a slice.
// It is out of line and by value for the reasons that grown is.
@[noinline]
fn (a array) unshared() array {
	mut res := array{
		...a
	}
	res.clone_shallow_to_cap(res.cap)
	return res
}

// take_buffer makes `a` use the buffer of `other`, which grown or unshared made
// from it. The length and the element size are not copied: they did not change,
// and the caller often knows them, where it knows nothing of what a call returned.
@[inline]
fn (mut a array) take_buffer(other array) {
	a.data = other.data
	a.offset = other.offset
	a.cap = other.cap
	a.flags = other.flags
}

@[inline]
fn (mut a array) push(val voidptr) {
	$if !no_bounds_checking {
		if _unlikely_(a.len < 0) {
			panic('array.push: negative len')
		}
	}
	if _unlikely_(a.len >= max_int) {
		panic('array.push: len bigger than max_int')
	}
	required := a.len + 1
	if _unlikely_(required > a.cap) {
		a.take_buffer(a.grown(required))
	} else if _unlikely_(a.flags.has(.is_slice)) {
		// `required <= a.cap` here, so this is the `needs_unique_append` case
		a.take_buffer(a.unshared())
	}
	unsafe {
		copy_element_to(&u8(a.data) + u64(a.element_size) * u64(a.len), val, a.element_size)
	}
	a.len++
}

// try_push appends `val` to the array, but only when it already has spare
// capacity. It never allocates: it returns false and leaves the array
// completely unchanged (length and contents) when `a.len == a.cap`, or when the
// array is a slice sharing its spare capacity with another array.
pub fn (mut a array) try_push(val voidptr) bool {
	if a.len < 0 || a.len >= a.cap || a.flags.has(.is_slice) {
		return false
	}
	unsafe {
		copy_element_to(&u8(a.data) + u64(a.element_size) * u64(a.len), val, a.element_size)
	}
	a.len++
	return true
}

// push_many implements the functionality for pushing another array.
// `val` is array.data and user facing usage is `a << [1,2,3]`
@[unsafe]
pub fn (mut a array) push_many(val voidptr, size int) {
	if size <= 0 || val == unsafe { nil } {
		return
	}
	new_len := i64(a.len) + i64(size)
	if new_len > max_int {
		// string interpolation also uses <<; avoid it, use a fixed string for the panic
		panic('array.push_many: new len exceeds max_int')
	}
	if a.needs_unique_append(int(new_len)) {
		a.clone_shallow_to_cap(a.cap)
	}
	is_self_append := a.data == val && a.data != 0
	if int(new_len) > a.cap {
		a.ensure_cap(int(new_len))
	}
	if is_self_append {
		// handle `arr << arr`
		cloned := a.clone()
		unsafe {
			vmemcpy(&u8(a.data) + u64(a.element_size) * u64(a.len), cloned.data,
				u64(a.element_size) * u64(size))
		}
	} else {
		if a.data != 0 && val != 0 {
			unsafe {
				vmemcpy(&u8(a.data) + u64(a.element_size) * u64(a.len), val,
					u64(a.element_size) * u64(size))
			}
		}
	}
	a.len = int(new_len)
}

// push_string_bytes appends the bytes of `s` to the `[]u8` array `a`, like `a << s.bytes()`
// without the temporary array. The compiler lowers that append to this call.
fn (mut a array) push_string_bytes(s string) {
	if s.len == 0 {
		return
	}
	src := uint(s.str)
	src_end := src + uint(s.len)
	data := uint(a.data)
	header := uint(&a)
	if (src < header + uint(sizeof(array)) && src_end > header)
		|| (a.data != unsafe { nil } && src < data + uint(a.cap)
			&& src_end > data - uint(a.offset)) {
		// Include the prefix kept before data after drop or pop_left in the storage range.
		// An unsafe string view may overlap that storage or the array header.
		// Growing or unsharing can mutate either: snapshot the bytes before appending.
		tmp := s.bytes()
		a.push_many(tmp.data, tmp.len)
		return
	}
	a.push_many(s.str, s.len)
}

// reverse_in_place reverses existing array data, modifying original array.
pub fn (mut a array) reverse_in_place() {
	if a.len < 2 || a.element_size == 0 {
		return
	}
	unsafe {
		mut tmp_value := malloc(a.element_size)
		for i in 0 .. a.len / 2 {
			vmemcpy(tmp_value, &u8(a.data) + u64(i) * u64(a.element_size), a.element_size)
			vmemcpy(&u8(a.data) + u64(i) * u64(a.element_size), &u8(a.data) + u64(a.len - 1 -
				i) * u64(a.element_size), a.element_size)
			vmemcpy(&u8(a.data) + u64(a.len - 1 - i) * u64(a.element_size), tmp_value,
				a.element_size)
		}
		free(tmp_value)
	}
}

// reverse returns a new array with the elements of the original array in reverse order.
pub fn (a array) reverse() array {
	if a.len < 2 {
		return a.clone()
	}
	use_noscan_data := a.uses_noscan_data()
	mut arr := array{
		element_size: a.element_size
		data:         a.alloc_array_data_like(u64(a.cap) * u64(a.element_size))
		len:          a.len
		cap:          a.cap
		flags:        a.storage_flags(use_noscan_data)
	}
	for i in 0 .. a.len {
		unsafe { arr.set_unsafe(i, a.get_unsafe(a.len - 1 - i)) }
	}
	return arr
}

// free frees all memory occupied by the array.
@[unsafe]
pub fn (a &array) free() {
	$if prealloc {
		if !prealloc_heap_active() {
			if !a.flags.has(.is_slice) && !a.flags.has(.nofree) && !a.buffer_has_retained_fixed_views() {
				unsafe { prealloc_discard_pages(a.data, uint(a.cap) * uint(a.element_size)) }
			}
			return
		}
	}
	// A slice is a borrowed view into another array's buffer; its `.data` points
	// into (not at the start of) that buffer. Freeing it resolves back to the
	// owner's block (via `.data - .offset`) and frees live memory out from under
	// the owner. Harmless with the default allocator (the block is still mapped),
	// but a use-after-free that guard-malloc/ASAN flag. Only the owner frees.
	// The slice of a fixed array is the owner of its buffer.
	if a.flags.has(.is_slice) && !a.flags.has(array_flag_fixed_slice_copy) {
		return
	}
	if a.flags.has(.nofree) || a.buffer_has_retained_fixed_views() {
		return
	}
	mblock_ptr := &u8(uint(a.data) - uint(a.offset))
	if mblock_ptr != unsafe { nil } {
		unsafe {
			allocation := if a.flags.has(.managed) {
				header := a.data_header()
				if array_grow_links_enabled() {
					free_outgrown_buffers(header)
				}
				header.allocation
			} else {
				voidptr(mblock_ptr)
			}
			if a.flags.has(.noslices) {
				free_unaliased(allocation)
			} else {
				free(allocation)
			}
		}
	}
	unsafe {
		a.data = nil
		a.offset = 0
		a.len = 0
		a.cap = 0
	}
}

// Some of the following functions have no implementation in V and exist here
// to expose them to the array namespace. Their implementation is compiler
// specific because of their use of `it` and `a < b` expressions.
// Therefore, the implementation is left to the backend.

// filter creates a new array with all elements that pass the test.
// Ignore the function signature. `filter` does not take an actual callback. Rather, it
// takes an `it` expression.
//
// Certain array functions (`filter` `any` `all`) support a simplified
// domain-specific-language by the backend compiler to make these operations
// more idiomatic to V. These functions are described here, but their implementation
// is compiler specific.
//
// Each function takes a boolean test expression as its single argument.
// These test expressions may use `it` as a pointer to a single element at a time.
//
// Example: a := [10,20,30,3,5,99]; assert a.filter(it < 5) == [3] // create an array of elements less than 5
// Example: a := [10,20,30,3,5,99]; assert a.filter(it % 2 == 1) == [3,5,99] // create an array of only odd elements
// Example: struct Named { name string }; a := [Named{'Abc'}, Named{'Bcd'}, Named{'Az'}]; assert a.filter(it.name[0] == `A`).len == 2
pub fn (a array) filter(predicate fn (voidptr) bool) array

// any tests whether at least one element in the array passes the test.
// Ignore the function signature. `any` does not take an actual callback. Rather, it
// takes an `it` expression.
// It returns `true` if it finds an element passing the test. Otherwise,
// it returns `false`. It doesn't modify the array.
//
// Example: a := [2,3,4]; assert a.any(it % 2 == 1) // 3 is odd, so this will pass
// Example: struct Named { name string }; a := [Named{'Bob'}, Named{'Bilbo'}]; assert a.any(it.name == 'Bob') // the first element will match
pub fn (a array) any(predicate fn (voidptr) bool) bool

// count counts how many elements in array pass the test.
// Ignore the function signature. `count` does not take an actual callback. Rather, it
// takes an `it` expression.
//
// Example: a := [10,3,5,7]; assert a.count(it % 2 == 1) == 3 // will return how many elements are odd
pub fn (a array) count(predicate fn (voidptr) bool) int

// all tests whether all elements in the array pass the test.
// Ignore the function signature. `all` does not take an actual callback. Rather, it
// takes an `it` expression.
// It returns `false` if any element fails the test. Otherwise,
// it returns `true`. It doesn't modify the array.
//
// Example: a := [3,5,7,9]; assert a.all(it % 2 == 1) // will return true if every element is odd
pub fn (a array) all(predicate fn (voidptr) bool) bool

// map creates a new array populated with the results of calling a provided function
// on every element in the calling array.
// It also accepts an `it` expression.
//
// Example:
// ```v
// words := ['hello', 'world']
// r1 := words.map(it.to_upper())
// assert r1 == ['HELLO', 'WORLD']
//
// // map can also accept anonymous functions
// r2 := words.map(fn (w string) string {
// 	return w.to_upper()
// })
// assert r2 == ['HELLO', 'WORLD']
// ```
pub fn (a array) map(callback fn (voidptr) voidptr) array

// sort sorts the array in place.
// Ignore the function signature. Passing a callback to `.sort` is not supported
// for now. Consider using the `.sort_with_compare` method if you need it.
//
// sort can take a boolean test expression as its single argument.
// The expression uses 2 'magic' variables `a` and `b` as pointers to the two elements
// being compared.
// Equal elements keep their original relative order.
// Without an argument, the order is ascending by `<`; float NaNs, which `<` cannot
// order, come last, in their original relative order. A test expression is used
// as given, so `sort(a < b)` does not order floats around a NaN.
//
// Example: mut aa := [5,2,1,10]; aa.sort(); assert aa == [1,2,5,10] // will sort the array in ascending order
// Example: mut aa := [5,2,1,10]; aa.sort(b < a); assert aa == [10,5,2,1] // will sort the array in descending order
// Example: struct Named { name string }; mut aa := [Named{'Abc'}, Named{'Xyz'}]; aa.sort(b.name < a.name); assert aa.map(it.name) == ['Xyz','Abc'] // will sort descending by the .name field
pub fn (mut a array) sort(callback fn (voidptr, voidptr) int)

// sorted returns a sorted copy of the original array. The original array is *NOT* modified.
// See also .sort() .
// Equal elements keep their original relative order.
// Without an argument, float NaNs come last, as in .sort() .
// Example: assert [9,1,6,3,9].sorted() == [1,3,6,9,9]
// Example: assert [9,1,6,3,9].sorted(b < a) == [9,9,6,3,1]
pub fn (a &array) sorted(callback fn (voidptr, voidptr) int) array

// sort_with_compare sorts the array in-place using the results of the
// given function to determine sort order.
//
// The function should return one of three values:
// - `-1` when `a` should come before `b` ( `a < b` )
// - `1`  when `b` should come before `a` ( `b < a` )
// - `0`  when the order cannot be determined ( `a == b` )
// Returning `0` keeps equal elements in their original relative order.
//
// Example:
// ```v
// mut a := ['hi', '1', '5', '3']
// a.sort_with_compare(fn (a &string, b &string) int {
// 		if a < b {
// 			return -1
// 		}
// 		if a > b {
// 			return 1
// 		}
// 		return 0
// })
// assert a == ['1', '3', '5', 'hi']
// ```
pub fn (mut a array) sort_with_compare(callback FnSortCB) {
	$if freestanding {
		panic('sort_with_compare does not work with -freestanding')
	} $else {
		unsafe { vqsort(a.data, uint(a.len), uint(a.element_size), callback) }
	}
}

// sorted_with_compare sorts a clone of the array. The original array is not modified.
// It uses the results of the given function to determine sort order.
// See also .sort_with_compare()
// Equal elements keep their original relative order.
pub fn (a &array) sorted_with_compare(callback FnSortCB) array {
	mut r := a.clone()
	unsafe { vqsort(r.data, uint(r.len), uint(r.element_size), callback) }
	return r
}

// contains determines whether an array includes a certain value among its elements.
// It will return `true` if the array contains an element with this value.
// It is similar to `.any` but does not take an `it` expression.
//
// Example: assert [1, 2, 3].contains(4) == false
pub fn (a array) contains(value voidptr) bool

// index returns the first index at which a given element can be found in the array or `-1` if the value is not found.
pub fn (a array) index(value voidptr) int

// last_index returns the last index at which a given element can be found in the array or `-1` if the value is not found.
pub fn (a array) last_index(value voidptr) int

@[direct_array_access; unsafe]
pub fn (mut a []string) free() {
	$if prealloc {
		if !prealloc_heap_active() { return }
	}
	for mut s in a {
		unsafe { s.free() }
	}
	mut arr := unsafe { &array(a) }
	unsafe { arr.free() }
}

// The following functions are type-specific functions that apply
// to arrays of different types in different ways.

// str returns a string representation of an array of strings.
// Example: assert ['a', 'b', 'c'].str() == "['a', 'b', 'c']"
@[direct_array_access; manualfree]
pub fn (a []string) str() string {
	mut sb_len := 4 // 2x" + 1x, + 1xspace
	if a.len > 0 {
		// assume that most strings will be ~large as the first
		sb_len += a[0].len
		sb_len *= a.len
	}
	sb_len += 2 // 1x[ + 1x]
	mut sb := strings.new_builder(sb_len)
	sb.write_u8(`[`)
	for i in 0 .. a.len {
		val := a[i]
		sb.write_u8(`'`)
		sb.write_string(val)
		sb.write_u8(`'`)
		if i < a.len - 1 {
			sb.write_string(', ')
		}
	}
	sb.write_u8(`]`)
	res := sb.str()
	unsafe { sb.free() }
	return res
}

// hex returns a string with the hexadecimal representation of the byte elements of the array `b`.
pub fn (b []u8) hex() string {
	if b.len == 0 {
		return ''
	}
	return unsafe { data_to_hex_string(b.data, b.len) }
}

// copy copies elements from `src` to `dst`, like Go's `copy`, and returns the number
// of elements copied, which is the minimum of the lengths of both arguments.
// `dst` can be a dynamic array, a fixed size array, or a slice of either. The elements
// are written in place, so `copy(mut fixed[2..], src)` updates `fixed` itself.
// `src` can be a dynamic array, a fixed size array, a slice of either, or a string
// when `dst` holds bytes. Both must have the same element type. They may overlap.
// With `-d ownership`, elements that need destruction are cloned into `dst`, and the
// elements they replace are dropped.
// Example: mut a := [3]int{}; n := copy(mut a, [1, 2, 3, 4]); assert n == 3; assert a == [1, 2, 3]!
// NOTE: This is not an `array` method. The compiler accepts any of the argument types
// above; the `[]u8` parameters here only describe the byte case.
// See also: `arrays.copy`.
pub fn copy(mut dst []u8, src []u8) int {
	min := if dst.len < src.len { dst.len } else { src.len }
	if min > 0 {
		unsafe { vmemmove(dst.data, src.data, int(min) * int(dst.element_size)) }
	}
	return min
}

// grow_cap grows the array's capacity by `amount` elements.
// Internally, it does this by copying the entire array to
// a new memory location (creating a clone).
pub fn (mut a array) grow_cap(amount int) {
	if amount > max_int - a.cap {
		panic('array.grow_cap: max_int will be exceeded by new cap:${u64(amount) + u64(a.cap)}')
	}
	new_cap := i64(amount) + i64(a.cap)
	a.ensure_cap(int(new_cap))
}

// grow_len ensures that an array has a.len + amount of length
// Internally, it does this by copying the entire array to
// a new memory location (creating a clone) unless the array.cap
// is already large enough.
@[unsafe]
pub fn (mut a array) grow_len(amount int) {
	if amount > max_int - a.len {
		panic('array.grow_len: max_int will be exceeded by new len:${u64(amount) + u64(a.len)}')
	}
	new_len := i64(amount) + i64(a.len)
	a.ensure_cap(int(new_len))
	a.len = int(new_len)
}

// pointers returns a new array, where each element
// is the address of the corresponding element in the array.
@[unsafe]
pub fn (a array) pointers() []voidptr {
	mut res := []voidptr{}
	for i in 0 .. a.len {
		unsafe { res << a.get_unsafe(i) }
	}
	return res
}

// vbytes on `voidptr` makes a V []u8 structure from a C style memory buffer.
// The bytes are borrowed. A negative length causes a panic.
@[unsafe]
pub fn (data voidptr) vbytes(len int) []u8 {
	if len < 0 {
		panic_n('vbytes: negative length: ', len)
	}
	res := array{
		element_size: 1
		data:         data
		len:          len
		cap:          len
	}
	return res
}

// vbytes on `&u8` makes a V []u8 structure from a C style memory buffer.
// The bytes are borrowed. A negative length causes a panic.
@[unsafe]
pub fn (data &u8) vbytes(len int) []u8 {
	return unsafe { voidptr(data).vbytes(len) }
}

// free frees the memory allocated
@[unsafe]
pub fn (data &u8) free() {
	unsafe { free(data) }
}

@[if !no_bounds_checking ?; inline]
fn panic_on_negative_len(len int) {
	if _unlikely_(len < 0) {
		panic_n('negative .len:', len)
	}
}

@[if !no_bounds_checking ?; inline]
fn panic_on_negative_cap(cap int) {
	if _unlikely_(cap < 0) {
		panic_n('negative .cap:', cap)
	}
}

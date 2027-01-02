// non-pub versions of array functions
// that allocale new memory using `GC_MALLOC_ATOMIC()`
// when `-gc boehm_*_opt` is used. These memory areas are not
// scanned for pointers.

module builtin

@[inline]
fn alloc_array_data_noscan(total_size u64) voidptr {
	raw := vcalloc_noscan(array_data_allocation_size(total_size))
	return init_array_data(raw)
}

@[inline]
fn alloc_array_data_noscan_uninit(total_size u64) voidptr {
	raw := unsafe { malloc_noscan_uninit(array_data_allocation_size(total_size)) }
	return init_array_data(raw)
}

@[inline]
fn (mut a array) clone_shallow_to_cap_noscan(new_cap int) {
	if new_cap <= 0 {
		unsafe { a.flags.clear(.managed | .noscan_data | .is_slice) }
		a.data = unsafe { nil }
		a.offset = 0
		a.cap = 0
		return
	}
	total_size := u64(new_cap) * u64(a.element_size)
	new_data := alloc_array_data_noscan_uninit(total_size)
	copy_size := u64(a.len) * u64(a.element_size)
	if a.data != unsafe { nil } && copy_size > 0 {
		unsafe { vmemcpy(new_data, a.data, copy_size) }
	}
	a.data = new_data
	a.offset = 0
	a.cap = new_cap
	unsafe { a.flags.set(.noscan_data) }
	a.set_managed_flags(false)
}

fn __new_array_noscan(mylen int, cap int, elm_size int) array {
	panic_on_negative_len(mylen)
	panic_on_negative_cap(cap)
	cap_ := if cap < mylen { mylen } else { cap }
	total_size := u64(cap_) * u64(elm_size)
	mut data := unsafe { nil }
	if cap_ > 0 && mylen == 0 {
		data = alloc_array_data_noscan_uninit(total_size)
	} else if cap_ > 0 {
		data = alloc_array_data_noscan(total_size)
	}
	arr := array{
		element_size: elm_size
		data:         data
		len:          mylen
		cap:          cap_
		flags:        .managed | .noscan_data
	}
	return arr
}

fn __new_array_with_default_noscan(mylen int, cap int, elm_size int, val voidptr) array {
	panic_on_negative_len(mylen)
	panic_on_negative_cap(cap)
	cap_ := if cap < mylen { mylen } else { cap }
	mut arr := array{
		element_size: elm_size
		len:          mylen
		cap:          cap_
		flags:        .managed | .noscan_data
	}
	if cap_ > 0 {
		arr.data = alloc_array_data_noscan(u64(cap_) * u64(elm_size))
	}
	if val != 0 && arr.data != unsafe { nil } {
		if elm_size == 1 {
			byte_value := *(&u8(val))
			dptr := &u8(arr.data)
			for i in 0 .. arr.len {
				unsafe {
					dptr[i] = byte_value
				}
			}
		} else {
			for i in 0 .. arr.len {
				unsafe { arr.set_unsafe(i, val) }
			}
		}
	}
	return arr
}

fn __new_array_with_multi_default_noscan(mylen int, cap int, elm_size int, val voidptr) array {
	panic_on_negative_len(mylen)
	panic_on_negative_cap(cap)
	cap_ := if cap < mylen { mylen } else { cap }
	mut arr := array{
		element_size: elm_size
		len:          mylen
		cap:          cap_
		flags:        .managed | .noscan_data
	}
	if cap_ > 0 {
		arr.data = alloc_array_data_noscan(u64(cap_) * u64(elm_size))
	}
	if val != 0 && arr.data != unsafe { nil } {
		for i in 0 .. arr.len {
			unsafe { arr.set_unsafe(i, charptr(val) + i * elm_size) }
		}
	}
	return arr
}

fn __new_array_with_array_default_noscan(mylen int, cap int, elm_size int, val array) array {
	panic_on_negative_len(mylen)
	panic_on_negative_cap(cap)
	cap_ := if cap < mylen { mylen } else { cap }
	mut arr := array{
		element_size: elm_size
		len:          mylen
		cap:          cap_
		flags:        .managed | .noscan_data
	}
	if cap_ > 0 {
		arr.data = alloc_array_data_noscan(u64(cap_) * u64(elm_size))
	}
	for i in 0 .. arr.len {
		val_clone := val.clone()
		unsafe { arr.set_unsafe(i, &val_clone) }
	}
	return arr
}

// Private function, used by V (`nums := [1, 2, 3]`)
fn new_array_from_c_array_noscan(len int, cap int, elm_size int, c_array voidptr) array {
	panic_on_negative_len(len)
	panic_on_negative_cap(cap)
	cap_ := if cap < len { len } else { cap }
	total_size := u64(cap_) * u64(elm_size)
	copy_size := u64(len) * u64(elm_size)
	// The first `len` elements are copied over below; only the spare capacity is zeroed.
	arr := array{
		element_size: elm_size
		data:         if total_size > 0 {
			alloc_array_data_noscan_uninit(total_size)
		} else {
			alloc_array_data_noscan(total_size)
		}
		len:          len
		cap:          cap_
		flags:        .managed | .noscan_data
	}
	// TODO: Write all memory functions (like memcpy) in V
	unsafe {
		vmemcpy(arr.data, c_array, copy_size)
		if total_size > copy_size {
			vmemset(&u8(arr.data) + copy_size, 0, total_size - copy_size)
		}
	}
	return arr
}

// Private function. Doubles array capacity if needed.
fn (mut a array) ensure_cap_noscan(required int) {
	if required <= a.cap {
		return
	}
	if a.flags.has(.nogrow) {
		panic_n('array.ensure_cap_noscan: array with the flag `.nogrow` cannot grow in size, array required new size:',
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
			panic_n('array.ensure_cap_noscan: array needs to grow to cap (which is > 2^31):', cap)
		}
	}
	new_size := u64(cap) * u64(a.element_size)
	new_data := alloc_array_data_noscan_uninit(new_size)
	if a.data != unsafe { nil } {
		unsafe { vmemcpy(new_data, a.data, u64(a.len) * u64(a.element_size)) }
		// TODO: the old data may be leaked when no GC is used (ref-counting?)
	}
	a.data = new_data
	a.offset = 0
	a.cap = int(cap)
	a.set_managed_flags(false)
}

// repeat returns a new array with the given array elements repeated given times.
// `cgen` will replace this with an appropriate call to `repeat_to_depth()`

// version of `repeat()` that handles multi dimensional arrays
// `unsafe` to call directly because `depth` is not checked
@[unsafe]
fn (a array) repeat_to_depth_noscan(count int, depth int) array {
	if count < 0 {
		panic_n('array.repeat: count is negative:', count)
	}
	if a.len > 0 && count > max_int / a.len {
		panic('array.repeat: result is too large')
	}
	new_len := count * a.len
	a_total_size := u64(a.len) * u64(a.element_size)
	if a_total_size > 0 && u64(count) > (u64(max_int) - 1) / a_total_size {
		panic('array.repeat: result is too large')
	}
	mut size := u64(new_len) * u64(a.element_size)
	if size == 0 {
		size = u64(a.element_size)
	}
	mut data := unsafe { nil }
	if depth > 0 {
		data = alloc_array_data(size)
	} else {
		data = alloc_array_data_noscan(size)
	}
	arr := array{
		element_size: a.element_size
		data:         data
		len:          new_len
		cap:          new_len
		flags:        if depth == 0 { .managed | .noscan_data } else { .managed }
	}
	if a.len > 0 {
		arr_step_size := u64(a.len) * u64(arr.element_size)
		mut eptr := &u8(arr.data)
		unsafe {
			for _ in 0 .. count {
				if depth > 0 {
					ary_clone := a.clone_to_depth_noscan(depth)
					vmemcpy(eptr, &u8(ary_clone.data), a_total_size)
				} else {
					vmemcpy(eptr, &u8(a.data), a_total_size)
				}
				eptr += arr_step_size
			}
		}
	}
	return arr
}

// insert inserts a value in the array at index `i`
fn (mut a array) insert_noscan(i int, val voidptr) {
	if i < 0 || i > a.len {
		panic_n2('array.insert_noscan: index out of range (i,a.len):', i, a.len)
	}
	if a.len == max_int {
		panic('array.insert_noscan: a.len reached max_int')
	}
	required := a.len + 1
	if a.needs_unique_shift(required) {
		a.clone_shallow_to_cap_noscan(a.cap)
	} else if required > a.cap {
		a.ensure_cap_noscan(required)
	}
	unsafe {
		vmemmove(a.get_unsafe(i + 1), a.get_unsafe(i), u64(a.len - i) * u64(a.element_size))
		a.set_unsafe(i, val)
	}
	a.len++
}

// insert_many inserts many values into the array from index `i`.
@[unsafe]
fn (mut a array) insert_many_noscan(i int, val voidptr, size int) {
	if i < 0 || i > a.len {
		panic_n2('array.insert_many: index out of range (i, a.len):', i, a.len)
	}
	new_len := i64(a.len) + i64(size)
	if new_len > max_int {
		panic_n('array.insert_many_noscan: max_int will be exceeded by a.len:', new_len)
	}
	if a.needs_unique_shift(int(new_len)) {
		a.clone_shallow_to_cap_noscan(a.cap)
	} else if int(new_len) > a.cap {
		a.ensure_cap_noscan(int(new_len))
	}
	elem_size := a.element_size
	unsafe {
		iptr := a.get_unsafe(i)
		vmemmove(a.get_unsafe(i + size), iptr, u64(a.len - i) * u64(elem_size))
		vmemcpy(iptr, val, u64(size) * u64(elem_size))
	}
	a.len = int(new_len)
}

// prepend prepends one value to the array.
fn (mut a array) prepend_noscan(val voidptr) {
	a.insert_noscan(0, val)
}

// prepend_many prepends another array to this array.
@[unsafe]
fn (mut a array) prepend_many_noscan(val voidptr, size int) {
	unsafe { a.insert_many_noscan(0, val, size) }
}

// pop_left returns the first element of the array and removes it by advancing the data pointer.
fn (mut a array) pop_left_noscan() voidptr {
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
	return unsafe { memdup_noscan(first_elem, a.element_size) }
}

// pop returns the last element of the array, and removes it.
fn (mut a array) pop_noscan() voidptr {
	// in a sense, this is the opposite of `a << x`
	if a.len == 0 {
		panic('array.pop: array is empty')
	}
	new_len := a.len - 1
	last_elem := unsafe { &u8(a.data) + u64(new_len) * u64(a.element_size) }
	if a.needs_unique_shrink() {
		cloned := unsafe { memdup_noscan(last_elem, a.element_size) }
		a.delete_many(new_len, 1)
		return cloned
	}
	a.len = new_len
	// Note: a.cap is not changed here *on purpose*, so that
	// further << ops on that array will be more efficient.
	return unsafe { memdup_noscan(last_elem, a.element_size) }
}

// `clone_static_to_depth_noscan()` returns an independent copy of a given array.
// Unlike `clone_to_depth_noscan()` it has a value receiver and is used internally
// for slice-clone expressions like `a[2..4].clone()` and in -autofree generated code.
fn (a array) clone_static_to_depth_noscan(depth int) array {
	return unsafe { a.clone_to_depth_noscan(depth) }
}

// recursively clone given array - `unsafe` when called directly because depth is not checked
@[unsafe]
fn (a &array) clone_to_depth_noscan(depth int) array {
	mut size := u64(a.cap) * u64(a.element_size)
	if size == 0 {
		size++
	}
	mut data := unsafe { nil }
	if depth == 0 {
		data = alloc_array_data_noscan(size)
	} else {
		data = alloc_array_data(size)
	}
	mut arr := array{
		element_size: a.element_size
		data:         data
		len:          a.len
		cap:          a.cap
		flags:        if depth == 0 { .managed | .noscan_data } else { .managed }
	}
	// Recursively clone-generated elements if array element is array type
	if depth > 0 {
		for i in 0 .. a.len {
			ar := array{}
			unsafe { vmemcpy(&ar, a.get_unsafe(i), int(sizeof(array))) }
			ar_clone := unsafe { ar.clone_to_depth_noscan(depth - 1) }
			unsafe { arr.set_unsafe(i, &ar_clone) }
		}
		return arr
	} else {
		if a.data != 0 {
			unsafe { vmemcpy(&u8(arr.data), a.data, u64(a.cap) * u64(a.element_size)) }
		}
		return arr
	}
}

fn (mut a array) push_noscan(val voidptr) {
	$if !no_bounds_checking {
		if a.len < 0 {
			panic('array.push_noscan: negative len')
		}
	}
	if a.len >= max_int {
		panic('array.push_noscan: len bigger than max_int')
	}
	required := a.len + 1
	if required > a.cap {
		a.ensure_cap_noscan(required)
	} else if a.flags.has(.is_slice) {
		// `required <= a.cap` here, so this is the `needs_unique_append` case
		a.clone_shallow_to_cap_noscan(a.cap)
	}
	unsafe {
		copy_element_to(&u8(a.data) + u64(a.element_size) * u64(a.len), val, a.element_size)
	}
	a.len++
}

// push_many implements the functionality for pushing another array.
// `val` is array.data and user facing usage is `a << [1,2,3]`
@[unsafe]
fn (mut a array) push_many_noscan(val voidptr, size int) {
	if size == 0 || val == unsafe { nil } {
		return
	}
	new_len := i64(a.len) + i64(size)
	if new_len > max_int {
		// string interpolation also uses <<; avoid it, use a fixed string for the panic
		panic('array.push_many_noscan: new len exceeds max_int')
	}
	if a.needs_unique_append(int(new_len)) {
		a.clone_shallow_to_cap_noscan(a.cap)
	}
	if a.data == val && a.data != 0 {
		// handle `arr << arr`
		cloned := a.clone()
		if int(new_len) > a.cap {
			a.ensure_cap_noscan(int(new_len))
		}
		unsafe {
			vmemcpy(a.get_unsafe(a.len), cloned.data, u64(a.element_size) * u64(size))
		}
	} else {
		if int(new_len) > a.cap {
			a.ensure_cap_noscan(int(new_len))
		}
		if a.data != 0 && val != 0 {
			unsafe { vmemcpy(a.get_unsafe(a.len), val, u64(a.element_size) * u64(size)) }
		}
	}
	a.len = int(new_len)
}

// reverse returns a new array with the elements of the original array in reverse order.
fn (a array) reverse_noscan() array {
	if a.len < 2 {
		return a
	}
	mut arr := array{
		element_size: a.element_size
		data:         alloc_array_data_noscan(u64(a.cap) * u64(a.element_size))
		len:          a.len
		cap:          a.cap
		flags:        .managed | .noscan_data
	}
	for i in 0 .. a.len {
		unsafe { arr.set_unsafe(i, a.get_unsafe(a.len - 1 - i)) }
	}
	return arr
}

// grow_cap grows the array's capacity by `amount` elements.
fn (mut a array) grow_cap_noscan(amount int) {
	new_cap := i64(amount) + i64(a.cap)
	if new_cap > max_int {
		panic_n('array.grow_cap: max_int will be exceeded by new cap:', new_cap)
	}
	a.ensure_cap_noscan(int(new_cap))
}

// grow_len ensures that an array has a.len + amount of length
@[unsafe]
fn (mut a array) grow_len_noscan(amount int) {
	new_len := i64(amount) + i64(a.len)
	if new_len > max_int {
		panic_n('array.grow_len: max_int will be exceeded by new len:', new_len)
	}
	a.ensure_cap_noscan(int(new_len))
	a.len = int(new_len)
}

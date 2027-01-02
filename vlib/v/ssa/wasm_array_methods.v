module ssa

// The WASM array helpers. An array buffer has one of two layouts there:
// `array_new` puts its data 16 bytes into an allocation, whose address it stores
// right before the data, while a grown buffer starts at the data. In both of them
// the byte 8 bytes before the data is nonzero once a slice refers to the buffer,
// and the word 4 bytes before the data is only nonzero in the second one, where
// it is the `in_use` word of the allocator.

// register_wasm_array_method_stubs registers the array helpers the transformer
// emits by their C names (`array__insert`, `array_sort_move`), and the body behind
// `array.delete`.
fn (mut b Builder) register_wasm_array_method_stubs() {
	if b.m.target.ptr_size != 4 {
		return
	}
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_array := b.m.type_store.get_ptr(b.array_type)
	if delete_id := b.register_runtime_function('array__delete', b.void_type, [
		ptr_array,
		b.i64_type,
	]) {
		b.generate_wasm_array_delete_body(delete_id)
	}
	if insert_id := b.register_runtime_function('array__insert', b.void_type, [
		ptr_array,
		b.i64_type,
		ptr_i8,
	])
	{
		b.generate_array_insert_body(insert_id)
	}
	if move_id := b.register_runtime_function('array_sort_move', b.void_type, [ptr_i8, b.i64_type,
		ptr_i8, b.i64_type, b.i64_type, b.i64_type])
	{
		b.generate_array_sort_move_body(move_id)
	}
}

// block_wasm_array_base returns the data of the array buffer that the array at
// `arr` is a view of: the data of a slice starts `offset` bytes after it.
fn (mut b Builder) block_wasm_array_base(block BlockID, arr ValueID) ValueID {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	data := b.block_instr1(.load, block, ptr_i8, b.block_struct_field_ptr(block, arr, b.array_type, 0))
	offset := b.block_load_array_int_field(block, arr, 1)
	return b.block_instr2(.sub, block, ptr_i8, data, offset)
}

// block_wasm_array_flag reports whether the array at `arr` has one of `flags`.
fn (mut b Builder) block_wasm_array_flag(block BlockID, arr ValueID, flags string) ValueID {
	value := b.block_instr1(.load, block, b.u32_type, b.block_struct_field_ptr(block, arr,
		b.array_type, 4))
	bits := b.block_instr2(.and_, block, b.u32_type, value, b.m.get_or_add_const(b.u32_type, flags))
	return b.block_instr2(.ne, block, b.i1_type, bits, b.m.get_or_add_const(b.u32_type, '0'))
}

// branch_if_wasm_array_shared jumps to `shared` when other arrays may refer to
// the buffer of the array at `arr`, as builtin's `needs_unique_shrink` decides it,
// and to `unique` otherwise.
fn (mut b Builder) branch_if_wasm_array_shared(func_id int, entry BlockID, arr ValueID, shared BlockID, unique BlockID) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	has_data := b.m.add_block(func_id, 'array_has_data')
	owner := b.m.add_block(func_id, 'array_owner')
	base := b.block_wasm_array_base(entry, arr)
	is_nil := b.block_instr2(.eq, entry, b.i1_type, base, b.m.get_or_add_const(ptr_i8, '0'))
	b.block_instr3(.br, entry, b.void_type, is_nil, ValueID(unique), ValueID(has_data))
	is_slice := b.block_wasm_array_flag(has_data, arr, '64')
	b.block_instr3(.br, has_data, b.void_type, is_slice, ValueID(shared), ValueID(owner))
	mark_ptr := b.block_instr2(.sub, owner, ptr_i8, b.block_wasm_array_base(owner, arr),
		b.m.get_or_add_const(b.i64_type, '8'))
	mark := b.block_instr1(.load, owner, b.i8_type, mark_ptr)
	has_slices := b.block_instr2(.ne, owner, b.i1_type, mark, b.m.get_or_add_const(b.i8_type, '0'))
	b.block_instr3(.br, owner, b.void_type, has_slices, ValueID(shared), ValueID(unique))
}

// generate_wasm_array_free_body builds `array__free(arr)`: it releases the buffer
// of an array that owns one and leaves the array empty, as `array.free` does.
fn (mut b Builder) generate_wasm_array_free_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	entry := b.m.add_block(func_id, 'entry')
	arr := b.func_add_argument(func_id, b.m.type_store.get_ptr(b.array_type), 'arr')
	owner := b.m.add_block(func_id, 'free_owner')
	managed := b.m.add_block(func_id, 'free_managed')
	headed := b.m.add_block(func_id, 'free_headed')
	plain := b.m.add_block(func_id, 'free_plain')
	clear := b.m.add_block(func_id, 'free_clear')
	done := b.m.add_block(func_id, 'free_done')
	// A slice and a `.nofree` array do not own their buffer.
	borrowed := b.block_wasm_array_flag(entry, arr, '72')
	b.block_instr3(.br, entry, b.void_type, borrowed, ValueID(done), ValueID(owner))
	base := b.block_wasm_array_base(owner, arr)
	is_nil := b.block_instr2(.eq, owner, b.i1_type, base, b.m.get_or_add_const(ptr_i8, '0'))
	b.block_instr3(.br, owner, b.void_type, is_nil, ValueID(clear), ValueID(managed))
	managed_base := b.block_wasm_array_base(managed, arr)
	in_use_ptr := b.block_instr2(.sub, managed, ptr_i8, managed_base, b.m.get_or_add_const(b.i64_type, '4'))
	in_use := b.block_instr1(.load, managed, b.i32_type, in_use_ptr)
	no_header := b.block_instr2(.ne, managed, b.i1_type, in_use, b.m.get_or_add_const(b.i32_type, '0'))
	b.block_instr3(.br, managed, b.void_type, no_header, ValueID(plain), ValueID(headed))
	free_ref := b.m.add_value(.func_ref, b.void_type, 'free', b.runtime_fn_id('free'))
	b.block_instr2(.call, plain, b.void_type, free_ref, b.block_wasm_array_base(plain, arr))
	b.block_instr1(.jmp, plain, b.void_type, ValueID(clear))
	allocation_ptr := b.block_instr2(.sub, headed, ptr_i8, b.block_wasm_array_base(headed, arr),
		b.m.get_or_add_const(b.i64_type, '16'))
	allocation := b.block_instr1(.load, headed, ptr_i8, allocation_ptr)
	b.block_instr2(.call, headed, b.void_type, free_ref, allocation)
	b.block_instr1(.jmp, headed, b.void_type, ValueID(clear))
	b.block_instr2(.store, clear, b.void_type, b.m.get_or_add_const(ptr_i8, '0'), b.block_struct_field_ptr(clear,
		arr, b.array_type, 0))
	for field in 1 .. 4 {
		b.block_instr2(.store, clear, b.void_type, b.m.get_or_add_const(b.i64_type, '0'),
			b.block_struct_field_ptr(clear, arr, b.array_type, field))
	}
	b.block_instr1(.jmp, clear, b.void_type, ValueID(done))
	b.block_instr0(.ret, done, b.void_type)
}

// register_wasm_array_growth registers `array__free(arr)`, for the scratch buffer
// of a lowered sort too, and `__ssa_array_grow(arr, cap)`, which moves
// the elements to a buffer with room for `cap` of them. Copies of the array, in
// another struct for example, can still use the old buffer, so it is only released
// when the array is `.noslices`, as in `array.ensure_cap`.
fn (mut b Builder) register_wasm_array_growth() {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_array := b.m.type_store.get_ptr(b.array_type)
	if free_id := b.register_runtime_function('array__free', b.void_type, [ptr_array]) {
		b.generate_wasm_array_free_body(free_id)
	}
	func_id := b.register_runtime_function('__ssa_array_grow', b.void_type, [
		ptr_array,
		b.i64_type,
	]) or {
		return
	}
	entry := b.m.add_block(func_id, 'entry')
	arr := b.func_add_argument(func_id, ptr_array, 'arr')
	cap := b.func_add_argument(func_id, b.i64_type, 'cap')
	check_shared := b.m.add_block(func_id, 'array_grow_check_shared')
	release := b.m.add_block(func_id, 'array_grow_release')
	finish := b.m.add_block(func_id, 'array_grow_finish')
	old_slot := b.block_instr0(.alloca, entry, ptr_array)
	b.block_instr2(.store, entry, b.void_type, b.block_instr1(.load, entry, b.array_type, arr),
		old_slot)
	len := b.block_load_array_int_field(entry, arr, 2)
	elem_size := b.block_load_array_int_field(entry, arr, 5)
	data_ptr := b.block_struct_field_ptr(entry, arr, b.array_type, 0)
	old_data := b.block_instr1(.load, entry, ptr_i8, data_ptr)
	malloc_ref := b.allocation_ref(b.void_type, 'malloc')
	data := b.block_instr2(.call, entry, ptr_i8, malloc_ref, b.block_instr2(.mul, entry, b.i64_type,
		cap, elem_size))
	memcpy_ref := b.m.add_value(.func_ref, b.void_type, 'memcpy', b.runtime_fn_id('memcpy'))
	b.block_instr4(.call, entry, ptr_i8, memcpy_ref, data, old_data, b.block_instr2(.mul, entry,
		b.i64_type, len, elem_size))
	unaliased := b.block_wasm_array_flag(entry, old_slot, '1')
	b.block_instr3(.br, entry, b.void_type, unaliased, ValueID(check_shared), ValueID(finish))
	b.branch_if_wasm_array_shared(func_id, check_shared, old_slot, finish, release)
	free_ref := b.m.add_value(.func_ref, b.void_type, 'array__free', b.runtime_fn_id('array__free'))
	b.block_instr2(.call, release, b.void_type, free_ref, old_slot)
	b.block_instr1(.jmp, release, b.void_type, ValueID(finish))
	b.block_instr2(.store, finish, b.void_type, data, b.block_struct_field_ptr(finish, arr,
		b.array_type, 0))
	b.block_instr2(.store, finish, b.void_type, b.m.get_or_add_const(b.i64_type, '0'),
		b.block_struct_field_ptr(finish, arr, b.array_type, 1))
	b.block_instr2(.store, finish, b.void_type, cap, b.block_struct_field_ptr(finish, arr,
		b.array_type, 3))
	flags_ptr := b.block_struct_field_ptr(finish, arr, b.array_type, 4)
	flags := b.block_instr1(.load, finish, b.u32_type, flags_ptr)
	// Without `.is_slice`, and with `.managed`, as the buffer can have slices.
	owned := b.block_instr2(.and_, finish, b.u32_type, flags, b.m.get_or_add_const(b.u32_type,
		'4294967231'))
	managed := b.block_instr2(.or_, finish, b.u32_type, owned, b.m.get_or_add_const(b.u32_type, '16'))
	b.block_instr2(.store, finish, b.void_type, managed, flags_ptr)
	b.block_instr0(.ret, finish, b.void_type)
}

// generate_wasm_array_delete_body builds `array__delete(arr, i)`. Like
// `array.delete` it clears the slot it vacates in a buffer that only `arr` uses,
// and moves the other elements to a new buffer when slices share the old one.
fn (mut b Builder) generate_wasm_array_delete_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_array := b.m.type_store.get_ptr(b.array_type)
	entry := b.m.add_block(func_id, 'entry')
	arr := b.func_add_argument(func_id, ptr_array, 'arr')
	index := b.func_add_argument(func_id, b.i64_type, 'index')
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	len := b.block_load_array_int_field(entry, arr, 2)
	elem_size := b.block_load_array_int_field(entry, arr, 5)
	data := b.block_instr1(.load, entry, ptr_i8, b.block_struct_field_ptr(entry, arr, b.array_type, 0))
	not_negative := b.block_instr2(.ge, entry, b.i1_type, index, zero)
	below_len := b.block_instr2(.lt, entry, b.i1_type, index, len)
	valid := b.block_instr2(.and_, entry, b.i1_type, not_negative, below_len)
	in_range := b.m.add_block(func_id, 'delete_in_range')
	out_of_range := b.m.add_block(func_id, 'delete_out_of_range')
	b.block_instr3(.br, entry, b.void_type, valid, ValueID(in_range), ValueID(out_of_range))
	b.block_wasm_index_panic(out_of_range, 'array.delete: index out of range (i,a.len):', index, len)

	head_size := b.block_instr2(.mul, in_range, b.i64_type, index, elem_size)
	removed := b.block_instr2(.add, in_range, ptr_i8, data, head_size)
	tail := b.block_instr2(.add, in_range, ptr_i8, removed, elem_size)
	new_len := b.block_instr2(.sub, in_range, b.i64_type, len, one)
	tail_len := b.block_instr2(.sub, in_range, b.i64_type, new_len, index)
	tail_size := b.block_instr2(.mul, in_range, b.i64_type, tail_len, elem_size)
	shared := b.m.add_block(func_id, 'delete_shared')
	unique := b.m.add_block(func_id, 'delete_unique')
	b.branch_if_wasm_array_shared(func_id, in_range, arr, shared, unique)

	memmove_ref := b.m.add_value(.func_ref, b.void_type, 'memmove', b.runtime_fn_id('memmove'))
	b.block_instr4(.call, unique, ptr_i8, memmove_ref, removed, tail, tail_size)
	memset_ref := b.m.add_value(.func_ref, b.void_type, 'memset', b.runtime_fn_id('memset'))
	vacated := b.block_instr2(.add, unique, ptr_i8, removed, tail_size)
	b.block_instr4(.call, unique, ptr_i8, memset_ref, vacated, zero, elem_size)
	b.block_instr2(.store, unique, b.void_type, new_len, b.block_struct_field_ptr(unique, arr,
		b.array_type, 2))
	b.block_instr0(.ret, unique, b.void_type)

	new_ref := b.m.add_value(.func_ref, b.array_type, 'array_new', b.runtime_fn_id('array_new'))
	copy := b.block_instr4(.call, shared, b.array_type, new_ref, elem_size, new_len, new_len)
	b.block_instr2(.store, shared, b.void_type, copy, arr)
	copy_data := b.block_instr1(.load, shared, ptr_i8, b.block_struct_field_ptr(shared, arr,
		b.array_type, 0))
	b.block_instr4(.call, shared, ptr_i8, memmove_ref, copy_data, data, head_size)
	copy_tail := b.block_instr2(.add, shared, ptr_i8, copy_data, head_size)
	b.block_instr4(.call, shared, ptr_i8, memmove_ref, copy_tail, tail, tail_size)
	b.block_instr0(.ret, shared, b.void_type)
}

// block_wasm_index_panic ends `block` with the message of builtin's `panic_n2`.
fn (mut b Builder) block_wasm_index_panic(block BlockID, message string, index ValueID, len ValueID) {
	plus_ref := b.m.add_value(.func_ref, b.str_type, 'string__plus', b.runtime_fn_id('string__plus'))
	int_ref := b.m.add_value(.func_ref, b.str_type, 'int_str', b.runtime_fn_id('int_str'))
	mut text := b.m.add_value(.string_literal, b.str_type, message, 0)
	text = b.block_instr3(.call, block, b.str_type, plus_ref, text, b.block_instr2(.call, block,
		b.str_type, int_ref, index))
	text = b.block_instr3(.call, block, b.str_type, plus_ref, text, b.m.add_value(.string_literal,
		b.str_type, ', ', 0))
	text = b.block_instr3(.call, block, b.str_type, plus_ref, text, b.block_instr2(.call, block,
		b.str_type, int_ref, len))
	panic_ref := b.m.add_value(.func_ref, b.void_type, 'panic', b.runtime_fn_id('panic'))
	b.block_instr2(.call, block, b.void_type, panic_ref, text)
	b.block_instr0(.ret, block, b.void_type)
}

// generate_array_insert_body builds `array__insert(arr, i, val)`: grow when the
// capacity is full or the buffer is shared, shift the tail right, store the
// element, bump the length.
fn (mut b Builder) generate_array_insert_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	entry := b.m.add_block(func_id, 'entry')
	arr := b.func_add_argument(func_id, b.m.type_store.get_ptr(b.array_type), 'arr')
	index := b.func_add_argument(func_id, b.i64_type, 'index')
	val := b.func_add_argument(func_id, ptr_i8, 'val')
	len := b.block_load_array_int_field(entry, arr, 2)
	cap := b.block_load_array_int_field(entry, arr, 3)
	elem_size := b.block_load_array_int_field(entry, arr, 5)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	two := b.m.get_or_add_const(b.i64_type, '2')
	not_negative := b.block_instr2(.ge, entry, b.i1_type, index, zero)
	up_to_len := b.block_instr2(.le, entry, b.i1_type, index, len)
	valid := b.block_instr2(.and_, entry, b.i1_type, not_negative, up_to_len)
	in_range := b.m.add_block(func_id, 'insert_in_range')
	out_of_range := b.m.add_block(func_id, 'insert_out_of_range')
	check_shared := b.m.add_block(func_id, 'insert_check_shared')
	grow := b.m.add_block(func_id, 'insert_grow')
	shift := b.m.add_block(func_id, 'insert_shift')
	b.block_instr3(.br, entry, b.void_type, valid, ValueID(in_range), ValueID(out_of_range))
	b.block_wasm_index_panic(out_of_range, 'array.insert: index out of range (i,a.len):', index, len)

	is_full := b.block_instr2(.ge, in_range, b.i1_type, len, cap)
	b.block_instr3(.br, in_range, b.void_type, is_full, ValueID(grow), ValueID(check_shared))
	b.branch_if_wasm_array_shared(func_id, check_shared, arr, grow, shift)
	new_len := b.block_instr2(.add, grow, b.i64_type, len, one)
	new_cap := b.block_instr2(.mul, grow, b.i64_type, new_len, two)
	grow_ref := b.m.add_value(.func_ref, b.void_type, '__ssa_array_grow', b.runtime_fn_id('__ssa_array_grow'))
	b.block_instr3(.call, grow, b.void_type, grow_ref, arr, new_cap)
	b.block_instr1(.jmp, grow, b.void_type, ValueID(shift))

	data := b.block_instr1(.load, shift, ptr_i8, b.block_struct_field_ptr(shift, arr, b.array_type, 0))
	slot := b.block_instr2(.add, shift, ptr_i8, data, b.block_instr2(.mul, shift, b.i64_type, index,
		elem_size))
	after := b.block_instr2(.add, shift, ptr_i8, slot, elem_size)
	tail_len := b.block_instr2(.sub, shift, b.i64_type, len, index)
	memmove_ref := b.m.add_value(.func_ref, b.void_type, 'memmove', b.runtime_fn_id('memmove'))
	b.block_instr4(.call, shift, ptr_i8, memmove_ref, after, slot, b.block_instr2(.mul, shift,
		b.i64_type, tail_len, elem_size))
	memcpy_ref := b.m.add_value(.func_ref, b.void_type, 'memcpy', b.runtime_fn_id('memcpy'))
	b.block_instr4(.call, shift, ptr_i8, memcpy_ref, slot, val, elem_size)
	b.block_instr2(.store, shift, b.void_type, b.block_instr2(.add, shift, b.i64_type, len, one),
		b.block_struct_field_ptr(shift, arr, b.array_type, 2))
	b.block_instr0(.ret, shift, b.void_type)
}

// generate_array_sort_move_body builds `array_sort_move(dst, di, src, si,
// count, element_size)`: one bulk byte copy between element slots.
fn (mut b Builder) generate_array_sort_move_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	entry := b.m.add_block(func_id, 'entry')
	dst := b.func_add_argument(func_id, ptr_i8, 'dst')
	di := b.func_add_argument(func_id, b.i64_type, 'di')
	src := b.func_add_argument(func_id, ptr_i8, 'src')
	si := b.func_add_argument(func_id, b.i64_type, 'si')
	count := b.func_add_argument(func_id, b.i64_type, 'count')
	es := b.func_add_argument(func_id, b.i64_type, 'element_size')
	dst_off := b.block_instr2(.mul, entry, b.i64_type, di, es)
	dst_p := b.block_instr2(.add, entry, ptr_i8, dst, dst_off)
	src_off := b.block_instr2(.mul, entry, b.i64_type, si, es)
	src_p := b.block_instr2(.add, entry, ptr_i8, src, src_off)
	bytes := b.block_instr2(.mul, entry, b.i64_type, count, es)
	memcpy_ref := b.m.add_value(.func_ref, b.void_type, 'memcpy',
		b.runtime_fn_id('memcpy'))
	b.block_instr4(.call, entry, ptr_i8, memcpy_ref, dst_p, src_p, bytes)
	b.block_instr0(.ret, entry, b.void_type)
}

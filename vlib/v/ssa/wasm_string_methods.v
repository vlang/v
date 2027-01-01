module ssa

import v.flat

// register_wasm_string_method_stubs registers synthesized implementations for
// the builtin `string` methods whose transformed calls are spelled
// `string.<method>`. The wasm build materializes no builtin source bodies, so
// without these registrations every such call falls into the unknown-function
// fallback, which mistakes `string` for an interface and emits a dispatch stub
// returning the return type's default value (empty string, false, none, empty
// array). The bodies mirror the builtin sources; the case conversion stops at
// ASCII because the full tables the builtin uses live in data the wasm runtime
// does not carry, so other bytes pass through unchanged.
fn (mut b Builder) register_wasm_string_method_stubs() {
	if b.m.target.ptr_size != 4 {
		return
	}
	mut p1 := []TypeID{}
	p1 << b.str_type
	mut p2 := []TypeID{}
	p2 << b.str_type
	p2 << b.str_type
	mut p3 := []TypeID{}
	p3 << b.str_type
	p3 << b.str_type
	p3 << b.str_type
	mut p_str_i64 := []TypeID{}
	p_str_i64 << b.str_type
	p_str_i64 << b.i64_type
	mut p_str_i64_x2 := []TypeID{}
	p_str_i64_x2 << b.str_type
	p_str_i64_x2 << b.i64_type
	p_str_i64_x2 << b.i64_type
	if id := b.register_runtime_function('string.to_upper', b.str_type, p1) {
		b.generate_string_case_body(id, 97, 122, -32)
	}
	if id := b.register_runtime_function('string.to_lower', b.str_type, p1) {
		b.generate_string_case_body(id, 65, 90, 32)
	}
	if id := b.register_runtime_function('string.reverse', b.str_type, p1) {
		b.generate_string_reverse_body(id)
	}
	if id := b.register_runtime_function('string.trim_space', b.str_type, p1) {
		b.generate_string_trim_space_body(id)
	}
	if id := b.register_runtime_function('string.contains', b.i1_type, p2) {
		b.generate_string_contains_body(id)
	}
	if id := b.register_runtime_function('string.starts_with', b.i1_type, p2) {
		b.generate_string_starts_ends_body(id, true)
	}
	if id := b.register_runtime_function('string.ends_with', b.i1_type, p2) {
		b.generate_string_starts_ends_body(id, false)
	}
	opt_int := b.option_type_id(flat.source_type_int, false)
	if id := b.register_runtime_function('string.index', opt_int, p2) {
		b.generate_string_search_body(id, opt_int, false)
	}
	if id := b.register_runtime_function('string.last_index', opt_int, p2) {
		b.generate_string_search_body(id, opt_int, true)
	}
	if id := b.register_runtime_function('string.replace', b.str_type, p3) {
		b.generate_string_replace_body(id)
	}
	if id := b.register_runtime_function('string.repeat', b.str_type, p_str_i64) {
		b.generate_string_repeat_body(id)
	}
	if id := b.register_runtime_function('string.substr', b.str_type, p_str_i64_x2) {
		b.generate_string_substr_body(id)
	}
	if id := b.register_runtime_function('string.bytes', b.array_type, p1) {
		b.generate_string_bytes_body(id)
	}
	if id := b.register_runtime_function('string.split', b.array_type, p2) {
		b.generate_string_split_body(id)
	}
	if id := b.register_runtime_function('string.fields', b.array_type, p1) {
		b.generate_string_fields_body(id)
	}
	if id := b.register_runtime_function('string.clone', b.str_type, p1) {
		b.generate_string_clone_body(id)
	}
	// `[]u8.hex`: the ptr-8 body bitcasts the string value holding the digit
	// table straight to a byte pointer, which only holds where a string value
	// is its pointer. The wasm string is a struct, so it needs this body.
	if id := b.register_runtime_function('[]u8.hex', b.str_type, p1) {
		b.generate_array_hex_body(id)
	}
	if id := b.register_runtime_function('Array_u8__hex', b.str_type, p1) {
		b.generate_array_hex_body(id)
	}
}

// generate_string_clone_body builds `string.clone`: one owned copy of the bytes.
fn (mut b Builder) generate_string_clone_body(func_id int) {
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	result := b.emit_make_owned_string(entry, s_data, s_len)
	b.block_instr1(.ret, entry, b.void_type, result)
}

// generate_array_hex_body builds `[]u8.hex`: two lowercase hex digits per
// byte, written into a runtime-allocated NUL-terminated buffer that becomes
// the result string.
fn (mut b Builder) generate_array_hex_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	ptr_array := b.m.type_store.get_ptr(b.array_type)
	entry := b.m.add_block(func_id, 'entry')
	arr := b.func_add_argument(func_id, b.array_type, 'arr')
	arr_slot := b.block_instr0(.alloca, entry, ptr_array)
	b.block_instr2(.store, entry, b.void_type, arr, arr_slot)
	data_slot := b.block_struct_field_ptr(entry, arr_slot, b.array_type, 0)
	data := b.block_instr1(.load, entry, ptr_i8, data_slot)
	len := b.block_load_array_int_field(entry, arr_slot, 2)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	four := b.m.get_or_add_const(b.i64_type, '4')
	fifteen := b.m.get_or_add_const(b.i64_type, '15')
	empty := b.m.add_block(func_id, 'hex_empty')
	allocate := b.m.add_block(func_id, 'hex_allocate')
	is_empty := b.block_instr2(.eq, entry, b.i1_type, len, zero)
	b.block_instr3(.br, entry, b.void_type, is_empty, ValueID(empty), ValueID(allocate))
	empty_string := b.m.add_value(.string_literal, b.str_type, '', 0)
	b.block_instr1(.ret, empty, b.void_type, empty_string)
	output_len := b.block_instr2(.add, allocate, b.i64_type, len, len)
	allocation_len := b.block_instr2(.add, allocate, b.i64_type, output_len, one)
	malloc_ref := b.allocation_ref(b.void_type, 'malloc')
	output := b.block_instr2(.call, allocate, ptr_i8, malloc_ref, allocation_len)
	digits := b.m.add_value(.string_literal, b.str_type, '0123456789abcdef', 0)
	digits_slot := b.block_instr0(.alloca, allocate, ptr_string)
	b.block_instr2(.store, allocate, b.void_type, digits, digits_slot)
	digits_ptr_slot := b.block_struct_field_ptr(allocate, digits_slot, b.str_type, 0)
	digits_ptr := b.block_instr1(.load, allocate, ptr_i8, digits_ptr_slot)
	idx_slot := b.block_instr0(.alloca, allocate, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, allocate, b.void_type, zero, idx_slot)
	condition := b.m.add_block(func_id, 'hex_condition')
	body := b.m.add_block(func_id, 'hex_body')
	done := b.m.add_block(func_id, 'hex_done')
	b.block_instr1(.jmp, allocate, b.void_type, ValueID(condition))
	idx := b.block_instr1(.load, condition, b.i64_type, idx_slot)
	more := b.block_instr2(.lt, condition, b.i1_type, idx, len)
	b.block_instr3(.br, condition, b.void_type, more, ValueID(body), ValueID(done))
	input_ptr := b.block_instr2(.add, body, ptr_i8, data, idx)
	byte := b.block_instr1(.load, body, b.i8_type, input_ptr)
	value := b.block_instr1(.zext, body, b.u64_type, byte)
	high := b.block_instr2(.lshr, body, b.u64_type, value, four)
	low := b.block_instr2(.and_, body, b.u64_type, value, fifteen)
	high_digit_ptr := b.block_instr2(.add, body, ptr_i8, digits_ptr, high)
	low_digit_ptr := b.block_instr2(.add, body, ptr_i8, digits_ptr, low)
	high_digit := b.block_instr1(.load, body, b.i8_type, high_digit_ptr)
	low_digit := b.block_instr1(.load, body, b.i8_type, low_digit_ptr)
	offset := b.block_instr2(.add, body, b.i64_type, idx, idx)
	high_output_ptr := b.block_instr2(.add, body, ptr_i8, output, offset)
	low_output_ptr := b.block_instr2(.add, body, ptr_i8, high_output_ptr, one)
	b.block_instr2(.store, body, b.void_type, high_digit, high_output_ptr)
	b.block_instr2(.store, body, b.void_type, low_digit, low_output_ptr)
	next := b.block_instr2(.add, body, b.i64_type, idx, one)
	b.block_instr2(.store, body, b.void_type, next, idx_slot)
	b.block_instr1(.jmp, body, b.void_type, ValueID(condition))
	terminator := b.block_instr2(.add, done, ptr_i8, output, output_len)
	zero8 := b.m.get_or_add_const(b.i8_type, '0')
	b.block_instr2(.store, done, b.void_type, zero8, terminator)
	result := b.emit_make_string(done, output, output_len, 0)
	b.block_instr1(.ret, done, b.void_type, result)
}

// register_wasm_array_method_stubs registers the array helpers the transformer
// emits by their C names (`array__insert`, `array_sort_move`). Without bodies
// the wasm build panics on the unknown function instead of compiling them.
fn (mut b Builder) register_wasm_array_method_stubs() {
	if b.m.target.ptr_size != 4 {
		return
	}
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_array := b.m.type_store.get_ptr(b.array_type)
	mut p_insert := []TypeID{}
	p_insert << ptr_array
	p_insert << b.i64_type
	p_insert << ptr_i8
	if insert_id := b.register_runtime_function('array__insert', b.void_type, p_insert) {
		b.generate_array_insert_body(insert_id)
	}
	mut p_move := []TypeID{}
	p_move << ptr_i8
	p_move << b.i64_type
	p_move << ptr_i8
	p_move << b.i64_type
	p_move << b.i64_type
	p_move << b.i64_type
	if move_id := b.register_runtime_function('array_sort_move', b.void_type, p_move) {
		b.generate_array_sort_move_body(move_id)
	}
	// The lowered sort frees its scratch buffer through `array__free`; the wasm
	// allocator never frees, so the call is a no-op that must still resolve.
	mut p_free := []TypeID{}
	p_free << ptr_array
	if free_id := b.register_runtime_function('array__free', b.void_type, p_free) {
		entry := b.m.add_block(free_id, 'entry')
		b.block_instr0(.ret, entry, b.void_type)
	}
}

// string_data_len loads a string's byte pointer and zero-extended length
// from its stack slot in `block_id`.
fn (mut b Builder) string_data_len(block_id BlockID, s_slot ValueID) (ValueID, ValueID) {
	data_ptr := b.block_struct_field_ptr(block_id, s_slot, b.str_type, 0)
	data := b.block_instr1(.load, block_id, b.m.type_store.get_ptr(b.i8_type), data_ptr)
	len_ptr := b.block_struct_field_ptr(block_id, s_slot, b.str_type, 1)
	len32 := b.block_load_native_int(block_id, len_ptr)
	len64 := b.block_instr1(.zext, block_id, b.i64_type, len32)
	return data, len64
}

// new_builder_slot allocates a string builder with the given capacity in
// `block_id`, spilling it to a stack slot, and returns that slot.
fn (mut b Builder) new_builder_slot(block_id BlockID, capacity ValueID) ValueID {
	ptr_builder := b.m.type_store.get_ptr(b.array_type)
	new_ref := b.m.add_value(.func_ref, b.array_type, 'strings.new_builder',
		b.runtime_fn_id('strings.new_builder'))
	builder := b.block_instr2(.call, block_id, b.array_type, new_ref, capacity)
	builder_slot := b.block_instr0(.alloca, block_id, ptr_builder)
	b.block_instr2(.store, block_id, b.void_type, builder, builder_slot)
	return builder_slot
}

// builder_write_string appends string `s` to the builder in `slot`.
fn (mut b Builder) builder_write_string(block_id BlockID, slot ValueID, s ValueID) {
	write_ref := b.m.add_value(.func_ref, b.void_type, 'strings.Builder.write_string',
		b.runtime_fn_id('strings.Builder.write_string'))
	b.block_instr3(.call, block_id, b.void_type, write_ref, slot, s)
}

// builder_write_u8 appends one byte to the builder in `slot`.
fn (mut b Builder) builder_write_u8(block_id BlockID, slot ValueID, ch ValueID) {
	write_ref := b.m.add_value(.func_ref, b.void_type, 'strings.Builder.write_u8',
		b.runtime_fn_id('strings.Builder.write_u8'))
	b.block_instr3(.call, block_id, b.void_type, write_ref, slot, ch)
}

// builder_result materializes the builder's contents as an owned string.
fn (mut b Builder) builder_result(block_id BlockID, slot ValueID) ValueID {
	str_ref := b.m.add_value(.func_ref, b.str_type, 'strings.Builder.str',
		b.runtime_fn_id('strings.Builder.str'))
	return b.block_instr2(.call, block_id, b.str_type, str_ref, slot)
}

// panic_block emits a call to the `panic` runtime with `message` followed
// by an empty return, for stub paths that must not continue.
fn (mut b Builder) panic_block(func_id int, name string, message string) BlockID {
	block := b.m.add_block(func_id, name)
	panic_ref := b.m.add_value(.func_ref, b.void_type, 'panic', b.runtime_fn_id('panic'))
	msg := b.m.add_value(.string_literal, b.str_type, message, 0)
	b.block_instr2(.call, block, b.void_type, panic_ref, msg)
	empty := b.m.add_value(.string_literal, b.str_type, '', 0)
	b.block_instr1(.ret, block, b.void_type, empty)
	return block
}

// push_string_piece appends one owned string element, copied from `src`
// for `piece_len` bytes, to the string array in `arr_slot`.
fn (mut b Builder) push_string_piece(block_id BlockID, arr_slot ValueID, src ValueID,
	piece_len ValueID) {
	piece := b.emit_make_owned_string(block_id, src, piece_len)
	piece_slot := b.block_instr0(.alloca, block_id, b.m.type_store.get_ptr(b.str_type))
	b.block_instr2(.store, block_id, b.void_type, piece, piece_slot)
	push_ref := b.m.add_value(.func_ref, b.void_type, 'array_push',
		b.runtime_fn_id('array_push'))
	b.block_instr3(.call, block_id, b.void_type, push_ref, arr_slot, piece_slot)
}

// generate_string_case_body builds the ASCII case conversion used by
// `string.to_upper` and `string.to_lower`: bytes in [`lower`, `upper`] shift by
// `delta`, every other byte passes through unchanged.
fn (mut b Builder) generate_string_case_body(func_id int, lower i64, upper i64, delta i64) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	lo := b.m.get_or_add_const(b.i64_type, '${lower}')
	hi := b.m.get_or_add_const(b.i64_type, '${upper}')
	shift := b.m.get_or_add_const(b.i64_type, '${delta}')
	capacity := b.block_instr2(.add, entry, b.i64_type, s_len, one)
	builder_slot := b.new_builder_slot(entry, capacity)
	i_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, entry, b.void_type, zero, i_slot)
	loop := b.m.add_block(func_id, 'case_loop')
	body := b.m.add_block(func_id, 'case_body')
	done := b.m.add_block(func_id, 'case_done')
	b.block_instr1(.jmp, entry, b.void_type, ValueID(loop))
	i := b.block_instr1(.load, loop, b.i64_type, i_slot)
	more := b.block_instr2(.lt, loop, b.i1_type, i, s_len)
	b.block_instr3(.br, loop, b.void_type, more, ValueID(body), ValueID(done))
	ch_ptr := b.block_instr2(.add, body, ptr_i8, s_data, i)
	ch := b.block_instr1(.load, body, b.i8_type, ch_ptr)
	ch64 := b.block_instr1(.zext, body, b.i64_type, ch)
	ge_lo := b.block_instr2(.ge, body, b.i1_type, ch64, lo)
	le_hi := b.block_instr2(.le, body, b.i1_type, ch64, hi)
	in_range := b.block_instr2(.and_, body, b.i1_type, ge_lo, le_hi)
	shifted := b.block_instr2(.add, body, b.i64_type, ch64, shift)
	adjusted := b.block_instr3(.select, body, b.i64_type, in_range, shifted, ch64)
	out8 := b.block_instr1(.trunc, body, b.i8_type, adjusted)
	b.builder_write_u8(body, builder_slot, out8)
	next := b.block_instr2(.add, body, b.i64_type, i, one)
	b.block_instr2(.store, body, b.void_type, next, i_slot)
	b.block_instr1(.jmp, body, b.void_type, ValueID(loop))
	result := b.builder_result(done, builder_slot)
	b.block_instr1(.ret, done, b.void_type, result)
}

// generate_string_reverse_body builds `string.reverse`.
fn (mut b Builder) generate_string_reverse_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	builder_slot := b.new_builder_slot(entry, s_len)
	last := b.block_instr2(.sub, entry, b.i64_type, s_len, one)
	i_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, entry, b.void_type, last, i_slot)
	loop := b.m.add_block(func_id, 'reverse_loop')
	body := b.m.add_block(func_id, 'reverse_body')
	done := b.m.add_block(func_id, 'reverse_done')
	b.block_instr1(.jmp, entry, b.void_type, ValueID(loop))
	i := b.block_instr1(.load, loop, b.i64_type, i_slot)
	valid := b.block_instr2(.ge, loop, b.i1_type, i, zero)
	b.block_instr3(.br, loop, b.void_type, valid, ValueID(body), ValueID(done))
	ch_ptr := b.block_instr2(.add, body, ptr_i8, s_data, i)
	ch := b.block_instr1(.load, body, b.i8_type, ch_ptr)
	b.builder_write_u8(body, builder_slot, ch)
	next := b.block_instr2(.sub, body, b.i64_type, i, one)
	b.block_instr2(.store, body, b.void_type, next, i_slot)
	b.block_instr1(.jmp, body, b.void_type, ValueID(loop))
	result := b.builder_result(done, builder_slot)
	b.block_instr1(.ret, done, b.void_type, result)
}

// block_is_space reports whether `ch` (already widened) is one of the ASCII
// whitespace bytes: 32, or anything in 9..13.
fn (mut b Builder) block_is_space(block_id BlockID, ch ValueID, space ValueID, tab ValueID,
	cr ValueID) ValueID {
	is_space := b.block_instr2(.eq, block_id, b.i1_type, ch, space)
	ge_tab := b.block_instr2(.ge, block_id, b.i1_type, ch, tab)
	le_cr := b.block_instr2(.le, block_id, b.i1_type, ch, cr)
	in_range := b.block_instr2(.and_, block_id, b.i1_type, ge_tab, le_cr)
	return b.block_instr2(.or_, block_id, b.i1_type, is_space, in_range)
}

// generate_string_trim_space_body builds `string.trim_space`, stripping the
// bytes 9..13 and 32 from both ends, then copying the middle out.
fn (mut b Builder) generate_string_trim_space_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	space := b.m.get_or_add_const(b.i64_type, '32')
	tab := b.m.get_or_add_const(b.i64_type, '9')
	cr := b.m.get_or_add_const(b.i64_type, '13')
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	start_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.i64_type))
	end_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, entry, b.void_type, zero, start_slot)
	b.block_instr2(.store, entry, b.void_type, s_len, end_slot)
	lcond := b.m.add_block(func_id, 'trim_left_cond')
	lbody := b.m.add_block(func_id, 'trim_left_body')
	ltrim := b.m.add_block(func_id, 'trim_left_step')
	rcond := b.m.add_block(func_id, 'trim_right_cond')
	rbody := b.m.add_block(func_id, 'trim_right_body')
	rtrim := b.m.add_block(func_id, 'trim_right_step')
	finish := b.m.add_block(func_id, 'trim_done')
	b.block_instr1(.jmp, entry, b.void_type, ValueID(lcond))
	start := b.block_instr1(.load, lcond, b.i64_type, start_slot)
	end := b.block_instr1(.load, lcond, b.i64_type, end_slot)
	some_left := b.block_instr2(.lt, lcond, b.i1_type, start, end)
	b.block_instr3(.br, lcond, b.void_type, some_left, ValueID(lbody), ValueID(rcond))
	ch_ptr := b.block_instr2(.add, lbody, ptr_i8, s_data, start)
	ch := b.block_instr1(.load, lbody, b.i8_type, ch_ptr)
	ch64 := b.block_instr1(.zext, lbody, b.i64_type, ch)
	is_space := b.block_is_space(lbody, ch64, space, tab, cr)
	b.block_instr3(.br, lbody, b.void_type, is_space, ValueID(ltrim), ValueID(rcond))
	next_start := b.block_instr2(.add, ltrim, b.i64_type, start, one)
	b.block_instr2(.store, ltrim, b.void_type, next_start, start_slot)
	b.block_instr1(.jmp, ltrim, b.void_type, ValueID(lcond))
	start2 := b.block_instr1(.load, rcond, b.i64_type, start_slot)
	end2 := b.block_instr1(.load, rcond, b.i64_type, end_slot)
	some_right := b.block_instr2(.gt, rcond, b.i1_type, end2, start2)
	b.block_instr3(.br, rcond, b.void_type, some_right, ValueID(rbody), ValueID(finish))
	end3 := b.block_instr1(.load, rbody, b.i64_type, end_slot)
	last_idx := b.block_instr2(.sub, rbody, b.i64_type, end3, one)
	ch_ptr2 := b.block_instr2(.add, rbody, ptr_i8, s_data, last_idx)
	ch2 := b.block_instr1(.load, rbody, b.i8_type, ch_ptr2)
	ch642 := b.block_instr1(.zext, rbody, b.i64_type, ch2)
	is_space2 := b.block_is_space(rbody, ch642, space, tab, cr)
	b.block_instr3(.br, rbody, b.void_type, is_space2, ValueID(rtrim), ValueID(finish))
	end4 := b.block_instr1(.load, rtrim, b.i64_type, end_slot)
	next_end := b.block_instr2(.sub, rtrim, b.i64_type, end4, one)
	b.block_instr2(.store, rtrim, b.void_type, next_end, end_slot)
	b.block_instr1(.jmp, rtrim, b.void_type, ValueID(rcond))
	final_start := b.block_instr1(.load, finish, b.i64_type, start_slot)
	final_end := b.block_instr1(.load, finish, b.i64_type, end_slot)
	final_len := b.block_instr2(.sub, finish, b.i64_type, final_end, final_start)
	src := b.block_instr2(.add, finish, ptr_i8, s_data, final_start)
	result := b.emit_make_owned_string(finish, src, final_len)
	b.block_instr1(.ret, finish, b.void_type, result)
}

// generate_string_starts_ends_body builds `string.starts_with` (prefix) and
// `string.ends_with` (suffix) as byte comparisons over the needle.
fn (mut b Builder) generate_string_starts_ends_body(func_id int, prefix bool) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	p := b.func_add_argument(func_id, b.str_type, 'p')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	p_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	b.block_instr2(.store, entry, b.void_type, p, p_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	p_data, p_len := b.string_data_len(entry, p_slot)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	false_val := b.m.get_or_add_const(b.i1_type, '0')
	true_val := b.m.get_or_add_const(b.i1_type, '1')
	too_long := b.block_instr2(.gt, entry, b.i1_type, p_len, s_len)
	ret_false := b.m.add_block(func_id, 'starts_false')
	init := b.m.add_block(func_id, 'starts_init')
	b.block_instr3(.br, entry, b.void_type, too_long, ValueID(ret_false), ValueID(init))
	b.block_instr1(.ret, ret_false, b.void_type, false_val)
	mut base := s_data
	if !prefix {
		offset := b.block_instr2(.sub, init, b.i64_type, s_len, p_len)
		base = b.block_instr2(.add, init, ptr_i8, s_data, offset)
	}
	j_slot := b.block_instr0(.alloca, init, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, init, b.void_type, zero, j_slot)
	loop := b.m.add_block(func_id, 'starts_loop')
	body := b.m.add_block(func_id, 'starts_body')
	ret_true := b.m.add_block(func_id, 'starts_true')
	mismatch := b.m.add_block(func_id, 'starts_mismatch')
	next := b.m.add_block(func_id, 'starts_next')
	b.block_instr1(.jmp, init, b.void_type, ValueID(loop))
	j := b.block_instr1(.load, loop, b.i64_type, j_slot)
	more := b.block_instr2(.lt, loop, b.i1_type, j, p_len)
	b.block_instr3(.br, loop, b.void_type, more, ValueID(body), ValueID(ret_true))
	a_ptr := b.block_instr2(.add, body, ptr_i8, base, j)
	b_ptr := b.block_instr2(.add, body, ptr_i8, p_data, j)
	a := b.block_instr1(.load, body, b.i8_type, a_ptr)
	c := b.block_instr1(.load, body, b.i8_type, b_ptr)
	equal := b.block_instr2(.eq, body, b.i1_type, a, c)
	b.block_instr3(.br, body, b.void_type, equal, ValueID(next), ValueID(mismatch))
	b.block_instr1(.ret, mismatch, b.void_type, false_val)
	next_j := b.block_instr2(.add, next, b.i64_type, j, one)
	b.block_instr2(.store, next, b.void_type, next_j, j_slot)
	b.block_instr1(.jmp, next, b.void_type, ValueID(loop))
	b.block_instr1(.ret, ret_true, b.void_type, true_val)
}

// generate_string_contains_body builds `string.contains` as a scan of candidate
// positions, comparing the whole needle at each.
fn (mut b Builder) generate_string_contains_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	sub := b.func_add_argument(func_id, b.str_type, 'sub')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	sub_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	b.block_instr2(.store, entry, b.void_type, sub, sub_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	sub_data, sub_len := b.string_data_len(entry, sub_slot)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	true_val := b.m.get_or_add_const(b.i1_type, '1')
	false_val := b.m.get_or_add_const(b.i1_type, '0')
	ret_true := b.m.add_block(func_id, 'contains_true')
	empty_needle := b.block_instr2(.eq, entry, b.i1_type, sub_len, zero)
	after_empty := b.m.add_block(func_id, 'contains_init')
	b.block_instr3(.br, entry, b.void_type, empty_needle, ValueID(ret_true),
		ValueID(after_empty))
	b.block_instr1(.ret, ret_true, b.void_type, true_val)
	ret_false := b.m.add_block(func_id, 'contains_false')
	too_long := b.block_instr2(.gt, after_empty, b.i1_type, sub_len, s_len)
	init := b.m.add_block(func_id, 'contains_scan')
	b.block_instr3(.br, after_empty, b.void_type, too_long, ValueID(ret_false),
		ValueID(init))
	b.block_instr1(.ret, ret_false, b.void_type, false_val)
	limit := b.block_instr2(.sub, init, b.i64_type, s_len, sub_len)
	i_slot := b.block_instr0(.alloca, init, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, init, b.void_type, zero, i_slot)
	outer := b.m.add_block(func_id, 'contains_outer')
	match_loop := b.m.add_block(func_id, 'contains_match_loop')
	match_next := b.m.add_block(func_id, 'contains_match_next')
	match_body := b.m.add_block(func_id, 'contains_match_body')
	advance := b.m.add_block(func_id, 'contains_advance')
	outer_next := b.m.add_block(func_id, 'contains_next')
	b.block_instr1(.jmp, init, b.void_type, ValueID(outer))
	i := b.block_instr1(.load, outer, b.i64_type, i_slot)
	in_range := b.block_instr2(.le, outer, b.i1_type, i, limit)
	b.block_instr3(.br, outer, b.void_type, in_range, ValueID(match_loop),
		ValueID(ret_false))
	j_slot := b.block_instr0(.alloca, match_loop, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, match_loop, b.void_type, zero, j_slot)
	b.block_instr1(.jmp, match_loop, b.void_type, ValueID(match_next))
	j := b.block_instr1(.load, match_next, b.i64_type, j_slot)
	more := b.block_instr2(.lt, match_next, b.i1_type, j, sub_len)
	b.block_instr3(.br, match_next, b.void_type, more, ValueID(match_body),
		ValueID(ret_true))
	combined := b.block_instr2(.add, match_body, b.i64_type, i, j)
	a_ptr := b.block_instr2(.add, match_body, ptr_i8, s_data, combined)
	b_ptr := b.block_instr2(.add, match_body, ptr_i8, sub_data, j)
	a := b.block_instr1(.load, match_body, b.i8_type, a_ptr)
	c := b.block_instr1(.load, match_body, b.i8_type, b_ptr)
	equal := b.block_instr2(.eq, match_body, b.i1_type, a, c)
	b.block_instr3(.br, match_body, b.void_type, equal, ValueID(advance),
		ValueID(outer_next))
	next_j := b.block_instr2(.add, advance, b.i64_type, j, one)
	b.block_instr2(.store, advance, b.void_type, next_j, j_slot)
	b.block_instr1(.jmp, advance, b.void_type, ValueID(match_next))
	next_i := b.block_instr2(.add, outer_next, b.i64_type, i, one)
	b.block_instr2(.store, outer_next, b.void_type, next_i, i_slot)
	b.block_instr1(.jmp, outer_next, b.void_type, ValueID(outer))
}

// generate_string_search_body builds `string.index` (forward) and
// `string.last_index` (reverse) returning `?int`.
fn (mut b Builder) generate_string_search_body(func_id int, opt_typ TypeID, reverse bool) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	needle := b.func_add_argument(func_id, b.str_type, 'needle')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	n_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	b.block_instr2(.store, entry, b.void_type, needle, n_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	n_data, n_len := b.string_data_len(entry, n_slot)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	empty_needle := b.block_instr2(.eq, entry, b.i1_type, n_len, zero)
	ret_empty := b.m.add_block(func_id, 'index_empty')
	init := b.m.add_block(func_id, 'index_init')
	b.block_instr3(.br, entry, b.void_type, empty_needle, ValueID(ret_empty),
		ValueID(init))
	empty_pos := if reverse { s_len } else { zero }
	empty_val := b.block_option_value(ret_empty, opt_typ, true, empty_pos)
	b.block_instr1(.ret, ret_empty, b.void_type, empty_val)
	ret_none := b.m.add_block(func_id, 'index_none')
	too_long := b.block_instr2(.gt, init, b.i1_type, n_len, s_len)
	scan := b.m.add_block(func_id, 'index_scan')
	b.block_instr3(.br, init, b.void_type, too_long, ValueID(ret_none), ValueID(scan))
	none_val := b.block_option_value(ret_none, opt_typ, false, zero)
	b.block_instr1(.ret, ret_none, b.void_type, none_val)
	mut start := zero
	if reverse {
		start = b.block_instr2(.sub, scan, b.i64_type, s_len, n_len)
	}
	i_slot := b.block_instr0(.alloca, scan, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, scan, b.void_type, start, i_slot)
	outer := b.m.add_block(func_id, 'index_outer')
	match_loop := b.m.add_block(func_id, 'index_match_loop')
	match_next := b.m.add_block(func_id, 'index_match_next')
	match_body := b.m.add_block(func_id, 'index_match_body')
	advance := b.m.add_block(func_id, 'index_advance')
	outer_next := b.m.add_block(func_id, 'index_next')
	ret_some := b.m.add_block(func_id, 'index_found')
	b.block_instr1(.jmp, scan, b.void_type, ValueID(outer))
	i := b.block_instr1(.load, outer, b.i64_type, i_slot)
	mut in_range := i
	if reverse {
		in_range = b.block_instr2(.ge, outer, b.i1_type, i, zero)
	} else {
		upper_bound := b.block_instr2(.sub, outer, b.i64_type, s_len, n_len)
		in_range = b.block_instr2(.le, outer, b.i1_type, i, upper_bound)
	}
	b.block_instr3(.br, outer, b.void_type, in_range, ValueID(match_loop),
		ValueID(ret_none))
	j_slot := b.block_instr0(.alloca, match_loop, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, match_loop, b.void_type, zero, j_slot)
	b.block_instr1(.jmp, match_loop, b.void_type, ValueID(match_next))
	j := b.block_instr1(.load, match_next, b.i64_type, j_slot)
	more := b.block_instr2(.lt, match_next, b.i1_type, j, n_len)
	b.block_instr3(.br, match_next, b.void_type, more, ValueID(match_body),
		ValueID(ret_some))
	combined := b.block_instr2(.add, match_body, b.i64_type, i, j)
	a_ptr := b.block_instr2(.add, match_body, ptr_i8, s_data, combined)
	b_ptr := b.block_instr2(.add, match_body, ptr_i8, n_data, j)
	a := b.block_instr1(.load, match_body, b.i8_type, a_ptr)
	c := b.block_instr1(.load, match_body, b.i8_type, b_ptr)
	equal := b.block_instr2(.eq, match_body, b.i1_type, a, c)
	b.block_instr3(.br, match_body, b.void_type, equal, ValueID(advance),
		ValueID(outer_next))
	next_j := b.block_instr2(.add, advance, b.i64_type, j, one)
	b.block_instr2(.store, advance, b.void_type, next_j, j_slot)
	b.block_instr1(.jmp, advance, b.void_type, ValueID(match_next))
	mut next_i := b.block_instr2(.add, outer_next, b.i64_type, i, one)
	if reverse {
		next_i = b.block_instr2(.sub, outer_next, b.i64_type, i, one)
	}
	b.block_instr2(.store, outer_next, b.void_type, next_i, i_slot)
	b.block_instr1(.jmp, outer_next, b.void_type, ValueID(outer))
	some_val := b.block_option_value(ret_some, opt_typ, true, i)
	b.block_instr1(.ret, ret_some, b.void_type, some_val)
}

// generate_string_replace_body builds `string.replace(rep, with)`: scanning for
// whole occurrences of `rep` and writing either `with` or the plain byte.
fn (mut b Builder) generate_string_replace_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	rep := b.func_add_argument(func_id, b.str_type, 'rep')
	with := b.func_add_argument(func_id, b.str_type, 'with')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	rep_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	b.block_instr2(.store, entry, b.void_type, rep, rep_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	rep_data, rep_len := b.string_data_len(entry, rep_slot)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	empty_rep := b.block_instr2(.eq, entry, b.i1_type, rep_len, zero)
	ret_same := b.m.add_block(func_id, 'replace_same')
	init := b.m.add_block(func_id, 'replace_init')
	b.block_instr3(.br, entry, b.void_type, empty_rep, ValueID(ret_same), ValueID(init))
	same := b.emit_make_owned_string(ret_same, s_data, s_len)
	b.block_instr1(.ret, ret_same, b.void_type, same)
	builder_slot := b.new_builder_slot(init, s_len)
	i_slot := b.block_instr0(.alloca, init, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, init, b.void_type, zero, i_slot)
	loop := b.m.add_block(func_id, 'replace_loop')
	fits_block := b.m.add_block(func_id, 'replace_fits')
	j_loop := b.m.add_block(func_id, 'replace_j_loop')
	j_next := b.m.add_block(func_id, 'replace_j_next')
	j_body := b.m.add_block(func_id, 'replace_j_body')
	j_advance := b.m.add_block(func_id, 'replace_j_advance')
	matched := b.m.add_block(func_id, 'replace_matched')
	copy_char := b.m.add_block(func_id, 'replace_copy_char')
	done := b.m.add_block(func_id, 'replace_done')
	b.block_instr1(.jmp, init, b.void_type, ValueID(loop))
	i := b.block_instr1(.load, loop, b.i64_type, i_slot)
	more := b.block_instr2(.lt, loop, b.i1_type, i, s_len)
	b.block_instr3(.br, loop, b.void_type, more, ValueID(fits_block), ValueID(done))
	end_pos := b.block_instr2(.add, fits_block, b.i64_type, i, rep_len)
	fits := b.block_instr2(.le, fits_block, b.i1_type, end_pos, s_len)
	b.block_instr3(.br, fits_block, b.void_type, fits, ValueID(j_loop),
		ValueID(copy_char))
	j_slot := b.block_instr0(.alloca, j_loop, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, j_loop, b.void_type, zero, j_slot)
	b.block_instr1(.jmp, j_loop, b.void_type, ValueID(j_next))
	j := b.block_instr1(.load, j_next, b.i64_type, j_slot)
	j_more := b.block_instr2(.lt, j_next, b.i1_type, j, rep_len)
	b.block_instr3(.br, j_next, b.void_type, j_more, ValueID(j_body), ValueID(matched))
	combined := b.block_instr2(.add, j_body, b.i64_type, i, j)
	a_ptr := b.block_instr2(.add, j_body, ptr_i8, s_data, combined)
	b_ptr := b.block_instr2(.add, j_body, ptr_i8, rep_data, j)
	a := b.block_instr1(.load, j_body, b.i8_type, a_ptr)
	c := b.block_instr1(.load, j_body, b.i8_type, b_ptr)
	equal := b.block_instr2(.eq, j_body, b.i1_type, a, c)
	b.block_instr3(.br, j_body, b.void_type, equal, ValueID(j_advance),
		ValueID(copy_char))
	next_j := b.block_instr2(.add, j_advance, b.i64_type, j, one)
	b.block_instr2(.store, j_advance, b.void_type, next_j, j_slot)
	b.block_instr1(.jmp, j_advance, b.void_type, ValueID(j_next))
	b.builder_write_string(matched, builder_slot, with)
	skip := b.block_instr2(.add, matched, b.i64_type, i, rep_len)
	b.block_instr2(.store, matched, b.void_type, skip, i_slot)
	b.block_instr1(.jmp, matched, b.void_type, ValueID(loop))
	ch_ptr := b.block_instr2(.add, copy_char, ptr_i8, s_data, i)
	ch := b.block_instr1(.load, copy_char, b.i8_type, ch_ptr)
	b.builder_write_u8(copy_char, builder_slot, ch)
	next_i := b.block_instr2(.add, copy_char, b.i64_type, i, one)
	b.block_instr2(.store, copy_char, b.void_type, next_i, i_slot)
	b.block_instr1(.jmp, copy_char, b.void_type, ValueID(loop))
	result := b.builder_result(done, builder_slot)
	b.block_instr1(.ret, done, b.void_type, result)
}

// generate_string_repeat_body builds `string.repeat(count)`.
fn (mut b Builder) generate_string_repeat_body(func_id int) {
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	count := b.func_add_argument(func_id, b.i64_type, 'count')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	non_positive := b.block_instr2(.le, entry, b.i1_type, count, zero)
	ret_empty := b.m.add_block(func_id, 'repeat_empty')
	init := b.m.add_block(func_id, 'repeat_init')
	b.block_instr3(.br, entry, b.void_type, non_positive, ValueID(ret_empty),
		ValueID(init))
	empty := b.m.add_value(.string_literal, b.str_type, '', 0)
	b.block_instr1(.ret, ret_empty, b.void_type, empty)
	total := b.block_instr2(.mul, init, b.i64_type, s_len, count)
	capacity := b.block_instr2(.add, init, b.i64_type, total, one)
	builder_slot := b.new_builder_slot(init, capacity)
	n_slot := b.block_instr0(.alloca, init, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, init, b.void_type, zero, n_slot)
	loop := b.m.add_block(func_id, 'repeat_loop')
	body := b.m.add_block(func_id, 'repeat_body')
	done := b.m.add_block(func_id, 'repeat_done')
	b.block_instr1(.jmp, init, b.void_type, ValueID(loop))
	n := b.block_instr1(.load, loop, b.i64_type, n_slot)
	more := b.block_instr2(.lt, loop, b.i1_type, n, count)
	b.block_instr3(.br, loop, b.void_type, more, ValueID(body), ValueID(done))
	b.builder_write_string(body, builder_slot, s)
	next_n := b.block_instr2(.add, body, b.i64_type, n, one)
	b.block_instr2(.store, body, b.void_type, next_n, n_slot)
	b.block_instr1(.jmp, body, b.void_type, ValueID(loop))
	result := b.builder_result(done, builder_slot)
	b.block_instr1(.ret, done, b.void_type, result)
}

// generate_string_substr_body builds `string.substr(start, end)` with the same
// bounds contract as the builtin: an out-of-range slice panics.
fn (mut b Builder) generate_string_substr_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	start := b.func_add_argument(func_id, b.i64_type, 'start')
	end := b.func_add_argument(func_id, b.i64_type, 'end')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	start_ok := b.block_instr2(.ge, entry, b.i1_type, start, zero)
	end_ok := b.block_instr2(.le, entry, b.i1_type, end, s_len)
	order_ok := b.block_instr2(.le, entry, b.i1_type, start, end)
	end_pos := b.block_instr2(.ge, entry, b.i1_type, end, zero)
	a1 := b.block_instr2(.and_, entry, b.i1_type, start_ok, end_ok)
	a2 := b.block_instr2(.and_, entry, b.i1_type, order_ok, end_pos)
	valid := b.block_instr2(.and_, entry, b.i1_type, a1, a2)
	bad := b.panic_block(func_id, 'substr_bad', 'string.substr: index out of range')
	init := b.m.add_block(func_id, 'substr_init')
	b.block_instr3(.br, entry, b.void_type, valid, ValueID(init), ValueID(bad))
	piece_len := b.block_instr2(.sub, init, b.i64_type, end, start)
	src := b.block_instr2(.add, init, ptr_i8, s_data, start)
	result := b.emit_make_owned_string(init, src, piece_len)
	b.block_instr1(.ret, init, b.void_type, result)
}

// generate_string_bytes_body builds `string.bytes` as a fresh u8 array copied
// from the string's bytes.
fn (mut b Builder) generate_string_bytes_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	ptr_array := b.m.type_store.get_ptr(b.array_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	len_ptr := b.block_struct_field_ptr(entry, s_slot, b.str_type, 1)
	s_len32 := b.block_load_native_int(entry, len_ptr)
	one := b.m.get_or_add_const(b.i64_type, '1')
	zero := b.m.get_or_add_const(b.i64_type, '0')
	new_ref := b.m.add_value(.func_ref, b.array_type, 'array_new',
		b.runtime_fn_id('array_new'))
	arr := b.block_instr4(.call, entry, b.array_type, new_ref, one, zero, s_len)
	arr_slot := b.block_instr0(.alloca, entry, ptr_array)
	b.block_instr2(.store, entry, b.void_type, arr, arr_slot)
	dst_ptr := b.block_struct_field_ptr(entry, arr_slot, b.array_type, 0)
	dst := b.block_instr1(.load, entry, ptr_i8, dst_ptr)
	memcpy_ref := b.m.add_value(.func_ref, b.void_type, 'memcpy',
		b.runtime_fn_id('memcpy'))
	b.block_instr4(.call, entry, ptr_i8, memcpy_ref, dst, s_data, s_len)
	arr_len_ptr := b.block_struct_field_ptr(entry, arr_slot, b.array_type, 2)
	b.block_instr2(.store, entry, b.void_type, s_len32, arr_len_ptr)
	result := b.block_instr1(.load, entry, b.array_type, arr_slot)
	b.block_instr1(.ret, entry, b.void_type, result)
}

// generate_string_split_body builds `string.split(delim)` for the three
// delimiter widths. An empty delimiter splits per byte (the builtin walks
// runes; the wasm runtime carries no UTF-8 decoder).
fn (mut b Builder) generate_string_split_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	ptr_array := b.m.type_store.get_ptr(b.array_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	delim := b.func_add_argument(func_id, b.str_type, 'delim')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	d_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	b.block_instr2(.store, entry, b.void_type, delim, d_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	d_data, d_len := b.string_data_len(entry, d_slot)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	elem_size := b.m.get_or_add_const(b.i64_type, '${b.m.type_size(b.str_type)}')
	capacity := b.block_instr2(.add, entry, b.i64_type, s_len, one)
	new_ref := b.m.add_value(.func_ref, b.array_type, 'array_new',
		b.runtime_fn_id('array_new'))
	arr := b.block_instr4(.call, entry, b.array_type, new_ref, elem_size, zero, capacity)
	arr_slot := b.block_instr0(.alloca, entry, ptr_array)
	b.block_instr2(.store, entry, b.void_type, arr, arr_slot)
	done := b.m.add_block(func_id, 'split_done')
	// The delimiter width picks the branch: 0 (per byte), 1 (single byte
	// needle), or more (multi byte needle).
	del0_init := b.m.add_block(func_id, 'split_del0_init')
	del0_loop := b.m.add_block(func_id, 'split_del0_loop')
	del0_body := b.m.add_block(func_id, 'split_del0_body')
	del1_head := b.m.add_block(func_id, 'split_del1_head')
	del1_init := b.m.add_block(func_id, 'split_del1_init')
	del1_cmp := b.m.add_block(func_id, 'split_del1_cmp')
	del1_found := b.m.add_block(func_id, 'split_del1_found')
	del1_next := b.m.add_block(func_id, 'split_del1_next')
	del1_step := b.m.add_block(func_id, 'split_del1_step')
	del1_tail := b.m.add_block(func_id, 'split_del1_tail')
	deln_head := b.m.add_block(func_id, 'split_delN_head')
	deln_loop := b.m.add_block(func_id, 'split_delN_loop')
	deln_cmp := b.m.add_block(func_id, 'split_delN_cmp')
	deln_j := b.m.add_block(func_id, 'split_delN_j')
	deln_jb := b.m.add_block(func_id, 'split_delN_jb')
	deln_jnext := b.m.add_block(func_id, 'split_delN_jnext')
	deln_matched := b.m.add_block(func_id, 'split_delN_matched')
	deln_step := b.m.add_block(func_id, 'split_delN_step')
	deln_tail := b.m.add_block(func_id, 'split_delN_tail')
	is_empty := b.block_instr2(.eq, entry, b.i1_type, d_len, zero)
	b.block_instr3(.br, entry, b.void_type, is_empty, ValueID(del0_init),
		ValueID(del1_head))
	i0_slot := b.block_instr0(.alloca, del0_init, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, del0_init, b.void_type, zero, i0_slot)
	b.block_instr1(.jmp, del0_init, b.void_type, ValueID(del0_loop))
	i0 := b.block_instr1(.load, del0_loop, b.i64_type, i0_slot)
	more0 := b.block_instr2(.lt, del0_loop, b.i1_type, i0, s_len)
	b.block_instr3(.br, del0_loop, b.void_type, more0, ValueID(del0_body),
		ValueID(done))
	src0 := b.block_instr2(.add, del0_body, ptr_i8, s_data, i0)
	b.push_string_piece(del0_body, arr_slot, src0, one)
	next0 := b.block_instr2(.add, del0_body, b.i64_type, i0, one)
	b.block_instr2(.store, del0_body, b.void_type, next0, i0_slot)
	b.block_instr1(.jmp, del0_body, b.void_type, ValueID(del0_loop))
	db8 := b.block_instr1(.load, del1_head, b.i8_type, d_data)
	db64 := b.block_instr1(.zext, del1_head, b.i64_type, db8)
	is_one := b.block_instr2(.eq, del1_head, b.i1_type, d_len, one)
	b.block_instr3(.br, del1_head, b.void_type, is_one, ValueID(del1_init),
		ValueID(deln_head))
	start1_slot := b.block_instr0(.alloca, del1_init, b.m.type_store.get_ptr(b.i64_type))
	i1_slot := b.block_instr0(.alloca, del1_init, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, del1_init, b.void_type, zero, start1_slot)
	b.block_instr2(.store, del1_init, b.void_type, zero, i1_slot)
	b.block_instr1(.jmp, del1_init, b.void_type, ValueID(del1_cmp))
	i1 := b.block_instr1(.load, del1_cmp, b.i64_type, i1_slot)
	more1 := b.block_instr2(.lt, del1_cmp, b.i1_type, i1, s_len)
	b.block_instr3(.br, del1_cmp, b.void_type, more1, ValueID(del1_next),
		ValueID(del1_tail))
	ch_ptr := b.block_instr2(.add, del1_next, ptr_i8, s_data, i1)
	ch := b.block_instr1(.load, del1_next, b.i8_type, ch_ptr)
	ch64 := b.block_instr1(.zext, del1_next, b.i64_type, ch)
	is_hit := b.block_instr2(.eq, del1_next, b.i1_type, ch64, db64)
	b.block_instr3(.br, del1_next, b.void_type, is_hit, ValueID(del1_found),
		ValueID(del1_step))
	start1 := b.block_instr1(.load, del1_found, b.i64_type, start1_slot)
	piece_len1 := b.block_instr2(.sub, del1_found, b.i64_type, i1, start1)
	src1 := b.block_instr2(.add, del1_found, ptr_i8, s_data, start1)
	b.push_string_piece(del1_found, arr_slot, src1, piece_len1)
	next_start1 := b.block_instr2(.add, del1_found, b.i64_type, i1, one)
	b.block_instr2(.store, del1_found, b.void_type, next_start1, start1_slot)
	b.block_instr1(.jmp, del1_found, b.void_type, ValueID(del1_step))
	next_i1 := b.block_instr2(.add, del1_step, b.i64_type, i1, one)
	b.block_instr2(.store, del1_step, b.void_type, next_i1, i1_slot)
	b.block_instr1(.jmp, del1_step, b.void_type, ValueID(del1_cmp))
	start1_t := b.block_instr1(.load, del1_tail, b.i64_type, start1_slot)
	piece_len1t := b.block_instr2(.sub, del1_tail, b.i64_type, s_len, start1_t)
	src1t := b.block_instr2(.add, del1_tail, ptr_i8, s_data, start1_t)
	b.push_string_piece(del1_tail, arr_slot, src1t, piece_len1t)
	b.block_instr1(.jmp, del1_tail, b.void_type, ValueID(done))
	start_n_slot := b.block_instr0(.alloca, deln_head, b.m.type_store.get_ptr(b.i64_type))
	idx_n_slot := b.block_instr0(.alloca, deln_head, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, deln_head, b.void_type, zero, start_n_slot)
	b.block_instr2(.store, deln_head, b.void_type, zero, idx_n_slot)
	b.block_instr1(.jmp, deln_head, b.void_type, ValueID(deln_loop))
	idx_n := b.block_instr1(.load, deln_loop, b.i64_type, idx_n_slot)
	end_n := b.block_instr2(.add, deln_loop, b.i64_type, idx_n, d_len)
	fits_n := b.block_instr2(.le, deln_loop, b.i1_type, end_n, s_len)
	b.block_instr3(.br, deln_loop, b.void_type, fits_n, ValueID(deln_cmp),
		ValueID(deln_tail))
	j_n_slot := b.block_instr0(.alloca, deln_cmp, b.m.type_store.get_ptr(b.i64_type))
	b.block_instr2(.store, deln_cmp, b.void_type, zero, j_n_slot)
	b.block_instr1(.jmp, deln_cmp, b.void_type, ValueID(deln_j))
	j_n := b.block_instr1(.load, deln_j, b.i64_type, j_n_slot)
	more_n := b.block_instr2(.lt, deln_j, b.i1_type, j_n, d_len)
	b.block_instr3(.br, deln_j, b.void_type, more_n, ValueID(deln_jb),
		ValueID(deln_matched))
	combined_n := b.block_instr2(.add, deln_jb, b.i64_type, idx_n, j_n)
	a_n_ptr := b.block_instr2(.add, deln_jb, ptr_i8, s_data, combined_n)
	b_n_ptr := b.block_instr2(.add, deln_jb, ptr_i8, d_data, j_n)
	a_n := b.block_instr1(.load, deln_jb, b.i8_type, a_n_ptr)
	c_n := b.block_instr1(.load, deln_jb, b.i8_type, b_n_ptr)
	equal_n := b.block_instr2(.eq, deln_jb, b.i1_type, a_n, c_n)
	b.block_instr3(.br, deln_jb, b.void_type, equal_n, ValueID(deln_jnext),
		ValueID(deln_step))
	next_j_n := b.block_instr2(.add, deln_jnext, b.i64_type, j_n, one)
	b.block_instr2(.store, deln_jnext, b.void_type, next_j_n, j_n_slot)
	b.block_instr1(.jmp, deln_jnext, b.void_type, ValueID(deln_j))
	start_n := b.block_instr1(.load, deln_matched, b.i64_type, start_n_slot)
	piece_len_n := b.block_instr2(.sub, deln_matched, b.i64_type, idx_n, start_n)
	src_n := b.block_instr2(.add, deln_matched, ptr_i8, s_data, start_n)
	b.push_string_piece(deln_matched, arr_slot, src_n, piece_len_n)
	next_idx_n := b.block_instr2(.add, deln_matched, b.i64_type, idx_n, d_len)
	b.block_instr2(.store, deln_matched, b.void_type, next_idx_n, idx_n_slot)
	b.block_instr2(.store, deln_matched, b.void_type, next_idx_n, start_n_slot)
	b.block_instr1(.jmp, deln_matched, b.void_type, ValueID(deln_loop))
	step_idx_n := b.block_instr2(.add, deln_step, b.i64_type, idx_n, one)
	b.block_instr2(.store, deln_step, b.void_type, step_idx_n, idx_n_slot)
	b.block_instr1(.jmp, deln_step, b.void_type, ValueID(deln_loop))
	start_n_t := b.block_instr1(.load, deln_tail, b.i64_type, start_n_slot)
	piece_len_nt := b.block_instr2(.sub, deln_tail, b.i64_type, s_len, start_n_t)
	src_nt := b.block_instr2(.add, deln_tail, ptr_i8, s_data, start_n_t)
	b.push_string_piece(deln_tail, arr_slot, src_nt, piece_len_nt)
	b.block_instr1(.jmp, deln_tail, b.void_type, ValueID(done))
	result := b.block_instr1(.load, done, b.array_type, arr_slot)
	b.block_instr1(.ret, done, b.void_type, result)
}

// generate_string_fields_body builds `string.fields`, splitting on runs of the
// bytes 32, 9 and 10 like the builtin.
fn (mut b Builder) generate_string_fields_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_string := b.m.type_store.get_ptr(b.str_type)
	ptr_array := b.m.type_store.get_ptr(b.array_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	s_slot := b.block_instr0(.alloca, entry, ptr_string)
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	s_data, s_len := b.string_data_len(entry, s_slot)
	space := b.m.get_or_add_const(b.i64_type, '32')
	tab := b.m.get_or_add_const(b.i64_type, '9')
	newline := b.m.get_or_add_const(b.i64_type, '10')
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	false_val := b.m.get_or_add_const(b.i1_type, '0')
	true_val := b.m.get_or_add_const(b.i1_type, '1')
	elem_size := b.m.get_or_add_const(b.i64_type, '${b.m.type_size(b.str_type)}')
	capacity := b.block_instr2(.add, entry, b.i64_type, s_len, one)
	new_ref := b.m.add_value(.func_ref, b.array_type, 'array_new',
		b.runtime_fn_id('array_new'))
	arr := b.block_instr4(.call, entry, b.array_type, new_ref, elem_size, zero, capacity)
	arr_slot := b.block_instr0(.alloca, entry, ptr_array)
	b.block_instr2(.store, entry, b.void_type, arr, arr_slot)
	i_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.i64_type))
	wstart_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.i64_type))
	wlen_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.i64_type))
	in_word_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.i1_type))
	b.block_instr2(.store, entry, b.void_type, zero, i_slot)
	b.block_instr2(.store, entry, b.void_type, zero, wstart_slot)
	b.block_instr2(.store, entry, b.void_type, zero, wlen_slot)
	b.block_instr2(.store, entry, b.void_type, false_val, in_word_slot)
	loop := b.m.add_block(func_id, 'fields_loop')
	body := b.m.add_block(func_id, 'fields_body')
	space_path := b.m.add_block(func_id, 'fields_space')
	space_push := b.m.add_block(func_id, 'fields_space_push')
	char_path := b.m.add_block(func_id, 'fields_char')
	set_word := b.m.add_block(func_id, 'fields_set_word')
	next_i := b.m.add_block(func_id, 'fields_next')
	tail := b.m.add_block(func_id, 'fields_tail')
	tail_push := b.m.add_block(func_id, 'fields_tail_push')
	done := b.m.add_block(func_id, 'fields_done')
	b.block_instr1(.jmp, entry, b.void_type, ValueID(loop))
	i := b.block_instr1(.load, loop, b.i64_type, i_slot)
	more := b.block_instr2(.lt, loop, b.i1_type, i, s_len)
	b.block_instr3(.br, loop, b.void_type, more, ValueID(body), ValueID(tail))
	ch_ptr := b.block_instr2(.add, body, ptr_i8, s_data, i)
	ch := b.block_instr1(.load, body, b.i8_type, ch_ptr)
	ch64 := b.block_instr1(.zext, body, b.i64_type, ch)
	is_space := b.block_is_space(body, ch64, space, tab, newline)
	b.block_instr3(.br, body, b.void_type, is_space, ValueID(space_path),
		ValueID(char_path))
	in_word := b.block_instr1(.load, space_path, b.i1_type, in_word_slot)
	b.block_instr3(.br, space_path, b.void_type, in_word, ValueID(space_push),
		ValueID(next_i))
	wstart := b.block_instr1(.load, space_push, b.i64_type, wstart_slot)
	wlen := b.block_instr1(.load, space_push, b.i64_type, wlen_slot)
	src := b.block_instr2(.add, space_push, ptr_i8, s_data, wstart)
	b.push_string_piece(space_push, arr_slot, src, wlen)
	b.block_instr2(.store, space_push, b.void_type, false_val, in_word_slot)
	b.block_instr2(.store, space_push, b.void_type, zero, wlen_slot)
	b.block_instr1(.jmp, space_push, b.void_type, ValueID(next_i))
	old_wlen := b.block_instr1(.load, char_path, b.i64_type, wlen_slot)
	new_wlen := b.block_instr2(.add, char_path, b.i64_type, old_wlen, one)
	b.block_instr2(.store, char_path, b.void_type, new_wlen, wlen_slot)
	in_word2 := b.block_instr1(.load, char_path, b.i1_type, in_word_slot)
	b.block_instr3(.br, char_path, b.void_type, in_word2, ValueID(next_i),
		ValueID(set_word))
	b.block_instr2(.store, set_word, b.void_type, i, wstart_slot)
	b.block_instr2(.store, set_word, b.void_type, true_val, in_word_slot)
	b.block_instr1(.jmp, set_word, b.void_type, ValueID(next_i))
	next_i_val := b.block_instr2(.add, next_i, b.i64_type, i, one)
	b.block_instr2(.store, next_i, b.void_type, next_i_val, i_slot)
	b.block_instr1(.jmp, next_i, b.void_type, ValueID(loop))
	in_word3 := b.block_instr1(.load, tail, b.i1_type, in_word_slot)
	b.block_instr3(.br, tail, b.void_type, in_word3, ValueID(tail_push), ValueID(done))
	wstart2 := b.block_instr1(.load, tail_push, b.i64_type, wstart_slot)
	wlen2 := b.block_instr1(.load, tail_push, b.i64_type, wlen_slot)
	src2 := b.block_instr2(.add, tail_push, ptr_i8, s_data, wstart2)
	b.push_string_piece(tail_push, arr_slot, src2, wlen2)
	b.block_instr1(.jmp, tail_push, b.void_type, ValueID(done))
	result := b.block_instr1(.load, done, b.array_type, arr_slot)
	b.block_instr1(.ret, done, b.void_type, result)
}

// generate_array_insert_body builds `array__insert(arr, i, val)`: grow when the
// capacity is full, shift the tail right, store the element, bump the length.
fn (mut b Builder) generate_array_insert_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	entry := b.m.add_block(func_id, 'entry')
	arr_ptr := b.func_add_argument(func_id, b.m.type_store.get_ptr(b.array_type), 'arr')
	index := b.func_add_argument(func_id, b.i64_type, 'index')
	val := b.func_add_argument(func_id, ptr_i8, 'val')
	len := b.block_load_array_int_field(entry, arr_ptr, 2)
	cap := b.block_load_array_int_field(entry, arr_ptr, 3)
	es := b.block_load_array_int_field(entry, arr_ptr, 5)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	two := b.m.get_or_add_const(b.i64_type, '2')
	ge_zero := b.block_instr2(.ge, entry, b.i1_type, index, zero)
	le_len := b.block_instr2(.le, entry, b.i1_type, index, len)
	valid := b.block_instr2(.and_, entry, b.i1_type, ge_zero, le_len)
	bad := b.panic_block(func_id, 'insert_bad', 'array.insert: index out of range')
	grow_check := b.m.add_block(func_id, 'insert_grow_check')
	b.block_instr3(.br, entry, b.void_type, valid, ValueID(grow_check), ValueID(bad))
	need := b.block_instr2(.add, grow_check, b.i64_type, len, one)
	need_grow := b.block_instr2(.gt, grow_check, b.i1_type, need, cap)
	grow := b.m.add_block(func_id, 'insert_grow')
	shift := b.m.add_block(func_id, 'insert_shift')
	b.block_instr3(.br, grow_check, b.void_type, need_grow, ValueID(grow), ValueID(shift))
	data2 := b.block_instr1(.load, grow, ptr_i8, b.block_struct_field_ptr(grow, arr_ptr,
		b.array_type, 0))
	doubled := b.block_instr2(.mul, grow, b.i64_type, need, two)
	new_cap := b.block_instr2(.add, grow, b.i64_type, doubled, two)
	byte_cap := b.block_instr2(.mul, grow, b.i64_type, new_cap, es)
	realloc_ref := b.m.add_value(.func_ref, b.void_type, 'realloc',
		b.runtime_fn_id('realloc'))
	new_data := b.block_instr3(.call, grow, ptr_i8, realloc_ref, data2, byte_cap)
	data_fptr := b.block_struct_field_ptr(grow, arr_ptr, b.array_type, 0)
	b.block_instr2(.store, grow, b.void_type, new_data, data_fptr)
	cap_fptr := b.block_struct_field_ptr(grow, arr_ptr, b.array_type, 3)
	b.block_instr2(.store, grow, b.void_type, new_cap, cap_fptr)
	b.block_instr1(.jmp, grow, b.void_type, ValueID(shift))
	data3 := b.block_instr1(.load, shift, ptr_i8, b.block_struct_field_ptr(shift, arr_ptr,
		b.array_type, 0))
	after := b.block_instr2(.add, shift, b.i64_type, index, one)
	dst_off := b.block_instr2(.mul, shift, b.i64_type, after, es)
	dst := b.block_instr2(.add, shift, ptr_i8, data3, dst_off)
	src_off := b.block_instr2(.mul, shift, b.i64_type, index, es)
	src := b.block_instr2(.add, shift, ptr_i8, data3, src_off)
	tail_count := b.block_instr2(.sub, shift, b.i64_type, len, index)
	tail_bytes := b.block_instr2(.mul, shift, b.i64_type, tail_count, es)
	memmove_ref := b.m.add_value(.func_ref, b.void_type, 'memmove',
		b.runtime_fn_id('memmove'))
	b.block_instr4(.call, shift, ptr_i8, memmove_ref, dst, src, tail_bytes)
	val_off := b.block_instr2(.mul, shift, b.i64_type, index, es)
	val_dst := b.block_instr2(.add, shift, ptr_i8, data3, val_off)
	memcpy_ref := b.m.add_value(.func_ref, b.void_type, 'memcpy',
		b.runtime_fn_id('memcpy'))
	b.block_instr4(.call, shift, ptr_i8, memcpy_ref, val_dst, val, es)
	len_fptr := b.block_struct_field_ptr(shift, arr_ptr, b.array_type, 2)
	b.block_instr2(.store, shift, b.void_type, need, len_fptr)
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

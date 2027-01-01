module ssa

// register_wasm_number_method_stubs registers bodies for the builtin number
// methods: `f64.str`, `f32.str`, `string.f64`, `string.f32` and `string.bool`.
// Targets that do not compile the builtin module see these calls under their
// source spellings, and these bodies implement them with integer arithmetic
// alone. Formatting produces the shortest decimal that reads back as the same
// value, and parsing reads decimal digits into an integer mantissa that is
// scaled by exact powers of ten.
fn (mut b Builder) register_wasm_number_method_stubs() {
	if b.m.target.ptr_size != 4 {
		return
	}
	p1_str := [b.str_type]
	if bool_id := b.register_runtime_function('string.bool', b.i1_type, p1_str) {
		b.generate_string_bool_body(bool_id)
	}
	if parse_id := b.register_runtime_function('string.f64', b.f64_type, p1_str) {
		b.generate_string_float_parse_body(parse_id, b.f64_type)
	}
	if parse32_id := b.register_runtime_function('string.f32', b.f32_type, p1_str) {
		b.generate_string_float_parse_body(parse32_id, b.f32_type)
	}
	if str_id := b.register_runtime_function('f64.str', b.str_type, [b.f64_type]) {
		b.generate_float_str_body(str_id, b.f64_type, 17)
	}
	if str32_id := b.register_runtime_function('f32.str', b.str_type, [b.f32_type]) {
		b.generate_float_str_body(str32_id, b.f32_type, 9)
	}
	for name in ['strconv__f64_to_str_l', 'f64_to_str_l', 'ftoa_64'] {
		if id := b.register_runtime_function(name, b.str_type, [b.f64_type]) {
			b.generate_float_str_body(id, b.f64_type, 17)
		}
	}
	for name in ['strconv__f32_to_str_l', 'f32_to_str_l', 'ftoa_32'] {
		if id := b.register_runtime_function(name, b.str_type, [b.f32_type]) {
			b.generate_float_str_body(id, b.f32_type, 9)
		}
	}
}

// generate_string_bool_body builds `string.bool`: the result is true for
// the words `true` and `t`, compared one byte at a time.
fn (mut b Builder) generate_string_bool_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	s_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.str_type))
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	data, len64 := b.string_data_len(entry, s_slot)
	four := b.m.get_or_add_const(b.i64_type, '4')
	len_is_four := b.block_instr2(.eq, entry, b.i1_type, len64, four)
	c0 := b.block_instr1(.load, entry, b.i8_type, data)
	c1_ptr := b.block_instr2(.add, entry, ptr_i8, data, b.m.get_or_add_const(b.i64_type, '1'))
	c1 := b.block_instr1(.load, entry, b.i8_type, c1_ptr)
	c2_ptr := b.block_instr2(.add, entry, ptr_i8, data, b.m.get_or_add_const(b.i64_type, '2'))
	c2 := b.block_instr1(.load, entry, b.i8_type, c2_ptr)
	c3_ptr := b.block_instr2(.add, entry, ptr_i8, data, b.m.get_or_add_const(b.i64_type, '3'))
	c3 := b.block_instr1(.load, entry, b.i8_type, c3_ptr)
	bchar_t := b.m.get_or_add_const(b.i8_type, '116')
	bchar_r := b.m.get_or_add_const(b.i8_type, '114')
	bchar_u := b.m.get_or_add_const(b.i8_type, '117')
	bchar_e := b.m.get_or_add_const(b.i8_type, '101')
	m0 := b.block_instr2(.eq, entry, b.i1_type, c0, bchar_t)
	m1 := b.block_instr2(.eq, entry, b.i1_type, c1, bchar_r)
	m2 := b.block_instr2(.eq, entry, b.i1_type, c2, bchar_u)
	m3 := b.block_instr2(.eq, entry, b.i1_type, c3, bchar_e)
	m01 := b.block_instr2(.and_, entry, b.i1_type, m0, m1)
	m23 := b.block_instr2(.and_, entry, b.i1_type, m2, m3)
	is_true_word := b.block_instr2(.and_, entry, b.i1_type, m01, m23)
	is_true := b.block_instr2(.and_, entry, b.i1_type, len_is_four, is_true_word)
	one := b.m.get_or_add_const(b.i64_type, '1')
	len_is_one := b.block_instr2(.eq, entry, b.i1_type, len64, one)
	first := b.block_instr1(.load, entry, b.i8_type, data)
	is_t := b.block_instr2(.eq, entry, b.i1_type, first, bchar_t)
	is_t_word := b.block_instr2(.and_, entry, b.i1_type, len_is_one, is_t)
	result := b.block_instr2(.or_, entry, b.i1_type, is_true, is_t_word)
	b.block_instr1(.ret, entry, b.void_type, result)
}

// generate_string_float_parse_body builds `string.f64` and `string.f32`:
// an optional sign, the words `inf` and `nan`, decimal digits with a dot, an
// exponent, and underscores inside the digit runs. Trailing characters that
// are not part of the number are ignored, and a string without any digit
// yields zero. The mantissa is read into an integer and then scaled: while
// many decimal places remain the value is multiplied or divided by powers of
// ten an integer holds exactly, in chunks of eighteen places, so common inputs
// convert with a single rounding. Magnitudes outside the range return the
// matching infinity or zero, like the builtin parsing helpers.
//
// Each block reloads its inputs from slots and recomputes its own branch
// conditions: intermediate results travel between blocks only through
// memory, never through value locals.
fn (mut b Builder) generate_string_float_parse_body(func_id int, ret_type TypeID) {
	ptr_i64 := b.m.type_store.get_ptr(b.i64_type)
	ptr_f64 := b.m.type_store.get_ptr(b.f64_type)
	entry := b.m.add_block(func_id, 'entry')
	s := b.func_add_argument(func_id, b.str_type, 's')
	s_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.str_type))
	b.block_instr2(.store, entry, b.void_type, s, s_slot)
	data, len := b.string_data_len(entry, s_slot)
	data_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.m.type_store.get_ptr(b.i8_type)))
	b.block_instr2(.store, entry, b.void_type, data, data_slot)
	len_slot := b.block_instr0(.alloca, entry, ptr_i64)
	b.block_instr2(.store, entry, b.void_type, len, len_slot)
	i_slot := b.block_instr0(.alloca, entry, ptr_i64)
	neg_slot := b.block_instr0(.alloca, entry, ptr_i64)
	m_slot := b.block_instr0(.alloca, entry, ptr_i64)
	any_slot := b.block_instr0(.alloca, entry, ptr_i64)
	frac_slot := b.block_instr0(.alloca, entry, ptr_i64)
	extra_slot := b.block_instr0(.alloca, entry, ptr_i64)
	infrac_slot := b.block_instr0(.alloca, entry, ptr_i64)
	expneg_slot := b.block_instr0(.alloca, entry, ptr_i64)
	expval_slot := b.block_instr0(.alloca, entry, ptr_i64)
	e_slot := b.block_instr0(.alloca, entry, ptr_i64)
	c_slot := b.block_instr0(.alloca, entry, ptr_i64)
	ac_slot := b.block_instr0(.alloca, entry, ptr_i64)
	j_slot := b.block_instr0(.alloca, entry, ptr_i64)
	value_slot := b.block_instr0(.alloca, entry, ptr_f64)
	p_slot := b.block_instr0(.alloca, entry, ptr_f64)
	pi_slot := b.block_instr0(.alloca, entry, ptr_i64)
	zero64 := b.m.get_or_add_const(b.i64_type, '0')
	for slot in [i_slot, neg_slot, m_slot, any_slot, frac_slot, extra_slot, infrac_slot, expneg_slot,
		expval_slot, e_slot, c_slot, ac_slot, j_slot, pi_slot] {
		b.block_instr2(.store, entry, b.void_type, zero64, slot)
	}
	zero_float := b.m.get_or_add_const(b.f64_type, '0.0')
	b.block_instr2(.store, entry, b.void_type, zero_float, value_slot)

	ps_have := b.m.add_block(func_id, 'ps_have')
	ps_read := b.m.add_block(func_id, 'ps_read')
	ps_notplus := b.m.add_block(func_id, 'ps_notplus')
	ps_plus := b.m.add_block(func_id, 'ps_plus')
	ps_minus := b.m.add_block(func_id, 'ps_minus')
	ps_word := b.m.add_block(func_id, 'ps_word')
	ps_w3 := b.m.add_block(func_id, 'ps_w3')
	ps_wnan := b.m.add_block(func_id, 'ps_wnan')
	p_inf_pos := b.m.add_block(func_id, 'p_inf_pos')
	p_inf_neg := b.m.add_block(func_id, 'p_inf_neg')
	p_inf_ret := b.m.add_block(func_id, 'p_inf_ret')
	p_nan := b.m.add_block(func_id, 'p_nan')
	p_digits := b.m.add_block(func_id, 'p_digits')
	p_read := b.m.add_block(func_id, 'p_read')
	p_handle := b.m.add_block(func_id, 'p_handle')
	p_acc := b.m.add_block(func_id, 'p_acc')
	p_isd := b.m.add_block(func_id, 'p_isd')
	p_muladd := b.m.add_block(func_id, 'p_muladd')
	p_frc := b.m.add_block(func_id, 'p_frc')
	p_skip := b.m.add_block(func_id, 'p_skip')
	p_extras := b.m.add_block(func_id, 'p_extras')
	p_next := b.m.add_block(func_id, 'p_next')
	p_dot := b.m.add_block(func_id, 'p_dot')
	p_dotr := b.m.add_block(func_id, 'p_dotr')
	p_dots := b.m.add_block(func_id, 'p_dots')
	p_expck := b.m.add_block(func_id, 'p_expck')
	p_expr := b.m.add_block(func_id, 'p_expr')
	p_econsume := b.m.add_block(func_id, 'p_econsume')
	p_esign := b.m.add_block(func_id, 'p_esign')
	p_esign_have := b.m.add_block(func_id, 'p_esign_have')
	p_esign_read := b.m.add_block(func_id, 'p_esign_read')
	p_eadv := b.m.add_block(func_id, 'p_eadv')
	p_eneg := b.m.add_block(func_id, 'p_eneg')
	p_esign_next := b.m.add_block(func_id, 'p_esign_next')
	p_edigits := b.m.add_block(func_id, 'p_edigits')
	p_eread := b.m.add_block(func_id, 'p_eread')
	p_eacc := b.m.add_block(func_id, 'p_eacc')
	p_eaccv := b.m.add_block(func_id, 'p_eaccv')
	p_ecap := b.m.add_block(func_id, 'p_ecap')
	p_enext := b.m.add_block(func_id, 'p_enext')
	p_finish := b.m.add_block(func_id, 'p_finish')
	p_zero := b.m.add_block(func_id, 'p_zero')
	p_assemble := b.m.add_block(func_id, 'p_assemble')

	b.block_instr1(.jmp, entry, b.void_type, ValueID(ps_have))
	b.parse_more_or_finish(ps_have, i_slot, len_slot, ps_read, p_finish)

	// Optional sign.
	c := b.block_instr1(.load, ps_read, b.i8_type, b.parse_byte_ptr(ps_read,
		data_slot, i_slot))
	char_plus := b.m.get_or_add_const(b.i8_type, '43')
	is_plus := b.block_instr2(.eq, ps_read, b.i1_type, c, char_plus)
	b.block_instr3(.br, ps_read, b.void_type, is_plus, ValueID(ps_plus),
		ValueID(ps_notplus))
	one64 := b.m.get_or_add_const(b.i64_type, '1')
	b.parse_advance(ps_plus, i_slot)
	b.block_instr1(.jmp, ps_plus, b.void_type, ValueID(ps_word))
	char_minus := b.m.get_or_add_const(b.i8_type, '45')
	is_minus := b.block_instr2(.eq, ps_notplus, b.i1_type, c, char_minus)
	b.block_instr3(.br, ps_notplus, b.void_type, is_minus, ValueID(ps_minus),
		ValueID(ps_word))
	b.block_instr2(.store, ps_minus, b.void_type, one64, neg_slot)
	b.parse_advance(ps_minus, i_slot)
	b.block_instr1(.jmp, ps_minus, b.void_type, ValueID(ps_word))

	// The inf and nan words match their first three bytes.
	three := b.m.get_or_add_const(b.i64_type, '3')
	i0 := b.block_instr1(.load, ps_word, b.i64_type, i_slot)
	lenw := b.block_instr1(.load, ps_word, b.i64_type, len_slot)
	remaining := b.block_instr2(.sub, ps_word, b.i64_type, lenw, i0)
	has_word := b.block_instr2(.ge, ps_word, b.i1_type, remaining, three)
	b.block_instr3(.br, ps_word, b.void_type, has_word, ValueID(ps_w3),
		ValueID(p_digits))
	w0 := b.block_instr1(.load, ps_w3, b.i8_type, b.parse_byte_ptr(ps_w3,
		data_slot, i_slot))
	w1_ptr := b.block_instr2(.add, ps_w3, b.m.type_store.get_ptr(b.i8_type),
		b.parse_byte_ptr(ps_w3, data_slot, i_slot), one64)
	w1 := b.block_instr1(.load, ps_w3, b.i8_type, w1_ptr)
	two64w := b.m.get_or_add_const(b.i64_type, '2')
	w2_ptr := b.block_instr2(.add, ps_w3, b.m.type_store.get_ptr(b.i8_type),
		b.parse_byte_ptr(ps_w3, data_slot, i_slot), two64w)
	w2 := b.block_instr1(.load, ps_w3, b.i8_type, w2_ptr)
	char_i := b.m.get_or_add_const(b.i8_type, '105')
	char_n := b.m.get_or_add_const(b.i8_type, '110')
	char_f := b.m.get_or_add_const(b.i8_type, '102')
	is_i := b.block_instr2(.eq, ps_w3, b.i1_type, w0, char_i)
	is_n_w := b.block_instr2(.eq, ps_w3, b.i1_type, w1, char_n)
	is_f := b.block_instr2(.eq, ps_w3, b.i1_type, w2, char_f)
	is_inf_pair := b.block_instr2(.and_, ps_w3, b.i1_type, is_n_w, is_f)
	is_inf_word := b.block_instr2(.and_, ps_w3, b.i1_type, is_i, is_inf_pair)
	b.block_instr3(.br, ps_w3, b.void_type, is_inf_word, ValueID(p_inf_pos),
		ValueID(ps_wnan))
	// The nan check reloads its own bytes.
	nw0 := b.block_instr1(.load, ps_wnan, b.i8_type, b.parse_byte_ptr(ps_wnan,
		data_slot, i_slot))
	nw1_ptr := b.block_instr2(.add, ps_wnan, b.m.type_store.get_ptr(b.i8_type),
		b.parse_byte_ptr(ps_wnan, data_slot, i_slot), one64)
	nw1 := b.block_instr1(.load, ps_wnan, b.i8_type, nw1_ptr)
	nw2_ptr := b.block_instr2(.add, ps_wnan, b.m.type_store.get_ptr(b.i8_type),
		b.parse_byte_ptr(ps_wnan, data_slot, i_slot), two64w)
	nw2 := b.block_instr1(.load, ps_wnan, b.i8_type, nw2_ptr)
	char_a := b.m.get_or_add_const(b.i8_type, '97')
	is_n := b.block_instr2(.eq, ps_wnan, b.i1_type, nw0, char_n)
	is_a := b.block_instr2(.eq, ps_wnan, b.i1_type, nw1, char_a)
	is_nn := b.block_instr2(.eq, ps_wnan, b.i1_type, nw2, char_n)
	is_nan_pair := b.block_instr2(.and_, ps_wnan, b.i1_type, is_a, is_nn)
	is_nan_word := b.block_instr2(.and_, ps_wnan, b.i1_type, is_n, is_nan_pair)
	b.block_instr3(.br, ps_wnan, b.void_type, is_nan_word, ValueID(p_nan),
		ValueID(p_digits))

	inf_bits := b.m.get_or_add_const(b.i64_type, '9218868437227405312')
	inf_value := b.block_instr1(.bitcast, p_inf_pos, b.f64_type, inf_bits)
	negv := b.block_instr1(.load, p_inf_pos, b.i64_type, neg_slot)
	is_neg_inf := b.block_instr2(.ne, p_inf_pos, b.i1_type, negv, zero64)
	b.block_instr3(.br, p_inf_pos, b.void_type, is_neg_inf, ValueID(p_inf_neg),
		ValueID(p_inf_ret))
	b.parse_emit_ret(p_inf_ret, ret_type, inf_value)
	inf_neg_value := b.block_instr2(.sub, p_inf_neg, b.f64_type, zero_float,
		inf_value)
	b.parse_emit_ret(p_inf_neg, ret_type, inf_neg_value)

	nan_bits := b.m.get_or_add_const(b.i64_type, '9221120237041090560')
	nan_value := b.block_instr1(.bitcast, p_nan, b.f64_type, nan_bits)
	b.parse_emit_ret(p_nan, ret_type, nan_value)

	// Digit runs.
	b.block_instr1(.jmp, p_digits, b.void_type, ValueID(p_read))
	b.parse_more_or_finish(p_read, i_slot, len_slot, p_handle, p_dot)
	pc := b.block_instr1(.load, p_handle, b.i8_type, b.parse_byte_ptr(p_handle,
		data_slot, i_slot))
	pc64 := b.block_instr1(.zext, p_handle, b.i64_type, pc)
	low48 := b.m.get_or_add_const(b.i64_type, '48')
	high57 := b.m.get_or_add_const(b.i64_type, '57')
	underscore95 := b.m.get_or_add_const(b.i64_type, '95')
	p_low := b.block_instr2(.ge, p_handle, b.i1_type, pc64, low48)
	p_high := b.block_instr2(.le, p_handle, b.i1_type, pc64, high57)
	is_digit := b.block_instr2(.and_, p_handle, b.i1_type, p_low, p_high)
	is_underscore := b.block_instr2(.eq, p_handle, b.i1_type, pc64, underscore95)
	keep := b.block_instr2(.or_, p_handle, b.i1_type, is_digit, is_underscore)
	b.block_instr3(.br, p_handle, b.void_type, keep, ValueID(p_acc),
		ValueID(p_dot))

	// A digit accumulates; an underscore only advances the scan. The checks
	// reload the byte themselves.
	ac_c := b.block_instr1(.load, p_acc, b.i8_type, b.parse_byte_ptr(p_acc,
		data_slot, i_slot))
	ac_c64 := b.block_instr1(.zext, p_acc, b.i64_type, ac_c)
	ac_low := b.block_instr2(.ge, p_acc, b.i1_type, ac_c64, low48)
	ac_high := b.block_instr2(.le, p_acc, b.i1_type, ac_c64, high57)
	ac_is_digit := b.block_instr2(.and_, p_acc, b.i1_type, ac_low, ac_high)
	b.block_instr3(.br, p_acc, b.void_type, ac_is_digit, ValueID(p_isd),
		ValueID(p_next))

	// A full mantissa skips the digit; integer positions still advance the
	// effective exponent so the magnitude is preserved.
	isd_mantissa := b.block_instr1(.load, p_isd, b.i64_type, m_slot)
	limit := b.m.get_or_add_const(b.i64_type, '1000000000000000000')
	full := b.block_instr2(.ge, p_isd, b.i1_type, isd_mantissa, limit)
	b.block_instr3(.br, p_isd, b.void_type, full, ValueID(p_skip),
		ValueID(p_muladd))
	ten := b.m.get_or_add_const(b.i64_type, '10')
	ascii48 := b.m.get_or_add_const(b.i64_type, '48')
	ma_cur := b.block_instr1(.load, p_muladd, b.i64_type, m_slot)
	ma_scaled := b.block_instr2(.mul, p_muladd, b.i64_type, ma_cur, ten)
	ma_byte := b.block_instr1(.load, p_muladd, b.i8_type, b.parse_byte_ptr(p_muladd, data_slot, i_slot))
	ma_byte64 := b.block_instr1(.zext, p_muladd, b.i64_type, ma_byte)
	ma_digit := b.block_instr2(.sub, p_muladd, b.i64_type, ma_byte64, ascii48)
	updated := b.block_instr2(.add, p_muladd, b.i64_type, ma_scaled, ma_digit)
	b.block_instr2(.store, p_muladd, b.void_type, updated, m_slot)
	b.block_instr2(.store, p_muladd, b.void_type, one64, any_slot)
	infracv := b.block_instr1(.load, p_muladd, b.i64_type, infrac_slot)
	is_frac := b.block_instr2(.ne, p_muladd, b.i1_type, infracv, zero64)
	b.block_instr3(.br, p_muladd, b.void_type, is_frac, ValueID(p_frc),
		ValueID(p_next))
	fracv := b.block_instr1(.load, p_frc, b.i64_type, frac_slot)
	frac_next := b.block_instr2(.add, p_frc, b.i64_type, fracv, one64)
	b.block_instr2(.store, p_frc, b.void_type, frac_next, frac_slot)
	b.block_instr1(.jmp, p_frc, b.void_type, ValueID(p_next))

	// A dropped digit after the dot changes nothing; before it the value
	// grows by a factor of ten.
	infrac_skip := b.block_instr1(.load, p_skip, b.i64_type, infrac_slot)
	is_frac_skip := b.block_instr2(.ne, p_skip, b.i1_type, infrac_skip, zero64)
	b.block_instr3(.br, p_skip, b.void_type, is_frac_skip, ValueID(p_next),
		ValueID(p_extras))
	extrav := b.block_instr1(.load, p_extras, b.i64_type, extra_slot)
	extra_next := b.block_instr2(.add, p_extras, b.i64_type, extrav, one64)
	b.block_instr2(.store, p_extras, b.void_type, extra_next, extra_slot)
	b.block_instr1(.jmp, p_extras, b.void_type, ValueID(p_next))

	b.parse_advance(p_next, i_slot)
	b.block_instr1(.jmp, p_next, b.void_type, ValueID(p_digits))

	// A dot moves collection to the fraction.
	b.parse_more_or_finish(p_dot, i_slot, len_slot, p_dotr, p_finish)
	dotc := b.block_instr1(.load, p_dotr, b.i8_type, b.parse_byte_ptr(p_dotr,
		data_slot, i_slot))
	char_dot := b.m.get_or_add_const(b.i8_type, '46')
	is_dot := b.block_instr2(.eq, p_dotr, b.i1_type, dotc, char_dot)
	b.block_instr3(.br, p_dotr, b.void_type, is_dot, ValueID(p_dots),
		ValueID(p_expck))
	b.parse_advance(p_dots, i_slot)
	b.block_instr2(.store, p_dots, b.void_type, one64, infrac_slot)
	b.block_instr1(.jmp, p_dots, b.void_type, ValueID(p_digits))

	// An exponent marker only counts once a digit was read.
	anyv := b.block_instr1(.load, p_expck, b.i64_type, any_slot)
	has_digits := b.block_instr2(.ne, p_expck, b.i1_type, anyv, zero64)
	b.block_instr3(.br, p_expck, b.void_type, has_digits, ValueID(p_expr),
		ValueID(p_finish))
	b.parse_more_or_finish(p_expr, i_slot, len_slot, p_econsume, p_finish)
	expc := b.block_instr1(.load, p_econsume, b.i8_type, b.parse_byte_ptr(p_econsume, data_slot, i_slot))
	char_e := b.m.get_or_add_const(b.i8_type, '101')
	char_upper_e := b.m.get_or_add_const(b.i8_type, '69')
	is_e := b.block_instr2(.eq, p_econsume, b.i1_type, expc, char_e)
	is_upper_e := b.block_instr2(.eq, p_econsume, b.i1_type, expc, char_upper_e)
	is_either := b.block_instr2(.or_, p_econsume, b.i1_type, is_e, is_upper_e)
	b.block_instr3(.br, p_econsume, b.void_type, is_either, ValueID(p_esign),
		ValueID(p_finish))
	b.parse_advance(p_esign, i_slot)
	b.block_instr1(.jmp, p_esign, b.void_type, ValueID(p_esign_have))
	b.parse_more_or_finish(p_esign_have, i_slot, len_slot, p_esign_read,
		p_edigits)
	esignc := b.block_instr1(.load, p_esign_read, b.i8_type, b.parse_byte_ptr(p_esign_read, data_slot, i_slot))
	is_eplus := b.block_instr2(.eq, p_esign_read, b.i1_type, esignc, char_plus)
	b.block_instr3(.br, p_esign_read, b.void_type, is_eplus, ValueID(p_eadv),
		ValueID(p_eneg))
	b.parse_advance(p_eadv, i_slot)
	b.block_instr1(.jmp, p_eadv, b.void_type, ValueID(p_edigits))
	is_eneg := b.block_instr2(.eq, p_eneg, b.i1_type, esignc, char_minus)
	b.block_instr3(.br, p_eneg, b.void_type, is_eneg, ValueID(p_esign_next),
		ValueID(p_edigits))
	b.block_instr2(.store, p_esign_next, b.void_type, one64, expneg_slot)
	b.parse_advance(p_esign_next, i_slot)
	b.block_instr1(.jmp, p_esign_next, b.void_type, ValueID(p_edigits))

	// Exponent digits accumulate into a clamped value.
	b.block_instr1(.jmp, p_edigits, b.void_type, ValueID(p_eread))
	b.parse_more_or_finish(p_eread, i_slot, len_slot, p_eacc, p_finish)
	e_c := b.block_instr1(.load, p_eacc, b.i8_type, b.parse_byte_ptr(p_eacc,
		data_slot, i_slot))
	e_c64 := b.block_instr1(.zext, p_eacc, b.i64_type, e_c)
	e_low := b.block_instr2(.ge, p_eacc, b.i1_type, e_c64, low48)
	e_high := b.block_instr2(.le, p_eacc, b.i1_type, e_c64, high57)
	e_is_digit := b.block_instr2(.and_, p_eacc, b.i1_type, e_low, e_high)
	b.block_instr3(.br, p_eacc, b.void_type, e_is_digit, ValueID(p_eaccv),
		ValueID(p_finish))
	ev_c := b.block_instr1(.load, p_eaccv, b.i8_type, b.parse_byte_ptr(p_eaccv,
		data_slot, i_slot))
	ev_c64 := b.block_instr1(.zext, p_eaccv, b.i64_type, ev_c)
	ev_digit := b.block_instr2(.sub, p_eaccv, b.i64_type, ev_c64, ascii48)
	e_old := b.block_instr1(.load, p_eaccv, b.i64_type, expval_slot)
	e_scaled := b.block_instr2(.mul, p_eaccv, b.i64_type, e_old, ten)
	e_next := b.block_instr2(.add, p_eaccv, b.i64_type, e_scaled, ev_digit)
	b.block_instr2(.store, p_eaccv, b.void_type, e_next, expval_slot)
	cap := b.m.get_or_add_const(b.i64_type, '100000')
	e_capped := b.block_instr2(.gt, p_eaccv, b.i1_type, e_next, cap)
	b.block_instr3(.br, p_eaccv, b.void_type, e_capped, ValueID(p_ecap),
		ValueID(p_enext))
	b.block_instr2(.store, p_ecap, b.void_type, cap, expval_slot)
	b.block_instr1(.jmp, p_ecap, b.void_type, ValueID(p_enext))
	b.parse_advance(p_enext, i_slot)
	b.block_instr1(.jmp, p_enext, b.void_type, ValueID(p_eread))

	// No digits at all reads as zero.
	any_final := b.block_instr1(.load, p_finish, b.i64_type, any_slot)
	had_digits := b.block_instr2(.ne, p_finish, b.i1_type, any_final, zero64)
	b.block_instr3(.br, p_finish, b.void_type, had_digits, ValueID(p_assemble),
		ValueID(p_zero))
	b.parse_emit_ret(p_zero, ret_type, zero_float)
	b.parse_assemble(func_id, p_assemble, ret_type, m_slot, expneg_slot,
		expval_slot, extra_slot, frac_slot, e_slot, c_slot, ac_slot, j_slot,
		value_slot, p_slot, pi_slot, neg_slot)
}

// parse_more_or_finish branches on more input bytes remaining.
fn (mut b Builder) parse_more_or_finish(block BlockID, i_slot ValueID,
	len_slot ValueID, more_target BlockID, end_target BlockID) {
	i := b.block_instr1(.load, block, b.i64_type, i_slot)
	l := b.block_instr1(.load, block, b.i64_type, len_slot)
	more := b.block_instr2(.lt, block, b.i1_type, i, l)
	b.block_instr3(.br, block, b.void_type, more, ValueID(more_target),
		ValueID(end_target))
}

// parse_byte_ptr reloads the base byte pointer and adds the running index.
fn (mut b Builder) parse_byte_ptr(block BlockID, data_slot ValueID,
	i_slot ValueID) ValueID {
	data := b.block_instr1(.load, block, b.m.type_store.get_ptr(b.i8_type),
		data_slot)
	i := b.block_instr1(.load, block, b.i64_type, i_slot)
	return b.block_instr2(.add, block, b.m.type_store.get_ptr(b.i8_type), data, i)
}

// parse_advance steps the running index one byte forward.
fn (mut b Builder) parse_advance(block BlockID, i_slot ValueID) {
	one := b.m.get_or_add_const(b.i64_type, '1')
	i := b.block_instr1(.load, block, b.i64_type, i_slot)
	next := b.block_instr2(.add, block, b.i64_type, i, one)
	b.block_instr2(.store, block, b.void_type, next, i_slot)
}

// parse_emit_ret returns a parsed value, narrowing to f32 for `string.f32`.
fn (mut b Builder) parse_emit_ret(block BlockID, ret_type TypeID, value ValueID) {
	if ret_type == b.f32_type {
		narrowed := b.block_instr1(.trunc, block, b.f32_type, value)
		b.block_instr1(.ret, block, b.void_type, narrowed)
		return
	}
	b.block_instr1(.ret, block, b.void_type, value)
}

// parse_assemble converts the accumulated mantissa to a float, scales it by
// the requested power of ten, and applies the sign.
fn (mut b Builder) parse_assemble(func_id int, entry BlockID, ret_type TypeID,
	m_slot ValueID, expneg_slot ValueID, expval_slot ValueID, extra_slot ValueID,
	frac_slot ValueID, e_slot ValueID, c_slot ValueID, ac_slot ValueID,
	j_slot ValueID, value_slot ValueID, p_slot ValueID, pi_slot ValueID,
	neg_slot ValueID) {
	p_enegv := b.m.add_block(func_id, 'p_enegv')
	p_eposv := b.m.add_block(func_id, 'p_eposv')
	p_eadd := b.m.add_block(func_id, 'p_eadd')
	p_apply := b.m.add_block(func_id, 'p_apply')
	p_chunk := b.m.add_block(func_id, 'p_chunk')
	p_cmid := b.m.add_block(func_id, 'p_cmid')
	p_c22 := b.m.add_block(func_id, 'p_c22')
	p_cm22 := b.m.add_block(func_id, 'p_cm22')
	p_cval := b.m.add_block(func_id, 'p_cval')
	p_powl := b.m.add_block(func_id, 'p_powl')
	p_powabs := b.m.add_block(func_id, 'p_powabs')
	p_powinit := b.m.add_block(func_id, 'p_powinit')
	p_initabs := b.m.add_block(func_id, 'p_initabs')
	p_initneg := b.m.add_block(func_id, 'p_initneg')
	p_powloop := b.m.add_block(func_id, 'p_powloop')
	p_powstep := b.m.add_block(func_id, 'p_powstep')
	p_powed := b.m.add_block(func_id, 'p_powed')
	p_mul := b.m.add_block(func_id, 'p_mul')
	p_div := b.m.add_block(func_id, 'p_div')
	p_eadv := b.m.add_block(func_id, 'p_eadv2')
	p_done := b.m.add_block(func_id, 'p_done')
	p_negv := b.m.add_block(func_id, 'p_negv')
	p_ret := b.m.add_block(func_id, 'p_ret')

	mantissa := b.block_instr1(.load, entry, b.i64_type, m_slot)
	value := b.block_instr1(.sitofp, entry, b.f64_type, mantissa)
	b.block_instr2(.store, entry, b.void_type, value, value_slot)
	zero64 := b.m.get_or_add_const(b.i64_type, '0')
	zero_float := b.m.get_or_add_const(b.f64_type, '0.0')
	expnegv := b.block_instr1(.load, entry, b.i64_type, expneg_slot)
	is_neg_exp := b.block_instr2(.ne, entry, b.i1_type, expnegv, zero64)
	b.block_instr3(.br, entry, b.void_type, is_neg_exp, ValueID(p_enegv),
		ValueID(p_eposv))
	negval := b.block_instr1(.load, p_enegv, b.i64_type, expval_slot)
	neg_exp := b.block_instr2(.sub, p_enegv, b.i64_type, zero64, negval)
	b.block_instr2(.store, p_enegv, b.void_type, neg_exp, e_slot)
	b.block_instr1(.jmp, p_enegv, b.void_type, ValueID(p_eadd))
	posval := b.block_instr1(.load, p_eposv, b.i64_type, expval_slot)
	b.block_instr2(.store, p_eposv, b.void_type, posval, e_slot)
	b.block_instr1(.jmp, p_eposv, b.void_type, ValueID(p_eadd))

	// The scaling exponent adds the dropped integer digits and removes the
	// fraction digits folded into the mantissa.
	e1 := b.block_instr1(.load, p_eadd, b.i64_type, e_slot)
	extrav := b.block_instr1(.load, p_eadd, b.i64_type, extra_slot)
	with_extra := b.block_instr2(.add, p_eadd, b.i64_type, e1, extrav)
	fracv := b.block_instr1(.load, p_eadd, b.i64_type, frac_slot)
	total_e := b.block_instr2(.sub, p_eadd, b.i64_type, with_extra, fracv)
	b.block_instr2(.store, p_eadd, b.void_type, total_e, e_slot)
	b.block_instr1(.jmp, p_eadd, b.void_type, ValueID(p_apply))

	// Scale while an exponent remains, at most eighteen places at a time so
	// each step uses a power of ten an integer holds exactly.
	e := b.block_instr1(.load, p_apply, b.i64_type, e_slot)
	finished := b.block_instr2(.eq, p_apply, b.i1_type, e, zero64)
	b.block_instr3(.br, p_apply, b.void_type, finished, ValueID(p_done),
		ValueID(p_chunk))
	e2 := b.block_instr1(.load, p_chunk, b.i64_type, e_slot)
	eighteen := b.m.get_or_add_const(b.i64_type, '18')
	above := b.block_instr2(.ge, p_chunk, b.i1_type, e2, eighteen)
	b.block_instr3(.br, p_chunk, b.void_type, above, ValueID(p_c22),
		ValueID(p_cmid))
	e3 := b.block_instr1(.load, p_cmid, b.i64_type, e_slot)
	minus_eighteen := b.m.get_or_add_const(b.i64_type, '-18')
	below := b.block_instr2(.le, p_cmid, b.i1_type, e3, minus_eighteen)
	b.block_instr3(.br, p_cmid, b.void_type, below, ValueID(p_cm22),
		ValueID(p_cval))
	b.block_instr2(.store, p_c22, b.void_type, eighteen, c_slot)
	b.block_instr1(.jmp, p_c22, b.void_type, ValueID(p_powl))
	b.block_instr2(.store, p_cm22, b.void_type, minus_eighteen, c_slot)
	b.block_instr1(.jmp, p_cm22, b.void_type, ValueID(p_powl))
	e4 := b.block_instr1(.load, p_cval, b.i64_type, e_slot)
	b.block_instr2(.store, p_cval, b.void_type, e4, c_slot)
	b.block_instr1(.jmp, p_cval, b.void_type, ValueID(p_powl))

	// The chunk length, taken as an absolute count, steps a power product.
	c := b.block_instr1(.load, p_powl, b.i64_type, c_slot)
	c_negative := b.block_instr2(.lt, p_powl, b.i1_type, c, zero64)
	b.block_instr3(.br, p_powl, b.void_type, c_negative, ValueID(p_powabs),
		ValueID(p_powinit))
	c2 := b.block_instr1(.load, p_powabs, b.i64_type, c_slot)
	abs_c := b.block_instr2(.sub, p_powabs, b.i64_type, zero64, c2)
	b.block_instr2(.store, p_powabs, b.void_type, abs_c, ac_slot)
	b.block_instr1(.jmp, p_powabs, b.void_type, ValueID(p_powinit))
	c3 := b.block_instr1(.load, p_powinit, b.i64_type, c_slot)
	c_positive := b.block_instr2(.ge, p_powinit, b.i1_type, c3, zero64)
	b.block_instr3(.br, p_powinit, b.void_type, c_positive, ValueID(p_initabs),
		ValueID(p_initneg))
	c4 := b.block_instr1(.load, p_initneg, b.i64_type, c_slot)
	abs_c2 := b.block_instr2(.sub, p_initneg, b.i64_type, zero64, c4)
	b.block_instr2(.store, p_initneg, b.void_type, abs_c2, ac_slot)
	b.block_instr2(.store, p_initneg, b.void_type, b.m.get_or_add_const(b.i64_type,
		'0'), j_slot)
	b.block_instr2(.store, p_initneg, b.void_type, b.m.get_or_add_const(b.i64_type,
		'1'), pi_slot)
	b.block_instr1(.jmp, p_initneg, b.void_type, ValueID(p_powloop))
	b.block_instr2(.store, p_initabs, b.void_type, c3, ac_slot)
	zero_j := b.m.get_or_add_const(b.i64_type, '0')
	b.block_instr2(.store, p_initabs, b.void_type, zero_j, j_slot)
	one_i := b.m.get_or_add_const(b.i64_type, '1')
	b.block_instr2(.store, p_initabs, b.void_type, one_i, pi_slot)
	b.block_instr1(.jmp, p_initabs, b.void_type, ValueID(p_powloop))

	// The power accumulates as an integer, which no step rounds, and becomes
	// a float only once complete.
	j := b.block_instr1(.load, p_powloop, b.i64_type, j_slot)
	ac := b.block_instr1(.load, p_powloop, b.i64_type, ac_slot)
	more := b.block_instr2(.lt, p_powloop, b.i1_type, j, ac)
	b.block_instr3(.br, p_powloop, b.void_type, more, ValueID(p_powstep),
		ValueID(p_powed))
	ten_i := b.m.get_or_add_const(b.i64_type, '10')
	pcur := b.block_instr1(.load, p_powstep, b.i64_type, pi_slot)
	pnext := b.block_instr2(.mul, p_powstep, b.i64_type, pcur, ten_i)
	b.block_instr2(.store, p_powstep, b.void_type, pnext, pi_slot)
	j2 := b.block_instr1(.load, p_powstep, b.i64_type, j_slot)
	jnext := b.block_instr2(.add, p_powstep, b.i64_type, j2, one_i)
	b.block_instr2(.store, p_powstep, b.void_type, jnext, j_slot)
	b.block_instr1(.jmp, p_powstep, b.void_type, ValueID(p_powloop))

	// Multiplying covers positive chunks, dividing negative ones.
	pi_done := b.block_instr1(.load, p_powed, b.i64_type, pi_slot)
	p_done_f := b.block_instr1(.sitofp, p_powed, b.f64_type, pi_done)
	b.block_instr2(.store, p_powed, b.void_type, p_done_f, p_slot)
	c5 := b.block_instr1(.load, p_powed, b.i64_type, c_slot)
	is_pos := b.block_instr2(.ge, p_powed, b.i1_type, c5, zero64)
	b.block_instr3(.br, p_powed, b.void_type, is_pos, ValueID(p_mul),
		ValueID(p_div))
	vmul := b.block_instr1(.load, p_mul, b.f64_type, value_slot)
	pmul := b.block_instr1(.load, p_mul, b.f64_type, p_slot)
	scaled := b.block_instr2(.mul, p_mul, b.f64_type, vmul, pmul)
	b.block_instr2(.store, p_mul, b.void_type, scaled, value_slot)
	b.block_instr1(.jmp, p_mul, b.void_type, ValueID(p_eadv))
	vdiv := b.block_instr1(.load, p_div, b.f64_type, value_slot)
	pdiv := b.block_instr1(.load, p_div, b.f64_type, p_slot)
	quotient := b.block_instr2(.fdiv, p_div, b.f64_type, vdiv, pdiv)
	b.block_instr2(.store, p_div, b.void_type, quotient, value_slot)
	b.block_instr1(.jmp, p_div, b.void_type, ValueID(p_eadv))
	c6 := b.block_instr1(.load, p_eadv, b.i64_type, c_slot)
	e5 := b.block_instr1(.load, p_eadv, b.i64_type, e_slot)
	eleft := b.block_instr2(.sub, p_eadv, b.i64_type, e5, c6)
	b.block_instr2(.store, p_eadv, b.void_type, eleft, e_slot)
	b.block_instr1(.jmp, p_eadv, b.void_type, ValueID(p_apply))

	// Apply the sign.
	neg_final := b.block_instr1(.load, p_done, b.i64_type, neg_slot)
	is_neg := b.block_instr2(.ne, p_done, b.i1_type, neg_final, zero64)
	b.block_instr3(.br, p_done, b.void_type, is_neg, ValueID(p_negv),
		ValueID(p_ret))
	ret_value := b.block_instr1(.load, p_ret, b.f64_type, value_slot)
	b.parse_emit_ret(p_ret, ret_type, ret_value)
	vneg := b.block_instr1(.load, p_negv, b.f64_type, value_slot)
	negated := b.block_instr2(.sub, p_negv, b.f64_type, zero_float, vneg)
	b.parse_emit_ret(p_negv, ret_type, negated)
}

// FloatFmt holds the slots one float formatting body shares across its
// blocks: the value under both widths, the scratch buffers, and the loop
// state. Every block reloads what it uses.
struct FloatFmt {
	is_f32       bool
	x_slot       ValueID // the argument under its own width
	xf_slot      ValueID // the argument widened to f64
	buffer_slot  ValueID // holds a byte pointer to 40 scratch bytes
	scratch_slot ValueID // holds a byte pointer to 40 candidate bytes
	pscr_slot    ValueID // holds a byte pointer to 40 candidate text bytes
	l_slot       ValueID // total digit count of the current candidate
	lz_slot      ValueID // leading integer zeros skipped
	dot_slot     ValueID // candidate digits before the decimal point
	j_slot       ValueID // loop counter
	m_slot       ValueID // pair mantissa
	k_slot       ValueID // pair exponent
	d_slot       ValueID // pair digit, reused as a scratch count
	dexp_slot    ValueID // decimal exponent for scientific notation
	mf_slot      ValueID // normalized mantissa storage
	cand_slot    ValueID // current candidate string
	lmax_slot    ValueID // longest digit count the search may reach
	try_slot     ValueID // digit count the search is trying
	dexp_save    ValueID // decimal exponent before candidate rounding
	prep_slot    ValueID // carry-prepend flag
	int_slot     ValueID // integer part before the decimal point
	neg_slot     ValueID // one when the value is negative, zero otherwise
}

// generate_float_str_body builds `f64.str` and `f32.str`: the shortest
// decimal that reads back as the same value. Values from 0.0001 up to a
// million print in plain decimal notation with at least one fraction digit;
// smaller and larger ones use scientific notation. The digits come from the
// binary mantissa held as an integer scaled by a power of two, which makes
// each digit exact; the search starts at the fewest digits and grows until a
// candidate round-trips through the parser, and a carry out of the first
// digit grows the number instead of losing it.
fn (mut b Builder) generate_float_str_body(func_id int, value_type TypeID,
	max_digits int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_i64 := b.m.type_store.get_ptr(b.i64_type)
	entry := b.m.add_block(func_id, 'entry')
	x := b.func_add_argument(func_id, value_type, 'x')
	xf := if value_type == b.f32_type {
		b.block_instr1(.trunc, entry, b.f64_type, x)
	} else {
		x
	}
	buffer_type := b.m.type_store.register(Type{
		kind:      .array_t
		elem_type: b.i8_type
		len:       40
	})
	buffer_alloca := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(buffer_type))
	scratch_alloca := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(buffer_type))
	pscr_alloca := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(buffer_type))
	buffer_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(ptr_i8))
	scratch_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(ptr_i8))
	pscr_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(ptr_i8))
	buffer_ptr := b.block_instr1(.bitcast, entry, ptr_i8, buffer_alloca)
	scratch_ptr := b.block_instr1(.bitcast, entry, ptr_i8, scratch_alloca)
	pscr_ptr := b.block_instr1(.bitcast, entry, ptr_i8, pscr_alloca)
	b.block_instr2(.store, entry, b.void_type, buffer_ptr, buffer_slot)
	b.block_instr2(.store, entry, b.void_type, scratch_ptr, scratch_slot)
	b.block_instr2(.store, entry, b.void_type, pscr_ptr, pscr_slot)
	x_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(value_type))
	b.block_instr2(.store, entry, b.void_type, x, x_slot)
	xf_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.f64_type))
	b.block_instr2(.store, entry, b.void_type, xf, xf_slot)
	l_slot := b.block_instr0(.alloca, entry, ptr_i64)
	lz_slot := b.block_instr0(.alloca, entry, ptr_i64)
	dot_slot := b.block_instr0(.alloca, entry, ptr_i64)
	j_slot := b.block_instr0(.alloca, entry, ptr_i64)
	m_slot := b.block_instr0(.alloca, entry, ptr_i64)
	k_slot := b.block_instr0(.alloca, entry, ptr_i64)
	d_slot := b.block_instr0(.alloca, entry, ptr_i64)
	dexp_slot := b.block_instr0(.alloca, entry, ptr_i64)
	mf_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.f64_type))
	cand_slot := b.block_instr0(.alloca, entry, b.m.type_store.get_ptr(b.str_type))
	lmax_slot := b.block_instr0(.alloca, entry, ptr_i64)
	try_slot := b.block_instr0(.alloca, entry, ptr_i64)
	dexp_save := b.block_instr0(.alloca, entry, ptr_i64)
	prep_slot := b.block_instr0(.alloca, entry, ptr_i64)
	int_slot := b.block_instr0(.alloca, entry, ptr_i64)
	neg_slot := b.block_instr0(.alloca, entry, ptr_i64)
	fmt := &FloatFmt{
		is_f32:       value_type == b.f32_type
		x_slot:       x_slot
		xf_slot:      xf_slot
		buffer_slot:  buffer_slot
		scratch_slot: scratch_slot
		pscr_slot:    pscr_slot
		l_slot:       l_slot
		lz_slot:      lz_slot
		dot_slot:     dot_slot
		j_slot:       j_slot
		m_slot:       m_slot
		k_slot:       k_slot
		d_slot:       d_slot
		dexp_slot:    dexp_slot
		mf_slot:      mf_slot
		cand_slot:    cand_slot
		lmax_slot:    lmax_slot
		try_slot:     try_slot
		dexp_save:    dexp_save
		prep_slot:    prep_slot
		int_slot:     int_slot
		neg_slot:     neg_slot
	}
	zero64 := b.m.get_or_add_const(b.i64_type, '0')
	for slot in [fmt.l_slot, fmt.lz_slot, fmt.dot_slot, fmt.j_slot, fmt.m_slot, fmt.k_slot, fmt.d_slot,
		fmt.dexp_slot, fmt.prep_slot, fmt.int_slot, fmt.lmax_slot, fmt.try_slot, fmt.dexp_save] {
		b.block_instr2(.store, entry, b.void_type, zero64, slot)
	}
	// The sign decides whether candidates carry a leading minus and how long
	// the printed text is.
	neg_flag := b.block_load_negative(entry, fmt)
	b.block_instr2(.store, entry, b.void_type, neg_flag, fmt.neg_slot)

	fse_zchk := b.m.add_block(func_id, 'fse_zchk')
	fse_zmant := b.m.add_block(func_id, 'fse_zmant')
	fse_zero_neg := b.m.add_block(func_id, 'fse_zero_neg')
	fse_zneg := b.m.add_block(func_id, 'fse_zneg')
	fse_zpos := b.m.add_block(func_id, 'fse_zpos')
	fse_spchk := b.m.add_block(func_id, 'fse_spchk')
	fse_nanchk := b.m.add_block(func_id, 'fse_nanchk')
	fse_nan := b.m.add_block(func_id, 'fse_nan')
	fse_inf := b.m.add_block(func_id, 'fse_inf')
	fse_ninf := b.m.add_block(func_id, 'fse_ninf')
	fse_pinf := b.m.add_block(func_id, 'fse_pinf')
	fse_finite := b.m.add_block(func_id, 'fse_finite')
	dec_entry := b.m.add_block(func_id, 'dec_entry')
	dec_hasint := b.m.add_block(func_id, 'dec_hasint')
	dec_noint := b.m.add_block(func_id, 'dec_noint')
	dec_fill := b.m.add_block(func_id, 'dec_fill')
	dec_lzloop := b.m.add_block(func_id, 'dec_lzloop')
	dec_lznext := b.m.add_block(func_id, 'dec_lznext')
	dec_lzinc := b.m.add_block(func_id, 'dec_lzinc')
	dec_lzset := b.m.add_block(func_id, 'dec_lzset')
	dec_lzset5 := b.m.add_block(func_id, 'dec_lzset5')
	dec_dinit := b.m.add_block(func_id, 'dec_dinit')
	dec_dstrip := b.m.add_block(func_id, 'dec_dstrip')
	dec_sloop := b.m.add_block(func_id, 'dec_sloop')
	dec_sread := b.m.add_block(func_id, 'dec_sread')
	dec_sdec := b.m.add_block(func_id, 'dec_sdec')
	dec_first := b.m.add_block(func_id, 'dec_first')
	dec_reset := b.m.add_block(func_id, 'dec_reset')
	dec_search := b.m.add_block(func_id, 'dec_search')
	dec_grow := b.m.add_block(func_id, 'dec_grow')
	dec_ret := b.m.add_block(func_id, 'dec_ret')
	sci_entry := b.m.add_block(func_id, 'sci_entry')
	sci_norm := b.m.add_block(func_id, 'sci_norm')
	sci_nhi := b.m.add_block(func_id, 'sci_nhi')
	sci_ndivc := b.m.add_block(func_id, 'sci_ndivc')
	sci_ndiv1 := b.m.add_block(func_id, 'sci_ndiv1')
	sci_nmid := b.m.add_block(func_id, 'sci_nmid')
	sci_nlo := b.m.add_block(func_id, 'sci_nlo')
	sci_nmulc := b.m.add_block(func_id, 'sci_nmulc')
	sci_nmul1 := b.m.add_block(func_id, 'sci_nmul1')
	sci_ndone := b.m.add_block(func_id, 'sci_ndone')
	sci_dstrip := b.m.add_block(func_id, 'sci_dstrip')
	sci_sloop := b.m.add_block(func_id, 'sci_sloop')
	sci_sread := b.m.add_block(func_id, 'sci_sread')
	sci_sdec := b.m.add_block(func_id, 'sci_sdec')
	sci_first := b.m.add_block(func_id, 'sci_first')
	sci_reset := b.m.add_block(func_id, 'sci_reset')
	sci_search := b.m.add_block(func_id, 'sci_search')
	sci_grow := b.m.add_block(func_id, 'sci_grow')
	sci_ret := b.m.add_block(func_id, 'sci_ret')
	b.block_instr1(.jmp, entry, b.void_type, ValueID(fse_zchk))

	// Zero, nan and the infinities print as words.
	exp_field := b.block_load_exp_field(fse_zchk, fmt)
	is_zero_exp := b.block_instr2(.eq, fse_zchk, b.i1_type, exp_field, zero64)
	b.block_instr3(.br, fse_zchk, b.void_type, is_zero_exp, ValueID(fse_zmant),
		ValueID(fse_spchk))
	exp_field2 := b.block_load_exp_field(fse_zmant, fmt)
	mant2 := b.block_load_mantissa(fse_zmant, fmt)
	is_zero_mant := b.block_instr2(.eq, fse_zmant, b.i1_type, mant2, zero64)
	b.block_instr3(.br, fse_zmant, b.void_type, is_zero_mant, ValueID(fse_zero_neg),
		ValueID(fse_finite))
	negz := b.block_load_negative(fse_zero_neg, fmt)
	is_neg_zero := b.block_instr2(.ne, fse_zero_neg, b.i1_type, negz, zero64)
	b.block_instr3(.br, fse_zero_neg, b.void_type, is_neg_zero, ValueID(fse_zneg),
		ValueID(fse_zpos))
	neg_zero_text := b.m.add_value(.string_literal, b.str_type, '-0.0', 0)
	b.block_instr1(.ret, fse_zneg, b.void_type, neg_zero_text)
	pos_zero_text := b.m.add_value(.string_literal, b.str_type, '0.0', 0)
	b.block_instr1(.ret, fse_zpos, b.void_type, pos_zero_text)

	exp_field3 := b.block_load_exp_field(fse_spchk, fmt)
	special := b.m.get_or_add_const(b.i64_type, '2047')
	is_special := b.block_instr2(.eq, fse_spchk, b.i1_type, exp_field3, special)
	b.block_instr3(.br, fse_spchk, b.void_type, is_special, ValueID(fse_nanchk),
		ValueID(fse_finite))
	exp_field4 := b.block_load_exp_field(fse_nanchk, fmt)
	mant4 := b.block_load_mantissa(fse_nanchk, fmt)
	is_nan := b.block_instr2(.ne, fse_nanchk, b.i1_type, mant4, zero64)
	b.block_instr3(.br, fse_nanchk, b.void_type, is_nan, ValueID(fse_nan),
		ValueID(fse_inf))
	nan_text := b.m.add_value(.string_literal, b.str_type, 'nan', 0)
	b.block_instr1(.ret, fse_nan, b.void_type, nan_text)
	neginf := b.block_load_negative(fse_inf, fmt)
	is_neg_inf := b.block_instr2(.ne, fse_inf, b.i1_type, neginf, zero64)
	b.block_instr3(.br, fse_inf, b.void_type, is_neg_inf, ValueID(fse_ninf),
		ValueID(fse_pinf))
	neg_inf_text := b.m.add_value(.string_literal, b.str_type, '-inf', 0)
	b.block_instr1(.ret, fse_ninf, b.void_type, neg_inf_text)
	pos_inf_text := b.m.add_value(.string_literal, b.str_type, '+inf', 0)
	b.block_instr1(.ret, fse_pinf, b.void_type, pos_inf_text)

	// Plain decimal covers 0.0001 to a million; the rest goes exponential. The
	// comparison runs at the value's own width so an f32 tests against the
	// bounds rounded to f32, where its own value sits.
	mut lower := ValueID(0)
	mut upper := ValueID(0)
	if fmt.is_f32 {
		abs32 := b.block_load_abs32(fse_finite, fmt)
		lower_bound := b.block_instr1(.trunc, fse_finite, b.f32_type, b.m.get_or_add_const(b.f64_type, '0.0001'))
		upper_bound := b.block_instr1(.trunc, fse_finite, b.f32_type,
			b.m.get_or_add_const(b.f64_type, '1000000.0'))
		lower = b.block_instr2(.ge, fse_finite, b.i1_type, abs32, lower_bound)
		upper = b.block_instr2(.lt, fse_finite, b.i1_type, abs32, upper_bound)
	} else {
		abs_x := b.block_load_abs(fse_finite, fmt)
		lower = b.block_instr2(.ge, fse_finite, b.i1_type, abs_x, b.m.get_or_add_const(b.f64_type, '0.0001'))
		upper = b.block_instr2(.lt, fse_finite, b.i1_type, abs_x, b.m.get_or_add_const(b.f64_type, '1000000.0'))
	}
	in_range := b.block_instr2(.and_, fse_finite, b.i1_type, lower, upper)
	b.block_instr3(.br, fse_finite, b.void_type, in_range, ValueID(dec_entry),
		ValueID(sci_entry))

	// DECIMAL PATH

	// The binary mantissa with its implicit bit, over the power of two its
	// exponent names, gives both the integer part and the exact fraction
	// digits.
	dec_m := b.block_load_pair_mantissa(dec_entry, fmt)
	dec_k := b.block_load_pair_power(dec_entry, fmt)
	b.block_instr2(.store, dec_entry, b.void_type, dec_k, fmt.k_slot)
	fifty_two := b.m.get_or_add_const(b.i64_type, '52')
	k_small := b.block_instr2(.le, dec_entry, b.i1_type, dec_k, fifty_two)
	b.block_instr3(.br, dec_entry, b.void_type, k_small, ValueID(dec_hasint),
		ValueID(dec_noint))

	// The integer part is the mantissa above the power of two; the remainder
	// continues into the fraction digits.
	dec_i := b.block_instr2(.lshr, dec_hasint, b.i64_type, b.block_load_pair_mantissa(dec_hasint, fmt), b.block_load_pair_power(dec_hasint, fmt))
	dec_back := b.block_instr2(.shl, dec_hasint, b.i64_type, dec_i,
		b.block_load_pair_power(dec_hasint, fmt))
	dec_mf := b.block_instr2(.sub, dec_hasint, b.i64_type,
		b.block_load_pair_mantissa(dec_hasint, fmt), dec_back)
	b.block_instr2(.store, dec_hasint, b.void_type, dec_mf, fmt.m_slot)
	b.block_instr2(.store, dec_hasint, b.void_type, dec_i, fmt.int_slot)
	b.block_instr1(.jmp, dec_hasint, b.void_type, ValueID(dec_fill))
	b.block_instr2(.store, dec_noint, b.void_type, b.block_load_pair_mantissa(dec_noint, fmt), fmt.m_slot)
	b.block_instr2(.store, dec_noint, b.void_type, zero64, fmt.int_slot)
	b.block_instr1(.jmp, dec_noint, b.void_type, ValueID(dec_fill))

	// Six integer slots hold the part before the dot, right aligned.
	char_zero := b.m.get_or_add_const(b.i8_type, '48')
	divisors := ['100000', '10000', '1000', '100', '10', '1']
	mut int_value := b.block_instr1(.load, dec_fill, b.i64_type, fmt.int_slot)
	buffer0 := b.block_load_buffer(dec_fill, fmt)
	for j, divisor in divisors {
		div_const := b.m.get_or_add_const(b.i64_type, divisor)
		digit := b.block_instr2(.sdiv, dec_fill, b.i64_type, int_value, div_const)
		digit8 := b.block_instr1(.trunc, dec_fill, b.i8_type, digit)
		ch := b.block_instr2(.add, dec_fill, b.i8_type, digit8, char_zero)
		slot_ptr := b.block_instr2(.add, dec_fill, ptr_i8, buffer0,
			b.m.get_or_add_const(b.i64_type, j.str()))
		b.block_instr2(.store, dec_fill, b.void_type, ch, slot_ptr)
		int_value = b.block_instr2(.srem, dec_fill, b.i64_type, int_value, div_const)
	}
	b.block_instr2(.store, dec_fill, b.void_type, zero64, fmt.j_slot)
	b.block_instr1(.jmp, dec_fill, b.void_type, ValueID(dec_lzloop))

	// Leading integer zeros are skipped, but one stays for values below one.
	j_cur := b.block_instr1(.load, dec_lzloop, b.i64_type, fmt.j_slot)
	zptr := b.block_instr2(.add, dec_lzloop, ptr_i8, b.block_load_buffer(dec_lzloop,
		fmt), j_cur)
	zch := b.block_instr1(.load, dec_lzloop, b.i8_type, zptr)
	z_is_zero := b.block_instr2(.eq, dec_lzloop, b.i1_type, zch, char_zero)
	b.block_instr3(.br, dec_lzloop, b.void_type, z_is_zero, ValueID(dec_lznext),
		ValueID(dec_lzset))
	j_cur2 := b.block_instr1(.load, dec_lznext, b.i64_type, fmt.j_slot)
	at_end := b.block_instr2(.eq, dec_lznext, b.i1_type, j_cur2,
		b.m.get_or_add_const(b.i64_type, '5'))
	b.block_instr3(.br, dec_lznext, b.void_type, at_end, ValueID(dec_lzset5),
		ValueID(dec_lzinc))
	one64 := b.m.get_or_add_const(b.i64_type, '1')
	j_inc := b.block_instr2(.add, dec_lzinc, b.i64_type, b.block_instr1(.load,
		dec_lzinc, b.i64_type, fmt.j_slot), one64)
	b.block_instr2(.store, dec_lzinc, b.void_type, j_inc, fmt.j_slot)
	b.block_instr1(.jmp, dec_lzinc, b.void_type, ValueID(dec_lzloop))
	j_set := b.block_instr1(.load, dec_lzset, b.i64_type, fmt.j_slot)
	b.block_instr2(.store, dec_lzset, b.void_type, j_set, fmt.lz_slot)
	b.block_instr1(.jmp, dec_lzset, b.void_type, ValueID(dec_dinit))
	b.block_instr2(.store, dec_lzset5, b.void_type, b.m.get_or_add_const(b.i64_type,
		'5'), fmt.lz_slot)
	b.block_instr1(.jmp, dec_lzset5, b.void_type, ValueID(dec_dinit))

	// Fraction digits: the pair mantissa times ten, over the power of two,
	// gives the next digit exactly; reducing both by the carry keeps the
	// numbers within range.
	b.block_instr2(.store, dec_dinit, b.void_type, zero64, fmt.j_slot)
	b.pair_digits(func_id, dec_dinit, fmt, 6, dec_dstrip, 'dec')

	// Trailing zeros never help a round-trip, so the longest form ends at the
	// last nonzero digit.
	lz_cur := b.block_instr1(.load, dec_dstrip, b.i64_type, fmt.lz_slot)
	start_l := b.block_instr2(.add, dec_dstrip, b.i64_type, lz_cur,
		b.m.get_or_add_const(b.i64_type, max_digits.str()))
	b.block_instr2(.store, dec_dstrip, b.void_type, start_l, fmt.l_slot)
	b.block_instr2(.store, dec_dstrip, b.void_type, zero64, fmt.prep_slot)
	b.block_instr1(.jmp, dec_dstrip, b.void_type, ValueID(dec_sloop))
	b.strip_zeros(dec_sloop, dec_sread, dec_sdec, fmt, true, dec_first)
	// The search starts at the shortest form, one integer digit and one
	// fraction digit, and grows one digit at a time. The tried count lives in
	// its own slot because rounding a candidate can grow the digit count.
	dec_longest := b.block_instr1(.load, dec_first, b.i64_type, fmt.l_slot)
	b.block_instr2(.store, dec_first, b.void_type, dec_longest, fmt.lmax_slot)
	dec_lz2 := b.block_instr1(.load, dec_first, b.i64_type, fmt.lz_slot)
	six := b.m.get_or_add_const(b.i64_type, '6')
	dec_floor := b.block_instr2(.add, dec_first, b.i64_type, b.block_instr2(.sub,
		dec_first, b.i64_type, six, dec_lz2), one64)
	b.block_instr2(.store, dec_first, b.void_type, dec_floor, fmt.try_slot)
	b.block_instr1(.jmp, dec_first, b.void_type, ValueID(dec_reset))
	dec_reset_l := b.block_instr1(.load, dec_reset, b.i64_type, fmt.try_slot)
	b.block_instr2(.store, dec_reset, b.void_type, dec_reset_l, fmt.l_slot)
	b.block_instr1(.jmp, dec_reset, b.void_type, ValueID(dec_search))
	b.decimal_candidate(func_id, dec_search, fmt, dec_grow, dec_ret)
	dec_grow_l := b.block_instr1(.load, dec_grow, b.i64_type, fmt.try_slot)
	dec_grow_next := b.block_instr2(.add, dec_grow, b.i64_type, dec_grow_l, one64)
	b.block_instr2(.store, dec_grow, b.void_type, dec_grow_next, fmt.try_slot)
	dec_longest2 := b.block_instr1(.load, dec_grow, b.i64_type, fmt.lmax_slot)
	can_grow := b.block_instr2(.le, dec_grow, b.i1_type, dec_grow_next, dec_longest2)
	b.block_instr3(.br, dec_grow, b.void_type, can_grow, ValueID(dec_reset),
		ValueID(dec_ret))
	dec_result := b.block_instr1(.load, dec_ret, b.str_type, fmt.cand_slot)
	b.block_instr1(.ret, dec_ret, b.void_type, dec_result)

	// SCIENTIFIC PATH

	// The mantissa normalizes into [1, 10) by multiplying or dividing by ten
	// while the decimal exponent counts each step in the opposite direction,
	// which keeps mantissa times ten to the exponent equal to the value. Steps
	// of ten to the eighteenth move the bulk of a wide exponent at once, which
	// keeps the rounding error small on the way.
	sci_abs := b.block_load_abs(sci_entry, fmt)
	b.block_instr2(.store, sci_entry, b.void_type, sci_abs, fmt.mf_slot)
	b.block_instr2(.store, sci_entry, b.void_type, zero64, fmt.dexp_slot)
	b.block_instr1(.jmp, sci_entry, b.void_type, ValueID(sci_norm))

	ten_float := b.m.get_or_add_const(b.f64_type, '10.0')
	one_float := b.m.get_or_add_const(b.f64_type, '1.0')
	pow18_float := b.m.get_or_add_const(b.f64_type, '1000000000000000000.0')
	small18_float := b.m.get_or_add_const(b.f64_type, '1e-18')
	sci_m := b.block_instr1(.load, sci_norm, b.f64_type, fmt.mf_slot)
	sci_m_hi := b.block_instr2(.ge, sci_norm, b.i1_type, sci_m, ten_float)
	b.block_instr3(.br, sci_norm, b.void_type, sci_m_hi, ValueID(sci_nhi),
		ValueID(sci_nmid))
	sci_m2 := b.block_instr1(.load, sci_nmid, b.f64_type, fmt.mf_slot)
	sci_m_lo := b.block_instr2(.lt, sci_nmid, b.i1_type, sci_m2, one_float)
	b.block_instr3(.br, sci_nmid, b.void_type, sci_m_lo, ValueID(sci_nlo),
		ValueID(sci_ndone))
	sci_hi_m := b.block_instr1(.load, sci_nhi, b.f64_type, fmt.mf_slot)
	sci_hi_huge := b.block_instr2(.ge, sci_nhi, b.i1_type, sci_hi_m, pow18_float)
	b.block_instr3(.br, sci_nhi, b.void_type, sci_hi_huge, ValueID(sci_ndivc),
		ValueID(sci_ndiv1))
	sci_dc_m := b.block_instr1(.load, sci_ndivc, b.f64_type, fmt.mf_slot)
	sci_dc_div := b.block_instr2(.fdiv, sci_ndivc, b.f64_type, sci_dc_m,
		pow18_float)
	b.block_instr2(.store, sci_ndivc, b.void_type, sci_dc_div, fmt.mf_slot)
	sci_dc_d := b.block_instr1(.load, sci_ndivc, b.i64_type, fmt.dexp_slot)
	sci_dc_dn := b.block_instr2(.add, sci_ndivc, b.i64_type, sci_dc_d,
		b.m.get_or_add_const(b.i64_type, '18'))
	b.block_instr2(.store, sci_ndivc, b.void_type, sci_dc_dn, fmt.dexp_slot)
	b.block_instr1(.jmp, sci_ndivc, b.void_type, ValueID(sci_norm))
	sci_d1_m := b.block_instr1(.load, sci_ndiv1, b.f64_type, fmt.mf_slot)
	sci_d1_div := b.block_instr2(.fdiv, sci_ndiv1, b.f64_type, sci_d1_m, ten_float)
	b.block_instr2(.store, sci_ndiv1, b.void_type, sci_d1_div, fmt.mf_slot)
	sci_d1_d := b.block_instr1(.load, sci_ndiv1, b.i64_type, fmt.dexp_slot)
	sci_d1_dn := b.block_instr2(.add, sci_ndiv1, b.i64_type, sci_d1_d, one64)
	b.block_instr2(.store, sci_ndiv1, b.void_type, sci_d1_dn, fmt.dexp_slot)
	b.block_instr1(.jmp, sci_ndiv1, b.void_type, ValueID(sci_norm))
	sci_lo_m := b.block_instr1(.load, sci_nlo, b.f64_type, fmt.mf_slot)
	sci_lo_tiny := b.block_instr2(.lt, sci_nlo, b.i1_type, sci_lo_m, small18_float)
	b.block_instr3(.br, sci_nlo, b.void_type, sci_lo_tiny, ValueID(sci_nmulc),
		ValueID(sci_nmul1))
	sci_mc_m := b.block_instr1(.load, sci_nmulc, b.f64_type, fmt.mf_slot)
	sci_mc_mul := b.block_instr2(.mul, sci_nmulc, b.f64_type, sci_mc_m,
		pow18_float)
	b.block_instr2(.store, sci_nmulc, b.void_type, sci_mc_mul, fmt.mf_slot)
	sci_mc_d := b.block_instr1(.load, sci_nmulc, b.i64_type, fmt.dexp_slot)
	sci_mc_dn := b.block_instr2(.sub, sci_nmulc, b.i64_type, sci_mc_d,
		b.m.get_or_add_const(b.i64_type, '18'))
	b.block_instr2(.store, sci_nmulc, b.void_type, sci_mc_dn, fmt.dexp_slot)
	b.block_instr1(.jmp, sci_nmulc, b.void_type, ValueID(sci_norm))
	sci_m1_m := b.block_instr1(.load, sci_nmul1, b.f64_type, fmt.mf_slot)
	sci_m1_mul := b.block_instr2(.mul, sci_nmul1, b.f64_type, sci_m1_m, ten_float)
	b.block_instr2(.store, sci_nmul1, b.void_type, sci_m1_mul, fmt.mf_slot)
	sci_m1_d := b.block_instr1(.load, sci_nmul1, b.i64_type, fmt.dexp_slot)
	sci_m1_dn := b.block_instr2(.sub, sci_nmul1, b.i64_type, sci_m1_d, one64)
	b.block_instr2(.store, sci_nmul1, b.void_type, sci_m1_dn, fmt.dexp_slot)
	b.block_instr1(.jmp, sci_nmul1, b.void_type, ValueID(sci_norm))

	// The leading digit is the whole part of the normalized mantissa; the
	// pair of what remains feeds the fraction digit extraction.
	sci_m3 := b.block_instr1(.load, sci_ndone, b.f64_type, fmt.mf_slot)
	sci_mbits := b.block_instr1(.bitcast, sci_ndone, b.i64_type, sci_m3)
	sci_mexp := b.block_instr2(.and_, sci_ndone, b.i64_type, b.block_instr2(.lshr,
		sci_ndone, b.i64_type, sci_mbits, fifty_two), b.m.get_or_add_const(b.i64_type, '2047'))
	sci_mmant := b.block_instr2(.and_, sci_ndone, b.i64_type, sci_mbits,
		b.m.get_or_add_const(b.i64_type, '4503599627370495'))
	sci_mpair := b.block_instr2(.or_, sci_ndone, b.i64_type, sci_mmant,
		b.m.get_or_add_const(b.i64_type, '4503599627370496'))
	sci_me := b.block_instr2(.sub, sci_ndone, b.i64_type, sci_mexp,
		b.m.get_or_add_const(b.i64_type, '1023'))
	sci_mk := b.block_instr2(.sub, sci_ndone, b.i64_type, fifty_two, sci_me)
	sci_first_digit := b.block_instr2(.lshr, sci_ndone, b.i64_type, sci_mpair, sci_mk)
	sci_first_back := b.block_instr2(.shl, sci_ndone, b.i64_type, sci_first_digit,
		sci_mk)
	sci_frac_m := b.block_instr2(.sub, sci_ndone, b.i64_type, sci_mpair,
		sci_first_back)
	b.block_instr2(.store, sci_ndone, b.void_type, sci_frac_m, fmt.m_slot)
	b.block_instr2(.store, sci_ndone, b.void_type, sci_mk, fmt.k_slot)
	sci_buf := b.block_load_buffer(sci_ndone, fmt)
	sci_head_ptr := b.block_instr2(.add, sci_ndone, ptr_i8, sci_buf, zero64)
	sci_first8 := b.block_instr1(.trunc, sci_ndone, b.i8_type, sci_first_digit)
	sci_first_ch := b.block_instr2(.add, sci_ndone, b.i8_type, sci_first8, char_zero)
	b.block_instr2(.store, sci_ndone, b.void_type, sci_first_ch, sci_head_ptr)
	b.block_instr2(.store, sci_ndone, b.void_type, zero64, fmt.j_slot)
	b.pair_digits(func_id, sci_ndone, fmt, 1, sci_dstrip, 'sci')

	// Trailing zeros never help a round-trip; the search then starts at one
	// digit and grows. Both the tried count and the exponent live in their own
	// slots because rounding a candidate can grow the digits and the exponent.
	sci_start := b.m.get_or_add_const(b.i64_type, max_digits.str())
	b.block_instr2(.store, sci_dstrip, b.void_type, sci_start, fmt.l_slot)
	sci_exp_save := b.block_instr1(.load, sci_dstrip, b.i64_type, fmt.dexp_slot)
	b.block_instr2(.store, sci_dstrip, b.void_type, sci_exp_save, fmt.dexp_save)
	b.block_instr2(.store, sci_dstrip, b.void_type, zero64, fmt.prep_slot)
	b.block_instr1(.jmp, sci_dstrip, b.void_type, ValueID(sci_sloop))
	b.strip_zeros(sci_sloop, sci_sread, sci_sdec, fmt, false, sci_first)
	sci_longest := b.block_instr1(.load, sci_first, b.i64_type, fmt.l_slot)
	b.block_instr2(.store, sci_first, b.void_type, sci_longest, fmt.lmax_slot)
	b.block_instr2(.store, sci_first, b.void_type, one64, fmt.try_slot)
	b.block_instr1(.jmp, sci_first, b.void_type, ValueID(sci_reset))
	sci_reset_l := b.block_instr1(.load, sci_reset, b.i64_type, fmt.try_slot)
	b.block_instr2(.store, sci_reset, b.void_type, sci_reset_l, fmt.l_slot)
	sci_reset_d := b.block_instr1(.load, sci_reset, b.i64_type, fmt.dexp_save)
	b.block_instr2(.store, sci_reset, b.void_type, sci_reset_d, fmt.dexp_slot)
	b.block_instr1(.jmp, sci_reset, b.void_type, ValueID(sci_search))
	b.sci_candidate(func_id, sci_search, fmt, sci_grow, sci_ret)
	sci_grow_l := b.block_instr1(.load, sci_grow, b.i64_type, fmt.try_slot)
	sci_grow_next := b.block_instr2(.add, sci_grow, b.i64_type, sci_grow_l, one64)
	b.block_instr2(.store, sci_grow, b.void_type, sci_grow_next, fmt.try_slot)
	sci_longest2 := b.block_instr1(.load, sci_grow, b.i64_type, fmt.lmax_slot)
	sci_can_grow := b.block_instr2(.le, sci_grow, b.i1_type, sci_grow_next,
		sci_longest2)
	b.block_instr3(.br, sci_grow, b.void_type, sci_can_grow, ValueID(sci_reset),
		ValueID(sci_ret))
	sci_result := b.block_instr1(.load, sci_ret, b.str_type, fmt.cand_slot)
	b.block_instr1(.ret, sci_ret, b.void_type, sci_result)
}

// block_load_exp_field reads the biased exponent out of the widened value.
fn (mut b Builder) block_load_exp_field(block BlockID, fmt &FloatFmt) ValueID {
	xf := b.block_instr1(.load, block, b.f64_type, fmt.xf_slot)
	bits := b.block_instr1(.bitcast, block, b.i64_type, xf)
	return b.block_instr2(.and_, block, b.i64_type, b.block_instr2(.lshr, block,
		b.i64_type, bits, b.m.get_or_add_const(b.i64_type, '52')),
		b.m.get_or_add_const(b.i64_type, '2047'))
}

// block_load_mantissa reads the fraction bits of the widened value.
fn (mut b Builder) block_load_mantissa(block BlockID, fmt &FloatFmt) ValueID {
	xf := b.block_instr1(.load, block, b.f64_type, fmt.xf_slot)
	bits := b.block_instr1(.bitcast, block, b.i64_type, xf)
	return b.block_instr2(.and_, block, b.i64_type, bits, b.m.get_or_add_const(b.i64_type, '4503599627370495'))
}

// block_load_negative reads the sign bit of the widened value as zero or one.
fn (mut b Builder) block_load_negative(block BlockID, fmt &FloatFmt) ValueID {
	xf := b.block_instr1(.load, block, b.f64_type, fmt.xf_slot)
	bits := b.block_instr1(.bitcast, block, b.i64_type, xf)
	return b.block_instr2(.lshr, block, b.i64_type, bits, b.m.get_or_add_const(b.i64_type, '63'))
}

// block_load_abs clears the sign of the widened value.
fn (mut b Builder) block_load_abs(block BlockID, fmt &FloatFmt) ValueID {
	xf := b.block_instr1(.load, block, b.f64_type, fmt.xf_slot)
	bits := b.block_instr1(.bitcast, block, b.i64_type, xf)
	abs_bits := b.block_instr2(.and_, block, b.i64_type, bits,
		b.m.get_or_add_const(b.i64_type, '9223372036854775807'))
	return b.block_instr1(.bitcast, block, b.f64_type, abs_bits)
}

// block_load_abs32 clears the sign of the f32 value itself.
fn (mut b Builder) block_load_abs32(block BlockID, fmt &FloatFmt) ValueID {
	x := b.block_instr1(.load, block, b.f32_type, fmt.x_slot)
	bits := b.block_instr1(.bitcast, block, b.i32_type, x)
	abs_bits := b.block_instr2(.and_, block, b.i32_type, bits,
		b.m.get_or_add_const(b.i32_type, '2147483647'))
	return b.block_instr1(.bitcast, block, b.f32_type, abs_bits)
}

// block_load_pair_mantissa reads the full mantissa, implicit bit included.
fn (mut b Builder) block_load_pair_mantissa(block BlockID, fmt &FloatFmt) ValueID {
	xf := b.block_instr1(.load, block, b.f64_type, fmt.xf_slot)
	bits := b.block_instr1(.bitcast, block, b.i64_type, xf)
	mant := b.block_instr2(.and_, block, b.i64_type, bits, b.m.get_or_add_const(b.i64_type, '4503599627370495'))
	return b.block_instr2(.or_, block, b.i64_type, mant, b.m.get_or_add_const(b.i64_type, '4503599627370496'))
}

// block_load_pair_power reads the power of two the mantissa divides by.
fn (mut b Builder) block_load_pair_power(block BlockID, fmt &FloatFmt) ValueID {
	xf := b.block_instr1(.load, block, b.f64_type, fmt.xf_slot)
	bits := b.block_instr1(.bitcast, block, b.i64_type, xf)
	exp_field := b.block_instr2(.and_, block, b.i64_type, b.block_instr2(.lshr,
		block, b.i64_type, bits, b.m.get_or_add_const(b.i64_type, '52')),
		b.m.get_or_add_const(b.i64_type, '2047'))
	e := b.block_instr2(.sub, block, b.i64_type, exp_field, b.m.get_or_add_const(b.i64_type, '1023'))
	return b.block_instr2(.sub, block, b.i64_type, b.m.get_or_add_const(b.i64_type, '52'), e)
}

// block_load_buffer reloads the digit buffer pointer.
fn (mut b Builder) block_load_buffer(block BlockID, fmt &FloatFmt) ValueID {
	return b.block_instr1(.load, block, b.m.type_store.get_ptr(b.i8_type),
		fmt.buffer_slot)
}

// pair_digits writes count fraction digits from the (mantissa, power)
// pair into the buffer: the mantissa times ten, divided by the power of
// two, yields the next digit exactly. When the mantissa grows past range it
// is shifted right with the power reduced to match, which keeps every
// intermediate within an i64.
fn (mut b Builder) pair_digits(func_id int, entry BlockID, fmt &FloatFmt,
	base int, exit_target BlockID, prefix string) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	loop := b.m.add_block(func_id, '${prefix}_pair_loop')
	renorm := b.m.add_block(func_id, '${prefix}_pair_renorm')
	extract := b.m.add_block(func_id, '${prefix}_pair_extract')
	shift := b.m.add_block(func_id, '${prefix}_pair_shift')
	zero := b.m.add_block(func_id, '${prefix}_pair_zero')
	store := b.m.add_block(func_id, '${prefix}_pair_store')
	b.block_instr1(.jmp, entry, b.void_type, ValueID(loop))

	limit := b.m.get_or_add_const(b.i64_type, '576460752303423488')
	mantissa := b.block_instr1(.load, loop, b.i64_type, fmt.m_slot)
	too_big := b.block_instr2(.ge, loop, b.i1_type, mantissa, limit)
	b.block_instr3(.br, loop, b.void_type, too_big, ValueID(renorm),
		ValueID(extract))
	four := b.m.get_or_add_const(b.i64_type, '4')
	shifted := b.block_instr2(.lshr, renorm, b.i64_type, b.block_instr1(.load,
		renorm, b.i64_type, fmt.m_slot), four)
	b.block_instr2(.store, renorm, b.void_type, shifted, fmt.m_slot)
	old_k := b.block_instr1(.load, renorm, b.i64_type, fmt.k_slot)
	new_k := b.block_instr2(.sub, renorm, b.i64_type, old_k, four)
	b.block_instr2(.store, renorm, b.void_type, new_k, fmt.k_slot)
	b.block_instr1(.jmp, renorm, b.void_type, ValueID(extract))

	ten := b.m.get_or_add_const(b.i64_type, '10')
	prod := b.block_instr2(.mul, extract, b.i64_type, b.block_instr1(.load, extract,
		b.i64_type, fmt.m_slot), ten)
	k := b.block_instr1(.load, extract, b.i64_type, fmt.k_slot)
	sixty_three := b.m.get_or_add_const(b.i64_type, '63')
	shift_ok := b.block_instr2(.le, extract, b.i1_type, k, sixty_three)
	b.block_instr3(.br, extract, b.void_type, shift_ok, ValueID(shift),
		ValueID(zero))
	d := b.block_instr2(.lshr, shift, b.i64_type, prod, k)
	lowered := b.block_instr2(.shl, shift, b.i64_type, d, k)
	rest := b.block_instr2(.sub, shift, b.i64_type, prod, lowered)
	b.block_instr2(.store, shift, b.void_type, rest, fmt.m_slot)
	b.block_instr2(.store, shift, b.void_type, d, fmt.d_slot)
	b.block_instr1(.jmp, shift, b.void_type, ValueID(store))
	zero64 := b.m.get_or_add_const(b.i64_type, '0')
	prod2 := b.block_instr2(.mul, zero, b.i64_type, b.block_instr1(.load, zero,
		b.i64_type, fmt.m_slot), ten)
	b.block_instr2(.store, zero, b.void_type, prod2, fmt.m_slot)
	b.block_instr2(.store, zero, b.void_type, zero64, fmt.d_slot)
	b.block_instr1(.jmp, zero, b.void_type, ValueID(store))

	digit := b.block_instr1(.load, store, b.i64_type, fmt.d_slot)
	char_zero := b.m.get_or_add_const(b.i8_type, '48')
	digit8 := b.block_instr1(.trunc, store, b.i8_type, digit)
	ch := b.block_instr2(.add, store, b.i8_type, digit8, char_zero)
	j := b.block_instr1(.load, store, b.i64_type, fmt.j_slot)
	offset := b.m.get_or_add_const(b.i64_type, int(base).str())
	slot_ptr := b.block_instr2(.add, store, ptr_i8, b.block_instr2(.add, store,
		ptr_i8, b.block_load_buffer(store, fmt), offset), j)
	b.block_instr2(.store, store, b.void_type, ch, slot_ptr)
	one64 := b.m.get_or_add_const(b.i64_type, '1')
	j_next := b.block_instr2(.add, store, b.i64_type, j, one64)
	b.block_instr2(.store, store, b.void_type, j_next, fmt.j_slot)
	twenty_two := b.m.get_or_add_const(b.i64_type, '22')
	more := b.block_instr2(.lt, store, b.i1_type, j_next, twenty_two)
	b.block_instr3(.br, store, b.void_type, more, ValueID(loop),
		ValueID(exit_target))
}

// strip_zeros shortens a candidate while its last digit is a zero,
// stopping at one fraction digit for decimal notation and one digit overall
// for scientific notation.
fn (mut b Builder) strip_zeros(sloop BlockID, sread BlockID, sdec BlockID,
	fmt &FloatFmt, decimal bool, done_target BlockID) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	one64 := b.m.get_or_add_const(b.i64_type, '1')
	l := b.block_instr1(.load, sloop, b.i64_type, fmt.l_slot)
	mut floor := one64
	if decimal {
		lz := b.block_instr1(.load, sloop, b.i64_type, fmt.lz_slot)
		six := b.m.get_or_add_const(b.i64_type, '6')
		floor = b.block_instr2(.add, sloop, b.i64_type, b.block_instr2(.sub, sloop,
			b.i64_type, six, lz), one64)
	}
	above := b.block_instr2(.gt, sloop, b.i1_type, l, floor)
	b.block_instr3(.br, sloop, b.void_type, above, ValueID(sread),
		ValueID(done_target))
	char_zero := b.m.get_or_add_const(b.i8_type, '48')
	l2 := b.block_instr1(.load, sread, b.i64_type, fmt.l_slot)
	mut index := l2
	if decimal {
		lz2 := b.block_instr1(.load, sread, b.i64_type, fmt.lz_slot)
		index = b.block_instr2(.add, sread, b.i64_type, l2, lz2)
	}
	last := b.block_instr2(.sub, sread, b.i64_type, index, one64)
	ptr := b.block_instr2(.add, sread, ptr_i8, b.block_load_buffer(sread, fmt), last)
	ch := b.block_instr1(.load, sread, b.i8_type, ptr)
	is_zero := b.block_instr2(.eq, sread, b.i1_type, ch, char_zero)
	b.block_instr3(.br, sread, b.void_type, is_zero, ValueID(sdec),
		ValueID(done_target))
	l3 := b.block_instr1(.load, sdec, b.i64_type, fmt.l_slot)
	l_next := b.block_instr2(.sub, sdec, b.i64_type, l3, one64)
	b.block_instr2(.store, sdec, b.void_type, l_next, fmt.l_slot)
	b.block_instr1(.jmp, sdec, b.void_type, ValueID(sloop))
}

// decimal_candidate lays out one decimal candidate, rounds it at the
// digit past its end, and offers it as the answer when it reads back as the
// same value; otherwise control continues at the fail target. The text keeps
// one byte before the digits for a minus sign, so positive values start one
// byte into the buffer and negative ones begin at that byte.
fn (mut b Builder) decimal_candidate(func_id int, entry BlockID,
	fmt &FloatFmt, fail_target BlockID, success_target BlockID) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	cb_round := b.m.add_block(func_id, 'cb_round')
	cb_walk := b.m.add_block(func_id, 'cb_walk')
	cb_bump := b.m.add_block(func_id, 'cb_bump')
	cb_carry := b.m.add_block(func_id, 'cb_carry')
	cb_cnext := b.m.add_block(func_id, 'cb_cnext')
	cb_prepend := b.m.add_block(func_id, 'cb_prepend')
	cb_layn := b.m.add_block(func_id, 'cb_layn')
	cb_layp := b.m.add_block(func_id, 'cb_layp')
	cb_dot := b.m.add_block(func_id, 'cb_dot')

	l := b.block_instr1(.load, entry, b.i64_type, fmt.l_slot)
	lz := b.block_instr1(.load, entry, b.i64_type, fmt.lz_slot)
	six := b.m.get_or_add_const(b.i64_type, '6')
	dot := b.block_instr2(.sub, entry, b.i64_type, six, lz)
	b.block_instr2(.store, entry, b.void_type, dot, fmt.dot_slot)
	zero64 := b.m.get_or_add_const(b.i64_type, '0')
	b.block_instr2(.store, entry, b.void_type, zero64, fmt.prep_slot)
	pscr_entry := b.block_load_pscr(entry, fmt)
	char_minus := b.m.get_or_add_const(b.i8_type, '45')
	b.block_instr2(.store, entry, b.void_type, char_minus, pscr_entry)
	src := b.block_instr2(.add, entry, ptr_i8, b.block_load_buffer(entry, fmt), lz)
	one64 := b.m.get_or_add_const(b.i64_type, '1')
	dst := b.block_instr2(.add, entry, ptr_i8, b.block_load_scratch(entry, fmt),
		one64)
	memcpy_ref := b.m.add_value(.func_ref, b.void_type, 'memcpy',
		b.runtime_fn_id('memcpy'))
	b.block_instr4(.call, entry, ptr_i8, memcpy_ref, dst, src, l)
	round_index := b.block_instr2(.add, entry, b.i64_type, lz, l)
	round_ptr := b.block_instr2(.add, entry, ptr_i8, b.block_load_buffer(entry,
		fmt), round_index)
	round_ch := b.block_instr1(.load, entry, b.i8_type, round_ptr)
	char_five := b.m.get_or_add_const(b.i8_type, '53')
	rounds := b.block_instr2(.ge, entry, b.i1_type, round_ch, char_five)
	b.block_instr3(.br, entry, b.void_type, rounds, ValueID(cb_round),
		ValueID(cb_layn))

	// Round up, carrying nines as zeros.
	l2 := b.block_instr1(.load, cb_round, b.i64_type, fmt.l_slot)
	walk_last := b.block_instr2(.sub, cb_round, b.i64_type, l2, one64)
	b.block_instr2(.store, cb_round, b.void_type, walk_last, fmt.j_slot)
	b.block_instr1(.jmp, cb_round, b.void_type, ValueID(cb_walk))
	idx := b.block_instr1(.load, cb_walk, b.i64_type, fmt.j_slot)
	wptr := b.block_instr2(.add, cb_walk, ptr_i8, b.block_instr2(.add, cb_walk,
		ptr_i8, b.block_load_scratch(cb_walk, fmt), one64), idx)
	wch := b.block_instr1(.load, cb_walk, b.i8_type, wptr)
	char_nine := b.m.get_or_add_const(b.i8_type, '57')
	is_nine := b.block_instr2(.eq, cb_walk, b.i1_type, wch, char_nine)
	b.block_instr3(.br, cb_walk, b.void_type, is_nine, ValueID(cb_carry),
		ValueID(cb_bump))
	// The bump reloads the digit it changes.
	idx2 := b.block_instr1(.load, cb_bump, b.i64_type, fmt.j_slot)
	bptr := b.block_instr2(.add, cb_bump, ptr_i8, b.block_instr2(.add, cb_bump,
		ptr_i8, b.block_load_scratch(cb_bump, fmt), one64), idx2)
	bch := b.block_instr1(.load, cb_bump, b.i8_type, bptr)
	bump8 := b.block_instr2(.add, cb_bump, b.i8_type, bch, b.m.get_or_add_const(b.i8_type, '1'))
	b.block_instr2(.store, cb_bump, b.void_type, bump8, bptr)
	b.block_instr1(.jmp, cb_bump, b.void_type, ValueID(cb_layn))
	// The carry reloads its own digit and index.
	idx3 := b.block_instr1(.load, cb_carry, b.i64_type, fmt.j_slot)
	cptr := b.block_instr2(.add, cb_carry, ptr_i8, b.block_instr2(.add, cb_carry,
		ptr_i8, b.block_load_scratch(cb_carry, fmt), one64), idx3)
	char_zero := b.m.get_or_add_const(b.i8_type, '48')
	b.block_instr2(.store, cb_carry, b.void_type, char_zero, cptr)
	at_start := b.block_instr2(.eq, cb_carry, b.i1_type, idx3, zero64)
	b.block_instr3(.br, cb_carry, b.void_type, at_start, ValueID(cb_prepend),
		ValueID(cb_cnext))
	idx4 := b.block_instr1(.load, cb_cnext, b.i64_type, fmt.j_slot)
	idx_next := b.block_instr2(.sub, cb_cnext, b.i64_type, idx4, one64)
	b.block_instr2(.store, cb_cnext, b.void_type, idx_next, fmt.j_slot)
	b.block_instr1(.jmp, cb_cnext, b.void_type, ValueID(cb_walk))

	// A carry out of the first digit grows the number by one place.
	scratch0 := b.block_load_scratch(cb_prepend, fmt)
	head_ptr := b.block_instr2(.add, cb_prepend, ptr_i8, scratch0, zero64)
	char_one := b.m.get_or_add_const(b.i8_type, '49')
	b.block_instr2(.store, cb_prepend, b.void_type, char_one, head_ptr)
	l3 := b.block_instr1(.load, cb_prepend, b.i64_type, fmt.l_slot)
	l3_next := b.block_instr2(.add, cb_prepend, b.i64_type, l3, one64)
	b.block_instr2(.store, cb_prepend, b.void_type, l3_next, fmt.l_slot)
	dot2 := b.block_instr1(.load, cb_prepend, b.i64_type, fmt.dot_slot)
	dot_next := b.block_instr2(.add, cb_prepend, b.i64_type, dot2, one64)
	b.block_instr2(.store, cb_prepend, b.void_type, dot_next, fmt.dot_slot)
	b.block_instr2(.store, cb_prepend, b.void_type, one64, fmt.prep_slot)
	b.block_instr1(.jmp, cb_prepend, b.void_type, ValueID(cb_layp))

	// Lay out the candidate with its decimal point inserted.
	l4 := b.block_instr1(.load, cb_layn, b.i64_type, fmt.l_slot)
	srcn := b.block_instr2(.add, cb_layn, ptr_i8, b.block_load_scratch(cb_layn,
		fmt), one64)
	pscr0 := b.block_load_pscr(cb_layn, fmt)
	digits0 := b.block_instr2(.add, cb_layn, ptr_i8, pscr0, one64)
	b.block_instr4(.call, cb_layn, ptr_i8, memcpy_ref, digits0, srcn, l4)
	b.block_instr1(.jmp, cb_layn, b.void_type, ValueID(cb_dot))
	l5 := b.block_instr1(.load, cb_layp, b.i64_type, fmt.l_slot)
	scratch1 := b.block_load_scratch(cb_layp, fmt)
	pscr1 := b.block_load_pscr(cb_layp, fmt)
	digits1 := b.block_instr2(.add, cb_layp, ptr_i8, pscr1, one64)
	b.block_instr4(.call, cb_layp, ptr_i8, memcpy_ref, digits1, scratch1, l5)
	b.block_instr1(.jmp, cb_layp, b.void_type, ValueID(cb_dot))
	l6 := b.block_instr1(.load, cb_dot, b.i64_type, fmt.l_slot)
	dot3 := b.block_instr1(.load, cb_dot, b.i64_type, fmt.dot_slot)
	tail := b.block_instr2(.sub, cb_dot, b.i64_type, l6, dot3)
	pscr2 := b.block_load_pscr(cb_dot, fmt)
	dot_dst := b.block_instr2(.add, cb_dot, ptr_i8, pscr2, b.block_instr2(.add,
		cb_dot, b.i64_type, dot3, b.m.get_or_add_const(b.i64_type, '2')))
	dot_src := b.block_instr2(.add, cb_dot, ptr_i8, pscr2, b.block_instr2(.add,
		cb_dot, b.i64_type, dot3, one64))
	memmove_ref := b.m.add_value(.func_ref, b.void_type, 'memmove',
		b.runtime_fn_id('memmove'))
	b.block_instr4(.call, cb_dot, ptr_i8, memmove_ref, dot_dst, dot_src, tail)
	char_dot := b.m.get_or_add_const(b.i8_type, '46')
	b.block_instr2(.store, cb_dot, b.void_type, char_dot, dot_src)
	neg := b.block_instr1(.load, cb_dot, b.i64_type, fmt.neg_slot)
	total := b.block_instr2(.add, cb_dot, b.i64_type, l6, one64)
	total_signed := b.block_instr2(.add, cb_dot, b.i64_type, total, neg)
	head := b.block_instr2(.sub, cb_dot, b.i64_type, one64, neg)
	pscr3 := b.block_load_pscr(cb_dot, fmt)
	text := b.block_instr2(.add, cb_dot, ptr_i8, pscr3, head)
	candidate := b.emit_make_string(cb_dot, text, total_signed, 0)
	b.block_instr2(.store, cb_dot, b.void_type, candidate, fmt.cand_slot)
	parser_ref := b.m.add_value(.func_ref, b.f64_type, 'string.f64',
		b.runtime_fn_id('string.f64'))
	parsed := b.block_instr2(.call, cb_dot, b.f64_type, parser_ref, candidate)
	mut ok := parsed
	if fmt.is_f32 {
		narrowed := b.block_instr1(.trunc, cb_dot, b.f32_type, parsed)
		orig := b.block_instr1(.load, cb_dot, b.f32_type, fmt.x_slot)
		ok = b.block_instr2(.eq, cb_dot, b.i1_type, narrowed, orig)
	} else {
		orig := b.block_instr1(.load, cb_dot, b.f64_type, fmt.xf_slot)
		ok = b.block_instr2(.eq, cb_dot, b.i1_type, parsed, orig)
	}
	b.block_instr3(.br, cb_dot, b.void_type, ok, ValueID(success_target),
		ValueID(fail_target))
}

// block_load_scratch reloads the candidate scratch pointer.
fn (mut b Builder) block_load_scratch(block BlockID, fmt &FloatFmt) ValueID {
	return b.block_instr1(.load, block, b.m.type_store.get_ptr(b.i8_type),
		fmt.scratch_slot)
}

// block_load_pscr reloads the candidate text pointer.
fn (mut b Builder) block_load_pscr(block BlockID, fmt &FloatFmt) ValueID {
	return b.block_instr1(.load, block, b.m.type_store.get_ptr(b.i8_type),
		fmt.pscr_slot)
}

// sci_candidate lays out one scientific candidate: a mantissa digit,
// further digits after a dot when present, and a signed exponent. It reads
// back through the parser exactly while the scaling stays within one exact
// power of ten; past that the comparison allows the parser's accumulated
// rounding, which stays far below one digit. The text keeps one byte before
// the digits for a minus sign, so positive values start one byte into the
// buffer and negative ones begin at that byte.
fn (mut b Builder) sci_candidate(func_id int, entry BlockID,
	fmt &FloatFmt, fail_target BlockID, success_target BlockID) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	sb_round := b.m.add_block(func_id, 'sb_round')
	sb_walk := b.m.add_block(func_id, 'sb_walk')
	sb_bump := b.m.add_block(func_id, 'sb_bump')
	sb_carry := b.m.add_block(func_id, 'sb_carry')
	sb_cnext := b.m.add_block(func_id, 'sb_cnext')
	sb_prepend := b.m.add_block(func_id, 'sb_prepend')
	sb_layn := b.m.add_block(func_id, 'sb_layn')
	sb_layp := b.m.add_block(func_id, 'sb_layp')
	sb_strip := b.m.add_block(func_id, 'sb_strip')
	sb_stread := b.m.add_block(func_id, 'sb_stread')
	sb_stdec := b.m.add_block(func_id, 'sb_stdec')
	sb_pick := b.m.add_block(func_id, 'sb_pick')
	sb_dotck := b.m.add_block(func_id, 'sb_dotck')
	sb_dot := b.m.add_block(func_id, 'sb_dot')
	sb_nodot := b.m.add_block(func_id, 'sb_nodot')
	sb_eneg := b.m.add_block(func_id, 'sb_eneg')
	sb_epos := b.m.add_block(func_id, 'sb_epos')
	sb_ewrite := b.m.add_block(func_id, 'sb_ewrite')
	sb_e3 := b.m.add_block(func_id, 'sb_e3')
	sb_e2 := b.m.add_block(func_id, 'sb_e2')
	sb_make := b.m.add_block(func_id, 'sb_make')
	sb_exact := b.m.add_block(func_id, 'sb_exact')
	sb_tol := b.m.add_block(func_id, 'sb_tol')

	l := b.block_instr1(.load, entry, b.i64_type, fmt.l_slot)
	zero64 := b.m.get_or_add_const(b.i64_type, '0')
	b.block_instr2(.store, entry, b.void_type, zero64, fmt.prep_slot)
	one64 := b.m.get_or_add_const(b.i64_type, '1')
	pscr_entry := b.block_load_pscr(entry, fmt)
	char_minus := b.m.get_or_add_const(b.i8_type, '45')
	b.block_instr2(.store, entry, b.void_type, char_minus, pscr_entry)
	scratch0 := b.block_load_scratch(entry, fmt)
	dst := b.block_instr2(.add, entry, ptr_i8, scratch0, one64)
	buffer0 := b.block_load_buffer(entry, fmt)
	memcpy_ref := b.m.add_value(.func_ref, b.void_type, 'memcpy',
		b.runtime_fn_id('memcpy'))
	b.block_instr4(.call, entry, ptr_i8, memcpy_ref, dst, buffer0, l)
	round_ptr := b.block_instr2(.add, entry, ptr_i8, buffer0, l)
	round_ch := b.block_instr1(.load, entry, b.i8_type, round_ptr)
	char_five := b.m.get_or_add_const(b.i8_type, '53')
	rounds := b.block_instr2(.ge, entry, b.i1_type, round_ch, char_five)
	b.block_instr3(.br, entry, b.void_type, rounds, ValueID(sb_round),
		ValueID(sb_strip))

	// Round up, carrying nines as zeros; each step reloads its digit.
	l2 := b.block_instr1(.load, sb_round, b.i64_type, fmt.l_slot)
	walk_last := b.block_instr2(.sub, sb_round, b.i64_type, l2, one64)
	b.block_instr2(.store, sb_round, b.void_type, walk_last, fmt.j_slot)
	b.block_instr1(.jmp, sb_round, b.void_type, ValueID(sb_walk))
	idx := b.block_instr1(.load, sb_walk, b.i64_type, fmt.j_slot)
	wptr := b.block_instr2(.add, sb_walk, ptr_i8, b.block_instr2(.add, sb_walk,
		ptr_i8, b.block_load_scratch(sb_walk, fmt), one64), idx)
	wch := b.block_instr1(.load, sb_walk, b.i8_type, wptr)
	char_nine := b.m.get_or_add_const(b.i8_type, '57')
	is_nine := b.block_instr2(.eq, sb_walk, b.i1_type, wch, char_nine)
	b.block_instr3(.br, sb_walk, b.void_type, is_nine, ValueID(sb_carry),
		ValueID(sb_bump))
	idx2 := b.block_instr1(.load, sb_bump, b.i64_type, fmt.j_slot)
	bptr := b.block_instr2(.add, sb_bump, ptr_i8, b.block_instr2(.add, sb_bump,
		ptr_i8, b.block_load_scratch(sb_bump, fmt), one64), idx2)
	bch := b.block_instr1(.load, sb_bump, b.i8_type, bptr)
	bump8 := b.block_instr2(.add, sb_bump, b.i8_type, bch, b.m.get_or_add_const(b.i8_type, '1'))
	b.block_instr2(.store, sb_bump, b.void_type, bump8, bptr)
	b.block_instr1(.jmp, sb_bump, b.void_type, ValueID(sb_strip))
	idx3 := b.block_instr1(.load, sb_carry, b.i64_type, fmt.j_slot)
	cptr := b.block_instr2(.add, sb_carry, ptr_i8, b.block_instr2(.add, sb_carry,
		ptr_i8, b.block_load_scratch(sb_carry, fmt), one64), idx3)
	char_zero := b.m.get_or_add_const(b.i8_type, '48')
	b.block_instr2(.store, sb_carry, b.void_type, char_zero, cptr)
	at_start := b.block_instr2(.eq, sb_carry, b.i1_type, idx3, zero64)
	b.block_instr3(.br, sb_carry, b.void_type, at_start, ValueID(sb_prepend),
		ValueID(sb_cnext))
	idx4 := b.block_instr1(.load, sb_cnext, b.i64_type, fmt.j_slot)
	idx_next := b.block_instr2(.sub, sb_cnext, b.i64_type, idx4, one64)
	b.block_instr2(.store, sb_cnext, b.void_type, idx_next, fmt.j_slot)
	b.block_instr1(.jmp, sb_cnext, b.void_type, ValueID(sb_walk))

	// A carry out of the first digit shifts the exponent up one place.
	scratch1 := b.block_load_scratch(sb_prepend, fmt)
	head_ptr := b.block_instr2(.add, sb_prepend, ptr_i8, scratch1, zero64)
	char_one := b.m.get_or_add_const(b.i8_type, '49')
	b.block_instr2(.store, sb_prepend, b.void_type, char_one, head_ptr)
	l3 := b.block_instr1(.load, sb_prepend, b.i64_type, fmt.l_slot)
	l3_next := b.block_instr2(.add, sb_prepend, b.i64_type, l3, one64)
	b.block_instr2(.store, sb_prepend, b.void_type, l3_next, fmt.l_slot)
	exp0 := b.block_instr1(.load, sb_prepend, b.i64_type, fmt.dexp_slot)
	exp_next := b.block_instr2(.add, sb_prepend, b.i64_type, exp0, one64)
	b.block_instr2(.store, sb_prepend, b.void_type, exp_next, fmt.dexp_slot)
	b.block_instr2(.store, sb_prepend, b.void_type, one64, fmt.prep_slot)
	b.block_instr1(.jmp, sb_prepend, b.void_type, ValueID(sb_strip))

	// Rounding can leave trailing zeros, which never help a round-trip: the
	// candidate keeps at least one digit, and a carried first digit reads at
	// one further byte than the rest.
	sb_strip_l := b.block_instr1(.load, sb_strip, b.i64_type, fmt.l_slot)
	sb_strip_more := b.block_instr2(.gt, sb_strip, b.i1_type, sb_strip_l, one64)
	b.block_instr3(.br, sb_strip, b.void_type, sb_strip_more, ValueID(sb_stread),
		ValueID(sb_pick))
	sb_stread_l := b.block_instr1(.load, sb_stread, b.i64_type, fmt.l_slot)
	sb_stread_prep := b.block_instr1(.load, sb_stread, b.i64_type, fmt.prep_slot)
	sb_last_idx := b.block_instr2(.sub, sb_stread, b.i64_type, sb_stread_l,
		sb_stread_prep)
	sb_last_ptr := b.block_instr2(.add, sb_stread, ptr_i8, b.block_load_scratch(sb_stread, fmt), sb_last_idx)
	sb_last_ch := b.block_instr1(.load, sb_stread, b.i8_type, sb_last_ptr)
	sb_last_zero := b.block_instr2(.eq, sb_stread, b.i1_type, sb_last_ch, char_zero)
	b.block_instr3(.br, sb_stread, b.void_type, sb_last_zero, ValueID(sb_stdec),
		ValueID(sb_pick))
	sb_stdec_l := b.block_instr1(.load, sb_stdec, b.i64_type, fmt.l_slot)
	sb_stdec_next := b.block_instr2(.sub, sb_stdec, b.i64_type, sb_stdec_l, one64)
	b.block_instr2(.store, sb_stdec, b.void_type, sb_stdec_next, fmt.l_slot)
	b.block_instr1(.jmp, sb_stdec, b.void_type, ValueID(sb_strip))
	sb_pick_prep := b.block_instr1(.load, sb_pick, b.i64_type, fmt.prep_slot)
	sb_pick_grew := b.block_instr2(.ne, sb_pick, b.i1_type, sb_pick_prep, zero64)
	b.block_instr3(.br, sb_pick, b.void_type, sb_pick_grew, ValueID(sb_layp),
		ValueID(sb_layn))

	// Layout: sign byte, first digit, dot, remaining digits.
	l4 := b.block_instr1(.load, sb_layn, b.i64_type, fmt.l_slot)
	srcn := b.block_instr2(.add, sb_layn, ptr_i8, b.block_load_scratch(sb_layn,
		fmt), one64)
	pscr0 := b.block_load_pscr(sb_layn, fmt)
	digits0 := b.block_instr2(.add, sb_layn, ptr_i8, pscr0, one64)
	b.block_instr4(.call, sb_layn, ptr_i8, memcpy_ref, digits0, srcn, l4)
	b.block_instr1(.jmp, sb_layn, b.void_type, ValueID(sb_dotck))
	l5 := b.block_instr1(.load, sb_layp, b.i64_type, fmt.l_slot)
	scratch2 := b.block_load_scratch(sb_layp, fmt)
	pscr1 := b.block_load_pscr(sb_layp, fmt)
	digits1 := b.block_instr2(.add, sb_layp, ptr_i8, pscr1, one64)
	b.block_instr4(.call, sb_layp, ptr_i8, memcpy_ref, digits1, scratch2, l5)
	b.block_instr1(.jmp, sb_layp, b.void_type, ValueID(sb_dotck))
	l6 := b.block_instr1(.load, sb_dotck, b.i64_type, fmt.l_slot)
	two := b.m.get_or_add_const(b.i64_type, '2')
	has_dot := b.block_instr2(.ge, sb_dotck, b.i1_type, l6, two)
	b.block_instr3(.br, sb_dotck, b.void_type, has_dot, ValueID(sb_dot),
		ValueID(sb_nodot))
	l7 := b.block_instr1(.load, sb_dot, b.i64_type, fmt.l_slot)
	tail := b.block_instr2(.sub, sb_dot, b.i64_type, l7, one64)
	pscr2 := b.block_load_pscr(sb_dot, fmt)
	dot_dst := b.block_instr2(.add, sb_dot, ptr_i8, pscr2,
		b.m.get_or_add_const(b.i64_type, '3'))
	dot_src := b.block_instr2(.add, sb_dot, ptr_i8, pscr2, two)
	memmove_ref := b.m.add_value(.func_ref, b.void_type, 'memmove',
		b.runtime_fn_id('memmove'))
	b.block_instr4(.call, sb_dot, ptr_i8, memmove_ref, dot_dst, dot_src, tail)
	char_dot := b.m.get_or_add_const(b.i8_type, '46')
	b.block_instr2(.store, sb_dot, b.void_type, char_dot, dot_src)
	dot_len := b.block_instr2(.add, sb_dot, b.i64_type, l7, one64)
	b.block_instr2(.store, sb_dot, b.void_type, dot_len, fmt.j_slot)
	exp_sign := b.block_instr1(.load, sb_dot, b.i64_type, fmt.dexp_slot)
	is_neg_dot := b.block_instr2(.lt, sb_dot, b.i1_type, exp_sign, zero64)
	b.block_instr3(.br, sb_dot, b.void_type, is_neg_dot, ValueID(sb_eneg),
		ValueID(sb_epos))
	l8 := b.block_instr1(.load, sb_nodot, b.i64_type, fmt.l_slot)
	b.block_instr2(.store, sb_nodot, b.void_type, l8, fmt.j_slot)
	exp_pos0 := b.block_instr1(.load, sb_nodot, b.i64_type, fmt.dexp_slot)
	is_neg_nd := b.block_instr2(.lt, sb_nodot, b.i1_type, exp_pos0, zero64)
	b.block_instr3(.br, sb_nodot, b.void_type, is_neg_nd, ValueID(sb_eneg),
		ValueID(sb_epos))

	// The exponent marker and sign come after the mantissa; the digit count
	// holds the candidate length and the absolute exponent parks in the pair
	// digit slot.
	len_neg := b.block_instr1(.load, sb_eneg, b.i64_type, fmt.j_slot)
	pscrn := b.block_load_pscr(sb_eneg, fmt)
	e_neg_base := b.block_instr2(.add, sb_eneg, ptr_i8, pscrn,
		b.block_instr2(.add, sb_eneg, b.i64_type, len_neg, one64))
	char_e := b.m.get_or_add_const(b.i8_type, '101')
	b.block_instr2(.store, sb_eneg, b.void_type, char_e, e_neg_base)
	sign_neg_ptr := b.block_instr2(.add, sb_eneg, ptr_i8, pscrn,
		b.block_instr2(.add, sb_eneg, b.i64_type, len_neg, two))
	char_minus2 := b.m.get_or_add_const(b.i8_type, '45')
	b.block_instr2(.store, sb_eneg, b.void_type, char_minus2, sign_neg_ptr)
	exp_neg := b.block_instr1(.load, sb_eneg, b.i64_type, fmt.dexp_slot)
	abs_neg := b.block_instr2(.sub, sb_eneg, b.i64_type, zero64, exp_neg)
	b.block_instr2(.store, sb_eneg, b.void_type, abs_neg, fmt.d_slot)
	b.block_instr1(.jmp, sb_eneg, b.void_type, ValueID(sb_ewrite))
	len_pos := b.block_instr1(.load, sb_epos, b.i64_type, fmt.j_slot)
	pscrp := b.block_load_pscr(sb_epos, fmt)
	e_pos_base := b.block_instr2(.add, sb_epos, ptr_i8, pscrp,
		b.block_instr2(.add, sb_epos, b.i64_type, len_pos, one64))
	b.block_instr2(.store, sb_epos, b.void_type, char_e, e_pos_base)
	sign_pos_ptr := b.block_instr2(.add, sb_epos, ptr_i8, pscrp,
		b.block_instr2(.add, sb_epos, b.i64_type, len_pos, two))
	char_plus := b.m.get_or_add_const(b.i8_type, '43')
	b.block_instr2(.store, sb_epos, b.void_type, char_plus, sign_pos_ptr)
	exp_posv := b.block_instr1(.load, sb_epos, b.i64_type, fmt.dexp_slot)
	b.block_instr2(.store, sb_epos, b.void_type, exp_posv, fmt.d_slot)
	b.block_instr1(.jmp, sb_epos, b.void_type, ValueID(sb_ewrite))

	// Two exponent digits, or three once past a hundred.
	ae := b.block_instr1(.load, sb_ewrite, b.i64_type, fmt.d_slot)
	hundred := b.m.get_or_add_const(b.i64_type, '100')
	big_exp := b.block_instr2(.ge, sb_ewrite, b.i1_type, ae, hundred)
	b.block_instr3(.br, sb_ewrite, b.void_type, big_exp, ValueID(sb_e3),
		ValueID(sb_e2))
	ae3 := b.block_instr1(.load, sb_e3, b.i64_type, fmt.d_slot)
	len3 := b.block_instr1(.load, sb_e3, b.i64_type, fmt.j_slot)
	d3_1 := b.block_instr2(.sdiv, sb_e3, b.i64_type, ae3, hundred)
	rem3 := b.block_instr2(.srem, sb_e3, b.i64_type, ae3, hundred)
	ten := b.m.get_or_add_const(b.i64_type, '10')
	d3_2 := b.block_instr2(.sdiv, sb_e3, b.i64_type, rem3, ten)
	d3_3 := b.block_instr2(.srem, sb_e3, b.i64_type, rem3, ten)
	pscr3 := b.block_load_pscr(sb_e3, fmt)
	b.put_digit(sb_e3, pscr3, b.block_instr2(.add, sb_e3, b.i64_type, len3,
		b.m.get_or_add_const(b.i64_type, '3')), d3_1)
	b.put_digit(sb_e3, pscr3, b.block_instr2(.add, sb_e3, b.i64_type, len3,
		b.m.get_or_add_const(b.i64_type, '4')), d3_2)
	b.put_digit(sb_e3, pscr3, b.block_instr2(.add, sb_e3, b.i64_type, len3,
		b.m.get_or_add_const(b.i64_type, '5')), d3_3)
	total3 := b.block_instr2(.add, sb_e3, b.i64_type, len3, b.m.get_or_add_const(b.i64_type, '5'))
	b.block_instr2(.store, sb_e3, b.void_type, total3, fmt.j_slot)
	b.block_instr1(.jmp, sb_e3, b.void_type, ValueID(sb_make))
	ae2 := b.block_instr1(.load, sb_e2, b.i64_type, fmt.d_slot)
	len2 := b.block_instr1(.load, sb_e2, b.i64_type, fmt.j_slot)
	d2_1 := b.block_instr2(.sdiv, sb_e2, b.i64_type, ae2, ten)
	d2_2 := b.block_instr2(.srem, sb_e2, b.i64_type, ae2, ten)
	pscr4 := b.block_load_pscr(sb_e2, fmt)
	b.put_digit(sb_e2, pscr4, b.block_instr2(.add, sb_e2, b.i64_type, len2,
		b.m.get_or_add_const(b.i64_type, '3')), d2_1)
	b.put_digit(sb_e2, pscr4, b.block_instr2(.add, sb_e2, b.i64_type, len2,
		b.m.get_or_add_const(b.i64_type, '4')), d2_2)
	total2 := b.block_instr2(.add, sb_e2, b.i64_type, len2, b.m.get_or_add_const(b.i64_type, '4'))
	b.block_instr2(.store, sb_e2, b.void_type, total2, fmt.j_slot)
	b.block_instr1(.jmp, sb_e2, b.void_type, ValueID(sb_make))

	// The parse comes back exactly while the scaling stays within one exact
	// power of ten; past that the parser's accumulated rounding is allowed,
	// which stays far below one digit.
	l_cur := b.block_instr1(.load, sb_make, b.i64_type, fmt.l_slot)
	total := b.block_instr1(.load, sb_make, b.i64_type, fmt.j_slot)
	neg := b.block_instr1(.load, sb_make, b.i64_type, fmt.neg_slot)
	total_signed := b.block_instr2(.add, sb_make, b.i64_type, total, neg)
	head := b.block_instr2(.sub, sb_make, b.i64_type, one64, neg)
	pscr5 := b.block_load_pscr(sb_make, fmt)
	text := b.block_instr2(.add, sb_make, ptr_i8, pscr5, head)
	candidate := b.emit_make_string(sb_make, text, total_signed, 0)
	b.block_instr2(.store, sb_make, b.void_type, candidate, fmt.cand_slot)
	parser_ref := b.m.add_value(.func_ref, b.f64_type, 'string.f64',
		b.runtime_fn_id('string.f64'))
	parsed := b.block_instr2(.call, sb_make, b.f64_type, parser_ref, candidate)
	if fmt.is_f32 {
		narrowed := b.block_instr1(.trunc, sb_make, b.f32_type, parsed)
		orig := b.block_instr1(.load, sb_make, b.f32_type, fmt.x_slot)
		ok32 := b.block_instr2(.eq, sb_make, b.i1_type, narrowed, orig)
		b.block_instr3(.br, sb_make, b.void_type, ok32, ValueID(success_target),
			ValueID(fail_target))
	} else {
		exp_cur := b.block_instr1(.load, sb_make, b.i64_type, fmt.dexp_slot)
		shifted_digits := b.block_instr2(.sub, sb_make, b.i64_type, l_cur, one64)
		scale := b.block_instr2(.sub, sb_make, b.i64_type, exp_cur, shifted_digits)
		twenty_two := b.m.get_or_add_const(b.i64_type, '22')
		within := b.block_instr2(.le, sb_make, b.i1_type, scale, twenty_two)
		minus_twenty_two := b.m.get_or_add_const(b.i64_type, '-22')
		not_below := b.block_instr2(.ge, sb_make, b.i1_type, scale, minus_twenty_two)
		exact_scale := b.block_instr2(.and_, sb_make, b.i1_type, within, not_below)
		b.block_instr3(.br, sb_make, b.void_type, exact_scale, ValueID(sb_exact),
			ValueID(sb_tol))
	}
	ok_exact := b.block_instr2(.eq, sb_exact, b.i1_type, parsed,
		b.block_instr1(.load, sb_exact, b.f64_type, fmt.xf_slot))
	b.block_instr3(.br, sb_exact, b.void_type, ok_exact, ValueID(success_target),
		ValueID(fail_target))
	sign_clear := b.m.get_or_add_const(b.i64_type, '9223372036854775807')
	diff := b.block_instr2(.sub, sb_tol, b.f64_type, parsed,
		b.block_instr1(.load, sb_tol, b.f64_type, fmt.xf_slot))
	diff_bits := b.block_instr1(.bitcast, sb_tol, b.i64_type, diff)
	adiff_bits := b.block_instr2(.and_, sb_tol, b.i64_type, diff_bits, sign_clear)
	adiff := b.block_instr1(.bitcast, sb_tol, b.f64_type, adiff_bits)
	x_bits := b.block_instr1(.bitcast, sb_tol, b.i64_type, b.block_instr1(.load,
		sb_tol, b.f64_type, fmt.xf_slot))
	ax_bits := b.block_instr2(.and_, sb_tol, b.i64_type, x_bits, sign_clear)
	ax := b.block_instr1(.bitcast, sb_tol, b.f64_type, ax_bits)
	tolerance := b.m.get_or_add_const(b.f64_type, '8.881784197001252e-16')
	tol := b.block_instr2(.mul, sb_tol, b.f64_type, ax, tolerance)
	ok_tol := b.block_instr2(.le, sb_tol, b.i1_type, adiff, tol)
	b.block_instr3(.br, sb_tol, b.void_type, ok_tol, ValueID(success_target),
		ValueID(fail_target))
}

// put_digit writes one exponent digit as its character.
fn (mut b Builder) put_digit(block BlockID, pscr ValueID, index ValueID,
	digit ValueID) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	char_zero := b.m.get_or_add_const(b.i8_type, '48')
	ptr := b.block_instr2(.add, block, ptr_i8, pscr, index)
	digit8 := b.block_instr1(.trunc, block, b.i8_type, digit)
	ch := b.block_instr2(.add, block, b.i8_type, digit8, char_zero)
	b.block_instr2(.store, block, b.void_type, ch, ptr)
}

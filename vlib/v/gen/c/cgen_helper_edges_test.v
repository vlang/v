module c

import strings
import v.flat

fn test_che_c_literal_escape_keeps_utf8_whole_across_literal_splits() {
	mut short := strings.Builder{}
	c_literal_escape_into(mut short, 'plain')
	assert short.str() == 'plain'
	// A literal body is ASCII only, so non-ASCII bytes become octal escapes.
	mut non_ascii := strings.Builder{}
	c_literal_escape_into(mut non_ascii, 'é')
	assert non_ascii.str() == '\\303\\251'
	// A long payload continues in an adjacent literal on its own line.
	mut long_ascii := strings.Builder{}
	c_literal_escape_into(mut long_ascii, 'a'.repeat(600))
	text := long_ascii.str()
	assert text.contains('"\n"')
	assert text.replace('"\n"', '').len == 600
	// The split moves back to the start of a UTF-8 code point instead of cutting it.
	mut boundary := strings.Builder{}
	c_literal_escape_into(mut boundary, 'a'.repeat(511) + 'é' + 'b'.repeat(10))
	split := boundary.str()
	assert split.starts_with('a'.repeat(511) + '"\n"'), split.len.str()
	assert split.ends_with('\\303\\251' + 'b'.repeat(10))
}

fn test_che_cross_condition_parentheses() {
	assert cross_cond_strip_outer_parens('') == ''
	assert cross_cond_strip_outer_parens(' ( a ) ') == 'a'
	assert cross_cond_strip_outer_parens('((a || b))') == 'a || b'
	// Only parentheses that wrap the whole condition are removed.
	assert cross_cond_strip_outer_parens('(a) && (b)') == '(a) && (b)'
	assert cross_cond_top_level_index('a && b', '&&') or { -1 } == 2
	assert cross_cond_top_level_index('(a && b) || c', '&&') == none
	assert cross_cond_top_level_index('(a && b) || c', '||') or { -1 } == 9
	assert cross_cond_top_level_index('a', '&&') == none
	assert combined_c_condition('', 'x') == 'x'
	assert combined_c_condition('x', '') == 'x'
	assert combined_c_condition('a', 'b') == '(a && b)'
}

fn test_che_merge_libc_variants_round_trips_each_side() {
	headerless := 'int a;\n#if defined(X)\nint x;\n#endif\nint shared;\n'
	headers := 'int a;\nint y;\nint shared;\n'
	merged := merge_libc_variants(headerless, headers)
	assert merged.starts_with(headerless_libc_prologue)
	assert merged.count('int shared;') == 1
	assert merged.contains('int x;')
	assert merged.contains('int y;')
	assert libc_variant_source(merged, true) == headerless.trim_right('\n')
	assert libc_variant_source(merged, false) == headers.trim_right('\n')
	// Identical inputs need no guards at all.
	assert merge_libc_variants(headerless, headerless) == headerless_libc_prologue + headerless
}

fn test_che_c_preprocessor_units_keeps_continued_lines_and_comments() {
	assert c_preprocessor_units('a\nb\n') == ['a\n', 'b\n']
	assert c_preprocessor_units('a\nb') == ['a\n', 'b']
	// A line continued with a backslash stays with the line it continues.
	assert c_preprocessor_units('a \\\nb\nc\n') == ['a \\\nb\n', 'c\n']
	// So does a block comment spanning lines.
	assert c_preprocessor_units('a /* x\ny */ b\nc\n') == ['a /* x\ny */ b\n', 'c\n']
	// An escaped quote does not end a string early.
	assert c_preprocessor_units('s := "a\\"b"\nc\n') == ['s := "a\\"b"\n', 'c\n']
}

fn test_che_conditional_directive_kind_classifies_units() {
	assert c_conditional_directive_kind('#if X') == 1
	assert c_conditional_directive_kind('  #ifdef Y') == 1
	assert c_conditional_directive_kind('#ifndef Z') == 1
	assert c_conditional_directive_kind('#endif') == -1
	assert c_conditional_directive_kind('#else') == 2
	assert c_conditional_directive_kind('#elif defined(A)') == 2
	assert c_conditional_directive_kind('#elifdef A') == 2
	assert c_conditional_directive_kind('#define A 1') == 0
	assert c_conditional_directive_kind('int x;') == 0
	assert c_conditional_directive_kind('#') == 0
}

fn test_che_longest_increasing_anchor_run_keeps_order() {
	assert longest_increasing_anchor_run([]) == []
	assert longest_increasing_anchor_run([[0, 0]!]) == [[0, 0]!]
	assert longest_increasing_anchor_run([[1, 1]!, [2, 3]!, [3, 2]!, [4, 4]!]) == [
		[1, 1]!,
		[3, 2]!,
		[4, 4]!,
	]
}

fn test_che_libc_variant_side_balance_reports_direction() {
	ok, back := libc_variant_side_balance([], 0, 0)
	assert ok
	assert !back
	balanced, _ := libc_variant_side_balance([i8(1), -1], 0, 2)
	assert balanced
	nested, _ := libc_variant_side_balance([i8(1), 2, -1], 0, 3)
	assert nested
	// A run that closes a block opened before it has to grow backwards.
	closes, closes_back := libc_variant_side_balance([i8(-1)], 0, 1)
	assert !closes
	assert closes_back
	else_continues, else_back := libc_variant_side_balance([i8(2)], 0, 1)
	assert !else_continues
	assert else_back
	// A run that opens a block has to grow forwards.
	opens, opens_back := libc_variant_side_balance([i8(1)], 0, 1)
	assert !opens
	assert !opens_back
}

fn test_che_c_header_guard_name() {
	assert c_header_guard_name('#ifndef FOO_H\n#define FOO_H\nint x;\n#endif\n') == 'FOO_H'
	assert c_header_guard_name('#ifndef FOO_H\n#define FOO_H 1\n') == 'FOO_H'
	assert c_header_guard_name('int x;\n#ifndef FOO_H\n#define FOO_H\n') == 'FOO_H'
	comment_first := '/*\n#ifndef NOT_A_GUARD\n*/\n#ifndef FOO_H\n#define FOO_H\n'
	assert c_header_guard_name(comment_first) == 'FOO_H'
	assert c_header_guard_name('#ifndef FOO_H\n#define BAR\n') == ''
	assert c_header_guard_name('#define FOO_H\n') == ''
	assert c_header_guard_name('#ifndef FOO_H\n') == ''
	assert c_header_guard_name('int x;\n') == ''
}

fn test_che_continued_line_helpers() {
	assert c_line_has_continuation('x \\')
	assert c_line_has_continuation('x \\  \t')
	assert !c_line_has_continuation('x')
	assert !c_line_has_continuation('x \\\\ y')
	assert c_join_continued_lines('a \\\nb\nc') == ['a b', 'c']
	assert c_join_continued_lines('a\nb') == ['a', 'b']
}

fn test_che_reflection_escaping_and_classification() {
	assert reflection_c_string('a"b\\c\nd\te\r') == 'a\\"b\\\\c\\nd\\te\\r'
	assert reflection_short_type_name('foo.bar.Baz') == 'Baz'
	assert reflection_short_type_name('Baz') == 'Baz'
	assert reflection_is_integer('42')
	assert reflection_is_integer('+7')
	assert reflection_is_integer('-13')
	assert !reflection_is_integer('')
	assert !reflection_is_integer('-')
	assert !reflection_is_integer('1.5')
	assert !reflection_is_integer('0x10')
	assert reflection_empty_array('int') == 'array_new(sizeof(int), 0, 0)'
	assert reflection_string_array([]string{}) == 'array_new(sizeof(string), 0, 0)'
	escaped_values := 'new_array_from_c_array(2, 2, sizeof(string), (string[]){_S("a"), _S("b\\"")})'
	assert reflection_string_array(['a', 'b"']) == escaped_values
	plain := reflection_attribute_info('deprecated')
	assert plain.name == 'deprecated'
	assert !plain.has_arg
	assert plain.kind == 0
	integer := reflection_attribute_info('foo: 12')
	assert integer.name == 'foo'
	assert integer.has_arg
	assert integer.arg == '12'
	assert integer.kind == 2
	boolean := reflection_attribute_info('foo: true')
	assert boolean.arg == 'true'
	assert boolean.kind == 3
	quoted := reflection_attribute_info("foo: 'bar'")
	assert quoted.arg == 'bar'
	assert quoted.kind == 1
	raw := reflection_attribute_info('foo: r"bar"')
	assert raw.arg == 'bar'
	assert raw.kind == 1
	float_arg := reflection_attribute_info('foo: 1.5')
	assert float_arg.arg == '1.5'
	assert float_arg.kind == 0
}

fn test_che_shared_generic_argument_split() {
	assert shared_generic_matching_bracket('a[b[c]d]e', 1) == 7
	assert shared_generic_matching_bracket('a[b]c', 1) == 3
	assert shared_generic_matching_bracket('abc', 1) == 3
	assert shared_split_generic_args('int, string') == ['int', 'string']
	assert shared_split_generic_args('map[string]int, []Foo[Bar]') == [
		'map[string]int',
		'[]Foo[Bar]',
	]
}

fn test_che_string_interp_format_parsing() {
	plain := parse_string_interp_format('')
	assert plain.width == 0
	assert plain.precision == 0
	assert !plain.has_precision
	assert plain.verb == 0
	assert !plain.left
	assert !plain.zero
	width := parse_string_interp_format('5')
	assert width.width == 5
	assert width.verb == 0
	padded := parse_string_interp_format('05d')
	assert padded.zero
	assert padded.width == 5
	assert padded.verb == `d`
	left := parse_string_interp_format('-10s')
	assert left.left
	assert left.width == 10
	assert left.verb == `s`
	precise := parse_string_interp_format('.2f')
	assert precise.has_precision
	assert precise.precision == 2
	assert precise.verb == `f`
	combined := parse_string_interp_format('08.3f')
	assert combined.zero
	assert combined.width == 8
	assert combined.precision == 3
	assert combined.verb == `f`
	assert is_string_interp_float_type(flat.source_type_f32)
	assert !is_string_interp_float_type(flat.source_type_int)
	assert is_string_interp_signed_int_type(flat.source_type_i32)
	assert !is_string_interp_signed_int_type(flat.source_type_u32)
	assert is_string_interp_unsigned_int_type(flat.source_type_u64)
	assert !is_string_interp_unsigned_int_type(flat.source_type_string)
	assert is_string_interp_char_code_type(flat.source_type_rune)
	assert !is_string_interp_char_code_type(flat.source_type_string)
}

fn test_che_width_helpers_match_the_portable_integer_abi() {
	assert width_op(.plus) == 'VBI_ADD'
	assert width_op(.minus) == 'VBI_SUB'
	assert width_op(.mul) == 'VBI_MUL'
	assert width_op(.div) == 'VBI_DIV'
	assert width_op(.mod) == 'VBI_MOD'
	assert width_op(.amp) == 'VBI_AND'
	assert width_op(.pipe) == 'VBI_OR'
	assert width_op(.xor) == 'VBI_XOR'
	assert width_op(.left_shift) == 'VBI_SHL'
	assert width_op(.right_shift) == 'VBI_SHR'
	assert width_op(.right_shift_unsigned) == 'VBI_USHR'
	assert width_op(.eq) == ''
	assert width_scalar('x', 32, true) == '((__v_i32)vbi_signed((u64)(x), 32))'
	assert width_scalar('x', 8, false) == '((__v_u8)((u64)(x) & vbi_mask(8)))'
	assert width_literal('255', 8, false) or { panic('none') } == '((__v_u8)255ULL)'
	assert width_literal('127', 8, true) or { panic('none') } == '((__v_i8)127ULL)'
	assert width_literal('-1', 8, true) or { panic('none') } == '((__v_i8)(-1LL))'
	assert width_literal('1', 64, false) or { panic('none') } == '((__v_u64){{1ULL}})'
	assert width_literal('1', 128, false) or { panic('none') } == '((__v_u128){{1ULL}})'
	assert width_literal('256', 8, false) == none
	assert width_literal('x', 8, false) == none
	code32, arg32 := width_words('tmp', 'x', 32, false)
	assert code32 == 'u64 tmp_in = (u64)(x) & vbi_mask(32); '
	assert arg32 == '&tmp_in'
	code128, arg128 := width_words('tmp', 'x', 128, true)
	assert code128 == 'u128 tmp_v = __v_u128_from_i128(x); ' +
		'u64 tmp_in[2] = {__v_u128_to_u64(tmp_v), __v_u128_to_u64(__v_u128_shr(tmp_v, 64))}; '
	assert arg128 == 'tmp_in'
	code256, arg256 := width_words('tmp', 'x', 256, false)
	assert code256 == '__v_u256 tmp_in = x; '
	assert arg256 == 'tmp_in.d'
}

fn test_che_int128_operator_helpers() {
	assert int128_helper(true, 'add') == '__v_i128_add'
	assert int128_helper(false, 'add') == '__v_u128_add'
	assert int128_infix_helper(.plus, true) or { panic('none') } == '__v_i128_add'
	assert int128_infix_helper(.mod, false) or { panic('none') } == '__v_u128_rem'
	assert int128_infix_helper(.ge, true) or { panic('none') } == '__v_i128_ge'
	assert int128_infix_helper(.left_shift, true) == none
	assert int128_infix_helper(.logical_and, true) == none
	assert int128_assign_base_op(.plus_assign) or { panic('none') } == flat.Op.plus
	assert int128_assign_base_op(.xor_assign) or { panic('none') } == flat.Op.xor
	unsigned_assign := int128_assign_base_op(.right_shift_unsigned_assign) or { panic('none') }
	assert unsigned_assign == flat.Op.right_shift_unsigned
	assert int128_assign_base_op(.assign) == none
}

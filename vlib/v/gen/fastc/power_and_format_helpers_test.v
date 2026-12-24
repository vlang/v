module fastc

import v.flat
import v.pref
import v.scanner
import v.token

fn empty_power_parser() Parser {
	prefs := pref.new_preferences()
	return Parser{
		prefs: prefs
		s:     scanner.new_scanner(prefs, .normal)
	}
}

fn power_token(kind token.Token) FastcExpressionToken {
	return FastcExpressionToken{
		tok: kind
	}
}

fn power_number(literal string) FastcExpressionToken {
	return FastcExpressionToken{
		tok: .number
		lit: literal
	}
}

fn power_token_kinds(tokens []FastcExpressionToken) []token.Token {
	return tokens.map(it.tok)
}

fn parsed_float_format(spec string) FastcFloatFormat {
	return fastc_float_interpolation_format(spec) or { FastcFloatFormat{ width: -1 } }
}

fn test_fastc_float_format_helper_registers_both_forms_once() {
	prefs := pref.new_preferences()
	mut g := Parser{
		prefs: prefs
		s:     scanner.new_scanner(prefs, .normal)
	}
	// Whichever form is asked for first registers both prototypes once.
	assert g.fastc_float_format_helper(false) == 'v_fastc_f64_trimmed'
	assert g.fastc_float_format_helper(true) == 'v_fastc_f64_fixed'
	assert g.fastc_float_format_helper(false) == 'v_fastc_f64_trimmed'
	assert g.spawn_helpers.len == 1
	assert g.spawn_helpers['v_fastc_f64_trimmed'] == fastc_float_format_c
	prototypes := g.protos.str()
	assert prototypes.count('string v_fastc_f64_fixed(double x, int precision);') == 1
	assert prototypes.count('string v_fastc_f64_trimmed(double x, int precision);') == 1
}

fn test_fastc_temporary_names_avoid_locals_and_prefixed_c_names() {
	prefs := pref.new_preferences()
	mut g := Parser{
		prefs:                  prefs
		s:                      scanner.new_scanner(prefs, .normal)
		locals:                 {
			'__vf_collection_source': FastcLocal{}
		}
		fastc_prefixed_c_names: ['__vf_mapped_source']
	}
	// A local occupying a namespace moves to the next suffix; an unrelated kind
	// keeps the plain name, and a reserved `__vf_` C name moves too.
	assert g.temporary_namespace('collection') == '__vf_collection_1'
	assert g.temporary_namespace('range_start') == '__vf_range_start'
	assert g.temporary_namespace('mapped') == '__vf_mapped_1'
	// temporaries are numbered once per parser, whatever their kind.
	first := g.temporary_name('left')
	second := g.temporary_name('right')
	assert first == '__v0'
	assert second == '__v1'
}

fn test_fastc_power_matching_delimiters_handle_nesting_and_unbalanced_input() {
	tokens := [power_token(.lpar), power_token(.name), power_token(.rpar), power_token(.lsbr),
		power_token(.number), power_token(.rsbr)]
	assert fastc_power_matching_open(tokens, 2) == 0
	assert fastc_power_matching_open(tokens, 5) == 3
	assert fastc_power_matching_close(tokens, 0) == 2
	assert fastc_power_matching_close(tokens, 3) == 5
	// A token that is not a closer has no opening partner, and an unclosed
	// group has no closing one.
	assert fastc_power_matching_open(tokens, 1) == -1
	assert fastc_power_matching_close([power_token(.lpar), power_token(.name)], 0) == -1
	assert fastc_power_matching_open([power_token(.rpar), power_token(.name)], 0) == -1
}

fn test_fastc_power_operand_delimiters_follow_prefixes_suffixes_and_grouping() {
	// a ** b
	plain := [power_token(.name), power_token(.power), power_token(.name)]
	assert fastc_power_left_operand_start(plain, 1) == 0
	assert fastc_power_right_operand_end(plain, 1) == 3
	// a.b ** c: a member access is one operand.
	member := [power_token(.name), power_token(.dot), power_token(.name), power_token(.power),
		power_token(.name)]
	assert fastc_power_left_operand_start(member, 3) == 0
	// f(x) ** y and a[0] ** b: a call or index continues the operand to the left.
	call := [power_token(.name), power_token(.lpar), power_token(.name), power_token(.rpar),
		power_token(.power), power_token(.name)]
	assert fastc_power_left_operand_start(call, 4) == 0
	index := [power_token(.name), power_token(.lsbr), power_token(.number), power_token(.rsbr),
		power_token(.power), power_token(.number)]
	assert fastc_power_left_operand_start(index, 4) == 0
	// (a + b) ** c: the parenthesized group is the left operand.
	grouped := [power_token(.lpar), power_token(.name), power_token(.plus), power_token(.name),
		power_token(.rpar), power_token(.power), power_token(.name)]
	assert fastc_power_left_operand_start(grouped, 5) == 0
	assert fastc_power_right_operand_end(grouped, 5) == 7
	// -a ** b: a minus is not part of the operand; it applies to the result.
	dash := [power_token(.minus), power_token(.name), power_token(.power), power_token(.name)]
	assert fastc_power_left_operand_start(dash, 2) == 1
	// *a ** b: a prefix dereference is part of the operand.
	deref := [power_token(.mul), power_token(.name), power_token(.power), power_token(.name)]
	assert fastc_power_left_operand_start(deref, 2) == 0
	// A right operand keeps its prefix operators, suffixes and a following **.
	prefixed := [power_token(.name), power_token(.power), power_token(.minus), power_token(.name)]
	assert fastc_power_right_operand_end(prefixed, 1) == 4
	suffixed := [power_token(.name), power_token(.power), power_token(.name), power_token(.lpar),
		power_token(.name), power_token(.rpar), power_token(.dot), power_token(.name),
		power_token(.not)]
	assert fastc_power_right_operand_end(suffixed, 1) == 9
	right_assoc := [power_token(.name), power_token(.power), power_token(.name), power_token(.power),
		power_token(.name)]
	assert fastc_power_right_operand_end(right_assoc, 1) == 5
	assert fastc_power_right_operand_end(right_assoc, 3) == 5
	// Nothing can start a left operand after `+`; nothing follows a trailing prefix.
	assert fastc_power_left_operand_start([power_token(.plus), power_token(.power), power_token(.name)], 1) == -1
	assert fastc_power_right_operand_end([power_token(.name), power_token(.power), power_token(.plus)], 1) == -1
}

fn test_fastc_folded_integer_power_covers_signs_parens_and_overflow() {
	assert fastc_folded_integer_power([power_number('2')], [power_number('10')]) or { -1 } == 1024
	assert fastc_folded_integer_power([power_number('5')], [power_number('0')]) or { -1 } == 1
	// Parenthesized literals count once the group is a single operand.
	assert fastc_folded_integer_power([power_token(.lpar), power_number('2'), power_token(.rpar)], [power_number('3')]) or { -1 } == 8
	// A negative exponent gives the C helper's value: 0 for |base| > 1, 1 for 1,
	// and no single literal token for 0 ** -1.
	assert fastc_folded_integer_power([power_number('2')], [power_token(.minus), power_number('1')]) or { -1 } == 0
	assert fastc_folded_integer_power([power_number('1')], [power_token(.minus), power_number('1')]) or { -1 } == 1
	assert fastc_folded_integer_power([power_number('0')], [power_token(.minus), power_number('1')]) or { -1 } == -1
	// Short circuits: base 0 and 1 stop immediately.
	assert fastc_folded_integer_power([power_number('1')], [power_number('1000000000')]) or {
		-1
	} == 1
	assert fastc_folded_integer_power([power_number('0')], [power_number('1000000000')]) or {
		-1
	} == 0
	// 2 ** 62 fits an i64, 2 ** 63 does not.
	assert fastc_folded_integer_power([power_number('2')], [power_number('62')]) or {
		-1
	} == 4611686018427387904
	assert fastc_folded_integer_power([power_number('2')], [power_number('63')]) or { -1 } == -1
	assert fastc_folded_integer_power([power_number('9223372036854775807')], [power_number('2')]) or {
		-1
	} == -1
	// Only an optionally signed integer literal folds.
	assert fastc_folded_integer_power([power_token(.name)], [power_number('2')]) or { -1 } == -1
	assert fastc_folded_integer_power([power_number('2')], [power_number('3'), power_number('4')]) or { -1 } == -1
}

fn test_fastc_fold_integer_powers_replaces_each_power_with_one_literal() {
	// 2 ** 3 ** 2 groups to the right: 2 ** (3 ** 2) = 512.
	folded := fastc_fold_integer_powers([power_number('2'), power_token(.power), power_number('3'),
		power_token(.power), power_number('2')]) or { panic('not folded') }
	assert folded.len == 1
	assert folded[0].tok == .number
	assert folded[0].lit == '512'
	// A power beside other tokens keeps its neighbours.
	mixed := fastc_fold_integer_powers([power_number('2'), power_token(.power), power_number('3'),
		power_token(.plus), power_token(.name)]) or { panic('not folded') }
	assert power_token_kinds(mixed) == [token.Token.number, .plus, .name]
	assert mixed[0].lit == '8'
	// A non-literal operand makes the whole fold fail.
	assert fastc_fold_integer_powers([power_token(.name), power_token(.power), power_number('2')]) or { []FastcExpressionToken{} }.len == 0
}

fn test_fastc_lower_power_expressions_folds_literals_and_splits_double_deref() {
	g := empty_power_parser()
	// Folding needs no parser context: the literal becomes one atom.
	folded := g.lower_power_expressions([power_number('2'), power_token(.power), power_number('3'),
		power_token(.power), power_number('2')]) or { panic('not lowered') }
	assert power_token_kinds(folded) == [token.Token.number]
	assert folded[0].lit == '512'
	with_neighbours := g.lower_power_expressions([power_number('2'), power_token(.power),
		power_number('3'), power_token(.plus), power_number('4')]) or { panic('not lowered') }
	assert power_token_kinds(with_neighbours) == [token.Token.number, .plus, .number]
	assert with_neighbours[0].lit == '8'
	// `**p` is a double dereference, not a power.
	deref := g.lower_power_expressions([power_token(.power), power_token(.name)]) or {
		panic('not lowered')
	}
	assert power_token_kinds(deref) == [token.Token.mul, .mul, .name]
	assert deref[0].lit == '*'
}

fn test_fastc_is_integer_literal_token_accepts_only_integer_numbers() {
	for literal in ['0', '42', '1_000', '0x10', '0b101', '0o17'] {
		assert fastc_is_integer_literal_token(power_number(literal)), literal
	}
	for literal in ['', '1.5', '1e3', '0.0'] {
		assert !fastc_is_integer_literal_token(power_number(literal)), literal
	}
	assert !fastc_is_integer_literal_token(power_token(.name))
}

fn test_fastc_float_interpolation_format_accepts_only_static_decimal_specs() {
	valid := {
		'.1':    FastcFloatFormat{ precision: 1 }
		'.0':    FastcFloatFormat{}
		'8.2':   FastcFloatFormat{ width: 8, precision: 2 }
		'-8.2':  FastcFloatFormat{ width: 8, left_align: true, precision: 2 }
		'.2f':   FastcFloatFormat{ precision: 2, fixed: true }
		'-8.2f': FastcFloatFormat{ width: 8, left_align: true, precision: 2, fixed: true }
		'-.2':   FastcFloatFormat{ left_align: true, precision: 2 }
	}
	for spec, expected in valid {
		actual := fastc_float_interpolation_format(spec) or { panic('${spec} was rejected') }
		assert actual == expected, spec
	}
	// Anything else is left to the other interpolation paths.
	for spec in ['', '1', '.', '.x', 'x.1', '1.', '08.2', '1.2.3', 'f', '.2ff', '  .2', '-f', '-'] {
		assert parsed_float_format(spec).width == -1, spec
	}
}

fn test_fastc_match_common_numeric_variant_picks_the_widest_numeric_type() {
	assert fastc_match_common_numeric_variant([]) == 0
	assert fastc_match_common_numeric_variant([flat.source_type_int]) == 0
	assert fastc_match_common_numeric_variant([flat.source_type_int, flat.source_type_u64]) == flat.source_type_u64
	assert fastc_match_common_numeric_variant([flat.source_type_bool, flat.source_type_int]) == flat.source_type_u64
	assert fastc_match_common_numeric_variant([flat.source_type_f32, flat.source_type_int]) == flat.source_type_f64
	assert fastc_match_common_numeric_variant([flat.source_type_f32, flat.source_type_f64]) == flat.source_type_f64
	// A non-numeric variant (here a string) disables the common view.
	assert fastc_match_common_numeric_variant([flat.source_type_string]) == 0
	assert fastc_match_common_numeric_variant([flat.source_type_int, flat.source_type_string]) == 0
	assert fastc_match_common_numeric_variant([flat.source_type_string, flat.source_type_int]) == 0
}

fn test_fastc_match_multi_variant_value_nests_first_variant_outermost() {
	variants := [flat.source_type_int, flat.source_type_i64]
	int_c := fastc_output_c_type('int')
	i64_c := fastc_output_c_type('i64')
	// The first variant is tested outermost; the last is the fallback zero.
	expected := '((__v0._typ == __v_typeid_int) ? ((u64)(*(${int_c} *)__v0._object)) : ' +
		'(((__v0._typ == __v_typeid_i64) ? ((u64)(*(${i64_c} *)__v0._object)) : (((u64)0)))))'
	assert fastc_match_multi_variant_value('__v0', '.', variants, flat.source_type_u64) == expected
	// A pointer subject reads the payload through `->`.
	through_pointer := fastc_match_multi_variant_value('__v1', '->', variants,
		flat.source_type_u64)
	assert through_pointer.contains('__v1->_typ == __v_typeid_int'), through_pointer
	assert through_pointer.contains('*(i64 *)__v1->_object'), through_pointer
}

fn test_fastc_compact_type_names_shorten_declared_types_and_modules() {
	defer {
		fastc_set_compact_v_type_names(false)
	}
	fastc_set_compact_v_type_names(false)
	assert fastc_c_declared_type_name('v.gen.fastc.Parser') == 'v__gen__fastc__Parser'
	assert fastc_c_module_name('v.token') == 'v__token'
	assert fastc_c_constant_name('v.token', 'kind') == 'v__token__kind'
	fastc_set_compact_v_type_names(true)
	assert fastc_c_declared_type_name('v.gen.fastc.Parser') == 'F__Parser'
	assert fastc_c_declared_type_name('v.token.Token') == 'T__Token'
	assert fastc_c_declared_type_name('v.pref.Preferences') == 'P__Preferences'
	assert fastc_c_declared_type_name('v.scanner.Scanner') == 'S__Scanner'
	assert fastc_c_declared_type_name('main.Foo') == 'main__Foo'
	assert fastc_c_module_name('v.gen.fastc') == 'F'
	assert fastc_c_module_name('v.token') == 'T'
	assert fastc_c_module_name('v.pref') == 'P'
	assert fastc_c_module_name('v.scanner') == 'S'
	assert fastc_c_module_name('main') == 'main'
	assert fastc_c_module_name('foo.bar') == 'foo__bar'
	assert fastc_c_constant_name('v.token', 'kind') == 'T__kind'
	assert fastc_c_constant_name('', 'limit') == 'main__limit'
}

fn test_fastc_global_c_names_keep_the_byte_binding_and_escape_c_keywords() {
	assert fastc_c_global_name('byte') == 'main__byte'
	assert fastc_c_global_name('int') == '__vf_keyword_int'
	assert fastc_c_global_name('counter') == 'counter'
	assert fastc_c_global_name('main.counter') == 'main__counter'
}

fn test_fastc_disabled_call_expression_yields_a_typed_zero_value() {
	assert fastc_disabled_call_expression(u32(0)) == '((void)0)'
	assert fastc_disabled_call_expression(flat.source_type_void) == '((void)0)'
	assert fastc_disabled_call_expression(flat.source_type_id('DisabledPayload')) == '((DisabledPayload){0})'
}

module fastc

import v.flat
import v.pref
import v.scanner
import v.token

fn fastc_argument_fallback_parser(selfhost bool, translated bool, mode int) Parser {
	prefs := pref.new_preferences()
	mut record_fields := flat.TypeTextBindings{}
	record_fields.set('next', 'Record*')
	record_fields.set('value', 'int')
	return Parser{
		prefs:                   prefs
		s:                       scanner.new_scanner(prefs, .normal)
		selfhost:                selfhost
		translated:              translated
		in_mono_drain:           mode == 1
		in_generic_placeholder:  mode == 2
		module_name:             'fixture'
		numeric_ops_are_builtin: true
		primitive_cmps_builtin:  true
		declared_kinds:          {
			flat.source_type_id('Record'): .struct_
			flat.source_type_id('Mode'):   .enum_
		}
		struct_fields:           {
			'Record': record_fields
		}
		locals:                  {
			'node':    FastcLocal{ typ: flat.source_type_id('Record*') }
			'pointer': FastcLocal{ typ: flat.source_type_id('int*') }
			'value':   FastcLocal{ typ: flat.source_type_int }
		}
	}
}

fn fastc_argument_fallback_tokens(source string) []FastcExpressionToken {
	prefs := pref.new_preferences()
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(token.File.unindexed('argument_fallback.v', source.len), source)
	mut tokens := []FastcExpressionToken{}
	for {
		kind := scan.scan()
		if kind in [.eof, .semicolon] { break }
		tokens << FastcExpressionToken{ tok: kind, lit: scan.lit }
	}
	return tokens
}

fn test_fastc_argument_fallback_reuses_only_pure_special_misses() {
	for mode in 0 .. 3 {
		for source in ['node', 'node.next', 'node.next.value', 'pointer', 'value + 3', 'value > 3',
			'value & 7', '.ready', 'unknown', '"literal"', 'node.value + value'] {
			mut slow := fastc_argument_fallback_parser(true, false, mode)
			mut fast := fastc_argument_fallback_parser(true, false, mode)
			tokens := fastc_argument_fallback_tokens(source)
			flags := fastc_special_token_flags(tokens)
			assert fast.can_reuse_special_expression_miss(flags), source
			expected := if source == '.ready' {
				flat.source_type_id('Mode')
			} else {
				fast.infer_expression_type(tokens) or { panic(source) }
			}
			raw := fast.render_raw_expression_tokens(tokens) or { panic(source) }
			slow_raw := slow.render_raw_expression_tokens(tokens) or { panic(source) }
			assert slow_raw == raw
			assert slow.render_special_expression(tokens, raw) == none, source
			assert fast.render_special_expression_with_flags(tokens, raw, flags) == none, source
			// The legacy call performs its own raw render and second special dispatch.
			legacy := slow.render_membership_candidate(tokens, expected) or { panic(source) }
			reused := fast.render_membership_candidate_with_raw(tokens, expected, raw, true) or { panic(source) }
			assert reused == legacy, source
			fast_type := fast.infer_expression_type(tokens) or { panic(source) }
			slow_type := slow.infer_expression_type(tokens) or { panic(source) }
			assert fast_type == slow_type
			assert fast.temp_id == slow.temp_id && fast.temp_id == 0
			assert fast.last_expression == slow.last_expression
			assert fast.last_expression_type == slow.last_expression_type
			assert fast.last_option_value_type == slow.last_option_value_type
			assert fast.last_multi_return_types.ids == slow.last_multi_return_types.ids
			assert fast.composite_types == slow.composite_types
			assert fast.fixed_array_types.ids == slow.fixed_array_types.ids
			assert fast.spawn_helpers == slow.spawn_helpers
			assert fast.mono_functions.len == slow.mono_functions.len
			assert fast.member_smartcasts.len == 0 && slow.member_smartcasts.len == 0
			assert fast.out.str() == slow.out.str()
			assert fast.protos.str() == slow.protos.str()
			assert fast.s.offset == slow.s.offset && fast.s.offset == 0
		}
	}
}

fn test_fastc_argument_fallback_preserves_complex_dispatch_and_narrowing() {
	mut g := fastc_argument_fallback_parser(true, false, 0)
	for source in ['call(value)', '(value)', 'node[0]', 'Record{}', 'value = 1', 'value as int',
		'value is int', 'typeof(value)', '!value', 'call()?', 'value && true', 'value in node',
		'value !in node'] {
		assert !g.can_reuse_special_expression_miss(fastc_special_token_flags(fastc_argument_fallback_tokens(source))), source
	}
	atom := [FastcExpressionToken{ tok: .name, source: unsafe { fastc_token_source('({ side_effect(); value; })') }, typ: flat.source_type_int }]
	assert !g.can_reuse_special_expression_miss(fastc_special_token_flags(atom))
	// Non-name synthetic tokens remain opaque, copied verbatim by both paths.
	string_atom := [FastcExpressionToken{ tok: .string, lit: '"ignored"', source: unsafe { fastc_token_source('_S("literal")') }, typ: flat.source_type_string }]
	string_raw := g.render_raw_expression_tokens(string_atom) or { panic('opaque string') }
	assert g.can_reuse_special_expression_miss(fastc_special_token_flags(string_atom))
	assert g.render_special_expression(string_atom, string_raw) == none
	legacy_string := g.render_membership_candidate(string_atom, flat.source_type_string) or { panic('legacy string') }
	reused_string := g.render_membership_candidate_with_raw(string_atom, flat.source_type_string, string_raw, true) or { panic('reused string') }
	assert legacy_string == reused_string && reused_string == string_raw
	plain := fastc_special_token_flags(fastc_argument_fallback_tokens('node.value'))
	g.member_smartcasts['other'] = FastcMemberSmartcast{ typ: flat.source_type_int, source: 'narrowed' }
	assert !g.can_reuse_special_expression_miss(plain)
	ordinary := fastc_argument_fallback_parser(false, false, 0)
	assert !ordinary.can_reuse_special_expression_miss(plain)
	translated := fastc_argument_fallback_parser(true, true, 0)
	assert !translated.can_reuse_special_expression_miss(plain)
}

fn test_fastc_pre_rendered_argument_borrows_keep_other_representations() {
	g := fastc_argument_fallback_parser(true, false, 0)
	source := '({ side_effect(); record; })'
	value := [FastcExpressionToken{ tok: .name, source: unsafe { fastc_token_source(source) }, typ: flat.source_type_id('Record') }]
	for expected in ['Record', 'Record**', 'int*', 'voidptr*'] {
		assert g.render_call_argument_expression(value, flat.source_type_id(expected)) or { panic(expected) } == source, expected
	}
	for actual in [u32(0), flat.source_type_voidptr, flat.source_type_id('Record*')] {
		tokens := [FastcExpressionToken{ tok: .name, source: unsafe { fastc_token_source(source) }, typ: actual }]
		assert g.render_call_argument_expression(tokens, flat.source_type_id('Record*')) or { panic('unchanged representation') } == source
	}
	ordinary := fastc_argument_fallback_parser(false, false, 0)
	assert ordinary.render_call_argument_expression(value, flat.source_type_id('Record*')) or { panic('ordinary mode') } == source
}

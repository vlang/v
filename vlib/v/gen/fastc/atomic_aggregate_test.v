module fastc

import v.flat
import v.pref
import v.scanner
import v.token

fn fastc_atomic_aggregate_parser(source string) Parser {
	prefs := pref.new_preferences()
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(token.File.unindexed('atomic_aggregate.v', source.len), source)
	first := scan.scan()
	mut aliases := flat.TypeTextBindings{}
	aliases.set('Alias', 'Record')
	return Parser{
		prefs:                    prefs
		selfhost:                 true
		s:                        scan
		tok:                      first
		lit:                      scan.lit
		unsafe_depth:             2
		expected_expression_type: flat.source_type_id('Iface')
		last_expression_type:     flat.source_type_void
		last_expression:          [FastcExpressionToken{ tok: .number, lit: '99' }]
		last_multi_return_types:  flat.TypeTextList.from_names(['int', 'string'])
		last_option_value_type:   flat.source_type_string
		declared_kinds:           {
			flat.source_type_id('Record'):           .struct_
			flat.source_type_id('Alias'):            .alias_
			flat.source_type_id('Iface'):            .interface_
			flat.source_type_id('Choice'):           .alias_
			flat.source_type_id('Option'):           .struct_
			flat.source_type_id('__v_result'):       .struct_
			flat.source_type_id('FixedArray_2_int'): .struct_
		}
		alias_base_types:         aliases
		sum_types:                {
			'Choice': true
		}
		generic_method_names:     {
			'generic': true
		}
		locals:                   {
			'value':     FastcLocal{ typ: flat.source_type_id('Record') }
			'renamed':   FastcLocal{ typ: flat.source_type_id('Record'), c_name: '__narrowed_copy' }
			'mutable':   FastcLocal{ typ: flat.source_type_id('Record'), is_mut: true }
			'items':     FastcLocal{ typ: flat.source_type_id('Array_Record') }
			'values':    FastcLocal{ typ: flat.source_type_id('Map_string_Record') }
			'reference': FastcLocal{ typ: flat.source_type_id('Record*'), is_reference: true }
			'pointer':   FastcLocal{ typ: flat.source_type_id('Record*') }
			'alias':     FastcLocal{ typ: flat.source_type_id('Alias') }
			'boxed':     FastcLocal{ typ: flat.source_type_id('Choice') }
			'iface':     FastcLocal{ typ: flat.source_type_id('Iface') }
			'optional':  FastcLocal{ typ: fastc_type_option, option_value_type: flat.source_type_id('Record') }
			'wrapper':   FastcLocal{ typ: fastc_type_option }
			'result':    FastcLocal{ typ: flat.source_type_id('__v_result') }
			'fixed':     FastcLocal{ typ: flat.source_type_id('FixedArray_2_int') }
			'origin':    FastcLocal{ typ: flat.source_type_id('Record'), smartcast_origin_type: flat.source_type_id('Choice') }
			'generic':   FastcLocal{ typ: flat.source_type_id('Record') }
			'C':         FastcLocal{ typ: flat.source_type_id('Record') }
		}
	}
}

fn test_fastc_atomic_aggregate_values_match_streaming_output_and_state() {
	stops := [token.Token.semicolon, .comma, .rpar, .rsbr, .rcbr, .colon, .lcbr]
	for source in ['value;', 'value,', 'value)', 'value]', 'value}', 'value:', 'value {', 'value\n',
		'renamed;', 'mutable;', 'items;', 'values;', 'value /* comment */;', 'value\n*pointer = 2;'] {
		for expected in [u32(0), flat.source_type_id('Record'), flat.source_type_id('Iface'),
			flat.source_type_id('Choice'), fastc_type_option, flat.source_type_id('__v_result'),
			flat.source_type_voidptr] {
			mut fast := fastc_atomic_aggregate_parser(source)
			mut slow := fastc_atomic_aggregate_parser(source)
			fast.expected_expression_type = expected
			slow.expected_expression_type = expected
			atom := fast.try_read_atomic_expression(stops, false, true)
			assert atom.found, source
			rendered := slow.read_expression_with_prefix_mode_impl('', stops, false, false, true) or { panic(err) }
			assert atom.source == rendered, source
			assert fast.last_expression == slow.last_expression, source
			assert fast.last_expression_type == slow.last_expression_type, source
			assert fast.expected_expression_type == slow.expected_expression_type, source
			assert fast.last_multi_return_types == slow.last_multi_return_types, source
			assert fast.last_option_value_type == slow.last_option_value_type, source
			assert fast.tok == slow.tok && fast.lit == slow.lit, source
			assert fast.s.offset == slow.s.offset && fast.s.pos == slow.s.pos, source
			assert fast.s.lit == slow.s.lit && fast.s.diagnostics == slow.s.diagnostics, source
			assert fast.unsafe_depth == slow.unsafe_depth && fast.temp_id == slow.temp_id, source
			assert fast.composite_types == slow.composite_types, source
			assert fast.fixed_array_types.ids == slow.fixed_array_types.ids, source
		}
	}
}

fn test_fastc_atomic_aggregate_rejections_leave_the_scanner_and_metadata_unchanged() {
	stops := [token.Token.semicolon, .comma, .rpar, .rsbr, .rcbr, .colon, .lcbr]
	for source in ['value + other;', 'value\n + other;', 'value\n .count;',
		'value\n/* comment */ .count;', 'value\n// comment\n + other;', 'reference;', 'pointer;',
		'alias;', 'boxed;', 'iface;', 'optional;', 'wrapper;', 'result;', 'fixed;', 'origin;',
		'generic;', 'C;', 'value();'] {
		mut g := fastc_atomic_aggregate_parser(source)
		before := g.s
		before_tok := g.tok
		before_lit := g.lit
		previous_expression := g.last_expression.clone()
		assert !g.try_read_atomic_expression(stops, false, true).found, source
		assert g.s.offset == before.offset && g.s.pos == before.pos, source
		assert g.s.lit == before.lit && g.s.diagnostics == before.diagnostics, source
		assert g.tok == before_tok && g.lit == before_lit, source
		assert g.last_expression == previous_expression, source
		assert g.last_expression_type == flat.source_type_void, source
		assert g.last_option_value_type == flat.source_type_string, source
		assert g.expected_expression_type == flat.source_type_id('Iface'), source
	}
	mut narrowed := fastc_atomic_aggregate_parser('value;')
	narrowed.member_smartcasts['value'] = FastcMemberSmartcast{ typ: flat.source_type_id('Record'), source: '__narrowed' }
	assert !narrowed.try_read_atomic_expression(stops, false, true).found
	mut stopped := fastc_atomic_aggregate_parser('value;')
	assert !stopped.try_read_atomic_expression([token.Token.name], false, true).found
}

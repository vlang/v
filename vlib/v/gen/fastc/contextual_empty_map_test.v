module fastc

import v.flat
import v.pref
import v.scanner
import v.token

fn fastc_contextual_map_tokens(source string) []FastcExpressionToken {
	prefs := pref.new_preferences()
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(token.File.unindexed('contextual_map.v', source.len), source)
	mut tokens := []FastcExpressionToken{}
	for {
		kind := scan.scan()
		if kind in [.eof, .semicolon] { break }
		tokens << FastcExpressionToken{ tok: kind, lit: scan.lit }
	}
	return tokens
}

fn test_fastc_contextual_empty_map_only_retypes_complete_by_value_literals() {
	prefs := pref.new_preferences()
	mut aliases := flat.TypeTextBindings{}
	aliases.set('Ids', 'Map_u64_bool')
	g := Parser{
		prefs:            prefs
		s:                scanner.new_scanner(prefs, .normal)
		selfhost:         true
		alias_base_types: aliases
	}
	expected := flat.source_type_id('Map_u64_bool')
	for source in ['map[string]bool{}', '((map[string]bool{}))'] {
		tokens := fastc_contextual_map_tokens(source)
		for target in [expected, flat.source_type_id('Ids')] {
			value := g.render_map_literal_argument(tokens, target) or { panic('missing contextual map') }
			assert value.typ == target
			assert value.source.contains('sizeof(u64), sizeof(bool)')
			assert value.source.contains('&builtin__map_hash_int_8')
		}
	}
	for source in ['map[u64]bool{}', 'values', 'map[string]bool{"key": true}',
		'(map[string]map[u64]int{})["missing"]'] {
		assert g.render_contextual_empty_map_initializer(fastc_contextual_map_tokens(source), expected) == none
	}
	for target in [u32(0), flat.source_type_int, flat.source_type_id('Map_u64_bool*')] {
		assert g.render_contextual_empty_map_initializer(fastc_contextual_map_tokens('map[string]bool{}'), target) == none
	}
	// A recursive receiver renderer must retain its own literal's layout even
	// when the surrounding expression expects a different map type.
	ambient := Parser{
		prefs:                    prefs
		s:                        scanner.new_scanner(prefs, .normal)
		selfhost:                 true
		expected_expression_type: flat.source_type_id('Map_u64_int')
	}
	receiver := ambient.render_map_expression(fastc_contextual_map_tokens('map[string]map[u64]int{}')) or {
		panic('missing nested map receiver')
	}
	assert receiver.typ != ambient.expected_expression_type
	assert receiver.source.contains('&builtin__map_hash_string')
	ordinary := Parser{
		prefs: prefs
		s:     scanner.new_scanner(prefs, .normal)
	}
	assert ordinary.render_contextual_empty_map_initializer(fastc_contextual_map_tokens('map[string]bool{}'), expected) == none
}

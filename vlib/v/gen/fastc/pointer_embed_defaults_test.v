module fastc

import os
import v.flat
import v.pref
import v.scanner
import v.token

fn test_fastc_self_qualified_types_use_the_canonical_module_path() {
	prefs := pref.new_preferences()
	source := '[]types.Type'
	file := token.File.unindexed('type.v', source.len)
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(file, source)
	first := scan.scan()
	typ, next := fastc_scan_type_bytes(mut scan, first, 'type.v', 'v.types',
		map[string]string{}, {
			flat.source_type_id('v.types.Type'): true
		}, false) or { panic(err) }
	assert typ == fastc_array_c_type('v__types__Type')
	assert next in [.eof, .semicolon]
}

fn test_fastc_root_member_rewrite_distinguishes_comparison_from_arrow() {
	assert fastc_replace_c_root_identifier('left>value.count', 'value.count', 'promoted') == 'left>promoted'
	assert fastc_replace_c_root_identifier('left>>value.count', 'value.count', 'promoted') == 'left>>promoted'
	assert fastc_replace_c_root_identifier('left->value.count', 'value.count', 'promoted') == 'left->value.count'
	assert fastc_replace_c_root_identifier('left.value.count', 'value.count', 'promoted') == 'left.value.count'
}

fn test_fastc_rendered_constant_dependencies_ignore_literals_and_members() {
	mut dependencies := ['main.direct']
	fastc_rendered_constant_dependencies('({ box.value = (main__later); box.main__fake = "main__fake"; box->main__fake; })', {
		'main__later': 'main.later'
		'main__fake':  'main.fake'
	}, mut dependencies)
	assert dependencies == ['main.direct', 'main.later']
}

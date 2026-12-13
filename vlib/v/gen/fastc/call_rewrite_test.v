module fastc

import v.pref

fn test_fastc_call_head_rewriting_ignores_c_literals() {
	assert fastc_replace_c_call_at_head(r'"m->get(1)" + m->get(id(2))', 'm->get(',
		'replacement()') == r'"m->get(1)" + replacement()'
	assert fastc_replace_c_call_at_head(r'"escaped \" m->get(1)" + m->get(2)', 'm->get(',
		'replacement()') == r'"escaped \" m->get(1)" + replacement()'
	assert fastc_replace_c_name(r'"m->get(2)" + m->get(2)', 'm->get(2)',
		'replacement()', true) == r'"m->get(2)" + replacement()'
}

fn test_fastc_generated_call_result_fields_lower_array_literal_arguments() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	source := $embed_file('testdata/array_call_result.vv').to_string()
	c_source := generate(source, 'call_result_member.v', prefs) or { panic(err) }
	assert !c_source.contains('run([flag])'), c_source
}

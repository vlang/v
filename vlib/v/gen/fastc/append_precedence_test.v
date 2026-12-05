module fastc

import v.pref

fn test_fastc_map_append_rhs_is_lowered_as_one_expression() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	source := generate('module main

fn main() {
	mut definitions := map[string][]string{}
	owner := "owner"
	value := "line"
	definitions[owner] << value + "\\n"
	name := "module.method"
	dot := 6
	definitions[name[..dot]] << value
	definitions[name[dot + 1..]] << value
	mut values := map[string][]int{}
	values[owner] << 4 + 2 * 3
}
', 'append_rhs_precedence.v', prefs) or { panic(err) }
	body := source.all_after_last('int ${fastc_c_main_name(prefs)}(')
	assert body.contains('string __vf_append_value = (builtin__string_plus('), body
	assert body.contains('${fastc_output_c_type('int')} __vf_append_value = ('), body
	assert !body.contains('<<'), body
	assert body.count('builtin__array_push(') == 4, body
}

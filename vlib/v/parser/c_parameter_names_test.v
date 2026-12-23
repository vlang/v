module parser

import v.pref

fn test_c_function_parameters_preserve_c_names() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('c_parameter_names.c.v', 'fn C.external_call(AP voidptr, N i32, B &f64) i32\n')
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_v_parameter_name_rule_is_semantic() {
	source := 'fn f(Upper int) {}\n'
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('v_parameter_names.v', source)
	assert p.diagnostics.any(it.message == 'parameter name must not begin with upper case letter (`U`)')

	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	mut formatter := Parser.new(prefs)
	formatter.parse_text('v_parameter_names.v', source)
	assert formatter.diagnostics.len == 0, formatter.diagnostics.str()
}

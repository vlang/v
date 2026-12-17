module js

import strings
import v.flat

fn new_test_doc() (&JsDoc, &strings.Builder) {
	mut out := strings.new_builder(256)
	doc := new_jsdoc(&out)
	return doc, &out
}

fn test_jsdoc_gen_fn() {
	mut doc, mut out := new_test_doc()
	doc.gen_fn('add', [
		DocParam{
			name: 'a'
			typ:  'number'
		},
		DocParam{
			name: 'b'
			typ:  'number'
		},
	], 'number', false)
	text := out.str()
	assert text.contains('@function add')
	assert text.contains('@param {number} a')
	assert text.contains('@param {number} b')
	assert text.contains('@returns {number}')
	assert !text.contains('@deprecated')
}

fn test_jsdoc_gen_fn_deprecated_variadic() {
	mut doc, mut out := new_test_doc()
	doc.gen_fn('old', [
		DocParam{
			name:        'args'
			typ:         'number'
			is_variadic: true
		},
	], 'void', true)
	text := out.str()
	assert text.contains('@deprecated')
	assert text.contains('@param {...number} args')
}

fn test_jsdoc_gen_const_typ_enum() {
	mut doc, mut out := new_test_doc()
	doc.gen_const('number')
	doc.gen_typ('string')
	doc.gen_enum()
	text := out.str()
	assert text.contains('@constant {number}')
	assert text.contains('@type {string}')
	assert text.contains('@enum {number}')
}

fn test_jsdoc_gen_fac_fn() {
	mut doc, mut out := new_test_doc()
	doc.gen_fac_fn([
		DocField{
			name: 'x'
			typ:  'number'
		},
		DocField{
			name: 'name'
			typ:  'string'
		},
	])
	text := out.str()
	assert text.contains('@constructor')
	assert text.contains('x?: number')
	assert text.contains('name?: string')
}

fn test_jsdoc_gen_interface_namespace() {
	mut doc, mut out := new_test_doc()
	doc.gen_interface('Animal', [
		DocMethod{
			name: 'speak'
			typ:  'function(): string'
		},
	])
	doc.gen_namespace('main')
	text := out.str()
	assert text.contains('@interface Animal')
	assert text.contains('@property {function(): string} speak')
	assert text.contains('@namespace main')
}

fn test_js_type_mapping() {
	assert js_type('') == 'void'
	assert js_type('void') == 'void'
	assert js_type('string') == 'string'
	assert js_type('bool') == 'boolean'
	assert js_type('int') == 'number'
	assert js_type('u64') == 'number'
	assert js_type('f64') == 'number'
	assert js_type('int_literal') == 'number'
	assert js_type('voidptr') == 'any'
	assert js_type('[]int') == 'Array'
	assert js_type('map[string]int') == 'Object'
	assert js_type('?string') == 'string'
}

fn test_js_name_reserved() {
	assert js_name('main') == 'main'
	assert js_name('class') == 'class\$'
	assert js_name('Promise') == 'Promise\$'
}

fn test_escape_js_string() {
	assert escape_js_string("it's") == "it\\'s"
	assert escape_js_string('a\nb') == 'a\\nb'
	assert escape_js_string('a\\b') == 'a\\\\b'
}

fn test_assign_op_mapping() {
	assert assign_op(.assign) == '='
	assert assign_op(.plus_assign) == '+='
	assert assign_op(.minus_assign) == '-='
	assert assign_op(.mul_assign) == '*='
	assert assign_op(.div_assign) == '/='
	assert assign_op(.mod_assign) == '%='
	assert assign_op(.left_shift_assign) == '<<='
	assert assign_op(.right_shift_unsigned_assign) == '>>>='
	assert assign_op(.plus) == ''
}

fn test_is_str_call() {
	assert is_str_call('int.str')
	assert is_str_call('bool.str')
	assert !is_str_call('println')
	assert !is_str_call('strings.new_builder')
}

fn test_builtin_method_table() {
	assert builtin_method_by_name('string', 'to_upper', "'a'", '', .latest) or { '' } == "'a'.toUpperCase()"
	assert builtin_method_by_name('[]', 'join', 'arr', "'-'", .latest) or { '' } == "arr.join('-')"
	assert builtin_method_by_name('string', 'nope', 's', '', .latest) == none
}

fn test_fn_js_name_mangling() {
	g := &Gen{}
	assert g.fn_js_name('', 'main') == 'main'
	assert g.fn_js_name('main', 'foo') == 'foo'
	assert g.fn_js_name('strings', 'new_builder') == 'strings__new_builder'
	assert norm_mod_key('') == ''
	assert norm_mod_key('main') == ''
	assert norm_mod_key('strconv') == 'strconv'
	assert fn_key('', 'foo') == '::foo'
	assert is_method(flat.Node{
		value: 'Foo.bar'
	})
	assert !is_method(flat.Node{
		value: 'plain'
	})
}

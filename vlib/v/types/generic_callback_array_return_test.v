module types

import v.flat
import v.parser
import v.pref

fn generic_callback_array_return_errors(callback string) []TypeError {
	path := 'generic_callback_array_return.v'
	mut p := parser.Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	a := p.parse_text(path, '
struct KV {
	key string
	value int
}
fn flat_map[K, V, I](input map[K]V, f fn (K, V) []I) []I { return []I{} }
fn scalar_callback(key string, value int) KV { return KV{key, value} }
fn array_callback(key string, value int) []KV { return [KV{key, value}] }
fn main() {
	input := {"one": 1}
	_ = flat_map(input, ${callback})
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.diagnostic_files[path] = true
	tc.check_semantics()
	return tc.errors.clone()
}

fn test_generic_array_callback_rejects_nonarray_returns() {
	for callback in ['scalar_callback', 'fn (key string, value int) KV { return KV{key, value} }',
		'fn (key string, value int) int { return value }',
		'fn (key string, value int) [1]KV { return [KV{key, value}]! }'] {
		errors := generic_callback_array_return_errors(callback)
		assert errors.any(it.kind == .call_arg_mismatch && it.msg.contains('flat_map')), errors.str()
	}
}

fn test_generic_array_callback_accepts_array_returns() {
	for callback in ['array_callback', 'fn (key string, value int) []KV { return [KV{key, value}] }'] {
		errors := generic_callback_array_return_errors(callback)
		assert errors.len == 0, errors.str()
	}
}

fn test_generic_array_callback_accepts_runtime_array_return() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	runtime_array := Type(Struct{ name_id: qualify_source_type_array })
	typed_array := Type(Array{ elem_type: new_type_reference(builtin_int_type) })
	actual := Type(FnType{
		params:      [FnParam{ typ: new_type_reference(builtin_int_type) }]
		return_type: new_type_reference(runtime_array)
	})
	expected := Type(FnType{
		params:      [FnParam{ typ: new_type_reference(generic_placeholder_type(flat.source_type_id('T'))) }]
		return_type: new_type_reference(typed_array)
	})
	assert is_runtime_array_type(runtime_array)
	assert tc.type_compatible(runtime_array, typed_array)
	assert type_contains_unknown(expected)
	assert tc.type_compatible(actual, expected)
}

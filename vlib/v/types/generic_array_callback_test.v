module types

import os
import v.parser
import v.pref

fn check_generic_array_callback(name string, expression string) TypeChecker {
	path := os.join_path(os.vtmp_dir(), 'generic_array_callback_${name}_${os.getpid()}.v')
	os.write_file(path, 'struct Item { value int }
fn flat[K, V, I](input map[K]V, f fn (K, V) []I) []I { return []I{} }
fn nested[K, V, I](input map[K]V, f fn (K, V) [][]I) [][]I { return [][]I{} }
fn one(key string, value int) Item { return Item{value} }
fn many(key string, value int) []Item { return [Item{value}] }
fn matrix(key string, value int) [][]Item { return [[Item{value}]] }
fn main() {
 input := {"a": 1}
 _ = ${expression}
}
') or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	return tc
}

fn test_generic_array_callback_rejects_scalar_return() {
	for i, expression in [
		'flat(input, one)',
		'flat(input, fn (key string, value int) Item { return Item{value} })',
	] {
		tc := check_generic_array_callback('scalar_${i}', expression)
		assert tc.errors.any(it.kind == .call_arg_mismatch && it.msg.contains('[]I')
			&& it.msg.contains('Item') && it.msg.contains('argument 2')), tc.errors.str()
	}
}

fn test_generic_array_callback_rejects_missing_nested_array_dimension() {
	tc := check_generic_array_callback('nested_scalar', 'nested(input, many)')
	assert tc.errors.any(it.kind == .call_arg_mismatch && it.msg.contains('[][]I')
		&& it.msg.contains('[]Item')), tc.errors.str()
}

fn test_generic_array_callback_infers_matching_return_shapes() {
	for i, expression in ['flat(input, many)', 'nested(input, matrix)'] {
		tc := check_generic_array_callback('valid_${i}', expression)
		assert tc.errors.len == 0, tc.errors.str()
	}
}

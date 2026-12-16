module parser

import v.flat
import v.pref

fn test_allocator_context_formatter_keeps_source_signature() {
	source := 'import arena as memory
@[allocator]
fn build(n int) int { return n }
'
	mut preferences := pref.new_preferences()
	preferences.is_fmt = true
	mut formatter := Parser.new(preferences)
	formatted := formatter.parse_text('allocator_formatter.v', source)
	assert formatter.diagnostics.len == 0, formatter.diagnostics.str()
	functions := formatted.nodes.filter(it.kind == .fn_decl)
	assert functions.len == 1
	function := functions[0]
	assert formatted.child_node(&function, 0).value == 'n'
	assert !formatted.nodes.any(it.value == 'allocator' || it.value.starts_with('__v3_allocator_selection_'))

	mut compiler := Parser.new(pref.new_preferences())
	compiled := compiler.parse_text('allocator_compiler.v', source)
	assert compiler.diagnostics.len == 0, compiler.diagnostics.str()
	compiled_functions := compiled.nodes.filter(it.kind == .fn_decl)
	compiled_function := compiled_functions[0]
	parameter := compiled.child_node(&compiled_function, 0)
	assert parameter.kind == .param
	assert parameter.value == 'allocator'
	assert parameter.typ == flat.source_type_id('memory.Allocator')
}

fn test_allocator_context_variadic_parameter_keeps_variadic_tail() {
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('allocator_variadic.v', 'import arena
struct Writer {}
@[allocator]
fn count(values ...int) int { return values.len }
@[allocator]
fn (w Writer) write(values ...int) int { return values.len }
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	functions := a.nodes.filter(it.kind == .fn_decl)
	assert functions.len == 2
	free_function := functions[0]
	assert a.child_node(&free_function, 0).value == 'allocator'
	variadic := a.child_node(&free_function, 1)
	assert variadic.value == 'values'
	assert flat.source_type_shape(variadic.typ).has(.variadic)
	method := functions[1]
	assert a.child_node(&method, 0).value == 'w'
	assert a.child_node(&method, 1).value == 'allocator'
	assert a.child_node(&method, 2).value == 'values'
}

fn test_allocator_context_rejects_unsupported_declarations() {
	cases := [
		'@[allocator] struct Item {}',
		'@[allocator] type Callback = fn ()',
		'@[allocator] fn C.allocate(n int) voidptr',
		'@[allocator] fn main() {}',
		'@[allocator] fn init() {}',
		'@[allocator] fn build(allocator arena.Allocator) {}',
		'@[allocator] fn build(value ?int) {}',
		'@[allocator: true] fn build() {}',
		'struct Item {}\n@[allocator] fn (a Item) + (b Item) Item { return a }',
		'struct Item {}\n@[allocator] fn (a Item) + (allocator Item) Item { return a }',
		'struct Item {}\n@[allocator] fn (allocator Item) + (b Item) Item { return b }',
	]
	for declaration in cases {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('allocator_invalid.v', 'import arena\n${declaration}\n')
		assert p.diagnostics.any(it.message.contains('@[allocator]')), '${declaration}\n${p.diagnostics}'
	}
}

fn test_conditional_allocator_operator_is_rejected_with_named_allocator_operand() {
	for enabled in [false, true] {
		mut preferences := pref.new_preferences()
		if enabled { preferences.user_defines << 'allocator_feature' }
		mut p := Parser.new(preferences)
		p.parse_text('conditional_allocator_operator.v', 'import arena
struct Item {}
@[if allocator_feature ?]
@[allocator]
fn (left Item) + (allocator Item) Item { return left }
')
		assert p.diagnostics.any(it.message == '@[allocator] is not supported on operator declarations'), p.diagnostics.str()
	}
}

fn test_conditional_allocator_function_keeps_its_signature_when_disabled() {
	source := 'import arena
@[if allocator_feature ?]
@[allocator]
fn optional_work(n int) int { return n + 1 }
'
	for enabled in [false, true] {
		mut preferences := pref.new_preferences()
		if enabled { preferences.user_defines << 'allocator_feature' }
		mut p := Parser.new(preferences)
		a := p.parse_text('conditional_allocator.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		functions := a.nodes.filter(it.kind == .fn_decl)
		assert functions.len == 1
		function := functions[0]
		assert a.child_node(&function, 0).value == 'allocator'
		assert a.child_node(&function, 1).value == 'n'
		assert a.nodes.any(it.kind == .directive && it.generic_params().contains('allocator'))
		// Only the enabled body should establish an allocator selection.
		assert a.nodes.any(it.value.starts_with('__v3_allocator_selection_')) == enabled
	}
}

fn test_allocator_context_allows_methods_named_like_entry_points() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('allocator_methods.v', 'import arena
struct Item {}
@[allocator]
fn (item Item) init() {}
@[allocator]
fn (item Item) main() {}
@[allocator]
fn (item Item) test_work() {}
@[allocator]
fn test_ordinary_function() {}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

module types

import v.parser
import v.pref

fn script_local_scope_errors(source string) []TypeError {
	path := 'script_local_scope.v'
	mut p := parser.Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	a := p.parse_text(path, source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	// Report warnings, such as pointer arithmetic outside `unsafe`, as errors.
	tc.warns_are_errors = true
	tc.collect(a)
	tc.diagnostic_files[path] = true
	tc.check_semantics()
	return tc.errors.clone()
}

fn test_script_local_is_not_visible_in_named_function() {
	for source in [
		'fn read_value() int { return value }
value := 10
_ = value
_ = read_value()
',
		'fn read_value() int { return value }
$if true {
	value := 10
}
_ = value
_ = read_value()
',
	] {
		errors := script_local_scope_errors(source)
		assert errors.any(it.kind == .unknown_ident && it.msg.contains('undefined')
			&& it.msg.contains('`value`')), errors.str()
	}
}

fn test_script_statements_and_closures_keep_their_local_bindings() {
	errors := script_local_scope_errors('fn identity(value int) int { return value }
value := 10
capture := fn [value] () int { return value }
assert identity(value) == 10
assert capture() == 10
$if linux {
	selected := 20
	assert selected == 20
}
')
	assert errors.len == 0, errors.str()
}

fn test_written_script_blocks_keep_their_own_scope() {
	errors := script_local_scope_errors('{
	value := 10
	assert value == 10
}
{
	value := 20
	assert value == 20
}
unsafe {
	value := 30
	assert value == 30
}
if true {
	value := 40
	assert value == 40
}
$if true {
	selected := 50
}
assert selected == 50
')
	assert errors.len == 0, errors.str()
	for source in ['{
	value := 10
	_ = value
}
_ = value
', 'unsafe {
	value := 10
	_ = value
}
_ = value
'] {
		leaked := script_local_scope_errors(source)
		assert leaked.any(it.kind == .unknown_ident && it.msg.contains('`value`')), leaked.str()
	}
}

fn test_written_script_unsafe_block_allows_pointer_arithmetic() {
	errors := script_local_scope_errors('value := 5
unsafe {
	ptr := &value
	next := ptr + 1
	assert next - 1 == ptr
}
')
	assert !errors.any(it.msg.contains('unsafe')), errors.str()
}

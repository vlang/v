module types

import v.parser
import v.pref

fn map_pointer_cast_errors(source string) []TypeError {
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text('map_pointer_cast.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	return tc.errors
}

fn test_map_value_pointer_casts_are_rejected_including_aliases_and_unsafe() {
	errors := map_pointer_cast_errors("module main
type Counts = map[string]int
type Address = voidptr
fn main() {
 m := {'a': 1}
 alias := Counts(m)
 _ = voidptr(m)
 unsafe {
  _ = voidptr(m)
  _ = voidptr(alias)
  _ = Address(m)
 }
}
")
	assert errors.map(it.msg) == [
		'cannot cast map `map[string]int` to `voidptr`',
		'cannot cast map `map[string]int` to `voidptr`',
		'cannot cast map `Counts` to `voidptr`',
		'cannot cast map `map[string]int` to `Address`',
	], errors.str()
}

fn test_map_references_can_be_cast_to_voidptr() {
	errors := map_pointer_cast_errors("module main
type Counts = map[string]int
type Address = voidptr
fn main() {
 m := {'a': 1}
 alias := Counts(m)
 _ = voidptr(&m)
 _ = voidptr(&alias)
 _ = Address(&m)
}
")
	assert errors.len == 0, errors.str()
}

module types

import v.parser
import v.pref

fn check_immutable_pointer_field_source(name string, source string) TypeChecker {
	path := 'v_immutable_pointer_field_source_${name}.v'
	mut p := parser.Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	a := p.parse_text(path, source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	return tc
}

fn test_generic_method_returning_immutable_pointer_field() {
	tc := check_immutable_pointer_field_source('generic_method', 'struct MyObject { mut: age int }
struct Box[T] { value T }
fn (b Box[T]) get() T { return b.value }
fn main() {
 o := MyObject{age: 5}
 mut b := Box[&MyObject]{value: &o}
 mut oo := b.get()
 oo.age = 6
}
')
	assert tc.notices.any(it.msg == '`o` is immutable, cannot have a mutable reference to an immutable object'), tc.notices.str()
	assert tc.errors.any(it.msg == '`oo.age` aliases mutable data from an immutable value'), tc.errors.str()
}

fn test_direct_immutable_pointer_field_read() {
	tc := check_immutable_pointer_field_source('direct_field', 'struct MyObject { mut: age int }
struct Box[T] { value T }
fn main() {
 o := MyObject{age: 5}
 mut b := Box[&MyObject]{value: &o}
 mut oo := b.value
 oo.age = 6
}
')
	assert tc.notices.any(it.msg == '`o` is immutable, cannot have a mutable reference to an immutable object'), tc.notices.str()
	assert tc.errors.any(it.msg == '`oo.age` aliases mutable data from an immutable value'), tc.errors.str()
}

fn test_immutable_pointer_field_mutated_through_call_result() {
	tc := check_immutable_pointer_field_source('call_result', 'struct MyObject { mut: age int }
struct Box { value &MyObject }
fn (b Box) get() &MyObject { return b.value }
fn main() {
 o := MyObject{age: 5}
 b := Box{value: &o}
 b.get().age = 6
}
')
	assert tc.errors.any(it.msg.contains('aliases mutable data from an immutable value')), tc.errors.str()
}

fn test_fresh_pointer_field_returned_by_method_can_be_mut() {
	tc := check_immutable_pointer_field_source('fresh_pointer', 'struct MyObject { mut: age int }
struct Box[T] { value T }
fn (b Box[T]) get() T { return b.value }
fn main() {
 mut b := Box[&MyObject]{value: &MyObject{age: 5}}
 mut oo := b.get()
 oo.age = 6
}
')
	assert tc.notices.len == 0, tc.notices.str()
	assert tc.errors.len == 0, tc.errors.str()
}

fn test_immutable_pointer_field_can_be_read() {
	tc := check_immutable_pointer_field_source('read_only', 'struct MyObject { mut: age int }
struct Box[T] { value T }
fn (b Box[T]) get() T { return b.value }
fn main() {
 o := MyObject{age: 5}
 b := Box[&MyObject]{value: &o}
 p := b.get()
 assert p.age == 5
}
')
	assert tc.notices.len == 0, tc.notices.str()
	assert tc.errors.len == 0, tc.errors.str()
}

fn test_immutable_pointer_field_source_does_not_leak_to_shadowing_binding() {
	tc := check_immutable_pointer_field_source('shadowed', 'struct MyObject { mut: age int }
struct Box { value &MyObject }
fn main() {
 o := MyObject{age: 5}
 {
  b := Box{value: &o}
  _ = b.value
 }
 mut fresh := &MyObject{age: 1}
 b := Box{value: fresh}
 mut oo := b.value
 oo.age = 2
}
')
	assert tc.notices.len == 0, tc.notices.str()
	assert tc.errors.len == 0, tc.errors.str()
}

module eval

import v.parser

fn test_eval_references_preserve_aliases_and_variable_storage() {
	mut e := create()
	e.run_text('
fn main() {
	mut first := 1
	mut second := 10
	mut pointer := &first
	alias := pointer
	assert pointer == &first
	unsafe { *pointer = 2 }
	assert first == 2
	first = 3
	assert unsafe { *alias } == 3
	pointer = &second
	unsafe { *pointer += 4 }
	assert second == 14
	assert unsafe { *alias } == 3
	address := &pointer
	unsafe { *address = &first }
	unsafe { *pointer = 7 }
	assert first == 7
	assert second == 14
}
') or { panic(err) }
}

fn test_eval_references_retain_locals_after_return_and_recursive_nil_fields() {
	mut e := create()
	e.run_text('
struct Node {
mut:
	value int
	next &Node = unsafe { nil }
}

fn local() &int {
	mut value := 4
	return &value
}

fn node(value int) &Node {
	return &Node{value: value}
}

fn main() {
	pointer := local()
	assert unsafe { *pointer } == 4
	unsafe { *pointer += 3 }
	assert unsafe { *pointer } == 7
	mut head := node(10)
	assert isnil(head.next)
	assert head.next == unsafe { nil }
	head.next = node(20)
	head.next.value += 1
	assert head.next.value == 21
	head.next = head
	head.next.value += 1
	assert head.value == 11
}
') or { panic(err) }
}

fn test_eval_reference_fields_follow_struct_assignment_and_keep_other_mutations() {
	mut e := create()
	e.run_text('
struct Pair {
mut:
	left int
	right int
}

fn change(pointer &Pair) int {
	unsafe { pointer.right = 8 }
	return 5
}

fn main() {
	mut pair := Pair{left: 1, right: 2}
	field := &pair.left
	pointer := &pair
	pair = Pair{left: 3, right: 4}
	assert unsafe { *field } == 3
	unsafe { *field = change(pointer) }
	assert pair.left == 5
	assert pair.right == 8
	assert field == &pair.left
	assert field != &pair.right
}
') or { panic(err) }
}

fn test_eval_reference_calls_methods_and_indexed_targets() {
	mut e := create()
	e.run_text('
struct Box {
mut:
	value int
	items []int
}

fn increment(pointer &int) {
	unsafe { *pointer += 2 }
}

fn (mut box Box) increment() {
	box.value++
}

fn (box &Box) get() int {
	return box.value
}

fn main() {
	mut value := 2
	pointer := &value
	increment(pointer)
	assert value == 4
	assert pointer == &value
	refs := [pointer]
	unsafe { *refs[0] += 3 }
	assert value == 7
	mut box := &Box{value: 1, items: [2, 3]}
	box.increment()
	assert box.get() == 2
	box.items[0] = 5
	box.items[1]++
	assert box.items == [5, 4]
}
') or { panic(err) }
}

fn test_eval_mut_parameters_and_implicit_receivers_share_referenced_storage() {
	mut e := create()
	e.run_text('
struct Counter {
mut:
	value int
}

fn (counter &Counter) address() &Counter {
	return counter
}

fn update(mut value Counter, pointer &Counter) {
	value.value = 8
	assert pointer.value == 8
}

fn rebind(mut pointer &Counter, other &Counter) {
	pointer = other
}

fn main() {
	mut value := Counter{value: 1}
	update(mut value, &value)
	assert value.value == 8
	mut other := Counter{value: 3}
	mut pointer := &value
	rebind(mut pointer, &other)
	unsafe { pointer.value = 9 }
	assert other.value == 9
	assert value.value == 8
	mut counter := Counter{value: 1}
	alias := counter.address()
	assert alias == &counter
	unsafe { alias.value = 4 }
	assert counter.value == 4
}
') or { panic(err) }
}

fn test_eval_global_references_observe_direct_and_indirect_writes() {
	mut e := create()
	e.run_text('
__global counter int

fn address() &int {
	return &counter
}

fn main() {
	pointer := address()
	counter = 5
	assert unsafe { *pointer } == 5
	unsafe { *pointer += 1 }
	assert counter == 6
}
') or { panic(err) }
}

fn test_eval_references_distinguish_nil_from_absent_options() {
	mut e := create()
	e.run_text('
struct Node {
	next &Node
}

fn main() {
	node := Node{}
	assert isnil(node.next)
	assert !isnil(&node)
	pointer := unsafe { &int(nil) }
	assert isnil(pointer)
}
') or { panic(err) }
	assert !e.value_eq(ReferenceValue{}, void_value())
}

fn test_eval_nil_reference_dereference_reports_an_error() {
	mut e := create()
	e.run_text('fn main() { pointer := unsafe { &int(nil) }; println(unsafe { *pointer }) }') or {
		assert err.msg().contains('cannot dereference a nil pointer')
		return
	}
	assert false, 'dereferencing nil must fail'
}

fn test_eval_native_pointer_cast_and_arithmetic_are_rejected() {
	for source in [
		'fn main() { pointer := unsafe { &int(123) }; println(pointer) }',
		'fn main() { value := 1; pointer := &value; println(unsafe { pointer + 1 }) }',
		'fn main() { value := u32(1); pointer := unsafe { &u8(&value) }; println(unsafe { *pointer }) }',
		'fn main() { value := u32(1); address := voidptr(&value); pointer := unsafe { &u8(address) }; println(unsafe { *pointer }) }',
		'fn main() { value := u32(1); address := u64(voidptr(&value)); pointer := unsafe { &u8(address) }; println(unsafe { *pointer }) }',
	] {
		mut e := create()
		e.run_text(source) or {
			assert err.msg().contains('pointer'), err.msg()
			continue
		}
		assert false, 'native memory operations must not be emulated as integer arithmetic'
	}
}

fn test_eval_managed_pointer_can_roundtrip_through_voidptr() {
	mut e := create()
	e.run_text('
fn main() {
	mut value := 3
	address := voidptr(&value)
	pointer := unsafe { &int(address) }
	unsafe { *pointer += 4 }
	assert value == 7
	assert pointer == &value
}
') or { panic(err) }
}

fn test_eval_dynamic_element_addresses_keep_their_allocation_after_rebinding() {
	for source in [
		'fn main() { mut values := [1, 2]; pointer := unsafe { &values[0] }; values = [3]; assert unsafe { *pointer } == 1; unsafe { *pointer = 8 }; assert values == [3] }',
		'struct Box { mut: value int }\nfn leak(mut value Box) &Box { return &value }\nfn main() { mut values := [Box{value: 1}]; pointer := leak(mut values[0]); values = [Box{value: 9}]; assert pointer.value == 1; unsafe { pointer.value = 7 }; assert values[0].value == 9 }',
		'struct Box { value int }\nfn leak(value &Box) &Box { return value }\nfn main() { values := [Box{value: 1}]; pointer := leak(values[0]); assert pointer.value == 1 }',
		'struct Box { value int }\nfn leak(value &Box) &&Box { return &value }\nfn main() { values := [Box{value: 1}]; pointer := leak(values[0]); assert unsafe { (*pointer).value } == 1 }',
	] {
		mut e := create()
		e.run_text(source) or { panic(err) }
	}
}

fn test_eval_borrow_validation_preserves_mut_arguments_and_reference_cycles() {
	mut e := create()
	e.run_text('
struct Node {
mut:
	value int
	next &Node = unsafe { nil }
}

fn increment(mut node Node) {
	node.value++
}

fn identity(node &Node) &Node {
	return node
}

fn main() {
	mut values := [Node{value: 1}]
	increment(mut values[0])
	assert values[0].value == 2
	mut head := &Node{value: 4}
	head.next = head
	returned := identity(head)
	assert returned == head
	assert returned.next == head
	assert returned.value == 4
}
') or { panic(err) }
}

fn test_eval_unsupported_pointer_defaults_propagate_errors() {
	mut e := create()
	e.run_text('struct Invalid { pointer &int = unsafe { &int(123) } }\nfn main() { value := Invalid{}; println(value) }') or {
		assert err.msg().contains('native pointer casts are not supported')
		return
	}
	assert false, 'unsupported pointer defaults must not silently become nil'
}

fn test_eval_unsupported_pointer_constants_in_defaults_preserve_their_error() {
	mut e := create()
	e.run_text('const invalid_pointer = unsafe { &int(123) }\nstruct Invalid { pointer &int = invalid_pointer }\nfn main() { value := Invalid{}; println(value) }') or {
		assert err.msg().contains('constant `main.invalid_pointer`'), err.msg()
		assert err.msg().contains('native pointer casts are not supported'), err.msg()
		assert !err.msg().contains('C-backed'), err.msg()
		return
	}
	assert false, 'a failed pointer constant must not turn into a default nil pointer'
}

fn test_eval_references_remain_unavailable_during_comptime_evaluation() {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('reference_comptime.v', 'fn pointer() &int { value := 1; return &value }\nconst answer = pointer()')
	e.prepare_comptime(a)!
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			e.evaluate_comptime(a.child(&node, 0), 'main', 'reference_comptime.v', 0) or {
				assert err.msg().contains('pointer operations are not available at compile time')
				return
			}
		}
	}
	assert false, 'managed runtime storage must not become available to vmeta'
}

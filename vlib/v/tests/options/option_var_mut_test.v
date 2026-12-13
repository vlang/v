module main

fn test_mutable_string_option_none() {
	mut entrykey := ?string(none)
	mut res := false
	if entrykey != none {
		println('entrykey is a string')
		println(entrykey.len)
		println(entrykey)
		res = entrykey.len > 0
	} else {
		assert true
	}
	assert !res
}

fn test_non_none() {
	mut entrykey := ?string('foobar')
	if entrykey != none {
		println(entrykey)
		assert entrykey.len == 6
	} else {
		assert false
	}
}

fn test_mutate_optional_array_elements() {
	mut data := [3]?int{}

	for mut d in data {
		d = ?int(1)
		assert '${d}' == 'Option(1)'
	}

	for i in 0 .. data.len {
		data[i] = ?int(3)
	}
	assert '${data}' == '[Option(3), Option(3), Option(3)]'
}

struct Abc {
	a int
}

fn foo(mut baz ?Abc) {
	baz = Abc{
		a: 3
	}
	println(baz)
	dump(baz)
}

fn test_replace_optional_struct_argument() {
	mut a := ?Abc{
		a: 2
	}
	assert a?.a == 2
	dump(a)
	foo(mut a)
	println('--')
	dump(a)
	assert a?.a == 3
}

@[heap]
interface IGameObject {
mut:
	name       string
	parent     ?&IGameObject
	next       ?&IGameObject
	child      ?&IGameObject
	last_child ?&IGameObject
}

@[heap]
struct GameObject implements IGameObject {
mut:
	name       string
	parent     ?&IGameObject
	next       ?&IGameObject
	child      ?&IGameObject
	last_child ?&IGameObject
}

fn test_walk_optional_interface_links() {
	mut v1 := &GameObject{
		name: 'v1'
	}
	v1.next = &GameObject{
		name: 'v2'
	}

	mut next := v1.next
	for {
		if next != none {
			eprintln(next.name)
			assert next.name == 'v2'
			next = next.next
		} else {
			break
		}
	}
	assert next == none
}

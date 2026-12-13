// vtest build: !msvc // error C2099: initializer is not a constant
struct Abc {
	prev &Abc = unsafe { nil }
}

const linked_nodes = [Abc{unsafe { nil }}, Abc{unsafe { &linked_nodes[0] }},
	Abc{unsafe { &linked_nodes[1] }}]!

fn test_fixed_array() {
	eprintln(linked_nodes)
	eprintln(voidptr(&linked_nodes[0]))
	eprintln(voidptr(&linked_nodes[1]))
	eprintln(voidptr(&linked_nodes[2]))
	eprintln(voidptr(linked_nodes[0].prev))
	eprintln(voidptr(linked_nodes[1].prev))
	eprintln(voidptr(linked_nodes[2].prev))
	assert voidptr(&linked_nodes[0]) == voidptr(linked_nodes[1].prev)
	assert voidptr(&linked_nodes[1]) == voidptr(linked_nodes[2].prev)
}

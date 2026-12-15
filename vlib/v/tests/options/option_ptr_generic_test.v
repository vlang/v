@[heap]
struct Node[T] {
mut:
	value T
	next  ?&Node[T]
}

fn print_t(node ?&Node[int]) ?&Node[int] {
	println(node)
	assert node == none
	return node
}

fn test_generic_node_missing_next_pointer() {
	n := Node[int]{
		value: 5
	}
	t := print_t(n.next)
	assert t == none
}

struct ObjectDesc {
	typ u32
	ptr voidptr
}

struct ABCD {}

pub fn cast_object_desc[H](desc &ObjectDesc) ?H {
	$if H is &ABCD {
		if desc.typ == 12 { // desc == ABCD
			return unsafe { &ABCD(desc.ptr) }
		}
	}
	return none
}

fn test_generic_pointer_return() {
	obj := ABCD{}
	a := cast_object_desc[&ABCD](ObjectDesc{ typ: 12, ptr: voidptr(&obj) })
	dump(a)
	assert *a? == obj
}

// `==` on two struct pointers that are not immutable reference parameters compares
// the pointees by value. The comparison reads them in place, without copying.
struct EqInPlaceNode {
mut:
	id    int
	count u64
	name  string
}

struct EqInPlaceOuter {
	inner EqInPlaceNode
	tags  []string
}

struct EqInPlaceKeyed {
	key     int
	ignored int
}

fn (a EqInPlaceKeyed) == (b EqInPlaceKeyed) bool {
	return a.key == b.key
}

// eq_in_place_index_of takes `targets` as an array: an immutable `&EqInPlaceNode`
// parameter would request pointer identity instead.
fn eq_in_place_index_of(list []&EqInPlaceNode, targets []&EqInPlaceNode) int {
	target := targets[0]
	for i := 0; i < list.len; i++ {
		if list[i] == target {
			return i
		}
	}
	return -1
}

fn eq_in_place_same_reference(a &EqInPlaceNode, b &EqInPlaceNode) bool {
	return a == b
}

fn test_struct_pointer_locals_compare_values() {
	a := &EqInPlaceNode{
		id:   7
		name: 'n'
	}
	b := &EqInPlaceNode{
		id:   7
		name: 'n'
	}
	c := &EqInPlaceNode{
		id:   8
		name: 'n'
	}
	assert a == b
	assert !(a != b)
	assert a != c
	assert !(a == c)
	assert a == a
}

fn test_struct_pointer_array_elements_compare_values() {
	n0 := &EqInPlaceNode{
		id: 1
	}
	n1 := &EqInPlaceNode{
		id: 2
	}
	copy_of_n1 := &EqInPlaceNode{
		id: 2
	}
	missing := &EqInPlaceNode{
		id: 3
	}
	list := [n0, n1]
	assert eq_in_place_index_of(list, [n1]) == 1
	assert eq_in_place_index_of(list, [copy_of_n1]) == 1
	assert eq_in_place_index_of(list, [missing]) == -1
	assert list[0] != list[1]
	assert list[1] == copy_of_n1
}

fn test_struct_pointer_nil_operands() {
	a := &EqInPlaceNode{}
	nil_node := unsafe { &EqInPlaceNode(nil) }
	assert nil_node == nil_node
	assert a != nil_node
	assert nil_node != a
}

fn test_nested_struct_pointers_compare_values() {
	a := &EqInPlaceOuter{
		inner: EqInPlaceNode{
			id: 1
		}
		tags:  ['x']
	}
	b := &EqInPlaceOuter{
		inner: EqInPlaceNode{
			id: 1
		}
		tags:  ['x']
	}
	c := &EqInPlaceOuter{
		inner: EqInPlaceNode{
			id: 1
		}
		tags:  ['y']
	}
	outers := [a, c]
	assert a == b
	assert a != c
	assert outers[0] == b
	assert outers[1] != b
}

fn test_struct_pointer_and_value_compare_values() {
	a := &EqInPlaceNode{
		id: 5
	}
	list := [a]
	value := EqInPlaceNode{
		id: 5
	}
	other := EqInPlaceNode{
		id: 6
	}
	assert *a == value
	assert list[0] == value
	assert value == list[0]
	assert list[0] != other
}

fn test_struct_pointer_equality_uses_overloaded_operator() {
	a := &EqInPlaceKeyed{1, 2}
	b := &EqInPlaceKeyed{1, 3}
	c := &EqInPlaceKeyed{2, 2}
	list := [a, c]
	assert a == b
	assert a != c
	assert list[0] == b
	assert list[1] != b
}

fn test_reference_parameters_keep_pointer_identity() {
	a := &EqInPlaceNode{
		id: 1
	}
	b := &EqInPlaceNode{
		id: 1
	}
	assert eq_in_place_same_reference(a, a)
	assert !eq_in_place_same_reference(a, b)
}

fn test_mutable_struct_pointer_loop_values_compare_values() {
	target := &EqInPlaceNode{
		id: 2
	}
	mut list := [&EqInPlaceNode{
		id: 1
	}, &EqInPlaceNode{
		id: 2
	}]
	mut found := 0
	for mut node in list {
		if node == target {
			found++
			node.count++
		}
	}
	assert found == 1
	assert list[1].count == 1
}

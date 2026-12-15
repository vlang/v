module main

interface IGameObject {
mut:
	name     string
	parent   ?&IGameObject
	children []&IGameObject
	add_child(mut o IGameObject)
}

@[heap]
struct GameObject implements IGameObject {
mut:
	name     string
	parent   ?&IGameObject
	children []&IGameObject
}

fn (mut gameobject GameObject) add_child(mut o IGameObject) {
	o.parent = gameobject
	gameobject.children << o
}

fn test_optional_interface_parent() {
	mut v1 := &GameObject{
		name: 'v1'
	}
	mut v2 := &GameObject{
		name: 'v2'
	}
	v1.add_child(mut v2)
	if v1.children[0].parent != none {
		assert '${v1.children[0].parent.name}' == 'v1'
	}
}

struct Node {
pub mut:
	parent ?&Node
	id     int
}

fn set_trace(n &Node) int {
	if n.parent != none {
		set_trace(n.parent)
		assert n.id != 0
	} else {
		assert n.id == 1
	}
	return n.id
}

fn test_recursive_parent_unwrap() {
	mut initial_node := &Node{
		parent: none
		id:     1
	}
	mut child_node := &Node{
		parent: initial_node
		id:     2
	}
	assert set_trace(child_node) == 2
}

struct Tree {
mut:
	nr_elems int
	parent   ?&Tree
}

fn (mut t Tree) set_nr_elems(name string, value int) {
	t.parent or { return }.nr_elems = value
}

fn test_assign_through_optional_parent() {
	parent := Tree{
		nr_elems: 11
	}
	mut child := Tree{
		parent: unsafe { &parent }
	}
	child.set_nr_elems('Buzz', 123)
	assert child.parent or { return }.nr_elems == 123
}

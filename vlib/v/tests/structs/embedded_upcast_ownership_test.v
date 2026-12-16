// vtest vflags: -d ownership -gc none

struct Node {
	name string
}

struct Styled {
	Node
	style int
}

fn node_name(node Node) string {
	return node.name
}

fn test_dereferenced_embedded_struct_upcast() {
	styled := &Styled{
		Node:  Node{ name: 'box' }
		style: 1
	}
	assert node_name(*styled) == 'box'
}

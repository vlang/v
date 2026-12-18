interface RecursiveLink {
	next ?&RecursiveLink
}

struct RecursiveNode implements RecursiveLink {
	next ?&RecursiveLink
}

fn test_recursive_interface_pointer_field() {
	node := RecursiveLink(RecursiveNode{})
	assert node.next == none
}

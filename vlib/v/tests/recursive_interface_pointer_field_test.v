interface RecursiveLink {
	next  ?&RecursiveLink
	value int
}

struct RecursiveNode implements RecursiveLink {
	next  ?&RecursiveLink
	value int
}

fn test_recursive_interface_pointer_field() {
	tail := RecursiveLink(RecursiveNode{ value: 42 })
	head := RecursiveLink(RecursiveNode{ next: &tail })
	next := head.next or { panic('missing link') }
	assert next.value == 42
	assert next.next == none
}

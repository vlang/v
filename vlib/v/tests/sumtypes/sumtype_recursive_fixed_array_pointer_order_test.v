type Link = int | &[2]Entry

struct Entry {
	next Target
}

struct Target {
	link Link
}

fn test_recursive_array_pointer_variant_allows_by_value_struct_dependencies() {
	entry := Entry{ next: Target{ link: 7 } }
	assert entry.next.link is int
}

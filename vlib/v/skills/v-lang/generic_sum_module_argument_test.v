import v.tests.generics.sum_cast_main_arg as tree

struct View {
	x int
}

fn test_imported_sum_constructor_preserves_main_type_argument() {
	node := tree.leaf(View{ x: 1 })
	assert node is tree.Leaf[View]
	if node is tree.Leaf[View] {
		assert node.value.x == 1
	}
}

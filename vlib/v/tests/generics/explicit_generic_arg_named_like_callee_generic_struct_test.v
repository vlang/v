import v.tests.testdata.generic_names

// The module's private `Node[T]` must stay distinct from the program's `Node`
// when the latter is supplied as an explicit type argument.
struct Node {
	name string
}

fn test_explicit_type_arg_named_like_a_generic_struct_of_the_callee_module() {
	node := generic_names.make_node[Node]('leaf')
	assert node.name == 'leaf'
}

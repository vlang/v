struct Branch {
	value &Tree
}

struct Leaf {
	x int
}

type Tree = Branch | Leaf

fn is_branch(t Tree) bool {
	return t is Branch
}

fn test_recursive_variant_keeps_its_value_field() {
	leaf := Tree(Leaf{42})
	assert !is_branch(leaf)
	assert is_branch(Branch{ value: &leaf })
	branch := Branch{ value: &leaf }
	assert is_branch(branch)
	tree := Tree(branch)
	assert tree is Branch
	if tree is Branch {
		assert tree.value is Leaf
	}
}

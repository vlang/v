struct RecursiveEqualityNode {
	name     string
	children []RecursiveEqualityNode
}

fn recursive_equality_tree(depth int, leaf string) RecursiveEqualityNode {
	if depth == 0 {
		return RecursiveEqualityNode{ name: [leaf, ''].join('') }
	}
	return RecursiveEqualityNode{
		name:     ['branch', depth.str()].join('')
		children: [recursive_equality_tree(depth - 1, leaf)]
	}
}

fn test_recursive_struct_equality_compares_content_at_every_depth() {
	for depth in [1, 2, 5] {
		a := recursive_equality_tree(depth, ['le', 'af'].join(''))
		b := recursive_equality_tree(depth, ['l', 'eaf'].join(''))
		different := recursive_equality_tree(depth, 'other')
		assert a == b
		assert !(a != b)
		assert a != different
		assert !(a == different)
		assert [a] == [b]
		assert a in [different, b]
		left_map := {
			'node': a
		}
		right_map := {
			'node': b
		}
		different_map := {
			'node': different
		}
		assert left_map == right_map
		assert left_map != different_map
	}
}

struct RecursiveEqualityParent {
	name     string
	branches []RecursiveEqualityBranch
}

struct RecursiveEqualityBranch {
	value   string
	parents []RecursiveEqualityParent
}

fn mutually_recursive_equality_tree(value string) RecursiveEqualityParent {
	return RecursiveEqualityParent{
		name:     'root'
		branches: [RecursiveEqualityBranch{
			value:   'branch'
			parents: [RecursiveEqualityParent{
				name: [value, ''].join('')
			}]
		}]
	}
}

fn test_mutually_recursive_struct_equality_compares_allocated_strings() {
	a := mutually_recursive_equality_tree(['le', 'af'].join(''))
	b := mutually_recursive_equality_tree(['l', 'eaf'].join(''))
	assert a == b
	assert a != mutually_recursive_equality_tree('other')
}

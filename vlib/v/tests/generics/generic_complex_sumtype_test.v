struct Empty {}

struct Node[T] {
	value T
	left  &Tree[T]
	right &Tree[T]
}

type Tree[T] = Empty | Node[T]

// return size(number of nodes) of BST
fn size[T](tree Tree[T]) int {
	return match tree {
		Empty { 0 }
		Node[T] { 1 + size[T](tree.left) + size[T](tree.right) }
	}
}

// insert a value to BST
fn insert[T](tree Tree[T], x T) Tree[T] {
	return match tree {
		Empty {
			Node[T]{x, &Tree[T](tree), &Tree[T](tree)}
		}
		Node[T] {
			if x == tree.value {
				tree
			} else if x < tree.value {
				Node[T]{
					...tree
					left: &Tree[T](insert[T](tree.left, x))
				}
			} else {
				Node[T]{
					...tree
					right: &Tree[T](insert[T](tree.right, x))
				}
			}
		}
	}
}

// whether able to find a value in BST
fn search[T](tree Tree[T], x T) bool {
	return match tree {
		Empty {
			false
		}
		Node[T] {
			if x == tree.value {
				true
			} else if x < tree.value {
				search[T](tree.left, x)
			} else {
				search[T](tree.right, x)
			}
		}
	}
}

// find the minimal value of a BST
fn min[T](tree Tree[T]) T {
	return match tree {
		Empty {
			1e100
		}
		Node[T] {
			if tree.value < min[T](tree.left) {
				tree.value
			} else {
				min[T](tree.left)
			}
		}
	}
}

// delete a value in BST (if nonexistent do nothing)
fn delete[T](tree Tree[T], x T) Tree[T] {
	return match tree {
		Empty {
			tree
		}
		Node[T] {
			if tree.left is Node[T] && tree.right is Node[T] {
				if x < tree.value {
					Node[T]{
						...tree
						left: &Tree[T](delete[T](tree.left, x))
					}
				} else if x > tree.value {
					Node[T]{
						...tree
						right: &Tree[T](delete[T](tree.right, x))
					}
				} else {
					Node[T]{
						...tree
						value: min[T](tree.right)
						right: &Tree[T](delete[T](tree.right, min[T](tree.right)))
					}
				}
			} else if tree.left is Node[T] {
				if x == tree.value {
					tree.left
				} else {
					Node[T]{
						...tree
						left: &Tree[T](delete[T](tree.left, x))
					}
				}
			} else {
				if x == tree.value {
					*tree.right
				} else {
					Node[T]{
						...tree
						right: &Tree[T](delete[T](tree.right, x))
					}
				}
			}
		}
	}
}

fn test_generics_complex_sumtype() {
	mut tree := Tree[f64](Empty{})
	input := [0.3, 0.2, 0.5, 0.0, 0.6, 0.8, 0.9, 1.0, 0.1, 0.4, 0.7]
	for i in input {
		tree = insert(tree, i)
	}
	println('[1] after insertion tree size is ${size(tree)}') // 11
	del := [-0.3, 0.0, 0.3, 0.6, 1.0, 1.5]
	for i in del {
		tree = delete(tree, i)
	}
	print('[2] after deletion tree size is ${size(tree)}, ') // 7
	print('and these elements were deleted: ') // 0.0 0.3 0.6 1.0
	for i in input {
		if !search(tree, i) {
			print('${i} ')
		}
	}
	println('')
	assert size(tree) == 7
}

struct ListNode[T] {
	value T
mut:
	next &ListTree[T]
}

type ListTree[T] = Empty | ListNode[T]

fn create[T]() ListTree[T] {
	empty := ListTree[T](Empty{})
	mut curr := ListNode[T]{10, &empty}
	for _ in 0 .. 10 {
		curr.next = &ListTree[T](ListNode[T]{20, &empty})
	}

	return curr
}

fn create_node[T](args []T) ListTree[T] {
	empty := ListTree[T](Empty{})
	if args.len == 0 {
		return empty
	}

	mut curr := ListNode[T]{args[0], &empty}

	for i := 1; i < args.len; i += 1 {
		curr.next = &ListTree[T](ListNode[T]{args[i], &empty})
		curr = curr.next as ListNode[T]
	}

	return curr
}

fn merge_nodes[T](head ListTree[T]) ListTree[T] {
	println('${head}')

	return Empty{}
}

fn test_generic_sumtype_cast() {
	node := create_node[int]([0, 3, 1, 0, 4, 5, 2, 0])
	merge_nodes(node)
	create[int]()
	assert true
}

struct LeafNode[T] {
	value T
	left  &Leaf[T]
	right &Leaf[T]
}

type Leaf[T] = Empty | LeafNode[T]

// return size(number of nodes) of BST
fn (leaf Leaf[T]) size[T]() int {
	return match leaf {
		Empty { 0 }
		LeafNode[T] { 1 + leaf.left.size() + leaf.right.size() }
	}
}

fn test_generic_sumtype_method() {
	empty := Leaf[int](Empty{})
	r := Leaf[int](LeafNode[int]{
		value: 20
		left:  &empty
		right: &empty
	})
	tree := Leaf[int](LeafNode[int]{
		value: 10
		left:  &empty
		right: &r
	})
	println(tree.size())
	assert tree.size() == 2
}

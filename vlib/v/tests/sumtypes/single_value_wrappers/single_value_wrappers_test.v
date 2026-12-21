import treebox
import treemodel

type Box = int | treebox.Branch

fn test_same_named_wrapper_unwraps_only_outside_the_sum() {
	leaf := treemodel.Tree(treemodel.Leaf{ n: 42 })
	branch := treemodel.Tree(treemodel.Branch{ value: &leaf })
	assert branch is treemodel.Branch
	box := Box(treebox.Branch{ value: leaf })
	if box is treebox.Branch {
		tree := treemodel.Tree(box)
		assert tree is treemodel.Leaf
		if tree is treemodel.Leaf {
			assert tree.n == 42
		}
	} else {
		assert false
	}
}

module treemodel

pub struct Branch {
pub:
	value &Tree
}

pub struct Leaf {
pub:
	n int
}

pub type Tree = Branch | Leaf

module other

struct Item {
	k int
}

pub fn local() int {
	return Item{}.k
}

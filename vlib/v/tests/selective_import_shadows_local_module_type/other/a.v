module other

struct Item {
	k int = 9
}

pub fn f() int {
	return Item{}.k
}

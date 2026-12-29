module m

pub struct Item {
pub:
	n int
}

pub fn find(items []Item) (?&Item, int) {
	return &items[0], 200
}

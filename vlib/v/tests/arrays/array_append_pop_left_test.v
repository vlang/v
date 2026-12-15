struct Item {
	id int
}

fn test_append_pop_left() {
	mut src := [Item{1}, Item{2}]
	mut dst := []Item{}
	dst << src.pop_left()
	assert dst == [Item{1}]
	assert src == [Item{2}]
}

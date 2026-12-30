module another_module

pub struct SomeStruct {
pub mut:
	x int
	y int
	z int
}

pub fn (s SomeStruct) some_method() int {
	return 999 + s.x + s.y + s.z
}

pub enum Mode as u8 {
	normal
	compact
}

// find_first returns a reference to the first item and its lookup status.
pub fn find_first(items []SomeStruct) (?&SomeStruct, int) {
	if items.len == 0 {
		return none, 404
	}
	return &items[0], 200
}

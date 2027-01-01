module appender

pub const append_nine = append_9

fn append_9(mut list []int) {
	list << 9
}

// appended calls the constant from its declaring module.
pub fn appended() []int {
	mut list := [1]
	append_nine(mut list)
	return list
}

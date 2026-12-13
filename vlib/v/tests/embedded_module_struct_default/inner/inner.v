module inner

pub struct Type {
pub mut:
	idx int
}

// get returns the index of `t`.
pub fn (t Type) get() int {
	return t.idx
}

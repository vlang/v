module aliases

struct Thing {
	k int
}

pub fn local_thing() int {
	return Thing{}.k
}

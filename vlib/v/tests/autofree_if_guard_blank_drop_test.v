// vtest vflags: -autofree -gc none
struct Sequence {
	name string
}

fn find(i int) !Sequence {
	if i < 0 {
		return error('not found')
	}
	return Sequence{'sequence ${i}'}
}

fn test_if_guard_blank_discards_result() {
	mut n := 0
	for i in 0 .. 5 {
		if _ := find(i) {
			n++
		}
	}
	assert n == 5
}

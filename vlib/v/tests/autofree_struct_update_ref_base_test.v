// vtest vflags: -autofree -gc none
// https://github.com/vlang/v/issues/35524: a struct update of a reference copies
// the fields of the reference's target, so the result and the target must not
// both free the same storage.

struct Num {
	n string
	k int
}

fn copy_of(n &Num) Num {
	return Num{
		...n
	}
}

fn test_struct_update_of_reference_keeps_base() {
	a := Num{'abc'.repeat(2), 1}
	b := copy_of(&a)
	assert b.k == 1
	assert b.n == 'abcabc'
	assert a.n.len == 6
}

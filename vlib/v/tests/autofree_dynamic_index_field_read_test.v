// vtest vflags: -autofree -gc none

// `t := xs[i].ty` reads a field of an element with an index that is not known
// at compile time. The local owns a copy of that field, so a later early
// return frees it as a `Ty`, not as the whole element.
struct Ty {
	a int
}

struct Ex {
	op string
	ty Ty
}

fn all(n int) ![]Ex {
	if n < 0 {
		return error('neg')
	}
	return [Ex{'x', Ty{2}}]
}

fn get(n int) !int {
	xs := all(n) or { return err }
	i := n - 1
	t := xs[i].ty
	for x in xs {
		if x.ty.a > 5 {
			return error('big')
		}
	}
	return t.a
}

fn test_dynamic_index_field_read() {
	assert get(1) or { 0 } == 2
	assert get(-1) or { 7 } == 7
}

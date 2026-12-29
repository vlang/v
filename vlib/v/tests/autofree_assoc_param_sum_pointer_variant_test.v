// vtest vflags: -autofree -gc none
@[heap]
struct Box {
	v int
}

type Data = &Box | int

struct Bound {
	kind string
	note string
	data Data = 0
}

fn wrap(e Bound) Bound {
	return Bound{
		...e
		kind: 'wrapped'
	}
}

fn wrap_boxed(e Bound) Bound {
	return Bound{
		...e
		kind: 'boxed'
	}
}

fn test_autofree_assoc_param_sum_pointer_variant() {
	for i in 0 .. 3 {
		x := Bound{
			kind: 'k'.repeat(i + 1)
			note: 'o'.repeat(i + 1)
		}
		w := wrap(x)
		assert w.kind == 'wrapped'
		assert w.note == 'o'.repeat(i + 1)
		assert x.note == 'o'.repeat(i + 1)
	}
	// The sum field also holds an owned pointer variant here, so the
	// struct update must deep-copy it instead of sharing the box.
	for i in 0 .. 3 {
		x := Bound{
			kind: 'k'.repeat(i + 1)
			note: 'o'.repeat(i + 1)
			data: &Box{ v: i }
		}
		w := wrap_boxed(x)
		assert w.kind == 'boxed'
		assert w.note == 'o'.repeat(i + 1)
		assert x.note == 'o'.repeat(i + 1)
		if w.data is &Box {
			assert w.data.v == i
		} else {
			assert false, 'expected &Box variant'
		}
		if x.data is &Box {
			assert x.data.v == i
		} else {
			assert false, 'expected &Box variant'
		}
	}
}

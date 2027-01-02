// A chain of fields and indexes is checked once per level. Checking the receiver of a level
// more than once doubles the time for each level, so this file would never finish compiling.
@[heap]
struct Link {
mut:
	value int
	c     []&Link
}

fn first() int {
	return 0
}

fn test_deep_chain_of_fields_and_indexes() {
	mut x := &Link{
		value: 7
	}
	x.c << x
	// vfmt off
	assert x.c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].c[0].value == 7
	assert x.c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].c[first()].value == 7
	// vfmt on
}

// vtest vflags: -autofree -gc none

// A `!` call at the base of two selectors (`t.column(name)!.typ.kind`) takes its
// own cleanup slot, so a later `!` frees only the locals that exist at that point.
struct Type {
	kind int
}

struct Col {
	name string
	typ  Type
}

struct Table {
	columns []Col
}

fn (t Table) column(name string) !Col {
	for c in t.columns {
		if c.name == name {
			return c
		}
	}
	return error('no column ${name}')
}

fn check(n int) ! {
	if n < 0 {
		return error('negative')
	}
}

fn label(t Table, names []string, n int) !string {
	mut count := 0
	for name in names {
		if t.column(name)!.typ.kind == 1 {
			count++
		}
	}
	check(n)!
	result := 'index${count}'
	check(n - 1)!
	return result
}

fn test_propagation_under_selectors() {
	t := Table{[Col{'a', Type{1}}, Col{'b', Type{2}}]}
	assert label(t, ['a', 'b'], 1)! == 'index1'
	assert (label(t, ['a', 'b'], -1) or { err.msg() }) == 'negative'
	assert (label(t, ['a', 'b'], 0) or { err.msg() }) == 'negative'
	assert (label(t, ['c'], 1) or { err.msg() }) == 'no column c'
}

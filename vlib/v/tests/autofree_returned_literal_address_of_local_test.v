// vtest vflags: -autofree -gc none
// A local whose address goes into a returned literal (`return Outer{p: &e}`) lives on the
// heap and belongs to the result, as with `return &e`. The function must not free it.
struct Inner {
	s   string
	lim ?int
}

struct Outer {
	p &Inner
}

fn text(s string) string {
	return s.repeat(2)
}

fn in_struct(s string) Outer {
	e := Inner{
		s: text(s)
	}
	return Outer{
		p: &e
	}
}

fn in_heap_struct(s string) &Outer {
	e := Inner{
		s: text(s)
	}
	return &Outer{
		p: &e
	}
}

fn in_array(s string) []&Inner {
	e := Inner{
		s: text(s)
	}
	return [&e]
}

fn direct(s string) &Inner {
	e := Inner{ s: text(s) }
	return &e
}

// Keep the parentheses under the address operator.
// vfmt off
fn in_parenthesized_field(s string) Outer {
	e := Inner{ s: text(s) }
	return Outer{ p: &(e) }
}
// vfmt on

fn test_address_of_local_in_returned_literal() {
	for _ in 0 .. 3 {
		a := in_struct('a')
		assert a.p.s == 'aa'
		b := in_heap_struct('b')
		assert b.p.s == 'bb'
		c := in_array('c')
		assert c[0].s == 'cc'
		d := direct('d')
		assert d.s == 'dd'
		e := in_parenthesized_field('e')
		assert e.p.s == 'ee'
	}
}

type ReturnedTableRef = &map[string]int

@[noinline]
fn map_in_pointer_alias() ReturnedTableRef {
	mut table := {
		'first': 3
	}
	return ReturnedTableRef(&table)
}

fn test_returned_map_pointer_alias_keeps_storage_under_autofree() {
	ref := map_in_pointer_alias()
	(*ref)['first'] += 2
	assert (*ref)['first'] == 5
}

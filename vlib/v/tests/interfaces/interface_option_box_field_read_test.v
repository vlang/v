// A field read through an interface must see the object it boxes, also when the
// object reached the interface wrapped in an option (`?&T` into `?Interface`),
// and also in a function that comes before the one that boxes it.
interface Named {
	name string
	value() int
}

@[heap]
struct Conc {
mut:
	name string
	n    int
}

fn (c &Conc) value() int {
	return c.n
}

// Each way of boxing has its own concrete type, as boxing one type marks it for all.
@[heap]
struct FieldConc {
mut:
	name string
}

fn (c &FieldConc) value() int {
	return 0
}

@[heap]
struct NestedConc {
mut:
	name string
}

fn (c &NestedConc) value() int {
	return 0
}

struct Source {
	c ?&FieldConc
}

struct NestedSource {
	c ?&NestedConc
}

struct Outer {
	source NestedSource
}

struct Holder {
mut:
	slot ?Named
}

fn read_before_the_box(h Holder) string {
	slot := h.slot or { return 'none' }
	return slot.name
}

fn box_from_a_parameter(c ?&Conc) Holder {
	mut h := Holder{}
	h.slot = c
	return h
}

fn box_from_a_local(c &Conc) Holder {
	o := ?&Conc(c)
	mut h := Holder{}
	h.slot = o
	return h
}

fn box_from_a_field(s Source) Holder {
	mut h := Holder{}
	h.slot = s.c
	return h
}

fn box_from_a_nested_field(o Outer) Holder {
	mut h := Holder{}
	h.slot = o.source.c
	return h
}

fn read_after_the_box(h Holder) string {
	slot := h.slot or { return 'none' }
	return slot.name
}

fn test_a_field_read_sees_a_change_made_after_an_option_box() {
	mut c := &Conc{
		name: 'old'
		n:    1
	}
	from_param := box_from_a_parameter(?&Conc(c))
	from_local := box_from_a_local(c)
	mut fc := &FieldConc{
		name: 'old'
	}
	mut nc := &NestedConc{
		name: 'old'
	}
	from_field := box_from_a_field(Source{ c: fc })
	from_nested := box_from_a_nested_field(Outer{ source: NestedSource{ c: nc } })
	c.name = 'new'
	fc.name = 'new'
	nc.name = 'new'
	assert read_before_the_box(from_param) == 'new'
	assert read_after_the_box(from_param) == 'new'
	assert read_before_the_box(from_local) == 'new'
	assert read_after_the_box(from_local) == 'new'
	assert read_before_the_box(from_field) == 'new'
	assert read_before_the_box(from_nested) == 'new'
}

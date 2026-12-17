// vtest vflags: -autofree -gc none
// A struct literal that reads an array element leaves the element in the array.
// The struct gets its own copy, so destroying both the struct and the array frees
// each value once.
struct Column {
	name string
	tags []string
	n    int
}

struct Holder {
	s string
	c Column
}

// Built at runtime: a constant string would be folded into a literal, whose frees
// do nothing.
fn text(s string) string {
	return s.repeat(2)
}

fn test_struct_update_from_array_element_keeps_element() {
	columns := [Column{text('v'), [text('t')], 1}]
	c := Column{
		...columns[0]
		n: 2
	}
	assert c.name == 'vv'
	assert c.tags == ['tt']
	assert c.n == 2
	assert columns[0].name == 'vv'
	assert columns[0].tags == ['tt']
	assert columns[0].n == 1
}

fn test_struct_field_from_array_element_keeps_element() {
	names := [text('n')]
	columns := [Column{text('c'), [text('u')], 3}]
	h := Holder{
		s: names[0]
		c: columns[0]
	}
	assert h.s == 'nn'
	assert h.c.tags == ['uu']
	assert names[0] == 'nn'
	assert columns[0].name == 'cc'
	assert columns[0].tags == ['uu']
}

fn update_outlives_array(s string) Column {
	columns := [Column{text(s), [text('t')], 1}]
	return Column{
		...columns[0]
	}
}

fn test_copy_outlives_the_array() {
	c := update_outlives_array('o')
	assert c.name == 'oo'
	assert c.tags == ['tt']
}

fn nested_update_outlives_array(s string) Holder {
	columns := [Column{text(s), [text('t')], 1}]
	return Holder{
		s: text('h')
		c: Column{
			...columns[0]
			n: 2
		}
	}
}

fn test_nested_copy_outlives_the_array() {
	h := nested_update_outlives_array('p')
	assert h.s == 'hh'
	assert h.c.name == 'pp'
	assert h.c.tags == ['tt']
	assert h.c.n == 2
}

fn field_outlives_array(s string) Holder {
	columns := [Column{text(s), [text('t')], 1}]
	return Holder{
		c: columns[0]
	}
}

fn test_field_copy_outlives_the_array() {
	h := field_outlives_array('q')
	assert h.c.name == 'qq'
	assert h.c.tags == ['tt']
}

// A type with its own free() and a handle field but no clone() can't be copied,
// so the literal still moves it out of the array: destroying both the struct and
// the array frees it once.
struct Res {
	id    int
	frees &int = unsafe { nil }
}

fn (r &Res) free() {
	if r.frees != unsafe { nil } {
		unsafe {
			(*r.frees)++
		}
	}
}

struct ResHolder {
	r Res
}

fn test_custom_free_field_from_array_element_is_freed_once() {
	mut frees := 0
	{
		items := [Res{
			id:    1
			frees: &frees
		}]
		h := ResHolder{
			r: items[0]
		}
		assert h.r.id == 1
	}
	assert frees == 1
}

fn test_custom_free_update_from_array_element_is_freed_once() {
	mut frees := 0
	{
		items := [Res{
			id:    2
			frees: &frees
		}]
		r := Res{
			...items[0]
		}
		assert r.id == 2
	}
	assert frees == 1
}

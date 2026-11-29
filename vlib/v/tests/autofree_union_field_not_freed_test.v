// vtest vflags: -autofree -gc none
// Dropping a value that holds a union must not free a union member: any member may
// be the one that is set. Only the union's own `free()` knows which one to drop.
union Internal {
mut:
	int_value    i64
	string_value string
}

struct Value {
	is_string bool
	name      string
	v         Internal
}

type Node = Value | int

fn text(s string) string {
	return s.repeat(2)
}

fn new_int(n i64) Value {
	return Value{false, text('n'), Internal{
		int_value: n
	}}
}

fn test_replaced_map_value_with_union() {
	mut params := map[string]Value{}
	params['a'] = new_int(1)
	params['a'] = new_int(2)
	assert unsafe { params['a'].v.int_value } == 2
	assert params['a'].name == 'nn'
}

fn test_array_of_values_with_union() {
	mut values := [new_int(3), new_int(4)]
	values[0] = new_int(5)
	assert unsafe { values[0].v.int_value } == 5
	assert unsafe { values[1].v.int_value } == 4
}

fn drop_sum(n i64) i64 {
	node := Node(new_int(n))
	if node is Value {
		return unsafe { node.v.int_value }
	}
	return 0
}

fn test_sum_type_with_union() {
	assert drop_sum(6) == 6
	assert drop_sum(7) == 7
}

union Counted {
mut:
	n     i64
	frees &int
}

fn (u &Counted) free() {
	unsafe {
		(*u.frees)++
	}
}

struct CountedHolder {
	name string
	c    Counted
}

fn drop_counted(frees &int) {
	h := CountedHolder{
		name: text('h')
		c:    Counted{
			frees: frees
		}
	}
	assert h.name == 'hh'
}

fn test_union_with_free_method_is_dropped() {
	mut frees := 0
	drop_counted(&frees)
	assert frees == 1
}

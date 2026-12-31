struct ValueMenu {
	name string
}

fn (mut v ValueMenu) resp(resp []u8) {
	println('menu ${v.name} ${resp}')
}

fn value_resp[T](mut t T, r []u8) {
	$if T is $array {
		value_array_resp(mut t, r)
	}
}

fn value_array_resp[T](mut t T, r []u8) {
	$if T is []ValueMenu {
		for _, mut i in t { // mut i -> C error
			i.resp(r)
		}
		for i := 0; i < t.len; i++ { // WORKAROUND
			t[i].resp(r)
		}
	}
}

struct Colors {
mut:
	normal []ValueMenu = [ValueMenu{'blink'}, ValueMenu{'hue'}]
}

fn (c &Colors) resp(resp []u8) {
	$for f in c.fields {
		mut m := c.$(f.name)
		value_resp(mut m, resp)
	}
}

fn test_main() {
	colors := &Colors{}
	colors.resp([u8(0), 1, 2])
	assert true
}

fn type_and_value[T](x T) string {
	return '${T.name}:${x}'
}

fn same[T](x T) T {
	return x
}

fn option_payload_type[T](x ?T) string {
	return if _ := x { T.name } else { 'none' }
}

fn first_type_and_value[T](mut list []T) string {
	for mut x in list {
		return type_and_value(x)
	}
	return ''
}

// The variable is stored as a reference to the element, but its type is the element's.
fn test_for_mut_variable_as_generic_argument() {
	mut seen := []string{}
	mut list := [1, 2]
	for mut x in list {
		x++
		seen << type_and_value(x)
		y := same(x)
		x++
		assert y == x - 1
	}
	for i, mut x in list {
		seen << type_and_value(x) + ' at ${i}'
	}
	assert list == [3, 4]
	mut fixed := [5, 6]!
	for mut x in fixed {
		seen << type_and_value(x)
	}
	mut words := {
		'a': 'b'
	}
	for _, mut x in words {
		seen << type_and_value(x)
	}
	mut lists := [[7]]
	for mut x in lists {
		seen << type_and_value(x)
	}
	assert seen == ['int:2', 'int:3', 'int:3 at 0', 'int:4 at 1', 'int:5', 'int:6', 'string:b',
		'[]int:[7]']
	assert first_type_and_value(mut list) == 'int:3'
	for mut x in list {
		assert option_payload_type(x) == 'int'
	}
}

struct Counter {
mut:
	n int
}

fn (mut c Counter) type_of_receiver() string {
	return type_and_value(c).all_before(':')
}

fn count_of[T](x T) int {
	return x.n
}

fn count_up_in_generic[T](mut counters []T) {
	for mut c in counters {
		c.n++
		assert count_of(c) == c.n
	}
}

fn test_for_mut_variable_in_a_generic_function_changes_the_element() {
	mut counters := [Counter{1}]
	count_up_in_generic(mut counters)
	assert counters[0].n == 2
	mut references := [&Counter{1}]
	count_up_in_generic(mut references)
	assert references[0].n == 2
	assert counters[0].type_of_receiver() == 'Counter'
}

fn test_for_mut_variable_of_references_as_generic_argument() {
	mut menus := [&ValueMenu{'blink'}]
	for mut m in menus {
		assert same(m).name == 'blink'
		assert type_and_value(m).starts_with('&ValueMenu:')
	}
}

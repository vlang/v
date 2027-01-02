// Each literal here is allocated, because of its casts or its mixed numbers.
fn bytes() []u8 {
	return [u8(1), 2]
}

fn floats() []f64 {
	return [1.0, 2.5]
}

@[assert_continues]
fn compare_bytes(b []u8, last u8) {
	assert b == [u8(1), last]
	assert [u8(1), last] == b
	assert bytes() == [u8(1), last]
	assert [u8(1), last] == bytes()
	assert b.clone() == [u8(1), last]
	assert b == [u8(1), last], 'message ${last}'
	assert bytes() == [u8(1), last], 'message ${last}'
	assert (b == [u8(1), 2]) == (b == [u8(1), last])
}

@[assert_continues]
fn compare_bytes_ne(b []u8, last u8) {
	assert b != [u8(1), last]
	assert [u8(1), last] != b
	assert bytes() != [u8(1), last]
	assert [u8(1), last] != bytes()
}

@[assert_continues]
fn compare_floats(f []f64, last f64) {
	assert f == [1.0, last]
	assert floats() == [1.0, last]
	assert [1.0, last] == floats()
	assert f == [f64(1), last]
}

@[assert_continues]
fn with_variables(b []u8, f []f64, last u8, bytes_other []u8, floats_other []f64) {
	assert b == bytes_other
	assert bytes_other == b
	assert bytes() == bytes_other, 'message ${last}'
	assert bytes_other == bytes()
	assert f == floats_other
	assert b != bytes_other
	assert bytes() != bytes_other
}

// with_literals compares the same values as with_variables.
@[assert_continues]
fn with_literals(b []u8, f []f64, last u8) {
	assert b == [u8(1), last]
	assert [u8(1), last] == b
	assert bytes() == [u8(1), last], 'message ${last}'
	assert [u8(1), last] == bytes()
	assert f == [f64(1), last]
	assert b != [u8(1), last]
	assert bytes() != [u8(1), last]
}

fn main() {
	b := bytes()
	f := floats()
	eprintln('BEGIN pass')
	compare_bytes(b, 2)
	compare_bytes_ne(b, 5)
	compare_floats(f, 2.5)
	eprintln('END pass')
	eprintln('BEGIN fail')
	compare_bytes(b, 5)
	compare_bytes_ne(b, 2)
	compare_floats(f, 5)
	eprintln('END fail')
	for last in [u8(2), 5] {
		bytes_other := [u8(1), last]
		floats_other := [f64(1), last]
		eprintln('BEGIN variables ${last}')
		with_variables(b, f, last, bytes_other, floats_other)
		eprintln('END variables ${last}')
		eprintln('BEGIN literals ${last}')
		with_literals(b, f, last)
		eprintln('END literals ${last}')
	}
	eprintln('BEGIN panic')
	assert b == [u8(1), 5]
}

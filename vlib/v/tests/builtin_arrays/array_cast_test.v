fn test_array_cast() {
	mut keys := ['']
	unsafe {
		vp := voidptr(&keys)
		mut p := &[]string(vp)
		(*p)[0] = 'hi'
		assert *p == ['hi']
	}
	assert keys[0] == 'hi'
}

fn test_int() {
	mut arr := [2.3, 3]
	unsafe {
		vp := voidptr(&arr)
		p := &[]f64(vp)
		assert *p == arr
	}
}

fn test_ref_array_cast_to_elem_ptr_uses_array_data() {
	mut buf := []u8{len: 4}
	p := unsafe { &u8(&buf) }
	unsafe {
		p[0] = `A`
		p[1] = `B`
	}
	assert buf[0] == `A`
	assert buf[1] == `B`
}

struct Header {
mut:
	first  u8
	second u8
}

fn test_ref_array_cast_to_struct_ptr_uses_array_data() {
	mut buf := []u8{len: int(sizeof(Header))}
	header := unsafe { &Header(&buf) }
	unsafe {
		header.first = `x`
		header.second = `y`
	}
	assert buf[0] == `x`
	assert buf[1] == `y`
}

fn test_ref_array_cast_to_array_header_keeps_header_address() {
	mut arr := [1, 2]
	header := unsafe { &array(&arr) }
	assert unsafe { header.len } == 2
}

type Bytes = []u8

fn (mut b Bytes) header() &[]u8 {
	return unsafe { &[]u8(b) }
}

fn test_array_pointer_cast_keeps_live_header() {
	mut bytes := Bytes([u8(11)])
	reference := unsafe { &[]u8(bytes) }
	explicit := unsafe { &[]u8(&bytes) }
	receiver := bytes.header()
	bytes << u8(22)
	assert (*reference).len == 2
	assert reference == explicit
	assert reference == receiver
}

fn retained_header(n u8) &[]u8 {
	mut bytes := [n]
	p := unsafe { &[]u8(bytes) }
	bytes << u8(42)
	return p
}

fn test_array_pointer_cast_retains_header_after_return() {
	first := retained_header(11)
	second := retained_header(22)
	assert *first == [u8(11), 42]
	assert *second == [u8(22), 42]
}

fn header_from_value(bytes Bytes) &[]u8 {
	return unsafe { &[]u8(bytes) }
}

fn test_array_pointer_cast_from_temporary_and_value_parameter() {
	p := unsafe { &[]u8([u8(11)]) }
	q := header_from_value(Bytes([u8(22)]))
	assert *p == [u8(11)]
	assert *q == [u8(22)]
}

@[noinline]
fn header_from_if(n u8) &[]u8 {
	return unsafe { &[]u8(if n == 0 { [u8(11)] } else { [n, 42] }) }
}

@[noinline]
fn header_from_match(n u8) &[]u8 {
	return unsafe {
		&[]u8(match n {
			0 { [u8(22)] }
			else { [n, 43] }
		})
	}
}

fn test_array_pointer_cast_retains_branch_header_after_return() {
	first_if := header_from_if(0)
	second_if := header_from_if(31)
	first_match := header_from_match(0)
	second_match := header_from_match(32)
	assert first_if != second_if
	assert first_match != second_match
	assert *first_if == [u8(11)]
	assert *second_if == [u8(31), 42]
	assert *first_match == [u8(22)]
	assert *second_match == [u8(32), 43]
}

// vfmt off
@[noinline]
fn retained_parenthesized_header(n u8) &[]u8 {
	mut bytes := [n]
	p := unsafe { &[]u8((bytes)) }
	bytes << u8(42)
	return p
}
// vfmt on

fn test_array_pointer_cast_retains_parenthesized_header_after_return() {
	first := retained_parenthesized_header(11)
	second := retained_parenthesized_header(22)
	assert first != second
	assert *first == [u8(11), 42]
	assert *second == [u8(22), 42]
}

fn test_cast_array_address_to_element_pointer() {
	mut bytes := []u8{len: 2}
	address := unsafe { &u8(&bytes) }
	unsafe {
		address[0] = 42
		address[1] = 21
	}
	assert bytes == [u8(42), 21]
	assert voidptr(&bytes) != voidptr(address)
}

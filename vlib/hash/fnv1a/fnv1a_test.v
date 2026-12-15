import hash.fnv1a

struct MyStruct {
mut:
	x int
	y int
	z int
}

struct Abc {
mut:
	a [5]u64
}

fn test_fnv1a_sum32() {
	$if windows {
		return
	}
	ahash := u32(0x10bc2abf)
	a := 'apple'
	b := fnv1a.sum32_string(a)
	// The slice and pointer entry points both read the original string bytes.
	c := fnv1a.sum32(unsafe { a.str.vbytes(a.len) })
	d := unsafe { fnv1a.sum32_bytes(a.str, a.len) }
	assert b == ahash
	assert c == ahash
	assert d == ahash

	mut aa := Abc{}
	x := fnv1a.sum32_struct(aa)
	aa.a[3] = 5
	y := fnv1a.sum32_struct(aa)
	assert x != y
	mut ms := MyStruct{}
	xx := fnv1a.sum32_struct(ms)
	ms.x = 77
	yy := fnv1a.sum32_struct(ms)
	assert xx != yy
	assert x != xx
	assert y != yy
}

fn test_fnv1a_sum64() {
	$if windows {
		return
	}
	a := 'apple'
	ahash := u64(0xf74a62a458befdbf)
	b := fnv1a.sum64_string(a)
	// The slice and pointer entry points both read the original string bytes.
	c := fnv1a.sum64(unsafe { a.str.vbytes(a.len) })
	d := unsafe { fnv1a.sum64_bytes(a.str, a.len) }
	assert b == ahash
	assert c == ahash
	assert d == ahash

	mut aa := Abc{}
	x := fnv1a.sum64_struct(aa)
	aa.a[3] = 5
	y := fnv1a.sum64_struct(aa)
	assert x != y
	mut ms := MyStruct{}
	xx := fnv1a.sum64_struct(ms)
	ms.x = 77
	yy := fnv1a.sum64_struct(ms)
	assert xx != yy
	assert x != xx
	assert y != yy
}

const shift7 = u8(7)
const shift8 = u8(8)
const shift15 = u16(15)
const shift16 = u16(16)

fn test_named_constant_narrow_shift() {
	x := i8(-1)
	y := i16(-1)
	assert x >> shift7 == -1
	assert x >>> shift7 == 1
	assert x >> shift8 == 0
	assert x >>> shift8 == 0
	assert x << shift8 == 0
	assert y >> shift15 == -1
	assert y >>> shift15 == 1
	assert y >> shift16 == 0
	assert y >>> shift16 == 0
	assert y << shift16 == 0
	wide := i64(-1)
	assert wide >> shift16 == -1
	assert wide >>> shift16 == u64(281474976710655)
}

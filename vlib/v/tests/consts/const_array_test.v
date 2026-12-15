const some_arr = make_array()
const some_arr2 = make_array2()

fn make_array() [64]u8 {
	mut arr := [64]u8{}
	return arr
}

fn make_array2() []u8 {
	mut arr := []u8{}
	return arr
}

fn test_const_arrays_from_function_calls() {
	assert some_arr.len == 64
	assert some_arr2.len == 0
}

const var = [8]int{init: index}
const var2 = [8]u8{init: u8(index) * 2}

fn test_const_fixed_array_index_initializer() {
	assert var == [int(0), 1, 2, 3, 4, 5, 6, 7]!
	assert var2 == [u8(0), 2, 4, 6, 8, 10, 12, 14]!
}

struct Uint128 {
mut:
	lo u64
	hi u64
}

const zzz_test = [Uint128{1, 2}, Uint128{3, 4}]!

fn test_const_fixed_array_of_structs() {
	assert dump(zzz_test) == zzz_test
}

pub const k_palette_colors = [Pixel([u8(255), 255, 255]!), Pixel([u8(192), 192, 192]!),
	Pixel([u8(96), 96, 96]!), Pixel([u8(0), 0, 0]!)]

pub type Pixel = [3]u8
pub type Palette = []Pixel

fn test_const_array_of_fixed_array_aliases() {
	a := Palette(k_palette_colors)

	assert a[0] == [u8(255), 255, 255]!
	assert a[1] == [u8(192), 192, 192]!
	assert a[2] == [u8(96), 96, 96]!
	assert a[3] == [u8(0), 0, 0]!
}

type UUID = [16]u8

const codec_test_uuid = UUID([u8(0x6b), 0xa7, 0xb8, 0x10, 0x9d, 0xad, 0x11, 0xd1, 0x80, 0xb4, 0x00,
	0xc0, 0x4f, 0xd4, 0x30, 0xc8]!)

fn test_const_from_bytes() {
	println(codec_test_uuid)
	assert true
}

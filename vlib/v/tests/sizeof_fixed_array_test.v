#define TEST_FIXED_C_LEN 4

@[packed]
struct PackedSizeRecord {
	n_seq1        u8
	n_seq2        u8
	n_firstdata_a i32
	n_firstdata_b i32
	n_firstdata_c i32
	n_firstdata_d i32
}

const arr_len = 4
const expr_len = 2 + 2
const ptr_size = sizeof(voidptr)
const align_size = sizeof(voidptr) * 2
const str_size = sizeof(string)
const data_record_size = sizeof(PackedSizeRecord)
const arr_size = sizeof([4]u8)
const c_len = C.TEST_FIXED_C_LEN

enum ValidSizeEnum {
	three = 3
}

struct GenericSizeBox[T] {
	val T
}

fn generic_fixed_sizeof[T]() u32 {
	return sizeof([3]&T) + sizeof([2]T) + sizeof([64 - sizeof(T) % 64]u8)
}

fn test_sizeof_valid_fixed_arrays() {
	assert sizeof([4]u8) == 4
	assert sizeof([arr_len]u8) == 4
	assert sizeof([expr_len]u8) == 4
	assert sizeof([2 + 2]u8) == 4
	assert sizeof([2][3]int) == 6 * sizeof(int)
	assert sizeof([2][3][4]u8) == 24
	assert sizeof([int(ValidSizeEnum.three)]u8) == 3
	assert sizeof([sizeof(u64)]u8) == 8
	assert sizeof([sizeof(int) + 1]u8) == sizeof(int) + 1
	assert sizeof([64 - sizeof([4]u64) % 64]u8) == 32
	assert sizeof([1_024 - sizeof(u64)]u8) == 1016
	assert sizeof([$d('sizeof_fixed_array_len', 4)]u8) == 4
	assert sizeof([$d('sizeof_fixed_array_len', 4) + 1]u8) == 5
	assert sizeof([2 * $d('sizeof_fixed_array_len', 4)]u8) == 8
	assert sizeof([ptr_size]u8) == sizeof(voidptr)
	assert sizeof([align_size]u8) == sizeof(voidptr) * 2
	assert sizeof([ptr_size + 1]u8) == sizeof(voidptr) + 1
	assert sizeof([str_size]u8) == sizeof(string)
	assert sizeof([data_record_size]u8) == 18
	assert sizeof([data_record_size + 1]u8) == 19
	assert sizeof([arr_size]u8) == 4
	assert sizeof([c_len]u8) == 4
	assert sizeof([C.TEST_FIXED_C_LEN + 1]u8) == 5
	assert sizeof([2 * C.TEST_FIXED_C_LEN]u8) == 8
	assert sizeof(&[4]u8) == sizeof(voidptr)
	assert sizeof([][4]u8) == sizeof([]u8)
	assert sizeof(?[4]u8) > 4
	assert sizeof(![4]u8) > 4
	assert sizeof(map[string][4]u8) == sizeof(map[string]int)
	assert sizeof(GenericSizeBox[[4]u8]) == 4
	assert sizeof[[4]u8]() == 4
	assert $sizeof([4]u8) == 4
	assert generic_fixed_sizeof[u16]() == 3 * sizeof(voidptr) + 4 + 62
	assert !isreftype([4]u8)
	assert typeof[[4]u8]().name == '[4]u8'
}

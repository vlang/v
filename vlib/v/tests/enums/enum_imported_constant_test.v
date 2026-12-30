import v.tests.enums.enumlimits
import v.tests.enums.enumlimitsuser

const size = 100
const own_all_bits = u64(0xffffffffffffffff)
const own_half = own_all_bits >> 1
const own_third = own_all_bits / 3
const own_top_bits = int(own_all_bits >> 60)

enum Level {
	own      = size
	imported = enumlimits.size
	next
	sum      = enumlimits.derived + 1
	power    = enumlimits.size ** 2
}

enum Backed as u8 {
	a = enumlimits.bit
	b = u8(enumlimits.size) << 2
}

@[flag]
enum Access {
	read
	write = enumlimits.bit
	exec
}

enum Wide as u64 {
	low_byte = enumlimits.low_byte
	half     = enumlimits.half
	high_bit = enumlimits.high_bit
	below    = enumlimits.all_bits - 1
	all_bits = enumlimits.all_bits
}

enum OwnWide as u64 {
	shifted  = own_all_bits >> 60
	third    = own_third
	half     = own_half
	all_bits = own_all_bits
}

enum OwnTop {
	bits = own_top_bits
}

enum Selected {
	own    = main.size
	member = enumlimits.from_member
}

comptime fn double_size() int {
	return enumlimits.size * 2
}

enum Computed {
	a = double_size()
}

fn test_enum_value_from_imported_constant() {
	assert int(Level.own) == 100
	assert int(Level.imported) == 4
	assert int(Level.next) == 5
	assert int(Level.sum) == 15
	assert int(Level.power) == 16
	assert Level.imported.str() == 'imported'
	mut values := []i64{}
	$for item in Level.values {
		values << i64(item.value)
	}
	assert values == [i64(100), 4, 5, 15, 16]
}

fn test_backed_and_flag_enum_values_from_imported_constant() {
	assert u8(Backed.a) == 3
	assert u8(Backed.b) == 16
	assert int(Access.write) == 8
	assert int(Access.exec) == 16
	assert (Access.read | .write).has(.write)
}

fn test_enum_values_from_unsigned_constants() {
	assert u64(Wide.low_byte) == 255
	assert u64(Wide.half) == 0x7fffffffffffffff
	assert u64(Wide.high_bit) == u64(1) << 63
	assert u64(Wide.below) == enumlimits.all_bits - 1
	assert u64(Wide.all_bits) == enumlimits.all_bits
	assert u64(OwnWide.shifted) == 15
	assert u64(OwnWide.third) == 0x5555555555555555
	assert u64(OwnWide.half) == 0x7fffffffffffffff
	assert u64(OwnWide.all_bits) == own_all_bits
	assert int(OwnTop.bits) == 15
}

fn test_enum_values_from_main_selector_and_enum_member() {
	assert int(Selected.own) == 100
	assert int(Selected.member) == 8
}

fn test_constant_of_a_module_whose_name_is_an_alias_elsewhere() {
	assert int(enumlimits.Derived.a) == 14
}

fn test_enum_helper_reads_imported_constant() {
	assert int(Computed.a) == 8
}

fn test_import_alias_of_the_declaring_file() {
	assert int(enumlimitsuser.Level.a) == 40
	assert int(enumlimitsuser.Level.b) == 41
}

const own_all_u16 = ~u16(0)

enum IntStorage {
	ok
	all  = enumlimits.all_u32
	top  = u32(1) << 31
	next
	wide = 1099511627776
}

enum IntStorageNext {
	first = ~u32(0)
	second
}

enum Wrapped16 as u16 {
	own        = own_all_u16 + 1
	imported   = enumlimits.all_u16 + 2
	complement = ~u16(0) + 3
	below      = ~u16(0) - 1
	shifted    = u16(0xff01) << 8
	promoted   = u8(200) + u16(100)
}

enum Wrapped8 as u8 {
	negated = -u8(16) + 16
	sum     = 100 + u8(200)
	product = u8(100) * 4
}

const low_bits = -8

enum Bitwise32 as u32 {
	literal  = ~u32(5) ^ ~0
	imported = enumlimits.all_u32 ^ low_bits
	or_neg   = u32(3) | low_bits
	and_neg  = enumlimits.all_u32 & low_bits - 1
}

const own_typed = u32(5) ^ int(-1)

// The V type of every value is the type of its first operand.
enum MixedOperands as i64 {
	bitwise  = u32(5) ^ int(-1)
	constant = own_typed - 2
	imported = enumlimits.typed - 1
	low_bits = ~u32(0) ^ int(-8)
	narrow   = u8(16) | i8(-100)
	minus    = u32(11) - int(70000)
	plus     = i32(13) + u32(4000000000)
}

enum MixedU32 as u32 {
	low_bits = ~u32(0) ^ int(-8)
}

enum WrappedInt {
	zero   = ~u8(0) + 1
	signed = i8(127) + 1
	halved = (~u8(0) + 11) / 2
}

enum Wrapped32 as i64 {
	zero  = ~u32(0) + 1
	below = ~u32(0) - 1
	sum   = u32(4000000000) + u16(60000)
}

fn int_storage_index(e IntStorage) int {
	return match e {
		.ok { 1 }
		.all { 2 }
		.top { 3 }
		.next { 4 }
		.wide { 5 }
	}
}

fn test_int_enum_member_has_the_value_of_its_storage() {
	assert i64(IntStorage.all) == -1
	assert i64(IntStorage.top) == -2147483648
	assert i64(IntStorage.next) == -2147483647
	assert i64(IntStorage.wide) == 1099511627776
	all := IntStorage.all
	next := IntStorage.next
	assert i64(all) == i64(IntStorage.all)
	assert i64(next) == i64(IntStorage.next)
	assert all.str() == 'all'
	assert next.str() == 'next'
	assert int_storage_index(all) == 2
	assert int_storage_index(.top) == 3
	assert int_storage_index(next) == 4
	assert i64(IntStorageNext.first) == -1
	assert i64(IntStorageNext.second) == 0
	mut values := []i64{}
	$for item in IntStorageNext.values {
		values << i64(item.value)
	}
	assert values == [i64(-1), 0]
}

fn test_enum_value_wraps_in_the_promoted_type_like_the_run_time_value() {
	mut all_u16 := ~u16(0)
	mut c16 := u16(0xff01)
	mut a8, mut b8, mut c8 := u8(16), u8(200), u8(100)
	mut zero8, mut signed8 := u8(0), i8(127)
	mut small16 := u16(100)
	assert u16(Wrapped16.own) == all_u16 + 1
	assert u16(Wrapped16.own) == 0
	assert u16(Wrapped16.imported) == all_u16 + 2
	assert u16(Wrapped16.complement) == all_u16 + 3
	assert u16(Wrapped16.below) == all_u16 - 1
	assert u16(Wrapped16.shifted) == c16 << 8
	assert u16(Wrapped16.promoted) == b8 + small16
	assert u8(Wrapped8.negated) == -a8 + 16
	assert u8(Wrapped8.sum) == 100 + b8
	assert u8(Wrapped8.product) == c8 * 4
	assert int(WrappedInt.zero) == int(~zero8 + 1)
	assert int(WrappedInt.signed) == int(signed8 + 1)
	assert int(WrappedInt.halved) == int((~zero8 + 11) / 2)
}

fn test_bitwise_enum_value_with_a_negative_operand_equals_the_run_time_value() {
	mut five, mut three, mut all_u32 := u32(5), u32(3), ~u32(0)
	assert u32(Bitwise32.literal) == ~five ^ ~0
	assert u32(Bitwise32.literal) == 5
	assert u32(Bitwise32.imported) == all_u32 ^ low_bits
	assert u32(Bitwise32.imported) == 7
	assert u32(Bitwise32.or_neg) == three | low_bits
	assert u32(Bitwise32.and_neg) == all_u32 & low_bits - 1
}

fn test_enum_value_of_mixed_operands_equals_a_variable_that_holds_it() {
	mut five, mut eleven, mut all_u32 := u32(5), u32(11), ~u32(0)
	mut minus_one, mut minus_eight, mut big := int(-1), int(-8), int(70000)
	mut sixteen, mut neg8 := u8(16), i8(-100)
	mut thirteen, mut big32 := i32(13), u32(4000000000)
	bitwise := five ^ minus_one
	imported := enumlimits.typed
	low := all_u32 ^ minus_eight
	narrow := sixteen | neg8
	minus := eleven - big
	plus := thirteen + big32
	assert i64(MixedOperands.bitwise) == i64(bitwise)
	assert i64(MixedOperands.constant) == i64(bitwise) - 2
	assert i64(MixedOperands.imported) == i64(imported) - 1
	assert i64(MixedOperands.imported) == i64(bitwise) - 1
	assert i64(MixedOperands.low_bits) == i64(low)
	assert u32(MixedU32.low_bits) == low
	assert u32(MixedU32.low_bits) == 7
	assert i64(MixedOperands.narrow) == i64(narrow)
	assert i64(MixedOperands.minus) == i64(minus)
	assert i64(MixedOperands.plus) == i64(plus)
}

fn test_32_bit_enum_value_wraps_like_the_run_time_value() {
	mut zero32, mut big32 := u32(0), u32(4000000000)
	mut word := u16(60000)
	assert i64(Wrapped32.zero) == i64(~zero32 + 1)
	assert i64(Wrapped32.below) == i64(~zero32 - 1)
	assert i64(Wrapped32.sum) == i64(big32 + word)
}

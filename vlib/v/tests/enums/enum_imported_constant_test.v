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

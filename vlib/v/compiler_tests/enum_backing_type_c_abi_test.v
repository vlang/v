module main

enum AbiByte as u8 {
	zero
	one
}

enum AbiShort as u16 {
	value = 513
}

enum AbiSigned as i16 {
	value = -513
}

enum AbiWord as u32 {
	value = 4294967295
}

enum AbiWide as u64 {
	low  = 1
	high = 9223372036854775808
}

type AbiByteAlias = AbiByte
type AbiWideFn = fn (AbiWide) u64
type AbiByteFn = fn (AbiByte) AbiByte

struct AbiRow {
mut:
	value AbiByte
	next  u8 = 200
	third u8 = 100
	last  u8 = 50
}

@[noinline]
fn abi_parameter_size(value AbiByte) int {
	return int(sizeof(value))
}

@[noinline]
fn abi_short_parameter_size(value AbiShort) int {
	return int(sizeof(value))
}

@[noinline]
fn abi_signed_parameter(value AbiSigned) i16 {
	return i16(value)
}

@[noinline]
fn abi_word_parameter(value AbiWord) u32 {
	return u32(value)
}

fn abi_pointer_value[T](value &T) T {
	return *value
}

fn abi_generic_value[T](value T) T {
	return abi_pointer_value(&value)
}

@[noinline]
fn abi_wide_value(value AbiWide) u64 {
	return u64(value)
}

@[noinline]
fn abi_byte_value(value AbiByte) AbiByte {
	assert sizeof(value) == 1
	return value
}

fn test_backed_enum_parameters_and_function_types_use_declared_storage() {
	assert abi_parameter_size(.one) == 1
	assert abi_short_parameter_size(.value) == 2
	assert abi_signed_parameter(.value) == -513
	assert abi_word_parameter(.value) == u32(4294967295)
	assert abi_generic_value(AbiByte.one) == .one
	assert abi_generic_value(AbiByteAlias(AbiByte.one)) == AbiByteAlias(AbiByte.one)
	wide := AbiWideFn(abi_wide_value)
	assert wide(.high) == u64(9223372036854775808)
	byte_value := AbiByteFn(abi_byte_value)
	assert byte_value(.one) == .one
}

fn test_backed_enum_pointer_only_reads_and_writes_its_storage() {
	mut row := AbiRow{ value: .one }
	pointer := &row.value
	assert int(*pointer) == 1
	unsafe { *pointer = .zero }
	assert row.value == .zero
	assert row.next == 200
	assert row.third == 100
	assert row.last == 50
	mut values := [AbiByte.one, .one, .one, .one]!
	first := unsafe { &values[0] }
	unsafe { *first = .zero }
	assert values == [AbiByte.zero, .one, .one, .one]!
}

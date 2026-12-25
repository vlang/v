@[range: '1..10']
type Port = u16

fn Port.from(value u16) !Port {
	if value < 1 || value > 10 {
		return error('bad port')
	}
	return Port(value)
}

@[range: 'nonzero']
type Nonzero = int

fn Nonzero.from(value int) !Nonzero {
	if value == 0 {
		return error('zero')
	}
	return Nonzero(value)
}

@[range: '0..4294967295']
type Word = u32

fn Word.from(value u32) !Word {
	return Word(value)
}

const all_ones = ~u32(0)

fn test_refined_range_valid_literal() {
	p := Port(5)
	assert u16(p) == 5
	assert u16(Port(1)) == 1
	assert u16(Port(10)) == 10
}

fn test_refined_range_checked_constructor() {
	assert u16(Port.from(7)!) == 7
	if _ := Port.from(11) {
		assert false, 'Port.from(11) must fail'
	} else {
		assert err.msg() == 'bad port'
	}
	if _ := Port.from(0) {
		assert false, 'Port.from(0) must fail'
	} else {
		assert err.msg() == 'bad port'
	}
}

fn test_refined_nonzero_values() {
	assert int(Nonzero(5)) == 5
	assert int(Nonzero(-5)) == -5
	assert int(Nonzero.from(3)!) == 3
	if _ := Nonzero.from(0) {
		assert false, 'Nonzero.from(0) must fail'
	} else {
		assert err.msg() == 'zero'
	}
}

fn test_refined_unsigned_named_constant_keeps_its_width() {
	// `~u32(0)` is a named u32 constant: its value is 4294967295, not -1.
	assert u32(Word(all_ones)) == 4294967295
	// The literal control.
	assert u32(Word(4294967295)) == 4294967295
}

@[range: '0..255']
type Octet = u8

@[range: '-128..127']
type Tiny = i8

@[range: '0..65535']
type Short = u16

@[range: '-9223372036854775808..9223372036854775807']
type Wide = i64

@[range: '0..18446744073709551615']
type Huge = u64

type Base = i16

@[range: '0..100']
type Percent = Base

const i64_min = i64(-9223372036854775807) - 1
const i64_max = i64(9223372036854775807)
const u16_max = ~u16(0)
const u64_max = ~u64(0)

fn test_refined_every_supported_width() {
	assert u8(Octet(0)) == 0
	assert u8(Octet(255)) == 255
	assert i8(Tiny(-128)) == -128
	assert i8(Tiny(127)) == 127
	assert u16(Short(0)) == 0
	assert u16(Short(65535)) == 65535
	assert i64(Wide(i64_min)) == i64_min
	assert i64(Wide(i64_max)) == i64_max
	assert u64(Huge(0)) == 0
}

fn test_refined_alias_of_alias() {
	assert i16(Percent(0)) == 0
	assert i16(Percent(100)) == 100
}

fn test_refined_named_constant_fills_full_unsigned_width() {
	// `~u64(0)` folds to -1 and is read back at 64 bits: 18446744073709551615.
	assert u64(Huge(u64_max)) == 18446744073709551615
	// The narrower mask path.
	assert u16(Short(u16_max)) == 65535
	assert u32(Word(all_ones)) == 4294967295
}

fn test_refined_range_allows_explicitly_initialized_aggregates() {
	empty := []Port{}
	assert empty.len == 0
	ports := []Port{len: 2, init: Port(3)}
	assert u16(ports[0]) == 3
	fixed := [2]Port{init: Port(4)}
	assert u16(fixed[1]) == 4
	mut by_key := map[string]Port{}
	by_key['x'] = Port(2)
	assert u16(by_key['x'] or { Port(1) }) == 2
	if value := by_key['x'] {
		assert u16(value) == 2
	}
}

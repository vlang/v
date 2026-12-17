module main

// V reads an integer literal with leading zeros as decimal; only `0o` is octal.
// Every value below must survive code generation, where a leading zero means octal.

const leading_zero_const = 010
const leading_zero_negative_const = -010
const leading_zero_u64_const = u64(0019)
const leading_zero_product = leading_zero_const * 02
const leading_zero_size = 010

enum LeadingZeroEnum {
	ten    = 010
	eleven
	twenty = 0_20
}

struct LeadingZeroDefaults {
	field int = 011
	fixed [04]int
}

fn leading_zero_add_one(x int) int {
	return x + 01
}

fn test_leading_zero_expressions_are_decimal() {
	assert 010 == 10
	x := 0010
	assert x == 10
	y := 08
	assert y == 8
	z := 09
	assert z == 9
	assert f64(010) == 10.0
	assert -010 == -10
	assert i64(-0010) == -10
	assert u64(010) == 10
	assert u8(0255) == 255
	assert 0_10 == 10
	assert 0_0_10 == 10
	assert 1 << 010 == 1024
	assert [08, 09, 010] == [8, 9, 10]
	assert '${0099}' == '99'
	assert leading_zero_add_one(09) == 10
	big := u64(0018446744073709551615)
	assert big == max_u64
}

fn test_zero_spellings_stay_zero() {
	assert 0 == 0
	assert 00 == 0
	assert 000 + 0_0 == 0
}

fn test_leading_zero_consts_enums_and_sizes() {
	assert leading_zero_const == 10
	assert leading_zero_negative_const == -10
	assert leading_zero_u64_const == 19
	assert leading_zero_product == 20
	sized := [leading_zero_size]int{}
	assert sized.len == 10
	literal_sized := [010]int{}
	assert literal_sized.len == 10
	assert []int{len: 010}.len == 10
	assert int(LeadingZeroEnum.ten) == 10
	assert int(LeadingZeroEnum.eleven) == 11
	assert int(LeadingZeroEnum.twenty) == 20
	defaults := LeadingZeroDefaults{}
	assert defaults.field == 11
	assert defaults.fixed.len == 4
}

fn test_leading_zero_match_range_and_index() {
	nine := 9
	matched := match nine {
		09 { 'nine' }
		else { 'other' }
	}
	assert matched == 'nine'
	fifteen := 15
	ranged := match fifteen {
		010...020 { 'in' }
		else { 'out' }
	}
	assert ranged == 'in'
	mut count := 0
	for _ in 0 .. 010 {
		count++
	}
	assert count == 10
	values := [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]
	assert values[010] == 11
	assert values#[01..03] == [2, 3]
}

fn test_prefixed_and_float_literals_keep_their_meaning() {
	assert 0x10 == 16
	assert 0o10 == 8
	assert 0O17 == 15
	assert 0b10 == 2
	assert 010.5 == 10.5
	assert 01e2 == 100.0
}

const leading_zero_eight_chars = 'abcdefgh'
const leading_zero_ten_chars = 'abcdefghij'

@[attribute]
struct LeadingZeroSchema {
	kind int
}

@[LeadingZeroSchema(kind: 010)]
fn leading_zero_schema_target() {}

fn test_leading_zero_comptime_conditions_are_decimal() {
	mut eight_matches := false
	$if leading_zero_eight_chars.len == 010 {
		eight_matches = true
	}
	assert !eight_matches
	mut ten_matches := false
	$if leading_zero_ten_chars.len == 010 {
		ten_matches = true
	}
	assert ten_matches
	mut ten_matches_separated := false
	$if leading_zero_ten_chars.len == 0_10 {
		ten_matches_separated = true
	}
	assert ten_matches_separated
	mut schema_matches := false
	$for attr in leading_zero_schema_target.attributes {
		$if attr is LeadingZeroSchema {
			$if attr.kind == 10 {
				schema_matches = true
			}
		}
	}
	assert schema_matches
}

module ssa

import os
import v.parser
import v.pref
import v.transform
import v.types

// op_widths builds `source` for a 64-bit target and returns, for each function named in
// `names`, the bit widths of its integer add, sub, mul and and instructions, in order.
fn op_widths(source string, names []string) map[string][]int {
	return widths_of(source, names, [.add, .sub, .mul, .and_])
}

// widths_of is op_widths for the instructions in `ops`.
fn widths_of(source string, names []string, ops []OpCode) map[string][]int {
	path := os.join_path(os.vtmp_dir(), 'ssa_literal_width_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, source) or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, tc)
	m := build_with_used(a, map[string]bool{}, tc)
	mut widths := map[string][]int{}
	for function in m.funcs {
		if function.name !in names {
			continue
		}
		mut found := []int{}
		for block in function.blocks {
			for id in m.blocks[block].instrs {
				instruction := m.instrs[m.values[id].index]
				if instruction.op in ops {
					found << m.type_store.types[m.values[id].typ].width
				}
			}
		}
		widths[function.name] = found
	}
	return widths
}

// The asserts below record: `1` on the right of a u32 or i32 (sub_u32, sub_i32) and on the left
// of a u32 (lit_left_u32) gives a 32-bit operation, as the C backend computes it; `1` beside a u64 (sub_u64)
// gives a 64-bit one; `1` or `2` beside an 8- or 16-bit operand (add_u8, lit_left_u16, add_i16 and
// add_alias) gives one of that width: `x + 1` with x u8 255 is 0 in an i64 slot, as under the C
// backend, which does not wrap a char (add_char, 64 bits). Two typed operands of different widths
// (mul_*, add_u32_*) and two literals (both_literals) give 64 bits.
fn test_untyped_literal_width_follows_the_typed_operand_from_32_bits() {
	widths := op_widths('module main
type Small = u8
fn sub_u32(x u32) u32 {
    return (x - 1) >> 31
}
fn lit_left_u32(x u32) u32 {
    return (1 - x) >> 31
}
fn sub_i32(x i32) i32 {
    return x - 1
}
fn sub_u64(x u64) u64 {
    return x - 1
}
fn add_u8(x u8) i64 {
    return x + 1
}
fn lit_left_u16(x u16) i64 {
    return 2 * x
}
fn add_i16(x i16) i64 {
    return x + 1
}
fn add_alias(x Small) i64 {
    return i64(x + 1)
}
fn add_char(x char) int {
    return int(x + 1)
}
fn mul_u8_i64(x u8, y i64) i64 {
    return x * y
}
fn mul_i64_u8(y i64, x u8) i64 {
    return y * x
}
fn mul_i32_i64(x i32, y i64) i64 {
    return x * y
}
fn mul_i64_i32(y i64, x i32) i64 {
    return y * x
}
fn add_u32_u64(x u32, y u64) u64 {
    return x + y
}
fn add_u32_int(x u32, y int) int {
    return x + y
}
fn both_literals() u32 {
    a := 3 - 1
    return u32(a)
}
fn main() {}
',
		['sub_u32', 'lit_left_u32', 'sub_i32', 'sub_u64', 'add_u8', 'lit_left_u16', 'add_i16',
			'add_alias', 'add_char', 'mul_u8_i64', 'mul_i64_u8', 'mul_i32_i64', 'mul_i64_i32',
			'add_u32_u64', 'add_u32_int', 'both_literals'])
	assert widths['sub_u32'] == [32], widths.str()
	assert widths['lit_left_u32'] == [32], widths.str()
	assert widths['sub_i32'] == [32], widths.str()
	assert widths['sub_u64'] == [64], widths.str()
	assert widths['add_u8'] == [8], widths.str()
	assert widths['lit_left_u16'] == [16], widths.str()
	assert widths['add_i16'] == [16], widths.str()
	assert widths['add_alias'] == [8], widths.str()
	assert widths['add_char'] == [64], widths.str()
	assert widths['mul_u8_i64'] == [64], widths.str()
	assert widths['mul_i64_u8'] == [64], widths.str()
	assert widths['mul_i32_i64'] == [64], widths.str()
	assert widths['mul_i64_i32'] == [64], widths.str()
	assert widths['add_u32_u64'] == [64], widths.str()
	assert widths['add_u32_int'] == [64], widths.str()
	assert widths['both_literals'] == [64], widths.str()
}

// The assert records the widths of sub_widened: `u64((x * 2) - y)` with x u16 and y u32 multiplies
// at 16 bits and subtracts at 32 bits, so both wrap as under the C backend.
fn test_a_narrow_sub_expression_does_not_widen_the_outer_operation() {
	widths := op_widths('module main
fn sub_widened(x u16, y u32) u64 {
    return u64((x * 2) - y)
}
fn main() {}
',
		['sub_widened'])
	assert widths['sub_widened'] == [16, 32], widths.str()
}

// The asserts below record, beside a u32 or i32 (and in the first list also a rune): the literals
// at and past each 32-bit edge in the first list (above 2147483647 in decimal, above 0x7fff_ffff beside an i32, above
// 0xffff_ffff beside a u32, with or without leading zeros) give 64 bits; so
// `v - 0x100000000` in sub_2_32 subtracts at 64 bits, and the result is -1 for v 0xffff_ffff, as
// under C. The literals in the last list (2147483647, 0x7fff_ffff beside an i32, 0xffff_ffff
// beside a u32, in octal and binary, under parentheses or a plus, and `+1`, `0`) give 32 bits. The
// cases the builder checks are listed at literal_is_32_bit_in_c.
fn test_literal_that_c_makes_64_bits_still_widens() {
	widths := op_widths('module main
fn sub_2_32(v u32) int {
    if v >= 0x80000000 {
        return v - 0x100000000
    }
    return v
}
fn add_big_u32(x u32) u64 { return x + 0x1_0000_0000 }
fn add_big_u32_d(x u32) u64 { return x + 4294967296 }
fn mul_big_i32(x i32) i64 { return x * 3000000000 }
fn mul_big_i32_h(x i32) i64 { return x * 0xb2d0_5e00 }
fn big_left_u32(x u32) u64 { return 0x1_0000_0001 - x }
fn big_left_u32_d(x u32) u64 { return 4294967297 - x }
fn and_ffff_i32(x i32) i64 { return x & 0xffff_ffff }
fn and_ffff_i32_d(x i32) i64 { return x & 4294967295 }
fn and_8000_i32(x i32) i64 { return x & 0x8000_0000 }
fn and_8000_i32_d(x i32) i64 { return x & 2147483648 }
fn add_2g_i32(x i32) i64 { return x + 2147483648 }
fn add_2g_i32_h(x i32) i64 { return x + 0x8000_0000 }
fn rune_big(x rune) i64 { return x + 0x1_0000_0000 }
fn rune_big_d(x rune) i64 { return x + 4294967296 }
fn e_7fff_hex(x i32) i64 { return x + 0x7fff_ffff }
fn e_7fff_dec(x i32) i64 { return x + 2147483647 }
fn e_ffff_hex(x u32) u64 { return x + 0xffff_ffff }
fn e_ffff_dec(x u32) u64 { return x + 4294967295 }
fn e_neg_min(x i32) i64 { return x + -2147483648 }
fn e_neg_min_h(x i32) i64 { return x + -0x8000_0000 }
fn e_neg_below(x i32) i64 { return x + -2147483649 }
fn e_paren_big(x u32) u64 { return x + (0x1_0000_0000) }
fn neg_u32(x u32) u32 { return (x + -1) >> 31 }
fn neg_i32(x i32) i32 { return (x + -1) >> 31 }
fn neg_add_i32(x i32) i64 { return x + -1 }
fn neg_mul_i32(x i32) i64 { return x * -2 }
fn neg_sub_i32(x i32) i64 { return x - -1 }
fn neg_paren_i32(x i32) i64 { return x + (-1) }
fn neg_7fff_hex_u32(x u32) u64 { return x + -0x7fff_ffff }
fn neg_7fff_dec_i32(x i32) i64 { return x + -2147483647 }
fn neg_8000_hex_u32(x u32) u64 { return x + -0x8000_0000 }
fn neg_paren_u32(x u32) u64 { return x + (-1) }
fn neg_lead0_u32(x u32) u64 { return x + -010 }
fn plus_ffff_u32(x u32) u64 { return x + +0xffff_ffff }
fn paren_ffff_i32(x i32) i64 { return x + (0xffff_ffff) }
fn e_oct_i32(x i32) i64 { return x + 0o17777777777 }
fn e_bin_u32(x u32) u64 { return x + 0b1111_1111_1111_1111_1111_1111_1111_1111 }
fn e_paren_fit(x u32) u64 { return x + (0xffff_ffff) }
fn e_oct_big_i32(x i32) i64 { return x + 0o20000000000 }
fn e_dec_fit_u32(x u32) u64 { return x + 2147483647 }
fn e_dec_big_u32(x u32) u64 { return x + 2147483648 }
fn plus_u32(x u32) u32 { return (x - +1) >> 31 }
fn zero_u32(x u32) u32 { return (x - 0) >> 31 }
fn ffff_left_u32(x u32) u64 { return 0xffff_ffff - x }
fn ffff_left_i32(x i32) i64 { return 0xffff_ffff - x }
fn e_oct0_u32(x u32) u64 { return x + 020000000000 }
fn e_oct0_i32(x i32) i64 { return x + 020000000000 }
fn e_lead0_fit_i32(x i32) i64 { return x + 02147483647 }
fn e_lead0_big_i32(x i32) i64 { return x + 02147483648 }
fn e_lead0_big_u32(x u32) u64 { return x + 017777777777 }
fn e_lead0_2g_u32(x u32) u64 { return x + 02147483648 }
fn e_over_64_u32(x u32) u64 { return x + 0x1_0000_0000_0000_0000 }
fn neg_lead0_big_i32(x i32) i64 { return x + -02147483648 }
fn main() {}
',
		['sub_2_32', 'add_big_u32', 'add_big_u32_d', 'mul_big_i32', 'mul_big_i32_h', 'big_left_u32',
			'big_left_u32_d', 'and_ffff_i32', 'and_ffff_i32_d', 'and_8000_i32', 'and_8000_i32_d',
			'add_2g_i32', 'add_2g_i32_h', 'rune_big', 'rune_big_d', 'e_7fff_hex', 'e_7fff_dec',
			'e_ffff_hex', 'e_ffff_dec', 'e_neg_min', 'e_neg_min_h', 'e_neg_below', 'e_paren_big',
			'neg_u32', 'neg_i32', 'neg_add_i32', 'neg_mul_i32', 'neg_sub_i32', 'neg_paren_i32',
			'neg_7fff_hex_u32', 'neg_7fff_dec_i32', 'neg_8000_hex_u32', 'neg_paren_u32', 'neg_lead0_u32',
			'plus_ffff_u32', 'paren_ffff_i32', 'e_oct_i32', 'e_bin_u32', 'e_paren_fit', 'e_oct_big_i32',
			'e_dec_fit_u32', 'e_dec_big_u32', 'plus_u32', 'zero_u32', 'ffff_left_u32', 'ffff_left_i32',
			'e_oct0_u32', 'e_oct0_i32', 'e_lead0_fit_i32', 'e_lead0_big_i32', 'e_lead0_big_u32',
			'e_lead0_2g_u32', 'e_over_64_u32', 'neg_lead0_big_i32'])
	for name in ['sub_2_32', 'add_big_u32', 'add_big_u32_d', 'mul_big_i32', 'mul_big_i32_h',
		'big_left_u32', 'big_left_u32_d', 'and_ffff_i32', 'and_ffff_i32_d', 'and_8000_i32',
		'and_8000_i32_d', 'add_2g_i32', 'add_2g_i32_h', 'rune_big', 'rune_big_d', 'e_ffff_dec',
		'e_paren_big', 'e_oct_big_i32', 'e_dec_big_u32', 'ffff_left_i32', 'e_oct0_u32', 'e_oct0_i32',
		'paren_ffff_i32', 'e_lead0_big_i32', 'e_lead0_big_u32', 'e_lead0_2g_u32', 'e_over_64_u32'] {
		assert widths[name] == [64], '${name}: ${widths}'
	}
	// A negative literal is built as a 64-bit `0 - literal` first, then the operation. In the
	// first list the operation is 64 bits: literals above 0x7fff_ffff under the minus. In the second
	// it is 32 bits: `-010` (decimal 10), `-1` in `+` and `-`, `-2` in `*`, `(-1)` in `+`, and
	// `-0x7fff_ffff` / `-2147483647` in `+`.
	for name in ['e_neg_min', 'e_neg_min_h', 'e_neg_below', 'neg_8000_hex_u32', 'neg_lead0_big_i32'] {
		assert widths[name] == [64, 64], '${name}: ${widths}'
	}
	for name in ['neg_u32', 'neg_i32', 'neg_add_i32', 'neg_mul_i32', 'neg_sub_i32', 'neg_paren_i32',
		'neg_7fff_hex_u32', 'neg_7fff_dec_i32', 'neg_paren_u32', 'neg_lead0_u32'] {
		assert widths[name] == [64, 32], '${name}: ${widths}'
	}
	for name in ['e_7fff_hex', 'e_7fff_dec', 'e_ffff_hex', 'e_oct_i32', 'e_bin_u32', 'e_paren_fit',
		'e_dec_fit_u32', 'plus_u32', 'zero_u32', 'ffff_left_u32', 'plus_ffff_u32', 'e_lead0_fit_i32'] {
		assert widths[name] == [32], '${name}: ${widths}'
	}
}

// The asserts below record: V reads a literal with leading zeros as decimal, and the C backend
// writes it without them, so `0_7`, `00_7`, `007`, `0_10` and `0_08` give a 32-bit operation on the
// right of a u32, `0_7` also on the left of an i32 and under a minus (neg_lead0_us_u32).
fn test_a_leading_0_literal_with_underscores_is_read_without_them() {
	widths := op_widths('module main
fn lead0_us_u32(x u32) u64 { return x - 0_7 }
fn lead00_us_u32(x u32) u64 { return x - 00_7 }
fn lead00_u32(x u32) u64 { return x - 007 }
fn lead0_us_i32(x i32) i64 { return 0_7 - x }
fn neg_lead0_us_u32(x u32) u64 { return x + -0_7 }
fn lead0_us_10_u32(x u32) u64 { return x - 0_10 }
fn lead0_us_08_u32(x u32) u64 { return x - 0_08 }
fn main() {}
',
		['lead0_us_u32', 'lead00_us_u32', 'lead00_u32', 'lead0_us_i32', 'neg_lead0_us_u32',
			'lead0_us_10_u32', 'lead0_us_08_u32'])
	for name in ['lead0_us_u32', 'lead00_us_u32', 'lead00_u32', 'lead0_us_i32', 'lead0_us_10_u32',
		'lead0_us_08_u32'] {
		assert widths[name] == [32], '${name}: ${widths}'
	}
	assert widths['neg_lead0_us_u32'] == [64, 32], widths.str()
}

const minus_shapes = 'module main
fn neg_plus_u32(x u32) u64 { return x + -(+0x8000_0000) }
fn neg_plus_ffff_u32(x u32) u64 { return x + -(+0xffff_ffff) }
fn neg_plus_i32(x i32) i64 { return x + -(+0x8000_0000) }
fn neg_paren_8000_u32(x u32) u64 { return x + -(0x8000_0000) }
fn neg_dec_u32(x u32) u64 { return x + -2147483648 }
fn neg_up_hex_u32(x u32) u64 { return x + -0X8000_0000 }
fn neg_up_oct_u32(x u32) u64 { return x + -0O20000000000 }
fn neg_up_bin_u32(x u32) u64 { return x + -0B1000_0000_0000_0000_0000_0000_0000_0000 }
fn up_hex_u32(x u32) u64 { return x + 0XFFFF_FFFF }
fn up_oct_u32(x u32) u64 { return x + 0O37777777777 }
fn up_bin_u32(x u32) u64 { return x + 0B1111_1111_1111_1111_1111_1111_1111_1111 }
fn up_hex_i32(x i32) i64 { return x + 0XFFFF_FFFF }
fn lit_left_i32(x i32) i64 { return 1 - x }
fn main() {}
'

const minus_names = ['neg_plus_u32', 'neg_plus_ffff_u32', 'neg_plus_i32', 'neg_paren_8000_u32',
	'neg_dec_u32', 'neg_up_hex_u32', 'neg_up_oct_u32', 'neg_up_bin_u32', 'up_hex_u32', 'up_oct_u32',
	'up_bin_u32', 'up_hex_i32', 'lit_left_i32']

// The asserts below record, in a normal file: beside a u32, `-(+0x8000_0000)` and
// `-(+0xffff_ffff)` give 32 bits (the C backend writes them without `LL`, so C negates an
// `unsigned int`); `-(0x8000_0000)`, `-2147483648` and `-0X8000_0000`, `-0O20000000000`,
// `-0B1000...` give 64 bits (written with `LL`, see types.negated_long_long_literal); beside an
// i32, `-(+0x8000_0000)` gives 64 bits. `0XFFFF_FFFF`, `0O37777777777` and `0B1111...` give 32
// bits beside a u32 and `0XFFFF_FFFF` 64 bits beside an i32 (the crossing table records the
// lowercase `0xffffffff` the same way).
// `1 - x` with x i32 gives 32 bits.
fn test_a_minus_is_64_bits_where_the_c_backend_writes_ll() {
	widths := op_widths(minus_shapes, minus_names)
	for name in ['neg_plus_u32', 'neg_plus_ffff_u32'] {
		assert widths[name] == [64, 32], '${name}: ${widths}'
	}
	for name in ['neg_plus_i32', 'neg_paren_8000_u32', 'neg_dec_u32', 'neg_up_hex_u32', 'neg_up_oct_u32',
		'neg_up_bin_u32'] {
		assert widths[name] == [64, 64], '${name}: ${widths}'
	}
	for name in ['up_hex_u32', 'up_oct_u32', 'up_bin_u32'] {
		assert widths[name] == [32], '${name}: ${widths}'
	}
	assert widths['up_hex_i32'] == [64], widths.str()
	assert widths['lit_left_i32'] == [32], widths.str()
}

// The asserts below record, in a @[translated] file, where the C backend writes a negated
// nondecimal literal up to 0xffff_ffff without `LL`: beside a u32, `-(0x8000_0000)`,
// `-0X8000_0000`, `-0O20000000000` and `-0B1000...` give 32 bits, and `-2147483648`, still
// written with `LL`, gives 64. `1 - x` with x i32 gives 64 bits, because the checker types the
// literal `int` there, where the C backend computes it at 32 bits: the assert is there so that a
// change to that width is a decision.
fn test_a_translated_unsigned_literal_stays_32_bits_under_a_minus() {
	widths := op_widths('@[translated]\n' + minus_shapes, minus_names)
	for name in ['neg_paren_8000_u32', 'neg_up_hex_u32', 'neg_up_oct_u32', 'neg_up_bin_u32'] {
		assert widths[name] == [64, 32], '${name}: ${widths}'
	}
	assert widths['neg_dec_u32'] == [64, 64], widths.str()
	assert widths['lit_left_i32'] == [64], widths.str()
}

// The width of every crossing of an untyped literal, an operator, the other operand's type, the
// literal's side and the kind of file, and of a literal on the left of a shift by each count
// type. Each row of `crossing_widths` is "<file> <operator> <type> <side>" ("count" for a shift):
// its digits are the widths of the operation for each literal of `crossing_literals` (of
// `crossing_shift_literals` for a shift) in order, 0 for 8 bits, 3 for 32 and 6 for 64. They were recorded
// from a run of this test. On master 3937500f without this change, every digit of the rows of
// the eight operators was 6 and the shift rows were as below (`build_infix` takes a shift's width
// from its left operand's checker type before the rule this test is for).
const crossing_literals = ['1', '2147483647', '2147483648', '0x7fffffff', '0x80000000', '0xffffffff',
	'0x1_0000_0000', '010', '07', '-1', '-(+0x80000000)', '(5)']
const crossing_operators = {
	'+': [OpCode.add]
	'-': [OpCode.sub]
	'*': [OpCode.mul]
	'/': [OpCode.sdiv, .udiv]
	'%': [OpCode.srem, .urem]
	'&': [OpCode.and_]
	'|': [OpCode.or_]
	'^': [OpCode.xor]
}
const crossing_types = ['u32', 'i32', 'i64', 'u8']
const crossing_shift_literals = ['1', '-1', '0xffffffff', '-(+0x80000000)', '-(+3)', '0x1_0000_0000',
	'2147483648']
const crossing_shifts = {
	'<<':  [OpCode.shl]
	'>>':  [OpCode.ashr, .lshr]
	'>>>': [OpCode.ashr, .lshr]
}
const crossing_count_types = ['u8', 'u16', 'u32', 'i32', 'u64', 'i64']
const crossing_widths = {
	'normal + u32 left':        '336333633333'
	'normal + u32 right':       '336333633333'
	'normal + i32 left':        '336366633363'
	'normal + i32 right':       '336366633363'
	'normal + i64 left':        '666666666666'
	'normal + i64 right':       '666666666666'
	'normal + u8 left':         '066666600660'
	'normal + u8 right':        '066666600660'
	'normal - u32 left':        '336333633333'
	'normal - u32 right':       '336333633333'
	'normal - i32 left':        '336366633363'
	'normal - i32 right':       '336366633363'
	'normal - i64 left':        '666666666666'
	'normal - i64 right':       '666666666666'
	'normal - u8 left':         '066666600660'
	'normal - u8 right':        '066666600660'
	'normal * u32 left':        '336333633333'
	'normal * u32 right':       '336333633333'
	'normal * i32 left':        '336366633363'
	'normal * i32 right':       '336366633363'
	'normal * i64 left':        '666666666666'
	'normal * i64 right':       '666666666666'
	'normal * u8 left':         '066666600660'
	'normal * u8 right':        '066666600660'
	'normal / u32 left':        '336333633333'
	'normal / u32 right':       '336333633333'
	'normal / i32 left':        '336366633363'
	'normal / i32 right':       '336366633363'
	'normal / i64 left':        '666666666666'
	'normal / i64 right':       '666666666666'
	'normal / u8 left':         '666666666666'
	'normal / u8 right':        '666666666666'
	'normal % u32 left':        '336333633333'
	'normal % u32 right':       '336333633333'
	'normal % i32 left':        '336366633363'
	'normal % i32 right':       '336366633363'
	'normal % i64 left':        '666666666666'
	'normal % i64 right':       '666666666666'
	'normal % u8 left':         '666666666666'
	'normal % u8 right':        '666666666666'
	'normal & u32 left':        '336333633333'
	'normal & u32 right':       '336333633333'
	'normal & i32 left':        '336366633363'
	'normal & i32 right':       '336366633363'
	'normal & i64 left':        '666666666666'
	'normal & i64 right':       '666666666666'
	'normal & u8 left':         '666666666666'
	'normal & u8 right':        '666666666666'
	'normal | u32 left':        '336333633333'
	'normal | u32 right':       '336333633333'
	'normal | i32 left':        '336366633363'
	'normal | i32 right':       '336366633363'
	'normal | i64 left':        '666666666666'
	'normal | i64 right':       '666666666666'
	'normal | u8 left':         '666666666666'
	'normal | u8 right':        '666666666666'
	'normal ^ u32 left':        '336333633333'
	'normal ^ u32 right':       '336333633333'
	'normal ^ i32 left':        '336366633363'
	'normal ^ i32 right':       '336366633363'
	'normal ^ i64 left':        '666666666666'
	'normal ^ i64 right':       '666666666666'
	'normal ^ u8 left':         '666666666666'
	'normal ^ u8 right':        '666666666666'
	'normal << u8 count':       '6666666'
	'normal << u16 count':      '6666666'
	'normal << u32 count':      '6666666'
	'normal << i32 count':      '6666666'
	'normal << u64 count':      '6666666'
	'normal << i64 count':      '6666666'
	'normal >> u8 count':       '6666666'
	'normal >> u16 count':      '6666666'
	'normal >> u32 count':      '6666666'
	'normal >> i32 count':      '6666666'
	'normal >> u64 count':      '6666666'
	'normal >> i64 count':      '6666666'
	'normal >>> u8 count':      '3336633'
	'normal >>> u16 count':     '3336633'
	'normal >>> u32 count':     '3336633'
	'normal >>> i32 count':     '3336633'
	'normal >>> u64 count':     '3336633'
	'normal >>> i64 count':     '3336633'
	'translated + u32 left':    '336333633333'
	'translated + u32 right':   '336333633333'
	'translated + i32 left':    '666666666666'
	'translated + i32 right':   '336366633363'
	'translated + i64 left':    '666666666666'
	'translated + i64 right':   '666666666666'
	'translated + u8 left':     '666666666666'
	'translated + u8 right':    '666666666666'
	'translated - u32 left':    '336333633333'
	'translated - u32 right':   '336333633333'
	'translated - i32 left':    '666666666666'
	'translated - i32 right':   '336366633363'
	'translated - i64 left':    '666666666666'
	'translated - i64 right':   '666666666666'
	'translated - u8 left':     '666666666666'
	'translated - u8 right':    '666666666666'
	'translated * u32 left':    '336333633333'
	'translated * u32 right':   '336333633333'
	'translated * i32 left':    '666666666666'
	'translated * i32 right':   '336366633363'
	'translated * i64 left':    '666666666666'
	'translated * i64 right':   '666666666666'
	'translated * u8 left':     '666666666666'
	'translated * u8 right':    '666666666666'
	'translated / u32 left':    '336333633333'
	'translated / u32 right':   '336333633333'
	'translated / i32 left':    '666666666666'
	'translated / i32 right':   '336366633363'
	'translated / i64 left':    '666666666666'
	'translated / i64 right':   '666666666666'
	'translated / u8 left':     '666666666666'
	'translated / u8 right':    '666666666666'
	'translated % u32 left':    '336333633333'
	'translated % u32 right':   '336333633333'
	'translated % i32 left':    '666666666666'
	'translated % i32 right':   '336366633363'
	'translated % i64 left':    '666666666666'
	'translated % i64 right':   '666666666666'
	'translated % u8 left':     '666666666666'
	'translated % u8 right':    '666666666666'
	'translated & u32 left':    '336333633333'
	'translated & u32 right':   '336333633333'
	'translated & i32 left':    '666666666666'
	'translated & i32 right':   '336366633363'
	'translated & i64 left':    '666666666666'
	'translated & i64 right':   '666666666666'
	'translated & u8 left':     '666666666666'
	'translated & u8 right':    '666666666666'
	'translated | u32 left':    '336333633333'
	'translated | u32 right':   '336333633333'
	'translated | i32 left':    '666666666666'
	'translated | i32 right':   '336366633363'
	'translated | i64 left':    '666666666666'
	'translated | i64 right':   '666666666666'
	'translated | u8 left':     '666666666666'
	'translated | u8 right':    '666666666666'
	'translated ^ u32 left':    '336333633333'
	'translated ^ u32 right':   '336333633333'
	'translated ^ i32 left':    '666666666666'
	'translated ^ i32 right':   '336366633363'
	'translated ^ i64 left':    '666666666666'
	'translated ^ i64 right':   '666666666666'
	'translated ^ u8 left':     '666666666666'
	'translated ^ u8 right':    '666666666666'
	'translated << u8 count':   '6633666'
	'translated << u16 count':  '6633666'
	'translated << u32 count':  '6633666'
	'translated << i32 count':  '6633666'
	'translated << u64 count':  '6633666'
	'translated << i64 count':  '6633666'
	'translated >> u8 count':   '6633666'
	'translated >> u16 count':  '6633666'
	'translated >> u32 count':  '6633666'
	'translated >> i32 count':  '6633666'
	'translated >> u64 count':  '6633666'
	'translated >> i64 count':  '6633666'
	'translated >>> u8 count':  '3333366'
	'translated >>> u16 count': '3333366'
	'translated >>> u32 count': '3333366'
	'translated >>> i32 count': '3333366'
	'translated >>> u64 count': '3333366'
	'translated >>> i64 count': '3333366'
}

// crossing_row builds the functions of one row and returns its digits: for each expression, the
// width of the last instruction in `ops` of its function, which is the operation itself.
fn crossing_row(file string, typ string, exprs []string, ops []OpCode) string {
	mut source := if file == 'translated' {
		'@[translated]\nmodule main\n'
	} else {
		'module main\n'
	}
	mut names := []string{}
	for i, expr in exprs {
		names << 'f${i}'
		source += 'fn f${i}(x ${typ}) i64 { return ${expr} }\n'
	}
	widths := widths_of(source, names, ops)
	mut digits := ''
	for name in names {
		found := widths[name] or { []int{} }
		digits += if found.len == 0 { '?' } else { (found.last() / 10).str() }
	}
	return digits
}

fn test_every_crossing_of_literal_operator_type_and_file() {
	mut got := map[string]string{}
	for file in ['normal', 'translated'] {
		for op, ops in crossing_operators {
			for typ in crossing_types {
				for side in ['left', 'right'] {
					exprs := crossing_literals.map(if side == 'left' {
						'${it} ${op} x'
					} else {
						'x ${op} ${it}'
					})
					got['${file} ${op} ${typ} ${side}'] = crossing_row(file, typ, exprs, ops)
				}
			}
		}
		for op, ops in crossing_shifts {
			for typ in crossing_count_types {
				exprs := crossing_shift_literals.map('${it} ${op} x')
				got['${file} ${op} ${typ} count'] = crossing_row(file, typ, exprs, ops)
			}
		}
	}
	mut wrong := []string{}
	for key, digits in got {
		if crossing_widths[key] or { '' } != digits {
			wrong << "\t'${key}': '${digits}'"
		}
	}
	assert wrong.len == 0, 'rows that differ (measured):\n' + wrong.join('\n')
	assert got.len == crossing_widths.len
}

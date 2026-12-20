// vtest build: macos && arm64

module arm64

import os
import v.util.vtest.native_fixture

const native_test_compiler = os.join_path(os.vtmp_dir(), 'arm64_untyped_literal_width_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rm(native_test_compiler) or {}
}

fn exec_native(args []string) os.Result {
	return native_fixture.run('arm64', @VEXE, native_test_compiler, args)
}

// Each check below compares a function's result with what the C backend gives for the same
// program, which is not a translated file. With a small untyped literal beside a 32-bit operand
// the operation wraps at 32 bits as in C: `x + 1` with x the u32 0xffff_ffff is 0 (check 6; on
// master -native gave 4294967296, so the program exited 6). Beside an 8- or 16-bit operand
// `+`, `-` and `*` wrap in that type, as with -b c: `x + 1` with x u8 255 is 0 (check 8). Literals past
// the 32-bit edges give the wider result C gives (`v - 0x100000000` in sub_2_32, check 14;
// `x + -0x8000_0000` beside a u32, check 51). The SSA test (vlib/v/ssa/native_literal_width_test.v)
// records the widths of these and of the @[translated] shapes.
fn test_native_untyped_literal_width() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_untyped_literal_width_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, r'module main
fn C.exit(int)
fn byte_eq(x u8, y u8) int {
    return int((u32(x ^ y) - 1) >> 31)
}
fn sub_shift(x u32) u32 {
    return (x - 1) >> 31
}
fn literal_lhs(x u32) u32 {
    return (1 - x) >> 31
}
fn wrap_u32(x u32) u64 {
    return x + 1
}
fn digit(c u8) int {
    return int(c - 48)
}
fn widen_u8(x u8) i64 {
    return x + 1
}
fn index_u8(a []int, x u8) int {
    return a[x + 1]
}
fn widen_i8(x i8) i64 {
    return x + (-1)
}
fn widen_u16(x u16) u64 {
    return x * 2
}
fn promote(x u8, y i64) i64 {
    return x * y
}
fn sub_2_32(v u32) int {
    if v >= 0x80000000 {
        return v - 0x100000000
    }
    return v
}
fn add_big_u32(x u32) u64 { return x + 0x1_0000_0000 }
fn add_big_u32_d(x u32) u64 { return x + 4294967296 }
fn mul_big_i32(x i32) i64 { return x * 3000000000 }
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
fn neg_i32(x i32) i32 { return (x + -1) >> 31 }
fn e_oct_i32(x i32) i64 { return x + 0o17777777777 }
fn e_bin_u32(x u32) u64 { return x + 0b1111_1111_1111_1111_1111_1111_1111_1111 }
fn e_paren_fit(x u32) u64 { return x + (0xffff_ffff) }
fn e_oct_big_i32(x i32) i64 { return x + 0o20000000000 }
fn e_dec_fit_u32(x u32) u64 { return x + 2147483647 }
fn e_dec_big_u32(x u32) u64 { return x + 2147483648 }
fn plus_u32(x u32) u32 { return (x - +1) >> 31 }
fn neg_add_u32(x u32) u64 { return x + -1 }
fn neg_mul_u32(x u32) u64 { return x * -2 }
fn neg_sub_u32(x u32) u64 { return x - -1 }
fn neg_shift_u32(x u32) u32 { return (x + -1) >> 31 }
fn neg_7fff_u32(x u32) u64 { return x + -0x7fff_ffff }
fn neg_8000_u32(x u32) u64 { return x + -0x8000_0000 }
fn neg_plus_u32(x u32) u64 { return x + -(+0x8000_0000) }
fn neg_up_hex_u32(x u32) u64 { return x + -0X8000_0000 }
fn up_hex_u32(x u32) u64 { return x + 0XFFFF_FFFF }
fn up_oct_u32(x u32) u64 { return x + 0O37777777777 }
fn up_bin_u32(x u32) u64 { return x + 0B1111_1111_1111_1111_1111_1111_1111_1111 }
fn sub_07_u32(x u32) u64 { return x - 07 }
fn sub_007_u32(x u32) u64 { return x - 007 }
fn sub_0_7_u32(x u32) u64 { return x - 0_7 }
fn sub_010_u32(x u32) u64 { return x - 010 }
fn neg_010_u32(x u32) u64 { return x + -010 }
fn sub_lead0_2g_u32(x u32) u64 { return x - 02147483648 }
fn main() {
    if byte_eq(3, 3) != 1 { C.exit(1) }
    if byte_eq(3, 4) != 0 { C.exit(2) }
    if sub_shift(0) != 1 { C.exit(3) }
    if sub_shift(5) != 0 { C.exit(4) }
    if literal_lhs(2) != 1 { C.exit(5) }
    if wrap_u32(0xffffffff) != 0 { C.exit(6) }
    if digit(47) != 255 { C.exit(7) }
    if widen_u8(255) != 0 { C.exit(8) }
    a := []int{len: 300, init: index}
    if index_u8(a, 255) != 0 { C.exit(9) }
    if widen_i8(-128) != 127 { C.exit(10) }
    if widen_u16(65535) != 65534 { C.exit(11) }
    if promote(200, -3) != -600 { C.exit(12) }
    big := i64(1) << 40
    if (big - 1) >> 39 != 1 { C.exit(13) }
    if sub_2_32(0xffff_ffff) != -1 { C.exit(14) }
    if sub_2_32(0x8000_0000) != -2147483648 { C.exit(15) }
    if sub_2_32(5) != 5 { C.exit(16) }
    if add_big_u32(1) != 4294967297 { C.exit(17) }
    if add_big_u32_d(1) != 4294967297 { C.exit(18) }
    if mul_big_i32(2) != 6000000000 { C.exit(19) }
    if big_left_u32(1) != 4294967296 { C.exit(20) }
    if big_left_u32_d(1) != 4294967296 { C.exit(21) }
    if and_ffff_i32(-1) != 4294967295 { C.exit(22) }
    if and_ffff_i32_d(-1) != 4294967295 { C.exit(23) }
    if and_8000_i32(-1) != 2147483648 { C.exit(24) }
    if and_8000_i32_d(-1) != 2147483648 { C.exit(25) }
    if add_2g_i32(0) != 2147483648 { C.exit(26) }
    if add_2g_i32_h(0) != 2147483648 { C.exit(27) }
    if rune_big(1) != 4294967297 { C.exit(28) }
    if rune_big_d(1) != 4294967297 { C.exit(29) }
    if e_7fff_hex(1) != -2147483648 { C.exit(30) }
    if e_7fff_dec(1) != -2147483648 { C.exit(31) }
    if e_ffff_hex(1) != 0 { C.exit(32) }
    if e_ffff_dec(1) != 4294967296 { C.exit(33) }
    if e_neg_min(-1) != -2147483649 { C.exit(34) }
    if e_neg_min_h(-1) != -2147483649 { C.exit(35) }
    if e_neg_below(1) != -2147483648 { C.exit(36) }
    if e_paren_big(1) != 4294967297 { C.exit(37) }
    if neg_i32(0) != -1 { C.exit(38) }
    if e_oct_i32(1) != -2147483648 { C.exit(39) }
    if e_bin_u32(1) != 0 { C.exit(40) }
    if e_paren_fit(1) != 0 { C.exit(41) }
    if e_oct_big_i32(0) != 2147483648 { C.exit(42) }
    if e_dec_fit_u32(0xffff_ffff) != 2147483646 { C.exit(43) }
    if e_dec_big_u32(0xffff_ffff) != 6442450943 { C.exit(44) }
    if plus_u32(0) != 1 { C.exit(45) }
    if neg_add_u32(0) != 4294967295 { C.exit(46) }
    if neg_mul_u32(1) != 4294967294 { C.exit(47) }
    if neg_sub_u32(0xffff_ffff) != 0 { C.exit(48) }
    if neg_shift_u32(0) != 1 { C.exit(49) }
    if neg_7fff_u32(0) != 2147483649 { C.exit(50) }
    if neg_8000_u32(0) != 18446744071562067968 { C.exit(51) }
    if neg_plus_u32(1) != 2147483649 { C.exit(52) }
    if neg_up_hex_u32(1) != 18446744071562067969 { C.exit(53) }
    if up_hex_u32(1) != 0 { C.exit(54) }
    if up_oct_u32(1) != 0 { C.exit(55) }
    if up_bin_u32(1) != 0 { C.exit(56) }
    if sub_07_u32(0) != 4294967289 { C.exit(57) }
    if sub_007_u32(0) != 4294967289 { C.exit(58) }
    if sub_0_7_u32(0) != 4294967289 { C.exit(59) }
    if sub_010_u32(0) != 4294967286 { C.exit(60) }
    if neg_010_u32(0) != 4294967286 { C.exit(61) }
    if sub_lead0_2g_u32(0) != 18446744071562067968 { C.exit(62) }
}
')!
		compiled := exec_native([@VEXE, '-gc', 'none', '-nocache', '-b', 'arm64', '-o', output,
			path])
		assert compiled.exit_code == 0, compiled.output
		result := os.exec([output])
		assert result.exit_code == 0, 'exit ${result.exit_code}: ${result.output}'
	}
}

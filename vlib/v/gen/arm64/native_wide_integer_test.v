// vtest build: macos && arm64

module arm64

$if macos && arm64 {
	import os
	import v.parser
	import v.pref
	import v.ssa
	import v.transform
	import v.types
}

fn test_native_wide_integer_sign_extension_and_right_shifts() {
	$if macos && arm64 {
		// Compare the actual native representation to fixed two's-complement limbs.
		// Runtime parameters prevent constant folding from hiding scalar widening.
		source := r'module main
fn C.exit(int)
struct WideBits {
    low u64
    high u64
}
type SignedWide = i128
fn check_bits(value voidptr, low u64, high u64, code int) {
    bits := unsafe { *(&WideBits(value)) }
    if bits.low != low || bits.high != high { C.exit(code) }
}
fn check_conversions(signed i64, small i8, unsigned_scalar u64) {
    literal_negative := i128(-3)
    check_bits(&literal_negative, 0xfffffffffffffffd, 0xffffffffffffffff, 8)
    literal_positive := u128((0x8000000000000001))
    check_bits(&literal_positive, 0x8000000000000001, 0, 9)
    literal_wrapped := u128(i64(u64(0x8000000000000001)))
    check_bits(&literal_wrapped, 0x8000000000000001, 0xffffffffffffffff, 41)
    signed_wide := i128(signed)
    check_bits(&signed_wide, 0xfffffffffffffffd, 0xffffffffffffffff, 1)
    small_wide := i128(small)
    check_bits(&small_wide, 0xfffffffffffffffe, 0xffffffffffffffff, 2)
    unsigned_wide := i128(unsigned_scalar)
    check_bits(&unsigned_wide, 0xffffffffffffffff, 0, 3)
    square := unsigned_wide * unsigned_wide
    check_bits(&square, 1, 0xfffffffffffffffe, 42)
    wrapped := u128(signed)
    check_bits(&wrapped, 0xfffffffffffffffd, 0xffffffffffffffff, 4)
    positive_wide := i128(i64(7))
    check_bits(&positive_wide, 7, 0, 5)
    minimum := i128(i64(-9223372036854775807) - 1)
    check_bits(&minimum, 0x8000000000000000, 0xffffffffffffffff, 6)
    mixed := i128(0) + signed
    check_bits(&mixed, 0xfffffffffffffffd, 0xffffffffffffffff, 7)
    negative := (signed_wide << 64) | i128(u64(0x8000000000000001))
    positive := (i128(3) << 64) | i128(u64(0x8000000000000001))
    unsigned := (u128(0xfffffffffffffffd) << 64) | u128(0x8000000000000001)
    negative_0 := negative >> 0
    check_bits(&negative_0, 0x8000000000000001, 0xfffffffffffffffd, 10)
    negative_1 := negative >> 1
    check_bits(&negative_1, 0xc000000000000000, 0xfffffffffffffffe, 11)
    negative_63 := negative >> 63
    check_bits(&negative_63, 0xfffffffffffffffb, 0xffffffffffffffff, 12)
    negative_64 := negative >> 64
    check_bits(&negative_64, 0xfffffffffffffffd, 0xffffffffffffffff, 13)
    negative_65 := negative >> 65
    check_bits(&negative_65, 0xfffffffffffffffe, 0xffffffffffffffff, 14)
    negative_127 := negative >> 127
    check_bits(&negative_127, 0xffffffffffffffff, 0xffffffffffffffff, 15)
    positive_0 := positive >> 0
    check_bits(&positive_0, 0x8000000000000001, 0x0000000000000003, 16)
    positive_1 := positive >> 1
    check_bits(&positive_1, 0xc000000000000000, 0x0000000000000001, 17)
    positive_63 := positive >> 63
    check_bits(&positive_63, 0x0000000000000007, 0x0000000000000000, 18)
    positive_64 := positive >> 64
    check_bits(&positive_64, 0x0000000000000003, 0x0000000000000000, 19)
    positive_65 := positive >> 65
    check_bits(&positive_65, 0x0000000000000001, 0x0000000000000000, 20)
    positive_127 := positive >> 127
    check_bits(&positive_127, 0x0000000000000000, 0x0000000000000000, 21)
    unsigned_0 := unsigned >> 0
    check_bits(&unsigned_0, 0x8000000000000001, 0xfffffffffffffffd, 22)
    unsigned_1 := unsigned >> 1
    check_bits(&unsigned_1, 0xc000000000000000, 0x7ffffffffffffffe, 23)
    unsigned_63 := unsigned >> 63
    check_bits(&unsigned_63, 0xfffffffffffffffb, 0x0000000000000001, 24)
    unsigned_64 := unsigned >> 64
    check_bits(&unsigned_64, 0xfffffffffffffffd, 0x0000000000000000, 25)
    unsigned_65 := unsigned >> 65
    check_bits(&unsigned_65, 0x7ffffffffffffffe, 0x0000000000000000, 26)
    unsigned_127 := unsigned >> 127
    check_bits(&unsigned_127, 0x0000000000000001, 0x0000000000000000, 27)
    logical_0 := negative >>> 0
    check_bits(&logical_0, 0x8000000000000001, 0xfffffffffffffffd, 28)
    logical_1 := negative >>> 1
    check_bits(&logical_1, 0xc000000000000000, 0x7ffffffffffffffe, 29)
    logical_63 := negative >>> 63
    check_bits(&logical_63, 0xfffffffffffffffb, 0x0000000000000001, 30)
    logical_64 := negative >>> 64
    check_bits(&logical_64, 0xfffffffffffffffd, 0x0000000000000000, 31)
    logical_65 := negative >>> 65
    check_bits(&logical_65, 0x7ffffffffffffffe, 0x0000000000000000, 32)
    logical_127 := negative >>> 127
    check_bits(&logical_127, 0x0000000000000001, 0x0000000000000000, 33)
    alias := SignedWide(negative)
    alias_shifted := alias >> 65
    check_bits(&alias_shifted, 0xfffffffffffffffe, 0xffffffffffffffff, 40)
}
fn main() {
    check_conversions(-3, -2, u64(0xffffffffffffffff))
}
'
		path := os.join_path(os.vtmp_dir(), 'arm64_signed_wide_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, source) or { panic(err) }
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.annotate_types()
		assert tc.errors.len == 0, tc.errors.str()
		transform.transform(mut a, tc)
		m := ssa.build_with_options(a, map[string]bool{}, tc, ssa.BuildOptions{
			target: ssa.TargetData{ os: 'macos', arch: 'arm64' }
		})
		assert m.instrs.any(it.op == .umulh)
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		result := os.exec([output])
		assert result.exit_code == 0, 'exit ${result.exit_code}: ${result.output}'
	}
}

fn test_native_wide_integer_compound_assignments_and_wide_literals() {
	$if macos && arm64 {
		// Runtime parameters keep every compound assignment out of constant folding.
		source := r'module main
fn C.exit(int)
struct WideBits {
    low u64
    high u64
}
struct Box {
mut:
    value u128
}
type Big = i128
const wide_const = u128(0x1234567890abcdef0011223344556677)
fn check_bits(value voidptr, low u64, high u64, code int) {
    bits := unsafe { *(&WideBits(value)) }
    if bits.low != low || bits.high != high { C.exit(code) }
}
fn add_through(x &u128, step u64) {
    unsafe {
        *x += step
    }
}
fn check_compound(start u64, step u64, count int, signed i64) {
    mut x := u128(start)
    x += u128(7)
    check_bits(&x, 12, 0, 1)
    x -= step
    check_bits(&x, 10, 0, 2)
    x -= u128(11)
    check_bits(&x, 0xffffffffffffffff, 0xffffffffffffffff, 3)
    x += 2
    check_bits(&x, 1, 0, 4)
    x *= u128(0x10000000000000000)
    check_bits(&x, 0, 1, 5)
    x *= step
    check_bits(&x, 0, 2, 6)
    x /= u128(3)
    check_bits(&x, 0xaaaaaaaaaaaaaaaa, 0, 7)
    x %= u128(1000)
    check_bits(&x, 410, 0, 8)
    x |= u128(0xf0) << 64
    check_bits(&x, 410, 0xf0, 9)
    x &= ~u128(0xff)
    check_bits(&x, 256, 0xf0, 10)
    x ^= u128(0x0f) << 64
    check_bits(&x, 256, 0xff, 11)
    mut shifted := u128(start)
    shifted <<= count
    check_bits(&shifted, 0, 5 << 6, 12)
    shifted >>= count + 1
    check_bits(&shifted, 2, 0, 13)
    shifted <<= 64
    check_bits(&shifted, 0, 2, 14)
    shifted <<= 128
    check_bits(&shifted, 0, 0, 15)
    mut negative := i128(signed)
    negative *= 3
    check_bits(&negative, 0xfffffffffffffff1, 0xffffffffffffffff, 16)
    negative >>= 1
    check_bits(&negative, 0xfffffffffffffff8, 0xffffffffffffffff, 17)
    negative >>>= 125
    check_bits(&negative, 7, 0, 18)
    negative = i128(signed)
    negative /= 2
    check_bits(&negative, 0xfffffffffffffffe, 0xffffffffffffffff, 19)
    negative %= 3
    check_bits(&negative, 0xfffffffffffffffe, 0xffffffffffffffff, 20)
    mut box := Box{
        value: u128(start)
    }
    box.value += u128(0xffffffffffffffff)
    check_bits(&box.value, 4, 1, 21)
    mut values := [u128(start), u128(step)]
    values[1] *= u128(21)
    check_bits(&values[1], 42, 0, 22)
    mut through := u128(start)
    add_through(&through, step)
    check_bits(&through, 7, 0, 23)
    mut filled := i128(signed)
    filled >>= count * 2
    check_bits(&filled, 0xffffffffffffffff, 0xffffffffffffffff, 24)
    filled >>>= count * 2
    check_bits(&filled, 0, 0, 25)
    mut cleared := u128(start)
    cleared <<= count * 2
    check_bits(&cleared, 0, 0, 26)
    filled = i128(signed)
    filled <<= -count
    check_bits(&filled, 0, 0, 27)
    // An alias of i128 keeps the signed shift, division and remainder.
    mut big := Big(signed)
    big <<= 2
    big >>= 1
    check_bits(&big, 0xfffffffffffffff6, 0xffffffffffffffff, 28)
    big /= Big(-3)
    check_bits(&big, 3, 0, 29)
    big = Big(signed)
    big %= Big(3)
    check_bits(&big, 0xfffffffffffffffe, 0xffffffffffffffff, 37)
    big = Big(signed)
    big >>= count
    check_bits(&big, 0xffffffffffffffff, 0xffffffffffffffff, 38)
}
fn check_literals() {
    above_u64 := u128(0x10000000000000000)
    check_bits(&above_u64, 0, 1, 30)
    decimal := u128(18446744073709551617)
    check_bits(&decimal, 1, 1, 31)
    maximum := u128(340282366920938463463374607431768211455)
    check_bits(&maximum, 0xffffffffffffffff, 0xffffffffffffffff, 32)
    minimum := i128(-170141183460469231731687303715884105728)
    check_bits(&minimum, 0, 0x8000000000000000, 33)
    negative := i128(-0x10000000000000001)
    check_bits(&negative, 0xffffffffffffffff, 0xfffffffffffffffe, 34)
    binary := u128(0b1_0000000000000000000000000000000000000000000000000000000000000011)
    check_bits(&binary, 3, 1, 35)
    check_bits(&wide_const, 0x0011223344556677, 0x1234567890abcdef, 36)
}
fn main() {
    check_compound(5, 2, 70, -5)
    check_literals()
}
'
		path := os.join_path(os.vtmp_dir(), 'arm64_wide_compound_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, source) or { panic(err) }
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.annotate_types()
		assert tc.errors.len == 0, tc.errors.str()
		transform.transform(mut a, tc)
		m := ssa.build_with_options(a, map[string]bool{}, tc, ssa.BuildOptions{
			target: ssa.TargetData{ os: 'macos', arch: 'arm64' }
		})
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		result := os.exec([output])
		assert result.exit_code == 0, 'exit ${result.exit_code}: ${result.output}'
	}
}

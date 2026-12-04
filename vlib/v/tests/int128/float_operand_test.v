// vtest vflags: -no-retry-compilation
// A 128-bit integer combined with a float is a float. The portable
// representation is a struct, so each case has to convert the 128-bit operand
// before the float arithmetic; the same file runs natively and portably. A C
// compiler that cannot build the portable form must not be retried with
// another one, which would build the native form instead.
import math
import os

type WideHalf = f64
type WideHalf32 = f32
type WideRatio = WideHalf
type WideRatio32 = WideHalf32

const wide_value = (u128(1) << 100) + u128(7)
const wide_small_product = u128(7) * 0.5
const wide_reverse_product = 0.5 * i128(7)
const wide_large_product = wide_value * 0.5
const wide_f32_product = f32(0.5) * wide_value
const wide_runtime_product = wide_source() * 0.5
const wide_as_f64 = f64(wide_value)
const wide_as_alias = WideHalf(wide_value)

fn wide_source() u128 {
	return wide_value
}

struct WideFloatFields {
	value i128
	half  f32
}

fn check_wide_float[T, U](x T, half U, expected_type string) {
	sum := x + half
	reverse_sum := half + x
	difference := x - half
	reverse_difference := half - x
	product := x * half
	reverse_product := half * x
	quotient := x / half
	reverse_quotient := half / x
	assert typeof(sum).name == expected_type
	assert typeof(reverse_quotient).name == expected_type
	assert sum == 7.5
	assert reverse_sum == 7.5
	assert difference == 6.5
	assert reverse_difference == -6.5
	assert product == 3.5
	assert reverse_product == 3.5
	assert quotient == 14.0
	if expected_type == 'f32' {
		assert math.f32_bits(f32(reverse_quotient)) == math.f32_bits(f32(0.5) / f32(7))
	} else {
		assert math.f64_bits(f64(reverse_quotient)) == math.f64_bits(0.5 / f64(7))
	}
}

fn test_wide_integer_and_float_operands() {
	check_wide_float(i128(7), f64(0.5), 'f64')
	check_wide_float(u128(7), f64(0.5), 'f64')
	check_wide_float(i128(7), f32(0.5), 'f32')
	check_wide_float(u128(7), f32(0.5), 'f32')
}

fn test_wide_locals_fields_and_elements() {
	s := i128(-7)
	u := u128(7)
	h := 0.5
	g := f32(0.5)
	a := s * h
	b := h - u
	c := u / g
	d := g + s
	assert typeof(a).name == 'f64' && a == -3.5
	assert typeof(b).name == 'f64' && b == -6.5
	assert typeof(c).name == 'f32' && c == f32(14.0)
	assert typeof(d).name == 'f32' && d == f32(-6.5)
	fields := WideFloatFields{
		value: 7
		half:  0.5
	}
	values := [u128(7)]
	e := fields.value * fields.half
	f := values[0] * fields.half
	assert typeof(e).name == 'f32' && e == f32(3.5)
	assert typeof(f).name == 'f32' && f == f32(3.5)
	// Above 64 bits the operand is converted whole, not limb by limb.
	big := (u128(1) << 100) + (u128(1) << 64)
	assert big * 0.5 == f64(u128(1) << 99) + f64(u128(1) << 63)
	assert -i128(big) + 0.0 == -(f64(u128(1) << 100) + f64(u128(1) << 64))
}

fn test_wide_constants() {
	assert wide_small_product == 3.5
	assert wide_reverse_product == 3.5
	assert wide_large_product == f64(u128(1) << 99)
	assert wide_f32_product == f32(u128(1) << 99)
	assert wide_runtime_product == f64(u128(1) << 99)
	assert wide_as_f64 == f64(u128(1) << 100)
	assert f64(wide_as_alias) == f64(u128(1) << 100)
}

struct WideAliasHolder {
	r64 WideRatio
	r32 WideRatio32
}

fn wide_return_ratio(x u128) WideRatio {
	return WideRatio(x)
}

fn wide_return_ratio32(x i128) WideRatio32 {
	return WideRatio32(x)
}

fn wide_take_ratio(r WideRatio) f64 {
	return f64(r)
}

fn wide_take_ratio32(r WideRatio32) f32 {
	return f32(r)
}

fn test_wide_casts_to_float_aliases() {
	x := u128(7)
	s := i128(-7)
	assert f64(WideHalf(x)) == 7.0
	assert f32(WideHalf32(s)) == f32(-7.0)
	// An alias of an alias reaches the generator as an alias.
	assert f64(WideRatio(x)) == 7.0
	assert f32(WideRatio32(s)) == f32(-7.0)
	assert math.f32_bits(f32(WideRatio32((u128(1) << 60) + (u128(1) << 36) + u128(1)))) == u32(0x5d800001)
	// Expected-type contexts (returns, call arguments, struct fields) must not elide the conversion.
	assert f64(wide_return_ratio(x)) == 7.0
	assert f32(wide_return_ratio32(s)) == f32(-7.0)
	assert wide_take_ratio(WideRatio(x)) == 7.0
	assert wide_take_ratio32(WideRatio32(s)) == f32(-7.0)
	holder := WideAliasHolder{
		r64: WideRatio(x)
		r32: WideRatio32(s)
	}
	assert f64(holder.r64) == 7.0
	assert f32(holder.r32) == f32(-7.0)
}

// A constant whose address is taken is kept in C storage, with a C static
// initializer, which cannot call the conversion helpers. The constants above are
// not stored that way, so this case builds a program that takes the addresses of
// such constants, with the compiler under test.
fn test_wide_float_constants_in_a_program() {
	dir := os.join_path(os.temp_dir(), 'v_int128_float_consts_${os.getpid()}')
	os.mkdir(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'consts.v')
	os.write_file(src, 'import math\n\nconst a = u128(7) * 0.5\nconst b = 0.5 * i128(7)\nconst c = f32(0.5) * ((u128(1) << 100) + u128(7))\nconst d = f64((u128(1) << 100) + u128(7))\nconst e = WideRatio((u128(1) << 100) + u128(7))\n\ntype WideHalf = f64\ntype WideRatio = WideHalf\n\nfn bits64(x &f64) u64 {\n\treturn math.f64_bits(*x)\n}\n\nfn bits32(x &f32) u32 {\n\treturn math.f32_bits(*x)\n}\n\nfn main() {\n\tprintln(bits64(&a))\n\tprintln(bits64(&b))\n\tprintln(bits32(&c))\n\tprintln(bits64(&d))\n\tprintln(math.f64_bits(f64(e)))\n}\n')!
	suffix := $if windows { '.exe' } $else { '' }
	exe := os.join_path(dir, 'consts${suffix}')
	// Keep the program on the same representation as the test.
	portable := $if v3_no_native_int128 ? { ' -d v3_no_native_int128' } $else { '' }
	build := os.exec([@VEXE, '-no-retry-compilation', '-cc', @CCOMPILER, ...(os.split_args(portable) or {
		panic(err)
	}), '-o', exe, src])
	assert build.exit_code == 0, 'the program did not compile: ${build.output}'
	run := os.exec([exe])
	assert run.exit_code == 0
	assert run.output.split_into_lines() == ['4615063718147915776', '4615063718147915776', '1895825408',
		'5057542381537067008', '5057542381537067008']
}

fn test_wide_compound_assignment_to_a_float() {
	mut wide := f64(0.5)
	mut small := f32(0.5)
	wide += i128(7)
	small += u128(7)
	assert wide == 7.5 && small == f32(7.5)
	wide -= u128(2)
	small -= i128(2)
	assert wide == 5.5 && small == f32(5.5)
	wide *= i128(3)
	small *= u128(3)
	assert wide == 16.5 && small == f32(16.5)
	wide /= u128(2)
	small /= i128(2)
	assert wide == 8.25 && small == f32(8.25)
}

const wide_midpoint_f32 = f32((u128(1) << 60) + (u128(1) << 36) + u128(1))

fn test_wide_operand_is_converted_once() {
	// The 128-bit operand is converted to the float type of the expression, as C
	// converts a native 128-bit operand: once, here to the nearest f32.
	x := (u128(1) << 60) + (u128(1) << 36) + u128(1)
	zero := f32(0)
	assert math.f32_bits(x + zero) == u32(0x5d800001)
	assert math.f32_bits(zero + x) == u32(0x5d800001)
	assert math.f32_bits(x * f32(0.5)) == u32(0x5d000001)
	assert math.f32_bits(wide_midpoint_f32) == u32(0x5d800001)
	// The largest u128 is infinity as an f32, before it is halved.
	assert math.f32_bits(~u128(0) * f32(0.5)) == u32(0x7f800000)
}

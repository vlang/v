// vtest build: macos && arm64

module arm64

import os
import v.util.vtest.native_fixture

$if macos && arm64 {
	import v.parser
	import v.pref
	import v.ssa
	import v.transform
	import v.types
}

const native_test_compiler = os.join_path(os.vtmp_dir(), 'arm64_bounds_check_compiler_${os.getpid()}')

const bounds_check_source = r'module main

import os

struct Point {
mut:
	x int
}

const const_values = [1, 2, 3]

@[direct_array_access]
fn direct_read(values []int, i int) int {
	return values[i]
}

struct Holder[T] {
	items []T
}

@[direct_array_access]
fn generic_direct_read[T](values []T, i int) T {
	return values[i]
}

@[direct_array_access]
fn (h Holder[T]) direct_at(i int) T {
	return h.items[i]
}

fn generic_read[T](values []T, i int) T {
	return values[i]
}

fn mut_read(mut values []int, i int) int {
	return values[i]
}

fn mut_write(mut values []int, i int) {
	values[i] = 9
}

fn fixed_mut_read(mut values [4]int, i int) int {
	return values[i]
}

struct TextHolder {
mut:
 text string
}

fn replace_text(mut h TextHolder) int {
 h.text = "x"
 return 2
}

fn replace_array(mut values []int) int {
 values = [99]
 return 2
}

fn main() {
	mode := os.args[1]
	i := os.args[2].int()
	mut values := [10, 20, 30]
	mut fixed := [4]int{}
	mut points := [Point{}, Point{}]
	text := "abc"
	match mode {
		"string_snapshot" {
			mut h := TextHolder{ text: text }
			println(h.text[replace_text(mut h)])
		}
		"snapshot" { println(values[replace_array(mut values)]) }
		"read" { println(values[i]) }
		"write" { values[i] = 5 println(values) }
		"op_assign" { values[i] += 5 println(values) }
		"mut_read" { println(mut_read(mut values, i)) }
		"mut_write" { mut_write(mut values, i) println(values) }
		"field" { points[i].x = 3 println(points[0].x) }
		"nested" { values[values[i]] = 1 println(values) }
		"fixed_read" { println(fixed[i]) }
		"fixed_write" { fixed[i] = 1 println(fixed) }
		"fixed_mut_read" { println(fixed_mut_read(mut fixed, i)) }
		"string" { println(text[i]) }
		"const" { println(const_values[i]) }
		"unsafe" { x := unsafe { values[i] } println(x == 0 || x != 0) }
		"direct" { x := direct_read(values, i) println(x == 0 || x != 0) }
		"generic_direct" { x := generic_direct_read(values, i) println(x == 0 || x != 0) }
		"generic_method_direct" { x := Holder[int]{ items: values }.direct_at(i) println(x == 0 || x != 0) }
		"generic" { println(generic_read(values, i)) }
		"range" { mut sum := 0 for j in 0 .. values.len { sum += values[j] } println(sum) }
		else {}
	}
}
'

fn testsuite_end() {
	os.rm(native_test_compiler) or {}
}

fn exec_native(args []string) os.Result {
	return native_fixture.run('arm64', @VEXE, native_test_compiler, args)
}

fn compile_bounds_check_program(root string, name string, flags []string) string {
	source := os.join_path(root, 'bounds.v')
	os.write_file(source, bounds_check_source) or { panic(err) }
	binary := os.join_path(root, name)
	mut args := [@VEXE, '-gc', 'none', '-nocache', '-b', 'arm64']
	args << flags
	args << ['-o', binary, source]
	compiled := exec_native(args)
	assert compiled.exit_code == 0, compiled.output
	return binary
}

fn run_bounds_check_case(binary string, mode string, index int) os.Result {
	return os.exec([binary, mode, index.str()])
}

fn assert_bounds_panic(binary string, mode string, index int, message string) {
	result := run_bounds_check_case(binary, mode, index)
	assert result.exit_code == 1, '${mode} ${index}: exit ${result.exit_code}: ${result.output}'
	assert result.output.contains(message), '${mode} ${index}: ${result.output}'
}

fn assert_bounds_ok(binary string, mode string, index int, output string) {
	result := run_bounds_check_case(binary, mode, index)
	assert result.exit_code == 0, '${mode} ${index}: exit ${result.exit_code}: ${result.output}'
	assert result.output.trim_space() == output, '${mode} ${index}: ${result.output}'
}

// Out-of-range indexes panic with the messages of the C backend's checks.
fn test_native_index_out_of_range_panics() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_bounds_check_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		binary := compile_bounds_check_program(root, 'checked', [])
		get := 'array.get: index out of range (i,a.len):'
		set := 'array.set: index out of range (i,a.len):'
		assert_bounds_panic(binary, 'read', 5, '${get}5, 3')
		assert_bounds_panic(binary, 'read', -1, '${get}-1, 3')
		assert_bounds_panic(binary, 'write', 3, '${set}3, 3')
		assert_bounds_panic(binary, 'op_assign', 5, '${get}5, 3')
		assert_bounds_panic(binary, 'mut_read', 5, '${get}5, 3')
		assert_bounds_panic(binary, 'mut_write', 5, '${set}5, 3')
		assert_bounds_panic(binary, 'field', 2, '${get}2, 2')
		assert_bounds_panic(binary, 'nested', 5, '${get}5, 3')
		assert_bounds_panic(binary, 'fixed_read', 4, 'fixed array index out of range (index: 4, len: 4)')
		assert_bounds_panic(binary, 'fixed_write', -2,
			'fixed array index out of range (index: -2, len: 4)')
		assert_bounds_panic(binary, 'fixed_mut_read', 7,
			'fixed array index out of range (index: 7, len: 4)')
		assert_bounds_panic(binary, 'string', 3, 'string index out of range(idx,s.len):3, 3')
		assert_bounds_panic(binary, 'const', 5, '${get}5, 3')
		assert_bounds_panic(binary, 'generic', 5, '${get}5, 3')

		assert_bounds_ok(binary, 'read', 2, '30')
		assert_bounds_ok(binary, 'snapshot', 0, '30')
		assert_bounds_ok(binary, 'write', 0, '[5, 20, 30]')
		assert_bounds_ok(binary, 'op_assign', 1, '[10, 25, 30]')
		assert_bounds_ok(binary, 'mut_write', 2, '[10, 20, 9]')
		assert_bounds_ok(binary, 'fixed_write', 3, '[0, 0, 0, 1]')
		assert_bounds_ok(binary, 'string', 1, '98')
		assert_bounds_ok(binary, 'string_snapshot', 0, '99')
		assert_bounds_ok(binary, 'const', 0, '1')
		assert_bounds_ok(binary, 'range', 0, '60')
		// `unsafe {}` and `@[direct_array_access]` skip the check, as in the C backend.
		assert_bounds_ok(binary, 'unsafe', 5, 'true')
		assert_bounds_ok(binary, 'direct', 5, 'true')
		// Concrete copies of generic functions and methods keep the attribute.
		assert_bounds_ok(binary, 'generic_direct', 5, 'true')
		assert_bounds_ok(binary, 'generic_method_direct', 5, 'true')
		assert_bounds_ok(binary, 'generic', 1, '20')

		forced := compile_bounds_check_program(root, 'forced', ['-force-bounds-checking'])
		assert_bounds_panic(forced, 'direct', 5, '${get}5, 3')
		assert_bounds_panic(forced, 'generic_direct', 5, '${get}5, 3')
		assert_bounds_panic(forced, 'generic_method_direct', 5, '${get}5, 3')
		assert_bounds_ok(forced, 'unsafe', 5, 'true')

		unchecked := compile_bounds_check_program(root, 'unchecked', ['-no-bounds-checking'])
		assert_bounds_ok(unchecked, 'unsafe', 5, 'true')
		assert_bounds_ok(unchecked, 'read', 2, '30')
		result := run_bounds_check_case(unchecked, 'fixed_read', 4)
		assert !result.output.contains('index out of range'), result.output
	}
}

// Implicit slice clones call the builtin `array.clone_static_to_depth`, which
// the native backends must build from source like any other used function.
fn test_native_implicit_slice_clones_copy_their_source() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_slice_clone_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, r'module main
fn C.exit(int)
struct Holder {
mut:
    items []int
}
fn main() {
    mut bytes := []u8{len: 8}
    for i in 0 .. 8 { bytes[i] = u8(i) }
    view := bytes[2..5]
    bytes[3] = 99
    if view.len != 3 || view[0] != 2 || view[1] != 3 || view[2] != 4 { C.exit(1) }
    values := [1, 2, 3, 4]
    mut tail := values[1..]
    tail[0] = 7
    if tail != [7, 3, 4] || values != [1, 2, 3, 4] { C.exit(2) }
    mut holder := Holder{
        items: values[1..3]
    }
    holder.items[0] = 8
    if holder.items != [8, 3] || values[1] != 2 { C.exit(3) }
    nested := [[1, 2], [3, 4], [5, 6]]
    mut inner := nested[1..]
    inner[0][0] = 9
    inner[1] << 7
    if inner != [[9, 4], [5, 6, 7]] || nested != [[1, 2], [3, 4], [5, 6]] { C.exit(4) }
}
')!
		compiled := exec_native([@VEXE, '-gc', 'none', '-nocache', '-b', 'arm64', '-o', output,
			path])
		assert compiled.exit_code == 0, compiled.output
		result := os.exec([output])
		assert result.exit_code == 0, 'exit ${result.exit_code}: ${result.output}'
	}
}

fn test_native_real_float_unions_share_storage_before_and_after_transform() {
	$if macos && arm64 {
		source := r'module main
import strconv
fn C.exit(int)
fn C.malloc(uint) voidptr
fn C.memcpy(voidptr, voidptr, uint) voidptr
fn memdup(value voidptr, size int) voidptr {
    return C.memcpy(C.malloc(uint(size)), value, uint(size))
}
fn bits64(value strconv.Float64u) u64 { return unsafe { value.u } }
fn main() {
    if sizeof(strconv.Float64u) != 8 || sizeof(strconv.Float32u) != 4 { C.exit(1) }
    mut zero64 := strconv.Float64u{}
    if unsafe { zero64.u } != 0 { C.exit(2) }
    zero64.u = u64(0x3ff4000000000000)
    if unsafe { zero64.f } != 1.25 { C.exit(3) }
    from_bits := strconv.Float64u{u: u64(0x408f400000000000)}
    if unsafe { from_bits.f } != 1000.0 { C.exit(4) }
    from_float := strconv.Float64u{f: -2.5}
    if bits64(from_float) != u64(0xc004000000000000) { C.exit(5) }
    heap64 := &strconv.Float64u{u: u64(0x3fe0000000000000)}
    if unsafe { heap64.f } != 0.5 { C.exit(6) }
    mut zero32 := strconv.Float32u{}
    zero32.u = u32(0x3fa00000)
    if unsafe { zero32.f } != f32(1.25) { C.exit(7) }
    from32 := strconv.Float32u{f: f32(-2.5)}
    if unsafe { from32.u } != u32(0xc0200000) { C.exit(8) }
    heap32 := &strconv.Float32u{u: u32(0x3f000000)}
    if unsafe { heap32.f } != f32(0.5) { C.exit(9) }
}
'
		for mode in 0 .. 3 {
			path := os.join_path(os.vtmp_dir(), 'arm64_float_union_${os.getpid()}_${mode}.v')
			output := path.all_before_last('.')
			defer {
				os.rm(path) or {}
				os.rm(output) or {}
			}
			os.write_file(path, source)!
			mut preferences := pref.new_preferences()
			preferences.backend = 'arm64'
			mut p := parser.Parser.new(preferences)
			mut a := p.parse_files([path, os.join_path(@VEXEROOT, 'vlib', 'strconv', 'structs.v')])
			assert p.diagnostics.len == 0, p.diagnostics.str()
			mut tc := types.TypeChecker.new(a)
			tc.building_v_fast = mode == 2
			tc.collect(a)
			if mode != 2 {
				tc.annotate_types()
			}
			assert tc.errors.len == 0, tc.errors.str()
			if mode == 1 {
				transform.transform(mut a, tc)
			} else if mode == 2 {
				_, _, errors := transform.transform_with_used_opt_config_scoped_workers_checked(mut a, tc, map[string]bool{}, false, true, false, true)
				assert errors.len == 0, errors.str()
			}
			m := ssa.build_with_used(a, map[string]bool{}, tc)
			mut g := Gen.new(m)
			g.gen()
			g.write_and_link(output)
			result := os.exec([output])
			assert result.exit_code == 0, 'mode=${mode}, exit ${result.exit_code}: ${result.output}'
		}
	}
}

fn test_native_float_formatting_matches_c_rounding_and_shortest_decimal_expansion() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_float_format_parity_${os.getpid()}.v')
		c_output := path.all_before_last('.') + '_c'
		native_output := path.all_before_last('.') + '_native'
		defer {
			os.rm(path) or {}
			os.rm(c_output) or {}
			os.rm(native_output) or {}
		}
		mut source := 'module main\nimport strconv\nimport math\nfn main() {\n'
		mut cases := []string{}
		precisions := [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20,
			35, 40, 200]
		values := ['1.25', '-1.25', '1.125', '-1.125', '2.15', '-2.15', '2.675', '0.125', '0.005',
			'-0.005', '0.0005', '9.95', '-9.95', '9.995', '-9.995', '99.95', '999.5', '0.1',
			'8068285150000.0', '6157934977475107.0', '-330494.9', '1.2345678901234567', '1e23',
			'-1e23', '0.0', 'math.copysign(0.0, -1.0)', 'math.inf(1)', 'math.inf(-1)', 'math.nan()']
		for typ in ['f64', 'f32'] {
			for value in values {
				for precision in precisions {
					expression := '${typ}(${value})'
					format := '${expression}:.${precision}f'
					source += "println('" + r'${' + format + "}')\n"
					cases << format
				}
			}
			for value in ['1e23', '-1e23', '1.234e23', '-1.234e23', '1e20', '1e-6', '1e-7', '1.234e-7',
				'1e-20', '0.0', 'math.copysign(0.0, -1.0)', 'math.inf(1)', 'math.inf(-1)', 'math.nan()',
				if typ == 'f32' { 'math.max_f32' } else { 'math.max_f64' }, if typ == 'f32' {
					'math.smallest_non_zero_f32'
				} else {
					'math.smallest_non_zero_f64'
				}] {
				for suffix in ['', '_with_dot'] {
					expression := 'strconv.${typ}_to_str_l${suffix}(${typ}(${value}))'
					source += 'println(${expression})\n'
					cases << expression
				}
			}
		}
		for value in ['0.0', 'math.copysign(0.0, -1.0)', 'math.inf(1)', 'math.inf(-1)', 'math.nan()'] {
			source += "println('" + r'${' + value + ":.40}')\n"
			cases << '${value}:.40'
		}
		source += '}\n'
		os.write_file(path, source)!
		for backend, output in {
			'c':     c_output
			'arm64': native_output
		} {
			compiled := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-cc',
				'clang', '-b', backend, '-o', output, path])
			assert compiled.exit_code == 0, compiled.output
		}
		reference := os.exec([c_output])
		assert reference.exit_code == 0, reference.output
		native := os.exec([native_output])
		assert native.exit_code == 0, native.output
		expected_lines := reference.output.split_into_lines()
		actual_lines := native.output.split_into_lines()
		assert actual_lines.len == cases.len, native.output
		assert expected_lines.len == cases.len, reference.output
		for index, expected in expected_lines {
			assert actual_lines[index] == expected, '${cases[index]}: native=${actual_lines[index]}, C=${expected}'
		}
	}
}

fn test_native_float_unary_minus_preserves_zero_sign_bits() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_negative_zero_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, 'module main
fn C.exit(int)
union Bits64 { f f64 u u64 }
union Bits32 { f f32 u u32 }
fn literal64() f64 { return -0.0 }
fn literal32() f32 { return -f32(0.0) }
fn negate64(value f64) f64 { return -value }
fn negate32(value f32) f32 { return -value }
fn main() {
    literal_64 := Bits64{f: literal64()}
    literal_32 := Bits32{f: literal32()}
    negated_64 := Bits64{f: negate64(0.0)}
    negated_32 := Bits32{f: negate32(f32(0.0))}
    positive_64 := Bits64{f: negate64(literal64())}
    positive_32 := Bits32{f: negate32(literal32())}
    if unsafe { literal_64.u } != u64(0x8000000000000000) { C.exit(1) }
    if unsafe { literal_32.u } != u32(0x80000000) { C.exit(2) }
    if unsafe { negated_64.u } != u64(0x8000000000000000) { C.exit(3) }
    if unsafe { negated_32.u } != u32(0x80000000) { C.exit(4) }
    if unsafe { positive_64.u } != u64(0) { C.exit(5) }
    if unsafe { positive_32.u } != u32(0) { C.exit(6) }
    if negate64(17.0) != -17.0 || negate32(f32(-17.0)) != f32(17.0) { C.exit(7) }
}
')!
		for production in [false, true] {
			mut args := ['env', 'VFLAGS=', @VEXE, '-no-retry-compilation', '-cc', 'clang', '-gc',
				'none', '-nocache', '-b', 'arm64', '-o', output, path]
			// Before `-cc clang`, not between the option and its value.
			if production { args.insert(4, '-prod') }
			compiled := exec_native(args)
			assert compiled.exit_code == 0, compiled.output
			result := os.exec([output])
			assert result.exit_code == 0, 'production=${production}, exit ${result.exit_code}: ${result.output}'
		}
	}
}

fn test_native_float_runtime_fixtures() {
	$if macos && arm64 {
		dir := os.join_path(os.vtmp_dir(), 'arm64_float_batch_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		output := os.join_path(dir, 'program')
		os.cp(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata', 'native_float_runtime.vv'), path)!
		compiled := exec_native([@VEXE, '-gc', 'none', '-nocache', '-b', 'arm64', '-o', output,
			path])
		assert compiled.exit_code == 0, compiled.output
		for name in ['decimal', 'sorting', 'fixed_array', 'arguments'] {
			result := os.exec([output, name])
			assert result.exit_code == 0, 'fixture ${name}: ${result.exit_code}: ${result.output}'
		}
	}
}

fn test_native_byte_hex_and_real_sha256_tool_cache_keys() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_byte_hex_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, r'module main
import crypto.sha256
fn C.exit(int)
fn C.alarm(u32) u32
fn main() {
    C.alarm(5)
    empty := []u8{}
    if empty.hex() != "" { C.exit(1) }
    mut bytes := []u8{len: 256}
    for i in 0 .. 256 { bytes[i] = u8(i) }
    encoded := bytes.hex()
    if encoded.len != 512 { C.exit(2) }
    digits := "0123456789abcdef"
    for i in 0 .. 256 {
        if encoded[i * 2] != digits[i >> 4] || encoded[i * 2 + 1] != digits[i & 15] { C.exit(3) }
        if bytes[i] != u8(i) { C.exit(4) }
    }
    if unsafe { encoded.str[encoded.len] } != 0 { C.exit(5) }
    view := bytes[127..130]
    if view.hex() != "7f8081" { C.exit(6) }
    if bytes[255..].hex() != "ff" { C.exit(7) }
    if sha256.hexhash("") != "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855" { C.exit(8) }
    if sha256.hexhash("abc") != "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad" { C.exit(9) }
    if sha256.hexhash("V") != "de5a6f78116eca62d7fc5ce159d23ae6b889b365a1739ad2cf36f925a140d0cc" { C.exit(10) }
    C.alarm(0)
}
')!
		compiled := exec_native([@VEXE, '-gc', 'none', '-nocache', '-b', 'arm64', '-o', output,
			path])
		assert compiled.exit_code == 0, compiled.output
		result := os.exec([output])
		assert result.exit_code == 0, 'exit ${result.exit_code}: ${result.output}'
	}
}

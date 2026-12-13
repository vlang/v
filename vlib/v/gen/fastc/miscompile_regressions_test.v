import os
import time
import v.cmdexec

// Programs FastC compiled without an error but to code that computes something else than
// the C backend; each was found running vlib's or blobly_emb's tests under FastC.

const fastc_miscompile_root = os.join_path(os.vtmp_dir(),
	'fastc_miscompile_${os.getpid()}_${time.now().unix_nano()}')

const fastc_miscompile_marker = '__fastc_miscompile_case__:'

fn testsuite_end() {
	os.rmdir_all(fastc_miscompile_root) or {}
}

fn fastc_miscompile_program() string {
	program := os.join_path(fastc_miscompile_root, 'program')
	if os.is_executable(program) {
		return program
	}
	source_dir := os.join_path(fastc_miscompile_root, 'source')
	tmp := os.join_path(fastc_miscompile_root, 'tmp')
	os.mkdir_all(source_dir) or { panic(err) }
	os.mkdir_all(tmp) or { panic(err) }
	// Every case in this executable uses only local state at runtime.
	cases := {
		'mut_section_interface':    mut_section_interface_source
		'custom_error':             custom_error_source
		'result_interface_payload': result_interface_payload_source
		'integer_operators':        integer_operators_source
		'fixed_array_mut':          fixed_array_mut_source
		'packed_struct':            packed_struct_source
	}
	mut dispatch := 'module main\nfn C.getenv(&char) &char\nfn main() {\n'
	dispatch += 'selected := unsafe { C.getenv(c"FASTC_MISCOMPILE_CASE") }\n'
	dispatch += 'if selected == unsafe { nil } { panic("missing FastC miscompile case") }\n'
	dispatch += 'match unsafe { cstring_to_vstring(selected) } {\n'
	for name, source in cases {
		probe := source.replace_once('\nfn main() {', '\nfn probe_${name}() {')
		os.write_file(os.join_path(source_dir, '${name}.v'), probe) or { panic(err) }
		dispatch += '"${name}" { probe_${name}() }\n'
	}
	dispatch += '"all_local_cases" {\n'
	for name in cases.keys() {
		dispatch += 'println("${fastc_miscompile_marker}${name}")\nprobe_${name}()\n'
	}
	dispatch += 'println("${fastc_miscompile_marker}end")\n}\n'
	dispatch += 'else { panic("unknown FastC miscompile case") }\n}\n}\n'
	os.write_file(os.join_path(source_dir, 'main.v'), dispatch) or { panic(err) }
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-keepc', '-o',
		program, source_dir], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
		'VTMP':    tmp
	})
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_miscompile_case(name string) !string {
	if os.getenv('VTEST_ONLY_FN') != '' {
		return run_fastc_miscompile_program(name)
	}
	output_path := os.join_path(fastc_miscompile_root, 'local_cases.out')
	if !os.is_file(output_path) {
		output := run_fastc_miscompile_program('all_local_cases')!
		assert output.starts_with(fastc_miscompile_marker), output
		assert output.ends_with('${fastc_miscompile_marker}end\n'), output
		os.write_file(output_path, output)!
	}
	output := os.read_file(output_path)!
	marker := '${fastc_miscompile_marker}${name}\n'
	begin := output.index(marker) or { return error('missing output for ${name}: ${output}') }
	start := begin + marker.len
	end := output.index_after(fastc_miscompile_marker, start) or {
		return error('missing end of output for ${name}: ${output}')
	}
	return output[start..end]
}

fn run_fastc_miscompile_program(name string) !string {
	result := cmdexec.run_in_merged_with_env(fastc_miscompile_program(), [], '', {
		'FASTC_MISCOMPILE_CASE': name
	})
	if result.exit_code != 0 {
		return error('${name}: ${result.output}')
	}
	return result.output
}

// An interface method in a `mut:` section may be implemented with an immutable receiver
// (hash.Hash.size() on a crypto Digest); the dispatcher found no case and returned 0.
const mut_section_interface_source = 'module main

interface Sizer {
mut:
	write(p []u8) !int
	size() int
}

struct Digest {
	n int
}

fn (mut d Digest) write(p []u8) !int {
	return p.len
}

fn (d &Digest) size() int {
	return d.n
}

fn new_digest() &Digest {
	return &Digest{
		n: 20
	}
}

fn main() {
	get := fn () Sizer {
		return new_digest()
	}
	mut sizer := get()
	assert sizer.size() == 20
	assert sizer.write([u8(1), 2])! == 2
	println("mut section interfaces work")
}
'

fn test_fastc_mut_section_interface_dispatch_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('mut_section_interface')!
	assert output.trim_space() == 'mut section interfaces work', output
}

// An interface method call that matches no implementation must stop the program,
// never return a zero value as if a method had answered.
fn test_fastc_interface_dispatch_without_a_match_panics() {
	$if !macos && !linux {
		return
	}
	_ = fastc_miscompile_program()
	tmp := os.join_path(fastc_miscompile_root, 'tmp')
	files := os.ls(tmp) or { panic(err) }
	kept := files.filter(it.starts_with('program.') && it.ends_with('.tmp.c'))
	assert kept.len == 1, 'expected one retained C file, got ${kept}'
	source := os.read_file(os.join_path(tmp, kept[0])) or { panic(err) }
	// The dispatcher returns the C spelling of `int` for the target (`i64` or `i32`).
	dispatch := source.all_after(' Sizer_size(Sizer value) {').all_before('\n}')
	assert dispatch.contains('case __v_typeid_Digest:'), dispatch
	assert dispatch.contains('builtin__panic('), dispatch
}

// A struct implementing IError, returned from a `!T` function, is that function's error
// (csv's EndOfFileError: read as a success, every reader looped until memory ran out),
// and an interface method an error gets from its embedded `Error` is dispatched to it.
const custom_error_source = 'module main

struct EofError {
	Error
}

fn (e EofError) msg() string {
	return "eof"
}

struct QuoteError {
	Error
}

struct Point {
	Error
	x int
}

fn read(n int) !int {
	if n == 1 {
		return &EofError{}
	}
	if n == 2 {
		return QuoteError{}
	}
	return n * 10
}

fn make_point() !Point {
	return Point{
		x: 3
	}
}

fn main() {
	mut seen := []string{}
	for n in [0, 1, 2, 3] {
		v := read(n) or {
			kind := if err is EofError { "eof" } else if err is QuoteError { "quote" } else { "other" }
			seen << "\${kind}:\${err.msg()}"
			continue
		}
		seen << v.str()
	}
	assert seen == ["0", "eof:eof", "quote:", "30"]
	p := make_point() or { panic(err) }
	assert p.x == 3
	println("custom errors work")
}
'

fn test_fastc_custom_error_returns_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('custom_error')!
	assert output.trim_space() == 'custom errors work', output
}

// An IError implementer can also be a successful interface payload. Check every
// required method and field so unrelated interfaces still receive an error.
const result_interface_payload_source = 'module main

struct PayloadError {
	Error
	message string
}

fn (e PayloadError) msg() string {
	return e.message
}

interface MessagePayload {
	msg() string
}

interface FieldPayload {
	message string
}

interface OtherPayload {
	code() string
}

interface WrongFieldPayload {
	message int
}

fn ierror_payload() !IError {
	return PayloadError{ message: "ierror" }
}

fn message_payload() !MessagePayload {
	return PayloadError{ message: "message" }
}

fn pointer_message_payload() !MessagePayload {
	return &PayloadError{ message: "pointer" }
}

fn field_payload() !FieldPayload {
	return PayloadError{ message: "field" }
}

fn generic_payload[T](value T) !MessagePayload {
	return value
}

fn other_payload() !OtherPayload {
	return PayloadError{ message: "failure" }
}

fn wrong_field_payload() !WrongFieldPayload {
	return PayloadError{ message: "field failure" }
}

fn main() {
	ierror_value := ierror_payload() or { panic(err) }
	assert ierror_value.msg() == "ierror"
	message_value := message_payload() or { panic(err) }
	assert message_value.msg() == "message"
	pointer_value := pointer_message_payload() or { panic(err) }
	assert pointer_value.msg() == "pointer"
	_ := field_payload() or { panic(err) }
	generic_value := generic_payload(PayloadError{ message: "generic" }) or { panic(err) }
	assert generic_value.msg() == "generic"
	mut saw_error := false
	other_payload() or {
		assert err.msg() == "failure"
		saw_error = true
	}
	assert saw_error
	mut saw_field_error := false
	wrong_field_payload() or {
		assert err.msg() == "field failure"
		saw_field_error = true
	}
	assert saw_field_error
	println("result interface payloads work")
}
'

fn test_fastc_result_interface_payload_returns_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('result_interface_payload')!
	assert output.trim_space() == 'result interface payloads work', output
}

fn test_fastc_result_pointer_payload_returns_runtime() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_result_pointer_payload_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	program := os.join_path(root, 'program')
	fixture := os.real_path(os.join_path(@DIR, '../../tests/options/result_pointer_error_payload_test.v'))
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-gc', 'none', '-nocache', '-o',
		program, fixture], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

// V groups `& << >>` with `*` and `| ^` with `+`, and binds all of them tighter than a
// comparison; C binds `+ -` tighter than shifts and `&`, and comparisons tighter than
// `& ^ |`. An integer literal is a V `int` of the platform's width, so `1 << 51` does not
// overflow. ed25519's field arithmetic (`r0.lo & mask_low_51_bits + c4 * 19`, where
// `mask_low_51_bits = u64((1 << 51) - 1)`) depends on both.
const integer_operators_source = 'module main

const mask = u64((1 << 51) - 1)
const big = 1 << 40

fn main() {
	a := u64(0xff)
	b := u64(0x0f)
	c := u64(0x100)
	assert a & b + c == 271
	assert a | b + c == 511
	assert a ^ b + c == 496
	assert a + b & c == 255
	assert a & b == u64(15)
	assert a << 2 + 1 == 1021
	assert a >> 1 + 1 == 128
	assert 1 + a << 1 == 511
	assert a & b * 2 == 30
	x := 5
	y := 3
	assert x & y + 1 == 2
	assert x | y - 1 == 6
	assert x & -y == 5
	assert mask == 2251799813685247
	assert big == 1099511627776
	n := 45
	assert 1 << n == 35184372088832
	assert 0x1e << 40 == 0x1e0000000000
	println("integer operators work")
}
'

fn test_fastc_integer_operator_grouping_and_literal_width_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('integer_operators')!
	assert output.trim_space() == 'integer operators work', output
}

// A fixed array passed to a `mut []T` parameter (`copy(mut fixed, src)`) is a view of its own
// storage, whether it is a local, a struct field, or a `mut [N]T` parameter of the caller. A copy
// of it was passed instead, and ed25519's Point.bytes() encoded every point as zeros.
const fixed_array_mut_source = 'module main

struct Holder {
mut:
	s [4]u8
}

fn fill(mut buf [4]u8, src []u8) []u8 {
	copy(mut buf, src)
	return buf[..]
}

fn main() {
	src := [u8(1), 2, 3, 4]
	mut holder := Holder{}
	assert copy(mut holder.s, src) == 4
	assert holder.s[0] == 1 && holder.s[3] == 4
	mut local := [4]u8{}
	copy(mut local, src)
	assert local[0] == 1 && local[3] == 4
	mut param := [4]u8{}
	out := fill(mut param, [u8(5), 6, 7, 8])
	assert out == [u8(5), 6, 7, 8]
	assert param[0] == 5 && param[3] == 8
	println("fixed arrays work")
}
'

fn test_fastc_fixed_array_mut_argument_is_its_storage_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('fixed_array_mut')!
	assert output.trim_space() == 'fixed arrays work', output
}

// `@[_pack: '1']` lays a struct out without padding, as net.Ip6 needs; fastc ignored it, so
// net.Addr's address sat two bytes late and `127.0.0.1:81` read back as `0.1.0.0:32512`.
// TinyCC honours only `#pragma pack`, so that is what is emitted.
const packed_struct_source = 'module main

@[_pack: \'1\']
struct Ip6 {
	port      u16
	flow_info u32
	addr      [16]u8
	scope_id  u32
}

@[packed]
struct Pair {
	a u8
	b u32
}

struct Plain {
	a u8
	b u32
}

union Data {
	Pair
	Ip6
}

struct Addr {
	f    u16
	addr Data
}

fn main() {
	assert sizeof(Ip6) == 26
	assert sizeof(Pair) == 5
	assert sizeof(Plain) == 8
	a := Addr{}
	assert u64(voidptr(&a.addr)) - u64(voidptr(&a)) == 2
	println("packed structs work")
}
'

fn test_fastc_packed_struct_layout_runtime() {
	$if !macos && !linux {
		return
	}
	output := run_fastc_miscompile_case('packed_struct')!
	assert output.trim_space() == 'packed structs work', output
}

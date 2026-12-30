import os
import v.tempname

const c_string_literal_root = os.join_path(os.vtmp_dir(), 'v_c_string_literal_${tempname.unique_token()}')

fn testsuite_begin() {
	os.mkdir(c_string_literal_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(c_string_literal_root) or {}
}

// Share the successful build across the two runtime tests.
fn c_string_literal_bin() !string {
	bin := os.join_path(c_string_literal_root, 'app' + $if windows { '.exe' } $else { '' })
	if !os.is_file(bin) {
		src := os.join_path(c_string_literal_root, 'v_c_string_literal_input.v')
		os.write_file(src, c_string_literal_source)!
		compile := os.exec([@VEXE, src, '-b', 'c', '-o', bin])
		assert compile.exit_code == 0, compile.output
		assert !compile.output.contains('C compilation failed'), compile.output
	}
	return bin
}

const c_string_literal_source = "struct C.NativePointer {
	value &u8
}

fn C.puts(&char) int
fn C.putchar(int) int
fn C.abs(int) int

fn takes_string_ptr(s &string) int {
	return s.len
}

fn takes_byte_ptr(b &u8) int {
	return int(*b)
}

fn check_contexts() {
	C.puts(c'canary')
	C.puts(c'line 1\nline 2')
	text := 'ordinary'
	text_len := takes_string_ptr(&text)
	ch := u8(65)
	ch_value := takes_byte_ptr(&ch)
	println(int_str(text_len + ch_value))
	cstring := c'local'
	local := unsafe { cstring.vstring() }
	println(local)
	native := C.NativePointer{
		value: 0
	}
	println('\${voidptr(native.value):x}')

	C.putchar(c'\\x41')
	C.putchar((c'\\x41'))
	C.putchar(c'\\101')
	C.putchar(c'\\n')
	println(int_str(C.abs(c'\\xff')))
}

fn check_nul() {
	text := 'ab\\x00cd'
	bytes := text.bytes()
	assert text.len == 5
	assert bytes.len == 5
	assert bytes[0] == `a`
	assert bytes[1] == `b`
	assert bytes[2] == u8(0)
	assert bytes[3] == `c`
	assert bytes[4] == `d`
	println('ok')
}

fn main() {
	match arguments()[1] {
		'contexts' { check_contexts() }
		'nul' { check_nul() }
		else { panic('unknown string literal case') }
	}
}
"

const invalid_address_call = "C.puts(&c'bad')"
const invalid_scalar_call = "C.putchar(c'AB')"

// Share the diagnostics unless compiler flags can suppress the second error.
fn c_string_literal_errors(call string) !string {
	flags := os.getenv('VFLAGS')
	limited := flags.contains('-message-limit') || flags.contains('-Wfatal-errors')
	log := os.join_path(c_string_literal_root, 'errors.txt')
	if !limited && os.is_file(log) {
		return os.read_file(log)
	}
	calls := if limited { call } else { '${invalid_address_call}\n\t${invalid_scalar_call}' }
	bin := os.join_path(c_string_literal_root, 'invalid')
	src := bin + '.v'
	os.write_file(src, 'fn C.puts(&char) int
fn C.putchar(int) int

fn main() {
	${calls}
}
')!
	compile := os.exec([@VEXE, src, '-b', 'c', '-o', bin])
	assert compile.exit_code != 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	if !limited {
		os.write_file(log, compile.output)!
	}
	return compile.output
}

fn test_c_string_literals_lower_in_pointer_and_scalar_contexts() {
	bin := c_string_literal_bin()!
	c_code := os.read_file(bin + '.c') or { panic(err) }
	assert c_code.contains('puts("canary");'), c_code
	assert c_code.contains('puts("line 1\\nline 2");'), c_code
	assert !c_code.contains('puts(&"canary");'), c_code
	assert c_code.contains('takes_string_ptr(&text)'), c_code
	assert c_code.contains('takes_byte_ptr(&ch)'), c_code
	assert c_code.contains('u8* cstring = "local";'), c_code
	assert c_code.contains('putchar(*"\\x41")'), c_code
	assert c_code.contains('putchar((*"\\x41"))'), c_code
	assert c_code.contains('putchar(*"\\101")'), c_code
	assert c_code.contains('((u8)*"\\xff")'), c_code
	assert !c_code.contains('abs(*"\\xff")'), c_code
	assert !c_code.contains('putchar("\\x41")'), c_code
	run := os.exec([bin, 'contexts'])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'canary\nline 1\nline 2\n73\nlocal\n0\nAAA\n255', run.output

	errors := c_string_literal_errors(invalid_address_call)!
	assert errors.contains("cannot take the address of 'bad'"), errors
}

fn test_embedded_nul_string_literal_codegen_escapes_c_source() {
	bin := c_string_literal_bin()!
	c_code := os.read_file(bin + '.c') or { panic(err) }
	assert c_code.contains('ab\\000cd'), c_code
	run := os.exec([bin, 'nul'])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'
}

fn test_multi_byte_c_literal_is_rejected_in_scalar_context() {
	errors := c_string_literal_errors(invalid_scalar_call)!
	assert errors.contains('cannot use `&u8` as `int` in argument 1 to `C.putchar`'), errors
}

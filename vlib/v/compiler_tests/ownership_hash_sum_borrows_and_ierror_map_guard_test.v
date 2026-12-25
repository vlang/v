import os

const ownership_modes = [['-no-parallel'], []string{}]

fn run_ownership_modes(source string, flags []string) []os.Result {
	mut jobs := []thread os.Result{}
	for i, mode in ownership_modes {
		output := os.join_path(os.dir(source), 'program_${i}')
		jobs << spawn os.exec([@VEXE, '-nocache', ...flags, ...mode, '-o', output, 'run', source])
	}
	return jobs.wait()
}

fn test_ownership_hash_sums_preserve_input() {
	root := os.join_path(os.vtmp_dir(), 'ownership_hash_sum_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import crypto.blake2b
import crypto.blake2s
import crypto.blake3
import crypto.md5
import crypto.sha1
import crypto.sha256
import crypto.sha3
import crypto.sha512
import hash
import hash.adler32
import hash.crc32
import hash.crc64
import hash.fnv
import hash.fnv1a

fn main() {
	data := [u8(97), 98, 99]
	assert md5.sum(data).hex() == "900150983cd24fb0d6963f7d28e17f72"
	assert sha1.sum(data).hex() == "a9993e364706816aba3e25717850c26c9cd0d89d"
	assert sha256.sum(data).hex() == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
	assert sha256.sum256(data) == sha256.sum(data)
	assert sha256.sum224(data).len == 28
	assert sha512.sum384(data).len == 48
	assert sha512.sum512(data).len == 64
	assert sha512.sum512_224(data).len == 28
	assert sha512.sum512_256(data).len == 32
	assert sha3.sum224(data).len == 28
	assert sha3.sum256(data).len == 32
	assert sha3.sum384(data).len == 48
	assert sha3.sum512(data).len == 64
	assert blake2b.sum160(data).len == 20
	assert blake2b.sum256(data).len == 32
	assert blake2b.sum384(data).len == 48
	assert blake2b.sum512(data).len == 64
	assert blake2s.sum128(data).len == 16
	assert blake2s.sum160(data).len == 20
	assert blake2s.sum224(data).len == 28
	assert blake2s.sum256(data).len == 32
	assert blake3.sum256(data).len == 32
	key := []u8{len: 32}
	assert blake3.sum_keyed256(data, key).len == 32
	assert blake3.sum_derive_key256(data, key).len == 32
	assert key.len == 32
	assert hash.sum64(data, 0) == hash.sum64([u8(97), 98, 99], 0)
	assert adler32.sum(data) == 0x024d0127
	assert adler32.checksum(data) == adler32.sum(data)
	assert crc32.sum(data) == 0x352441c2
	assert crc32.sum_crc32c(data) == crc32.sum_with_poly(crc32.crc32c, data)
	assert crc32.sum_crc32k(data) == crc32.sum_with_poly(crc32.crc32k, data)
	assert crc32.sum_crc32q(data) == crc32.sum_with_poly(crc32.crc32q, data)
	assert crc64.sum(data) == crc64.sum_with_poly(crc64.ecma, data)
	assert fnv.sum32a(data) == fnv1a.sum32(data)
	assert fnv.sum64a(data) == fnv1a.sum64(data)
	assert fnv.sum32(data) == fnv.sum32([u8(97), 98, 99])
	assert fnv.sum64(data) == fnv.sum64([u8(97), 98, 99])
	assert fnv1a.sum32(data) == fnv1a.sum32([u8(97), 98, 99])
	assert fnv1a.sum64(data) == fnv1a.sum64([u8(97), 98, 99])
	assert data == [u8(97), 98, 99]
}
')!
	for i, out in run_ownership_modes(source, ['-ownership', '-gc', 'none']) {
		mode := ownership_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}

fn test_ownership_user_hash_sum_still_consumes_input() {
	root := os.join_path(os.vtmp_dir(), 'ownership_user_hash_sum_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'md5'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'md5', 'md5.v'), 'module md5
pub fn sum(data []u8) int { return data.len }
')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import md5

fn main() {
	data := [u8(1), 2, 3]
	_ := md5.sum(data)
	assert data.len == 3
}
')!
	out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', '-check', source])
	assert out.exit_code != 0, out.output
	assert out.output.contains('use of moved value: `data`'), out.output
}

// Regression tests for https://github.com/vlang/v/issues/30621 : `-autofree` and `-ownership`
// rejected returning module-level `IError` constants, and binding a map slot through a
// borrowed `&map` (`mut t := &table; if val := t[k]`), which `net` and `toml` both do.
fn ownership_ierror_const_source(name string, code string) !string {
	root := os.join_path(os.vtmp_dir(), 'ownership_ierror_const_${name}_${os.getpid()}')
	os.mkdir_all(root)!
	source := os.join_path(root, 'main.v')
	os.write_file(source, code)!
	return source
}

fn ownership_ierror_const_cleanup(source string) {
	os.rmdir_all(os.dir(source)) or {}
}

fn ownership_ierror_const_compile(flags string, source string) os.Result {
	return os.exec([@VEXE, '-nocache', ...flags.split(' '), source])
}

const ownership_ierror_const_return_fixture = 'import net

const err_busy = error_with_code("busy", 7)
const err_alias = err_busy

struct Holder {
	err IError
}

fn direct() ! {
	return err_busy
}

fn aliased() !int {
	return err_alias
}

fn cross_module() !string {
	return net.err_timed_out
}

fn branch(fail_busy bool) !int {
	return if fail_busy { err_busy } else { error("other") }
}

fn matched(n int) !int {
	return match n {
		0 { err_busy }
		else { net.err_port_out_of_range }
	}
}

fn main() {
	for _ in 0 .. 3 {
		direct() or { println(err.msg()) }
		aliased() or { println(err.code()) }
		cross_module() or { println(err.msg()) }
		branch(true) or { println(err.msg()) }
		branch(false) or { println(err.msg()) }
		matched(0) or { println(err.msg()) }
		matched(1) or { println(err.msg()) }
		_, _ := net.split_address("127.0.0.1:80") or { return }
		local := err_busy
		holder := Holder{
			err: err_busy
		}
		mut errs := []IError{}
		errs << err_busy
		println("\${local.msg()} \${holder.err.msg()} \${errs[0].code()}")
	}
	println("\${err_busy.msg()} \${err_busy.code()} \${net.err_timed_out.msg()}")
}
'

const ownership_ierror_const_return_output = 'busy\n7\nnet: op timed out\nbusy\nother\nbusy\nnet: port out of range\nbusy busy 7\n'.repeat(3) +
	'busy 7 net: op timed out'

fn test_returned_error_constants_give_the_caller_its_own_copy() {
	source := ownership_ierror_const_source('returns', ownership_ierror_const_return_fixture) or {
		panic(err)
	}
	defer {
		ownership_ierror_const_cleanup(source)
	}
	out := ownership_ierror_const_compile('-ownership -d ownership -cc clang run', source)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == ownership_ierror_const_return_output, out.output
}

fn test_issue_programs_pass_autofree_check() {
	source := ownership_ierror_const_source('issue_programs', 'import net
import net.mbedtls
import toml

fn check_net() {
	mut conn := net.dial_tcp("127.0.0.1:9") or { return }
	mut buf := []u8{len: 16}
	_ := conn.read(mut buf) or { return }
}

fn check_mbedtls() {
	mut listener := mbedtls.new_ssl_listener("127.0.0.1:0", mbedtls.SSLConnectConfig{}, mbedtls.SSLListenerOptions{}) or {
		return
	}
	mut conn := listener.accept() or { return }
	conn.close() or {}
}

fn check_toml() {
	_ := toml.parse_text("[a.b]\\nc = 1\\n") or { return }
}

fn main() {
	check_net()
	check_mbedtls()
	check_toml()
}
') or {
		panic(err)
	}
	defer {
		ownership_ierror_const_cleanup(source)
	}
	out := ownership_ierror_const_compile('-autofree -check', source)
	assert out.exit_code == 0, out.output
}

fn test_autofree_error_constants_and_map_guard_preserve_owners() {
	code := ownership_ierror_const_return_fixture.replace('fn main()', 'fn check_error_constants()') + '
type Value = map[string]Value | string | int

fn is_all_tables(table map[string]Value, keys []string) bool {
	unsafe {
		mut t := &table
		for key in keys {
			if val := t[key] {
				if val is map[string]Value {
					t = &val
				} else {
					return false
				}
			} else {
				return false
			}
		}
	}
	return true
}

fn check_map_guard() {
	mut inner := map[string]Value{}
	inner["c"] = Value("x".repeat(3))
	mut root := map[string]Value{}
	root["a"] = Value(inner)
	for _ in 0 .. 2 {
		println(is_all_tables(root, ["a"]))
		println(is_all_tables(root, ["a", "c"]))
		println(is_all_tables(root, ["b"]))
	}
	println(root)
}

fn main() {
	check_error_constants()
	check_map_guard()
}
'
	source := ownership_ierror_const_source('autofree_error_and_map', code) or {
		panic(err)
	}
	defer {
		ownership_ierror_const_cleanup(source)
	}
	once := 'true\nfalse\nfalse'
	expected := [ownership_ierror_const_return_output, once, once, "{'a': Value({'c': Value('xxx')})}"].join('\n')
	for i, out in run_ownership_modes(source, ['-autofree', '-cc', 'clang']) {
		mode := ownership_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == expected, '${mode}: ${out.output}'
	}
}

fn test_borrowed_error_copy_and_map_move_are_rejected() {
	source := ownership_ierror_const_source('borrowed_rejections', 'struct DetailError {
	Error
	detail string
	tags   map[string]string
}

fn (e DetailError) msg() string {
	return e.detail
}

fn new_detail_error() IError {
	return DetailError{
		detail: "detail".repeat(2)
	}
}

const err_detail = new_detail_error()
const err_busy = error_with_code("busy", 7)

fn detailed() ! {
	return err_detail
}

fn busy() ! {
	return err_busy
}

fn main() {
	detailed() or { println(err.msg()) }
	busy() or { println(err.msg()) }
	borrowed_map_guard()
}
') or {
		panic(err)
	}
	defer {
		ownership_ierror_const_cleanup(source)
	}
	root := os.dir(source)
	os.write_file(os.join_path(root, 'map_guard.v'), 'struct Entry {
	name string
}

fn borrowed_map_guard() {
	mut m := map[string]Entry{}
	m["a"] = Entry{"x".repeat(3)}
	mut t := &m
	unsafe {
		if val := t["a"] {
			println(val.name)
		}
	}
	println(m.len)
}
')!
	for flags in ['-autofree -check', '-ownership -d ownership -check'] {
		out := ownership_ierror_const_compile(flags, root)
		assert out.exit_code != 0, '${flags}: ${out.output}'
		// A map field cannot be copied field by field.
		assert out.output.contains('main.v:21:9: error: cannot copy borrowed `IError` value: `DetailError` requires ownership destruction but has no compatible `clone()` method'), '${flags}: ${out.output}'
		// `err_busy` comes from builtin `error_with_code()` and always holds a MessageError.
		assert !out.output.contains('main.v:25:'), '${flags}: ${out.output}'
		// Under -autofree an if guard borrows its source instead of moving it.
		has_move_error := out.output.contains('map_guard.v:10:20: error: cannot move `t[a]` because it borrows `m[a]`; attempted move to `val`')
		assert has_move_error == flags.starts_with('-ownership'), '${flags}: ${out.output}'
	}
}

// A borrowed copy of an error constant is never copied field by field. A union in an error
// payload needs no destruction (#33054), so such an error is copied field by field.
fn test_error_field_clone_rejects_constants_and_copies_unions() {
	source := ownership_ierror_const_source('field_clone_rejections', 'struct ListError {
	Error
	items []string
}

fn (e ListError) msg() string {
	return e.items.join(",")
}

fn new_list_error() IError {
	return ListError{
		items: ["a".repeat(2)]
	}
}

const err_list = new_list_error()

fn listed() ! {
	return err_list
}

union Payload {
	text string
	num  i64
}

struct Wrapped {
	payload Payload
}

struct UnionError {
	Error
	name  string
	inner Wrapped
}

fn main() {
	listed() or { println(err.msg()) }
	mut errors := []IError{}
	errors << UnionError{
		name: "x".repeat(2)
	}
	saved := errors.clone()
	println(saved.len)
}
') or {
		panic(err)
	}
	defer {
		ownership_ierror_const_cleanup(source)
	}
	for flags in ['-autofree -check', '-ownership -d ownership -check'] {
		out := ownership_ierror_const_compile(flags, source)
		assert out.exit_code != 0, '${flags}: ${out.output}'
		assert out.output.contains('main.v:19:9: error: cannot copy borrowed `IError` value: `ListError` requires ownership destruction but has no compatible `clone()` method'), '${flags}: ${out.output}'
		assert !out.output.contains('main.v:43:'), '${flags}: ${out.output}'
	}
}

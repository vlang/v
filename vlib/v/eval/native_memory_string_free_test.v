module eval

import os
import v.parser

fn test_eval_string_free_matches_checked_native_execution() {
	dir := os.join_path(os.vtmp_dir(), 'eval_string_free_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.write_file(source, '
struct Holder { text string }
fn main() {
	unsafe {
		literal := "literal"
		literal_pointer := literal.str
		literal.free()
		assert literal == "literal"
		assert literal.is_lit == 1
		assert literal.str == literal_pointer
		owned := "owned".clone()
		owned_pointer := &owned
		owned_pointer.free()
		assert owned.len == 0
		assert isnil(owned.str)
		assert owned.is_lit == -98761234
		owned.free()
		assert owned.is_lit == -98761234
		data := &u8(malloc(4))
		vmemcpy(data, "raw".str, 4)
		borrowed := tos(data, 3)
		assert borrowed.str == data
		borrowed.free()
		assert borrowed.len == 0
		assert isnil(borrowed.str)
		assert borrowed.is_lit == -98761234
		holder := Holder{text: "field".clone()}
		holder.text.free()
		assert holder.text.len == 0
		assert isnil(holder.text.str)
		values := ["element".clone()]
		values[0].free()
		assert values[0].len == 0
		assert isnil(values[0].str)
		empty := string{str: nil, len: 0}
		empty.free()
		assert empty.is_lit == 0
		assert isnil(empty.str)
	}
	println("strings freed")
}
') or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-no-prealloc', '-cc', @CCOMPILER, '-gc', 'none',
		'run', source])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	// The real &string receiver declaration must use the runtime handler before its body.
	p.parse_file(os.join_path(os.dir(@VEXE), 'vlib', 'builtin', 'string.v'))
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
	assert e.stdout() == 'double string.free() detected\nstrings freed\n'
}

fn test_eval_string_free_releases_escaped_simulated_storage() {
	for source in [
		'fn main() { unsafe { text := "copy".clone(); pointer := text.str; text.free(); println(pointer[0]) } }',
		'fn main() { unsafe { pointer := &u8(malloc(2)); pointer[0] = `a`; pointer[1] = 0; text := tos(pointer, 1); text.free(); println(pointer[0]) } }',
	] {
		mut e := create()
		e.run_text(source) or {
			assert err.msg().contains('access to freed memory'), err.msg()
			continue
		}
		assert false, 'string.free left an escaped pointer usable'
	}
}

fn test_eval_string_free_respects_prealloc() {
	mut e := create()
	e.prefs.user_defines << 'prealloc'
	e.run_text('
fn main() {
	value := "owned".clone()
	pointer := value.str
	unsafe { value.free() }
	assert value == "owned"
	assert value.is_lit == 0
	assert value.str == pointer
}
') or { panic(err) }
}

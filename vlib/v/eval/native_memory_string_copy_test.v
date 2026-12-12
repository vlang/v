module eval

import os

fn test_eval_string_length_and_copy_do_not_retain_temporary_borrowed_views() {
	// `C.strdup` memory belongs to the C allocator and must be released with `C.free`:
	// V's `free` calls `_aligned_free` on Windows, which crashes on a plain C allocation.
	source := '
fn main() {
	unsafe {
		data := &u8(malloc(256))
		for _ in 0 .. 64 {
			vmemcpy(data, "entry".str, 6)
			assert C.strlen(data) == 5
			cloned_text := tos_clone(data)
			other := cstring_to_vstring(data)
			duplicate := &u8(C.strdup(data))
			assert C.strlen(duplicate) == 5
			data[0] = `x`
			assert cloned_text == "entry"
			assert other == "entry"
			assert duplicate[0] == `e`
			C.free(duplicate)
		}
		free(data)
	}
	println("string copies passed")
}
'
	dir := os.join_path(os.vtmp_dir(), 'eval_string_copy_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	file := os.join_path(dir, 'main.v')
	os.write_file(file, source) or { panic(err) }
	compiled := os.exec([@VEXE, '-silent', '-no-parallel', '-no-prealloc', '-cc', @CCOMPILER, '-gc',
		'none', 'run', file])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	e.run_text(source) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
	assert e.stdout() == 'string copies passed\n'
	assert e.memory.managed_strings.len == 0
	for allocation in e.memory.allocations {
		assert allocation.string_views.len == 0, 'a length/copy operation retained a borrowed view'
	}
}

fn test_eval_borrowed_strings_still_follow_source_buffer_writes() {
	mut e := create()
	e.run_text('
fn main() {
	unsafe {
		data := &u8(malloc(4))
		vmemcpy(data, "abc".str, 4)
		borrowed := tos(data, 3)
		method_view := data.vstring_with_len(3)
		cloned_text := tos_clone(data)
		data[1] = `z`
		assert borrowed == "azc"
		assert method_view == "azc"
		assert cloned_text == "abc"
		free(data)
	}
}
') or { panic(err) }
	mut borrowed_views := 0
	for allocation in e.memory.allocations { borrowed_views += allocation.string_views.len }
	assert borrowed_views == 2
}

fn test_eval_string_length_and_copy_preserve_pointer_errors() {
	for call in ['C.strlen(data)', 'tos_clone(data)', 'cstring_to_vstring(data)'] {
		for source, message in {
			'fn main() { unsafe { data := &u8(malloc(2)); data[0] = 1; data[1] = 2; ${call} } }': 'out of bounds'
			'fn main() { unsafe { data := &u8(malloc(2)); free(data); ${call} } }':               'access to freed memory'
			'fn main() { unsafe { data := &u8(nil); ${call} } }':                                 'nil string pointer'
		} {
			mut e := create()
			e.run_text(source) or {
				assert err.msg().contains(message), err.msg()
				continue
			}
			assert false, 'string length/copy ignored invalid pointer storage'
		}
	}
}

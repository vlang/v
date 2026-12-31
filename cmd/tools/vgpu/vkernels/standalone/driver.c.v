// Compiled by the same GPU pipeline as user programs. The native library
// supplies process, file, Metal and linker operations. All sizes are bytes.
module main

import builtinfiles
import diagnostics

fn C.vg_argc() int
fn C.vg_arg_is(index int, value &char) int
fn C.vg_message(message &char)
fn C.vg_load_arg(index int) int
fn C.vg_load_file(path &char) int
fn C.vg_append_file(path &u8, tag int) int
fn C.vg_load_embed(start int, length int, owner int) int
fn C.vg_embed_size() int
fn C.vg_source_size() int
fn C.vg_buffer(slot int, size int)
fn C.vg_state(index int, value int)
fn C.vg_pass(index int, name &char, workers int)
fn C.vg_execute(rebuild int) int
fn C.vg_result(index int) int
fn C.vg_load_module(start int, length int, module_id int) int
fn C.vg_finish(index int, rebuild int) int
fn C.exit(code int)

fn compile_program(files int, rebuild int) int {
	n := C.vg_source_size()
	capacity := if n / 8 < 65536 { n / 8 + 1 } else { 65536 }
	embedded := C.vg_embed_size()
	requested := n * 48 + 512 + embedded
	object_bytes := if requested < 268435456 { requested } else { 268435456 }
	C.vg_buffer(0, n)
	C.vg_buffer(1, (files * 2 + 1) * 4 + embedded)
	C.vg_buffer(2, 32)
	C.vg_buffer(3, n * 12)
	C.vg_buffer(4, capacity * 64)
	C.vg_buffer(5, n * 32)
	C.vg_buffer(6, object_bytes)
	C.vg_state(4, files)
	C.vg_state(5, capacity)
	C.vg_state(6, object_bytes)
	C.vg_pass(0, c'lex_files', files)
	C.vg_pass(1, c'index_functions', 1)
	C.vg_pass(2, c'compile_functions', capacity)
	C.vg_pass(3, c'layout_object', 1)
	C.vg_pass(4, c'write_object', capacity)
	if C.vg_execute(rebuild) == 0 { return 1 }
	err := C.vg_result(0)
	if err == 16 || err == 24 { return err }
	if err != 0 {
		diagnostics.diagnose(err, C.vg_result(1))
		return 1
	}
	if C.vg_result(2) <= 0 { return 1 }
	if C.vg_result(2) > object_bytes { return 1 }
	return 0
}

fn run(input int, output int) int {
	rebuild := C.vg_arg_is(input, c'self')
	mut files := 0
	if rebuild == 1 {
		files = C.vg_load_file(c'cmd/tools/vgpu/vkernels/standalone/driver.c.v')
	} else {
		files = C.vg_load_arg(input)
	}
	if files <= 0 { return 1 }
	for files > 0 {
		status := compile_program(files, rebuild)
		if status == 0 { return C.vg_finish(output, rebuild) }
		if status == 24 {
			code := C.vg_load_embed(C.vg_result(1), C.vg_result(2), C.vg_result(3))
			if code != 0 {
				diagnostics.diagnose(code, C.vg_result(1))
				return 1
			}
			continue
		}
		if status != 16 { return 1 }
		pos := C.vg_result(1)
		mod_id := C.vg_result(3)
		if mod_id == builtinfiles.scope {
			mask := C.vg_result(2)
			mut group := 1
			for group <= builtinfiles.last_group {
				if (mask & group) != 0 {
					path := builtinfiles.path(group)
					// The runtime copies the NUL-terminated file path during this call.
					unsafe { files = C.vg_append_file(path.str, mod_id + group) }
					if files <= 0 { return 1 }
				}
				group = group * 2
			}
			continue
		}
		files = C.vg_load_module(pos, C.vg_result(2), mod_id)
		if files == 0 { diagnostics.diagnose(16, pos) }
	}
	return 1
}

fn main() {
	if C.vg_argc() == 2 && C.vg_arg_is(1, c'self') == 1 {
		C.exit(run(1, 0))
	}
	if C.vg_argc() == 4 {
		if C.vg_arg_is(1, c'-o') == 1 { C.exit(run(3, 2)) }
		if C.vg_arg_is(2, c'-o') == 1 { C.exit(run(1, 3)) }
	}
	C.vg_message(c'usage: v_gpu -o <output> <file.v|directory|self> or v_gpu self')
	C.exit(2)
}

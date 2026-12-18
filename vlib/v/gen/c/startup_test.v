module c

import os
import strings
import v.cmdexec
import v.pref

const startup_test_vexe = @VEXE

// generate_c compiles `source` with the given arguments and returns the
// generated C, so the entry-point matrix is checked on real output.
fn generate_c(target_args []string, source string) string {
	dir := os.join_path(os.vtmp_dir(), 'v_startup_test_${os.getpid()}_${target_args.join('_')}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	file := os.join_path(dir, 'main.v')
	os.write_file(file, source) or { panic(err) }
	out := os.join_path(dir, 'main.c')
	mut args := target_args.clone()
	args << ['-o', out, file]
	res := cmdexec.run(startup_test_vexe, args)
	assert res.exit_code == 0, res.output
	return os.read_file(out) or { panic(err) }
}

fn test_generated_startup_matrix() {
	source := "fn main() {\n\tprintln('hi')\n}\n"
	// A freestanding executable gets exactly one process entry, per target.
	for arch in ['amd64', 'arm64'] {
		code := generate_c(['-os', 'linux', '-arch', arch, '-freestanding'], source)
		assert code.count('_start:') == 1, code
	}
	// The linux i386 bare runtime lacks TLS, threads and atomics, so the
	// driver refuses an explicit -freestanding there.
	i386 := cmdexec.run(startup_test_vexe, ['-os', 'linux', '-arch', 'i386', '-freestanding', '-o',
		os.join_path(os.vtmp_dir(), 'v_startup_test_i386_${os.getpid()}.c'), '-e', source])
	assert i386.exit_code != 0
	assert i386.output.contains('-freestanding is not supported for a linux i386 target'), i386.output
	for target_os in ['android', 'termux', 'vinix'] {
		code := generate_c(['-os', target_os, '-arch', 'amd64', '-freestanding'], source)
		assert code.count('_start:') == 1, target_os
		assert code.contains(startup_linux_amd64()), target_os
	}
	// Hosted builds keep the CRT entry.
	assert generate_c([], source).count('_start:') == 0
	// So do library, object and explicitly disabled startup builds.
	assert generate_c(['-shared'], source).count('_start:') == 0
	assert generate_c(['-os', 'linux', '-arch', 'amd64', '-freestanding', '-d', 'v_bare_no_startup'], source).count('_start:') == 0
	// Portable C keeps every target row under its own guard. The Windows row
	// is a C function, not an asm `_start` block, so it is counted separately.
	cross := generate_c(['-cross', '-os', 'linux', '-arch', 'amd64', '-freestanding'], source)
	start_rows := startup_templates().filter(it.c_text.contains('globl _start')).len
	assert cross.count('globl _start') == start_rows, cross
	assert cross.count('void v_windows_entry(void)') == 3, cross
	// A native Windows freestanding build gets exactly one PE entry.
	windows := generate_c(['-os', 'windows', '-arch', 'amd64', '-freestanding'], source)
	assert windows.count('void v_windows_entry(void)') == 1, windows
	assert windows.contains('v_bare_windows_args'), windows
}

fn test_standalone_vlibc_shim_owns_startup_without_main() {
	for arch in ['amd64', 'arm64'] {
		args := ['-os', 'linux', '-arch', arch, '-freestanding', '-gc', 'none', '-d', 'no_main']
		assert generate_c(args, 'module main\n').count('_start:') == 0
		shim := generate_c([...args, '-d', 'vlibc_shim_object'], 'module main\n')
		assert shim.count('_start:') == 1
		assert !shim.contains('int main(')
	}
}

fn test_custom_bare_startup_owns_the_entry() {
	mut g := FlatGen{
		sb:              strings.new_builder(1024)
		compile_defines: ['freestanding', 'v_bare_custom_startup']
		target:          pref.target_from('linux', 'amd64') or { panic(err) }
	}
	g.gen_startup_entry()
	assert g.sb.str() == ''
}

fn test_cross_output_guards_every_entry() {
	mut g := FlatGen{
		sb:              strings.new_builder(4096)
		compile_defines: ['freestanding']
		output_cross_c:  true
		target:          pref.target_from('linux', 'amd64') or { panic(err) }
	}
	g.gen_startup_entry()
	code := g.sb.str()
	start_rows := startup_templates().filter(it.c_text.contains('globl _start')).len
	assert code.count('globl _start') == start_rows, code
	assert code.count('void v_windows_entry(void)') == 3, code
	assert code.contains('#if defined(__linux__) && defined(__x86_64__)'), code
	assert code.contains('#if defined(__APPLE__) && defined(__x86_64__)'), code
	assert code.contains('#if defined(_WIN32) && defined(__x86_64__)'), code
}

fn test_cross_asm_in_an_implicit_architecture_branch_keeps_its_guard() {
	source := r'$if amd64 || arm64 {
		fn main() {
			$if amd64 {
				asm amd64 { nop }
			} $else {
				asm arm64 { mov x0, x1 }
			}
		}
	}'
	code := generate_c(['-cross', '-os', 'linux', '-arch', 'amd64'], source)
	assert code.contains('mov x0, x1')
	assert code.all_before('mov x0, x1').all_after_last('#if ').starts_with('defined(__V_arm64)')
}

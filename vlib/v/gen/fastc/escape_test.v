module fastc

import os
import v.cmdexec
import v.pref

fn test_fastc_escape_key_and_ansi_strings_keep_escape_bytes() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_escape_bytes_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main
fn C._vinit(argc int, argv voidptr)
const keys = [`\0`, `\e`, `\n`, `\\`, `é`]
fn main() {
	$if vinix { C._vinit(0, unsafe { nil }) }
	assert keys[0] == 0 && keys[1] == 27 && keys[2] == 10
	assert keys[3] == 92 && keys[4] == 233
	text := "\e7A"
	assert text.len == 3 && text[0] == 27 && text[1] == `7` && text[2] == `A`
	c_text := c"\e7A"
	assert unsafe { c_text[0] } == 27
	assert unsafe { c_text[1] } == `7`
	raw := r"\e7A"
	assert raw.len == 4 && raw[0] == `\\` && raw[1] == `e`
}
') or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	prefs.exclude = [os.join_path(@VEXEROOT, 'vlib/builtin/backtraces_nix.c.v')]
	for target_libc in [false, true] {
		prefs.target_libc_headers = target_libc
		prefs.target = if target_libc {
			pref.target_from('vinix', pref.host_arch()) or { panic(err) }
		} else {
			pref.host_target()
		}
		c_source := generate_files([root], prefs) or { panic(err) }
		c_file := os.join_path(root, 'main.c')
		program := os.join_path(root, 'program')
		os.write_file(c_file, c_source) or { panic(err) }
		build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-o', program, c_file])
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
	}
}

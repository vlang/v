module driver

import os
import v.cmdexec
import v.pref

// The clang tests of the long-path manifest about link order and retries, apart from the others
// so that each file runs within `v test`'s time limit. A test file is compiled without the
// other test files, so the helpers below repeat those of `long_path_manifest_windows_test.c.v`
// and `long_path_manifest_clang_windows_test.c.v`.

fn manifest_test_root(name string) !string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	return root
}

// embeds_long_path_manifest reports whether `exe` carries V's manifest as a resource. The
// resource data is stored verbatim, so its exact text appears in the file.
fn embeds_long_path_manifest(exe string) !bool {
	return windows_executable_has_manifest(exe)!
		&& os.read_bytes(exe)!.bytestr().contains(windows_long_path_manifest)
}

// clang_is_mingw reports whether `clang` on PATH is a clang that V builds Windows programs
// with (a MinGW target); a clang that targets MSVC is refused by V and is not tested here.
fn clang_is_mingw() bool {
	os.find_abs_path_of_executable('clang') or { return false }
	res := cmdexec.run('clang', ['-dumpmachine'])
	// llvm-mingw prints `x86_64-w64-windows-gnu`; other MinGW builds of clang say `mingw32`.
	return res.exit_code == 0
		&& (res.output.contains('mingw') || res.output.contains('windows-gnu'))
}

// clang_link_lines returns the link commands that `-showcc` printed for a clang build: those
// that write the executable, not the objects of the parallel units.
fn clang_link_lines(output string) []string {
	return output.split_into_lines().filter(it.trim_space().starts_with('> ')
		&& it.contains('clang') && it.contains(' -o out.exe'))
}

// last_object returns the last argument of a printed command that names an object or a
// compiled resource file.
fn last_object(line string) string {
	mut last := ''
	for arg in line.split(' ') {
		if arg.ends_with('.o') || arg.ends_with('.obj') || arg.ends_with('.res') {
			last = arg
		}
	}
	return last
}

// test_clang_build_with_its_own_manifest_keeps_it: a program that links a manifest of its own
// (here a neutral-language one, the case where the linker keeps the first it sees) gets that
// manifest, as before V embedded one: V's object comes after the program's inputs. The program's
// manifest makes the executable carry one, so no sidecar is written either.
fn test_clang_build_with_its_own_manifest_keeps_it() ! {
	if !clang_is_mingw() {
		eprintln('skipped: no MinGW clang')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_clang_user_manifest')!
	defer {
		os.rmdir_all(root) or {}
	}
	user_manifest := '<?xml version="1.0"?><assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0"><!-- clang user manifest object --></assembly>'
	res_obj := os.join_path(root, 'user_manifest.o')
	os.write_file_array(res_obj, windows_resource_object([
		WindowsResource{
			typ:  windows_rt_manifest
			id:   windows_manifest_resource_id
			data: user_manifest.bytes()
		},
	], 'amd64')!)!
	hello := 'fn main() {\n\tprintln("Hello, World!")\n}\n'
	by_flag := os.join_path(root, 'by_flag.v')
	os.write_file(by_flag, '#flag ${res_obj.replace('\\', '/')}\n${hello}')!
	plain := os.join_path(root, 'plain.v')
	os.write_file(plain, hello)!
	for name, args in {
		'flag':    [by_flag]
		'ldflags': ['-ldflags', res_obj, plain]
	} {
		exe := os.join_path(root, 'clang_user_manifest_${name}.exe')
		res := cmdexec.run(@VEXE, ['-showcc', '-cc', 'clang', '-o', exe, ...args])
		assert res.exit_code == 0, '${name}: ${res.output}'
		contents := os.read_bytes(exe)!.bytestr()
		assert contents.contains(user_manifest), name
		assert !contents.contains(windows_long_path_manifest), name
		assert !os.exists('${exe}.manifest'), name
		links := clang_link_lines(res.output)
		assert links.len == 1, '${name}: ${res.output}'
		assert last_object(links[0]).ends_with('windows_manifest.o'), '${name}: ${links[0]}'
	}
}

// test_clang_build_with_another_arch_embeds_for_the_clang_machine: V passes clang no target for
// `-arch`, so clang builds for its own machine; V's object is built for that machine too, and
// the first link already succeeds.
fn test_clang_build_with_another_arch_embeds_for_the_clang_machine() ! {
	if !clang_is_mingw() {
		eprintln('skipped: no MinGW clang')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_clang_arch')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	for arch in ['x86', 'arm64'] {
		exe := os.join_path(root, 'hello_clang_${arch}.exe')
		res := cmdexec.run(@VEXE, ['-showcc', '-cc', 'clang', '-arch', arch, '-o', exe, src])
		assert res.exit_code == 0, res.output
		assert clang_link_lines(res.output).len == 1, '${arch}: ${res.output}'
		assert embeds_long_path_manifest(exe)!, arch
		assert !os.exists('${exe}.manifest'), arch
		assert cmdexec.run(exe, []).output.contains('Hello, World!'), arch
	}
}

// test_parallel_clang_link_puts_the_manifest_last_and_retries: the link of `-parallel-cc`
// (which Windows programs reach only when their C splits safely, so it is called here directly,
// as in c_link_input_flags_test.v) puts V's manifest object after the program's own inputs, and runs
// once more without it when the link fails with it.
fn test_parallel_clang_link_puts_the_manifest_last_and_retries() ! {
	if !clang_is_mingw() {
		eprintln('skipped: no MinGW clang')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_parallel_clang')!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path_single(root, 'main.c')
	os.write_file(source, '#include <stdio.h>\nint value(void);\nint twice(int value);\n/* V3CACHE_BODY_BEGIN */\n/* V3PARALLEL_CC_UNIT */\nint value(void) { return 21; }\n/* V3PARALLEL_CC_UNIT */\nint twice(int value) { return value * 2; }\nint main(void) { printf("%d\\n", twice(value())); return 0; }\n/* V3CACHE_BODY_END */\n')!
	user_manifest := '<?xml version="1.0"?><assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0"><!-- parallel user manifest --></assembly>'
	user_obj := os.join_path(root, 'user_manifest.o')
	os.write_file_array(user_obj, windows_resource_object([
		WindowsResource{
			typ:  windows_rt_manifest
			id:   windows_manifest_resource_id
			data: user_manifest.bytes()
		},
	], 'amd64')!)!
	for name, case in {
		'alone':         ['amd64', '']
		'user_first':    ['amd64', user_obj]
		'wrong_machine': ['arm64', '']
	} {
		build_dir := os.join_path(root, 'build_${name}')
		os.mkdir_all(build_dir)!
		manifest := prepare_windows_resources('', true, build_dir, case[0], false, true)!
		mut after := []string{}
		if case[1] != '' {
			after << case[1]
		}
		plan := V3CCompilerFlagPlan{
			before_inputs: ['-std=gnu11']
			after_inputs:  after
		}
		output := os.join_path(root, '${name}.exe')
		mut stats := CObjectCacheStats{}
		build := compile_v3_parallel_c(source, 'clang', &plan, &plan, []string{}, []string{},
			'', manifest, false, build_dir, output, false, false, 2, 2, false, false, pref.host_target(),
			@VEXEROOT, mut stats)
		assert build.exit_code == 0, '${name}: ${build.output}'
		assert os.is_file(os.join_path(build_dir, 'unit_1.c')), name
		contents := os.read_bytes(output)!.bytestr()
		match name {
			'alone' {
				assert contents.contains(windows_long_path_manifest), name
			}
			'user_first' {
				assert contents.contains(user_manifest), name
				assert !contents.contains(windows_long_path_manifest), name
			}
			else {
				assert !windows_executable_has_manifest(output)!, name
			}
		}
		assert cmdexec.run(output, []).output.trim_space() == '42', name
	}
}

// long_path_probe_c creates folders six deep, 55 characters each, below the folder it runs in,
// with plain Win32 calls, and prints LONG_OK only if the last one exists: only a longPathAware
// manifest lets such a path past 260 characters.
const long_path_probe_c = '#include <windows.h>
#include <stdio.h>
int main(void) {
	wchar_t p[2048];
	GetCurrentDirectoryW(2048, p);
	for (int i = 0; i < 6; i++) {
		wcscat(p, L"\\\\");
		for (int j = 0; j < 55; j++) wcscat(p, L"d");
		CreateDirectoryW(p, NULL);
	}
	puts(GetFileAttributesW(p) != INVALID_FILE_ATTRIBUTES ? "LONG_OK" : "LONG_FAIL");
	return 0;
}
'

// test_split_manifest_object_linked_last_leaves_the_programs_own_manifest_in_control: with
// V's manifest in the two-section layout and linked last, the manifest a program links itself
// is the one that applies, with GNU ld (through gcc) as with lld (through clang). With V's
// one-section object, GNU ld applies V's manifest instead (the control row). gcc links its own
// `default-manifest.o`, which declares longPathAware and wins over the program's, so GNU ld is
// run here without it: `-nostartfiles`, with gcc's start and end objects named instead.
fn test_split_manifest_object_linked_last_leaves_the_programs_own_manifest_in_control() ! {
	mut linkers := []string{}
	if _ := os.find_abs_path_of_executable('gcc') {
		linkers << 'gcc'
	}
	if clang_is_mingw() {
		linkers << 'clang'
	}
	if linkers.len == 0 {
		eprintln('skipped: neither gcc nor a MinGW clang')
		return
	}
	root := manifest_test_root('v3_split_manifest_link')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'probe.c')
	os.write_file(src, long_path_probe_c)!
	user_text := '<?xml version="1.0"?><assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0"><!-- the program own manifest --></assembly>'
	user := WindowsResource{
		typ:  windows_rt_manifest
		id:   windows_manifest_resource_id
		data: user_text.bytes()
	}
	user_split := os.join_path(root, 'user_split.o')
	os.write_file_array(user_split, windows_split_resource_object([user], 'amd64')!)!
	user_single := os.join_path(root, 'user_single.o')
	os.write_file_array(user_single, windows_resource_object([user], 'amd64')!)!
	v_dir := os.join_path(root, 'v')
	os.mkdir_all(v_dir)!
	v_obj := prepare_windows_resources('', true, v_dir, 'amd64', false, true)!
	v_single_dir := os.join_path(root, 'v_single')
	os.mkdir_all(v_single_dir)!
	v_single := prepare_windows_resources('', true, v_single_dir, 'amd64', false, false)!
	for linker in linkers {
		mut before := []string{}
		mut after := []string{}
		if linker == 'gcc' {
			before << '-nostartfiles'
			for start in ['crt2.o', 'crtbegin.o'] {
				before << cmdexec.run('gcc', ['-print-file-name=${start}']).output.trim_space()
			}
			after << cmdexec.run('gcc', ['-print-file-name=crtend.o']).output.trim_space()
		}
		for name, objects in {
			'v_only':                   [v_obj]
			'user_split_first':         [user_split, v_obj]
			'user_single_first':        [user_single, v_obj]
			'user_split_then_v_single': [user_split, v_single]
		} {
			exe := os.join_path(root, '${linker}_${name}.exe')
			built := cmdexec.run(linker, [...before, src, ...objects, ...after, '-o', exe])
			assert built.exit_code == 0, '${linker} ${name}: ${built.output}'
			run_dir := os.join_path(root, 'run_${linker}_${name}')
			os.mkdir_all(run_dir)!
			previous := os.getwd()
			os.chdir(run_dir)!
			ran := cmdexec.run(exe, [])
			os.chdir(previous)!
			want := if name == 'v_only' || (name == 'user_split_then_v_single' && linker == 'gcc') {
				'LONG_OK'
			} else {
				'LONG_FAIL'
			}
			assert ran.output.trim_space() == want, '${linker} ${name}: ${ran.output}'
		}
	}
}

// test_clang_linker_answer_is_recorded_per_flags: the dry run's answer is recorded for the
// flags it was asked with, read back in place of a new dry run, and not recorded when the dry run
// fails. Each record says where it came from: a planted one answers the opposite of clang.
fn test_clang_linker_answer_is_recorded_per_flags() ! {
	ld := os.find_abs_path_of_executable('ld') or { '' }
	if !clang_is_mingw() || ld == '' {
		eprintln('skipped: no MinGW clang, or no GNU ld')
		return
	}
	root := manifest_test_root('v3_clang_linker_record')!
	clang := os.find_abs_path_of_executable('clang')!
	lld_plan := V3CCompilerFlagPlan{
		before_inputs: ['-O0']
	}
	gnu_plan := V3CCompilerFlagPlan{
		before_inputs: ['--target=x86_64-w64-mingw32', '--sysroot=${os.dir(os.dir(ld))}',
			'--ld-path=${ld}', '-rtlib=libgcc']
	}
	failing_plan := V3CCompilerFlagPlan{
		before_inputs: ['-no-such-flag-v3-linker-probe']
	}
	// clang fails on this one too, but still prints the link command, through lld: only the
	// exit status tells the answer is not one to take.
	failing_with_commands_plan := V3CCompilerFlagPlan{
		before_inputs: ['-x', 'v-no-such-language-probe']
	}
	lld_record := clang_linker_record(clang, lld_plan.all_flags([]))
	gnu_record := clang_linker_record(clang, gnu_plan.all_flags([]))
	failing_record := clang_linker_record(clang, failing_plan.all_flags([]))
	failing_with_commands_record := clang_linker_record(clang, failing_with_commands_plan.all_flags([]))
	defer {
		os.rmdir_all(root) or {}
		for record in [lld_record, gnu_record, failing_record, failing_with_commands_record] {
			os.rm(record) or {}
		}
	}
	assert lld_record != gnu_record
	for record in [lld_record, gnu_record, failing_record, failing_with_commands_record] {
		os.rm(record) or {}
	}
	assert clang_links_with_lld('clang', &lld_plan, root)
	assert os.read_file(lld_record)! == 'lld\n'
	assert !clang_links_with_lld('clang', &gnu_plan, root)
	assert os.read_file(gnu_record)! == 'other\n'
	assert !clang_links_with_lld('clang', &failing_plan, root)
	assert !os.exists(failing_record)
	assert !clang_links_with_lld('clang', &failing_with_commands_plan, root)
	assert !os.exists(failing_with_commands_record)
	os.write_file(gnu_record, 'lld\n')!
	os.write_file(lld_record, 'other\n')!
	assert clang_links_with_lld('clang', &gnu_plan, root)
	assert !clang_links_with_lld('clang', &lld_plan, root)
	// A record that is not one of the two answers is not taken.
	os.write_file(lld_record, 'garbage')!
	assert clang_links_with_lld('clang', &lld_plan, root)
	assert os.read_file(lld_record)! == 'lld\n'
}

// test_clang_link_that_fails_is_retried_once_without_the_manifest: a clang link that fails with
// V's manifest object runs once more without it, and not a third time.
fn test_clang_link_that_fails_is_retried_once_without_the_manifest() ! {
	if !clang_is_mingw() {
		eprintln('skipped: no MinGW clang')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_clang_retry')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	exe := os.join_path(root, 'clang_no_lib.exe')
	for flags in [[]string{}, ['-parallel-cc']] {
		res := cmdexec.run(@VEXE, ['-showcc', '-cc', 'clang', ...flags, '-ldflags',
			'-lno_such_library_v3_test', '-o', exe, src])
		assert res.exit_code != 0, res.output
		links := clang_link_lines(res.output)
		assert links.len == 2, '${flags}: ${res.output}'
		assert links[0].contains('windows_manifest.o'), links[0]
		assert !links[1].contains('windows_manifest.o'), links[1]
	}
}

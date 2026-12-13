module driver

import os
import v.cmdexec
import v.gen.c as cgen
import v.parser
import v.pref

// Regression tests for #32583: a copy of the bundled TinyCC named with `-cc` did not get
// the `-B` flags of `thirdparty/tcc`, and its failed link left a 0-byte executable that V
// reported as built.

const tcc_copy_test_root = os.join_path(os.vtmp_dir(), 'v_tcc_bundle_copy_test_${os.getpid()}')

fn testsuite_end() {
	os.rmdir_all(tcc_copy_test_root) or {}
}

fn write_fake_tcc_bundle(name string, with_runtime bool) string {
	root := os.join_path(tcc_copy_test_root, name)
	os.mkdir_all(os.join_path(root, 'lib', 'include')) or { panic(err) }
	tcc := os.join_path(root, 'tcc.exe')
	os.write_file(tcc, '') or { panic(err) }
	if with_runtime {
		os.write_file(os.join_path(root, 'lib', 'libtcc1.a'), '') or { panic(err) }
	}
	return tcc
}

fn test_copied_tcc_bundle_gets_its_own_resource_flags() {
	vroot := os.dir(@VEXE)
	bundled_tcc := os.join_path(vroot, 'thirdparty', 'tcc', 'tcc.exe')
	copy := write_fake_tcc_bundle('copy', true)
	root := os.dir(os.real_path(copy))
	resources := v3_tcc_resource_flags_for_compiler(vroot, copy, bundled_tcc, true)
	assert resources.base_arg == '-B${os.join_path(root, 'lib')}'
	assert resources.include_arg == '-I${os.join_path(root, 'lib', 'include')}'
	assert resources.library_arg == '-L${os.join_path(root, 'lib')}'
	// Whether the bundle in the V checkout is usable does not matter for a copy.
	assert v3_tcc_resource_flags_for_compiler(vroot, copy, bundled_tcc, false) == resources
}

fn test_tcc_without_bundle_runtime_gets_no_resource_flags() {
	vroot := os.dir(@VEXE)
	bundled_tcc := os.join_path(vroot, 'thirdparty', 'tcc', 'tcc.exe')
	installed := write_fake_tcc_bundle('installed', false)
	assert v3_tcc_resource_flags_for_compiler(vroot, installed, bundled_tcc, true) == V3TccResourceFlags{}
	// A bare name is a TinyCC from PATH, with its own configured runtime directory.
	assert v3_tcc_resource_flags_for_compiler(vroot, 'tcc', bundled_tcc, false) == V3TccResourceFlags{}
}

fn test_empty_c_compiler_output_is_a_failure() {
	dir := os.join_path(tcc_copy_test_root, 'outputs')
	os.mkdir_all(dir) or { panic(err) }
	out := os.join_path(dir, 'out')
	os.write_file(out, '') or { panic(err) }
	ok := os.Result{
		exit_code: 0
		output:    "tcc: error: file 'libtcc1.a' not found\n"
	}
	failed := v3_c_compiler_output_result(ok, out)
	assert failed.exit_code != 0
	assert failed.output.starts_with("tcc: error: file 'libtcc1.a' not found\n")
	assert failed.output.contains('empty output file')
	os.write_file(out, 'binary') or { panic(err) }
	assert v3_c_compiler_output_result(ok, out) == ok
	// A failed run keeps its own result.
	os.write_file(out, '') or { panic(err) }
	bad := os.Result{
		exit_code: 2
		output:    'error'
	}
	assert v3_c_compiler_output_result(bad, out) == bad
}

fn test_copied_bundled_tcc_builds_a_program_on_macos() {
	$if !macos {
		eprintln('skipping: TinyCC only writes an empty executable on a failed Mach-O link')
		return
	}
	vexe := @VEXE
	bundle := os.join_path(os.dir(vexe), 'thirdparty', 'tcc')
	if !os.is_executable(os.join_path(bundle, 'tcc.exe')) {
		eprintln('skipping: no bundled TinyCC in ${bundle}')
		return
	}
	work := os.join_path(tcc_copy_test_root, 'build')
	os.mkdir_all(work) or { panic(err) }
	source := os.join_path(work, 'hello.v')
	os.write_file(source, "println('hello from a copied tcc')\n") or { panic(err) }

	copy := os.join_path(work, 'tcc_copy')
	// `cp -R` keeps the bundle's symbolic links, some of which point outside of it.
	copied := os.exec(['cp', '-R', bundle, copy])
	assert copied.exit_code == 0, copied.output
	program := os.join_path(work, 'hello')
	build := os.exec([vexe, '-no-retry-compilation', '-nocache', '-cc', os.join_path(copy, 'tcc.exe'),
		'-o', program, source])
	assert build.exit_code == 0, build.output
	assert os.file_size(program) > 0
	run := os.exec([program])
	assert run.exit_code == 0
	assert run.output.trim_space() == 'hello from a copied tcc'

	// Without its runtime TinyCC fails the link, but exits 0 after writing an empty file.
	bare := os.join_path(work, 'tcc_bare')
	os.mkdir_all(bare) or { panic(err) }
	os.cp(os.join_path(bundle, 'tcc.exe'), os.join_path(bare, 'tcc.exe')) or { panic(err) }
	os.chmod(os.join_path(bare, 'tcc.exe'), 0o755) or { panic(err) }
	broken := os.join_path(work, 'broken')
	failed := os.exec([vexe, '-no-retry-compilation', '-nocache', '-cc', os.join_path(bare, 'tcc.exe'),
		'-o', broken, source])
	assert failed.exit_code != 0, failed.output
	assert failed.output.contains('libtcc1.a')
	assert failed.output.contains('empty output file')
	assert !os.exists(broken)
}

fn windows_tinyc_gc_flags(bundled bool, thread_local bool) []string {
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('windows', 'amd64') or { panic(err) }
	prefs.ccompiler = 'tinyc'
	prefs.user_defines = ['gcboehm']
	if bundled {
		prefs.user_defines << 'use_bundled_libgc'
	}
	if !thread_local {
		prefs.user_defines << 'no_gc_thread_local_alloc'
	}
	for define in prefs.user_defines {
		prefs.compile_values[define] = 'true'
	}
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(os.join_path(@VEXEROOT, 'vlib', 'builtin', 'builtin_d_gcboehm.c.v'))
	assert p.diagnostics.len == 0, p.diagnostics.str()
	return cgen.cache_directive_flags(a, @VEXEROOT, prefs.target, prefs.compile_values)
}

fn test_windows_tinyc_collector_source_flags_preserve_the_prebuilt_default() {
	flags := windows_tinyc_gc_flags(false, true)
	assert flags.any(it.replace('\\', '/').ends_with('/thirdparty/tcc/lib/libgc.a')), flags.str()
	assert !flags.any(it.contains('gc_tinyc_windows.o')), flags.str()
}

fn windows_target_tinyc() ?string {
	$if windows {
		compiler := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
		if os.is_file(compiler) {
			return compiler
		}
		return none
	} $else {
		return os.find_abs_path_of_executable('x86_64-win32-tcc') or { return none }
	}
}

fn test_windows_tinyc_builds_bundled_collector_with_and_without_thread_local_allocation() ! {
	dir := os.join_path(os.vtmp_dir(), 'gc_windows_tinyc_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	for thread_local in [false, true] {
		flags := windows_tinyc_gc_flags(true, thread_local)
		objects := flags.filter(it.ends_with('gc_tinyc_windows.o'))
		// The `#flag @VEXEROOT/vlib/...` path keeps its `/` after a Windows root, like `D:\v/vlib`.
		assert objects.map(os.norm_path(it)) == [
			os.join_path(@VEXEROOT, 'vlib', 'builtin', 'gc_tinyc_windows.o'),
		], flags.str()
		assert !flags.any(it.replace('\\', '/').ends_with('/thirdparty/libgc/gc.o')), flags.str()
		assert !flags.any(it.contains('GC_BUILTIN_ATOMIC')), flags.str()
		assert !flags.any(it.contains('libgc.a')), flags.str()
		// The collector built from source must use the wide Win32 API even
		// with TinyCC, whose `-municode` does not define `UNICODE` (see #32418).
		assert flags.any(it == '-DUNICODE=1'), flags.str()
		assert flags.any(it == '-D_UNICODE=1'), flags.str()
		assert flags.any(it.contains('THREAD_LOCAL_ALLOC')) == thread_local, flags.str()
		compiler := windows_target_tinyc() or { continue }
		// Compile the selected native object's source with the actual builtin flags.
		mut args := []string{}
		for index, flag in flags {
			if flag.starts_with('-D') || flag.starts_with('-I') {
				args << flag
				if flag in ['-D', '-I'] {
					args << flags[index + 1]
				}
			}
		}
		args << ['-c', objects[0].replace('.o', '.c'), '-o', os.join_path(dir, 'gc_${thread_local}.o')]
		compiled := cmdexec.run(compiler, args)
		assert compiled.exit_code == 0, compiled.output
		assert os.file_size(os.join_path(dir, 'gc_${thread_local}.o')) > 0
	}
}

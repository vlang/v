import os
import v.cmdexec
import v.pref
import v.tempname

fn test_c_backend_only_runs_generic_and_c_backend_test_files() {
	assert pref.is_test_file_for_backend('/tmp/basic_test.v', 'c')
	assert pref.is_test_file_for_backend('/tmp/basic_test.c.v', 'c')
	assert !pref.is_test_file_for_backend('/tmp/basic_test.js.v', 'c')
	assert pref.is_test_file_for_backend('/tmp/basic_test.arm64.v', 'c')
	assert pref.is_test_file_for_backend('/tmp/basic_test.amd64.v', 'c')
	assert !pref.is_test_file_for_backend('/tmp/basic_test.arm64.v', 'wasm')
	assert !pref.is_test_file_for_backend('/tmp/basic_test.amd64.v', 'native')
}

fn test_c_flag_target_filter_keeps_host_linux_and_drops_wasm() {
	$if !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_c_flag_target_filter_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v3_c_flag_target_filter_input.v')
	os.write_file(src,
		"#flag linux -ldl\n#flag termux -L/data/data/com.termux/files/usr/lib -liconv\n#flag qnx qnx_should_not_leak\n#flag haiku haiku_should_not_leak\n#flag serenity serenity_should_not_leak\n#flag vinix vinix_should_not_leak\n#flag wasm32_emscripten --embed-file @VEXEROOT/README.md@/README.md\nfn main() {\n\tprintln('flag-filter-ok')\n}\n") or {
		panic(err)
	}
	bin := os.join_path(root, 'v3_c_flag_target_filter_input')
	compile := os.exec([@VEXE, '-showcc', '${src}', '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	assert compile.output.contains('-ldl'), compile.output
	assert !compile.output.contains('termux'), compile.output
	assert !compile.output.contains('/data/data/com.termux'), compile.output
	assert !compile.output.contains('qnx_should_not_leak'), compile.output
	assert !compile.output.contains('haiku_should_not_leak'), compile.output
	assert !compile.output.contains('serenity_should_not_leak'), compile.output
	assert !compile.output.contains('vinix_should_not_leak'), compile.output
	assert !compile.output.contains('wasm32_emscripten'), compile.output
	assert !compile.output.contains('--embed-file'), compile.output

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'flag-filter-ok'
}

fn test_c_flag_target_filter_drops_termux_off_termux() {
	$if termux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_c_flag_termux_filter_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v3_c_flag_termux_filter_input.v')
	os.write_file(src,
		"#flag termux termux_should_not_leak_to_linker\nfn main() {\n\tprintln('termux-filter-ok')\n}\n") or {
		panic(err)
	}
	bin := os.join_path(root, 'v3_c_flag_termux_filter_input')
	compile := os.exec([@VEXE, '-showcc', '${src}', '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('termux_should_not_leak_to_linker'), compile.output

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'termux-filter-ok'
}

fn test_objective_c_flags_are_applied_to_standalone_build() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_objective_c_flag_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v3_objective_c_flag_input.v')
	os.write_file(src,
		"#flag darwin -fobjc-arc\n#flag darwin -lobjc\n#include <objc/message.h>\ntype Msg = fn (voidptr, voidptr) voidptr\nfn C.objc_msgSend(obj voidptr, sel voidptr) voidptr\nfn main() {\n\t_ := unsafe { Msg(C.objc_msgSend) }\n\tprintln('objc-flag-ok')\n}\n") or {
		panic(err)
	}
	bin := os.join_path(root, 'v3_objective_c_flag_input')
	compile := os.exec([@VEXE, '-no-memory-limit', '-showcc', '-b', 'c', '-o', bin, '${src}'])
	assert compile.exit_code == 0, compile.output
	cc_lines := compile.output.split_into_lines().filter(it.starts_with('  > ') && !it.starts_with('  > mv '))
	assert cc_lines.len == 1, compile.output
	cc_line := cc_lines[0]
	assert cc_line.contains('-fobjc-arc'), cc_line
	assert cc_line.contains('-x objective-c'), cc_line
	assert !compile.output.contains('C dylib cache'), compile.output

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'objc-flag-ok'
}

fn test_direct_objective_c_source_flag_skips_tcc() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_direct_objective_c_source_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'shim.m'), '@interface V3DirectObjectiveC
+ (int)answer;
@end
@implementation V3DirectObjectiveC
+ (int)answer { return 69; }
@end
int v3_direct_objective_c_answer(void) { return [V3DirectObjectiveC answer]; }
') or {
		panic(err)
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

#flag @DIR/shim.m
#flag darwin -lobjc

fn C.v3_direct_objective_c_answer() int

fn main() {
	println(C.v3_direct_objective_c_answer())
}
') or {
		panic(err)
	}
	output := os.join_path(root, 'direct_objective_c_source')
	compile := os.exec([@VEXE, '-nocache', '-o', output, source])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('tcc.exe'), compile.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '69'
}

fn test_bootstrap_preserves_the_legacy_x64_skip_define() {
	root := os.join_path(os.vtmp_dir(), 'bootstrap_backend_skips_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	// Older source snapshots guard their SSA references with skip_x64.
	os.write_file(source, r'fn main() {
	$if !skip_x64 ? {
		$if skip_ssa ? {
			$compile_error("legacy x64 dispatch still references disabled SSA")
		}
	}
	$if skip_x64 ? {
		$if !skip_amd64 ? {
			$compile_error("AMD64 skip aliases disagree")
		}
	}
	$if skip_amd64 ? {
		$if !skip_x64 ? {
			$compile_error("AMD64 skip aliases disagree")
		}
	}
}
')!
	for flags in [
		[]string{},
		['-compile-backend', 'amd64'],
		['-compile-backend', 'x64'],
		['-all-backends'],
	] {
		result := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-check', ...flags, source], root, {
			'VFLAGS': ''
		})
		assert result.exit_code == 0, '${flags}: ${result.output}'
	}
}

// first_fastc_build compiles `source` to C with `compiler`, and then for FastC: the first use
// of an optional backend.
fn first_fastc_build(compiler string, root string, source string, fastc_output string, cache string, environment map[string]string, target_environment map[string]string) os.Result {
	// C compilation must not create an optional compiler at all.
	c_output := os.join_path(root, 'default.c')
	c_build := cmdexec.run_in_merged_with_env(compiler, ['-nocache', '-o', c_output, source], root, environment)
	assert c_build.exit_code == 0, c_build.output
	$if windows {
		// The setup created only the empty temporary work folder.
		assert os.ls(cache) or { panic(err) } == ['tmp'], c_build.output
	} $else {
		assert !os.exists(cache), c_build.output
	}
	mut merged := environment.clone()
	for name, value in target_environment {
		merged[name] = value
	}
	return cmdexec.run_in_merged_with_env(compiler, ['-b', 'fastc', '-o', fastc_output, source], root, merged)
}

fn test_c_only_compiler_builds_and_reuses_full_backend_compiler() {
	root := os.join_path(os.vtmp_dir(), 'c_only_dispatch_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println(42) }\n')!
	mut cache := os.join_path(root, 'tools')
	$if windows {
		// Elevated Windows runners can create child folders owned by Administrators.
		// The tool cache rightly rejects those. Create an isolated, user-owned root
		// with the same ACL preparation that the Windows CI jobs use.
		configured := os.getenv('VTOOLS_CACHE_DIR')
		mut cache_parent := root
		if configured != '' {
			cache_parent = os.dir(configured)
		}
		env_file := os.join_path(root, 'private-cache-env.txt')
		os.write_file(env_file, '')!
		cache_script := os.join_path(@VMODROOT, '.github', 'workflows', 'setup_windows_tool_cache.ps1')
		mut cache_args := ['-NoProfile', '-NonInteractive', '-File', cache_script]
		cache_args << '-CacheParent'
		cache_args << cache_parent
		setup_env := {
			'GITHUB_ENV': env_file
		}
		setup := cmdexec.run_in_merged_with_env('pwsh', cache_args, root, setup_env)
		assert setup.exit_code == 0, setup.output
		assignments := os.read_file(env_file)!
		paths := assignments.split_into_lines().filter(it.starts_with('VTOOLS_CACHE_DIR='))
		assert paths.len == 1, setup.output
		cache = paths[0].all_after('VTOOLS_CACHE_DIR=')
		assert os.is_dir(cache), setup.output
		// The cache must survive until the assertions after this Windows-only scope.
		defer(fn) {
			os.rmdir_all(cache) or {}
		}
	}
	mut environment := {
		'VFLAGS':               ''
		'CFLAGS':               ''
		'LDFLAGS':              ''
		'VTOOLS_CACHE_DIR':     cache
		'VTOOLS_NO_CACHE':      ''
		'VTOOLS_CACHE_VERBOSE': '1'
	}
	// Forwarding VFLAGS and CLI flags must select the last backend exactly once.
	// The requested C output needs no C compilation or linking. These flags
	// fail if the launcher applies them to the host compiler helper instead.
	target_header := os.join_path(root, 'target-only.h')
	os.write_file(target_header, '#error target flags reached the host compiler\n')!
	target_cflags := '-include ${os.quoted_path(target_header)}'
	target_ldflags := os.quoted_path(os.join_path(root, 'target-only.o'))
	target_environment := {
		'VFLAGS':  '-b wasm'
		'CFLAGS':  target_cflags
		'LDFLAGS': target_ldflags
	}
	fastc_output := os.join_path(root, 'fastc.c')
	// The compiler under test is a C-only one, as `v self` builds it, unless someone built it
	// with the optional backends: then it does not build the full compiler for FastC, and the
	// test builds a C-only one, which takes longer.
	mut compiler := @VEXE
	mut first := first_fastc_build(compiler, root, source, fastc_output, cache, environment, target_environment)
	if !first.output.contains('recompiling `v3_full`') {
		compiler = os.join_path(root, 'v_c_only' + $if windows { '.exe' } $else { '' })
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', '-prealloc',
			'-o', compiler, os.join_path(@VMODROOT, 'cmd', 'v')], root, environment)
		assert build.exit_code == 0, build.output
		first = first_fastc_build(compiler, root, source, fastc_output, cache, environment, target_environment)
	}
	for name, value in target_environment {
		environment[name] = value
	}
	assert first.exit_code == 0, first.output
	assert os.is_file(fastc_output), first.output
	assert first.output.contains('recompiling `v3_full`'), first.output
	environment['CFLAGS'] = '${target_cflags} -DV_TARGET_TEST=1'
	environment['LDFLAGS'] = ''
	second := cmdexec.run_in_merged_with_env(compiler, ['-b', 'fastc', '-o', fastc_output, source], root, environment)
	assert second.exit_code == 0, second.output
	assert !second.output.contains('recompiling `v3_full`'), second.output
	environment['CFLAGS'] = ''
	// The cached compiler includes other backends as well.
	wasm_source := os.join_path(root, 'empty.v')
	os.write_file(wasm_source, 'fn main() {}\n')!
	wasm_output := os.join_path(root, 'empty.wasm')
	wasm := cmdexec.run_in_merged_with_env(compiler, ['-b', 'wasm', '-o', wasm_output, wasm_source], root, environment)
	assert wasm.exit_code == 0, wasm.output
	assert !wasm.output.contains('recompiling `v3_full`'), wasm.output
	assert os.read_bytes(wasm_output)![..4] == [u8(0), `a`, `s`, `m`]
	// Native compilation must run through the same full compiler.
	$if macos && arm64 {
		native := cmdexec.run_in_merged_with_env(compiler, ['-b', 'arm64', 'run', source], root, environment)
		assert native.exit_code == 0, native.output
		assert native.output.trim_space().split_into_lines().last() == '42', native.output
		assert !native.output.contains('recompiling `v3_full`'), native.output
	}
	// Disabling tool caching builds a disposable full compiler and cleans its stage.
	uncached_tmp := os.join_path(root, 'uncached')
	os.mkdir(uncached_tmp)!
	environment['VTMP'] = uncached_tmp
	environment['VTOOLS_NO_CACHE'] = '1'
	environment['CFLAGS'] = target_cflags
	environment['LDFLAGS'] = target_ldflags
	uncached := cmdexec.run_in_merged_with_env(compiler, ['-b', 'fastc', '-o', fastc_output, source], root, environment)
	assert uncached.exit_code == 0, uncached.output
	assert uncached.output.contains('building `v3_full`'), uncached.output
	assert os.ls(uncached_tmp)!.filter(it.starts_with('.v-toolcache-stage-')) == []
}

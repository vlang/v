module driver

import arrays.parallel
import crypto.sha256
import os
import time
import v.cmdexec
import v.flat
import v.gen.c as cgen
import v.modulecache
import v.pref

fn test_dependency_objects_precede_imported_libraries_in_link_command() {
	for target_os in ['windows', 'linux', 'macos'] {
		plan := v_c_compiler_flag_plan(V3CCompilerFlagOptions{
			target_os:    target_os
			c_compiler:   'gcc'
			dependencies: ['first.o', '-L', 'library directory', '-limported', '-I', 'include.o',
				'second.obj', '-Wl,--start-group', 'libfirst.a', '-lsecond', '-Wl,--end-group',
				'third.c']
		})
		args := plan.compiler_args('output', ['main.c', 'cached.o'], ['support.o'])
		assert args.index('support.o') < args.index('first.o')
		assert args.index('first.o') < args.index('second.obj')
		assert args.index('second.obj') < args.index('third.c')
		assert args.index('third.c') < args.index('-limported')
		assert args[args.index('-L') + 1] == 'library directory'
		assert args[args.index('-I') + 1] == 'include.o'
		assert args.index('-limported') < args.index('-Wl,--start-group')
		assert args.index('-Wl,--start-group') < args.index('libfirst.a')
		assert args.index('libfirst.a') < args.index('-lsecond')
		assert args.index('-lsecond') < args.index('-Wl,--end-group')
	}
}

fn test_dependency_reordering_preserves_explicit_native_source_languages() {
	flags := ['-lfirst', '-x', 'c++', 'extensionless', '-D', 'SOURCE=operand.o', '-x', 'none',
		'support.o', '-l', 'second', '-x', 'objective-c', 'implementation.m', '-x', 'none', 'liblast.a']
	assert c_link_dependency_flags(flags) == [
		'-x',
		'c++',
		'extensionless',
		'-x',
		'none',
		'-x',
		'none',
		'support.o',
		'-x',
		'none',
		'-x',
		'objective-c',
		'implementation.m',
		'-x',
		'none',
		'-lfirst',
		'-D',
		'SOURCE=operand.o',
		'-l',
		'second',
		'-x',
		'none',
		'liblast.a',
		'-x',
		'none',
	]
	assert c_link_dependency_flags(['-xc++', 'cpp.c', '-xnone', '-lfirst']) == [
		'-x',
		'c++',
		'cpp.c',
		'-x',
		'none',
		'-lfirst',
		'-x',
		'none',
	]
	assert c_link_dependency_flags(['-x', 'c++', 'cpp.c', '-xnone', 'plain.c', '-lfirst']) == [
		'-x',
		'c++',
		'cpp.c',
		'-x',
		'none',
		'-x',
		'none',
		'plain.c',
		'-x',
		'none',
		'-lfirst',
		'-x',
		'none',
	]
}

fn link_fixture_compiler_args(compiler string) []string {
	mut args := ['-nocache', '-gc', 'none', '-cc', compiler]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-d', 'glibc']
		}
	}
	return args
}

fn test_imported_library_resolves_symbols_from_later_native_object() {
	compiler := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'cc' }) or {
		return
	}
	archiver := os.find_abs_path_of_executable('ar') or { return }
	root := os.join_path(os.vtmp_dir(), 'v_imported_library_${os.getpid()}_${time.now().unix_nano()}')
	archive_dir := os.join_path(root, 'archive')
	consumer_dir := os.join_path(root, 'consumer')
	os.mkdir_all(archive_dir)!
	os.mkdir_all(consumer_dir)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	library_source := os.join_path(archive_dir, 'answer.c')
	library_object := os.join_path(archive_dir, 'answer.o')
	library := os.join_path(archive_dir, 'libv_order.a')
	consumer_source := os.join_path(consumer_dir, 'consumer.c')
	consumer_object := os.join_path(consumer_dir, 'consumer.o')
	os.write_file(library_source, 'int v_archive_answer(void) { return 42; }\n')!
	os.write_file(consumer_source, 'int v_archive_answer(void);\nint v_archive_consumer(void) { return v_archive_answer(); }\n')!
	mut objects := []thread os.Result{}
	for pair in [[library_source, library_object], [consumer_source, consumer_object]] {
		objects << spawn cmdexec.run(compiler, ['-c', '-o', pair[1], pair[0]])
	}
	for compiled in objects.wait() {
		assert compiled.exit_code == 0, compiled.output
	}
	archived := cmdexec.run(archiver, ['rcs', library, library_object])
	assert archived.exit_code == 0, archived.output
	os.write_file(os.join_path(archive_dir, 'archive.c.v'), 'module archive\n#flag -L @DIR\n#flag -lv_order\npub fn marker() int { return 41 }\n')!
	os.write_file(os.join_path(consumer_dir, 'consumer.c.v'), 'module consumer\n#flag @DIR/consumer.o\nfn C.v_archive_consumer() int\npub fn answer() int { return C.v_archive_consumer() }\n')!
	source := os.join_path(root, 'main.v')
	output := os.join_path(root, 'main' + $if windows { '.exe' } $else { '' })
	os.write_file(source, 'import archive\nimport consumer\nfn main() {\n assert archive.marker() == 41\n assert consumer.answer() == 42\n}\n')!
	vexe := @VEXE
	args := link_fixture_compiler_args(compiler)
	built := cmdexec.run(vexe, [...args, '-showcc', '-o', output, source])
	assert built.exit_code == 0, built.output
	// Native inputs use canonical paths, including through macOS /tmp symlinks.
	// Normalize Windows separators too, since #flag joins @DIR with `/`.
	normalized_output := built.output.replace('\\', '/')
	link_object := os.real_path(consumer_object).replace('\\', '/')
	link_line := normalized_output.split_into_lines().filter(it.contains('-lv_order')).last()
	assert (link_line.index(link_object) or { -1 }) >= 0, link_line
	assert (link_line.index(link_object) or { -1 }) < (link_line.index('-lv_order') or { -1 }), link_line
	ran := cmdexec.run(output, [])
	assert ran.exit_code == 0, ran.output
}

// link_test_compiles_cpp reports whether `compiler` can compile C++. A C compiler driver
// such as gcc runs a separately installed C++ front end (cc1plus), which an image may lack.
fn link_test_compiles_cpp(compiler string, root string) bool {
	probe := os.join_path(root, 'cpp_probe.cpp')
	os.write_file(probe, 'template<int N> int probe() { return N; }\nint value() { return probe<0>(); }\n') or {
		return false
	}
	return cmdexec.run(compiler, ['-fsyntax-only', '-x', 'c++', probe]).exit_code == 0
}

fn test_reordered_native_sources_keep_joined_and_reset_languages() {
	compiler := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'cc' }) or {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_link_languages_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	if !link_test_compiles_cpp(compiler, root) {
		return
	}
	cpp_source := os.join_path(root, 'template.c')
	c_source := os.join_path(root, 'plain.c')
	ext := $if windows { '.exe' } $else { '' }
	entry := $if windows { 'wmain' } $else { 'main' }
	os.write_file(cpp_source, 'template<int N> int answer() { return N; }\nextern "C" int plain_answer(void);\nint ${entry}(void) { return answer<42>() == plain_answer() ? 0 : 1; }\n')!
	os.write_file(c_source, 'int class(void) { return 42; }\nint plain_answer(void) { return class(); }\n')!
	mut outputs := []string{}
	mut commands := [][]string{}
	for index, options in [
		V3CCompilerFlagOptions{
			dependencies: ['-xc++', cpp_source, '-xnone', c_source]
		},
		V3CCompilerFlagOptions{
			dependencies: ['-x', 'c++', cpp_source, '-xnone', c_source]
		},
		V3CCompilerFlagOptions{
			dependencies:  ['-xc++']
			link_ld_flags: [cpp_source, '-xnone', c_source]
		},
		V3CCompilerFlagOptions{
			dependencies:  ['-x', 'c++']
			link_ld_flags: [cpp_source, '-x', 'none', c_source]
		},
		V3CCompilerFlagOptions{
			dependencies:  ['-xc++', cpp_source, '-xnone']
			link_ld_flags: [c_source]
		},
		V3CCompilerFlagOptions{
			dependencies:  ['-xc++', cpp_source]
			link_ld_flags: ['-x', 'none', c_source]
		},
		V3CCompilerFlagOptions{
			dependencies:  ['-xc++', cpp_source, '-x', 'c']
			link_ld_flags: [c_source]
		},
		V3CCompilerFlagOptions{
			environment_c_flags: ['-xc++']
			dependencies:        ['-xnone', c_source, '-xc++', cpp_source, '-xnone']
		},
	] {
		plan := v_c_compiler_flag_plan(V3CCompilerFlagOptions{
			...options
			target_os:  os.user_os()
			c_compiler: compiler
		})
		// Compare the first two plans with the same output path, then build it once.
		if index == 1 {
			assert plan.compiler_args(outputs[0], [], []) == commands[0]
			continue
		}
		output := os.join_path(root, 'main_${index}' + ext)
		outputs << output
		commands << plan.compiler_args(output, [], [])
	}
	// Queue the V builds ahead of the shorter direct compiler jobs.
	mut jobs := trailing_native_language_jobs(os.join_path(root, 'ldflags'), compiler, ext)!
	for i, args in commands {
		jobs << [[compiler, ...args], [outputs[i]]]
	}
	if archiver := os.find_abs_path_of_executable('ar') {
		output := os.join_path(root, 'main' + ext)
		object := os.join_path(root, 'plain.o')
		library := os.join_path(root, 'libplain.a')
		plan := v_c_compiler_flag_plan(V3CCompilerFlagOptions{
			target_os:           os.user_os()
			c_compiler:          compiler
			environment_c_flags: ['-xc++']
			dependencies:        ['-xnone', library]
		})
		// Start the longer archive job first so it overlaps the direct builds.
		jobs.prepend([
			[compiler, '-c', '-o', object, c_source],
			[archiver, 'rcs', library, object],
			[compiler, ...plan.compiler_args(output, [cpp_source], [])],
			[output],
		])
	}
	builds := parallel.amap(jobs, fn (steps [][]string) []os.Result {
		mut results := []os.Result{}
		for step in steps {
			result := cmdexec.run(step[0], step[1..])
			results << result
			if result.exit_code != 0 {
				break
			}
		}
		return results
	}, workers: 4)
	for results in builds {
		for result in results {
			assert result.exit_code == 0, result.output
		}
	}
}

// The trailing -x language in -cflags must reach sources passed through -ldflags.
fn trailing_native_language_jobs(root string, compiler string, ext string) ![][][]string {
	os.mkdir_all(root)!
	source := os.join_path(root, 'main.v')
	cpp_source := os.join_path(root, 'template.c')
	c_source := os.join_path(root, 'plain.c')
	os.write_file(source, 'fn main() {}\n')!
	os.write_file(cpp_source, 'template<int N> int answer() { return N; }\nextern "C" int template_answer(void) { return answer<42>(); }\n')!
	os.write_file(c_source, 'int class(void) { return 42; }\n')!
	args := link_fixture_compiler_args(compiler)
	mut jobs := [][][]string{}
	for i, flags in [['-x c++', cpp_source], ['-xc++', cpp_source], ['-x c++ -x none', c_source],
		['-xc++ -xnone', c_source]] {
		output := os.join_path(root, 'main_${i}' + ext)
		jobs << [[@VEXE, '-no-std', ...args, '-cflags', flags[0], '-ldflags', os.quoted_path(flags[1]),
			'-o', output, source], [output]]
	}
	return jobs
}

fn test_joined_compile_flags_are_not_native_input_files() {
	for prefix in ['-I', '-isystem', '-iquote', '-DPLUGIN=', '-U'] {
		for suffix in ['.o', '.obj', '.c', '.cc', '.cpp', '.m', '.mm', '.a', '.so', '.so.1', '.dylib',
			'.dll', '.lib', '.tbd'] {
			flag := '${prefix}folder with spaces/input${suffix}'
			assert !c_flag_is_object_file(flag), flag
			assert !c_flag_is_c_source_file(flag), flag
			assert !c_flag_token_is_link_only(flag), flag
			assert c_object_compile_flags([flag]) == [flag], flag
			assert c_dylib_link_flags([flag]).len == 0, flag
			assert tcc_native_c_source_flags([flag]).len == 0, flag
			assert c_link_dependency_flags([flag]) == [flag], flag
		}
	}
}

fn test_sysroot_flags_reach_both_compile_and_link_steps() {
	for flags in [['--sysroot=/opt/cross-sdk.a'], ['--sysroot', '/opt/cross-sdk.a']] {
		assert c_object_compile_flags(flags) == flags
		assert tcc_cached_main_flags(flags) == flags
		assert c_dylib_link_flags(flags) == flags
	}
}

fn test_positional_native_inputs_and_link_options_keep_their_roles() {
	for input in ['unit.o', 'folder with spaces/unit.obj', './-unit.o'] {
		assert c_flag_is_object_file(input), input
		assert c_object_compile_flags([input]).len == 0, input
		assert c_dylib_link_flags([input]) == [input], input
	}
	for suffix in ['.c', '.cc', '.cpp', '.m', '.mm'] {
		input := 'folder with spaces/unit${suffix}'
		assert c_flag_is_c_source_file(input), input
		assert c_object_compile_flags([input]).len == 0, input
	}
	for input in ['lib.a', 'lib.so', 'lib.so.1', 'lib.dylib', 'lib.dll', 'lib.lib', 'lib.tbd',
		'-lfoo', '-Llibrary.a', '-Wl,-rpath,library.so', '-T/path/script.so', '-shared'] {
		assert c_flag_token_is_link_only(input), input
		assert c_object_compile_flags([input]).len == 0, input
		assert c_dylib_link_flags([input]) == [input], input
	}
	assert tcc_native_c_source_flags(['-DNAME=not_a_source.c', 'real.c']) == ['real.c']
	assert tcc_native_c_source_flags(['-x', 'c', '-Iinclude.c', 'extensionless', '-x', 'none']) == [
		'-x',
		'c',
		'extensionless',
		'-x',
		'none',
	]
}

fn c_link_operand_options() []string {
	return ['-I', '-L', '-F', '-D', '-U', '-include', '-imacros', '-isystem', '-iquote', '-idirafter',
		'-iprefix', '-iwithprefix', '-iwithprefixbefore', '-isysroot', '--sysroot', '-target',
		'-arch', '-framework', '-weak_framework', '-Xlinker', '-force_load', '-o', '-MF', '-MT',
		'-MQ', '-l', '-weak_library', '-x']
}

fn test_joined_isysroot_reaches_cached_dylib_link() {
	for flags in [['-isysroot/opt/MacSDK.a'], ['-isysroot', '/opt/MacSDK.a']] {
		assert c_dylib_link_flags(flags) == flags
		assert c_object_compile_flags(flags) == flags
		assert tcc_cached_main_flags(flags) == flags
	}
}

fn test_native_input_selection_consumes_option_operands_once() {
	for option in c_link_operand_options() {
		for operand in ['value.o', 'value.mm', 'folder with spaces/value.obj', '-x', ''] {
			flags := [option, operand, 'real.o']
			assert c_link_input_indices(flags) == [2], flags.str()
			if option != '-x' {
				assert c_link_dependency_flags(flags) == ['real.o', option, operand], flags.str()
			}
		}
		assert c_link_input_indices([option]).len == 0, option
	}
	assert c_link_input_indices(['main.c', '-I', 'include.o', '-x', 'c++', 'unit.cpp', '-x', 'none',
		'support.o', '-l', 'library.mm', '-DNAME=macro.obj', '']) == [0, 5, 8]
	assert !c_link_flags_use_cpp_language(['-l', 'library.cpp'])
	assert !c_link_flags_use_objective_c_language(['-weak_library', 'library.mm'])
}

fn test_option_only_link_preparation_does_not_probe_or_compile() {
	for option in c_link_operand_options() {
		for operand in ['missing.o', 'missing.mm', 'missing path.obj', '-x', ''] {
			flags := [option, operand]
			mut stats := CObjectCacheStats{}
			prepared := prepare_c_flags_for_link(flags, [], [], [], '', '', false, '', [],
				pref.host_target(),
				'v_c_link_flags_nonexistent_compiler', false, '', mut stats)!
			assert prepared == flags, flags.str()
			assert stats.requests == 0, flags.str()
			assert stats.compiler_versions.len == 0, flags.str()
			assert stats.link_plan_signature == '', flags.str()
		}
	}
	for flag in ['-DNAME=missing.o', '-DNAME=missing.obj', '-DNAME=missing.mm', '-Iinclude.mm'] {
		mut stats := CObjectCacheStats{}
		assert prepare_c_flags_for_link([flag], [], [], [], '', '', false, '', [],
			pref.host_target(),
			'v_c_link_flags_nonexistent_compiler', false, '', mut stats)! == [flag]
		assert stats.requests == 0
		assert stats.compiler_versions.len == 0
	}
}

fn test_bundled_libgc_only_caps_o3() {
	mut stats := CObjectCacheStats{}
	for compiler in ['gcc', 'clang', 'tcc', 'cl'] {
		stats.tinycc_compilers[compiler] = compiler == 'tcc'
		for source in ['thirdparty/libgc/gc.c', '/v/thirdparty/libgc/gc.c', 'other/gc.c'] {
			for level in ['', '-O0', '-O1', '-O2', '-O3', '-Os', '-Oz'] {
				mut flags := ['-I', '-O3']
				if level != '' {
					flags << level
				}
				_, args := c_source_object_command(source, 'c', &V3NativeObjectMode{
					c_compiler:   compiler
					no_std:       true
					object_flags: CObjectFlagPlan{
						common_flags: flags
					}
				}, mut stats)
				capped := compiler in ['gcc', 'clang'] && source != 'other/gc.c' && level == '-O3'
				mut expected := ['-I', '-O3']
				if level != '' {
					expected << if capped { '-O2' } else { level }
				}
				assert args[args.index('-I')..args.index('-x')] == expected
			}
		}
	}
}

fn test_link_plan_tracks_objects_not_object_named_option_operands() {
	root := os.join_path(os.vtmp_dir(), 'v link manifest ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	object := os.join_path(root, 'real.o')
	operand := os.join_path(root, 'operand.obj')
	manifest := os.join_path(root, 'link.manifest')
	// These tests inspect manifest bookkeeping, not object file contents.
	os.write_file(object, 'real input')!
	os.write_file(operand, 'option operand')!
	mut flags := [object]
	for option in c_link_operand_options() {
		flags << [option, operand]
	}
	mut stats := CObjectCacheStats{
		requests:       1
		direct_objects: 1
	}
	// Include enough absent candidates to exercise the parallel manifest check.
	include_dir := os.join_path(root, 'includes')
	os.mkdir(include_dir)!
	for i in 0 .. 64 {
		stats.missing_candidates[os.join_path(include_dir, 'unselected_${i}.h')] = true
	}
	write_c_link_plan(manifest, flags, stats)!
	payload := os.read_file(manifest)!
	assert payload.split_into_lines().filter(it.starts_with('object=')) == ['object=${object}']
	assert !payload.contains('absent_directory=${include_dir}')
	assert payload.split_into_lines().filter(it.starts_with('missing=')).len == 64
	mut read_stats := CObjectCacheStats{}
	plan := valid_c_link_plan(manifest, mut read_stats) or { panic('invalid link manifest') }
	assert plan.flags == flags
	assert plan.requests == 1
	assert plan.direct_objects == 1
	mut without_receipt := CObjectCacheStats{ retain_link_plan_dependencies: false }
	assert valid_c_link_plan(manifest, mut without_receipt) != none
	assert without_receipt.missing_candidates.len == 0
	newly_selected := os.join_path(include_dir, 'unselected_32.h')
	os.write_file(newly_selected, 'new header in earlier search directory')!
	assert valid_c_link_plan(manifest, mut without_receipt) == none
	assert valid_c_link_plan(manifest, mut read_stats) == none
	os.rm(newly_selected)!
	// A file used only as an option operand must not become a required object.
	os.rm(operand)!
	assert valid_c_link_plan(manifest, mut read_stats) != none
	os.write_file(manifest, payload.replace(c_link_plan_manifest_format, 'format=v3-c-link-plan-v9'))!
	assert valid_c_link_plan(manifest, mut read_stats) == none
	os.write_file(manifest, payload)!
	os.rm(object)!
	assert valid_c_link_plan(manifest, mut read_stats) == none
}

fn test_link_plan_checks_dangling_candidates_when_their_targets_appear() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v link absent candidates ${os.getpid()}_${time.now().unix_nano()}')
	include_dir := os.join_path(root, 'includes')
	other_dir := os.join_path(root, 'other')
	os.mkdir_all(include_dir)!
	os.mkdir(other_dir)!
	defer { os.rmdir_all(root) or {} }
	object := os.join_path(root, 'real.o')
	manifest := os.join_path(root, 'link.manifest')
	target := os.join_path(other_dir, 'header.h')
	link := os.join_path(include_dir, 'link.h')
	os.write_file(object, 'real input')!
	os.symlink(target, link)!
	mut stats := CObjectCacheStats{ requests: 1, direct_objects: 1 }
	for i in 0 .. 8 {
		stats.missing_candidates[os.join_path(include_dir, 'unselected_${i}.h')] = true
	}
	stats.missing_candidates[link] = true
	write_c_link_plan(manifest, [object], stats)!
	assert os.read_file(manifest)!.contains('missing=${link}')
	mut read_stats := CObjectCacheStats{}
	assert valid_c_link_plan(manifest, mut read_stats) != none
	os.write_file(target, 'selected header')!
	assert valid_c_link_plan(manifest, mut read_stats) == none
}

fn test_link_preparation_preserves_option_pairs_beside_real_objects() {
	root := os.join_path(os.vtmp_dir(), 'v link inputs ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	object := os.join_path(root, 'real.o')
	os.write_file(object, 'existing object input')!
	compiler := os.find_abs_path_of_executable('cc') or { 'missing-compiler' }
	flags := ['-D', 'VALUE=not_an_object.o', '-include', 'not_a_source.mm', '-Xlinker', '-x',
		'-Iinclude.mm', object, '-L', 'not_an_object.obj']
	assert !v_c_link_plan_has_overrides(flags, false)
	assert !v_c_link_plan_has_overrides(['-x', 'c', 'helper.c', '-xnone', object], false)
	assert v_c_link_plan_has_overrides(['-x'], false)
	assert v_c_link_plan_has_overrides(['-x', 'c++', object], false)
	// Resetting the language before any input leaves the compiler choice unchanged.
	assert !v_c_link_plan_has_overrides(['-x', 'objective-c', '-x', 'none', object], false)
	// Bare C-family inputs are now compiled separately, even before a reset.
	assert v_c_link_plan_has_overrides(['-x', 'c++', 'helper.c', '-xnone', object], false)
	assert v_c_link_plan_has_overrides(['-xobjective-c', 'helper.cpp', '-xnone', object], false)
	assert v_c_link_plan_has_overrides(['-x', 'objective-c', 'main.c', '-xnone', object, 'a.m'],
		false)
	assert v_c_link_plan_has_overrides(['-xobjective-c', 'main.c', object], false)
	assert v_c_link_plan_has_overrides(['-x', 'objective-c', 'bridge.mm'], false)
	// The environment flags reach every helper.
	assert v_c_link_plan_has_overrides(['-x', 'objective-c', '-x', 'none'], true)
	assert !v_c_link_plan_has_overrides(['-x', 'c', '-xnone'], true)
	mut stats := CObjectCacheStats{}
	target := pref.host_target()
	cache_dir := os.join_path(os.vtmp_dir(), 'v3_thirdparty_objs')
	object_flags := CObjectFlagPlan{
		primary_compiler: compiler
		common_flags:     c_object_compile_support_flags(flags)
	}
	user_flags := CObjectFlagPlan{
		primary_compiler: compiler
		common_flags:     c_object_compile_support_flags(flags)
	}
	manifest := c_link_plan_path(cache_dir, flags, &object_flags, &user_flags, '', '', false, '',
		[], target, compiler, false, mut stats)
	defer {
		os.rm(manifest) or {}
	}
	prepared := prepare_c_flags_for_link(flags, [], [], [], '', '', false, '', [], target,
		compiler, false, root, mut stats)!
	assert prepared == flags
	assert stats.requests == 1
	assert stats.direct_objects == 1
	assert stats.dependency_scans == 0
	assert stats.temporary_objects.len == 0
	if v_native_compiler_cacheable(compiler) {
		plan := valid_c_link_plan(manifest, mut stats) or { panic('invalid mixed-input manifest') }
		assert plan.flags == flags
		assert plan.requests == 1
	} else {
		assert !os.exists(manifest)
	}
}

fn test_shared_native_link_objects_outlive_the_producing_session() {
	$if windows {
		return
	}
	compiler := os.find_abs_path_of_executable('cc') or { return }
	old_vtmp := os.getenv_opt('VTMP')
	root := os.join_path(os.real_path(os.vtmp_dir()), 'shared_link_inputs_${os.getpid()}')
	cache_dir := os.join_path(root, 'shared')
	first := os.join_path(root, 'first')
	second := os.join_path(root, 'second')
	defer {
		if value := old_vtmp {
			os.setenv('VTMP', value, true)
		} else {
			os.unsetenv('VTMP')
		}
		os.rmdir_all(root) or { panic(err) }
	}
	os.mkdir_all(cache_dir)!
	for session in [first, second] {
		os.mkdir(session)!
		os.symlink(cache_dir, os.join_path(session, 'v3_thirdparty_objs'))!
	}
	os.write_file(os.join_path(root, 'helper.c'), 'int helper(void) { return 42; }\n')!
	flags := [os.join_path(root, 'helper.o')]
	target := pref.host_target()
	os.setenv('VTMP', first, true)
	mut cold := CObjectCacheStats{}
	produced := prepare_c_flags_for_link(flags, [], [], [], '', '', false, '', [], target,
		compiler, false, root, mut cold)!
	os.setenv('VTMP', second, true)
	mut warm := CObjectCacheStats{}
	reused := prepare_c_flags_for_link(flags, [], [], [], '', '', false, '', [], target,
		compiler, false, root, mut warm)!
	assert reused == produced
	assert warm.dependency_scans == 0
	os.rm(os.join_path(first, 'v3_thirdparty_objs'))!
	assert os.is_file(reused[0]), reused[0]
}

fn test_native_objects_do_not_depend_on_the_order_of_imports() {
	$if windows {
		return
	}
	compiler := os.find_abs_path_of_executable('cc') or { return }
	old_vtmp := os.getenv_opt('VTMP')
	root := os.join_path(os.real_path(os.vtmp_dir()), 'native_object_order_${os.getpid()}')
	defer {
		if value := old_vtmp {
			os.setenv('VTMP', value, true)
		} else {
			os.unsetenv('VTMP')
		}
		os.rmdir_all(root) or { panic(err) }
	}
	for dir in ['vtmp', 'a', 'b', 'c'] {
		os.mkdir_all(os.join_path(root, dir))!
	}
	os.setenv('VTMP', os.join_path(root, 'vtmp'), true)
	os.write_file(os.join_path(root, 'a', 'a.h'), '#define A 40\n')!
	os.write_file(os.join_path(root, 'b', 'b.h'), '#define B 2\n')!
	os.write_file(os.join_path(root, 'c', 'a.h'), '#define A 30\n')!
	os.write_file(os.join_path(root, 'helper.c'), '#include "a.h"\n#include "b.h"\nint helper(void) { return A + B + X + Y; }\n')!
	object := os.join_path(root, 'helper.o')
	a, b, c := '-I' + os.join_path(root, 'a'), '-I' + os.join_path(root, 'b'), '-I' +
		os.join_path(root, 'c')
	mut objects := []string{}
	mut misses := 0
	for flags in [['-DX=1', '-DY=2', a, b], [b, '-DY=2', a, '-DX=1'], [a, c, b, '-DX=1', '-DY=2'],
		[c, a, b, '-DX=1', '-DY=2']] {
		mut stats := CObjectCacheStats{
			vroot: root
		}
		mut all_flags := flags.clone()
		all_flags << object
		objects << prepare_c_flags_for_link(all_flags, [], [], [], '', '', false, '', [],
			pref.host_target(), compiler, false, root, mut stats)!.last()
		misses += stats.misses
	}
	assert objects[0] == objects[1]
	// The order of folders that have a header of one name tells which of them is included.
	assert objects[2] != objects[3]
	assert misses == 3
}

fn test_c_source_language_flags_preserve_filename_case_and_explicit_languages() {
	flags := ['long C source/my_test_cshim.c', 'native.o', 'cpp_source.C', 'source.cpp']
	expected := ['-x', 'c', flags[0], '-x', 'none', 'native.o', 'cpp_source.C', 'source.cpp']
	assert c_source_language_flags(flags) == expected
	assert c_source_language_flags(expected) == expected
	for option in c_link_operand_options() {
		assert c_source_language_flags([option, 'operand.c']) == [option, 'operand.c']
	}
	for language in ['c', 'c++', 'objective-c', 'objective-c++'] {
		explicit := ['-x', language, 'source.c', 'source.C']
		assert c_source_language_flags(explicit) == explicit
		joined := ['-x${language}', 'source.c', 'source.C']
		assert c_source_language_flags(joined) == joined
	}
	assert c_source_language_flags(['-xc++', 'cpp.c', '-xnone', 'plain.c']) == ['-xc++', 'cpp.c',
		'-xnone', '-x', 'c', 'plain.c', '-x', 'none']
	assert c_source_language_flags(['-Xlinker', '-xc++', 'plain.c']) == ['-Xlinker', '-xc++', '-x',
		'c', 'plain.c', '-x', 'none']
	assert c_source_language_flags(['-x', 'none', 'source.c']) == ['-x', 'none', '-x', 'c', 'source.c',
		'-x', 'none']
	assert c_source_language('source.c', '') == 'c'
	assert c_source_language('source.C', '') == 'c++'
	assert c_source_language('source.c', 'c++') == 'c++'
	assert c_source_language('source.C', 'c') == 'c'
	assert c_flag_is_c_source_file('source.C')
	assert c_link_flags_use_cpp_language(['source.C'])
	assert !c_link_flags_use_cpp_language(['-x', 'c', 'source.C'])
	mut stats := CObjectCacheStats{}
	prepared := prepare_c_flags_for_link(flags.filter(it != 'native.o'), [], [], [], '', '', false, '', [],
		pref.host_target(), 'missing-compiler', false, '', mut stats)!
	mut prepared_expected := expected.filter(it != 'native.o')
	prepared_expected << cpp_runtime_link_flag(pref.host_target())
	assert prepared == prepared_expected
}

fn test_joined_languages_match_separated_driver_decisions() {
	for language in ['c', 'c++', 'objective-c', 'objective-c++', 'none'] {
		joined := ['-x${language}', 'source.c', '-xnone', 'following.c']
		separated := ['-x', language, 'source.c', '-x', 'none', 'following.c']
		assert c_link_flags_use_non_c_language(joined) == c_link_flags_use_non_c_language(separated)
		assert c_link_flags_use_cpp_language(joined) == c_link_flags_use_cpp_language(separated)
		assert c_link_flags_use_objective_c_language(joined) == c_link_flags_use_objective_c_language(separated)
		assert c_flags_need_objective_c(joined) == c_flags_need_objective_c(separated)
		assert c_object_compile_flags(joined) == c_object_compile_flags(separated)
		assert c_dylib_link_flags(joined) == c_dylib_link_flags(separated)
		assert tcc_native_c_source_flags(joined) == tcc_native_c_source_flags(separated)
	}
	assert c_link_flags_use_cpp_language(['-xc++', 'source.c'])
	assert c_link_flags_use_objective_c_language(['-xobjective-c', 'source.c'])
	assert !c_link_flags_use_cpp_language(['-Xlinker', '-xc++', 'source.c'])
	assert !c_flags_need_objective_c(['-Xlinker', '-xobjective-c', 'source.c'])
	assert !c_link_flags_use_cpp_language(['-xc++', '-xnone', 'source.c'])
}

fn test_mingw_links_its_own_runtime_statically_after_the_program_libraries() {
	for c_compiler in ['gcc', 'clang', 'mingw'] {
		for is_shared in [false, true] {
			plan := v_c_compiler_flag_plan(V3CCompilerFlagOptions{
				target_os:     'windows'
				c_compiler:    c_compiler
				is_shared:     is_shared
				dependencies:  ['-lws2_32', 'support.o']
				link_ld_flags: ['-lmylib']
			})
			args := plan.compiler_args('out.exe', ['main.c'], [])
			// The driver adds winpthread and the other runtime libraries after the last
			// argument, where they come from static archives.
			assert args.last() == '-Wl,-Bstatic', c_compiler
			assert ('-Wl,--export-all-symbols' in args) == is_shared, c_compiler
			assert args.index('-lws2_32') < args.index('-Wl,-Bstatic')
			assert args.index('-lmylib') < args.index('-Wl,-Bstatic')
		}
	}
	for options in [
		V3CCompilerFlagOptions{
			target_os:  'windows'
			c_compiler: 'msvc'
		},
		V3CCompilerFlagOptions{
			target_os:  'windows'
			c_compiler: 'tinyc'
			is_tcc:     true
		},
		V3CCompilerFlagOptions{
			target_os:  'windows'
			c_compiler: 'gcc'
			is_o:       true
		},
		V3CCompilerFlagOptions{
			target_os:  'linux'
			c_compiler: 'gcc'
		},
	] {
		plan := v_c_compiler_flag_plan(options)
		assert '-Wl,-Bstatic' !in plan.compiler_args('out', ['main.c'], [])
	}
}

fn v_parallel_cc_test_compiler() string {
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if shared_v3.len > 0 {
		return shared_v3
	}
	return @VEXE
}

fn v_parallel_cc_test_build(source string, output string, extra ...string) os.Result {
	mut flags := ['-parallel-cc', '-showcc']
	flags << extra
	return v_parallel_cc_test_compile(source, output, ...flags)
}

fn v_parallel_cc_test_compile(source string, output string, extra ...string) os.Result {
	mut flags := ['-cc', 'cc']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			flags << ['-gc', 'none']
			$if glibc ? {
				flags << '-glibc'
			}
		}
		if job == 'sanitize-address-clang-without-gc' {
			// These cold builds check C units and their runtime output.
			flags << ['-d', 'no_segfault_handler']
		}
	}
	flags << extra
	flags << ['-nocache', '-o', output, source]
	return cmdexec.run(v_parallel_cc_test_compiler(), flags)
}

fn test_merge_v_parallel_c_units_bounds_and_preserves_source() {
	parts := ['a', 'bb', 'ccc', 'dddd', 'eeeee', 'ffffff']
	merged := merge_v_parallel_c_units(parts, 3)
	assert merged.len == 3
	assert merged.join('') == parts.join('')
	assert merge_v_parallel_c_units(parts, 0) == parts
	assert merge_v_parallel_c_units(parts[..2], 3) == parts[..2]
}

fn test_split_v_parallel_c_source_uses_safe_unit_markers() {
	source := '#include <stdio.h>\n/* V3CACHE_BODY_BEGIN */\n\t/* V3PARALLEL_CC_UNIT */\n/* V3CACHE_MODULE first */\nvoid first(void) { puts("/* V3PARALLEL_CC_UNIT */"); }\n// /* V3PARALLEL_CC_UNIT */ inside a comment\n/* V3PARALLEL_CC_UNIT */\n/* V3CACHE_MODULE second */\nvoid second(void) {}\n/* V3CACHE_BODY_END */\n'
	prefix, units := split_v_parallel_c_source(source, 8) or { panic(err) }
	assert prefix == '#include <stdio.h>\n'
	assert units.len == 2
	assert units[0].contains('void first(void) {')
	assert units[0].contains('puts("/* V3PARALLEL_CC_UNIT */")')
	assert units[0].contains('inside a comment')
	assert units[1].contains('void second(void) {}')
}

fn test_v_parallel_c_cache_source_identity_tracks_generated_content() {
	cache_root := os.join_path(os.vtmp_dir(), 'parallel_cc_identity_test')
	body := 'void body(void) {}\n'
	first := v_parallel_c_cached_source_path(cache_root, body, false)
	assert first == v_parallel_c_cached_source_path(cache_root, body, false)
	assert first != v_parallel_c_cached_source_path(cache_root, body + '// changed\n', false)
	assert first != v_parallel_c_cached_source_path(cache_root, body, true)
}

fn test_v_parallel_c_cached_unit_includes_stable_header_path() {
	header_path := '/cache/headers/shared.h'
	body := 'void body(void) {}\n'
	unit := v_parallel_c_unit_source(header_path, body, false, false)
	assert unit.contains('#include "${header_path}"')
	assert unit.ends_with(body)
	owner := v_parallel_c_unit_source(header_path, body, true, false)
	assert owner.contains('#define V_PARALLEL_CC_OUT_0 1')
	assert !owner.contains('#include "${header_path}"')
	assert !v_parallel_c_unit_source('', body, false, false).contains('#include')
}

fn test_publish_v_parallel_c_cache_object_copies_before_replacing() {
	root := os.join_path(os.vtmp_dir(), 'parallel_cc_publish_test_${os.getpid()}')
	os.rmdir_all(root) or {}
	build_dir := os.join_path_single(root, 'build')
	cache_dir := os.join_path_single(root, 'cache')
	os.mkdir_all(build_dir)!
	os.mkdir_all(cache_dir)!
	defer {
		os.rmdir_all(root) or {}
	}
	local_object := os.join_path_single(build_dir, 'unit.o')
	cache_object := os.join_path_single(cache_dir, 'cached.o')
	os.write_file(local_object, 'complete object')!
	os.write_file(cache_object, 'old object')!
	publish_v_parallel_c_cache_object(local_object, cache_object)!
	assert os.read_file(cache_object)! == 'complete object'
	assert os.read_file(local_object)! == 'complete object'
	assert os.ls(cache_dir)! == ['cached.o']
}

fn test_v_parallel_cc_splits_plain_program_but_keeps_insert_and_test_harness_whole() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v_parallel_cc_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		output := os.join_path_single(root, 'main')
		// The runtime headers shipped with V do not keep a program in one unit.
		os.write_file(source, 'fn twice(value int) int { return value * 2 }\nfn main() { println(twice(21)) }\n')!

		insert_dir := os.join_path_single(root, 'insert')
		os.mkdir_all(insert_dir)!
		insert_source := os.join_path_single(insert_dir, 'main.v')
		header := os.join_path_single(insert_dir, 'implementation.h')
		insert_output := os.join_path_single(insert_dir, 'main')
		os.write_file(header, 'int v_parallel_implementation(void) { return 21; }\n')!
		os.write_file(insert_source, '#insert "@DIR/implementation.h"\n\nfn C.v_parallel_implementation() int\n\nfn twice(value int) int { return value * 2 }\nfn main() { println(twice(C.v_parallel_implementation())) }\n')!

		// A test file also compiles the other V files in its directory.
		harness_dir := os.join_path_single(root, 'harness_test')
		os.mkdir_all(harness_dir)!
		harness_source := os.join_path_single(harness_dir, 'harness_test.v')
		harness_output := os.join_path_single(harness_dir, 'harness')
		os.write_file(harness_source, 'fn twice(value int) int { return value * 2 }\n\nfn test_twice() { assert twice(21) == 42 }\n')!

		plain_job := spawn v_parallel_cc_test_build(source, output)
		insert_job := spawn v_parallel_cc_test_build(insert_source, insert_output)
		harness_build := v_parallel_cc_test_build(harness_source, harness_output)
		plain_build := plain_job.wait()
		insert_build := insert_job.wait()
		assert plain_build.exit_code == 0, plain_build.output
		assert plain_build.output.contains('unit_0.c'), plain_build.output
		assert plain_build.output.contains('unit_1.c'), plain_build.output
		assert !plain_build.output.contains('warning: -parallel-cc'), plain_build.output
		plain_run := cmdexec.run(output, [])
		assert plain_run.exit_code == 0, plain_run.output
		assert plain_run.output.trim_space() == '42'

		assert insert_build.exit_code == 0, insert_build.output
		assert !insert_build.output.contains('unit_0.c'), insert_build.output
		assert insert_build.output.contains('src.c'), insert_build.output
		insert_run := cmdexec.run(insert_output, [])
		assert insert_run.exit_code == 0, insert_run.output
		assert insert_run.output.trim_space() == '42'

		// The harness counters `assert` writes are `static` definitions inside the
		// program body, so a split unit that only references them would not
		// compile. The build has to stay in one translation unit.
		assert harness_build.exit_code == 0, harness_build.output
		assert !harness_build.output.contains('unit_1.c'), harness_build.output
		harness_run := cmdexec.run(harness_output, [])
		assert harness_run.exit_code == 0, harness_run.output
	}
}

fn test_v_parallel_cc_compiles_and_runs_a_split_c_fixture() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v_parallel_cc_fixture_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.c')
		build_dir := os.join_path_single(root, 'build')
		os.mkdir_all(build_dir)!
		output := os.join_path_single(root, 'main')
		// Keep this fixture independent of native includes in the V runtime.
		os.write_file(source, '#include <stdio.h>\nint value(void);\nint twice(int value);\n/* V3CACHE_BODY_BEGIN */\n/* V3PARALLEL_CC_UNIT */\nint value(void) { return 21; }\n/* V3PARALLEL_CC_UNIT */\nint twice(int value) { return value * 2; }\nint main(void) { printf("%d\\n", twice(value())); return 0; }\n/* V3CACHE_BODY_END */\n')!
		plan := V3CCompilerFlagPlan{
			before_inputs: ['-std=gnu11', '-fPIC']
		}
		mut stats := CObjectCacheStats{}
		build := compile_v_parallel_c(source, 'cc', &plan, &plan, []string{}, []string{}, '',
			'', false, build_dir, output, false, false, 2, 2, false, false, pref.host_target(), @VEXEROOT, mut
			stats)
		assert build.exit_code == 0, build.output
		assert os.is_file(os.join_path(build_dir, 'unit_0.c'))
		assert os.is_file(os.join_path(build_dir, 'unit_1.c'))
		assert os.is_file(os.join_path(build_dir, 'unit_2.c'))
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '42'
	}
}

fn test_v_parallel_cc_does_not_shadow_user_parallel_header() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v_parallel_cc_header_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		header := os.join_path_single(root, 'parallel.h')
		output := os.join_path_single(root, 'main')
		os.write_file(header, '#ifndef V3_USER_PARALLEL_H\n#define V3_USER_PARALLEL_H\nstatic inline int v_user_parallel_header_value(void) { return 42; }\n#endif\n')!
		os.write_file(source, '#flag -I @DIR\n#include "parallel.h"\n\nfn C.v_user_parallel_header_value() int\n\nfn main() { println(C.v_user_parallel_header_value()) }\n')!
		showcc_job := spawn v_parallel_cc_test_build(source, output)
		// The fallback is visible without -showcc, but -silent and ordinary builds
		// do not emit a parallel-compilation warning.
		variants := [['-parallel-cc'], ['-parallel-cc', '-silent'], []string{}]
		mut builds := []thread os.Result{}
		for i, flags in variants {
			builds << spawn v_parallel_cc_test_compile(source, '${output}_${i}', ...flags)
		}
		build := showcc_job.wait()
		results := builds.wait()
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_0.c'), build.output
		assert build.output.contains('src.c'), build.output
		included_header := c_include_path(os.real_path(header))
		warning := 'warning: -parallel-cc is falling back to a single C compilation unit: native include "${included_header}" may contain shared state'
		assert build.output.split_into_lines().filter(it.starts_with('warning: -parallel-cc')) == [warning], build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '42'
		for i, result in results {
			flags := variants[i]
			assert result.exit_code == 0, result.output
			if flags == ['-parallel-cc'] {
				assert result.output.split_into_lines().filter(it.starts_with('warning: -parallel-cc')) == [warning], result.output
			} else {
				assert !result.output.contains('warning: -parallel-cc'), result.output
			}
			run := cmdexec.run('${output}_${i}', [])
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == '42'
		}
	}
}

fn test_v_parallel_cc_falls_back_for_native_static_state() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v_parallel_cc_static_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		headers := {
			'v_parallel_next':       'static int v_parallel_state;\nstatic inline int v_parallel_next(void) { return ++v_parallel_state; }\n'
			'v_parallel_local_next': 'static inline int v_parallel_local_next(void) {\n\tstatic int state;\n\treturn ++state;\n}\n'
			'v_parallel_macro_next': '#define DEF(name) \\
	static inline int name(void) { \\
		static int state; \\
		return ++state; \\
	}
DEF(v_parallel_macro_next)
'
		}
		// Keep each header in its own build so every form must trigger fallback on its own.
		mut dirs := []string{}
		for symbol, header in headers {
			dir := os.join_path_single(root, symbol)
			os.mkdir_all(dir)!
			os.write_file(os.join_path_single(dir, 'state.h'), header)!
			os.write_file(os.join_path_single(dir, 'main.v'), '#flag -I @DIR\n#include "state.h"\n\nfn C.${symbol}() int\n\nfn first() int { return C.${symbol}() }\nfn second() int { return C.${symbol}() }\nfn main() { println(first())\nprintln(second()) }\n')!
			dirs << dir
		}
		mut builds := []thread os.Result{}
		for dir in dirs {
			builds << spawn v_parallel_cc_test_build(os.join_path_single(dir, 'main.v'),
				os.join_path_single(dir, 'main'))
		}
		for i, build in builds.wait() {
			symbol := os.base(dirs[i])
			output := os.join_path_single(dirs[i], 'main')
			assert build.exit_code == 0, '${symbol}: ${build.output}'
			assert !build.output.contains('unit_0.c'), '${symbol}: ${build.output}'
			assert build.output.contains('src.c'), '${symbol}: ${build.output}'
			run_result := cmdexec.run(output, [])
			assert run_result.exit_code == 0, '${symbol}: ${run_result.output}'
			assert run_result.output.trim_space() == '1\n2', symbol
		}
	}
}

fn test_v_parallel_cc_falls_back_for_coverage_and_profile_state() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v_parallel_cc_instrumentation_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		os.write_file(source, "println('42')\n")!
		modes := ['coverage', 'profile']
		mut builds := []thread os.Result{}
		for mode in modes {
			output := os.join_path_single(root, 'main_${mode}')
			state_path := os.join_path_single(root, mode)
			option := if mode == 'coverage' { '-coverage' } else { '-profile' }
			builds << spawn v_parallel_cc_test_build(source, output, option, state_path)
		}
		for i, build in builds.wait() {
			mode := modes[i]
			output := os.join_path_single(root, 'main_${mode}')
			state_path := os.join_path_single(root, mode)
			assert build.exit_code == 0, build.output
			assert !build.output.contains('unit_0.c'), build.output
			assert build.output.contains('src.c'), build.output
			run_result := cmdexec.run(output, [])
			assert run_result.exit_code == 0, run_result.output
			assert run_result.output.trim_space() == '42'
			if mode == 'coverage' {
				counter_files := os.walk_ext(state_path, '.csv')
				assert counter_files.len > 0, 'missing coverage counters in ${state_path}: ${os.walk_ext(root, '')}'
				counter_data := os.read_file(counter_files[0])!
				assert counter_data.split_into_lines().any(it.len > 0 && it[0].is_hex_digit())
			} else {
				assert os.is_file(state_path)
				assert os.file_size(state_path) > 0
			}
		}
	}
}

fn source_language_command(compiler string, source string) []string {
	mut args := ['-gc', 'none', '-nocache', '-no-retry-compilation', '-cc', compiler]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-d', 'glibc']
		}
	}
	return [@VEXE, ...args, 'run', source]
}

fn test_native_source_language_flags() {
	root := os.join_path(os.vtmp_dir(), 'v source language ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or { panic(err) } }
	// Windows Clang usually targets the MSVC ABI, so use MinGW gcc there.
	joined := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or { '' }
	mixed := os.find_abs_path_of_executable('gcc') or {
		os.find_abs_path_of_executable('clang') or { '' }
	}
	mut commands := [][]string{}
	joined_ok := joined != '' && link_test_compiles_cpp(joined, root)
	if joined_ok {
		// Keep direct sources and prebuilt objects in separate directories.
		for extension in ['c', 'o'] {
			source := write_joined_cpp_fixture(os.join_path(root, extension), extension)!
			commands << source_language_command(joined, source)
		}
	}
	mixed_ok := if mixed == joined {
		joined_ok
	} else {
		mixed != '' && link_test_compiles_cpp(mixed, root)
	}
	if mixed_ok {
		commands << mixed_source_language_commands(os.join_path(root, 'mixed'), mixed)!
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return cmdexec.run(args[0], args[1..])
	}, workers: 4)
	for i, result in results {
		assert result.exit_code == 0, '${commands[i]}: ${result.output}'
	}
}

fn write_joined_cpp_fixture(root string, extension string) !string {
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'joined_cpp_flag' }\n")!
	// Explicit operator calls keep the C++ runtime dependency even when the optimizer
	// would elide a new-expression followed by delete.
	for name, value in {
		'joined':    128
		'separated': 129
	} {
		os.write_file(os.join_path(root, '${name}.c'), '#include <new>
extern "C" int ${name}_cpp_probe(void) {
	void *p = ::operator new(${value}, std::nothrow);
	if (!p) return -1;
	::operator delete(p);
	return ${value};
}
')!
	}
	os.write_file(os.join_path(root, 'probe.h'), 'int joined_cpp_probe(void);\nint separated_cpp_probe(void);\n')!
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, 'module main

#flag -xc++ "@VMODROOT/joined.${extension}" -xnone
#flag -x c++ "@VMODROOT/separated.${extension}" -xnone
#include "@VMODROOT/probe.h"

fn C.joined_cpp_probe() int
fn C.separated_cpp_probe() int

fn main() {
	assert C.joined_cpp_probe() == 128
	assert C.separated_cpp_probe() == 129
}
')!
	return source
}

fn test_joined_explicit_cpp_language_compiles_c_named_source() {
	compiler := os.find_abs_path_of_executable('clang') or {
		os.find_abs_path_of_executable('gcc') or { return }
	}
	root := os.join_path(os.vtmp_dir(), 'v joined source language ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	if !link_test_compiles_cpp(compiler, root) {
		return
	}
	source := os.join_path(root, 'template.c')
	os.write_file(source, 'template<typename T> T identity(T value) { return value; }\nint main() { return identity(0); }\n')!
	joined := ['-xc++', source]
	separated := ['-x', 'c++', source]
	assert c_source_language_flags(joined) == joined
	assert c_source_language_flags(separated) == separated
	result := cmdexec.run(compiler, ['-fsyntax-only', ...joined])
	assert result.exit_code == 0, result.output
}

fn mixed_source_language_commands(root string, compiler string) ![][]string {
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'c_language_probe' }\n")!
	os.write_file(os.join_path(root, 'my_test_cshim.c'), '#ifdef __cplusplus\n#error expected C language\n#endif\nint probe_is_c_mode(void) { return _Generic(0, int: 101, default: 0); }\n')!
	os.write_file(os.join_path(root, 'my_test_cppshim.C'), 'template<typename T> int cpp_probe(T) { return 202; }\nextern "C" int probe_is_cpp_mode(void) { return cpp_probe(0); }\n')!
	os.write_file(os.join_path(root, 'probe.h'), 'int probe_is_c_mode(void);\nint probe_is_cpp_mode(void);\n')!
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, 'module main\n#flag "@VMODROOT/my_test_cshim.c"\n#flag "@VMODROOT/my_test_cppshim.C"\n#include "@VMODROOT/probe.h"\nfn C.probe_is_c_mode() int\nfn C.probe_is_cpp_mode() int\nfn main() {\n\tassert C.probe_is_c_mode() == 101\n\tassert C.probe_is_cpp_mode() == 202\n}\n')!
	// Simulate a Windows 8.3 alias changing the extension to .C after language
	// selection. C11's _Generic must still reach the compiler in C mode.
	alias := os.join_path(root, 'MY_TES~1.C')
	c_source := os.join_path(root, 'my_test_cshim.c')
	os.cp(c_source, alias)!
	mut args := ['-std=c11', '-fsyntax-only']
	args << c_source_language_flags([c_source]).map(if it == c_source { alias } else { it })
	return [source_language_command(compiler, source), [compiler, ...args]]
}

// The objects that prebuild_c_link_objects builds ahead of the link loop are those that the
// loop reads, with the languages that `-x` flags give their sources.
fn test_c_link_object_jobs_follow_the_language_flags_of_the_link_loop() {
	flags := ['first.o', '-x', 'c++', 'second.o', '-D', 'third.o', '-xc', 'fourth.o', '-lm', 'fifth.o']
	jobs := c_link_object_jobs(flags, 1, 'objective-c')
	assert jobs.map(it.index) == [3, 7, 9]
	assert jobs.map(it.path) == ['second.o', 'fourth.o', 'fifth.o']
	assert jobs.map(it.language) == ['c++', 'c', 'c']
	assert c_link_object_jobs(flags, 0, '').map(it.language) == ['', 'c++', 'c', 'c']
}

// Two threads must not build one object: the lock of an object belongs to the process.
fn test_c_link_object_jobs_list_an_object_once() {
	flags := ['sub/a.o', 'b.o', '-x', 'c', 'sub/a.o', '-x', 'none', 'b.o', 'c.o']
	jobs := c_link_object_jobs(flags, 0, '')
	assert jobs.map(it.path) == ['sub/a.o', 'b.o', 'c.o']
	assert jobs.map(it.index) == [0, 1, 8]
}

// A cold build compiles the native objects of its `#flag` lines ahead of the link loop,
// several at a time, and links what it compiled.
fn test_cold_build_links_the_objects_that_it_compiles_ahead() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'c_link_object_prebuild_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	mut program := 'module main\n'
	for i in 0 .. 4 {
		os.write_file(os.join_path(root, 'part${i}.c'), 'int part${i}(void) { return ${i + 1}; }\n')!
		program += '#flag @DIR/part${i}.o\nfn C.part${i}() int\n'
	}
	program += 'fn main() {\n\tprintln(C.part0() + C.part1() + C.part2() + C.part3())\n}\n'
	source := os.join_path(root, 'main.v')
	os.write_file(source, program)!
	binary := os.join_path(root, 'main')
	mut flags := ['-cc', 'cc', '-v']
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			flags << '-glibc'
		}
	}
	built := cmdexec.run_in_merged_with_env(@VEXE, [...flags, '-o', binary, source], root, {
		'VFLAGS':  ''
		'VJOBS':   '2'
		'VTMP':    os.join_path(root, 'tmp')
		'V3CACHE': os.join_path(root, 'cache')
	})
	assert built.exit_code == 0, built.output
	// The runtime's own objects (the GC helpers) are compiled too.
	misses := built.output.split_into_lines().filter(it.contains('C object cache misses'))
	assert misses.len == 1 && misses[0].all_after('misses').trim_space().int() >= 4, built.output
	assert cmdexec.run(binary, []).output.trim_space() == '10'
}

fn native_environment_keys(compiler string, version os.Result) []string {
	mut stats := CObjectCacheStats{
		compiler_answers: {
			compiler: version
		}
	}
	_, identity := c_object_compiler_identity(compiler, mut stats)
	flags := CObjectFlagPlan{}
	target := pref.host_target()
	return [
		identity,
		c_object_manifest_path('/cache', '/probe.o', compiler, [], target, mut stats),
		c_link_plan_path('/cache', [], &flags, &flags, '', '', false, '', [], target, compiler, false, mut stats),
		c_object_cache_name('/probe.o', compiler, [], [], target, false, mut stats),
		v_cached_object_compile_signature(V3CachedObjectCompiler{}, 'c11', '', '', '', [], false, ''),
	]
}

fn test_native_cache_keys_cover_header_and_toolchain_environment() {
	compiler := os.find_abs_path_of_executable('clang') or { return }
	// Hold the compiler version fixed so only the environment can change the keys.
	version := v_c_compiler_version(compiler, '')
	for name in ['CPATH', 'C_INCLUDE_PATH', 'CPLUS_INCLUDE_PATH', 'OBJC_INCLUDE_PATH', 'INCLUDE',
		'CL', '_CL_', 'WindowsSdkDir', 'WindowsSDKVersion', 'VCToolsInstallDir', 'UCRTVersion'] {
		saved := os.getenv_opt(name)
		os.setenv(name, '/first-sdk', true)
		first := native_environment_keys(compiler, version)
		assert native_environment_keys(compiler, version) == first
		os.setenv(name, '/second-sdk', true)
		second := native_environment_keys(compiler, version)
		for index, key in first {
			assert second[index] != key, '${name}, cache key ${index}'
		}
		$if !windows {
			// Windows removes environment variables when their value is empty.
			os.setenv(name, '', true)
			empty := native_environment_keys(compiler, version)
			os.unsetenv(name)
			unset := native_environment_keys(compiler, version)
			assert empty != unset, name
		}
		if value := saved {
			os.setenv(name, value, true)
		} else {
			os.unsetenv(name)
		}
	}
}

fn test_flag_object_rebuilds_when_header_search_environment_changes() ! {
	$if windows {
		return
	}
	compiler := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'c_object_environment_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// Each search variable needs its own abi.o as well as a separate cache.
	names := ['CPATH', 'C_INCLUDE_PATH']
	for name in names {
		app := os.join_path(root, name)
		probe := os.join_path(app, 'probe')
		os.mkdir_all(probe)!
		os.write_file(os.join_path(app, 'v.mod'), "Module { name: 'app' }\n")!
		os.write_file(os.join_path(app, 'main.v'), 'import probe\nfn main() { println(probe.abi()) }\n')!
		os.write_file(os.join_path(probe, 'probe.c.v'), 'module probe\n#flag @VMODROOT/probe/abi.o\nfn C.probe_abi() int\npub fn abi() int { return C.probe_abi() }\n')!
		os.write_file(os.join_path(probe, 'abi.c'), '#include <probe_config.h>\nint probe_abi(void) { return PROBE_ABI; }\n')!
	}
	for value in [1, 2] {
		sdk := os.join_path(root, 'sdk${value}')
		os.mkdir_all(sdk)!
		os.write_file(os.join_path(sdk, 'probe_config.h'), '#define PROBE_ABI ${value}\n')!
	}
	mut args := ['-cc', compiler]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
		if job == 'sanitize-address-clang-without-gc' {
			args << ['-d', 'no_segfault_handler']
		}
	}
	// Each cache must see the SDK changes in order, but the two caches are independent.
	values := [1, 1, 2, 2, 1]
	results := parallel.amap(names, fn [root, args, values] (name string) []HeaderSearchResult {
		program := os.join_path(root, 'program_${name}')
		app := os.join_path(root, name)
		command := [...args, '-o', program, app]
		mut environment := {
			'VFLAGS':         ''
			'CPATH':          ''
			'C_INCLUDE_PATH': ''
			'VTMP':           os.join_path(root, 'tmp_${name}')
			'V3CACHE':        os.join_path(root, 'cache_${name}')
		}
		mut probes := []HeaderSearchResult{}
		for value in values {
			environment[name] = os.join_path(root, 'sdk${value}')
			build := cmdexec.run_in_merged_with_env(@VEXE, command, @VEXEROOT, environment)
			if build.exit_code != 0 {
				probes << HeaderSearchResult{ build: build }
				break
			}
			probes << HeaderSearchResult{build, cmdexec.run(program, [])}
		}
		return probes
	}, workers: 2)
	for i, probes in results {
		for j, probe in probes {
			assert probe.build.exit_code == 0, probe.build.output
			assert probe.run.exit_code == 0, probe.run.output
			assert probe.run.output.trim_space() == values[j].str(), '${names[i]}: ${probe.run.output}'
		}
		assert probes.len == values.len, names[i]
	}
}

struct HeaderSearchResult {
	build os.Result
	run   os.Result
}

fn test_compile_input_args_are_the_compile_args_without_output_inputs_and_link_options() {
	args := ['-std=gnu11', '-fPIC', '-B/tcc/lib', '-I/tcc/lib/include', '-L/tcc/lib', '-w',
		'-Werror=implicit-function-declaration', '-bt25', '-o', 'out', 'src.c', '/cache/builtin.o',
		'-DGC_THREADS=1', '-I', '/gc/include', '/tcc/lib/libgc.dylib', '-Wl,-rpath,/tcc/lib', '-ldl',
		'-lpthread', '-L', '/usr/local/lib', '-framework', 'Cocoa']
	assert v_tcc_compile_input_args(args, 'src.c') == ['-std=gnu11', '-fPIC', '-B/tcc/lib',
		'-I/tcc/lib/include', '-w', '-Werror=implicit-function-declaration', '-DGC_THREADS=1',
		'-I', '/gc/include']
	// The own headers of TinyCC are joined to its `-B` with the separator of the host.
	tcc_include := os.join_path_single('/tcc/lib', 'include')
	first, system, own := v_tcc_include_dirs(v_tcc_compile_input_args(args, 'src.c'))
	assert first == ['/tcc/lib/include', '/gc/include']
	assert system == []
	assert own == [tcc_include]
	first_only, system_only, own_only := v_tcc_include_dirs(['-B/tcc/lib', '-I/a', '-isystem',
		'/sys', '-isystem/other', '-I', '/b'])
	assert first_only == ['/a', '/b']
	assert system_only == ['/sys', '/other']
	assert own_only == [tcc_include]
}

fn test_has_include_names_are_found() {
	source := '#if __has_include(<wchar.h>)
#include <wchar.h>
#endif
#if defined(__has_include) && __has_include( "local/config.h" )
#endif
#if __has_include_next(<stdint.h>)
#endif
int __has_include_is_not_asked_here;
'
	assert v_has_include_names(source) == ['wchar.h', 'local/config.h', 'stdint.h']
}

fn test_include_directories_of_the_environment_come_after_those_of_the_command() {
	saved := ['CPATH', 'C_INCLUDE_PATH'].map(os.getenv_opt(it))
	defer {
		for i, name in ['CPATH', 'C_INCLUDE_PATH'] {
			if value := saved[i] {
				os.setenv(name, value, true)
			} else {
				os.unsetenv(name)
			}
		}
	}
	os.setenv('CPATH', ['/env/first', '', '/env/second', '/env/first'].join(os.path_delimiter),
		true)
	assert v_environment_dirs('CPATH') == ['/env/first', '/env/second']
	os.unsetenv('CPATH')
	assert v_environment_dirs('CPATH') == []
	// A relative directory is joined to the build directory with the separator of the host.
	assert v_tcc_absolute_include_dirs(['/a', 'inc', '../shared', '/a'], '/build/dir') == [
		'/a',
		os.norm_path('/build/dir/inc'),
		os.norm_path('/build/shared'),
	]
	// TinyCC searches the directories of `-I`, of CPATH, of `-isystem`, of
	// C_INCLUDE_PATH and its own, in that order, and then those of the system.
	os.setenv('CPATH', '/env/cpath', true)
	os.setenv('C_INCLUDE_PATH', '/env/c_include', true)
	manager := modulecache.new_manager(os.join_path(os.vtmp_dir(), 'v_driver_tcc_search_${os.getpid()}'),
		'salt', false, '', '')
	search := v_tcc_include_search(&manager, '/nonexistent/tcc', ['-B/tcc/lib', '-isystem', '/sys',
		'-I/option'], '/build/dir')
	assert search.dirs == ['/option', '/env/cpath', '/sys', '/env/c_include',
		os.join_path_single('/tcc/lib', 'include')]
	assert search.frameworks == []
	assert search.absent == []
}

fn test_missing_native_library_checks_only_positional_library_files() {
	root := os.join_path(os.vtmp_dir(), 'v native library flags ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	for suffix in ['.a', '.so', '.so.1', '.dylib', '.dll', '.lib', '.tbd'] {
		path := os.join_path(root, 'native' + suffix)
		assert v_missing_c_link_library([path], false) or { '' } == path
		for option in ['-I', '-L', '-F', '-D', '-U', '-include', '-isystem', '-isysroot', '-o',
			'-x', '-l', '-Xlinker'] {
			assert v_missing_c_link_library([option, path], false) == none
		}
		for prefix in ['-I', '-L', '-DNAME=', '-Wl,'] {
			assert v_missing_c_link_library([prefix + path], false) == none
		}
		os.write_file(path, 'existing library')!
		assert v_missing_c_link_library([path], false) == none
	}
	assert v_missing_c_link_library(['-lmissing', '-Lmissing', 'missing.c', 'missing.o'], false) == none
}

fn test_native_library_checks_preserve_msvc_names_and_options() {
	assert v_missing_c_link_library(['kernel32.lib'], true) == none
	assert v_missing_c_link_library(['kernel32.lib'], false) == none
	assert v_missing_c_link_library(['/OUT:program.dll', '/Iinclude.lib'], true) == none
	assert v_missing_c_link_library(['C:/v/missing.lib'], true) or { '' } == 'C:/v/missing.lib'
}

fn test_missing_native_library_reports_the_required_file() {
	root := os.join_path(os.vtmp_dir(), 'v missing native library ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	source := os.join_path(root, 'main.c.v')
	output := os.join_path(root, 'main' + $if windows { '.exe' } $else { '' })
	os.write_file(source, 'module main\n#flag "@DIR/libmissing.a"\nfn main() {}\n')!
	// Keep the option probes independent of the source-level #flag.
	option_source := os.join_path(root, 'options.c.v')
	os.write_file(option_source, 'module main\nfn main() {}\n')!
	compiler := $if windows { 'gcc' } $else { 'cc' }
	// Only linking needs the library. Give each output mode its own path.
	generated_c := os.join_path(root, 'generated.c')
	generated_object := os.join_path(root, 'object.o')
	c_job := spawn cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-o', generated_c, source])
	object_job := spawn cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-cc', compiler, '-o',
		generated_object, source])
	missing := os.join_path(root, 'another missing.a')
	mut jobs := []thread os.Result{}
	for i, option in ['-cflags', '-ldflags', 'CFLAGS'] {
		target := os.join_path(root, 'missing_${i}' + $if windows { '.exe' } $else { '' })
		mut args := ['-nocache', '-gc', 'none', '-cc', compiler, '-o', target]
		mut environment := {
			'VFLAGS':  ''
			'VOSARGS': ''
		}
		if option == 'CFLAGS' {
			environment['CFLAGS'] = '"${missing}"'
		} else {
			args << [option, '"${missing}"']
		}
		args << option_source
		jobs << spawn cmdexec.run_in_merged_with_env(@VEXE, args, root, environment)
	}
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', '-cc', compiler,
		'-o', output, source], root, {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	generated := c_job.wait()
	object := object_job.wait()
	failures := jobs.wait()
	assert result.exit_code == 1, result.output
	assert result.output.contains('C library file `'), result.output
	assert result.output.contains('libmissing.a` was not found.'), result.output
	assert result.output.contains('Build or restore this native library'), result.output
	assert !os.exists(output)
	assert generated.exit_code == 0, generated.output
	assert os.is_file(generated_c)
	assert object.exit_code == 0, object.output
	assert os.is_file(generated_object)
	for failed in failures {
		assert failed.exit_code == 1, failed.output
		assert failed.output.contains('C library file `${missing}` was not found.'), failed.output
	}
}

// The steps the driver takes after the link are shown with `-showcc` and `-v`, with the same
// `  > ` prefix as the compiler command line.

fn test_step_lines_use_the_prefix_of_the_compiler_command() {
	assert post_link_step_line('mv a b') == '  > mv a b'
}

fn test_the_move_step_names_both_files() {
	assert post_link_move_step('/t/.p.tmp', '/t/p') == 'mv /t/.p.tmp /t/p'
}

fn test_macos_steps_are_the_commands_that_are_run() {
	assert macos_codesign_step('/t/p') == 'codesign -f -s - /t/p'
	assert macos_in_process_codesign_step('/t/p').contains('codesign -f -s - /t/p')
	assert macos_dsym_step('/usr/bin/dsymutil', '/t/p', '/t/p.dSYM') == '/usr/bin/dsymutil /t/p -o /t/p.dSYM'
	assert macos_dsym_move_step('/t/.p.dSYM', '/t/p.dSYM') == 'mv /t/.p.dSYM /t/p.dSYM'
}

fn test_windows_manifest_step_names_the_sidecar_and_the_action() {
	assert windows_manifest_step('C:/t/p.exe', .write).starts_with('write C:/t/p.exe.manifest')
	assert windows_manifest_step('C:/t/p.exe', .remove_for_msvc).starts_with('rm C:/t/p.exe.manifest')
	assert windows_manifest_step('C:/t/p.exe', .remove_for_msvc).contains('MSVC')
	embedded := windows_manifest_step('C:/t/p.exe', .remove_for_embedded)
	assert embedded.starts_with('rm C:/t/p.exe.manifest')
	assert embedded.contains('embeds a manifest')
}

// shown_path is `path` the way a step line shows it: every argument of a step goes through
// cmdexec.display, which quotes one that has a space or another character a shell reads.
fn shown_path(path string) string {
	return cmdexec.display('mv', [path]).all_after('mv ')
}

// move_lines_to returns the lines of a build's output that show a move to `target`.
fn move_lines_to(output string, target string) []string {
	return output.split_into_lines().filter(it.starts_with('  > mv ')
		&& it.ends_with(' ' + shown_path(target)))
}

fn test_a_path_is_matched_the_way_it_is_shown() {
	assert shown_path('/t/p') == '/t/p'
	spaced := shown_path('/t dir/p')
	assert spaced != '/t dir/p' && spaced.contains('/t dir/p'), spaced
	output := '  > cc -o out src.c\n  > mv ${shown_path('/t dir/.p.tmp')} ${spaced}\n'
	assert move_lines_to(output, '/t dir/p').len == 1
	assert move_lines_to(output, '/t dir/other').len == 0
}

// fastc_unavailable says why this compiler or this host cannot build with FastC, or '' when the
// failure is something else. A compiler built with `-d skip_fastc` has no FastC, and the TinyCC
// path needs the bundled TinyCC.
fn fastc_unavailable(output string) string {
	if output.contains('fastc support is not compiled into this v3 executable') {
		return 'FastC is not compiled into this compiler'
	}
	if output.contains('fastc requires the bundled TinyCC executable') {
		return 'the bundled TinyCC is not here'
	}
	return ''
}

struct PostLinkBuild {
	flags  []string
	source string
	cwd    string
	output string
}

// Every path that puts the output in place reports its move: the C backend, FastC with TinyCC and
// FastC with Clang each return their own result, and the Clang one used to leave the step out.
fn test_showcc_prints_the_move_that_puts_the_output_in_place() {
	// The directory has a space in its name, so the move is shown with quoted paths; a plain
	// path is checked at the end. The temporary directory itself may have a space as well.
	root := os.join_path(os.vtmp_dir(), 'post link steps ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("linked") }')!
	suffix := $if windows { '.exe' } $else { '' }
	mut toolchains := [[]string{}]
	$if !windows {
		toolchains << ['-b', 'fastc']
		if os.exists_in_system_path('clang') {
			toolchains << ['-b', 'fastc', '-cc', 'clang']
		} else {
			println('not run: -b fastc -cc clang (no clang on PATH)')
		}
	}
	// A path with nothing to quote is shown as it is.
	plain_root := os.join_path(root, 'plain')
	os.mkdir_all(plain_root)!
	plain_source := os.join_path(plain_root, 'main.v')
	os.write_file(plain_source, 'fn main() { println("linked") }')!
	plain_name := 'plain_program' + suffix
	flags := ['-showcc', '-v']
	mut builds := []PostLinkBuild{}
	for index, toolchain in toolchains {
		for flag in flags {
			executable := os.join_path(root, 'program_${index}${flag}${suffix}')
			builds << PostLinkBuild{
				output: executable
				flags:  [...toolchain, flag]
				source: source
			}
		}
	}
	plain_index := builds.len
	builds << PostLinkBuild{
		flags:  ['-showcc']
		output: plain_name
		source: 'main.v'
		cwd:    plain_root
	}
	builds << PostLinkBuild{
		output: os.join_path(root, 'quiet' + suffix)
		source: source
	}
	results := parallel.amap(builds, fn (build PostLinkBuild) os.Result {
		return cmdexec.run_in_merged(@VEXE, [...build.flags, '-gc', 'none', '-nocache', '-o',
			build.output, build.source], build.cwd)
	}, workers: 4)
	mut ran := []string{}
	for index, toolchain in toolchains {
		name := if toolchain.len == 0 { 'the C backend' } else { toolchain.join(' ') }
		for i, flag in flags {
			job := index * flags.len + i
			result := results[job]
			executable := builds[job].output
			if result.exit_code != 0 && toolchain.len > 0 {
				why := fastc_unavailable(result.output)
				if why != '' {
					println('not run: ${name} (${why})')
					break
				}
			}
			assert result.exit_code == 0, '${name} ${flag}:\n${result.output}'
			lines := result.output.split_into_lines()
			assert shown_path(executable) != executable, 'the path has nothing to quote: ${executable}'
			mv_lines := move_lines_to(result.output, executable)
			assert mv_lines.len == 1, '${name} ${flag}: expected one move line, got ${mv_lines}\n${result.output}'
			// It comes after the line of the compiler that made the file.
			compile_at := lines.index(lines.filter(it.starts_with('  > ') && !it.starts_with('  > mv '))[0])
			assert lines.index(mv_lines[0]) > compile_at, '${name} ${flag}'
			ran << '${name} ${flag}'
		}
	}
	// The C backend is never passed over, so a run in which nothing was checked cannot pass.
	assert ran.contains('the C backend -showcc')
	assert ran.contains('the C backend -v')
	checked := ran.join(', ')
	println('checked: ${checked}')
	plain := results[plain_index]
	quiet := results.last()
	assert plain.exit_code == 0, plain.output
	plain_moves := plain.output.split_into_lines().filter(it.starts_with('  > mv ')
		&& it.ends_with(' ${plain_name}'))
	assert plain_moves.len == 1, plain.output
	// Without the flags the build says nothing of it.
	assert quiet.exit_code == 0, quiet.output
	assert !quiet.output.contains('  > '), quiet.output
}

fn test_tcc_dependency_scan_tracks_native_helper_headers() {
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(tcc) {
		return
	}
	if cmdexec.run(tcc, ['-v']).exit_code != 0 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'tcc_native_dependencies_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	header := os.join_path(root, 'helper.h')
	source := os.join_path(root, 'helper.c')
	os.write_file(header, '#define HELPER_VALUE 42\n')!
	os.write_file(source, '#include "helper.h"\nint helper(void) { return HELPER_VALUE; }\n')!
	deps := c_object_dependencies(tcc, [], source)
	assert !deps.used_fallback
	// TinyCC on Windows names a quoted include by the directory of its includer
	// with `/` separators (`D:/dir/helper.h`), so compare real paths.
	files := deps.files.map(os.real_path(it))
	assert os.real_path(source) in files, deps.files.str()
	assert os.real_path(header) in files, deps.files.str()
}

fn test_macos_tcc_accepts_generated_c_objects_but_rejects_foreign_objects() {
	root := os.join_path(os.vtmp_dir(), 'tcc_object_provenance_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'helper.c')
	request := os.join_path(root, 'helper.o')
	resolved := [os.join_path(root, 'cache', 'helper_content_hash.o')]
	os.write_file(source, 'int helper(void) { return 42; }\n')!
	assert !v_tcc_link_has_incompatible_objects(resolved, [request], '/tools/tcc.exe')
	assert v_tcc_link_has_incompatible_objects(resolved, [request], 'clang')
	assert v_tcc_link_has_incompatible_objects(resolved, [], '/tools/tcc.exe')
	os.write_file(request, 'prebuilt object')!
	assert v_tcc_link_has_incompatible_objects(resolved, [request], '/tools/tcc.exe')
}

fn test_macos_tcc_counts_bare_c_inputs_beside_generated_objects() ! {
	root := os.join_path(os.vtmp_dir(), 'tcc_mixed_inputs_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'helper.c')
	request := os.join_path(root, 'helper.o')
	os.write_file(source, 'int helper(void) { return 42; }\n')!
	tcc := '/tools/tcc.exe'
	resolved := ['cached_helper.o', 'cached_shim.o']
	assert !v_tcc_link_has_incompatible_objects(resolved, [request, 'shim.c'], tcc)
	assert v_tcc_link_has_incompatible_objects(resolved, [request, 'shim.cpp'], tcc)
	assert v_tcc_link_has_incompatible_objects(resolved, [request, '-include', 'shim.c'], tcc)
	assert v_tcc_link_has_incompatible_objects(resolved, [request, 'shim.c'], 'clang')
	os.write_file(request, 'prebuilt object')!
	assert v_tcc_link_has_incompatible_objects(resolved, [request, 'shim.c'], tcc)
}

fn native_inputs_of(a &flat.FlatAst, user_c_flags []string) cgen.CacheNativeInputs {
	return cgen.cache_native_inputs(a, @VEXEROOT, pref.host_target(), user_c_flags, map[string]string{},
		map[string]bool{})
}

fn test_user_native_inputs_require_a_compiler_dependency_manifest() {
	mut a := flat.FlatAst.new()
	assert native_inputs_of(&a, []string{}).user_supplied == ''
	assert native_inputs_of(&a, ['-include', 'native.h']).user_supplied == 'native.h'
	for directive in ['include', 'insert', 'preinclude', 'postinclude'] {
		mut included := flat.FlatAst.new()
		included.add_val(.file, '/project/main.v')
		included.add_node(flat.Node{ kind: .directive, value: directive, typ: flat.source_type_id('"native.h"') })
		assert native_inputs_of(&included, []string{}).user_supplied == '"native.h"'
	}
	for flags in [['-I', '/project/include'], ['-I/project/include'], ['-isystem/project/include'],
		['-include=/project/forced.h'], ['/project/native.o'], ['@/project/c_flags.rsp']] {
		assert native_inputs_of(&a, flags).user_supplied != '', flags.str()
	}
	mut flagged := flat.FlatAst.new()
	flagged.add_val(.file, '/project/main.v')
	flagged.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-I /project/include') })
	assert native_inputs_of(&flagged, []string{}).user_supplied == '/project/include'
	mut packaged := flat.FlatAst.new()
	packaged.add_val(.file, '/project/main.v')
	packaged.add_node(flat.Node{ kind: .directive, value: 'pkgconfig', typ: flat.source_type_id('sdl2') })
	assert native_inputs_of(&packaged, []string{}).user_supplied == '#pkgconfig sdl2'
}

fn test_shipped_and_system_native_inputs_keep_the_caches() {
	helper := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v', 'flat', 'flat_payload_helpers.h'))
	mut a := flat.FlatAst.new()
	a.add_val(.file, '/project/main.v')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('<stddef.h>') })
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"@VEXEROOT/vlib/v/flat/flat_payload_helpers.h"') })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-I @VEXEROOT/thirdparty/stdatomic/nix -lm -DV_NATIVE_TEST=1') })
	// A module shipped with V may leave a header to the C compiler's search path.
	a.add_val(.file, os.join_path(@VEXEROOT, 'vlib', 'os', 'os.c.v'))
	a.add_val(.module_decl, 'os')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"not_shipped_system_header.h"') })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-I/opt/native/include') })
	inputs := native_inputs_of(&a, ['-g', '-O2', '-D GC_THREADS=1', '-lm'])
	assert inputs.user_supplied == ''
	assert inputs.module_inputs['main'] == [helper]
	assert 'os' !in inputs.module_inputs
}

fn test_parallel_c_generation_leaves_native_header_ownership_to_c_compiler() {
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "not_present/native.h"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	header, reason := v_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "not_present/native.h" may contain shared state'
	assert header.contains('#include "not_present/native.h"')
	root := os.join_path(os.vtmp_dir(), 'parallel_user_header_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	user_header := os.join_path(root, 'native.h')
	os.write_file(user_header, 'static inline int native_value(void) { return 1; }\n')!
	user_prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${user_header}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	_, user_reason := v_parallel_c_declaration_header(user_prefix, @VEXEROOT)
	assert user_reason == 'native include "${user_header}" may contain shared state'
}

fn test_parallel_c_generation_keeps_stateless_interfaces() {
	for path in v_parallel_c_stateless_headers {
		helper := os.join_path(@VEXEROOT, path)
		assert os.is_file(helper), path
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		header, reason := v_parallel_c_declaration_header(prefix, @VEXEROOT)
		assert reason == ''
		assert header.contains('#include "${helper}"')
		assert !header.contains('static'), path
		// A Windows path can separate its parts with `\`, as `D:\v\vlib\os/fd_poll.h`.
		windows_spelling := prefix.replace(helper, helper.replace('/', '\\'))
		_, windows_reason := v_parallel_c_declaration_header(windows_spelling, @VEXEROOT)
		assert windows_reason == ''
	}
}

fn test_parallel_c_stateless_headers_have_no_static_storage() ! {
	mut paths := v_parallel_c_stateless_headers.clone()
	// native_object_cache.h includes this file.
	paths << 'vlib/v/driver/native_object_cache_impl.c'
	for path in paths {
		source := os.read_file(os.join_path(@VEXEROOT, path))!
		variables, complete := modulecache.c_source_static_variable_identifiers(source)
		assert complete, path
		assert variables.len == 0, '${path}: ${variables.keys()}'
		assert !modulecache.c_source_replicated_function_has_static_storage(source), path
	}
}

fn test_parallel_c_stateless_headers_belong_to_this_v_directory() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'parallel_stateless_${os.getpid()}_${time.now().unix_nano()}')
	real_root := os.join_path(root, 'real')
	other_root := os.join_path(root, 'other')
	defer {
		os.rmdir_all(root) or {}
	}
	for dir in [real_root, other_root] {
		os.mkdir_all(os.join_path(dir, 'vlib', 'os'))!
		os.write_file(os.join_path(dir, 'vlib', 'os', 'fd_poll.h'), '')!
	}
	header := '"' + c_include_path(os.join_path(real_root, 'vlib', 'os', 'fd_poll.h')) + '"'
	assert v_parallel_c_stateless_include(header, real_root)
	assert !v_parallel_c_stateless_include(header, other_root)
	assert !v_parallel_c_stateless_include('"vlib/os/fd_poll.h"', real_root)
	assert !v_parallel_c_stateless_include('NATIVE_HEADER', real_root)
	$if !windows {
		// `@DIR` can resolve a symlink that the path of the V executable keeps.
		link := os.join_path(root, 'link')
		os.symlink(real_root, link)!
		assert v_parallel_c_stateless_include(header, link)
		assert v_parallel_c_stateless_include('"' + os.join_path(link, 'vlib', 'os', 'fd_poll.h') + '"', real_root)
	}
}

fn test_parallel_c_generation_reports_first_opaque_include() {
	prefix := '#include "outside_native_directives.h"\n/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include <stdio.h>\n# include "first.h"\n#include "second.h"\nstatic int native_state;\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
	header, reason := v_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "first.h" may contain shared state'
	assert header.contains('# include "first.h"')
	assert header.contains('#include "second.h"')
}

fn test_parallel_c_generation_names_spaced_and_macro_includes() {
	for argument in ['"native.h"', 'NATIVE_HEADER'] {
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n  # \tinclude\t${argument}\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		_, reason := v_parallel_c_declaration_header(prefix, @VEXEROOT)
		assert reason == 'native include ${argument} may contain shared state'
	}
}

fn test_parallel_c_generation_allows_angle_includes() {
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include <stdio.h>\n# include <stdint.h>\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	header, reason := v_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == ''
	assert header.contains('#include <stdio.h>')
	assert header.contains('# include <stdint.h>')
}

fn test_parallel_c_generation_explains_native_static_state() {
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\nstatic int native_state;\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
	_, reason := v_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native C declarations may contain shared state'
}

fn test_parallel_c_generation_keeps_shipped_headers_opaque() {
	helper := os.join_path(@VEXEROOT, 'vlib', 'v', 'flat', 'flat_payload_helpers.h')
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n#include <stdio.h>\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	header, reason := v_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "${helper}" may contain shared state'
	assert header.contains('#include "${helper}"')
	assert !header.contains('v_flat_payload_ptr_get')
	assert header.contains('#include <stdio.h>')
}

fn preprocess_native_signal_probes(root string, cases []string) ![]string {
	mut inputs := []string{cap: cases.len}
	for index, code in cases {
		path := os.join_path(root, 'signal_probe_${index}.c')
		os.write_file(path, 'signal_probe_begin_${index}\n${code}\nsignal_probe_end_${index}\n')!
		inputs << path
	}
	result := cmdexec.run('cc', ['-E', '-P', '-x', 'c', ...inputs])
	assert result.exit_code == 0, result.output
	mut outputs := []string{cap: cases.len}
	for index in 0 .. cases.len {
		begin := 'signal_probe_begin_${index}\n'
		end := '\nsignal_probe_end_${index}'
		assert result.output.contains(begin), result.output
		output := result.output.all_after(begin)
		assert output.contains(end), result.output
		outputs << output.all_before(end)
	}
	return outputs
}

fn test_parallel_c_generation_keeps_segfault_handler_state_in_owner() ! {
	$if bsd || linux {
		helper := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_nix.h')
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		header, reason := v_parallel_c_declaration_header(prefix, @VEXEROOT)
		assert reason == 'native include "${helper}" may contain shared state'
		assert header.contains('#include "${helper}"')
		root := os.join_path(os.vtmp_dir(), 'parallel_segfault_header_${os.getpid()}_${time.now().unix_nano()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		linkage_cleanup := '\n#if defined(V_SEGFAULT_HANDLER_INSTALL_LINKAGE) || defined(V_SEGFAULT_HANDLER_SCOPE)\n#error leaked installer linkage macro\n#endif\n'
		runtime_header := '#include "${helper}"\n' + linkage_cleanup
		// Body units get a declaration, the owner keeps the handler state,
		// and the standalone translation unit retains internal linkage.
		outputs := preprocess_native_signal_probes(root, [
			'#define V_PARALLEL_CC 1\n' + header + linkage_cleanup,
			'#define V_PARALLEL_CC 1\n#define V_PARALLEL_CC_OUT_0 1\n' + runtime_header,
			runtime_header,
		])!
		non_owner := outputs[0]
		assert non_owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv);'), non_owner
		assert !non_owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), non_owner
		for name in ['v_segfault_fallback', 'v_segfault_previous', 'v_segfault_previous_consumed',
			'v_segfault_signal_handler'] {
			assert !non_owner.contains(name), non_owner
		}
		owner := outputs[1]
		assert owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), owner
		assert !owner.contains('static void v_install_segfault_handler('), owner
		for name in ['v_segfault_fallback', 'v_segfault_previous', 'v_segfault_previous_consumed'] {
			assert owner.contains(name), owner
		}
		monolithic := outputs[2]
		assert monolithic.contains('static void v_install_segfault_handler('), monolithic
	}
}

fn test_parallel_c_generation_splits_with_the_segfault_handler() {
	helper := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_nix.h')
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
	header, reason := v_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "${helper}" may contain shared state'
	assert header.contains('#include "${helper}"')
	assert !header.contains('void v_install_segfault_handler(void* fallback, void* main_argv);')
}

fn test_native_dependency_list_uses_compiler_manifest_without_reading_headers() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native_manifest_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	header := os.join_path(root, 'native.h')
	nested := os.join_path(root, 'nested.h')
	os.write_file(header, '#include "nested.h"\n')!
	os.write_file(nested, '#define VALUE 3\n')!
	os.chmod(header, 0o000)!
	os.chmod(nested, 0o000)!
	defer {
		os.chmod(header, 0o644) or {}
		os.chmod(nested, 0o644) or {}
		os.rmdir_all(root) or { panic(err) }
	}
	compiler := os.join_path(root, 'cc')
	manifest := 'v3cache: ${os.quoted_path(header)} ${os.quoted_path(nested)}'
	os.write_file(compiler, '#!/bin/sh\nfor input do dependency_source="$input"; done\nprintf "%s \'%s\'\\n" ${os.quoted_path(manifest)} "$dependency_source"\n')!
	os.chmod(compiler, 0o755)!
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'main.c.v'))
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"@DIR/native.h"') })
	prefs := pref.new_preferences()
	mut expected := [header, nested].map(os.real_path(it))
	expected.sort()
	assert native_build_input_paths(&a, prefs, []string{}, compiler) == expected
	empty := flat.FlatAst.new()
	assert native_build_input_paths(&empty, prefs, ['-include', header], compiler) == expected
}

fn test_cached_signal_header_has_one_owner_with_shared_program_declarations() ! {
	$if bsd || linux {
		header := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_nix.h')
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${header}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		owner_source := v_cached_c_unit_source(prefix, true)
		declarations := v_cached_c_unit_source(modulecache.declaration_header(prefix), false)
		body := 'void (*cached_installer(void))(void*, void*);\nint main(void) { return cached_installer() != v_install_segfault_handler; }\n'
		tcc_declarations := tcc_cached_main_source(declarations, body)
		root := os.join_path(os.vtmp_dir(), 'cached_signal_header_${os.getpid()}_${time.now().unix_nano()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		owner_path := os.join_path(root, 'owner.c')
		cached_path := os.join_path(root, 'cached.c')
		declarations_path := os.join_path(root, 'tcc_declarations.h')
		body_path := os.join_path(root, 'body.c')
		incremental_path := os.join_path(root, 'incremental.c')
		os.write_file(owner_path, owner_source)!
		cached_source := v_cached_c_unit_source(prefix + 'void (*cached_installer(void))(void*, void*) { return v_install_segfault_handler; }\n',
			false)
		os.write_file(cached_path, cached_source)!
		os.write_file(declarations_path, tcc_declarations)!
		os.write_file(body_path, body)!
		incremental_source := v_incremental_main_source(declarations_path, tcc_declarations, body)
		os.write_file(incremental_path, incremental_source)!
		// A cached combined source may later be split for parallel compilation.
		// The owner prelude copied into its declaration header cannot promote a body unit.
		parallel_header, reason := v_parallel_c_declaration_header(owner_source,
			@VEXEROOT)
		assert reason == 'native include "${header}" may contain shared state'
		parallel_header_path := os.join_path(root, 'parallel.h')
		os.write_file(parallel_header_path, parallel_header)!
		parallel_source := v_parallel_c_unit_source(parallel_header_path, body, false, false)
		// An inherited owner flag must leave cached headers as declarations.
		inherited_owner := '#define V_PARALLEL_CC_OUT_0 1\n'
		outputs := preprocess_native_signal_probes(root, [
			inherited_owner + cached_source,
			inherited_owner + tcc_declarations,
			inherited_owner + incremental_source,
			parallel_source,
			owner_source,
		])!
		for index, label in ['cached', 'declarations', 'incremental', 'parallel'] {
			preprocessed := outputs[index]
			assert preprocessed.contains('void v_install_segfault_handler('), preprocessed
			for name in ['v_segfault_fallback', 'v_segfault_previous', 'v_segfault_previous_consumed',
				'v_segfault_signal_handler'] {
				assert !preprocessed.contains(name), '${label}: ${preprocessed}'
			}
			assert !preprocessed.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), preprocessed
		}
		owner := outputs[4]
		assert owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), owner
		assert !owner.contains('static void v_install_segfault_handler('), owner
		// Cached modules and incremental/TCC-style bodies resolve the same installer
		// from the physical program-prefix owner, without a second definition.
		binary := os.join_path(root, 'linked')
		linked := cmdexec.run('cc', ['-o', binary, owner_path, cached_path, incremental_path,
			...v_default_linker_flags(pref.host_target().os, false)])
		assert linked.exit_code == 0, linked.output
		assert cmdexec.run(binary, []string{}).exit_code == 0
	}
}

fn test_only_declaration_headers_are_replicated_into_cached_objects() {
	assert modulecache.c_source_is_replicable('#include <stdio.h>\ntypedef struct { int x; } Foo;\nint foo_get(Foo *f);\nextern int foo_count;\nstatic inline int foo_one(void) { return 1; }\n')
	// A macro such as `GC_API` supplies the `extern` of a plain declaration, and
	// the linker merges weak definitions.
	assert modulecache.c_source_is_replicable('GC_API int GC_count;\n__attribute__ ((weak)) GC_API void GC_noop(void *p) { (void)p; }\n')
	assert !modulecache.c_source_is_replicable('int foo_get(void) { return 1; }\n')
	assert !modulecache.c_source_is_replicable('int foo_count = 0;\n')
	assert !modulecache.c_source_is_replicable('static int foo_count;\n')
	assert !modulecache.c_source_is_replicable('static inline int foo_next(void) {\n\tstatic int n;\n\treturn ++n;\n}\n')
	// Each cached object would get its own copy of a file-scope static object,
	// whatever its initializer or declarator looks like.
	assert !modulecache.c_source_is_replicable('static uint64_t foo_count = UINT64_C(0);\n')
	assert !modulecache.c_source_is_replicable('static int foo_count = FOO(1);\n')
	assert !modulecache.c_source_is_replicable('static int foo_size = sizeof(int);\n')
	assert !modulecache.c_source_is_replicable('static void (*foo_callback)(void);\n')
	assert !modulecache.c_source_is_replicable('static void (*foo_callback)(void) = 0;\n')
	assert !modulecache.c_source_is_replicable('static char foo_buf[sizeof(int)];\n')
	assert !modulecache.c_source_is_replicable('static int foo_counters[FOO(1)];\n')
	assert modulecache.c_source_is_replicable('static int foo_helper(int x);\n')
	assert modulecache.c_source_is_replicable('static int foo_helper(int a[sizeof(int)]);\n')
}

fn test_incremental_program_keeps_one_owner_for_cached_and_new_literals() ! {
	root := os.join_path(os.vtmp_dir(), 'incremental_literal_owner_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	declarations := 'typedef struct { const char* str; int len; int literal; } string;\nstatic const string _v_lit_cached = {"cached", 6, 1};\nstatic inline int cached_length(void) { return _v_lit_cached.len; }\n'
	declarations_path := os.join_path(root, 'declarations.h')
	os.write_file(declarations_path, declarations)!
	mut binaries := []string{}
	for length in [3, 7] {
		// Inline prefix code must keep its storage before the body, while each
		// edited body owns its new literal. The cached source remains reusable.
		body := 'static const string _v_lit_cached = {"cached", 6, 1};\nstatic const string _v_lit_new = {"new", ${length}, 1};\nint main(void) { return cached_length() != 6 || _v_lit_cached.len != 6 || _v_lit_new.len != ${length}; }\n'
		combined := v_incremental_main_source(declarations_path, declarations, body)
		assert !combined.contains('static const string _v_lit_cached =')
		assert combined.contains('static const string _v_lit_new =')
		assert os.read_file(declarations_path)! == declarations
		binary := os.join_path(root, 'main_${length}')
		os.write_file(binary + '.c', combined)!
		binaries << binary
	}
	// A Windows host has no `cc`; its C compiler is the MinGW gcc.
	compiler := $if windows { 'gcc' } $else { 'cc' }
	builds := parallel.amap(binaries, fn [compiler] (binary string) os.Result {
		return cmdexec.run(compiler, ['-std=c11', '-Werror', '-o', binary, binary + '.c'])
	}, workers: 2)
	for i, compiled in builds {
		assert compiled.exit_code == 0, compiled.output
		assert cmdexec.run(binaries[i], []string{}).exit_code == 0
	}
}

fn test_heap_guard_keeps_ordinary_module_caching_without_header_inspection() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(@VEXEROOT, 'vlib', 'builtin', 'builtin.c.v'))
	a.add_val(.module_decl, 'builtin')
	a.add_node(flat.Node{ kind: .directive, value: 'insert', typ: flat.source_type_id('"@VEXEROOT/vlib/builtin/track_heap_checks.h"') })
	inputs := native_inputs_of(&a, []string{})
	guard := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'builtin', 'track_heap_checks.h'))
	assert guard in inputs.module_inputs['builtin']
	assert !inputs.native_paths[guard]
	closure := v_native_input_closure(&inputs)
	assert closure.unassignable == ''
	assert guard in closure.inputs['builtin']
}

// native_interface_test_compiler returns the C compiler the manifest tests probe
// with. A Windows `clang` usually targets the MSVC ABI, which V cannot build
// Windows programs with, so a Windows build never probes with it; use the MinGW
// gcc there.
fn native_interface_test_compiler() !string {
	return os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' })
}

// native_interface_manifest_input returns the entry of the dependency manifest of
// `closure` that names `path`, or '' without one. A compiler lists a header the
// way its include spells it, which on Windows can separate the parts with `/`
// (MinGW gcc), so the entries are compared by real path.
fn native_interface_manifest_input(closure &V3NativeInputClosure, path string) string {
	real := os.real_path(path)
	for input in closure.inputs['__v_c_flags__'] {
		if os.real_path(input) == real {
			return input
		}
	}
	return ''
}

// A build asks its C compiler for the version once, and once for the native interfaces: the
// preprocessor that validates them also lists what they include.
fn assert_native_interface_closure_starts_the_compiler_once(a &flat.FlatAst, prefs &pref.Preferences, compiler string, inputs &cgen.CacheNativeInputs, root string) ! {
	$if windows {
		return
	}
	calls := os.join_path(root, 'calls')
	wrapper := os.join_path(root, 'logged_cc')
	os.write_file(wrapper, '#!/bin/sh\necho "$*" >> "${calls}"\nexec "${compiler}" "$@"\n')!
	os.chmod(wrapper, 0o700)!
	mut stats := CObjectCacheStats{}
	identity := v_c_compiler_identity(wrapper, mut stats)
	assert identity.starts_with(wrapper + '\t')
	assert v_shared_c_compiler_identity_memo(wrapper, mut stats).starts_with(wrapper + '\t')
	expected := v_native_interface_closure(a, prefs, [], compiler, inputs)
	closure := v_native_interface_closure_cached(a, prefs, [], wrapper, inputs, '', mut stats)
	assert closure.unassignable == ''
	assert closure.inputs == expected.inputs
	path, version := c_object_compiler_identity(wrapper, mut stats)
	assert path == wrapper
	assert version.starts_with(stats.compiler_answers[wrapper].output)
	started := os.read_lines(calls)!
	assert started.len == 2, started.str()
	assert started[0] == '--version'
	assert started[1].contains(' -E '), started[1]
	// The answers belong to one build: the next one asks again.
	mut next := CObjectCacheStats{}
	assert v_c_compiler_identity(wrapper, mut next) == identity
	assert os.read_lines(calls)!.len == 3
}

fn test_native_interface_manifest_excludes_probe_by_real_path() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'native_interface_probe_path_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	probe := os.join_path(root, 'probe.c')
	header := os.join_path(root, 'probe.h')
	os.write_file(probe, '')!
	os.write_file(header, '')!
	alias := root + os.path_separator + '.' + os.path_separator + 'probe.c'
	spelling := $if windows { alias.replace('\\', '/') } $else { alias }
	header_alias := root + os.path_separator + '.' + os.path_separator + 'probe.h'
	assert spelling != probe
	assert os.real_path(spelling) == os.real_path(probe)
	assert v_native_interface_manifest_files([spelling, header, probe, header_alias], probe) == [
		header,
		header_alias,
	]
}

// A compiler manifest can list a header under a spelling that is not its real
// path (a macOS SDK symlink, a MinGW `..` path): its digest is found under that
// spelling.
fn test_external_input_digests_are_keyed_by_manifest_spelling() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'native_interface_digest_path_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	header := os.join_path(root, 'probe.h')
	os.write_file(header, 'typedef int probe_value;\n')!
	alias := root + os.path_separator + '.' + os.path_separator + 'probe.h'
	spelling := $if windows { alias.replace('\\', '/') } $else { alias }
	assert os.real_path(spelling) != spelling
	closure := V3NativeInputClosure{
		inputs: {
			'__v_c_flags__': [spelling]
		}
	}
	mut state := V3ModuleCacheState{}
	assert prepare_v_cache_external_inputs(mut state, &cgen.CacheNativeInputs{}, &closure)
	assert v_external_input_digests_complete(&state)
	assert state.external_input_digests[spelling] == v_file_sha256_hex(header)?
}

fn test_native_interface_contract_requires_known_paths_and_complete_manifest() ! {
	compiler := native_interface_test_compiler() or { return }
	root := os.join_path(os.real_path(os.vtmp_dir()), 'native_interface_contract_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	headers := os.join_path(root, 'thirdparty', 'mbedtls', 'include', 'mbedtls')
	os.mkdir_all(headers)!
	header := os.real_path(os.join_path(headers, 'probe.h'))
	nested := os.real_path(os.join_path(headers, 'nested.h'))
	os.write_file(header, '#include "nested.h"\n')!
	os.write_file(nested, 'typedef int probe_value;\n')!
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'vlib', 'net', 'mbedtls', 'mbedtls.c.v'))
	a.add_val(.module_decl, 'mbedtls')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${header}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'mbedtls': [header]
		}
		native_paths:  {
			header: true
		}
	}
	prefs := pref.Preferences{ vroot: root, target: pref.host_target() }
	closure := v_native_interface_closure(&a, &prefs, [], compiler, &inputs)
	assert closure.unassignable == ''
	assert native_interface_manifest_input(&closure, header) != ''
	assert native_interface_manifest_input(&closure, nested) != ''
	for input in closure.inputs['__v_c_flags__'] {
		assert os.is_file(input), input
	}
	assert v_native_interface_closure(&a, &prefs, [], compiler, &inputs).inputs == closure.inputs
	assert_native_interface_closure_starts_the_compiler_once(&a, &prefs, compiler, &inputs, root)!
	// Reuse compiler detection across cases. Manifest checks still run the preprocessor each time.
	mut stats := CObjectCacheStats{}
	configuration_names := ['MBEDTLS_CONFIG_FILE', 'MBEDTLS_USER_CONFIG_FILE',
		'MBEDTLS_PSA_CRYPTO_CONFIG', 'MBEDTLS_PSA_CRYPTO_CONFIG_FILE',
		'MBEDTLS_PSA_CRYPTO_USER_CONFIG_FILE']
	for name in configuration_names {
		assert v_native_interface_closure_cached(&a, &prefs, ['-D${name}="custom.h"'], compiler, &inputs, '', mut stats).unassignable != '', name
		for directive in ['define', 'undef'] {
			mut configured := flat.FlatAst.new()
			configured.add_node(flat.Node{ kind: .directive, value: directive, typ: flat.source_type_id('${name} "custom.h"') })
			assert v_native_interface_closure_cached(&configured, &prefs, [], compiler, &inputs, '', mut stats).unassignable != '', '${directive} ${name}'
		}
		assert_native_interface_environment_override(name, &a, &prefs, compiler, &inputs, mut stats)
	}
	for override in ['-Wp,-include,custom.h', '@custom.rsp'] {
		assert v_native_interface_closure_cached(&a, &prefs, [override], compiler, &inputs, '', mut stats).unassignable != ''
	}
	mut first := V3ModuleCacheState{}
	assert prepare_v_cache_external_inputs(mut first, &inputs, &closure)
	assert v_external_input_digests_complete(&first)
	os.write_file(nested, 'typedef int other_value;\n')!
	changed := v_native_interface_closure_cached(&a, &prefs, [], compiler, &inputs, '', mut stats)
	mut second := V3ModuleCacheState{}
	assert prepare_v_cache_external_inputs(mut second, &inputs, &changed)
	assert v_external_input_digests_complete(&second)
	first_nested := native_interface_manifest_input(&closure, nested)
	second_nested := native_interface_manifest_input(&changed, nested)
	assert first.external_input_digests[first_nested] != second.external_input_digests[second_nested]
	assert v_native_interface_closure(&a, &prefs, [], 'tcc', &inputs).unassignable != ''
	for macro_name in ['__DATE__', '__TIME__', '__TIMESTAMP__'] {
		os.write_file(nested, 'static const char *probe_build = ${macro_name};\n')!
		assert v_native_interface_closure_cached(&a, &prefs, [], compiler, &inputs, '', mut stats).unassignable != '', macro_name
		os.write_file(nested, '#define PROBE_DELAYED ${macro_name}\n')!
		assert v_native_interface_closure_cached(&a, &prefs, [], compiler, &inputs, '', mut stats).unassignable != '', 'delayed ${macro_name}'
		// Forced headers precede the probe's poison pragma. A guard keeps the
		// later ordinary include from independently diagnosing the macro.
		os.write_file(nested, '#ifndef PROBE_FORCED_HEADER\n#define PROBE_FORCED_HEADER\nstatic const char *probe_build = ${macro_name};\n#endif\n')!
		variants := [['-include', nested], ['-w', '-include', nested],
			['-Xclang', '-w', '-include', nested], ['-Xclang=-w', '-include', nested],
			['-Xclang', '-Wno-date-time', '-include', nested], ['--no-warnings', '-include', nested],
			['-Xclang', '--no-warnings', '-include', nested]]
		// Finish all flag variants before rewriting the shared header for the next macro.
		tinycc := c_object_compiler_is_tinycc(compiler, mut stats)
		rejected := parallel.amap(variants, fn [a, prefs, compiler, inputs, tinycc] (flags []string) bool {
			mut local := CObjectCacheStats{
				tinycc_compilers: {
					compiler: tinycc
				}
			}
			return v_native_interface_closure_cached(&a, &prefs, flags, compiler, &inputs, '', mut local).unassignable != ''
		}, workers: 4)
		for i, flags in variants {
			assert rejected[i], '${macro_name}: ${flags}'
		}
	}
	os.write_file(nested, 'typedef int other_value;\n')!
	assert v_native_interface_closure_cached(&a, &prefs, ['-w', '-include', nested], compiler, &inputs, '', mut stats).unassignable == ''
	os.rm(nested)!
	assert v_native_interface_closure_cached(&a, &prefs, [], compiler, &inputs, '', mut stats).unassignable != ''
	assert !v_web_native_interface(os.join_path(root, 'thirdparty', 'zstd', 'zstd.c'), root)
	assert !v_web_native_interface(os.join_path(root, 'thirdparty', 'mbedtls', 'include_other', 'x.h'), root)
	assert !v_web_native_interface(os.join_path(root, 'thirdparty', 'mbedtls', 'include', 'x.c'), root)
	assert v_web_native_interface(os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v',
		'cmdexec', 'cmdexec_poll.h')), @VEXEROOT)
	assert !v_web_native_interface(os.join_path(root, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h'),
		@VEXEROOT)
	forced := cgen.CacheNativeInputs{
		module_inputs: inputs.module_inputs
		macro_paths:   {
			header: true
		}
	}
	assert v_native_interface_closure(&a, &prefs, [], compiler, &forced).unassignable != ''
}

// This audited Windows header is declaration-only, so Clang/GCC can check
// its exact dependency closure with their compiler-produced -M manifest.
// A modified header and TinyCC must still fail closed; no test is skipped.
fn test_windows_core_header_manifest_is_audited_and_invalidateable() ! {
	compiler := native_interface_test_compiler() or { return }
	root := os.join_path(os.real_path(os.vtmp_dir()), 'core_windows_interface_${os.getpid()}')
	header := os.join_path(root, 'vlib', 'builtin', 'core_windows.h')
	os.mkdir_all(os.dir(header))!
	defer { os.rmdir_all(root) or {} }
	original := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'core_windows.h')
	os.cp(original, header)!
	canonical := os.real_path(header)
	assert v_windows_native_interface(canonical, root)
	assert !v_windows_native_interface(os.join_path(root, 'elsewhere', 'core_windows.h'),
		root)
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'vlib', 'builtin', 'main.c.v'))
	a.add_val(.module_decl, 'builtin')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${canonical}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'builtin': [canonical]
		}
		native_paths:  {
			canonical: true
		}
	}
	prefs := pref.Preferences{ vroot: root, target: pref.host_target() }
	closure := v_native_interface_closure(&a, &prefs, [], compiler, &inputs)
	assert closure.unassignable == '', closure.unassignable
	assert native_interface_manifest_input(&closure, canonical) != ''
	for input in closure.inputs['__v_c_flags__'] {
		assert os.is_file(input), input
	}
	assert v_native_interface_closure(&a, &prefs, [], 'tcc', &inputs).unassignable != ''
	os.write_file(header, '#define UNREVIEWED_NATIVE_STORAGE 1\n')!
	assert !v_windows_native_interface(canonical, root)
	assert v_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable != ''
	os.cp(original, header)!
	assert v_windows_native_interface(canonical, root)
	assert v_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable == ''
}

fn test_windows_runtime_interface_digests_match_repository() {
	for relative, _ in windows_native_interface_digests {
		path := os.real_path(os.join_path(@VEXEROOT, relative))
		assert v_windows_native_interface(path, @VEXEROOT), relative
	}
}

fn assert_native_interface_environment_override(name string, a &flat.FlatAst, prefs &pref.Preferences, compiler string, inputs &cgen.CacheNativeInputs, mut stats CObjectCacheStats) {
	original := os.getenv_opt(name)
	defer {
		if value := original { os.setenv(name, value, true) } else { os.unsetenv(name) }
	}
	os.setenv(name, 'custom.h', true)
	assert v_native_interface_closure_cached(a, prefs, [], compiler, inputs, '', mut stats).unassignable != '', name
}

fn test_native_interface_diagnostics_preserve_operands_when_removing_warning_suppression() {
	assert v_native_interface_diagnostic_flags(['-w', '-include', '-w', '-I', '-w', '-D', '-w',
		'-Xclang', '-w', '-Xpreprocessor', '-w', '-Wno-date-time', '-Xclang=-w', '-Xclang',
		'-Wno-everything', '--no-warnings', '-Xclang', '--no-warnings', '-Xclang=--no-warnings']) == [
		'-include',
		'-w',
		'-I',
		'-w',
		'-D',
		'-w',
	]
}

fn test_tinycc_interface_contract_pin_rejects_bundle_edits() ! {
	assert v_pinned_web_native_interfaces(@VEXEROOT)
	root := os.join_path(os.vtmp_dir(), 'pinned_interfaces_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	headers := os.join_path(root, 'thirdparty', 'mbedtls', 'include')
	os.mkdir_all(os.dir(headers))!
	os.cp_all(os.join_path(@VEXEROOT, 'thirdparty', 'mbedtls', 'include'), headers, false)!
	helper_dir := os.join_path(root, 'vlib', 'net', 'mbedtls')
	os.mkdir_all(helper_dir)!
	for name in ['mbedtls_helpers.h', 'mbedtls_threading.h'] {
		os.cp(os.join_path(@VEXEROOT, 'vlib', 'net', 'mbedtls', name), os.join_path(helper_dir, name))!
	}
	poll_header := os.join_path(root, 'vlib', 'os', 'fd_poll.h')
	os.mkdir_all(os.dir(poll_header))!
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'os', 'fd_poll.h'), poll_header)!
	cmdexec_header := os.join_path(root, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h')
	os.mkdir_all(os.dir(cmdexec_header))!
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h'), cmdexec_header)!
	assert v_pinned_web_native_interfaces(root)
	os.write_file(poll_header, 'modified')!
	assert !v_pinned_web_native_interfaces(root)
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'os', 'fd_poll.h'), poll_header)!
	assert v_pinned_web_native_interfaces(root)
	os.write_file(cmdexec_header, 'modified')!
	assert !v_pinned_web_native_interfaces(root)
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h'), cmdexec_header)!
	assert v_pinned_web_native_interfaces(root)
	added := os.join_path(headers, '.added.inc')
	os.write_file(added, '#define LATER __DATE__\n')!
	assert !v_pinned_web_native_interfaces(root)
	os.rm(added)!
	assert v_pinned_web_native_interfaces(root)
	os.write_file(os.join_path(helper_dir, 'mbedtls_helpers.h'), 'modified')!
	assert !v_pinned_web_native_interfaces(root)
	os.rm(os.join_path(helper_dir, 'mbedtls_helpers.h'))!
	assert !v_pinned_web_native_interfaces(root)
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'net', 'mbedtls', 'mbedtls_helpers.h'), os.join_path(helper_dir,
		'mbedtls_helpers.h'))!
	// The digests that a record in a cache directory keeps follow the edits too.
	cache_dir := os.join_path(root, 'digest_cache')
	mut digests := map[string]string{}
	assert v_pinned_web_native_interfaces_digests_cached(root, mut digests, cache_dir)
	mut recorded := map[string]string{}
	assert v_pinned_web_native_interfaces_digests_cached(root, mut recorded, cache_dir)
	assert recorded == digests
	header := os.join_path(headers, 'mbedtls', 'aes.h')
	original := os.read_file(header)!
	os.write_file(header, original + '\n#define LATER __DATE__\n')!
	assert !v_pinned_web_native_interfaces_digests_cached(root, mut recorded, cache_dir)
	os.write_file(header, original)!
	assert v_pinned_web_native_interfaces_digests_cached(root, mut recorded, cache_dir)
}

// A module cache manifest must reuse the compiler's native bundled TinyCC
// resource headers, including stddef.h reachable through sys/mman.h.
fn test_bundled_tinycc_native_manifest_uses_resource_headers() ! {
	$if windows {
		return
	}
	bundled := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(bundled) { return }
	assert v_pinned_web_native_interfaces(@VEXEROOT)
	poll := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'os', 'fd_poll.h'))
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(@VEXEROOT, 'vlib', 'os', 'fd.c.v'))
	a.add_val(.module_decl, 'os')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('<sys/mman.h>') })
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${poll}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'os': [poll]
		}
		native_paths:  {
			poll: true
		}
	}
	prefs := pref.Preferences{ vroot: @VEXEROOT, target: pref.host_target() }
	closure := v_native_interface_closure(&a, &prefs, [], bundled, &inputs)
	assert closure.unassignable == '', closure.unassignable
	assert poll in closure.inputs['__v_c_flags__']
	assert closure.inputs['__v_c_flags__'].any(it.ends_with('/sys/mman.h'))
	$if macos {
		// macOS has no /usr/include: -M must use the same SDK as object builds.
		sdk := macos_sdk_root()
		if sdk != '' {
			sdk_mman := os.real_path(os.join_path(sdk, 'usr', 'include', 'sys', 'mman.h'))
			assert closure.inputs['__v_c_flags__'].any(os.real_path(it) == sdk_mman), closure.inputs['__v_c_flags__'].str()
		}
	}
}

fn test_compiler_native_interface_contract_covers_only_audited_headers() ! {
	assert v_pinned_compiler_native_interfaces(@VEXEROOT)
	for relative, _ in v_compiler_native_interfaces {
		assert v_compiler_native_interface(os.real_path(os.join_path(@VEXEROOT, ...relative.split('/'))),
			@VEXEROOT), relative
	}
	assert !v_compiler_native_interface(os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v', 'gen',
		'c', 'int128_helpers.h')), @VEXEROOT)
	root := os.join_path(os.real_path(os.vtmp_dir()), 'compiler_interfaces_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for relative, _ in v_compiler_native_interfaces {
		target := os.join_path(root, ...relative.split('/'))
		os.mkdir_all(os.dir(target))!
		os.cp(os.join_path(@VEXEROOT, ...relative.split('/')), target)!
	}
	assert v_pinned_compiler_native_interfaces(root)
	// A header from another tree is not part of the contract of this one.
	assert !v_compiler_native_interface(os.real_path(os.join_path(root, 'vlib', 'v', 'pthread_helper.h')),
		@VEXEROOT)
	poll := os.join_path(root, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h')
	os.write_file(poll, os.read_file(poll)! + '\n#define LATER __TIME__\n')!
	assert !v_pinned_compiler_native_interfaces(root)
	os.rm(poll)!
	assert !v_pinned_compiler_native_interfaces(root)
}

fn test_compiler_native_interfaces_keep_the_module_cache() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'compiler_interface_closure_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'vlib', 'v', 'workers'))!
	defer { os.rmdir_all(root) or {} }
	header := os.join_path(root, 'vlib', 'v', 'pthread_helper.h')
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'v', 'pthread_helper.h'), header)!
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'vlib', 'v', 'workers', 'thread_nix.c.v'))
	a.add_val(.module_decl, 'workers')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${header}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'workers': [os.real_path(header)]
		}
		native_paths:  {
			os.real_path(header): true
		}
	}
	prefs := pref.Preferences{ vroot: root, target: pref.host_target() }
	if compiler := native_interface_test_compiler() {
		closure := v_native_interface_closure(&a, &prefs, [], compiler, &inputs)
		assert closure.unassignable == '', closure.unassignable
		assert native_interface_manifest_input(&closure, header) != ''
	}
	// TinyCC cannot diagnose date/time macros: an edited header keeps the fallback
	// before any native tool runs.
	os.write_file(header, os.read_file(header)! + '\n#define LATER __DATE__\n')!
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	assert v_native_interface_closure(&a, &prefs, [], tcc, &inputs).unassignable != ''
}

fn test_cached_embedded_inputs_require_current_payload_and_metadata() ! {
	root := os.real_path(os.join_path(os.vtmp_dir(), 'cached_embed_inputs_${os.getpid()}'))
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	entry := os.join_path(root, 'main.v')
	resource := os.join_path(root, 'payload.txt')
	os.write_file(entry, 'fn main() {}\n')!
	os.write_file(resource, 'first')!
	mut state := V3ModuleCacheState{
		manager:        modulecache.new_manager(root, 'embedded-test', true, '', '')
		objects:        {
			'sample': os.join_path(root, 'sample.o')
		}
		module_sources: {
			'sample': [os.join_path(root, 'sample.v')]
		}
	}
	input := 'sample:${resource}'
	mut recorded := {
		'module:sample': 'stable module'
	}
	recorded['external:${input}'] = modulecache.file_signature(resource)
	recorded['external-meta:${input}'] = modulecache.file_metadata_signature(resource)
	recorded['external-sha256:${input}'] = sha256.sum(os.read_bytes(resource)!).hex()
	state.manager.write_cgen([entry], '', recorded, 'unused C', '')!
	mut current := {
		'module:sample': 'stable module'
	}
	v_restore_cached_embedded_inputs(&state, [entry], '', mut current)
	assert current == recorded
	// Even a same-length edit must not restore historical signatures.
	os.write_file(resource, 'other')!
	current = {
		'module:sample': 'stable module'
	}
	v_restore_cached_embedded_inputs(&state, [entry], '', mut current)
	assert current.len == 1
	os.rm(resource)!
	v_restore_cached_embedded_inputs(&state, [entry], '', mut current)
	assert current.len == 1
}

fn test_bundled_native_inputs_require_c_compiler_processing() {
	source := os.real_path(os.join_path(@VEXEROOT, 'thirdparty', 'zstd', 'zstd.c'))
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'zstd': [source]
		}
		native_paths:  {
			source: true
		}
	}
	closure := v_native_input_closure(&inputs)
	assert closure.unassignable == source
	assert closure.inputs['zstd'] == [source]
	mut state := V3ModuleCacheState{}
	assert !prepare_v_cache_external_inputs(mut state, &inputs, &closure)
}

fn test_forced_headers_remain_opaque_to_v() ! {
	root := os.join_path(os.vtmp_dir(), 'v_forced_headers_${os.getpid()}_${time.now().unix_nano()}')
	directory := os.join_path(root, 'vlib', 'forced')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(directory, 'forced.v')
	header := os.join_path(directory, 'forced.h')
	os.write_file(source, 'module forced\n')!
	os.write_file(header, '#define CHILD "nested.h"\n#include CHILD\n')!
	for option in ['-include', '-imacros', '--include', '--imacros'] {
		mut a := flat.FlatAst.new()
		a.add_val(.file, source)
		a.add_val(.module_decl, 'forced')
		a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('${option} @DIR/forced.h') })
		inputs := cgen.cache_native_inputs(&a, root, pref.host_target(), []string{}, map[string]string{}, map[string]bool{})
		assert inputs.user_supplied == ''
		closure := v_native_input_closure(&inputs)
		assert closure.inputs['__v_c_flags__'] == [os.real_path(header)]
		assert closure.unassignable == os.real_path(header)
		mut state := V3ModuleCacheState{}
		assert !prepare_v_cache_external_inputs(mut state, &inputs, &closure)
	}
}

fn prescan_prefs(root string) &pref.Preferences {
	return &pref.Preferences{
		vroot:               @VEXEROOT
		backend:             'c'
		target:              pref.host_target()
		module_search_paths: [root]
	}
}

fn prescan_project(name string) string {
	root := os.join_path(os.vtmp_dir(), 'native_inputs_prescan_${name}_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(os.join_path(root, 'native'), mode: 0o755) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'prescan' }\n") or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), 'import os\nimport native\n\nfn main() {\n\tprintln(native.value() + os.args.len)\n}\n') or {
		panic(err)
	}
	return root
}

fn test_prescan_finds_a_native_header_of_an_imported_project_module() {
	root := prescan_project('header')
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'native', 'native.h'), '#define NATIVE_VALUE 1\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'native', 'native.v'), 'module native\n\n#include "@VMODROOT/native/native.h"\n\npub fn value() int {\n\treturn 1\n}\n') or {
		panic(err)
	}
	assert v_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, false)
	// The native bridge of a TinyCC dynamic library tracks the header itself.
	assert !v_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, true)
}

fn test_prescan_keeps_the_cache_for_programs_without_native_inputs() {
	root := prescan_project('plain')
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'native', 'native.v'), 'module native\n\n#include <stdio.h>\n\npub fn value() int {\n\treturn 1\n}\n') or {
		panic(err)
	}
	assert !v_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, false)
	// A user search path in the C flags of the build is a native input too.
	assert v_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), ['-I', root], false)
}

fn test_source_user_native_input_classifies_directives_like_the_cache() {
	target := pref.host_target()
	file := '/project/main.v'
	no_values := map[string]string{}
	assert cgen.source_user_native_input(file, '#include <stdio.h>\n', @VEXEROOT, target,
		[]string{}, no_values) == none
	assert cgen.source_user_native_input(file, '#include "@VEXEROOT/thirdparty/stdatomic/nix/atomic.h"\n',
		@VEXEROOT, target, []string{}, no_values) == none
	assert cgen.source_user_native_input(file, '\t#include "native.h"\n', @VEXEROOT, target,
		[]string{}, no_values) or { '' } == '"native.h"'
	assert cgen.source_user_native_input(file, '#pkgconfig sdl2\n', @VEXEROOT, target,
		[]string{}, no_values) or { '' } == '#pkgconfig sdl2'
	assert cgen.source_user_native_input(file, '#flag -I /project/include\n', @VEXEROOT, target,
		[]string{}, no_values) or { '' } == '/project/include'
	assert cgen.source_user_native_input(file, '#flag -lm\n', @VEXEROOT, target, []string{},
		no_values) == none
	assert cgen.source_user_native_input(file, 'fn main() {\n\ts := "#include \\"x.h\\""\n}\n',
		@VEXEROOT, target, []string{}, no_values) == none
}

fn test_native_input_build_marker_ignores_cache_and_restart_flags() {
	plain := v_native_input_build_marker_for('/project', ['-o', 'app', 'ide'])
	// The build that restarts without the cache and the next build with the
	// same arguments share the marker.
	assert v_native_input_build_marker_for('/project', ['-nocache', '-o', 'app', 'ide']) == plain
	assert v_native_input_build_marker_for('/project', ['-v3-internal-tcc-no-retry', '-o', 'app',
		'ide']) == plain
	assert v_native_input_build_marker_for('/project', ['-o', 'other', 'ide']) != plain
	assert v_native_input_build_marker_for('/elsewhere', ['-o', 'app', 'ide']) != plain
}

fn test_prescan_lists_the_subdirectories_a_module_v_mod_names() {
	root := prescan_project('subdirs')
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'native', 'v.mod'), "Module { name: 'native' subdirs: ['impl'] }\n") or {
		panic(err)
	}
	os.mkdir_all(os.join_path(root, 'native', 'impl')) or { panic(err) }
	os.write_file(os.join_path(root, 'native', 'impl', 'native.h'), '#define NATIVE_VALUE 1\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'native', 'impl', 'native.v'), 'module native\n\n#include "@VMODROOT/impl/native.h"\n\npub fn value() int {\n\treturn 1\n}\n') or {
		panic(err)
	}
	assert v_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, false)
}

fn test_marker_stays_while_native_inputs_keep_the_build_uncached() {
	assert !v_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{})
	assert v_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{
		user_supplied: '/project/native.h'
	})
	assert v_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{
		module_inputs: {
			'net': ['/v/vlib/net/afunix.h']
		}
		native_paths:  {
			'/v/vlib/net/afunix.h': true
		}
	})
	// Paths that are only recorded, such as embedded files, do not block the cache.
	assert !v_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{
		module_inputs: {
			'main': ['/project/data.bin']
		}
	})
}

// MSVC objects are never cached: every build compiles all of them, several at a time too. The
// threads share one build directory, where each object needs a name of its own.
fn test_uncached_msvc_objects_are_built_ahead_under_their_own_names() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'c_link_object_prebuild_msvc_${os.getpid()}')
	build_dir := os.join_path(root, 'build')
	os.rmdir_all(root) or {}
	os.mkdir_all(build_dir)!
	defer {
		os.rmdir_all(root) or {}
	}
	// The mock `cl` copies its source to its object. The second and the third object can only
	// be built at the same time: each waits for the other.
	compiler := os.join_path(root, 'mock-msvc')
	os.write_file(compiler, r'#!/bin/sh
for arg do
	case "$arg" in
		/Fo*) output=${arg#/Fo};;
		*.c) source=$arg;;
	esac
done
[ -n "$source" ] || exit 0
: > "$source.started"
case "$source" in
	*part1.c) other=${source%part1.c}part2.c;;
	*part2.c) other=${source%part2.c}part1.c;;
	*) other=$source;;
esac
tries=0
while [ ! -e "$other.started" ]; do
	tries=$((tries + 1))
	[ "$tries" -lt 300 ] || exit 1
	sleep 0.1
done
cp "$source" "$output"
')!
	os.chmod(compiler, 0o755)!
	mut flags := []string{}
	for i in 0 .. 9 {
		os.write_file(os.join_path(root, 'part${i}.c'), 'source ${i}')!
		flags << os.join_path(root, 'part${i}.o')
	}
	saved_jobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '4', true)
	defer {
		if jobs := saved_jobs {
			os.setenv('VJOBS', jobs, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	mut stats := CObjectCacheStats{}
	linked := prepare_c_flags_for_link(flags, [], [], [], '', '', false, '', [],
		pref.target_from('windows', 'amd64')!, compiler, false, build_dir, mut stats)!
	objects := linked.filter(it.ends_with('.obj'))
	assert objects.len == flags.len, linked.str()
	for i, object in objects {
		assert os.read_file(object)! == 'source ${i}'
	}
	assert stats.temporary_objects.len == flags.len
}

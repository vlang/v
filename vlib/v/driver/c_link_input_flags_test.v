module driver

import os
import time
import v.cmdexec
import v.pref

fn test_dependency_objects_precede_imported_libraries_in_link_command() {
	for target_os in ['windows', 'linux', 'macos'] {
		plan := v3_c_compiler_flag_plan(V3CCompilerFlagOptions{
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
	library := os.join_path(archive_dir, 'libv3_order.a')
	consumer_source := os.join_path(consumer_dir, 'consumer.c')
	consumer_object := os.join_path(consumer_dir, 'consumer.o')
	os.write_file(library_source, 'int v3_archive_answer(void) { return 42; }\n')!
	os.write_file(consumer_source, 'int v3_archive_answer(void);\nint v3_archive_consumer(void) { return v3_archive_answer(); }\n')!
	for pair in [[library_source, library_object], [consumer_source, consumer_object]] {
		compiled := cmdexec.run(compiler, ['-c', '-o', pair[1], pair[0]])
		assert compiled.exit_code == 0, compiled.output
	}
	archived := cmdexec.run(archiver, ['rcs', library, library_object])
	assert archived.exit_code == 0, archived.output
	os.write_file(os.join_path(archive_dir, 'archive.c.v'), 'module archive\n#flag -L @DIR\n#flag -lv3_order\npub fn marker() int { return 41 }\n')!
	os.write_file(os.join_path(consumer_dir, 'consumer.c.v'), 'module consumer\n#flag @DIR/consumer.o\nfn C.v3_archive_consumer() int\npub fn answer() int { return C.v3_archive_consumer() }\n')!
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
	link_line := normalized_output.split_into_lines().filter(it.contains('-lv3_order')).last()
	assert (link_line.index(link_object) or { -1 }) >= 0, link_line
	assert (link_line.index(link_object) or { -1 }) < (link_line.index('-lv3_order') or { -1 }), link_line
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
	output := os.join_path(root, 'main' + $if windows { '.exe' } $else { '' })
	entry := $if windows { 'wmain' } $else { 'main' }
	os.write_file(cpp_source, 'template<int N> int answer() { return N; }\nextern "C" int plain_answer(void);\nint ${entry}(void) { return answer<42>() == plain_answer() ? 0 : 1; }\n')!
	os.write_file(c_source, 'int class(void) { return 42; }\nint plain_answer(void) { return class(); }\n')!
	mut joined_args := []string{}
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
		plan := v3_c_compiler_flag_plan(V3CCompilerFlagOptions{
			...options
			target_os:  os.user_os()
			c_compiler: compiler
		})
		args := plan.compiler_args(output, [], [])
		// The first two inputs should produce exactly the same host command.
		if index == 1 {
			assert args == joined_args
			continue
		}
		if index == 0 {
			joined_args = args.clone()
		}
		built := cmdexec.run(compiler, args)
		assert built.exit_code == 0, built.output
		ran := cmdexec.run(output, [])
		assert ran.exit_code == 0, ran.output
	}
	if archiver := os.find_abs_path_of_executable('ar') {
		object := os.join_path(root, 'plain.o')
		library := os.join_path(root, 'libplain.a')
		compiled := cmdexec.run(compiler, ['-c', '-o', object, c_source])
		assert compiled.exit_code == 0, compiled.output
		archived := cmdexec.run(archiver, ['rcs', library, object])
		assert archived.exit_code == 0, archived.output
		plan := v3_c_compiler_flag_plan(V3CCompilerFlagOptions{
			target_os:           os.user_os()
			c_compiler:          compiler
			environment_c_flags: ['-xc++']
			dependencies:        ['-xnone', library]
		})
		built := cmdexec.run(compiler, plan.compiler_args(output, [cpp_source], []))
		assert built.exit_code == 0, built.output
		ran := cmdexec.run(output, [])
		assert ran.exit_code == 0, ran.output
	}
}

fn test_trailing_native_language_reaches_sources_passed_through_ldflags() {
	compiler := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'cc' }) or {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_trailing_language_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	if !link_test_compiles_cpp(compiler, root) {
		return
	}
	source := os.join_path(root, 'main.v')
	cpp_source := os.join_path(root, 'template.c')
	c_source := os.join_path(root, 'plain.c')
	output := os.join_path(root, 'main' + $if windows { '.exe' } $else { '' })
	os.write_file(source, 'fn main() {}\n')!
	os.write_file(cpp_source, 'template<int N> int answer() { return N; }\nextern "C" int template_answer(void) { return answer<42>(); }\n')!
	os.write_file(c_source, 'int class(void) { return 42; }\n')!
	vexe := @VEXE
	args := link_fixture_compiler_args(compiler)
	for flags in [['-x c++', cpp_source], ['-xc++', cpp_source], ['-x c++ -x none', c_source],
		['-xc++ -xnone', c_source]] {
		built := cmdexec.run(vexe, ['-no-std', ...args, '-cflags', flags[0], '-ldflags',
			os.quoted_path(flags[1]), '-o', output, source])
		assert built.exit_code == 0, built.output
		ran := cmdexec.run(output, [])
		assert ran.exit_code == 0, ran.output
	}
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
	os.write_file(manifest, payload.replace(c_link_plan_manifest_format, 'format=v3-c-link-plan-v8'))!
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
	assert !v3_c_link_plan_has_overrides(flags, false)
	assert !v3_c_link_plan_has_overrides(['-x', 'c', 'helper.c', '-xnone', object], false)
	assert v3_c_link_plan_has_overrides(['-x'], false)
	assert v3_c_link_plan_has_overrides(['-x', 'c++', object], false)
	// A macOS main unit selects Objective-C for itself alone; its helpers keep their plan.
	assert !v3_c_link_plan_has_overrides(['-x', 'objective-c', '-x', 'none', object], false)
	assert !v3_c_link_plan_has_overrides(['-x', 'objective-c', 'main.c', '-xnone', object, 'a.m'],
		false)
	assert v3_c_link_plan_has_overrides(['-xobjective-c', 'main.c', object], false)
	assert v3_c_link_plan_has_overrides(['-x', 'objective-c', 'bridge.mm'], false)
	// The environment flags reach every helper.
	assert v3_c_link_plan_has_overrides(['-x', 'objective-c', '-x', 'none'], true)
	assert !v3_c_link_plan_has_overrides(['-x', 'c', '-xnone'], true)
	mut stats := CObjectCacheStats{}
	target := pref.host_target()
	cache_dir := os.join_path(os.vtmp_dir(), 'v3_thirdparty_objs')
	object_flags := CObjectFlagPlan{
		primary_compiler: compiler
		common_flags:     c_object_compile_support_flags(flags)
	}
	manifest := c_link_plan_path(cache_dir, flags, &object_flags, '', '', false, '', [],
		target, compiler, false, mut stats)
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
	if v3_native_compiler_cacheable(compiler) {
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
			plan := v3_c_compiler_flag_plan(V3CCompilerFlagOptions{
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
		plan := v3_c_compiler_flag_plan(options)
		assert '-Wl,-Bstatic' !in plan.compiler_args('out', ['main.c'], [])
	}
}

fn v3_parallel_cc_test_compiler() string {
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if shared_v3.len > 0 {
		return shared_v3
	}
	return @VEXE
}

fn v3_parallel_cc_test_build(source string, output string, extra ...string) os.Result {
	mut flags := ['-parallel-cc', '-showcc']
	flags << extra
	return v3_parallel_cc_test_compile(source, output, ...flags)
}

fn v3_parallel_cc_test_compile(source string, output string, extra ...string) os.Result {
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
	return cmdexec.run(v3_parallel_cc_test_compiler(), flags)
}

fn test_merge_v3_parallel_c_units_bounds_and_preserves_source() {
	parts := ['a', 'bb', 'ccc', 'dddd', 'eeeee', 'ffffff']
	merged := merge_v3_parallel_c_units(parts, 3)
	assert merged.len == 3
	assert merged.join('') == parts.join('')
	assert merge_v3_parallel_c_units(parts, 0) == parts
	assert merge_v3_parallel_c_units(parts[..2], 3) == parts[..2]
}

fn test_split_v3_parallel_c_source_uses_safe_unit_markers() {
	source := '#include <stdio.h>\n/* V3CACHE_BODY_BEGIN */\n\t/* V3PARALLEL_CC_UNIT */\n/* V3CACHE_MODULE first */\nvoid first(void) { puts("/* V3PARALLEL_CC_UNIT */"); }\n// /* V3PARALLEL_CC_UNIT */ inside a comment\n/* V3PARALLEL_CC_UNIT */\n/* V3CACHE_MODULE second */\nvoid second(void) {}\n/* V3CACHE_BODY_END */\n'
	prefix, units := split_v3_parallel_c_source(source, 8) or { panic(err) }
	assert prefix == '#include <stdio.h>\n'
	assert units.len == 2
	assert units[0].contains('void first(void) {')
	assert units[0].contains('puts("/* V3PARALLEL_CC_UNIT */")')
	assert units[0].contains('inside a comment')
	assert units[1].contains('void second(void) {}')
}

fn test_v3_parallel_c_cache_source_identity_tracks_generated_content() {
	cache_root := os.join_path(os.vtmp_dir(), 'parallel_cc_identity_test')
	body := 'void body(void) {}\n'
	first := v3_parallel_c_cached_source_path(cache_root, body, false)
	assert first == v3_parallel_c_cached_source_path(cache_root, body, false)
	assert first != v3_parallel_c_cached_source_path(cache_root, body + '// changed\n', false)
	assert first != v3_parallel_c_cached_source_path(cache_root, body, true)
}

fn test_v3_parallel_c_cached_unit_includes_stable_header_path() {
	header_path := '/cache/headers/shared.h'
	body := 'void body(void) {}\n'
	unit := v3_parallel_c_unit_source(header_path, body, false, false)
	assert unit.contains('#include "${header_path}"')
	assert unit.ends_with(body)
	owner := v3_parallel_c_unit_source(header_path, body, true, false)
	assert owner.contains('#define V_PARALLEL_CC_OUT_0 1')
	assert !owner.contains('#include "${header_path}"')
	assert !v3_parallel_c_unit_source('', body, false, false).contains('#include')
}

fn test_publish_v3_parallel_c_cache_object_copies_before_replacing() {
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
	publish_v3_parallel_c_cache_object(local_object, cache_object)!
	assert os.read_file(cache_object)! == 'complete object'
	assert os.read_file(local_object)! == 'complete object'
	assert os.ls(cache_dir)! == ['cached.o']
}

fn test_v3_parallel_cc_compiles_and_runs_multiple_c_units() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		output := os.join_path_single(root, 'main')
		// The runtime headers shipped with V do not keep a program in one unit.
		os.write_file(source, 'fn twice(value int) int { return value * 2 }\nfn main() { println(twice(21)) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert build.output.contains('unit_0.c'), build.output
		assert build.output.contains('unit_1.c'), build.output
		assert !build.output.contains('warning: -parallel-cc'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '42'
	}
}

fn test_v3_parallel_cc_compiles_and_runs_a_split_c_fixture() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_fixture_${os.getpid()}')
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
		build := compile_v3_parallel_c(source, 'cc', &plan, &plan, []string{}, []string{}, '',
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

fn test_v3_parallel_cc_falls_back_for_uninspected_insert() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_insert_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		header := os.join_path_single(root, 'implementation.h')
		output := os.join_path_single(root, 'main')
		os.write_file(header, 'int v3_parallel_implementation(void) { return 21; }\n')!
		os.write_file(source, '#insert "@DIR/implementation.h"\n\nfn C.v3_parallel_implementation() int\n\nfn twice(value int) int { return value * 2 }\nfn main() { println(twice(C.v3_parallel_implementation())) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_0.c'), build.output
		assert build.output.contains('src.c'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '42'
	}
}

fn test_v3_parallel_cc_keeps_test_binaries_in_one_unit() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_test_harness_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'harness_test.v')
		output := os.join_path_single(root, 'harness')
		os.write_file(source, 'fn twice(value int) int { return value * 2 }\n\nfn test_twice() { assert twice(21) == 42 }\n')!
		// The harness counters `assert` writes are `static` definitions inside the
		// program body, so a split unit that only references them would not
		// compile. The build has to stay in one translation unit.
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_1.c'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
	}
}

fn test_v3_parallel_cc_does_not_shadow_user_parallel_header() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_header_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		header := os.join_path_single(root, 'parallel.h')
		output := os.join_path_single(root, 'main')
		os.write_file(header, '#ifndef V3_USER_PARALLEL_H\n#define V3_USER_PARALLEL_H\nstatic inline int v3_user_parallel_header_value(void) { return 42; }\n#endif\n')!
		os.write_file(source, '#flag -I @DIR\n#include "parallel.h"\n\nfn C.v3_user_parallel_header_value() int\n\nfn main() { println(C.v3_user_parallel_header_value()) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_0.c'), build.output
		assert build.output.contains('src.c'), build.output
		included_header := c_include_path(os.real_path(header))
		warning := 'warning: -parallel-cc is falling back to a single C compilation unit: native include "${included_header}" may contain shared state'
		assert build.output.split_into_lines().filter(it.starts_with('warning: -parallel-cc')) == [warning], build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '42'
		// The fallback is visible without -showcc, but -silent and ordinary builds
		// do not emit a parallel-compilation warning.
		for flags in [['-parallel-cc'], ['-parallel-cc', '-silent'], []string{}] {
			result := v3_parallel_cc_test_compile(source, output, ...flags)
			assert result.exit_code == 0, result.output
			if flags == ['-parallel-cc'] {
				assert result.output.split_into_lines().filter(it.starts_with('warning: -parallel-cc')) == [warning], result.output
			} else {
				assert !result.output.contains('warning: -parallel-cc'), result.output
			}
			run := cmdexec.run(output, [])
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == '42'
		}
	}
}

fn test_v3_parallel_cc_falls_back_for_native_static_state() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_static_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		header := os.join_path_single(root, 'state.h')
		output := os.join_path_single(root, 'main')
		os.write_file(header, 'static int v3_parallel_state;\nstatic inline int v3_parallel_next(void) { return ++v3_parallel_state; }\n')!
		os.write_file(source, '#flag -I @DIR\n#include "state.h"\n\nfn C.v3_parallel_next() int\n\nfn first() int { return C.v3_parallel_next() }\nfn second() int { return C.v3_parallel_next() }\nfn main() { println(first())\nprintln(second()) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_0.c'), build.output
		assert build.output.contains('src.c'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '1\n2'
	}
}

fn test_v3_parallel_cc_falls_back_for_native_function_local_static_state() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_local_static_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		header := os.join_path_single(root, 'state.h')
		output := os.join_path_single(root, 'main')
		os.write_file(header, 'static inline int v3_parallel_local_next(void) {\n\tstatic int state;\n\treturn ++state;\n}\n')!
		os.write_file(source, '#flag -I @DIR\n#include "state.h"\n\nfn C.v3_parallel_local_next() int\n\nfn first() int { return C.v3_parallel_local_next() }\nfn second() int { return C.v3_parallel_local_next() }\nfn main() { println(first())\nprintln(second()) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_0.c'), build.output
		assert build.output.contains('src.c'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '1\n2'
	}
}

fn test_v3_parallel_cc_falls_back_for_macro_generated_function_local_static_state() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_macro_static_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		header := os.join_path_single(root, 'state.h')
		output := os.join_path_single(root, 'main')
		os.write_file(header, '#define DEF(name) \\
	static inline int name(void) { \\
		static int state; \\
		return ++state; \\
	}
DEF(v3_parallel_macro_next)
')!
		os.write_file(source, '#flag -I @DIR\n#include "state.h"\n\nfn C.v3_parallel_macro_next() int\n\nfn first() int { return C.v3_parallel_macro_next() }\nfn second() int { return C.v3_parallel_macro_next() }\nfn main() { println(first())\nprintln(second()) }\n')!
		build := v3_parallel_cc_test_build(source, output)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('unit_0.c'), build.output
		assert build.output.contains('src.c'), build.output
		run_result := cmdexec.run(output, [])
		assert run_result.exit_code == 0, run_result.output
		assert run_result.output.trim_space() == '1\n2'
	}
}

fn test_v3_parallel_cc_falls_back_for_coverage_and_profile_state() {
	$if bsd || linux {
		root := os.join_path(os.vtmp_dir(), 'v3_parallel_cc_instrumentation_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path_single(root, 'main.v')
		os.write_file(source, "println('42')\n")!
		for mode in ['coverage', 'profile'] {
			output := os.join_path_single(root, 'main_${mode}')
			state_path := os.join_path_single(root, mode)
			option := if mode == 'coverage' { '-coverage' } else { '-profile' }
			build := v3_parallel_cc_test_build(source, output, option, state_path)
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

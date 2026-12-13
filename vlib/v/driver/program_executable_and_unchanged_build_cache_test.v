module driver

import crypto.sha256
import os
import time
import v.cmdexec
import v.modulecache
import v.pref

fn link_inputs_fixture(name string) string {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	return root
}

fn test_program_link_inputs_are_the_files_and_library_candidates_of_a_link() {
	root := link_inputs_fixture('program_link_inputs')
	defer {
		os.rmdir_all(root) or {}
	}
	first := os.join_path(root, 'first')
	second := os.join_path(root, 'second')
	linker := os.join_path(root, 'linker')
	system := os.join_path(root, 'system')
	for dir in [first, second, linker, system] {
		os.mkdir_all(dir)!
	}
	object := os.join_path(root, 'module.o')
	archive := os.join_path(second, 'libfoo.a')
	runtime := os.join_path(linker, 'libruntime.a')
	system_library := os.join_path(system, 'libbar.so')
	for file in [object, archive, runtime, os.join_path(linker, 'notes.txt')] {
		os.write_file(file, '!<arch>\nx')!
	}
	os.write_file(system_library, '\x7fELF\x00')!
	gone := os.join_path(root, 'gone.o')
	absent_dir := os.join_path(root, 'absent')
	inputs := v3_program_link_inputs(['-std=gnu11', '-o', 'out', 'src.c', object, gone, '-L${first}',
		'-L', second, '-lfoo', '-l', 'bar', '-I${root}', '-Wl,-rpath,${root}', '-L${absent_dir}'],
		linker, [system], '')
	assert inputs.taken && inputs.unknown == ''
	assert inputs.files == [runtime, object, archive, system_library].sorted()
	assert inputs.identities == inputs.files.map(modulecache.file_metadata_signature(it))
	// The link reads `libfoo.a` of the second directory because no library of that
	// name is in the first, or before it in the second; `libbar.so` of the system
	// because none is in a directory of `-L`.
	for candidate in [gone, os.join_path(first, 'libfoo.dylib'), os.join_path(first, 'libfoo.a'),
		os.join_path(second, 'libfoo.dylib'), os.join_path(first, 'libbar.a'),
		os.join_path(second, 'libbar.so'), os.join_path(system, 'libfoo.a'), absent_dir] {
		assert candidate in inputs.missing, candidate
	}
	assert archive !in inputs.missing
	// What is relative to the build directory is made anew by every build.
	assert inputs.files.all(os.is_abs_path(it)) && inputs.missing.all(os.is_abs_path(it))
}

fn test_program_link_inputs_include_the_files_of_linker_options() {
	root := link_inputs_fixture('program_link_options')
	defer {
		os.rmdir_all(root) or {}
	}
	names := ['direct.a', 'whole.a', 'forced.a', 'xlinker.a', 'loaded.a', 'symbols.txt', 'version.map',
		'exact.a']
	for name in names {
		os.write_file(os.join_path(root, name), '!<arch>\n${name}')!
	}
	path := fn [root] (name string) string {
		return os.join_path(root, name)
	}
	inputs := v3_program_link_inputs(['-o', 'out', 'src.c', '-Wl,${path('direct.a')}',
		'-Wl,--whole-archive,${path('whole.a')},--no-whole-archive',
		'-Wl,-force_load,${path('forced.a')}', '-Xlinker', path('xlinker.a'), '-force_load',
		path('loaded.a'), '-exported_symbols_list', path('symbols.txt'),
		'-Wl,--version-script=${path('version.map')}', '-L${root}', '-l:exact.a', '-Wl,-rpath,${root}',
		'-Wl,-dead_strip'], '', []string{}, '')
	assert inputs.unknown == ''
	assert inputs.files == names.map(path(it)).sorted()
	assert inputs.missing == []
}

fn test_program_link_inputs_are_unknown_for_what_cannot_be_followed() {
	root := link_inputs_fixture('program_link_unknown')
	defer {
		os.rmdir_all(root) or {}
	}
	thin := os.join_path(root, 'libthin.a')
	os.write_file(thin, '!<thin>\n//                                              10        `\nmember.o/\n')!
	assert v3_program_link_inputs(['-o', 'out', 'src.c', thin], '', []string{}, '').unknown.contains('thin archive')
	assert v3_program_link_inputs(['-o', 'out', 'src.c', '-L${root}', '-lthin'], '', []string{}, '').unknown.contains('thin archive')
	assert v3_program_link_inputs(['-o', 'out', 'src.c', '-Wl,${thin}'], '', []string{}, '').unknown.contains('thin archive')
	response := os.join_path(root, 'link.rsp')
	os.write_file(response, thin)!
	assert v3_program_link_inputs(['-o', 'out', 'src.c', '@${response}'], '', []string{}, '').unknown.len > 0
	assert v3_program_link_inputs(['-o', 'out', 'src.c', '-filelist', response], '', []string{}, '').unknown.len > 0
	assert v3_program_link_inputs(['-o', 'out', 'src.c', '-Wl,-filelist,${response}'], '',
		[]string{}, '').unknown.len > 0
	// A script that does more than name its inputs.
	script := os.join_path(root, 'libscript.so')
	os.write_file(script, 'SEARCH_DIR(/somewhere)\nGROUP ( libother.so.1 )\n')!
	assert v3_program_link_inputs(['-o', 'out', 'src.c', script], '', []string{}, '').unknown.contains('linker script')
}

fn test_program_link_inputs_follow_a_linker_script() {
	root := link_inputs_fixture('program_link_script')
	defer {
		os.rmdir_all(root) or {}
	}
	real_library := os.join_path(root, 'libreal.so.6')
	extra := os.join_path(root, 'libextra.a')
	needed := os.join_path(root, 'libneeded.so.1')
	os.write_file(real_library, '\x7fELF\x00')!
	os.write_file(extra, '!<arch>\nextra')!
	os.write_file(needed, '\x7fELF\x00')!
	script := os.join_path(root, 'libscripted.so')
	os.write_file(script, '/* GNU ld script */\nOUTPUT_FORMAT(elf64-x86-64)\nGROUP ( ${real_library} -lextra AS_NEEDED ( libneeded.so.1 ) )\n')!
	inputs := v3_program_link_inputs(['-o', 'out', 'src.c', '-L${root}', '-lscripted'], '',
		[]string{}, '')
	assert inputs.unknown == ''
	assert inputs.files == [script, real_library, extra, needed].sorted()
	// A thin archive behind a script is found too.
	os.write_file(extra, '!<thin>\n')!
	assert v3_program_link_inputs(['-o', 'out', 'src.c', '-L${root}', '-lscripted'], '', []string{}, '').unknown.contains('thin archive')
}

fn test_program_link_inputs_read_what_goes_to_the_linker_as_one_command() {
	root := link_inputs_fixture('program_link_forwarded')
	defer {
		os.rmdir_all(root) or {}
	}
	libs := os.join_path(root, 'libs')
	os.mkdir_all(libs)!
	archive := os.join_path(libs, 'libanswer.a')
	os.write_file(archive, '!<arch>\nanswer')!
	// An option and its value can each be handed over on its own.
	for args in [
		['-Wl,-L,${libs},-lanswer'],
		['-Wl,-L', '-Wl,${libs}', '-Wl,-l,answer'],
		['-Xlinker', '-L', '-Xlinker', libs, '-Xlinker', '-lanswer'],
		['-Wl,--library-path=${libs},--library=answer'],
		['-Wl,--library-path,${libs},--library,answer'],
		['-Wl,-L${libs}', '-Wl,-weak-lanswer'],
	] {
		mut command := ['-o', 'out', 'src.c']
		command << args
		inputs := v3_program_link_inputs(command, '', []string{}, '')
		assert inputs.unknown == '', args.str()
		assert inputs.files == [archive], args.str()
		assert os.join_path(libs, 'libanswer.dylib') in inputs.missing, args.str()
	}
	// The value of an option that names no input is none, though it is a file.
	named := v3_program_link_inputs(['-o', 'out', 'src.c', '-Wl,-soname,${archive}',
		'-Wl,-rpath,${libs}', '-Wl,-install_name,${archive}', '-Wl,-z,now', '-Wl,-znow',
		'-Wl,--build-id=sha1', '-Wl,-stack_size,0x4000000', '-Wl,-platform_version,macos,11.0,14.0',
		'-Wl,--as-needed', '-Wl,-dead_strip', '-Wl,-undefined,dynamic_lookup', '-Wl,--exclude-libs,ALL',
		'-Wl,-export_dynamic', '-Wl,-O1', '-Wl,-melf_x86_64'], '', []string{}, '')
	assert named.unknown == ''
	assert named.files == []
	// An option that is not known may read anything, and so may one that moves
	// the place where libraries are looked for.
	for args in [
		['-Wl,--no-such-option'],
		['-Wl,--sysroot=${root}'],
		['-Wl,-syslibroot,${root}'],
		['-Xlinker', '--made-up=1'],
		['-Wl,-exotic,${archive}'],
		['-Wl,@${archive}'],
	] {
		mut command := ['-o', 'out', 'src.c']
		command << args
		unknown := v3_program_link_inputs(command, '', []string{}, '')
		assert unknown.reason().len > 0, args.str()
		// What an option of the linker reads is known when the linker tells it; the
		// arguments of a file are those of the compiler as well.
		assert (unknown.unknown_option.len > 0) == !args[0].contains('@'), args.str()
	}
	// The options of the compiler itself are many, and none of them is the linker's.
	assert v3_program_link_inputs(['-O2', '-fwrapv', '--no-such-option', '-o', 'out', 'src.c'],
		'', []string{}, '').unknown == ''
	// A relative path is one of the directory of the build, unless it leaves it.
	assert v3_program_link_inputs(['-o', 'out', 'src.c', 'module.o', '-Lcache', '-Wl,cache/a.o'],
		'', []string{}, '').unknown == ''
	assert v3_program_link_inputs(['-o', 'out', 'src.c', '-L../libs', '-lanswer'], '', []string{}, '').unknown.len > 0
	assert v3_program_link_inputs(['-o', 'out', 'src.c', '../libs/libanswer.a'], '', []string{}, '').unknown.len > 0
	assert v3_program_link_inputs(['-o', 'out', 'src.c', '-Wl,../libs/libanswer.a'], '',
		[]string{}, '').unknown.len > 0
}

fn test_program_link_inputs_give_an_option_the_value_that_follows_it_in_the_command() {
	root := link_inputs_fixture('program_link_values')
	defer {
		os.rmdir_all(root) or {}
	}
	libs := os.join_path(root, 'libs')
	os.mkdir_all(libs)!
	archive := os.join_path(libs, 'libanswer.a')
	os.write_file(archive, '!<arch>\nanswer')!
	symbols := os.join_path(root, 'symbols.map')
	os.write_file(symbols, '{ global: answer; };\n')!
	// The value of an option of the linker can be an argument of the compiler
	// driver, which hands it over in its place; an option whose value is attached
	// to it takes none.
	for args in [
		['-Wl,-rpath', '/opt/lib', '-Wl,-L,${libs},-lanswer'],
		['-Wl,-rpath', libs, '-Wl,-L,${libs},-lanswer'],
		['-Wl,--sort-common', '-Wl,-L${libs}', '-lanswer'],
		['-Wl,--icf=all', '-Wl,--sort-common=descending', '-L', libs, '-lanswer'],
		['-Wl,-soname', 'libout.so', '-L${libs}', '-Wl,-lanswer'],
		['-Wl,-R${libs}', '-Wl,-R', '-Wl,${libs}', '-L${libs}', '-lanswer'],
	] {
		mut command := ['-o', 'out', 'src.c']
		command << args
		inputs := v3_program_link_inputs(command, '', []string{}, '')
		assert inputs.unknown == '', args.str()
		assert inputs.files == [archive], args.str()
	}
	split := v3_program_link_inputs(['-o', 'out', 'src.c', '-Wl,--version-script', symbols,
		'-L${libs}', '-lanswer'], '', []string{}, '')
	assert split.unknown == ''
	assert split.files == [archive, symbols].sorted()
	// A macro that the compiler is given a value for names no file, and neither
	// does a value that is no absolute path.
	defined := v3_program_link_inputs(['-o', 'out', 'src.c', '-DASSETS=../assets', '-DROOT=${archive}',
		'-std=gnu11', '--sysroot=${root}', '-fprofile-use=${symbols}', '-march=native'], '',
		[]string{}, '')
	assert defined.unknown == ''
	assert defined.files == [symbols]
}

fn test_program_link_inputs_find_what_a_relative_path_names_outside_the_build() {
	root := link_inputs_fixture('program_link_relative')
	defer {
		os.rmdir_all(root) or {}
	}
	// The command runs in a directory that the build made beside the output.
	build_dir := os.join_path(root, 'out.v3cc')
	libs := os.join_path(root, 'libs')
	os.mkdir_all(build_dir)!
	os.mkdir_all(libs)!
	archive := os.join_path(libs, 'libanswer.a')
	profile := os.join_path(root, 'default.profdata')
	os.write_file(archive, '!<arch>\nanswer')!
	os.write_file(profile, 'profile')!
	inputs := v3_program_link_inputs(['-o', 'out', 'src.c', 'cache/module.o', '-L../libs', '-lanswer',
		'-fprofile-use=../default.profdata', '-fdebug-prefix-map=../src=.', '-iframework',
		'../Frameworks', '-Wl,-rpath,../libs', '-I../include'], '', []string{}, build_dir)
	assert inputs.unknown == ''
	assert inputs.files == [profile, archive].sorted()
	// A file that is not there now may be there for the next build.
	assert os.join_path(libs, 'libanswer.dylib') in inputs.missing
	direct := v3_program_link_inputs(['-o', 'out', 'src.c', '../libs/libanswer.a',
		'-Wl,../libs/libanswer.a'],
		'', []string{}, build_dir)
	assert direct.unknown == ''
	assert direct.files == [archive]
	// Where the directory of the build is not known, such a path names nothing
	// that can be followed.
	assert v3_program_link_inputs(['-o', 'out', 'src.c', '-fprofile-use=../default.profdata'],
		'', []string{}, '').unknown.len > 0
}

fn test_program_link_inputs_tell_what_only_the_place_of_the_output_names() {
	root := link_inputs_fixture('program_link_output_place')
	defer {
		os.rmdir_all(root) or {}
	}
	build_dir := os.join_path(root, 'out.v3cc')
	frameworks := os.join_path(root, 'Frameworks', 'Kit.framework')
	os.mkdir_all(build_dir)!
	os.mkdir_all(frameworks)!
	os.write_file(os.join_path(frameworks, 'Kit'), '!<arch>\nkit')!
	// A relative path that leaves the directory of the build names a file by
	// where the output goes: the executable must be kept for that place.
	relative := v3_program_link_inputs(['-o', 'out', 'src.c', '-F../Frameworks', '-framework',
		'Kit'],
		'', []string{}, build_dir)
	assert relative.unknown == ''
	assert relative.files == [os.join_path(frameworks, 'Kit')]
	assert os.join_path(frameworks, 'Kit.tbd') in relative.missing
	assert relative.relative_paths
	absolute := v3_program_link_inputs(['-o', 'out', 'src.c', '-F${os.dir(frameworks)}', '-framework',
		'Kit'], '', []string{}, build_dir)
	assert absolute.files == relative.files
	assert !absolute.relative_paths
	assert v3_flags_name_relative_paths(['-O2', '-L../libs'])
	assert v3_flags_name_relative_paths(['-fprofile-use=../../p.profdata', '-lm'])
	assert v3_flags_name_relative_paths(['-I', '..'])
	// A `..` that ends a part of a path, wherever it is in a list.
	assert v3_flags_name_relative_paths(['..:/usr/include'])
	assert v3_flags_name_relative_paths(['/usr/include:..:/opt/include'])
	assert v3_flags_name_relative_paths(['-Wp,-I..,-DX'])
	assert v3_flags_name_relative_paths(['-I..'])
	assert !v3_flags_name_relative_paths(['-L/abs/libs', '-lm', '-Wl,-rpath,/x', '-DV=1..2x',
		'-DE=a...b', '-DR=0..9'])
	// A specs file tells the driver what to link with: nothing is kept of that.
	for args in [['-specs', '/abs/my.specs'], ['-specs=/abs/my.specs'], ['--specs=/abs/my.specs']] {
		mut command := ['-o', 'out', 'src.c']
		command << args
		assert v3_program_link_inputs(command, '', []string{}, build_dir).unknown.contains('specs'), args.str()
	}
	// What an option that is not known is given may be a file that it reads.
	list := os.join_path(root, 'symbols.list')
	os.write_file(list, '_answer\n')!
	given := v3_program_link_inputs(['-o', 'out', 'src.c', '-Wl,--made-up-list=${list}'], '',
		[]string{}, build_dir)
	assert given.unknown == '' && given.unknown_option.len > 0
	assert given.files == [list]
}

fn test_an_argument_of_the_driver_is_told_from_one_that_it_hands_to_the_linker() {
	assert v3_compiler_option_values('-iframework') == 1
	assert v3_compiler_option_values('-sectcreate') == 3
	assert v3_compiler_option_values('-L') == 1
	assert v3_compiler_option_values('-O2') == 0
	kind, value := v3_attached_linker_option('-L/dir')
	assert kind == .library_dir && value == '/dir'
	for arg, expected in {
		'-lanswer':      V3AttachedOption.library
		'-weak-lanswer': V3AttachedOption.library
		'-F/frameworks': V3AttachedOption.framework_dir
		'-R/run':        V3AttachedOption.runtime_path
		'-T/script.ld':  V3AttachedOption.script
		'-Ttext':        V3AttachedOption.no_option
		'-znow':         V3AttachedOption.value
		'--library=x':   V3AttachedOption.no_option
		'-exported':     V3AttachedOption.no_option
		'/abs/libfoo.a': V3AttachedOption.no_option
	} {
		found, _ := v3_attached_linker_option(arg)
		assert found == expected, arg
	}
}

fn test_program_link_inputs_follow_a_linker_script_of_any_name() {
	root := link_inputs_fixture('program_link_script_name')
	defer {
		os.rmdir_all(root) or {}
	}
	archive := os.join_path(root, 'libanswer.a')
	os.write_file(archive, '!<arch>\nanswer')!
	script := os.join_path(root, 'answer.ld')
	os.write_file(script, 'INPUT ( ${archive} )\n')!
	for args in [
		[script],
		['-Wl,${script}'],
		['-Xlinker', script],
		['-T', script],
		['-T${script}'],
		['-Wl,-T,${script}'],
		['-Wl,-T${script}'],
		['-Wl,--script=${script}'],
	] {
		mut command := ['-o', 'out', 'src.c']
		command << args
		inputs := v3_program_link_inputs(command, '', []string{}, '')
		assert inputs.unknown == '', args.str()
		assert inputs.files == [archive, script].sorted(), args.str()
	}
	// A script that lays the program out does more than name inputs.
	layout := os.join_path(root, 'layout.x')
	os.write_file(layout, 'SECTIONS { . = 0x10000; }\n')!
	assert v3_program_link_inputs(['-o', 'out', 'src.c', layout], '', []string{}, '').unknown.contains('linker script')
	assert v3_program_link_inputs(['-o', 'out', 'src.c', '-Wl,-T,${layout}'], '', []string{}, '').unknown.contains('linker script')
	// A list of symbols is read as it is, and a source is compiled.
	symbols := os.join_path(root, 'symbols.txt')
	source := os.join_path(root, 'extra.c')
	os.write_file(symbols, '_answer\n')!
	os.write_file(source, 'int extra(void) { return 1; }\n')!
	plain := v3_program_link_inputs(['-o', 'out', 'src.c', source, '-Wl,--version-script=${symbols}',
		'-exported_symbols_list', symbols, '-Wl,-exported_symbols_list,${symbols}'], '',
		[]string{}, '')
	assert plain.unknown == ''
	assert plain.files == [source, symbols].sorted()
	// A text stub of a library names what the library exports, not other files.
	stub := os.join_path(root, 'libstub.tbd')
	os.write_file(stub, '--- !tapi-tbd\ntbd-version: 4\n')!
	stubbed := v3_program_link_inputs(['-o', 'out', 'src.c', stub], '', []string{}, '')
	assert stubbed.unknown == '' && stubbed.files == [stub]
}

fn test_environment_of_a_link_is_part_of_what_identifies_its_executable() {
	saved := os.getenv_opt('LIBRARY_PATH')
	defer {
		if value := saved {
			os.setenv('LIBRARY_PATH', value, true)
		} else {
			os.unsetenv('LIBRARY_PATH')
		}
	}
	signature := fn () string {
		return v3_program_executable_link_signature(['-lanswer'], false, []string{}, '')
	}
	os.setenv('LIBRARY_PATH', '/first', true)
	first := signature()
	assert first == signature()
	os.setenv('LIBRARY_PATH', '/second', true)
	assert signature() != first
	os.setenv('LIBRARY_PATH', '/first${os.path_delimiter}/second', true)
	ordered := signature()
	os.setenv('LIBRARY_PATH', '/second${os.path_delimiter}/first', true)
	assert signature() != ordered
	os.unsetenv('LIBRARY_PATH')
	assert signature() != first
	// What a compiler or a linker searches or writes into its output by.
	for name in ['LIBRARY_PATH', 'CPATH', 'C_INCLUDE_PATH', 'LD_RUN_PATH', 'SDKROOT',
		'MACOSX_DEPLOYMENT_TARGET'] {
		assert name in v3_link_environment_names
	}
}

fn test_link_search_args_are_those_that_move_the_libraries_of_a_compiler() {
	assert v3_link_search_args(['-O2', '-o', 'out', 'src.c', '--sysroot=/sdk', '-isysroot', '/sdk2',
		'-m32', '-B/tools', '-lfoo', '-static', '-target', 'x86_64-linux-gnu', '-Wl,-s', '-I/inc']) == [
		'--sysroot=/sdk',
		'-isysroot',
		'/sdk2',
		'-m32',
		'-B/tools',
		'-static',
		'-target',
		'x86_64-linux-gnu',
	]
}

fn test_linker_report_is_read_in_both_of_its_forms() {
	root := link_inputs_fixture('linker_report_forms')
	defer {
		os.rmdir_all(root) or {}
	}
	info := os.join_path(root, 'dependency_info')
	mut bytes := []u8{}
	for kind, name in {
		u8(0x00): '@(#)PROGRAM:ld PROJECT:ld-1267'
		u8(0x10): '/sdk/usr/lib/libSystem.tbd'
		u8(0x11): '/first/libanswer.a'
		u8(0x40): 'out'
	} {
		bytes << kind
		bytes << name.bytes()
		bytes << 0
	}
	bytes << u8(0x10)
	bytes << '/libs/libanswer.a'.bytes()
	bytes << 0
	bytes << u8(0x10)
	bytes << '/sdk/usr/lib/libSystem.tbd'.bytes()
	bytes << 0
	os.write_bytes(info, bytes)!
	found, not_found := v3_read_linker_report(.dependency_info, info) or {
		assert false, 'the report of Apple ld is not read'
		return
	}
	assert found == ['/sdk/usr/lib/libSystem.tbd', '/libs/libanswer.a']
	assert not_found == ['/first/libanswer.a']
	// A report that is cut off, or that is not there, is none.
	os.write_bytes(info, bytes[..bytes.len - 3])!
	assert v3_read_linker_report(.dependency_info, info) == none
	assert v3_read_linker_report(.dependency_info, info + '.absent') == none
	assert v3_read_linker_report(.no_report, info) == none
	rule := os.join_path(root, 'dependency_file')
	os.write_file(rule, 'out: /usr/lib/crt1.o /tmp/cc1.o \\\n /libs/libanswer.a /usr/lib/libc.so\n\n/usr/lib/crt1.o:\n\n/tmp/cc1.o:\n')!
	read, none_missing := v3_read_linker_report(.dependency_file, rule) or {
		assert false, 'the report of GNU ld is not read'
		return
	}
	assert read == ['/usr/lib/crt1.o', '/tmp/cc1.o', '/libs/libanswer.a', '/usr/lib/libc.so']
	assert none_missing == []
	// The report is named relative to the directory that the linker runs in: a
	// compiler driver takes an argument for the linker apart at each comma, and
	// the path of a directory can hold one.
	assert v3_linker_report_args(.dependency_info) == [
		'-Wl,-dependency_info,${v3_linker_report_file}',
	]
	assert v3_linker_report_args(.dependency_file) == [
		'-Wl,--dependency-file=${v3_linker_report_file}',
	]
	assert v3_linker_report_args(.no_report) == []
	// A command that asks its compiler or its linker for a file besides the
	// executable gets it from a build that compiles and links: no executable is
	// kept of it. The driver reads what a command names before it adds anything.
	for args in [
		'-Wl,-dependency_info,/tmp/user.bin',
		'-Xlinker -dependency_info -Xlinker /tmp/user.bin',
		'-Wl,--dependency-file=/tmp/user.bin',
		'-Wl,--dependency-file,/tmp/user.bin',
		'-Wl,-map,/tmp/out.map',
		'-Wl,-Map=/tmp/out.map',
		'-MD -MF /tmp/deps.d',
		'-MMD',
		'--coverage',
		'-save-temps=obj',
		'-ftime-trace',
		'-fdump-tree-all',
		'-Wp,-MD,/tmp/deps.d',
		'-Wp,-DX,-MMD,/tmp/deps.d',
		'-index-store-path /tmp/index',
		'-fsave-optimization-record',
		'-foptimization-record-file=/tmp/out.opt.yaml',
		'-Wl,--reproduce=/tmp/link.tar',
		'-Wl,--pdb=/tmp/out.pdb',
	] {
		mut command := ['-o', 'out', 'src.c']
		command << args.split(' ')
		assert v3_program_link_inputs(command, '', []string{}, '/build').unknown.contains('writes a file'), args
	}
	for args in ['-Wl,--as-needed -L/tmp -lm', '-O2 -MT x -o dependency_info', '-Wp,-DMD=1,-I/tmp'] {
		mut command := ['-o', 'out', 'src.c']
		command << args.split(' ')
		assert v3_program_link_inputs(command, '', []string{}, '/build').unknown == '', args
	}
	// A linker that does not know the option says which one.
	assert v3_output_names_unknown_option(.dependency_file, "/usr/bin/ld: unrecognized option '--dependency-file=x'\ncollect2: error: ld returned 1")
	assert v3_output_names_unknown_option(.dependency_info, 'ld: unknown options: -dependency_info')
	assert !v3_output_names_unknown_option(.dependency_file, 'ld: cannot open dependency file x: No space left on device')
	assert !v3_output_names_unknown_option(.dependency_file, 'ld: unknown options: -dependency_info')
	assert !v3_output_names_unknown_option(.no_report, 'ld: unknown options: -dependency_info')
	// The link of a build runs in the language of the user: a linker that fails
	// over the option names it in any of them.
	assert v3_output_names_linker_report(.dependency_file, "/usr/bin/ld: nicht erkannte Option '--dependency-file=x'")
	assert v3_output_names_linker_report(.dependency_info, 'ld: unknown options: -dependency_info')
	assert !v3_output_names_linker_report(.dependency_file, 'ld: undefined reference to `answer`')
	assert !v3_output_names_linker_report(.no_report, 'ld: unknown options: -dependency_info')
	// What takes the libraries of a program away is no part of the question.
	assert v3_linker_probe_args(['-fuse-ld=lld', '-static', '-nostdlib', '-m64']) == [
		'-fuse-ld=lld',
		'-m64',
	]
}

fn test_linker_report_adds_what_the_linker_found_by_itself() {
	root := link_inputs_fixture('linker_report_inputs')
	defer {
		os.rmdir_all(root) or {}
	}
	build_dir := os.join_path(root, 'build')
	os.mkdir_all(build_dir)!
	named := os.join_path(root, 'libnamed.a')
	implicit := os.join_path(root, 'libimplicit.tbd')
	made := os.join_path(build_dir, 'src.o')
	gone := os.join_path(root, 'temporary.o')
	absent := os.join_path(root, 'first', 'libnamed.a')
	for file in [named, implicit, made] {
		os.write_file(file, '!<arch>\nx')!
	}
	if modulecache.file_metadata_signature(named) == '' {
		// This file system cannot tell a later edit apart: nothing is kept for it.
		return
	}
	write_report := fn [build_dir] (found []string, not_found []string) {
		mut bytes := []u8{}
		for name in found {
			bytes << u8(0x10)
			bytes << name.bytes()
			bytes << 0
		}
		for name in not_found {
			bytes << u8(0x11)
			bytes << name.bytes()
			bytes << 0
		}
		os.write_bytes(os.join_path(build_dir, v3_linker_report_file), bytes) or { panic(err) }
	}
	write_report([named, implicit, made, gone, 'relative.o'], [absent])
	later := time.utc().unix() + 10
	new_inputs := fn [named] () V3ProgramLinkInputs {
		return V3ProgramLinkInputs{
			taken:          true
			files:          [named]
			identities:     ['identity from before the link']
			unknown_option: 'the linker option `-no_order_inits` is not one whose inputs are known'
		}
	}
	report_file := os.join_path(build_dir, v3_linker_report_file)
	mut inputs := new_inputs()
	inputs.add_linker_report(.dependency_info, report_file, build_dir, later, []string{})
	assert inputs.unknown == ''
	// The linker told where it found nothing: the option that is not known here
	// read nothing that the report does not hold.
	assert inputs.unknown_option == ''
	assert inputs.reason() == ''
	// A file that the command names keeps what it was before the link; one that
	// the linker found by itself is the file that it is now; what the command made
	// or removed is no input.
	assert inputs.files == [named, implicit]
	assert inputs.identities == ['identity from before the link',
		modulecache.file_metadata_signature(implicit)]
	assert inputs.missing == [absent]
	// A rule of `make` tells no path where nothing was: what the option reads
	// besides is not known.
	os.write_file(os.join_path(build_dir, v3_linker_report_file), 'out: ${named} ${implicit}\n')!
	mut ruled := new_inputs()
	ruled.add_linker_report(.dependency_file, report_file, build_dir, later, []string{})
	assert ruled.unknown == ''
	assert ruled.files == [named, implicit]
	assert ruled.unknown_option.len > 0
	// A file that the linker found and that is as new as the link may not be the
	// one that it read.
	write_report([named, implicit], []string{})
	mut early := new_inputs()
	early.add_linker_report(.dependency_info, report_file, build_dir, time.utc().unix() - 10,
		[]string{})
	assert early.unknown.contains('libimplicit.tbd')
	// The linker names what it found through a relative directory relative to the
	// directory that it runs in: such a file is one by where the output goes.
	write_report([named, '../libimplicit.tbd', 'src.o'], ['../first/libnamed.a', 'first/libnamed.a'])
	mut relative := new_inputs()
	relative.add_linker_report(.dependency_info, report_file, build_dir, later, []string{})
	assert relative.unknown == ''
	assert relative.files == [named, implicit]
	assert relative.missing == [absent]
	assert relative.relative_paths
	assert !inputs.relative_paths
	// What the linker takes from deep inside an SDK, and where it finds nothing in
	// one, comes and goes with the files that it names there.
	sdk := os.join_path(root, 'sdk')
	member := os.join_path(sdk, 'usr', 'lib', 'system', 'libsystem_c.tbd')
	system := os.join_path(sdk, 'usr', 'lib', 'libSystem.tbd')
	os.mkdir_all(os.dir(member))!
	os.write_file(member, '--- !tapi-tbd')!
	os.write_file(system, '--- !tapi-tbd')!
	write_report([named, system, member], [absent, os.join_path(sdk, 'usr', 'lib', 'libcache.dylib')])
	mut with_sdk := new_inputs()
	with_sdk.add_linker_report(.dependency_info, report_file, build_dir, later, [sdk])
	assert with_sdk.unknown == ''
	assert with_sdk.files == [named, system]
	assert with_sdk.missing == [absent]
	// A linker that was asked and wrote nothing leaves no executable behind.
	os.rm(report_file)!
	mut silent := new_inputs()
	silent.add_linker_report(.dependency_info, report_file, build_dir, later, []string{})
	assert silent.unknown.contains('did not tell')
	mut unasked := new_inputs()
	unasked.add_linker_report(.no_report, report_file, build_dir, later, []string{})
	assert unasked.unknown == ''
	assert unasked.unknown_option.len > 0
}

fn test_linker_is_asked_once_which_report_it_gives() {
	$if windows {
		return
	}
	root := link_inputs_fixture('linker_report_probe')
	defer {
		os.rmdir_all(root) or {}
	}
	build_dir := os.join_path(root, 'build')
	os.mkdir_all(build_dir)!
	manager := modulecache.new_manager(os.join_path(root, 'cache'), 'salt', true, '', '')
	answers := fn [manager] () []string {
		mut kept := []string{}
		for name in os.ls(manager.dir) or { []string{} } {
			if name.starts_with('linker_report_') {
				kept << os.read_file(os.join_path(manager.dir, name)) or { '' }
			}
		}
		kept.sort()
		return kept
	}
	// A linker that writes the report: a compiler that writes it in its place, and
	// that leaves a line for each time that it runs.
	writing := os.join_path(root, 'writing-cc')
	runs := os.join_path(root, 'runs')
	os.write_file(writing, '#!/bin/sh\necho run >> ${runs}\necho report > ${v3_linker_report_file}\nexit 0\n')!
	os.chmod(writing, 0o755)!
	expected := if os.user_os() == 'macos' {
		V3LinkerReport.dependency_info
	} else {
		V3LinkerReport.dependency_file
	}
	assert v3_linker_report(&manager, writing, []string{}, os.user_os(), build_dir) == expected
	assert answers() == ['yes\n']
	// Nothing of the question is left in the directory of the build.
	assert os.ls(build_dir)! == []
	// The answer is read back: the compiler is not run again.
	assert v3_linker_report(&manager, writing, []string{}, os.user_os(), build_dir) == expected
	assert os.read_lines(runs)!.len == 1
	// A linker that does not know the option says so, and is not asked again.
	refusing := os.join_path(root, 'refusing-cc')
	os.write_file(refusing, '#!/bin/sh\necho "ld: unknown options: -dependency_info" >&2\necho "ld: unrecognized option --dependency-file" >&2\nexit 1\n')!
	os.chmod(refusing, 0o755)!
	assert v3_linker_report(&manager, refusing, []string{}, os.user_os(), build_dir) == .no_report
	assert answers() == ['no\n', 'yes\n']
	// A compiler that fails for another reason is asked the next time.
	failing := os.join_path(root, 'failing-cc')
	os.write_file(failing, '#!/bin/sh\necho "ld: cannot open dependency file: No space left on device" >&2\nexit 1\n')!
	os.chmod(failing, 0o755)!
	assert v3_linker_report(&manager, failing, []string{}, os.user_os(), build_dir) == .no_report
	assert answers() == ['no\n', 'yes\n']
	// A link that fails over the option takes a kept answer back.
	v3_forget_linker_report(&manager, writing, []string{}, os.user_os())
	assert answers() == ['no\n', 'no\n']
	assert v3_linker_report(&manager, writing, []string{}, os.user_os(), build_dir) == .no_report
	assert os.read_lines(runs)!.len == 1
	// The linker of the system gives the report that it is asked for, or none.
	if compiler := os.find_abs_path_of_executable('cc') {
		real := v3_linker_report(&manager, compiler, []string{}, os.user_os(), build_dir)
		assert real in [expected, .no_report]
		$if macos {
			assert real == .dependency_info
		}
		assert os.ls(build_dir)! == []
	}
}

fn test_library_search_dirs_are_read_from_what_a_compiler_prints() {
	// gcc separates the directories with the path delimiter of its host (`;` on Windows).
	sep := os.path_delimiter
	gcc := 'install: /usr/lib/gcc/x86_64-linux-gnu/13/\nprograms: =/usr/bin\nlibraries: =/usr/lib/gcc/x86_64-linux-gnu/13/${sep}/usr/lib/x86_64-linux-gnu/${sep}/lib/\n'
	assert v3_parse_library_search_dirs(gcc) == ['/usr/lib/gcc/x86_64-linux-gnu/13/',
		'/usr/lib/x86_64-linux-gnu/', '/lib/']
	tcc := 'install: /tcc/lib\ninclude:\n  /tcc/lib/include\n  /usr/include\nlibraries:\n  thirdparty/tcc/lib\n  /usr/local/lib\n  /usr/lib\nlibtcc1:\n  /tcc/lib/libtcc1.a\n'
	assert v3_parse_library_search_dirs(tcc) == ['thirdparty/tcc/lib', '/usr/local/lib', '/usr/lib']
	assert v3_parse_library_search_dirs('') == []
}

fn test_files_keep_identities_only_while_they_are_the_files_that_were_read() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_file_identities_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {}\n')!
	identities := [modulecache.file_metadata_signature(source)]
	if identities[0] == '' {
		// This file system cannot tell a later edit apart: nothing is kept for it.
		assert !v3_files_keep_identities([source], identities)
		return
	}
	assert v3_files_keep_identities([source], identities)
	assert !v3_files_keep_identities([source, source], identities)
	assert !v3_files_keep_identities([source], [''])
	os.write_file(source, 'fn main() { println(1) }\n')!
	assert !v3_files_keep_identities([source], identities)
}

fn test_program_executable_link_signature_tells_builds_apart() {
	base := v3_program_executable_link_signature(['-lm'], false, ['strict=false'], '')
	assert base == v3_program_executable_link_signature(['-lm'], false, ['strict=false'], '')
	assert base != v3_program_executable_link_signature(['-lm', '-lz'], false, ['strict=false'], '')
	assert base != v3_program_executable_link_signature(['-lm'], true, ['strict=false'], '')
	assert base != v3_program_executable_link_signature(['-lm'], false, ['strict=true'], '')
}

fn test_a_command_that_names_the_time_of_the_compilation_is_asked_about_it() {
	named := v3_program_link_inputs(['-o', 'out', 'src.c', '-DBUILT=__TIME__'], '', []string{},
		'/build')
	assert named.unknown == '' && named.reason().contains('names a macro for the time')
	part := v3_program_link_inputs(['-o', 'out', 'src.c', '-DHEAD=__TI', '-DTEXT="ME__"'],
		'', []string{}, '/build')
	assert part.reason() == '' && part.time_parts == ['__TI']
	plain := v3_program_link_inputs(['-o', 'out', 'src.c', '-DTIMEOUT=3'], '', []string{},
		'/build')
	assert plain.reason() == '' && plain.time_parts == []
	// An argument is a text of its own: what opens a comment in one hides nothing
	// of the next.
	apart := v3_program_link_inputs(['-o', 'out', 'src.c', '-DNOTE=/*x', '-DHEAD=__TI', '-DTAIL=ME__'],
		'', []string{}, '/build')
	assert apart.time_parts == ['ME__', '__TI']
}

fn test_a_variable_that_makes_the_compiler_write_a_file_leaves_no_executable() {
	saved := os.getenv_opt('DEPENDENCIES_OUTPUT')
	defer {
		if value := saved {
			os.setenv('DEPENDENCIES_OUTPUT', value, true)
		} else {
			os.unsetenv('DEPENDENCIES_OUTPUT')
		}
	}
	os.unsetenv('DEPENDENCIES_OUTPUT')
	assert v3_program_link_inputs(['-o', 'out', 'src.c'], '', []string{}, '/build').unknown == ''
	os.setenv('DEPENDENCIES_OUTPUT', '/tmp/deps.d', true)
	assert v3_program_link_inputs(['-o', 'out', 'src.c'], '', []string{}, '/build').unknown.contains('`DEPENDENCIES_OUTPUT` makes the compiler write a file')
}

fn test_library_search_of_a_compiler_is_asked_again_in_another_environment() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_library_search_env_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	manager := modulecache.new_manager(os.join_path(root, 'cache'), 'salt', true, '', '')
	// A compiler that searches where a variable of its environment sends it, as
	// GCC does with `GCC_EXEC_PREFIX`, and that leaves a line for each run.
	compiler := os.join_path(root, 'searching-cc')
	runs := os.join_path(root, 'runs')
	os.write_file(compiler, '#!/bin/sh\necho run >> ${runs}\necho "libraries: =\${GCC_EXEC_PREFIX}lib"\n')!
	os.chmod(compiler, 0o755)!
	saved := os.getenv_opt('GCC_EXEC_PREFIX')
	defer {
		if value := saved {
			os.setenv('GCC_EXEC_PREFIX', value, true)
		} else {
			os.unsetenv('GCC_EXEC_PREFIX')
		}
	}
	os.setenv('GCC_EXEC_PREFIX', '/first/', true)
	assert '/first/lib' in v3_default_link_library_dirs(&manager, compiler, []string{}, '', '')
	assert '/first/lib' in v3_default_link_library_dirs(&manager, compiler, []string{}, '', '')
	assert os.read_lines(runs)!.len == 1
	os.setenv('GCC_EXEC_PREFIX', '/second/', true)
	second := v3_default_link_library_dirs(&manager, compiler, []string{}, '', '')
	assert '/second/lib' in second && '/first/lib' !in second
	assert os.read_lines(runs)!.len == 2
}

fn age_unchanged_build_source(path string) ! {
	// Every fixture must predate the test process, even in a long-running suite.
	timestamp := i64(1_700_000_000)
	os.utime(path, timestamp, timestamp)!
}

struct ReceiptFixture {
	root        string
	source_dir  string
	cache_dir   string
	source      string
	header      string
	executable  string
	destination string
}

fn receipt_fixture(name string) !ReceiptFixture {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_unchanged_build_${name}_${os.getpid()}')
	source_dir := os.join_path(root, 'source')
	fixture := ReceiptFixture{
		root:        root
		source_dir:  source_dir
		cache_dir:   os.join_path(root, 'cache')
		source:      os.join_path(source_dir, 'main.v')
		header:      os.join_path(source_dir, 'native.h')
		executable:  os.join_path(root, 'app')
		destination: os.join_path(root, 'restored')
	}
	os.mkdir_all(source_dir)!
	os.write_file(fixture.source, 'fn main() {}\n')!
	os.write_file(fixture.header, 'static inline int native_value(void) { return 1; }\n')!
	age_unchanged_build_source(fixture.source)!
	age_unchanged_build_source(fixture.header)!
	age_unchanged_build_source(source_dir)!
	os.write_file(fixture.executable, 'executable bytes')!
	return fixture
}

fn (f ReceiptFixture) receipt() UnchangedBuildReceipt {
	return UnchangedBuildReceipt{
		sources: [f.source]
		files:   [f.header]
		dirs:    [f.source_dir]
	}
}

fn test_file_sha256_streams_large_inputs() {
	root := os.join_path(os.vtmp_dir(), 'v3_file_sha256_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(root)!
	path := os.join_path(root, 'large.bin')
	content := []u8{len: 256 * 1024, init: u8(`v`)}
	os.write_file_array(path, content)!
	digest := v3_file_sha256_hex(path)?
	assert digest == sha256.sum(content).hex()
}

fn test_unchanged_build_cache_restores_and_invalidates_source_change() {
	f := receipt_fixture('source')!
	defer { os.rmdir_all(f.root) or {} }
	assert v3_publish_unchanged_build(f.cache_dir, 'test', f.executable, v3_unchanged_build_stamp(f.receipt(), f.cache_dir, ''))
	assert v3_restore_unchanged_build(f.cache_dir, 'test', f.destination, '', &pref.Preferences{})
	assert os.read_file(f.destination)! == 'executable bytes'
	// A new timestamp with the same content keeps the receipt.
	os.utime(f.source, time.utc().unix() - 5, time.utc().unix() - 5)!
	assert v3_restore_unchanged_build(f.cache_dir, 'test', f.destination, '', &pref.Preferences{})
	os.write_file(f.source, 'fn main() { println("changed") }\n')!
	assert !v3_restore_unchanged_build(f.cache_dir, 'test', f.destination, '', &pref.Preferences{})
}

fn test_unchanged_build_cache_invalidates_native_header_change() {
	f := receipt_fixture('header')!
	defer { os.rmdir_all(f.root) or {} }
	assert v3_publish_unchanged_build(f.cache_dir, 'test', f.executable, v3_unchanged_build_stamp(f.receipt(), f.cache_dir, ''))
	assert v3_restore_unchanged_build(f.cache_dir, 'test', f.destination, '', &pref.Preferences{})
	os.write_file(f.header, 'static inline int native_value(void) { return 2; }\n')!
	assert !v3_restore_unchanged_build(f.cache_dir, 'test', f.destination, '', &pref.Preferences{})
}

fn test_unchanged_build_cache_invalidates_new_source_file() {
	f := receipt_fixture('new_file')!
	defer { os.rmdir_all(f.root) or {} }
	assert v3_publish_unchanged_build(f.cache_dir, 'test', f.executable, v3_unchanged_build_stamp(f.receipt(), f.cache_dir, ''))
	os.write_file(os.join_path(f.source_dir, 'added.v'), 'fn added() {}\n')!
	assert !v3_restore_unchanged_build(f.cache_dir, 'test', f.destination, '', &pref.Preferences{})
}

fn test_unchanged_build_cache_checks_build_time_values() {
	f := receipt_fixture('build_time')!
	defer { os.rmdir_all(f.root) or {} }
	os.write_file(f.source, 'fn main() { println(@BUILD_DATE) }\n')!
	age_unchanged_build_source(f.source)!
	assert v3_publish_unchanged_build(f.cache_dir, 'test', f.executable, v3_unchanged_build_stamp(f.receipt(), f.cache_dir, '2026-11-08 1'))
	assert v3_restore_unchanged_build(f.cache_dir, 'test', f.destination, '2026-11-08 1', &pref.Preferences{})
	assert !v3_restore_unchanged_build(f.cache_dir, 'test', f.destination, '2026-11-09 2', &pref.Preferences{})
}

fn test_unchanged_build_cache_rejects_a_changed_cached_executable() {
	f := receipt_fixture('executable')!
	defer { os.rmdir_all(f.root) or {} }
	assert v3_publish_unchanged_build(f.cache_dir, 'test', f.executable, v3_unchanged_build_stamp(f.receipt(), f.cache_dir, ''))
	lines := os.read_lines(os.join_path(f.cache_dir, 'test.stamp'))!
	artifact := v3_unchanged_build_artifact_name('test', lines[1].split('\t'))
	assert artifact != ''
	os.write_file(os.join_path(f.cache_dir, artifact), 'other bytes')!
	assert !v3_restore_unchanged_build(f.cache_dir, 'test', f.destination, '', &pref.Preferences{})
}

fn test_a_new_receipt_leaves_the_executable_of_the_previous_generation_intact() {
	f := receipt_fixture('publication')!
	defer { os.rmdir_all(f.root) or {} }
	stamp := v3_unchanged_build_stamp(f.receipt(), f.cache_dir, '')
	assert stamp.ok
	assert v3_publish_unchanged_build(f.cache_dir, 'test', f.executable, stamp)
	lines := os.read_lines(os.join_path(f.cache_dir, 'test.stamp'))!
	first := os.join_path(f.cache_dir, v3_unchanged_build_artifact_name('test', lines[1].split('\t')))
	os.write_file(f.executable, 'next executable')!
	assert v3_publish_unchanged_build(f.cache_dir, 'test', f.executable, stamp)
	assert os.read_file(first)! == 'executable bytes'
	assert v3_restore_unchanged_build(f.cache_dir, 'test', f.destination, '', &pref.Preferences{})
	assert os.read_file(f.destination)! == 'next executable'
}

fn test_receipt_requires_the_contents_actually_parsed() {
	f := receipt_fixture('parsed_content')!
	defer { os.rmdir_all(f.root) or {} }
	digest := modulecache.file_signature(f.source)
	receipt := UnchangedBuildReceipt{
		...f.receipt()
		source_reads: {
			f.source: V3SourceRead{ signature: digest }
		}
	}
	assert v3_unchanged_build_stamp(receipt, f.cache_dir, '').ok
	aged_write(f.source, 'fn main() { println("different") }\n')!
	assert !v3_unchanged_build_stamp(receipt, f.cache_dir, '').ok
}

fn test_unchanged_build_cache_requires_opt_in_and_honors_opt_out() {
	old_enable := os.getenv('V3_ENABLE_UNCHANGED_BUILD_CACHE')
	old_disable := os.getenv('V3_DISABLE_UNCHANGED_BUILD_CACHE')
	defer {
		os.setenv('V3_ENABLE_UNCHANGED_BUILD_CACHE', old_enable, true)
		os.setenv('V3_DISABLE_UNCHANGED_BUILD_CACHE', old_disable, true)
	}
	os.unsetenv('V3_DISABLE_UNCHANGED_BUILD_CACHE')
	os.unsetenv('V3_ENABLE_UNCHANGED_BUILD_CACHE')
	assert !v3_unchanged_build_cache_opted_in(['-o', 'app', '.'], false)
	os.setenv('V3_ENABLE_UNCHANGED_BUILD_CACHE', '1', true)
	assert v3_unchanged_build_cache_opted_in(['-o', 'app', '.'], false)
	assert !v3_unchanged_build_cache_opted_in(['-nocache', '-o', 'app', '.'], false)
	// The compiler's own restart without the module cache keeps the receipt.
	assert v3_unchanged_build_cache_opted_in(['-nocache', '-o', 'app', '.'], true)
	os.setenv('V3_DISABLE_UNCHANGED_BUILD_CACHE', '1', true)
	assert !v3_unchanged_build_cache_opted_in(['-o', 'app', '.'], false)
}

fn test_parallel_monomorphize_requires_explicit_opt_in() {
	old := os.getenv_opt('V3_PARALLEL_MONOMORPHIZE')
	defer {
		if previous := old {
			os.setenv('V3_PARALLEL_MONOMORPHIZE', previous, true)
		} else {
			os.unsetenv('V3_PARALLEL_MONOMORPHIZE')
		}
	}
	os.unsetenv('V3_PARALLEL_MONOMORPHIZE')
	assert !should_parallel_monomorphize()
	os.setenv('V3_PARALLEL_MONOMORPHIZE', '0', true)
	assert !should_parallel_monomorphize()
	os.setenv('V3_PARALLEL_MONOMORPHIZE', '1', true)
	$if tinyc {
		$if linux && amd64 {
			assert should_parallel_monomorphize()
		} $else {
			assert !should_parallel_monomorphize()
		}
	} $else {
		assert should_parallel_monomorphize()
	}
}

fn test_default_build_rechecks_compile_time_environment() {
	root := os.join_path(os.vtmp_dir(), 'v3_receipt_env_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(root)!
	source := os.join_path(root, 'main.v')
	executable := os.join_path(root, 'app')
	os.write_file(source, "fn main() { println(\$env('V3_RECEIPT_ENV_REGRESSION')) }\n")!
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	c_compiler := $if windows { 'gcc' } $else { 'clang' }
	mut args := ['-cc', c_compiler]
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << ['-d', 'glibc']
			}
		}
	}
	for expected in ['first', 'second'] {
		mut environment := os.environ()
		environment.delete('VFLAGS')
		environment['V3CACHE'] = os.join_path(root, 'cache')
		environment['V3_RECEIPT_ENV_REGRESSION'] = expected
		mut compiler := os.new_process(@VEXE)
		compiler.set_environment(environment)
		compiler.set_args([...args, '-o', executable, source])
		compiler.set_redirect_stdio_merged()
		compiler.run()
		output := compiler.stdout_slurp()
		compiler.wait()
		code := compiler.code
		compiler.close()
		assert code == 0, output
		mut program := os.new_process(executable)
		program.set_redirect_stdio()
		program.run()
		result := program.stdout_slurp()
		program.wait()
		program_code := program.code
		program.close()
		assert program_code == 0
		assert result.trim_space() == expected
	}
}

fn test_unchanged_build_cache_does_not_vouch_for_a_file_changed_during_the_build() {
	f := receipt_fixture('changed_during_build')!
	defer { os.rmdir_all(f.root) or {} }
	// Written after the build started: the build may have read the old text.
	time.sleep(20 * time.millisecond)
	os.write_file(f.header, 'static inline int native_value(void) { return 3; }\n')!
	assert !v3_unchanged_build_stamp(f.receipt(), f.cache_dir, '').ok
}

fn test_unchanged_build_entry_key_belongs_to_this_process() {
	old := os.getenv(v3_internal_receipt_entry_env)
	defer {
		os.setenv(v3_internal_receipt_entry_env, old, true)
	}
	os.unsetenv(v3_internal_receipt_entry_env)
	v3_note_unchanged_build_entry_key('first')
	// The key of the build the user started stays; a restart notes nothing new.
	v3_note_unchanged_build_entry_key('second')
	assert v3_unchanged_build_entry_key() == 'first'
	// A build of another program started by this one has another pid.
	os.setenv(v3_internal_receipt_entry_env, '${os.getpid() + 1}:other', true)
	assert v3_unchanged_build_entry_key() == ''
}

fn aged_write(path string, content string) ! {
	os.mkdir_all(os.dir(path))!
	os.write_file(path, content)!
	age_unchanged_build_source(path)!
}

// native_receipt_inputs is a receipt of a build of the fixture with `flags`.
fn native_receipt_inputs(f ReceiptFixture, flags []string) UnchangedBuildInputs {
	return UnchangedBuildInputs{
		sources:        [f.source]
		dirs:           [f.source_dir]
		output_dir:     f.root
		output_listing: v3_unchanged_build_listing_signature(f.root)
		flags:          flags
		cache_dir:      f.cache_dir
		project_roots:  [f.root]
	}
}

// publish_native_receipt records a receipt prepared from `inputs` under `key`,
// with the native inputs `native` that the C compiler and the linker told.
fn publish_native_receipt(f ReceiptFixture, key string, inputs UnchangedBuildInputs, native UnchangedBuildNativeInputs) {
	age_unchanged_build_source(f.source_dir) or { panic(err) }
	stamp := v3_unchanged_build_with_native_inputs(v3_unchanged_build_prepare(inputs), native)
	assert stamp.ok
	assert v3_publish_unchanged_build(f.cache_dir, key, f.executable, stamp)
	assert v3_restore_unchanged_build(f.cache_dir, key, f.destination, '', &pref.Preferences{})
}

fn compiled_unit_issue(root string, args []string, unit string) string {
	build_dir := os.join_path(root, 'build')
	os.mkdir_all(build_dir) or { panic(err) }
	os.write_file(os.join_path(build_dir, 'src.c'), unit) or { panic(err) }
	mut command := ['-ffreestanding', ...args]
	$if macos {
		// An implicit Apple SDK adds SDKSettings.json even for a freestanding unit.
		command << ['-isysroot', '/']
	}
	command << ['-w', '-c', '-o', 'src.o', 'src.c', '-MD', '-MF', v3_program_dependency_file]
	result := cmdexec.run_in('cc', command, build_dir)
	assert result.exit_code == 0, result.output
	return v3_receipt_unit_issue(command, build_dir, 'src.c')
}

fn test_receipt_accepts_a_headerless_unit_and_requires_its_compiler_report() {
	f := receipt_fixture('told_headers')!
	defer { os.rmdir_all(f.root) or {} }
	assert compiled_unit_issue(f.root, [], 'int value(void) { return 1; }\n') == ''
	build := os.join_path(f.root, 'build')
	depfile := os.join_path(build, v3_program_dependency_file)
	for report in ['', 'broken', 'out: other.c\n'] {
		os.write_file(depfile, report)!
		assert v3_receipt_unit_issue(['src.c'], build, 'src.c').contains('did not report')
	}
	// A native input in the private build directory is still a header.
	os.write_file(os.join_path(build, 'local.h'), '#define VALUE 1\n')!
	assert compiled_unit_issue(f.root, [], '#include "local.h"\nint value = VALUE;\n') == v3_native_header_cache_bypass
}

fn test_receipt_does_not_inspect_headers_for_cache_eligibility() {
	f := receipt_fixture('opaque_header')!
	defer { os.rmdir_all(f.root) or {} }
	include := os.join_path(f.root, 'include')
	header := os.join_path(include, 'choice.h')
	unit := '#include <choice.h>\n'
	for content in [
		'static const char *built = __TIME__;\n',
		'#if __has_include("optional.h")\n#include "optional.h"\n#endif\n',
		'static int value(void) { return 1; }\n',
	] {
		aged_write(header, content)!
		assert compiled_unit_issue(f.root, ['-I', include], unit) == v3_native_header_cache_bypass
	}
}

fn test_receipt_rejects_generated_time_macros_and_optional_header_lookups() {
	f := receipt_fixture('unit_time')!
	defer { os.rmdir_all(f.root) or {} }
	assert compiled_unit_issue(f.root, [], 'const char *built = __DATE__;\n').contains('time of its compilation')
	unit := '#if __has_include("optional.h")\n#include "optional.h"\n#endif\n'
	assert compiled_unit_issue(f.root, [], unit) == v3_native_header_cache_bypass
}

fn test_receipt_requires_a_single_translation_unit() {
	args := ['-x', 'c', '/p/native.h', '-x', 'none', 'src.c']
	assert v3_receipt_unit_issue(args, os.vtmp_dir(), 'src.c').contains('found 2')
}

fn test_receipt_is_not_recorded_for_a_file_that_changed_while_the_build_read_it() {
	f := receipt_fixture('changed_link')!
	defer { os.rmdir_all(f.root) or {} }
	archive := os.join_path(f.root, 'libnative.a')
	aged_write(archive, '!<arch>\n')!
	stamp := v3_unchanged_build_prepare(native_receipt_inputs(f, []))
	assert v3_unchanged_build_with_native_inputs(stamp, UnchangedBuildNativeInputs{
		files:      [archive]
		identities: {
			archive: modulecache.file_metadata_signature(archive)
		}
	}).ok
	// A link that came to point at another file before the receipt was recorded.
	assert !v3_unchanged_build_with_native_inputs(stamp, UnchangedBuildNativeInputs{
		files:      [archive]
		identities: {
			archive: 'metadata from before the link'
		}
	}).ok
}

fn test_receipt_is_not_published_with_options_that_hide_inputs() {
	f := receipt_fixture('opaque')!
	defer { os.rmdir_all(f.root) or {} }
	assert !v3_unchanged_build_prepare(native_receipt_inputs(f, ['@response_file'])).ok
}

fn test_receipt_is_not_published_for_a_module_found_above_the_project() {
	f := receipt_fixture('above_project')!
	defer { os.rmdir_all(f.root) or {} }
	mut inputs := native_receipt_inputs(f, [])
	inputs = UnchangedBuildInputs{
		...inputs
		project_roots: [os.join_path(f.root, 'elsewhere')]
	}
	assert !v3_unchanged_build_prepare(inputs).ok
}

fn test_c_object_manifest_is_invalid_when_a_file_appears_at_an_absent_path() {
	root := os.join_path(os.vtmp_dir(), 'v3_object_manifest_absent_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	header := os.join_path(root, 'header.h')
	object := os.join_path(root, 'cached.o')
	absent := os.join_path(root, 'earlier.h')
	aged_write(header, '#define A 1\n')!
	aged_write(object, 'object')!
	manifest := os.join_path(root, 'request.manifest')
	mut stats := CObjectCacheStats{}
	write_c_object_manifest(manifest, object, &CObjectDependencies{
		files:   [header]
		missing: [absent]
	}, mut stats)!
	assert valid_c_object_manifest(manifest, mut stats)? == object
	assert absent in stats.missing_candidates
	os.write_file(absent, '#define A 2\n')!
	if _ := valid_c_object_manifest(manifest, mut stats) {
		assert false, 'the manifest passed over a file at an absent path'
	}
}

fn test_missing_include_candidates_follow_the_order_of_the_search() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_include_candidates_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	first := os.join_path(root, 'first')
	second := os.join_path(root, 'second')
	system := os.join_path(root, 'system')
	frameworks := os.join_path(root, 'frameworks')
	project := os.join_path(root, 'project')
	never := os.join_path(root, 'never')
	os.mkdir_all(first)!
	os.mkdir_all(os.join_path(frameworks, 'Kit.framework', 'Headers'))!
	aged_write(os.join_path(second, 'sub', 'found.h'), '')!
	aged_write(os.join_path(system, 'plain.h'), '')!
	aged_write(os.join_path(frameworks, 'Kit.framework', 'Headers', 'kit.h'), '')!
	aged_write(os.join_path(project, 'own.h'), '')!
	search := V3IncludeSearch{
		dirs:       [first, second, system, frameworks]
		frameworks: [frameworks]
		absent:     [never]
	}
	read := [os.join_path(second, 'sub', 'found.h'), os.join_path(system, 'plain.h'),
		os.join_path(frameworks, 'Kit.framework', 'Headers', 'kit.h'), os.join_path(project, 'own.h')]
	missing := v3_missing_include_candidates(search, [first, second], read, [], time.utc().unix())?
	assert never in missing
	// `sub` is not in `first`: that one path stands for all that would be below it.
	assert os.join_path(first, 'sub') in missing
	assert os.join_path(first, 'plain.h') in missing
	assert os.join_path(second, 'plain.h') in missing
	// The name of a file of a framework, in directories of plain headers.
	assert os.join_path(system, 'Kit') in missing
	// The directory of the program's own header is searched first for all of them.
	assert os.join_path(project, 'plain.h') in missing
	assert !missing.any(it.starts_with(frameworks))
}

fn test_missing_include_candidates_do_not_trust_a_file_newer_than_the_scan() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_include_recent_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	first := os.join_path(root, 'first')
	second := os.join_path(root, 'second')
	aged_write(os.join_path(second, 'found.h'), '')!
	os.mkdir_all(first)!
	os.write_file(os.join_path(first, 'found.h'), '')!
	search := V3IncludeSearch{
		dirs: [first, second]
	}
	before := time.utc().unix() - 5
	if _ := v3_missing_include_candidates(search, [first, second], [os.join_path(second, 'found.h')],
		[], before)
	{
		assert false, 'a header that appeared during the scan was accepted'
	}
}

fn test_receipt_takes_every_form_of_a_library_from_the_link() {
	root := os.join_path(os.vtmp_dir(), 'v3_receipt_libs_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	lib_dir := os.join_path(root, 'lib')
	earlier := os.join_path(root, 'earlier')
	os.mkdir_all(earlier)!
	aged_write(os.join_path(lib_dir, 'libnative.a'), '!<arch>\n')!
	aged_write(os.join_path(lib_dir, 'libnative.so'), '\x7fELF\x02\x01\x01\x00\x00')!
	link := v3_program_link_inputs(['-o', 'out', 'src.c', '-L', earlier, '-L', lib_dir, '-Wl,-Bstatic',
		'-lnative', '-Wl,-Bdynamic'], '', []string{}, root)
	found := v3_unchanged_build_native_inputs(&link, &V3ReceiptHeaders{ told: true, link_reason: link.reason() }, false, &CObjectCacheStats{},
		[]string{})
	assert found.unknown == ''
	// Each is recorded by the path that the linker looks up, not by where it leads.
	assert os.join_path(lib_dir, 'libnative.a') in found.files
	assert os.join_path(lib_dir, 'libnative.so') in found.files
	// A library added earlier in the search would be the one linked.
	assert os.join_path(earlier, 'libnative.a') in found.missing
	assert os.join_path(earlier, 'libnative.so') in found.missing
	unresolved := v3_program_link_inputs(['-o', 'out', 'src.c', '-L', lib_dir, '-lmissing_receipt_lib'],
		'', []string{}, root)
	missing := v3_unchanged_build_native_inputs(&unresolved, &V3ReceiptHeaders{ told: true, link_reason: unresolved.reason() }, false,
		&CObjectCacheStats{}, []string{})
	$if macos {
		// On macOS it may live in the dyld shared cache: the system version stands for it.
		assert missing.unknown == ''
		assert '/System/Library/CoreServices/SystemVersion.plist' in missing.files
	} $else {
		// A library that no directory holds cannot be verified elsewhere.
		assert missing.unknown != ''
	}
}

fn test_receipt_native_inputs_are_not_recorded_when_a_part_was_not_told() {
	untaken := V3ProgramLinkInputs{}
	assert v3_unchanged_build_native_inputs(&untaken, &V3ReceiptHeaders{}, false, &CObjectCacheStats{},
		[]string{}).unknown != ''
	link := V3ProgramLinkInputs{
		taken: true
	}
	// The command compiled the unit, and could not tell its headers.
	assert v3_unchanged_build_native_inputs(&link, &V3ReceiptHeaders{
		unknown: 'no headers'
		told:    true
	}, false, &CObjectCacheStats{}, []string{}).unknown == 'no headers'
	// It compiled no unit, and the program has native inputs of its own.
	assert v3_unchanged_build_native_inputs(&link, &V3ReceiptHeaders{}, true, &CObjectCacheStats{},
		[]string{}).unknown != ''
	// An object built from source has no complete native-input certificate.
	fallback := CObjectCacheStats{
		requests: 1
	}
	assert v3_unchanged_build_native_inputs(&link, &V3ReceiptHeaders{ told: true }, false, &fallback,
		[]string{}).unknown != ''
	// The reason of the link is taken from before the headers were added.
	blocked := V3ProgramLinkInputs{
		taken:   true
		unknown: 'native headers require C compiler processing'
	}
	assert v3_unchanged_build_native_inputs(&blocked, &V3ReceiptHeaders{
		told: true
	}, false, &CObjectCacheStats{}, []string{}).unknown == ''
}

fn test_receipt_native_inputs_track_linker_inputs_and_leave_out_what_the_build_made() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_receipt_objects_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	made := os.join_path(root, 'cache')
	header := os.join_path(root, 'native.h')
	object := os.join_path(made, 'native.o')
	link := V3ProgramLinkInputs{
		taken: true
		files: [object, os.join_path(root, 'libx.a')]
	}
	found := v3_unchanged_build_native_inputs(&link, &V3ReceiptHeaders{ told: true }, false,
		&CObjectCacheStats{}, [made])
	assert found.files == [os.join_path(root, 'libx.a')]

	mut objects := CObjectCacheStats{}
	aged_write(header, '#define VALUE 1\n')!
	objects.file_signatures[header] = modulecache.file_signature(header)
	assert v3_unchanged_build_native_inputs(&link, &V3ReceiptHeaders{ told: true }, false,
		&objects, [made]).unknown.contains('C object was built from source')
}

// publish_receipt records `receipt` under `key` and checks that it restores.
fn publish_receipt(f ReceiptFixture, key string, receipt UnchangedBuildReceipt) {
	stamp := v3_unchanged_build_stamp(receipt, f.cache_dir, '')
	assert stamp.ok
	assert v3_publish_unchanged_build(f.cache_dir, key, f.executable, stamp)
	assert v3_restore_unchanged_build(f.cache_dir, key, f.destination, '', &pref.Preferences{})
}

fn test_receipt_sees_a_library_link_that_comes_to_point_elsewhere() {
	f := receipt_fixture('library_link')!
	defer { os.rmdir_all(f.root) or {} }
	lib_dir := os.join_path(f.root, 'lib')
	aged_write(os.join_path(lib_dir, 'one.a'), '!<arch>\none\n')!
	aged_write(os.join_path(lib_dir, 'two.a'), '!<arch>\ntwo\n')!
	link := os.join_path(lib_dir, 'libreceipt.a')
	os.symlink('one.a', link)!
	inputs := v3_program_link_inputs(['-o', 'out', 'src.c', '-L', lib_dir, '-Wl,-Bstatic', '-lreceipt',
		'-Wl,-Bdynamic'], '', []string{}, f.root)
	found := v3_unchanged_build_native_inputs(&inputs, &V3ReceiptHeaders{ told: true, link_reason: inputs.reason() }, false, &CObjectCacheStats{},
		[]string{})
	assert found.unknown == ''
	// The linker opens the archive by the path that it looks up.
	assert link in found.files
	publish_native_receipt(f, 'library_link', native_receipt_inputs(f, []), found)
	// Both archives stay; only the link that the linker finds changes.
	os.rm(link)!
	os.symlink('two.a', link)!
	assert !v3_restore_unchanged_build(f.cache_dir, 'library_link', f.destination, '', &pref.Preferences{})
}

fn test_receipt_sees_a_module_directory_link_that_comes_to_point_elsewhere() {
	f := receipt_fixture('module_link')!
	defer { os.rmdir_all(f.root) or {} }
	first := os.join_path(f.root, 'store', 'one')
	second := os.join_path(f.root, 'store', 'two')
	aged_write(os.join_path(first, 'value.v'), 'module value\n\npub fn get() int {\n\treturn 1\n}\n')!
	aged_write(os.join_path(second, 'value.v'), 'module value\n\npub fn get() int {\n\treturn 2\n}\n')!
	age_unchanged_build_source(first)!
	age_unchanged_build_source(second)!
	os.mkdir_all(os.join_path(f.source_dir, 'deps'))!
	link := os.join_path(f.source_dir, 'deps', 'value')
	os.symlink(first, link)!
	found_as := os.join_path(link, 'value.v')
	real := os.real_path(found_as)
	publish_native_receipt(f, 'module_link', UnchangedBuildInputs{
		...native_receipt_inputs(f, [])
		sources:        [f.source, real]
		dirs:           [f.source_dir, os.dir(real)]
		source_lookups: {
			found_as: real
		}
		// The sources of a build are its resolved paths.
		project_roots:  [f.root, os.real_path(f.root)]
	}, UnchangedBuildNativeInputs{})
	os.rm(link)!
	os.symlink(second, link)!
	assert !v3_restore_unchanged_build(f.cache_dir, 'module_link', f.destination, '', &pref.Preferences{})
}

fn test_receipt_is_not_published_with_an_unknown_linker_option() {
	link := v3_program_link_inputs(['-o', 'out', 'src.c', '-Wl,--reads-a-file-we-do-not-know'],
		'', []string{}, os.vtmp_dir())
	assert v3_unchanged_build_native_inputs(&link, &V3ReceiptHeaders{}, false, &CObjectCacheStats{},
		[]string{}).unknown != ''
}

fn test_receipt_covers_the_manifest_that_selects_the_sources() {
	f := receipt_fixture('manifest')!
	defer { os.rmdir_all(f.root) or {} }
	manifest := os.join_path(f.source_dir, 'v.mod')
	os.mkdir_all(os.join_path(f.source_dir, 'one'))!
	age_unchanged_build_source(os.join_path(f.source_dir, 'one'))!
	aged_write(manifest, "Module{ name: 'p' subdirs: ['one'] }\n")!
	publish_native_receipt(f, 'manifest', native_receipt_inputs(f, []), UnchangedBuildNativeInputs{})
	aged_write(manifest, "Module{ name: 'p' subdirs: ['two'] }\n")!
	assert !v3_restore_unchanged_build(f.cache_dir, 'manifest', f.destination, '', &pref.Preferences{})
}

fn test_project_manifest_inputs_walk_up_to_the_nearest_manifest() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_manifest_walk_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	project := os.join_path(root, 'project')
	source_dir := os.join_path(project, 'src', 'deep')
	selected := os.join_path(project, 'selected', 'below')
	os.mkdir_all(source_dir)!
	os.mkdir_all(selected)!
	aged_write(os.join_path(project, 'v.mod'), "Module{ name: 'p' subdirs: ['selected', 'absent'] }\n")!
	found := v3_project_manifest_inputs([source_dir])
	assert os.real_path(os.join_path(project, 'v.mod')) in found.files
	assert project in found.dirs
	// A manifest created nearer to the sources would be the one that counts.
	assert os.join_path(source_dir, 'v.mod') in found.missing
	assert os.join_path(project, 'src', 'v.mod') in found.missing
	assert os.join_path(project, 'src', '.v.mod.stop') in found.missing
	assert !found.missing.any(it == os.join_path(root, 'v.mod'))
	// A directory that `subdirs` reaches can get sources without any being there yet.
	assert selected in found.dirs
	assert os.join_path(project, 'absent') in found.missing
}

fn test_project_manifest_inputs_cover_projects_inside_the_v_checkout() {
	vroot := os.real_path(@VEXEROOT)
	// A project or an example inside the checkout selects its sources with its own manifest.
	project := os.join_path(vroot, 'vlib', 'v', 'tests', 'project_with_c_code_2')
	found := v3_project_manifest_inputs([project])
	assert os.join_path(project, 'v.mod') in found.files
	assert project in found.dirs
	// A module of vlib reads the manifest of its own directory.
	x11 := os.join_path(vroot, 'vlib', 'x', 'x11')
	assert os.join_path(x11, 'v.mod') in v3_project_manifest_inputs([x11]).files
}

fn test_manifest_subdirs_are_recorded_by_the_path_that_leads_to_them() {
	root := os.join_path(os.vtmp_dir(), 'v3_manifest_link_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	project := os.join_path(root, 'project')
	os.mkdir_all(os.join_path(root, 'store', 'one'))!
	os.mkdir_all(project)!
	aged_write(os.join_path(project, 'v.mod'), "Module{ name: 'p' subdirs: ['selected'] }\n")!
	os.symlink(os.join_path(root, 'store', 'one'), os.join_path(project, 'selected'))!
	found := v3_project_manifest_inputs([project])
	assert os.join_path(project, 'v.mod') in found.files
	assert os.join_path(project, 'selected') in found.dirs
}

fn test_receipt_is_not_published_for_a_module_above_a_project_inside_the_v_checkout() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_receipt_in_vroot_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	vroot := os.join_path(root, 'vroot')
	project := os.join_path(vroot, 'examples', 'a', 'b', 'project')
	above := os.join_path(vroot, 'examples', 'foo')
	os.mkdir_all(os.join_path(vroot, 'vlib', 'builtin'))!
	aged_write(os.join_path(project, 'v.mod'), "Module{ name: 'project' }\n")!
	aged_write(os.join_path(project, 'main.v'), 'import foo\n\nfn main() {}\n')!
	aged_write(os.join_path(above, 'foo.v'), 'module foo\n')!
	prefs := &pref.Preferences{
		vroot:                  vroot
		module_resolution_root: project
	}
	project_roots := v3_unchanged_build_roots(prefs)
	assert v3_path_is_below_one_of(os.join_path(project, 'main.v'), project_roots)
	assert v3_path_is_below_one_of(os.join_path(vroot, 'vlib', 'builtin', 'builtin.v'),
		project_roots)
	// A module found by walking up from the project is outside it, also in the checkout.
	assert !v3_path_is_below_one_of(os.join_path(above, 'foo.v'), project_roots)
}

fn test_c_link_plan_is_invalid_when_a_file_appears_at_an_absent_path() {
	root := os.join_path(os.vtmp_dir(), 'v3_link_plan_absent_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(root)!
	plan := os.join_path(root, 'link.manifest')
	absent := os.join_path(root, 'object.o')
	mut stats := CObjectCacheStats{}
	stats.missing_candidates[absent] = true
	write_c_link_plan(plan, []string{}, &stats)!
	mut read_stats := CObjectCacheStats{}
	assert valid_c_link_plan(plan, mut read_stats) != none
	os.write_file(absent, 'object')!
	assert valid_c_link_plan(plan, mut read_stats) == none
}

fn test_unused_receipts_are_trimmed() {
	root := os.join_path(os.vtmp_dir(), 'v3_receipt_trim_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(root)!
	old := time.utc().unix() - (c_dependency_manifest_unused_days + 1) * 24 * 3600
	os.write_file(os.join_path(root, 'kept.stamp'), '${v3_unchanged_build_cache_version}\nkept.1.exe\tsignature\n')!
	for name in ['old.stamp', 'old.1.exe', 'orphan.1.exe', 'native_probe_old.c', 'kept.1.exe'] {
		path := os.join_path(root, name)
		os.write_file(path, '')!
		os.utime(path, old, old)!
	}
	trim_unchanged_build_cache(root)
	mut left := os.ls(root)!.filter(it != 'receipts.trim')
	left.sort()
	assert left == ['kept.1.exe', 'kept.stamp']
}

fn test_pkgconfig_directive_packages_skip_options_and_versions() {
	assert v3_pkgconfig_packages('--cflags --libs gtk+-3.0 >= 3.24 glib-2.0') == [
		'gtk+-3.0',
		'glib-2.0',
	]
	assert v3_pkgconfig_packages('sdl2') == ['sdl2']
}

fn test_pkgconfig_files_follow_requirements() {
	if os.find_abs_path_of_executable('pkg-config') or { '' } == '' {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_receipt_pkgconfig_${os.getpid()}')
	old_path := os.getenv('PKG_CONFIG_PATH')
	defer {
		os.setenv('PKG_CONFIG_PATH', old_path, true)
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'receiptbase.pc'), 'Name: receiptbase\nDescription: base\nVersion: 1\nCflags: -I/tmp/receiptbase\n')!
	os.write_file(os.join_path(root, 'receipttop.pc'), 'Name: receipttop\nDescription: top\nVersion: 1\nRequires: receiptbase\nLibs: -lreceipttop\n')!
	os.setenv('PKG_CONFIG_PATH', root, true)
	found := v3_pkgconfig_files(['receipttop'])
	if cmdexec.run('pkg-config', ['--print-requires', 'receipttop']).exit_code != 0 {
		// Perl's PkgConfig, the `pkg-config` of Strawberry Perl on the Windows
		// runners, has no --print-requires: the requirements of a package are not
		// known then, and a build that asks for it is not reused.
		assert !found.ok
		return
	}
	assert found.ok, found.reason
	assert os.join_path(root, 'receipttop.pc') in found.files
	assert os.join_path(root, 'receiptbase.pc') in found.files
	assert root in found.dirs
	assert !v3_pkgconfig_files(['receipt_missing_package']).ok
}

fn test_tracked_dependencies_search_the_directory_of_the_unit_first() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_unit_quote_dir_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	native := os.join_path(root, 'native')
	later := os.join_path(root, 'later')
	aged_write(os.join_path(later, 'choice.h'), '#define CHOICE 1\n')!
	source := os.join_path(native, 'native.c')
	aged_write(source, '#include "choice.h"\nint native_value(void) { return CHOICE; }\n')!
	deps := c_object_tracked_dependencies('cc', ['-I', later, '-x', 'c', '-w'], source,
		'', os.join_path(root, 'cache'))
	assert !deps.used_fallback
	assert deps.files.any(it.ends_with('later/choice.h'))
	// A `choice.h` beside the unit would be included instead.
	assert os.join_path(native, 'choice.h') in deps.missing
}

fn test_missing_include_candidates_start_in_the_directory_of_the_unit() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_unit_candidates_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	later := os.join_path(root, 'later')
	native := os.join_path(root, 'native')
	aged_write(os.join_path(later, 'choice.h'), '')!
	os.mkdir_all(native)!
	search := V3IncludeSearch{
		dirs: [later]
	}
	read := [os.join_path(later, 'choice.h')]
	unit := os.join_path(native, 'native.c')
	missing := v3_missing_include_candidates(search, [later], read, [unit], time.utc().unix())?
	assert os.join_path(native, 'choice.h') in missing
	without_unit := v3_missing_include_candidates(search, [later], read, [], time.utc().unix())?
	assert os.join_path(native, 'choice.h') !in without_unit
}

fn test_receipt_knows_an_output_directory_of_sources_through_a_link() {
	f := receipt_fixture('output_source_link')!
	link := f.root + '_link'
	defer {
		os.rm(link) or {}
		os.rmdir_all(f.root) or {}
	}
	os.mkdir_all(f.cache_dir)!
	os.symlink(f.root, link)!
	age_unchanged_build_source(f.root)!
	receipt := UnchangedBuildReceipt{
		...f.receipt()
		dirs:           [f.source_dir, link]
		output_dir:     os.real_path(f.root)
		output_listing: v3_unchanged_build_listing_signature(os.real_path(f.root))
	}
	stamp := v3_unchanged_build_stamp(receipt, f.cache_dir, '')
	assert stamp.ok
	assert v3_publish_unchanged_build(f.cache_dir, 'output_link', f.executable, stamp)
	// The executable written into the directory is no new source there.
	assert v3_restore_unchanged_build(f.cache_dir, 'output_link', f.destination, '', &pref.Preferences{})
	assert v3_restore_unchanged_build(f.cache_dir, 'output_link', f.destination, '', &pref.Preferences{})
}

// age_tree gives every file and directory below `root`, and `root` itself, a time
// from before the build: a receipt vouches only for what did not change during it.
fn age_tree(root string) ! {
	mut dirs := [root]
	for dirs.len > 0 {
		dir := dirs.pop()
		for entry in os.ls(dir)! {
			path := os.join_path(dir, entry)
			if os.is_dir(path) {
				dirs << path
			} else {
				age_unchanged_build_source(path)!
			}
		}
		age_unchanged_build_source(dir)!
	}
}

// receipt_project_build builds the V project `project` into `executable` with the
// receipt cache in `cache`, and returns the output of the compiler and the line
// that the executable prints.
fn receipt_project_compile(project string, executable string, cache string, cc string) os.Result {
	mut environment := os.environ()
	environment.delete('VFLAGS')
	environment.delete('V3_DISABLE_UNCHANGED_BUILD_CACHE')
	environment['V3CACHE'] = cache
	environment['V3_CACHE_TRACE'] = '1'
	environment['V3_ENABLE_UNCHANGED_BUILD_CACHE'] = '1'
	environment['V3_CACHE_DISABLE_PROGRAM_EXECUTABLE'] = '1'
	environment['V_MACOS_V3_NO_FALLBACK'] = '1'
	mut compiler := os.new_process(@VEXE)
	compiler.set_environment(environment)
	compiler.set_args(['-cc', cc, '-gc', 'none', '-d', 'no_segfault_handler', '-o', executable,
		project])
	compiler.set_redirect_stdio_merged()
	compiler.run()
	output := compiler.stdout_slurp()
	compiler.wait()
	code := compiler.code
	compiler.close()
	return os.Result{
		exit_code: code
		output:    output
	}
}

// receipt_project_warm_build builds a project whose inputs did not change since its
// last build, which the receipt is expected to replay. The receipt also signs the V
// checkout, which holds the v.mod of vlib, and another test of a parallel run can add
// or remove a file there; after such a miss, the build that recorded the new state
// runs again.
fn receipt_project_warm_build(project string, executable string, cache string, cc string) (string, string) {
	checkout_changes := ['directory changed: ${@VEXEROOT}\n',
		'directory changed: ${os.real_path(@VEXEROOT)}\n']
	for _ in 0 .. 2 {
		output, result := receipt_project_build(project, executable, cache, cc)
		if !checkout_changes.any(output.contains(it)) {
			return output, result
		}
	}
	return receipt_project_build(project, executable, cache, cc)
}

fn receipt_project_build(project string, executable string, cache string, cc string) (string, string) {
	compiled := receipt_project_compile(project, executable, cache, cc)
	assert compiled.exit_code == 0, compiled.output
	result := os.exec([executable])
	assert result.exit_code == 0, result.output
	return compiled.output, result.output.trim_space()
}

// Check that a native project runs the normal build on both unchanged and edited inputs.
fn receipt_project_rebuilds(root string, project string, change fn () !) ! {
	cc := $if windows { 'gcc' } $else { 'clang' }
	if os.find_abs_path_of_executable(cc) or { '' } == '' {
		return
	}
	age_tree(project)!
	executable := os.join_path(root, 'out', 'app')
	os.mkdir_all(os.dir(executable))!
	age_unchanged_build_source(os.dir(executable))!
	cache := os.join_path(root, 'cache')
	first_output, first := receipt_project_build(project, executable, cache, cc)
	assert first == '1'
	assert !first_output.contains('unchanged build cache recorded'), first_output
	again_output, again := receipt_project_build(project, executable, cache, cc)
	assert again == '1'
	assert !again_output.contains('unchanged build cache hit'), again_output
	change()!
	changed_output, changed := receipt_project_build(project, executable, cache, cc)
	assert changed == '2', changed_output
	assert !changed_output.contains('unchanged build cache hit'), changed_output
}

fn test_receipt_rejects_source_lookup_changed_after_preparation() {
	f := receipt_fixture('lookup_publication')!
	defer { os.rmdir_all(f.root) or {} }
	target := os.join_path(f.source_dir, 'target.txt')
	other := os.join_path(f.source_dir, 'other.txt')
	aged_write(target, 'fn main() {}\n')!
	aged_write(other, 'fn main() {}\n')!
	os.rm(f.source)!
	os.symlink(target, f.source)!
	receipt := UnchangedBuildReceipt{
		sources:        [target]
		source_lookups: {
			f.source: target
		}
		dirs:           [f.source_dir]
		output_dir:     f.source_dir
		output_listing: v3_unchanged_build_listing_signature(f.source_dir)
	}
	stamp := v3_unchanged_build_stamp(receipt, f.cache_dir, '')
	assert stamp.ok
	os.rm(f.source)!
	os.symlink(other, f.source)!
	assert !v3_unchanged_build_stamp(receipt, f.cache_dir, '').ok
	assert !v3_publish_unchanged_build(f.cache_dir, 'lookup_publication', f.executable, stamp)
}

fn test_receipt_rechecks_a_direct_source_replaced_with_a_symlink() {
	f := receipt_fixture('direct_source')!
	defer { os.rmdir_all(f.root) or {} }
	target := os.join_path(f.source_dir, 'target.txt')
	aged_write(target, os.read_file(f.source)!)!
	publish_receipt(f, 'direct_source', UnchangedBuildReceipt{
		sources:        [f.source]
		dirs:           [f.source_dir]
		output_dir:     f.source_dir
		output_listing: v3_unchanged_build_listing_signature(f.source_dir)
	})
	os.rm(f.source)!
	os.symlink(target, f.source)!
	assert modulecache.file_signature(f.source) == modulecache.file_signature(target)
	assert !v3_restore_unchanged_build(f.cache_dir, 'direct_source', f.destination, '', &pref.Preferences{})
}

fn test_receipt_checks_the_output_listing_from_before_source_selection() {
	f := receipt_fixture('output_listing')!
	defer { os.rmdir_all(f.root) or {} }
	receipt := UnchangedBuildReceipt{
		...f.receipt()
		output_dir:     f.source_dir
		output_listing: v3_unchanged_build_listing_signature(f.source_dir)
	}
	os.mkdir(os.join_path(f.source_dir, '.app.v3cc.1.2.3'))!
	publish_receipt(f, 'output_listing', receipt)
	// The substring alone does not make this a compiler scratch directory.
	os.write_file(os.join_path(f.source_dir, 'choice.v3cc.extra.v'), 'module main\n')!
	assert !v3_unchanged_build_stamp(receipt, f.cache_dir, '').ok
	assert !v3_restore_unchanged_build(f.cache_dir, 'output_listing', f.destination, '',
		&pref.Preferences{})
}

fn test_receipt_rechecks_source_symlinks_in_the_output_directory() {
	$if macos || linux {
		if !os.is_executable(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')) {
			return
		}
		root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_receipt_source_link_${os.getpid()}')
		defer { os.rmdir_all(root) or {} }
		project := os.join_path(root, 'project')
		os.mkdir_all(project)!
		os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'source_link' }\n")!
		aged_write(os.join_path(project, 'versions', 'one.txt'), "fn main() { word := 'one'; println(word) }\n")!
		aged_write(os.join_path(project, 'versions', 'two.txt'), "fn main() { word := 'two'; println(word) }\n")!
		aged_write(os.join_path(project, 'extra.txt'), 'module main\n')!
		main := os.join_path(project, 'main.v')
		alias_path := os.join_path(project, 'zz_alias.v')
		os.symlink('versions/one.txt', main)!
		os.symlink('versions/one.txt', alias_path)!
		age_tree(project)!
		executable := os.join_path(project, 'app')
		cache := os.join_path(project, 'cache')
		first_output, first := receipt_project_build(project, executable, cache, 'tcc')
		assert first == 'one', first_output
		assert first_output.contains('unchanged build cache recorded'), first_output
		warm_output, warm := receipt_project_warm_build(project, executable, cache, 'tcc')
		assert warm == 'one', warm_output
		assert warm_output.contains('unchanged build cache hit'), warm_output
		// The selected path and the listing stay the same, but the formerly
		// deduplicated alias is now another source in the build.
		os.rm(alias_path)!
		os.symlink('extra.txt', alias_path)!
		alias_output, after_alias := receipt_project_build(project, executable, cache, 'tcc')
		assert after_alias == 'one', alias_output
		assert alias_output.contains('source lookup changed: ${alias_path}'), alias_output
		assert !alias_output.contains('unchanged build cache hit'), alias_output
		stable_output, stable := receipt_project_warm_build(project, executable, cache, 'tcc')
		assert stable == 'one', stable_output
		assert stable_output.contains('unchanged build cache hit'), stable_output
		// Retarget the selected path without changing either source target.
		os.rm(main)!
		os.symlink('versions/two.txt', main)!
		changed_output, changed := receipt_project_build(project, executable, cache, 'tcc')
		assert changed == 'two', changed_output
		assert changed_output.contains('source lookup changed: ${main}'), changed_output
		assert !changed_output.contains('unchanged build cache hit'), changed_output
		warm_changed_output, warm_changed := receipt_project_warm_build(project, executable, cache, 'tcc')
		assert warm_changed == 'two', warm_changed_output
		assert warm_changed_output.contains('unchanged build cache hit'), warm_changed_output
	}
}

fn test_receipt_replays_import_resolution_when_an_alias_changes() {
	$if macos || linux {
		if !os.is_executable(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')) {
			return
		}
		root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_receipt_import_alias_${os.getpid()}')
		defer { os.rmdir_all(root) or {} }
		project := os.join_path(root, 'project')
		aged_write(os.join_path(project, 'v.mod'), "Module { name: 'import_alias' }\n")!
		aged_write(os.join_path(project, 'main.v'), 'import pick\nfn main() { println(pick.value()) }\n')!
		aged_write(os.join_path(project, 'one', 'value.v'), "module pick\npub fn value() string { return 'one' }\n")!
		aged_write(os.join_path(project, 'two', 'value.v'), "module pick\npub fn value() string { return 'two' }\n")!
		alias_file := os.join_path(project, 'pick', 'alias.v')
		aged_write(alias_file, "@[alias: '../one']\nmodule pick\n")!
		os.symlink('two', os.join_path(project, 'selected'))!
		age_tree(project)!
		executable := os.join_path(project, 'app')
		cache := os.join_path(root, 'cache')
		_, first := receipt_project_build(project, executable, cache, 'tcc')
		assert first == 'one'
		warm_output, warm := receipt_project_warm_build(project, executable, cache, 'tcc')
		assert warm == 'one', warm_output
		assert warm_output.contains('unchanged build cache hit'), warm_output
		os.write_file(alias_file, "@[alias: '../selected']\nmodule pick\n")!
		changed_output, changed := receipt_project_build(project, executable, cache, 'tcc')
		assert changed == 'two', changed_output
		assert changed_output.contains('an import resolved to a different directory'), changed_output
		assert !changed_output.contains('unchanged build cache hit'), changed_output
		warm_changed_output, warm_changed := receipt_project_warm_build(project, executable, cache, 'tcc')
		assert warm_changed == 'two', warm_changed_output
		assert warm_changed_output.contains('unchanged build cache hit'), warm_changed_output
		// Neither the alias declaration nor its targets changes in this step.
		os.rm(os.join_path(project, 'selected'))!
		os.symlink('one', os.join_path(project, 'selected'))!
		retarget_output, retargeted := receipt_project_build(project, executable, cache, 'tcc')
		assert retargeted == 'one', retarget_output
		assert retarget_output.contains('an import resolved to a different directory'), retarget_output
	}
}

fn test_receipt_replays_nested_manifest_boundaries() {
	$if macos || linux {
		if !os.is_executable(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')) {
			return
		}
		root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_receipt_nested_manifest_${os.getpid()}')
		defer { os.rmdir_all(root) or {} }
		project := os.join_path(root, 'project')
		nested := os.join_path(project, 'sub', 'nested')
		blocker := os.join_path(nested, 'v.mod')
		aged_write(os.join_path(project, 'v.mod'), "Module { name: 'project', subdirs: ['sub'] }\n")!
		aged_write(os.join_path(project, 'main.v'), "fn main() { word := 'one'; println(word) }\n")!
		aged_write(blocker, "Module { name: 'nested' }\n")!
		aged_write(os.join_path(nested, 'extra.v'), 'fn invalid(value unknown_type) {}\n')!
		age_tree(project)!
		executable := os.join_path(root, 'app')
		cache := os.join_path(root, 'cache')
		_, first := receipt_project_build(project, executable, cache, 'tcc')
		assert first == 'one'
		warm_output, warm := receipt_project_warm_build(project, executable, cache, 'tcc')
		assert warm == 'one', warm_output
		assert warm_output.contains('unchanged build cache hit'), warm_output
		os.rm(blocker)!
		changed := receipt_project_compile(project, executable, cache, 'tcc')
		assert changed.output.contains('a directory selected different sources'), changed.output
		assert changed.exit_code != 0, changed.output
		assert changed.output.contains('unknown_type'), changed.output
	}
}

fn test_receipt_replays_the_project_root_for_an_explicit_source() {
	$if macos || linux {
		if !os.is_executable(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')) {
			return
		}
		root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_receipt_project_root_${os.getpid()}')
		defer { os.rmdir_all(root) or {} }
		project := os.join_path(root, 'project')
		child := os.join_path(project, 'child')
		entry := os.join_path(child, 'entry.v')
		aged_write(os.join_path(project, 'v.mod'), "Module { name: 'project' }\n")!
		aged_write(entry, 'import pick\nfn main() { println(pick.value()) }\n')!
		aged_write(os.join_path(project, 'pick', 'value.v'), "module pick\npub fn value() string { return 'one' }\n")!
		aged_write(os.join_path(child, 'pick', 'value.v'), "module pick\npub fn value() string { return 'two' }\n")!
		age_tree(project)!
		executable := os.join_path(child, 'app')
		cache := os.join_path(root, 'cache')
		_, first := receipt_project_build(entry, executable, cache, 'tcc')
		assert first == 'one'
		warm_output, warm := receipt_project_warm_build(entry, executable, cache, 'tcc')
		assert warm == 'one', warm_output
		assert warm_output.contains('unchanged build cache hit'), warm_output
		os.write_file(os.join_path(child, '.git'), 'gitdir: ../worktree\n')!
		changed_output, changed := receipt_project_build(entry, executable, cache, 'tcc')
		assert changed == 'two', changed_output
		assert changed_output.contains('the project root changed'), changed_output
	}
}

fn test_receipt_sees_a_header_of_an_object_that_the_build_compiles() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_receipt_c_object_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	project := os.join_path(root, 'project')
	os.mkdir_all(project)!
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'object' }\n")!
	os.write_file(os.join_path(project, 'main.v'), '#flag @VMODROOT/native.o\nfn C.native_value() int\n\nfn main() {\n\tprintln(C.native_value())\n}\n')!
	// The object cache compiles the source as C11; the C compiler has another
	// standard of its own.
	os.write_file(os.join_path(project, 'native.c'), '#if __STDC_VERSION__ == 201112L\n#include "c11_value.h"\n#else\n#include "other_value.h"\n#endif\nint native_value(void) { return NATIVE_VALUE; }\n')!
	os.write_file(os.join_path(project, 'c11_value.h'), '#define NATIVE_VALUE 1\n')!
	os.write_file(os.join_path(project, 'other_value.h'), '#define NATIVE_VALUE 9\n')!
	receipt_project_rebuilds(root, project, fn [project] () ! {
		os.write_file(os.join_path(project, 'c11_value.h'), '#define NATIVE_VALUE 2\n')!
	})!
}

fn test_receipt_sees_a_changed_header_of_the_program() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_receipt_program_header_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	project := os.join_path(root, 'project')
	include := os.join_path(project, 'include')
	os.mkdir_all(include)!
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'header' }\n")!
	os.write_file(os.join_path(project, 'main.v'), '#flag -I @VMODROOT/include\n#include <receipt.h>\nfn C.receipt_value() int\n\nfn main() {\n\tprintln(C.receipt_value())\n}\n')!
	os.write_file(os.join_path(include, 'receipt.h'), '#include "receipt_value.h"\nstatic int receipt_value(void) { return RECEIPT_VALUE; }\n')!
	os.write_file(os.join_path(include, 'receipt_value.h'), '#define RECEIPT_VALUE 1\n')!
	receipt_project_rebuilds(root, project, fn [include] () ! {
		os.write_file(os.join_path(include, 'receipt_value.h'), '#define RECEIPT_VALUE 2\n')!
	})!
}

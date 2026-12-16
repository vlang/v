module driver

import crypto.sha256
import os
import time
import v.cmdexec
import v.flat
import v.modulecache
import v.pref
import v.tempname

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

fn test_cached_module_closure_dependencies_outlive_prepare_scope() {
	mut state := V3ModuleCacheState{
		module_sources: {
			'closure': ['/vlib/builtin/closure/closure.v']
		}
		headers:        {
			'closure': 'module closure\nfn closure_data()\n'
		}
	}
	for i in 0 .. 64 {
		name := 'module_${i}'
		state.module_sources[name] = ['/vlib/${name}/module.v']
		state.headers[name] = 'module ${name}\nfn value()\n'
	}
	scope := prealloc_scope_begin_for_v3()
	mut bodies := map[string]string{}
	for i in 0 .. 64 {
		bodies['module_${i}'] = if i % 2 == 0 {
			'void value() { closure__closure_data(); }'
		} else {
			'void value() { kept_wrapper(); }'
		}
	}
	prefix := '${v3_program_wrappers_begin}\nstatic void kept_wrapper(void) { closure__closure_data(); }\n${v3_program_wrappers_end}\n'
	cache_record_closure_dependencies(bodies, prefix, scope, mut state)
	$if prealloc {
		for i in 0 .. 64 {
			name := 'module_${i}'
			header := state.headers[name]
			dependencies := state.module_dependencies[name]
			assert !unsafe { prealloc_scope_owns(scope, header.str) }, name
			assert !unsafe { prealloc_scope_owns(scope, dependencies.data) }, name
		}
	}
	prealloc_scope_leave_for_v3(scope)
	prealloc_scope_free_for_v3(scope)
	// The preparation arena has gone away, including temporary module names and
	// the storage that growing dependency maps and arrays would allocate there.
	for i in 0 .. 64 {
		name := 'module_${i}'
		assert state.headers[name].contains('import builtin.closure as ${closure_runtime_import_alias}')
		assert state.module_dependencies[name] == ['closure']
	}
}

fn test_cached_module_preserves_generated_closure_dependencies() {
	mut state := V3ModuleCacheState{
		module_sources: {
			'os':      ['/vlib/os/os.v']
			'closure': ['/vlib/builtin/closure/closure.v']
			'other':   ['/vlib/other/other.v']
		}
		headers:        {
			'os':      'module os\nfn execvp()\n'
			'closure': 'module closure\nfn closure_try_destroy()\n'
			'other':   'module other\nfn unrelated()\n'
		}
	}
	cache_record_closure_dependencies({
		'os':      'void os__execvp() { closure__closure_try_destroy(value); }'
		'closure': 'void closure__closure_try_destroy() {}'
		'other':   'void other__unrelated() { puts("closure__fake"); /* closure__unused */ }'
	}, '', unsafe { nil }, mut state)
	assert state.headers['os'].contains('import builtin.closure as ${closure_runtime_import_alias}')
	assert cache_dependency_modules(&state, ['os']) == ['closure']
	assert !state.headers['closure'].contains('import builtin.closure')
	assert !state.headers['other'].contains('import builtin.closure')
	first_header := state.headers['os']
	cache_record_closure_dependencies({
		'os': 'void os__execvp() { closure__closure_try_destroy(value); }'
	}, '', unsafe { nil }, mut state)
	assert state.headers['os'] == first_header
	cache_record_closure_dependencies({
		'other': 'void other__use() { kept_wrapper(); }'
	}, '${v3_program_wrappers_begin}\nstatic void kept_wrapper(void) { closure__closure_data(); }\nstatic void unused_wrapper(void) { missing(); }\n${v3_program_wrappers_end}\n', unsafe { nil }, mut state)
	assert cache_dependency_modules(&state, ['other']) == ['closure']
}

fn test_cached_module_wrappers_without_closure_references_add_no_dependency() {
	mut state := V3ModuleCacheState{
		module_sources: {
			'closure': ['/vlib/builtin/closure/closure.v']
			'plain':   ['/vlib/plain/plain.v']
		}
		headers:        {
			'closure': 'module closure\nfn closure_data()\n'
			'plain':   'module plain\nfn use()\n'
		}
	}
	cache_record_closure_dependencies({
		'plain': 'void plain__use() { plain_wrapper(); }'
	}, 'void closure__closure_data(void);\n${v3_program_wrappers_begin}\nstatic void plain_wrapper(void) { missing(); }\n${v3_program_wrappers_end}\n',
		unsafe { nil }, mut state)
	assert !state.headers['plain'].contains('import builtin.closure')
	assert cache_dependency_modules(&state, ['plain']).len == 0
}

fn test_cached_closure_dependencies_use_the_resolved_runtime_identity() {
	mut state := V3ModuleCacheState{
		module_sources: {
			'builtin.closure': ['/vlib/builtin/closure/closure.v']
			'closure':         ['/project/closure/closure.v']
		}
		headers:        {
			'builtin.closure': 'module closure\nfn closure_data()\n'
			'closure':         'module closure\nfn sample()\n'
		}
	}
	for name in ['direct', 'wrapped', 'user_body', 'user_wrapper', 'quoted'] {
		state.module_sources[name] = ['/project/${name}/module.v']
		state.headers[name] = 'module ${name}\nfn value()\n'
	}
	prefix := '${v3_program_wrappers_begin}
static void runtime_wrapper(void) { builtin__closure__closure_data(); }
static void user_wrapper(void) { closure__sample(); }
${v3_program_wrappers_end}\n'
	cache_record_closure_dependencies({
		'direct':          'void direct__value() { builtin__closure__closure_data(); }'
		'wrapped':         'void wrapped__value() { runtime_wrapper(); }'
		'user_body':       'void user_body__value() { closure__sample(); }'
		'user_wrapper':    'void user_wrapper__value() { user_wrapper(); }'
		'quoted':          'void quoted__value() { puts("builtin__closure__fake"); /* builtin__closure__unused */ }'
		'builtin.closure': 'void builtin__closure__closure_data() {}'
	}, prefix, unsafe { nil }, mut state)
	for name in ['direct', 'wrapped'] {
		assert state.module_dependencies[name] == ['builtin.closure']
		assert cache_dependency_modules(&state, [name]) == ['builtin.closure']
		assert state.headers[name].contains('import builtin.closure as ${closure_runtime_import_alias}')
	}
	for name in ['closure', 'user_body', 'user_wrapper', 'quoted', 'builtin.closure'] {
		assert name !in state.module_dependencies
		assert !state.headers[name].contains('import builtin.closure')
	}
}

fn test_cached_modules_keep_their_own_wrapper_closure_dependencies() {
	mut state := V3ModuleCacheState{
		module_sources: {
			'closure': ['/vlib/builtin/closure/closure.v']
		}
		headers:        {
			'closure': 'module closure\nfn closure_data()\n'
		}
	}
	for name in ['first', 'second', 'unrelated'] {
		state.module_sources[name] = ['/vlib/${name}/module.v']
		state.headers[name] = 'module ${name}\nfn value()\n'
	}
	prefix := '${v3_program_wrappers_begin}
static void closure_wrapper(void) { closure__closure_data(); }
static void outer_wrapper(void) { closure_wrapper(); }
static void plain_wrapper(void) { puts("closure__not_a_call"); }
${v3_program_wrappers_end}\n'
	cache_record_closure_dependencies({
		'first':     'void first__value() { outer_wrapper(); }'
		'second':    'void second__value() { closure_wrapper(); }'
		'unrelated': 'void unrelated__value() { plain_wrapper(); }'
	}, prefix, unsafe { nil }, mut state)
	for name in ['first', 'second'] {
		assert state.module_dependencies[name] == ['closure']
		assert state.headers[name].contains('import builtin.closure as ${closure_runtime_import_alias}')
	}
	assert 'unrelated' !in state.module_dependencies
	assert !state.headers['unrelated'].contains('import builtin.closure')
}

fn test_module_cache_compiler_identity_changes_when_executable_changes() {
	root := os.join_path(os.vtmp_dir(), 'v3_cache_vexe_identity_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	vexe := os.join_path(root, 'v')
	os.write_file(vexe, 'old compiler')!
	old_identity := v3_cache_compiler_executable_identity(vexe)
	os.write_file(vexe, 'new compiler executable')!
	new_identity := v3_cache_compiler_executable_identity(vexe)
	assert old_identity != new_identity
}

// Without usable file metadata the compiler identity must fall back to the
// executable contents.
fn test_module_cache_compiler_identity_changes_without_file_metadata() {
	root := os.join_path(os.vtmp_dir(), 'v3_cache_vexe_no_metadata_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	name := 'V3_TEST_NO_FILE_METADATA'
	was_set := name in os.environ()
	old_value := os.getenv(name)
	defer {
		if was_set {
			os.setenv(name, old_value, true)
		} else {
			os.unsetenv(name)
		}
		os.rmdir_all(root) or {}
	}
	vexe := os.join_path(root, 'v')
	os.write_file(vexe, 'old compiler')!
	os.setenv(name, vexe, true)
	old_identity := v3_cache_compiler_executable_identity(vexe)
	// Same size, different bytes.
	os.write_file(vexe, 'new compiler')!
	new_identity := v3_cache_compiler_executable_identity(vexe)
	assert old_identity != new_identity
}

// A development compiler reads its embedded C headers at run time, so editing one
// must change the cache identity without a rebuild.
fn test_module_cache_compiler_runtime_inputs_identity_changes_when_a_header_changes() {
	root := os.join_path(os.vtmp_dir(), 'v3_cache_runtime_inputs_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	for name in v3_cache_compiler_runtime_inputs {
		path := os.join_path(root, name)
		os.mkdir_all(os.dir(path))!
		os.write_file(path, 'old header')!
		// Keep a coarse file system clock from giving the rewrite the same time stamp.
		os.utime(path, 1_000_000_000, 1_000_000_000)!
	}
	for name in v3_cache_compiler_runtime_inputs {
		old_identity := v3_cache_compiler_runtime_inputs_identity(root)
		// Same size, different bytes.
		os.write_file(os.join_path(root, name), 'new header')!
		new_identity := v3_cache_compiler_runtime_inputs_identity(root)
		assert old_identity != new_identity, name
	}
}

// Every `$embed_file` of the compiler is read at run time by a development build,
// so it must be part of the cache identity.
fn test_module_cache_compiler_runtime_inputs_cover_compiler_embedded_files() {
	vroot := os.real_path(@VMODROOT)
	vlib_v := os.join_path(vroot, 'vlib', 'v')
	mut embedded := map[string]bool{}
	for file in os.walk_ext(vlib_v, '.v') {
		normalized := file.replace('\\', '/')
		if file.ends_with('_test.v') || normalized.contains('/tests/')
			|| normalized.contains('/testdata/') {
			continue
		}
		for line in os.read_lines(file)! {
			code := line.all_before('//')
			if !code.contains('\$embed_file(') {
				continue
			}
			argument := code.all_after('\$embed_file(').trim_space()
			assert argument.len > 1, '${file}: ${line}'
			name := argument[1..].all_before(argument[0..1])
			target := if name.starts_with('@VEXEROOT/') {
				os.real_path(os.join_path(vroot, name.all_after('@VEXEROOT/')))
			} else {
				os.real_path(os.join_path(os.dir(file), name))
			}
			relative := os.path_rel(vroot, target)!.replace('\\', '/')
			assert relative in v3_cache_compiler_runtime_inputs, '${file}: ${line}'
			embedded[relative] = true
		}
	}
	assert embedded.len == v3_cache_compiler_runtime_inputs.len
}

fn test_large_cold_cache_restarts_without_cache() {
	limit := scoped_large_cold_cache_node_limit
	assert should_restart_v3_large_cold_cache(true, true, limit, false, false, false)
	assert !should_restart_v3_large_cold_cache(true, true, limit - 1, false, false, false)
	assert !should_restart_v3_large_cold_cache(false, true, limit, false, false, false)
	assert should_restart_v3_large_cold_cache(true, false, limit, false, false, false)
	assert !should_restart_v3_large_cold_cache(true, true, limit, true, false, false)
	assert !should_restart_v3_large_cold_cache(true, true, limit, false, true, false)
	assert !should_restart_v3_large_cold_cache(true, true, limit, false, false, true)
}

fn test_large_cold_cache_marker_bypasses_unchanged_sources_and_invalidates_changes() {
	root := os.join_path(os.vtmp_dir(), 'v3_large_cold_cache_marker_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source_path := os.join_path(root, 'main.v')
	os.write_file(source_path, 'fn main() {}\n')!
	marker_path := v3_large_cold_cache_marker_path(os.join_path(root, 'cache'), source_path, [])
	assert write_v3_large_cold_cache_marker(marker_path, [source_path])
	assert valid_v3_large_cold_cache_marker(marker_path)

	os.write_file(os.join_path(root, 'added.v'), 'fn added() {}\n')!
	assert !valid_v3_large_cold_cache_marker(marker_path)
	assert !os.exists(marker_path)

	assert write_v3_large_cold_cache_marker(marker_path, [source_path])
	assert valid_v3_large_cold_cache_marker(marker_path)
	os.write_file(source_path, 'fn main() { println(1) }\n')!
	assert !valid_v3_large_cold_cache_marker(marker_path)
}

fn test_large_cold_cache_marker_is_scoped_to_the_input_set() {
	cache_dir := os.join_path(os.vtmp_dir(), 'v3_large_cold_cache_marker_paths')
	first := v3_large_cold_cache_marker_path(cache_dir, '/project/main.v', [])
	second := v3_large_cold_cache_marker_path(cache_dir, '/project/other.v', [])
	with_list := v3_large_cold_cache_marker_path(cache_dir, '/project/main.v', [
		'/project/extra.v',
	])
	assert first != second
	assert first != with_list
}

fn test_large_cold_cache_marker_keeps_content_signatures_as_metadata_ages() {
	root := os.join_path(os.vtmp_dir(), 'v3_large_cold_cache_no_metadata_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	name := 'V3_TEST_NO_FILE_METADATA'
	previous := os.getenv_opt(name)
	defer {
		if value := previous {
			os.setenv(name, value, true)
		} else {
			os.unsetenv(name)
		}
	}
	source_path := os.join_path(root, 'main.v')
	os.write_file(source_path, 'fn main() { println(1) }\n')!
	os.utime(source_path, 1_650_000_000, 1_650_000_000)!
	marker_path := v3_large_cold_cache_marker_path(os.join_path(root, 'cache'), source_path, [])

	os.setenv(name, source_path, true)
	assert write_v3_large_cold_cache_marker(marker_path, [source_path])
	assert valid_v3_large_cold_cache_marker(marker_path)
	os.unsetenv(name)
	assert valid_v3_large_cold_cache_marker(marker_path)

	os.write_file(source_path, 'fn main() { println(2) }\n')!
	os.utime(source_path, 1_650_000_000, 1_650_000_000)!
	assert !valid_v3_large_cold_cache_marker(marker_path)
	assert !os.exists(marker_path)
}

fn test_whole_program_cache_is_not_persistent_for_test_inputs() {
	old_v3cache := os.getenv('V3CACHE')
	had_v3cache := 'V3CACHE' in os.environ()
	defer {
		if had_v3cache {
			os.setenv('V3CACHE', old_v3cache, true)
		} else {
			os.unsetenv('V3CACHE')
		}
	}
	os.unsetenv('V3CACHE')
	assert persistent_program_cache_enabled(true, false, os.join_path(os.temp_dir(), 'v3_cache'))
	assert !persistent_program_cache_enabled(true, true, os.join_path(os.temp_dir(), 'v3_cache'))
	assert !persistent_program_cache_enabled(false, false, os.join_path(os.temp_dir(), 'v3_cache'))
	assert !persistent_program_cache_enabled(true, false, os.join_path(os.temp_dir(),
		'tsession_test'))
	os.setenv('V3CACHE', os.join_path(os.temp_dir(), 'bounded_v3_cache'), true)
	assert persistent_program_cache_enabled(true, false, os.join_path(os.temp_dir(),
		'tsession_test'))
}

fn test_builtin_bundle_module_inputs_do_not_reuse_the_bundle_object() {
	assert input_owns_builtin_bundle_module(os.join_path(@VEXEROOT, 'vlib', 'math', 'bits',
		'bits_test.v'), @VEXEROOT)
	assert input_owns_builtin_bundle_module(os.join_path(@VEXEROOT, 'vlib', 'strings'), @VEXEROOT)
	assert !input_owns_builtin_bundle_module(os.join_path(@VEXEROOT, 'vlib', 'math', 'math_test.v'),
		@VEXEROOT)
}

// compiler_modules_that_import returns the modules of the compiler that import the module
// `name`, directly or not, and `name`.
fn compiler_modules_that_import(name string) []string {
	vlib := os.join_path(@VEXEROOT, 'vlib')
	mut imports := map[string][]string{}
	for path in os.walk_ext(os.join_path(vlib, 'v'), '.v') {
		file := path.replace('\\', '/')
		if file.ends_with('_test.v') || file.ends_with('_test.c.v') || file.contains('/tests/')
			|| file.contains('/testdata/') || file.contains('_tests/') {
			continue
		}
		dir := os.dir(file).all_after_last('/vlib/').replace('/', '.')
		for line in os.read_lines(path) or { [] } {
			if line.starts_with('import v.') {
				imports[dir] << line['import '.len..].all_before(' ').all_before('{')
			}
		}
	}
	mut reached := {
		name: true
	}
	for {
		before := reached.len
		for dir, names in imports {
			if names.any(it in reached) {
				reached[dir] = true
			}
		}
		if reached.len == before {
			break
		}
	}
	// The directory of `v.v`, which is the main module of the compiler.
	reached.delete('v')
	mut modules := reached.keys()
	modules.sort()
	return modules
}

fn test_compiler_pool_modules_are_those_that_import_the_workers() {
	assert compiler_modules_that_import('v.workers') == compiler_pool_modules
}

fn test_inputs_that_use_the_compiler_pool() {
	vlib := os.join_path(@VEXEROOT, 'vlib')
	assert inputs_use_compiler_pool([os.join_path(vlib, 'v', 'v.v')])
	assert inputs_use_compiler_pool([os.join_path(vlib, 'v', 'types', 'checker.v')])
	assert inputs_use_compiler_pool([os.join_path(@VEXEROOT, 'cmd', 'tools', 'vverify', 'vverify.v')])
	assert !inputs_use_compiler_pool([os.join_path(vlib, 'v', 'token', 'token.v')])
	assert !inputs_use_compiler_pool([os.join_path(vlib, 'strings', 'builder_test.v')])
	root := os.join_path(os.vtmp_dir(), 'compiler_pool_inputs_${os.getpid()}')
	dir := os.join_path(root, 'cmd', 'tools')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(root) or {}
	}
	sources := {
		'none.v':       'import os\n\nfn main() {}\n'
		'parser.v':     'module main\n\nimport os\nimport v.parser { Parser }\n\nfn main() {}\n'
		'alias.v':      'import v.gen.c as cgen\n\nfn main() {}\n'
		'prefix.v':     'import v.parserx\nimport v.token\n\nfn main() {}\n'
		'text.v':       "fn main() {\n\tprintln('\nimport v.parser\n')\n}\n"
		'other_test.v': 'module types\n\nfn test_a() {}\n'
	}
	for name, source in sources {
		os.write_file(os.join_path(dir, name), source)!
		assert inputs_use_compiler_pool([os.join_path(dir, name)]) == (name in [
			'parser.v',
			'alias.v',
		]), name
	}
	assert inputs_use_compiler_pool([os.join_path(dir, 'none.v'), os.join_path(dir, 'alias.v')])
	outside := os.join_path(root, 'parser.v')
	os.write_file(outside, sources['parser.v'])!
	assert !inputs_use_compiler_pool([outside])
}

const test_wrapper_sections = "/* V3CACHE_PROGRAM_WRAPPERS */
i64 Worker__value(main__Worker);
typedef struct { main__Worker receiver; } _mvctx_1;
static i64 _mvwrap_1(void) { _mvctx_1* ctx = (_mvctx_1*)closure_data(); return Worker__value(ctx->receiver); }
static void* work_args_thread_wrapper(void* arg) { return work_thread_body(arg); }
static void* work_thread_body(void* arg) { work(arg); return 0; }
/* V3CACHE_PROGRAM_WRAPPERS_END */

/* V3CACHE_PROGRAM_WRAPPERS */
static void gc_abort_callback_adapter_7(const char* arg0) { gc_abort((char*)arg0); }
static void drop_context_3(void* data) { context* ctx = (context*)data;
	string__free(&ctx->name); char brace = '}';
}
typedef void (*__v3_callback_identity_fn)(void);
static __v3_callback_identity_fn __v3_callback_identity(__v3_callback_identity_fn __v3_identity_candidate) {
	if (__v3_identity_candidate == (__v3_callback_identity_fn)gc_abort_callback_adapter_7) { return (__v3_callback_identity_fn)gc_abort; }
	if (__v3_identity_candidate == (__v3_callback_identity_fn)other_callback_adapter_9) { return (__v3_callback_identity_fn)main__other; }
	return __v3_identity_candidate;
}
static void other_callback_adapter_9(int arg0) { main__other(arg0); }
/* V3CACHE_PROGRAM_WRAPPERS_END */
"

fn test_module_object_keeps_only_the_wrappers_its_code_refers_to() {
	declarations := 'typedef struct string string;\n${test_wrapper_sections}int after;\n'
	// The code of `builtin` passes its own callback adapter and compares callbacks.
	builtin_body := 'void init(void) { GC_set_abort_func(gc_abort_callback_adapter_7); bool same = __v3_callback_identity(a) == __v3_callback_identity(b); }\n'
	pruned := prune_foreign_program_wrappers(declarations, builtin_body)
	assert pruned.contains('static void gc_abort_callback_adapter_7('), pruned
	// The wrappers of the program refer to its functions: an object that carried
	// them would not link into another program.
	assert !pruned.contains('_mvwrap_1'), pruned
	assert !pruned.contains('work_args_thread_wrapper'), pruned
	assert !pruned.contains('work_thread_body'), pruned
	assert !pruned.contains('drop_context_3'), pruned
	assert !pruned.contains('string__free(&ctx->name)'), pruned
	assert !pruned.contains('other_callback_adapter_9'), pruned
	assert !pruned.contains('main__other'), pruned
	// The identity function stays, and knows the wrapper that stays.
	assert pruned.contains('(__v3_callback_identity_fn)gc_abort_callback_adapter_7) { return'), pruned
	assert pruned.contains('\treturn __v3_identity_candidate;\n}\n'), pruned
	// Declarations emit nothing, and what surrounds the sections is untouched.
	assert pruned.contains('i64 Worker__value(main__Worker);'), pruned
	assert pruned.contains('typedef struct { main__Worker receiver; } _mvctx_1;'), pruned
	assert pruned.starts_with('typedef struct string string;\n'), pruned
	assert pruned.ends_with('int after;\n'), pruned

	// A wrapper that a kept wrapper calls is kept with it.
	spawning_body := 'void start(void) { pthread_create(&t, 0, work_args_thread_wrapper, args); }\n'
	spawning := prune_foreign_program_wrappers(declarations, spawning_body)
	assert spawning.contains('static void* work_args_thread_wrapper('), spawning
	assert spawning.contains('static void* work_thread_body('), spawning
	assert !spawning.contains('_mvwrap_1'), spawning
	assert !spawning.contains('__v3_callback_identity(__v3_callback_identity_fn __v3_identity_candidate) {'), spawning

	// Code that refers to every wrapper gets the declarations as they are.
	everything := 'gc_abort_callback_adapter_7 _mvwrap_1 work_args_thread_wrapper drop_context_3 other_callback_adapter_9 __v3_callback_identity'
	assert prune_foreign_program_wrappers(declarations, everything) == declarations
	assert prune_foreign_program_wrappers('int plain;\n', builtin_body) == 'int plain;\n'
}

// What stays in a wrapper section whatever the code of the object refers to can
// refer to a `static` wrapper itself. Taking that wrapper out would leave C that
// names a function which is not there.
fn test_module_object_keeps_the_wrappers_that_retained_items_refer_to() {
	section := '/* V3CACHE_PROGRAM_WRAPPERS */
static void adapter(void) { adapter_helper(); }
static void adapter_helper(void) { main__work(); }
static void (*handler)(void) = adapter;
static void lonely_adapter(void) { main__other(); }
int IShape__area(IShape* i);
int IShape__area(IShape* i) {
	return shape_area_adapter(i);
}
static int shape_area_adapter(IShape* i) { return 4; }
static void drop_tree(main__Tree* _value);
static void drop_tree(main__Tree* _value) { drop_tree(_value->next); }
static void drop_list(main__List* _value);
static void drop_list(main__List* _value) { main__free(_value); }
/* V3CACHE_PROGRAM_WRAPPERS_END */
'
	declarations := 'int before;\n${section}int after;\n'
	// The code of the module refers to one of the two cleanup helpers and to no
	// other wrapper.
	pruned := prune_foreign_program_wrappers(declarations, 'void clear(main__List* l) { drop_list(l); }\n')
	// The initialized variable stays, so the wrapper it holds does, and so does
	// the one that this wrapper calls.
	assert pruned.contains('static void (*handler)(void) = adapter;'), pruned
	assert pruned.contains('static void adapter(void) { adapter_helper(); }'), pruned
	assert pruned.contains('static void adapter_helper(void) { main__work(); }'), pruned
	// A function that is not `static` stays, with the wrapper it calls.
	assert pruned.contains('int IShape__area(IShape* i) {\n\treturn shape_area_adapter(i);\n}'), pruned
	assert pruned.contains('static int shape_area_adapter(IShape* i) { return 4; }'), pruned
	// Nothing refers to these, and a function goes with the declaration that
	// precedes its definition.
	assert !pruned.contains('lonely_adapter'), pruned
	assert !pruned.contains('drop_tree'), pruned
	assert pruned.contains('static void drop_list(main__List* _value);'), pruned
	assert pruned.contains('static void drop_list(main__List* _value) { main__free(_value); }'), pruned
	assert pruned.starts_with('int before;\n') && pruned.ends_with('int after;\n'), pruned
	// The retained items are what keeps the objects of this program to itself.
	opaque := v3_opaque_program_wrappers(declarations)
	assert opaque.contains('static void (*handler)(void) = adapter;'), opaque
	assert opaque.contains('int IShape__area(IShape* i) {'), opaque
	assert !opaque.contains('adapter_helper'), opaque
	// A variable whose initializer ends like a prototype is no declaration.
	item := v3_program_wrapper_item('static void (*handler)(void) = (adapter);', 0, 1)
	assert !item.declares && item.function == ''
	assert v3_static_prototype_name(item) == ''
	assert v3_static_prototype_name(v3_program_wrapper_item('static void drop_tree(main__Tree* _value);',
		0, 1)) == 'drop_tree'
	assert v3_static_prototype_name(v3_program_wrapper_item('i64 Worker__value(main__Worker);',
		0, 1)) == ''
}

fn test_cached_object_signature_ignores_prunable_program_wrappers() {
	// A build that parses a module from its header generates none of that module's
	// wrappers, and has to find the object that the build from source published.
	base := 'base signature'
	plain := v3_cached_object_program_compile_signature(base, '')
	from_source := '#define V3CACHE_PROGRAM_UNIT 1\n${test_wrapper_sections}/* V3CACHE_BODY_BEGIN */\n'
	from_header := '#define V3CACHE_PROGRAM_UNIT 1\n/* V3CACHE_BODY_BEGIN */\n'
	assert v3_opaque_program_wrappers(from_source) == ''
	assert v3_cached_object_program_compile_signature(base, from_source) == plain
	assert v3_cached_object_program_compile_signature(base, from_header) == plain
}

fn test_cached_object_signature_keeps_unprunable_program_wrappers_apart() {
	// What a wrapper section holds besides functions and declarations stays in
	// every module object of the build, so those objects serve that program only.
	base := 'base signature'
	plain := v3_cached_object_program_compile_signature(base, '')
	stateful := '/* V3CACHE_PROGRAM_WRAPPERS */\nstatic int wrapper_calls = 0;\nstatic void counted(void) { wrapper_calls++; }\n/* V3CACHE_PROGRAM_WRAPPERS_END */\n'
	assert v3_opaque_program_wrappers(stateful) == 'static int wrapper_calls = 0;\n'
	first := v3_cached_object_program_compile_signature(base, stateful)
	assert first != plain
	other := v3_cached_object_program_compile_signature(base, stateful.replace('wrapper_calls = 0', 'wrapper_calls = 1'))
	assert other != plain && other != first
	exported := '/* V3CACHE_PROGRAM_WRAPPERS */\nint IShape__area(IShape* i) {\n\treturn 0;\n}\n/* V3CACHE_PROGRAM_WRAPPERS_END */\n'
	assert v3_cached_object_program_compile_signature(base, exported) != plain
	unfinished := '/* V3CACHE_PROGRAM_WRAPPERS */\nstatic void broken(void) {\n\tint x;\n'
	assert v3_cached_object_program_compile_signature(base, unfinished) != plain
}

fn test_cached_object_signature_covers_the_arguments_of_the_object_compiler() {
	// The system `cc` gets none, and its objects keep the key they had.
	plain := v3_cached_object_compile_signature(V3CachedObjectCompiler{}, 'c11', '', '',
		'-w', []string{}, false, '')
	assert !plain.contains('compiler_args=')
	// TinyCC is given its resource directory and the include root of the SDK: an
	// object compiled against another SDK is another object.
	first_sdk := v3_cached_object_compile_signature(V3CachedObjectCompiler{
		path: 'tcc'
		args: ['-B/v/thirdparty/tcc/lib', '-I/sdk/26.0/usr/include']
	}, 'c11', '', '', '-w', []string{}, false, '')
	second_sdk := v3_cached_object_compile_signature(V3CachedObjectCompiler{
		path: 'tcc'
		args: ['-B/v/thirdparty/tcc/lib', '-I/sdk/26.5/usr/include']
	}, 'c11', '', '', '-w', []string{}, false, '')
	assert first_sdk != plain
	assert first_sdk != second_sdk
}

fn test_cached_object_signature_keeps_panic_frame_objects_apart() {
	base := 'base signature'
	plain := 'int declaration;\n/* V3CACHE_BODY_BEGIN */\n'
	with_frames := 'typedef struct v_unwind_frame {\n\tstruct v_unwind_frame* prev;\n} v_unwind_frame;\n/* V3CACHE_BODY_BEGIN */\n'
	no_frames := v3_cached_object_program_compile_signature(base, '')
	assert v3_cached_object_program_compile_signature(base, plain) == no_frames
	assert v3_cached_object_program_compile_signature(base, with_frames) != no_frames
	after_include := '#include <setjmp.h>\n${with_frames}'
	assert v3_cached_object_program_compile_signature(base, after_include) != no_frames
}

fn test_cached_object_signature_ignores_panic_frame_text_in_string_literals() {
	// A program that compiles the C generator holds its source text as literals.
	// A build that reads that module from its header has no such literals, so the
	// literals must not give the objects of the cold build a different signature.
	base := 'base signature'
	literal := 'static const char _str_7[] = "typedef struct v_unwind_frame {";\n\tputs("typedef struct v_unwind_frame {");\n/* V3CACHE_BODY_BEGIN */\n'
	assert v3_cached_object_program_compile_signature(base, literal) == v3_cached_object_program_compile_signature(base,
		'')
}

fn test_cached_object_signature_keeps_system_libc_header_layouts_apart() {
	base := 'base signature'
	headerless := v3_cached_object_program_compile_signature(base, 'int declaration;\n')
	native := v3_cached_object_program_compile_signature(base, '// preamble\n#define V_MANUAL_STDLIB_HEADERS 1\nint declaration;\n')
	assert headerless == '${base}\nsystem_libc_headers=false'
	assert native == '${base}\nsystem_libc_headers=true'
	assert v3_cached_object_program_compile_signature(base, 'const char *text = "#define V_MANUAL_STDLIB_HEADERS 1";\n') == headerless
}

fn test_cache_function_reference_counts_scans_source_once() {
	candidates := {
		'alpha__one': true
		'beta__two':  true
	}
	counts := cache_function_reference_counts('void alpha__one(void); alpha__one(); beta__two(); beta__two_extra(); alpha__one();',
		candidates)
	assert counts['alpha__one'] == 2
	assert counts['beta__two'] == 1
}

fn test_c_source_references_identifiers_ignores_comments_strings_and_longer_names() {
	identifiers := {
		'local_helper': true
	}
	assert c_source_references_identifiers('int call(void) { return local_helper(); }', identifiers)
	assert c_source_references_identifiers('#define CALL_LOCAL() local_helper()\n', identifiers)
	assert !c_source_references_identifiers('// local_helper()\n/* local_helper */\nconst char *name = "local_helper";\nint local_helper_extra(void);\n',
		identifiers)
}

fn test_target_libc_cached_prefix_refreshes_when_thread_support_changes() {
	no_threads := '#include <stdint.h>\n'
	type_only := '#include <pthread.h>\ntypedef struct { pthread_t handle; } __v_thread;\n'
	runtime := '${type_only}static __v_thread __v_thread_spawn(void);\n'
	pthread_header := '#include <pthread.h>\n'
	assert target_libc_cached_prefix_needs_thread_refresh(no_threads,
		'void main__main(void) { pthread_self(); }')
	assert !target_libc_cached_prefix_needs_thread_refresh(pthread_header,
		'void main__main(void) { pthread_self(); }')
	assert target_libc_cached_prefix_needs_thread_refresh(no_threads,
		'void main__main(void) { sizeof(__v_thread); }')
	assert !target_libc_cached_prefix_needs_thread_refresh(type_only,
		'void main__main(void) { sizeof(__v_thread); }')
	assert target_libc_cached_prefix_needs_thread_refresh(type_only,
		'void main__main(void) { __v_thread_spawn(); }')
	assert !target_libc_cached_prefix_needs_thread_refresh(runtime,
		'void main__main(void) { __v_thread_spawn(); }')
	assert target_libc_cached_prefix_needs_thread_refresh(runtime,
		'void main__main(void) { sizeof(__v_thread); }')
	assert target_libc_cached_prefix_needs_thread_refresh(runtime, 'void main__main(void) {}')
	assert target_libc_cached_prefix_needs_thread_refresh(type_only, 'void main__main(void) {}')
	assert !target_libc_cached_prefix_needs_thread_refresh(no_threads,
		'// __v_thread pthread_self\nconst char *name = "__v_thread_spawn pthread_create";\n')
}

fn test_cached_native_owner_restores_stripped_implementation_context() {
	path := os.real_path('/tmp/sokol_gl.h')
	include_line := '#include "${c_include_path(path)}"'
	state := &V3ModuleCacheState{
		module_sources:        {
			'sgl': ['/tmp/sgl.v']
		}
		module_native_roots:   {
			'sgl': [path]
		}
		native_root_contexts:  {
			path: ['#define SOKOL_IMPL']
		}
		native_root_owners:    {
			path: 'sgl'
		}
		native_source_modules: {
			'sgl': true
		}
	}
	native := cache_source_with_cached_native_inputs('/* v3 cache omitted SOKOL_IMPL */\n${include_line}\n',
		state, ['sgl'])
	define_pos := native.source.index('#define SOKOL_IMPL') or { -1 }
	include_pos := native.source.index(include_line) or { -1 }
	assert native.has_native
	assert define_pos >= 0
	assert include_pos > define_pos
}

fn test_cache_probe_language_unions_input_and_flag_languages() {
	assert cache_probe_language('c', []string{}) == 'c'
	assert cache_probe_language('objective-c', []string{}) == 'objective-c'
	assert cache_probe_language('c++', []string{}) == 'c++'
	assert cache_probe_language('objective-c++', []string{}) == 'objective-c++'
	// A C++ input plus a command-line Objective-C request needs both macros.
	assert cache_probe_language('c++', ['-fobjc-arc']) == 'objective-c++'
	assert cache_probe_language('c', ['-x', 'objective-c']) == 'objective-c'
}

fn test_c_source_file_scope_identifiers_excludes_function_bodies_and_directives() {
	identifiers := c_source_file_scope_identifiers('#define SYSTEM_HELPER() ignored_helper()
#define LOCAL_FN(name) static int name(void)
LOCAL_FN(macro_helper) {
	return system_helper();
}
static int local_state;
')
	assert identifiers['LOCAL_FN']
	assert identifiers['macro_helper']
	assert identifiers['local_state']
	assert !identifiers['ignored_helper']
	assert !identifiers['system_helper']
}

fn test_v_c_identifiers_accepts_spaced_and_commented_selectors() {
	assert v_c_identifiers('C /* selector */ . helper()\nC\n.\nother()\nC // line comment\n. line_helper()') == [
		'helper',
		'other',
		'line_helper',
	]
	assert v_c_identifiers('// C.fake()\nC.real_value') == [
		'real_value',
	]
}

fn test_prune_cached_native_function_prototypes_resolves_cache_guards() {
	state := &V3ModuleCacheState{
		native_declared_functions: {
			'owner': {
				'active_api': true
			}
		}
	}
	source := '#ifndef V3CACHE_PROGRAM_UNIT\nint active_api(void);\n#endif\n#ifndef V3CACHE_PROGRAM_UNIT\nint library_api(void);\n#endif\nint active_api(void);\n'
	pruned := prune_cached_native_function_prototypes(source, state, ['owner'])
	assert !pruned.contains('active_api')
	assert pruned.contains('int library_api(void);')
	assert !pruned.contains('V3CACHE_PROGRAM_UNIT')
}

fn test_prune_cached_native_function_prototypes_keeps_line_breaks_of_split_into_lines() {
	state := &V3ModuleCacheState{
		native_declared_functions: {
			'owner': {
				'active_api': true
			}
		}
	}
	// `\r\n` and a lone `\r` end lines too; every kept line ends with `\n`, the last
	// one included, and a guard is resolved even when it closes the source.
	source := 'int a;\r\nint active_api(void);\r\n\n  int b(void) ;  \rint c(void);\n#ifndef V3CACHE_PROGRAM_UNIT\nint library_api(void);\n#endif'
	pruned := prune_cached_native_function_prototypes(source, state, ['owner'])
	assert pruned == 'int a;\n\n  int b(void) ;  \nint c(void);\nint library_api(void);\n'
	// A guard that does not hold a prototype stays as it is.
	kept := '#ifndef V3CACHE_PROGRAM_UNIT\n#define X 1\n#endif\nint active_api(void);'
	assert prune_cached_native_function_prototypes(kept, state, ['owner']) == '#ifndef V3CACHE_PROGRAM_UNIT\n#define X 1\n#endif\n'
	assert prune_cached_native_function_prototypes('', state, ['owner']) == ''
}

fn test_prune_cached_native_function_prototypes_does_not_copy_declarations_without_native_functions() {
	// The declarations of the whole program go through this once for each module, and
	// the modules that declare no native function are most of them.
	state := &V3ModuleCacheState{
		native_declared_functions: {
			'owner': {
				'active_api': true
			}
		}
	}
	source := 'int a;\nint active_api(void);\n  int b(void) ;  \n\n#define X 1\n'
	kept := prune_cached_native_function_prototypes(source, state, ['other'])
	assert kept == source
	assert kept.str == source.str
	// A module that declares one still gets its own text.
	pruned := prune_cached_native_function_prototypes(source, state, ['owner'])
	assert pruned == 'int a;\n  int b(void) ;  \n\n#define X 1\n'
	// What the walk changes without a declared function is still changed: the line
	// breaks, a last line without one, and a cache guard around a prototype.
	assert prune_cached_native_function_prototypes('int a;\r\nint b;\rint c;\n', state, [
		'other',
	]) == 'int a;\nint b;\nint c;\n'
	assert prune_cached_native_function_prototypes('int a;\nint b;', state, ['other']) == 'int a;\nint b;\n'
	guarded := 'int a;\n  #ifndef V3CACHE_PROGRAM_UNIT\nint library_api(void);\n#endif\n'
	assert prune_cached_native_function_prototypes(guarded, state, ['other']) == 'int a;\nint library_api(void);\n'
	unresolved := '#ifndef V3CACHE_PROGRAM_UNIT\n#define X 1\n#endif\n'
	assert prune_cached_native_function_prototypes(unresolved, state, ['other']) == unresolved
	assert prune_cached_native_function_prototypes('', state, ['other']) == ''
}

fn test_cache_function_reference_counts_looks_up_only_candidate_shapes() {
	candidates := {
		'alpha__one': true
		'b':          true
	}
	counts := cache_function_reference_counts('alpha__one alpha__onex xalpha__one b bb b_ ab b', candidates)
	assert counts['alpha__one'] == 1
	assert counts['b'] == 2
	assert counts.len == 2
}

// Programs that share a module splice the compiler's imports into different modules, and the one of
// the closure runtime joins a header after a build compares it with the cached one.
fn test_module_does_not_look_changed_for_its_implicit_imports() {
	root := os.join_path(os.vtmp_dir(), 'v3_implicit_import_header_${os.getpid()}')
	os.mkdir_all(root)!
	previous := os.getenv_opt('V3CACHE')
	os.setenv('V3CACHE', os.join_path(root, 'cache'), true)
	defer {
		if cache := previous {
			os.setenv('V3CACHE', cache, true)
		} else {
			os.unsetenv('V3CACHE')
		}
		os.rmdir_all(root) or {}
	}
	lib_source := os.join_path(root, 'lib.v')
	user_source := os.join_path(root, 'user.v')
	os.write_file(lib_source, 'module lib\n')!
	os.write_file(user_source, 'module user\nimport lib\n')!
	declarations := 'module lib\n\npub fn value() int\n\n'
	mut state := V3ModuleCacheState{
		manager:             modulecache.new_manager(@VEXEROOT, 'implicit imports', true, '', '')
		module_sources:      {
			'lib':     [lib_source]
			'user':    [user_source]
			'closure': [os.join_path(root, 'closure.v')]
		}
		module_dependencies: {
			'user': ['lib']
		}
		headers:             {
			'lib': declarations + 'import sync\n\n'
		}
	}
	cache_record_closure_dependencies({
		'lib': 'int lib__value() { return closure__closure_data(); }'
	}, '', unsafe { nil }, mut state)
	cached := state.headers['lib']
	assert cached.contains('builtin.closure')
	assert state.manager.ensure_dir()
	state.manager.write_header('lib', [lib_source], cached)!
	user := state.manager.entry('user', [user_source])
	state.objects['user'] = user.object
	a := flat.FlatAst.new()
	for header in [declarations, declarations + 'import sync\n\n', cached] {
		state.headers['lib'] = v3_header_with_cached_imports(&state, 'lib', header)
		assert state.headers['lib'] == cached, header
		os.write_file(user.object_stamp, 'stamp')!
		assert !invalidate_changed_cache_dependents(mut state, &a), header
		assert os.exists(user.object_stamp), header
	}
	// Another declaration is a change, and so is another version of the sources.
	changed := declarations + 'pub fn other() int\n\n'
	state.headers['lib'] = v3_header_with_cached_imports(&state, 'lib', changed)
	assert state.headers['lib'] == changed
	assert invalidate_changed_cache_dependents(mut state, &a)
	assert !os.exists(user.object_stamp)
	os.write_file(lib_source, 'module lib\nfn changed() {}\n')!
	edited := V3ModuleCacheState{
		manager:        modulecache.new_manager(@VEXEROOT, 'implicit imports', true, '', '')
		module_sources: state.module_sources.clone()
	}
	assert v3_header_with_cached_imports(&edited, 'lib', declarations) == declarations
}

fn test_manifest_subdir_test_without_local_source_includes_whole_module() {
	root := os.join_path(os.vtmp_dir(), 'v3_module_test_only_subdir_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'src', 'tests'))!
	os.mkdir_all(os.join_path(root, 'src', 'parts'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'sample', base_url: 'src', subdirs: ['tests', 'parts'] }\n")!
	root_file := os.join_path(root, 'src', 'sample.v')
	part_file := os.join_path(root, 'src', 'parts', 'part.v')
	test_file := os.join_path(root, 'src', 'tests', 'sample_test.v')
	os.write_file(root_file, 'module sample\nfn root_value() int { return 40 }\n')!
	os.write_file(part_file, 'module sample\nfn part_value() int { return 2 }\n')!
	os.write_file(test_file, 'module sample\nfn test_value() {}\n')!
	os.write_file(os.join_path(root, 'src', 'parts', 'unselected_test.v'), 'module sample\nfn test_unselected() {}\n')!
	prefs := pref.new_preferences()
	mut a := flat.FlatAst.new()
	files := same_dir_module_source_files(mut a, test_file, 'sample', prefs)
	assert files.len == 2
	assert os.real_path(root_file) in files
	assert os.real_path(part_file) in files
	assert test_file !in files
}

fn test_shadow_explicit_roots_preserves_filesystem_root() {
	root := os.real_path(os.path_separator)
	prefs := pref.Preferences{
		module_search_paths: [root]
	}
	assert shadow_explicit_roots_for(&prefs, []) == [root]
}

fn test_project_sibling_modules_keep_local_priority_and_project_boundaries() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_project_siblings_${os.getpid()}')
	project := os.join_path(root, 'project')
	api := os.join_path(project, 'src', 'api')
	local := os.join_path(project, 'src', 'config')
	toolchain := os.join_path(root, 'toolchain')
	stdlib := os.join_path(toolchain, 'vlib', 'config')
	for dir in [api, local, stdlib] {
		os.mkdir_all(dir)!
	}
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, pref.module_search_stop_marker), '')!
	importer := os.join_path(api, 'api.v')
	os.write_file(importer, 'module api\n')!
	os.write_file(os.join_path(local, 'config.v'), 'module config\n')!
	os.write_file(os.join_path(stdlib, 'config.v'), 'module config\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = toolchain
	mut cache := map[string]V3ImportResolution{}
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer, api,
		mut cache) == local

	// The same sibling wins when a manifest anchors a larger project.
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'project' }\n")!
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer, project,
		mut cache) == local

	// The importer itself is not a sibling. The nested config module can
	// explicitly import the standard config module by its short name.
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', os.join_path(local,
		'config.v'), project, mut cache) == stdlib

	// A manifest or boundary on the entry module must not promote a separate
	// project outside it ahead of the standard library.
	for marker in ['v.mod', '.git', '.hg', '.svn', pref.module_search_stop_marker] {
		path := os.join_path(api, marker)
		os.write_file(path, if marker == 'v.mod' { "Module { name: 'api' }\n" } else { '' })!
		cache.clear()
		assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer, api,
			mut cache) == stdlib, marker
		os.rm(path)!
	}

	// Importers outside the entry project's root retain global precedence.
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer,
		os.join_path(root, 'other_project'), mut cache) == stdlib

	// An explicit path still determines nonlocal imports.
	prefs.module_search_paths = [os.join_path(toolchain, 'vlib')]
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer, project,
		mut cache) == local
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer,
		os.join_path(root, 'other_project'), mut cache) == stdlib

	// A directory containing only sources for another target is not a candidate.
	os.rm(os.join_path(local, 'config.v'))!
	os.write_file(os.join_path(local, 'config_windows.c.v'), 'module config\n')!
	prefs.target = pref.target_from('linux', 'amd64')!
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer, project,
		mut cache) == stdlib
}

fn test_manifest_subdir_probe_stops_at_nested_modules() {
	root := os.join_path(os.vtmp_dir(), 'v3_module_probe_nested_${os.getpid()}')
	os.rmdir_all(root) or {}
	first_search_root := os.join_path(root, 'first')
	second_search_root := os.join_path(root, 'second')
	outer := os.join_path(first_search_root, 'sample')
	valid := os.join_path(second_search_root, 'sample')
	os.mkdir_all(os.join_path(outer, 'parts', 'nested')) or { panic(err) }
	os.mkdir_all(valid) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(outer, 'v.mod'), "Module { name: 'outer', subdirs: ['parts'] }\n")!
	os.write_file(os.join_path(outer, 'parts', 'nested', 'v.mod'), "Module { name: 'nested' }\n")!
	os.write_file(os.join_path(outer, 'parts', 'nested', 'nested.v'), 'module nested\n\npub fn value() int { return 1 }\n')!
	os.write_file(os.join_path(valid, 'sample.v'), 'module sample\n\npub fn value() int { return 2 }\n')!

	prefs := pref.Preferences{
		module_search_paths: [first_search_root, second_search_root]
	}
	assert !module_path_has_v_sources(outer, &prefs)
	assert resolve_global_module_path(&prefs, 'sample', 'sample') == valid
	os.write_file(os.join_path(outer, 'parts', 'outer.v'), 'module outer\n\npub fn value() int { return 2 }\n')!
	assert module_path_has_v_sources(outer, &prefs)
}

fn test_manifest_subdir_probe_uses_configured_source_root() {
	root := os.join_path(os.vtmp_dir(), 'v3_module_probe_base_url_${os.getpid()}')
	os.rmdir_all(root) or {}
	module_root := os.join_path(root, 'sample')
	source_subdir := os.join_path(module_root, 'src', 'core')
	os.mkdir_all(source_subdir) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(module_root, 'v.mod'), "Module { name: 'sample', base_url: 'src', subdirs: ['core'] }\n")!
	os.write_file(os.join_path(source_subdir, 'core.v'), 'module sample\n\npub fn value() int { return 1 }\n')!

	prefs := pref.Preferences{
		module_search_paths: [root]
	}
	assert module_path_has_v_sources(module_root, &prefs)
	assert resolve_global_module_path(&prefs, 'sample', 'sample') == module_root
}

fn test_manifest_subdir_probe_filters_sources_for_target() {
	root := os.join_path(os.vtmp_dir(), 'v3_module_probe_target_${os.getpid()}')
	os.rmdir_all(root) or {}
	first_search_root := os.join_path(root, 'first')
	second_search_root := os.join_path(root, 'second')
	incompatible := os.join_path(first_search_root, 'sample')
	parts := os.join_path(incompatible, 'parts')
	valid := os.join_path(second_search_root, 'sample')
	os.mkdir_all(parts) or { panic(err) }
	os.mkdir_all(valid) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(incompatible, 'v.mod'), "Module { name: 'sample', subdirs: ['parts'] }\n")!
	os.write_file(os.join_path(parts, 'sample_windows.c.v'), 'module sample\n')!
	os.write_file(os.join_path(parts, 'sample_d_missing.v'), 'module sample\n')!
	os.write_file(os.join_path(parts, 'sample_test.v'), 'module sample\n')!
	os.write_file(os.join_path(parts, 'sample.js.v'), 'module sample\n')!
	os.write_file(os.join_path(valid, 'sample.v'), 'module sample\n')!
	linux := pref.target_from('linux', 'amd64') or { panic(err) }
	prefs := pref.Preferences{
		target:              linux
		module_search_paths: [first_search_root, second_search_root]
	}

	assert !module_path_has_v_sources(incompatible, &prefs)
	assert resolve_global_module_path(&prefs, 'sample', 'sample') == valid
}

fn test_cached_module_resolution_prefers_declared_workspace_members() {
	root := os.join_path(os.vtmp_dir(), 'v3_workspace_precedence_${os.getpid()}')
	os.rmdir_all(root) or {}
	previous_modules := os.getenv_opt('VMODULES')
	defer {
		if value := previous_modules {
			os.setenv('VMODULES', value, true)
		} else {
			os.unsetenv('VMODULES')
		}
		os.rmdir_all(root) or {}
	}
	workspace := os.join_path(root, 'workspace')
	library := os.join_path(workspace, 'packages', 'local-library')
	application := os.join_path(workspace, 'packages', 'application')
	installed_root := os.join_path(root, 'installed')
	installed := os.join_path(installed_root, 'workspace_library')
	outside := os.join_path(root, 'outside')
	for dir in [library, application, installed, outside] {
		os.mkdir_all(dir)!
	}
	os.mkdir_all(os.join_path(library, 'sub'))!
	os.mkdir_all(os.join_path(installed, 'sub'))!
	os.write_file(os.join_path(workspace, 'v.mod'),
		"Module { name: 'workspace_root' workspaces: ['packages/*'] }\n")!
	os.write_file(os.join_path(library, 'v.mod'), "Module { name: 'workspace_library' }\n")!
	os.write_file(os.join_path(application, 'v.mod'), "Module { name: 'workspace_app' }\n")!
	for dir in [library, installed] {
		os.write_file(os.join_path(dir, 'library.v'), 'module workspace_library\n')!
		os.write_file(os.join_path(dir, 'sub', 'sub.v'), 'module sub\n')!
	}
	for dir in [workspace, application, outside] {
		os.write_file(os.join_path(dir, 'main.v'), 'module main\n')!
	}
	os.setenv('VMODULES', installed_root, true)
	mut prefs := pref.new_preferences()
	mut cache := map[string]V3ImportResolution{}
	outside_file := os.join_path(outside, 'main.v')
	app_file := os.join_path(application, 'main.v')
	root_file := os.join_path(workspace, 'main.v')
	// Populate the installed-module cache first: it must not decide what the
	// same import means inside an explicitly declared workspace.
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library', outside_file,
		outside, mut cache) == installed
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library', app_file,
		application, mut cache) == os.real_path(library)
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library', root_file,
		workspace, mut cache) == os.real_path(library)
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library.sub', app_file,
		application, mut cache) == os.real_path(os.join_path(library, 'sub'))
	// Explicit search roots and the standard library retain priority.
	prefs.module_search_paths = [installed_root]
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library', app_file,
		application, mut cache) == installed
	prefs.module_search_paths = []
	prefs.vroot = os.join_path(root, 'toolchain')
	stdlib := os.join_path(prefs.vroot, 'vlib', 'workspace_library')
	os.mkdir_all(stdlib)!
	os.write_file(os.join_path(stdlib, 'library.v'), 'module workspace_library\n')!
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library', app_file,
		application, mut cache) == stdlib
}

fn test_project_module_lookup_stays_inside_the_project() {
	root := os.join_path(os.vtmp_dir(), 'v3_project_import_scope_${tempname.unique_token()}')
	defer { os.rmdir_all(root) or {} }
	project := os.join_path(root, 'project')
	local := os.join_path(project, 'math')
	sub := os.join_path(project, 'sub')
	dependency := os.join_path(root, 'project-installed', 'dep')
	alias_dir := os.join_path(project, 'project_math_alias')
	vroot := os.join_path(root, 'toolchain')
	stdlib := os.join_path(vroot, 'vlib', 'math')
	vlib_importer := os.join_path(vroot, 'vlib', 'example')
	for dir in [local, sub, dependency, alias_dir, stdlib, vlib_importer] {
		os.mkdir_all(dir)!
	}
	local_file := os.join_path(sub, 'app.v')
	dep_file := os.join_path(dependency, 'dep.v')
	vlib_file := os.join_path(vlib_importer, 'example.v')
	os.write_file(local_file, 'module main\n')!
	os.write_file(dep_file, 'module dep\n')!
	os.write_file(vlib_file, 'module example\n')!
	os.write_file(os.join_path(stdlib, 'math.v'), 'module math\n')!
	os.write_file(os.join_path(local, 'math.v'), 'module math\n')!
	os.write_file(os.join_path(alias_dir, 'alias.v'), "@[alias: '../math'] module project_math_alias\n")!

	prefs := pref.Preferences{ vroot: vroot }
	mut cache := map[string]V3ImportResolution{}
	assert resolve_project_or_pref_module_path_cached(prefs, 'math', dep_file, project, mut cache) == stdlib
	assert resolve_project_or_pref_module_path_cached(prefs, 'math', vlib_file, project, mut cache) == stdlib
	assert resolve_project_or_pref_module_path_cached(prefs, 'math', local_file, project, mut cache) == local
	assert resolve_project_or_pref_module_path_cached(prefs, 'math', '', project, mut cache) == local
	outside_via_project := '${project}${os.path_separator}..${os.path_separator}project-installed${os.path_separator}dep${os.path_separator}dep.v'
	assert resolve_project_or_pref_module_path_cached(prefs, 'math', outside_via_project,
		project, mut cache) == stdlib
	assert import_uses_explicit_module_alias(prefs, 'project_math_alias', local_file, project)
	assert import_uses_explicit_module_alias(prefs, 'project_math_alias', '', project)
	assert !import_uses_explicit_module_alias(prefs, 'project_math_alias', dep_file, project)
	assert resolve_local_or_project_module_path(prefs, 'project_math_alias', 'project_math_alias',
		local_file, project) == os.real_path(local)
	assert resolve_local_or_project_module_path(prefs, 'project_math_alias', 'project_math_alias',
		dep_file, project) == ''
}

fn test_declared_module_is_read_from_the_head_of_a_file() {
	root := os.join_path(os.vtmp_dir(), 'v3_declared_module_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'source.v')
	body := 'fn main() {\n\tprintln(1)\n}\n'.repeat(200)
	for source, expected in {
		'module alpha\n':                                       'alpha'
		'module alpha':                                         'alpha'
		'\n\n  module beta // the module\n':                    'beta'
		'// a comment\r\n/* one */ module gamma /* two */\r\n': 'gamma'
		'/*\nmodule hidden\n*/\nmodule delta\n':                'delta'
		'@[has_globals]\nmodule epsilon\n':                     'epsilon'
		'@[has_globals;\n  translated]\nmodule zeta\n':         'zeta'
		'// old style line ends\rmodule eta\rfn f() {}\r':      'eta'
		'// only a comment\n':                                  ''
		'fn first() {}\nmodule late\n':                         ''
		'import os\nmodule late\n':                             ''
		'':                                                     ''
	} {
		os.write_file(path, source)!
		assert declared_module_in_file(path) == expected, source
		if source.len == 0 || source[source.len - 1] in [`\n`, `\r`] {
			// The rest of a file changes nothing: the first line of code decides.
			os.write_file(path, source + body)!
			assert declared_module_in_file(path) == expected, source
		}
	}
	assert declared_module_in_file(os.join_path(root, 'missing.v')) == ''
}

// The CLI tests cover when the compiler reports this hint. The remaining
// cases exercise the filesystem rules for the hint directly.
fn test_removed_modules_layout_hint_for_migration_paths() {
	root := os.join_path(os.vtmp_dir(), 'v3_modules_migration_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	prefs := pref.new_preferences()
	hint := 'the virtual `modules/` directory is no longer searched for modules.'

	// A dotted import lives several directories deep, so moving just the leaf
	// would need a destination parent that does not exist yet. Move the whole
	// top-level module tree instead, which keeps every import path intact.
	dotted_root := os.join_path(root, 'dotted')
	write_modules_layout_module(dotted_root, os.join_path('modules', 'gpu', 'agx', 'fw'),
		'fw')
	write_modules_layout_main(dotted_root, 'gpu.agx.fw')
	dotted := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(dotted_root, 'main.v'))
	dotted_real := os.real_path(dotted_root)
	dotted_source := os.join_path(dotted_real, 'modules', 'gpu')
	dotted_target := os.join_path(dotted_real, 'gpu')
	assert dotted.contains(modules_layout_expected_move(dotted_source, dotted_target)), dotted

	// When the top-level destination is already taken, only the leaf can move,
	// and the command has to create the parents that move needs.
	taken_root := os.join_path(root, 'taken')
	write_modules_layout_module(taken_root, os.join_path('modules', 'gpu', 'agx', 'fw'),
		'fw')
	write_modules_layout_module(taken_root, os.join_path('gpu', 'other'), 'other')
	write_modules_layout_main(taken_root, 'gpu.agx.fw')
	taken := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(taken_root, 'main.v'))
	taken_real := os.real_path(taken_root)
	taken_source := os.join_path(taken_real, 'modules', 'gpu', 'agx', 'fw')
	taken_target := os.join_path(taken_real, 'gpu', 'agx', 'fw')
	taken_parent := os.join_path(taken_real, 'gpu', 'agx')
	assert taken.contains('${modules_layout_expected_mkdir(taken_parent)} && ${modules_layout_expected_move(taken_source, taken_target)}'), taken

	// When the destination itself already exists, `mv` would move the module
	// *into* it and nest it one level deeper, so the hint has to ask for a merge
	// rather than print a command that leaves the import unresolved.
	occupied_root := os.join_path(root, 'occupied')
	write_modules_layout_module(occupied_root, os.join_path('modules', 'gpu', 'agx', 'fw'),
		'fw')
	occupied_target_dir := os.join_path(occupied_root, 'gpu', 'agx', 'fw')
	os.mkdir_all(occupied_target_dir) or { panic(err) }
	os.write_file(os.join_path(occupied_target_dir, 'fw_d_v3_layout_never.v'), 'module fw\n') or {
		panic(err)
	}
	write_modules_layout_main(occupied_root, 'gpu.agx.fw')
	occupied := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(occupied_root, 'main.v'))
	occupied_real := os.real_path(occupied_root)
	occupied_source := os.join_path(occupied_real, 'modules', 'gpu', 'agx', 'fw')
	occupied_target := os.join_path(occupied_real, 'gpu', 'agx', 'fw')
	assert occupied.contains('merge ${os.quoted_path(occupied_source)} into the existing ${os.quoted_path(occupied_target)}'), occupied
	assert !occupied.contains('mv ${occupied_source} ${occupied_target}'), occupied

	// A file where the module directory has to go blocks the move: `mv` onto it
	// would be a rename, so the hint has to name the file instead of pretending
	// the destination is a directory to merge into.
	blocked_root := os.join_path(root, 'blocked')
	write_modules_layout_module(blocked_root, os.join_path('modules', 'helper'), 'helper')
	blocked_real_pre := os.join_path(blocked_root, 'helper')
	os.write_file(blocked_real_pre, 'not a module\n') or { panic(err) }
	write_modules_layout_main(blocked_root, 'helper')
	blocked := removed_modules_layout_hint(prefs, 'helper', os.join_path(blocked_root, 'main.v'))
	assert blocked.contains(hint), blocked
	blocked_real := os.real_path(blocked_root)
	blocked_target := os.join_path(blocked_real, 'helper')
	assert blocked.contains('move ${os.quoted_path(blocked_target)} out of the way first'), blocked
	assert !blocked.contains('merge '), blocked

	// The same for a dotted import, where the file sits on the way to the module
	// directory: `mkdir -p` cannot make a directory below a file.
	blocked_dotted_root := os.join_path(root, 'blocked_dotted')
	write_modules_layout_module(blocked_dotted_root, os.join_path('modules', 'gpu', 'agx', 'fw'),
		'fw')
	os.write_file(os.join_path(blocked_dotted_root, 'gpu'), 'not a module\n') or { panic(err) }
	write_modules_layout_main(blocked_dotted_root, 'gpu.agx.fw')
	blocked_dotted := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(blocked_dotted_root, 'main.v'))
	assert blocked_dotted.contains(hint), blocked_dotted
	blocked_dotted_real := os.real_path(blocked_dotted_root)
	blocked_dotted_file := os.join_path(blocked_dotted_real, 'gpu')
	assert blocked_dotted.contains('move ${os.quoted_path(blocked_dotted_file)} out of the way first'), blocked_dotted

	// The marker keeps an ancestor's legacy modules outside this project. The
	// hint must stop with the module search, even when there is no local v.mod.
	boundary_parent := os.join_path(root, 'boundary_parent')
	write_modules_layout_module(boundary_parent, os.join_path('modules', 'helper'), 'helper')
	os.write_file(os.join_path(boundary_parent, 'v.mod'), "Module { name: 'parent' }\n") or {
		panic(err)
	}
	boundary_project := os.join_path(boundary_parent, 'project')
	write_modules_layout_main(boundary_project, 'helper')
	boundary_main := os.join_path(boundary_project, 'main.v')
	before_boundary := removed_modules_layout_hint(prefs, 'helper', boundary_main)
	assert before_boundary.contains(hint), before_boundary
	os.write_file(os.join_path(boundary_project, '.v.mod.stop'), '') or { panic(err) }
	within_boundary := removed_modules_layout_hint(prefs, 'helper', boundary_main)
	assert within_boundary == '', within_boundary

	// A link in the legacy source path makes an otherwise correct `mv` operate
	// inside an external directory. Report the link as a blocker without giving
	// the user a command that would move the external module.
	linked_source_root := os.join_path(root, 'linked_source')
	linked_source_external := os.join_path(root, 'outside_source_modules')
	write_modules_layout_module(linked_source_external, 'helper', 'helper')
	os.mkdir_all(linked_source_root) or { panic(err) }
	os.symlink(linked_source_external, os.join_path(linked_source_root, 'modules')) or {
		eprintln('skipping the symlinked source cases: ${err}')
		return
	}
	write_modules_layout_main(linked_source_root, 'helper')
	linked_source := removed_modules_layout_hint(prefs, 'helper', os.join_path(linked_source_root, 'main.v'))
	assert linked_source.contains(hint), linked_source
	linked_source_real := os.real_path(linked_source_root)
	linked_source_blocker := os.join_path(linked_source_real, 'modules')
	assert linked_source.contains('migration is blocked because the legacy module source passes through ${os.quoted_path(linked_source_blocker)}, which is a link'), linked_source
	assert !linked_source.contains(modules_layout_expected_move(os.join_path(linked_source_blocker, 'helper'), os.join_path(linked_source_real, 'helper'))), linked_source

	// The same protection applies when an intermediate namespace below the real
	// `modules/` directory is the link.
	linked_namespace_root := os.join_path(root, 'linked_source_namespace')
	linked_namespace_external := os.join_path(root, 'outside_source_gpu')
	write_modules_layout_module(linked_namespace_external, os.join_path('agx', 'fw'), 'fw')
	os.mkdir_all(os.join_path(linked_namespace_root, 'modules')) or { panic(err) }
	os.symlink(linked_namespace_external, os.join_path(linked_namespace_root, 'modules', 'gpu')) or {
		panic(err)
	}
	write_modules_layout_main(linked_namespace_root, 'gpu.agx.fw')
	linked_namespace := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(linked_namespace_root, 'main.v'))
	assert linked_namespace.contains(hint), linked_namespace
	linked_namespace_real := os.real_path(linked_namespace_root)
	linked_namespace_blocker := os.join_path(linked_namespace_real, 'modules', 'gpu')
	assert linked_namespace.contains('migration is blocked because the legacy module source passes through ${os.quoted_path(linked_namespace_blocker)}, which is a link'), linked_namespace
	assert !linked_namespace.contains(modules_layout_expected_move(linked_namespace_blocker, os.join_path(linked_namespace_real, 'gpu'))), linked_namespace

	// A link where the module directory has to go is a blocker too: it looks like
	// a directory through the link, but moving into it would put the module
	// wherever the link points, which is not beside the project's v.mod.
	linked_root := os.join_path(root, 'linked')
	write_modules_layout_module(linked_root, os.join_path('modules', 'gpu', 'agx', 'fw'),
		'fw')
	link_target := os.join_path(root, 'outside_gpu')
	os.mkdir_all(os.join_path(link_target, 'agx')) or { panic(err) }
	os.symlink(link_target, os.join_path(linked_root, 'gpu')) or {
		eprintln('skipping the symlinked destination case: ${err}')
		return
	}
	write_modules_layout_main(linked_root, 'gpu.agx.fw')
	linked := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(linked_root, 'main.v'))
	assert linked.contains(hint), linked
	linked_real := os.real_path(linked_root)
	linked_blocker := os.join_path(linked_real, 'gpu')
	assert linked.contains('move ${os.quoted_path(linked_blocker)} out of the way first'), linked
	assert linked.contains('a link is where the module directory has to go'), linked
	assert !linked.contains(modules_layout_expected_mkdir(os.join_path(linked_real,
		'gpu', 'agx'))), linked
}

// The hint quotes the paths it prints and names the tool the host actually has,
// so the expectations here have to be built the same way.
fn modules_layout_expected_move(source string, target string) string {
	$if windows {
		return 'move ${os.quoted_path(source)} ${os.quoted_path(target)}'
	} $else {
		return 'mv ${os.quoted_path(source)} ${os.quoted_path(target)}'
	}
}

fn modules_layout_expected_mkdir(dir string) string {
	$if windows {
		return 'mkdir ${os.quoted_path(dir)}'
	} $else {
		return 'mkdir -p ${os.quoted_path(dir)}'
	}
}

fn write_modules_layout_module(root string, relative string, name string) {
	dir := os.join_path(root, relative)
	os.mkdir_all(dir) or { panic(err) }
	os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\n') or { panic(err) }
}

fn write_modules_layout_main(root string, import_path string) {
	os.mkdir_all(root) or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\nimport ${import_path}\n\nfn main() {}\n') or {
		panic(err)
	}
}

fn test_resolve_ancestor_module_path_uses_base_url_source_root() {
	root := os.join_path(os.vtmp_dir(), 'v3_module_resolve_base_url_${os.getpid()}')
	os.rmdir_all(root) or {}
	foo_dir := os.join_path(root, 'foo')
	bar_dir := os.join_path(foo_dir, 'src', 'bar')
	cmd_dir := os.join_path(foo_dir, 'cmd')
	os.mkdir_all(bar_dir) or { panic(err) }
	os.mkdir_all(cmd_dir) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, '.v.mod.stop'), '')!
	os.write_file(os.join_path(foo_dir, 'v.mod'), "Module { name: 'foo', base_url: 'src' }\n")!
	os.write_file(os.join_path(foo_dir, 'src', 'foo.v'), "module foo\n\npub const value = 'foo'\n")!
	os.write_file(os.join_path(bar_dir, 'bar.v'), "module bar\n\npub const value = 'bar'\n")!
	use_file := os.join_path(cmd_dir, 'use.v')
	os.write_file(use_file, 'module main\n')!

	prefs := pref.Preferences{}
	assert resolve_ancestor_module_path(&prefs, 'foo.bar', 'foo/bar', use_file) == os.real_path(bar_dir)
	assert resolve_local_or_project_module_path(&prefs, 'foo.bar', 'foo/bar', use_file,
		os.real_path(foo_dir)) == os.real_path(bar_dir)
}

module driver

import v.pref

fn test_msvc_cl_args_translate_an_executable_build() {
	args := msvc_cl_args(['-std=gnu11', '-w', '-fwrapv', '-Wno-int-conversion', '-O3', '-I',
		'C:/v/thirdparty/include', '-DGC_THREADS=1', '-Wl,/STACK:33554432', '-o', 'out.exe', 'src.c',
		'C:/v/thirdparty/obj.o', '-l', 'dbghelp', '-lws2_32', '-lm', '-LC:/libs'], 'windows')
	assert args == ['/nologo', '/volatile:ms', '/bigobj', '/MD', '/we4013', '/utf-8', '/w', '/O2',
		'/IC:/v/thirdparty/include', '/DGC_THREADS=1', '/std:c11', '/D_CRT_DECLARE_NONSTDC_NAMES=1',
		'/Feout.exe', 'src.c', 'C:/v/thirdparty/obj.o', 'kernel32.lib', 'user32.lib', 'advapi32.lib',
		'dbghelp.lib', 'ws2_32.lib', '/link', '/STACK:33554432', '/LIBPATH:C:/libs']
}

fn test_msvc_cl_object_args_translate_a_third_party_object_build() {
	args := msvc_cl_object_args(['-w', '-DNDEBUG', '-x', 'c', '-o', 'C:/tmp/cJSON.obj', '-c',
		'C:/v/thirdparty/cJSON/cJSON.c'], 'windows')
	assert args == ['/nologo', '/volatile:ms', '/bigobj', '/MD', '/w', '/DNDEBUG', '/c',
		'/FoC:/tmp/cJSON.obj', 'C:/v/thirdparty/cJSON/cJSON.c']
	debug := msvc_cl_object_args(['-g', '-o', 'C:/tmp/a.obj', '-c', 'C:/v/a.c'], 'windows')
	assert debug == ['/nologo', '/volatile:ms', '/bigobj', '/MD', '/Z7', '/c', '/FoC:/tmp/a.obj',
		'C:/v/a.c']
}

fn test_msvc_cl_args_translate_shared_and_debug_builds() {
	args := msvc_cl_args(['-g', '-shared', '-o', 'out', 'src.c', '-mwindows'], 'windows')
	assert '/LD' in args
	assert '/Z7' in args
	assert '/Zi' !in args
	assert '/Feout' in args
	link := args[args.index('/link') + 1..]
	assert link == ['/SUBSYSTEM:WINDOWS', '/DEBUG']
}

fn test_msvc_cl_args_keep_cpp_sources_out_of_c11_mode() {
	args := msvc_cl_args(['-std=gnu++17', '-x', 'c++', '-o', 'x.obj', '-c', 'x.cpp'], 'windows')
	assert '/std:c11' !in args
	assert args.contains('x.cpp')
}

fn test_msvc_cl_args_name_the_language_of_forced_sources() {
	args := msvc_cl_args(['-o', 'out.exe', 'src.c', '-x', 'c', 'C:/tmp/helper', '-x', 'none', '-xc',
		'C:/tmp/joined', 'C:/tmp/plain.c', 'C:/tmp/helper.o', '-xnone', 'C:/tmp/archive'],
		'windows')
	inputs := args[args.index('src.c')..args.index('kernel32.lib')]
	assert inputs == ['src.c', '/TcC:/tmp/helper', '/TcC:/tmp/joined', 'C:/tmp/plain.c',
		'C:/tmp/helper.o', 'C:/tmp/archive']
	assert '/std:c11' in args
	cpp := msvc_cl_args(['-o', 'out.exe', 'src.c', '-x', 'c++', 'C:/tmp/impl.c', 'C:/tmp/impl.cpp',
		'-x', 'none'], 'windows')
	assert cpp.contains('/TpC:/tmp/impl.c')
	assert cpp.contains('C:/tmp/impl.cpp')
	assert '/std:c11' !in cpp
}

fn test_msvc_cl_args_link_objects_named_in_linker_options() {
	args := msvc_cl_args(['-o', 'out.exe', 'src.c', '-Wl,C:/tmp/helper.o,--as-needed', '-Xlinker',
		'C:/tmp/extra.lib', '-Wl,-rpath,C:/tmp/lib,/STACK:1024,C:/tmp/exports.def'],
		'windows')
	assert args[args.index('src.c')..args.index('kernel32.lib')] == ['src.c', 'C:/tmp/helper.o',
		'C:/tmp/extra.lib']
	assert args[args.index('/link') + 1..] == ['/STACK:1024', '/DEF:C:/tmp/exports.def']
}

fn test_v3_msvc_link_flags() {
	assert v3_msvc_link_flags('windows', false, false, .auto, false) == ['-Wl,/STACK:33554432']
	assert v3_msvc_link_flags('windows', false, false, .auto, true) == [
		'-Wl,/STACK:33554432',
		'-Wl,/SUBSYSTEM:WINDOWS',
	]
	assert v3_msvc_link_flags('windows', false, false, .console, true) == [
		'-Wl,/STACK:33554432',
		'-Wl,/SUBSYSTEM:CONSOLE',
	]
	assert v3_msvc_link_flags('windows', true, false, .windows, true) == []
	assert v3_msvc_link_flags('linux', false, false, .windows, true) == []
}

fn test_c_compiler_is_msvc() {
	assert c_compiler_is_msvc('cl')
	assert c_compiler_is_msvc('C:/Program Files/Microsoft Visual Studio/VC/bin/CL.EXE')
	assert c_compiler_is_msvc('msvc')
	assert c_compiler_is_msvc('clang-cl')
	assert c_compiler_is_msvc('C:/Program Files/LLVM/bin/clang-cl.exe')
	assert effective_c_compiler_name('clang-cl', pref.host_target()) == 'msvc'
	assert effective_c_compiler_name('clang-cl.exe', pref.host_target()) == 'msvc'
	assert !c_compiler_is_msvc('clang')
	assert !c_compiler_is_msvc('cc')
}

fn test_msvc_missing_cl_message_targets_windows_off_windows() {
	macos_arm := pref.Target{
		os:   'macos'
		arch: 'arm64'
	}
	assert msvc_missing_cl_message('msvc', 'macos', macos_arm).contains('use `-os windows -arch amd64 -cc msvc -o file.c`')
	linux_x64 := pref.Target{
		os:   'linux'
		arch: 'amd64'
	}
	assert msvc_missing_cl_message('msvc', 'linux', linux_x64).contains('use `-os windows -cc msvc -o file.c`')
	// An explicit Windows target, including its architecture, is kept.
	windows_arm := pref.Target{
		os:   'windows'
		arch: 'arm64'
	}
	assert msvc_missing_cl_message('msvc', 'linux', windows_arm).contains('use `-cc msvc -o file.c`')
	windows_x64 := pref.Target{
		os:   'windows'
		arch: 'amd64'
	}
	assert msvc_missing_cl_message('cl', 'windows', windows_x64).contains('Developer Command Prompt')
}

fn test_only_cl_rejects_gnu_inline_assembly() {
	assert c_compiler_rejects_gnu_asm('msvc')
	assert c_compiler_rejects_gnu_asm('C:/Program Files/VC/bin/CL.EXE')
	assert !c_compiler_rejects_gnu_asm('clang-cl')
	assert !c_compiler_rejects_gnu_asm('C:/Program Files/LLVM/bin/clang-cl.exe')
	assert !c_compiler_rejects_gnu_asm('clang')
}

fn test_msvc_checker_fixture_header_probe() {
	$if windows && msvc {
		compiler := v3_c_compiler_command_alias(@CCOMPILER, 'windows')
		saved := msvc_require_cl(compiler, 'windows', pref.host_target())
		defer {
			msvc_restore_environment(saved)
		}
		assert checker_fixture_header_exists('<stdio.h>', @FILE, compiler)
		assert checker_fixture_header_exists('<errno.h>', @FILE, compiler)
		assert !checker_fixture_header_exists('<v_missing_msvc_checker_fixture_header.h>', @FILE,
			compiler)
	}
}

fn test_msvc_selected_standard_is_not_overridden_by_generated_default() {
	for standard in ['/std:c11', '/std:c17'] {
		args := msvc_cl_args([standard, '-c', 'main.c'], 'windows')
		assert args.filter(it.starts_with('/std:')) == [standard], args.str()
	}
	no_standard := msvc_translate_cl_args(['-c', 'main.c'], 'windows', true, false)
	assert !no_standard.any(it.starts_with('/std:')), no_standard.str()
	default_standard := msvc_cl_args(['-c', 'main.c'], 'windows')
	assert default_standard.filter(it.starts_with('/std:')) == ['/std:c11']
	for standard in ['-std=c17', '/std:c17'] {
		args := msvc_cl_args(['-std=gnu11', standard, '-c', 'main.c'], 'windows')
		assert args.filter(it.starts_with('/std:')) == ['/std:c17'], args.str()
	}
	legacy := msvc_translate_cl_args(['-std=c99', '-c', 'main.c'], 'windows', true, false)
	assert !legacy.any(it.starts_with('/std:')), legacy.str()
}

fn test_msvc_native_boehm_objects_use_msvc_alignof_in_c11_and_c17() {
	alias := '/D__alignof__=__alignof'
	for source in [r'C:\v\thirdparty\libatomic_ops\atomic_ops.c', 'thirdparty/libgc/gc.c'] {
		for standard in ['-std=c11', '-std=gnu11', '/std:c17'] {
			args := msvc_cl_object_args([standard, '-c', source], 'windows')
			assert alias in args, args.str()
		}
		assert alias !in msvc_cl_object_args(['-c', source], 'windows')
	}
	assert alias !in msvc_cl_object_args(['-std=c11', '-c', 'other/gc.c'], 'windows')
	assert alias !in msvc_cl_args(['-std=c11', '-c', 'src.c'], 'windows')
}

fn test_msvc_native_cpp_standard_selection_reaches_cl() {
	for standard in ['c++14', 'c++17', 'c++20', 'gnu++20'] {
		flag := cxx_standard_flag_for_compiler(standard, false, 'cl')
		args := msvc_cl_object_args([flag, '-x', 'c++', '-c', 'helper.cpp'], 'windows')
		assert args.filter(it.starts_with('/std:')) == [
			'/std:' + standard.replace('gnu++', 'c++'),
		], args.str()
	}
	assert cxx_standard_flag_for_compiler('c++20', true, 'cl') == ''
	assert cxx_standard_flag_for_compiler('', false, 'cl') == ''
	mut stats := CObjectCacheStats{}
	assert c_native_standard_flag('', false, 'cl', mut stats) == ''
	raw := msvc_cl_object_args(['-std=c++20', '-c', 'helper.cpp'], 'windows')
	assert raw.filter(it.starts_with('/std:')) == ['/std:c++20'], raw.str()
}

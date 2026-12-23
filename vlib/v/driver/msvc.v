module driver

import os
import v.gen.c as cgen
import v.pref

// MSVC's `cl` does not accept the gcc-style command lines that the rest of the driver
// builds. msvc_cl_args translates them, and msvc_lower_c_file makes the generated C
// itself acceptable to `cl` (see cgen.msvc_compat_c_source).

const msvc_default_libs = ['kernel32.lib', 'user32.lib', 'advapi32.lib', 'ws2_32.lib']

// Libraries that gcc-style toolchains link separately, but that are part of the MSVC
// C runtime or have no Windows counterpart.
const msvc_ignored_libs = ['m', 'pthread', 'dl', 'rt', 'c', 'gcc', 'gcc_s', 'stdc++', 'mingw32',
	'mingwex', 'moldname', 'msvcrt', 'ucrt']

// Options that take the following argument as their operand and have no MSVC meaning.
const msvc_ignored_options_with_operand = ['-arch', '-target', '-isysroot', '--sysroot', '-MT',
	'-MF', '-MQ', '-framework']

const msvc_source_extensions = ['.c', '.cc', '.cpp', '.cxx']

const msvc_linker_input_extensions = ['.o', '.obj', '.lib', '.a', '.res', '.def']

// c_compiler_is_msvc reports whether a C compiler command is MSVC's `cl`, judging by its
// name only (like effective_c_compiler_name, but without running the compiler).
// clang-cl uses the same command-line and SDK ABI.
fn c_compiler_is_msvc(compiler string) bool {
	name := os.file_name(compiler).to_lower_ascii()
	return name in ['cl', 'cl.exe', 'clang-cl', 'clang-cl.exe'] || name.contains('msvc')
}

// c_compiler_rejects_gnu_asm reports whether an MSVC command uses cl.exe's C frontend.
// clang-cl shares the MSVC ABI and arguments but accepts GNU inline assembly.
fn c_compiler_rejects_gnu_asm(compiler string) bool {
	name := os.file_name(compiler).to_lower_ascii()
	return c_compiler_is_msvc(compiler) && name !in ['clang-cl', 'clang-cl.exe']
}

// v_msvc_link_flags returns the linker options for a Windows program linked by MSVC,
// in `-Wl,` form so msvc_cl_args passes them after `/link`.
fn v_msvc_link_flags(target_os string, is_shared bool, is_o bool, subsystem pref.Subsystem, windows_gui_app bool) []string {
	if target_os != 'windows' || is_shared || is_o {
		return []
	}
	// Match the 32 MiB main thread stack that gcc-style Windows builds reserve.
	mut flags := ['-Wl,/STACK:33554432']
	match subsystem {
		.console {
			flags << '-Wl,/SUBSYSTEM:CONSOLE'
		}
		.windows {
			flags << '-Wl,/SUBSYSTEM:WINDOWS'
		}
		.auto {
			if windows_gui_app {
				flags << '-Wl,/SUBSYSTEM:WINDOWS'
			}
		}
	}
	return flags
}

// msvc_cl_args translates the gcc-style arguments for V's generated C into arguments
// for MSVC's `cl`. Options without an MSVC counterpart (warning selection, code
// generation tuning like `-fwrapv`) are dropped. Standard selections are translated.
fn msvc_cl_args(args []string, target_os string) []string {
	return msvc_translate_cl_args(args, target_os, true, true)
}

// msvc_cl_object_args is msvc_cl_args for third-party C sources, which are compiled in
// `cl`'s own default mode unless a standard was explicitly selected.
fn msvc_cl_object_args(args []string, target_os string) []string {
	return msvc_translate_cl_args(args, target_os, false, false)
}

fn msvc_translate_cl_args(args []string, target_os string, generated bool, use_default_c11 bool) []string {
	// `/bigobj`: the program is one translation unit with tens of thousands of functions.
	mut compile := ['/nologo', '/volatile:ms', '/bigobj', '/MD']
	if generated {
		// V's C must declare everything it calls; its string literals are UTF-8.
		compile << ['/we4013', '/utf-8']
	}
	mut inputs := []string{}
	mut libs := []string{}
	mut link := []string{}
	mut output := ''
	mut compile_only := false
	mut is_shared := false
	mut is_debug := false
	mut has_cpp := false
	mut selected_standard := ''
	mut has_standard_selection := false
	// The language that `-x` selects for the inputs after it, until `-x none`.
	mut language := ''
	mut i := 0
	for i < args.len {
		arg := args[i]
		i++
		if arg.len == 0 {
			continue
		}
		next := if i < args.len { args[i] } else { '' }
		match arg {
			'-o' {
				output = next
				i++
				continue
			}
			'-c' {
				compile_only = true
				continue
			}
			'-shared' {
				is_shared = true
				continue
			}
			'-g', '-g3', '-ggdb' {
				is_debug = true
				continue
			}
			'-w' {
				compile << '/w'
				continue
			}
			'-x' {
				language = next.trim_space()
				i++
				continue
			}
			'-I', '-isystem', '-iquote', '-idirafter' {
				compile << '/I${next}'
				i++
				continue
			}
			'-D' {
				compile << '/D${next}'
				i++
				continue
			}
			'-U' {
				compile << '/U${next}'
				i++
				continue
			}
			'-include' {
				compile << '/FI${next}'
				i++
				continue
			}
			'-L' {
				link << '/LIBPATH:${next}'
				i++
				continue
			}
			'-l' {
				msvc_add_lib(mut libs, next)
				i++
				continue
			}
			'-Xlinker' {
				msvc_add_linker_options(mut link, mut inputs, [next])
				i++
				continue
			}
			'-mwindows' {
				link << '/SUBSYSTEM:WINDOWS'
				continue
			}
			'-mconsole' {
				link << '/SUBSYSTEM:CONSOLE'
				continue
			}
			else {}
		}
		if arg in msvc_ignored_options_with_operand {
			i++
			continue
		}
		if arg.starts_with('@') {
			compile << arg
			continue
		}
		if arg.starts_with('/std:') {
			has_standard_selection = true
			selected_standard = arg
			continue
		}
		if arg.starts_with('-std=') {
			has_standard_selection = true
			standard := arg.all_after('=')
			selected_standard = if standard.contains('++') {
				cxx_standard_flag_for_compiler(standard, false, 'cl')
			} else {
				if !pref.c_std_is_valid(standard) {
					eprintln('error: unsupported MSVC language-standard option: ${arg}')
					exit(1)
				}
				c_standard_flag_for_compiler(standard, false, 'cl', false, true)
			}
			continue
		}
		joined_language := c_joined_source_language(arg)
		if joined_language.len > 0 {
			language = joined_language
			continue
		}
		lower := arg.to_lower_ascii()
		if language in ['c', 'c++'] && !arg.starts_with('-') && !(arg.starts_with('/')
			&& !os.exists(arg)) && !msvc_linker_input_extensions.any(lower.ends_with(it)) {
			// `cl` takes the language of a source from its extension, and links a file
			// without a known one as an object. `/Tc` and `/Tp` name it, as `-x` does.
			extension_language := if lower.ends_with('.c') {
				'c'
			} else if msvc_source_extensions.any(lower.ends_with(it)) {
				'c++'
			} else {
				''
			}
			if language == 'c++' {
				has_cpp = true
			}
			inputs << if extension_language == language {
				arg
			} else if language == 'c++' {
				'/Tp${arg}'
			} else {
				'/Tc${arg}'
			}
			continue
		}
		if msvc_source_extensions.any(lower.ends_with(it)) && !arg.starts_with('-') {
			if !lower.ends_with('.c') {
				has_cpp = true
			}
			inputs << arg
			continue
		}
		if msvc_linker_input_extensions.any(lower.ends_with(it)) && !arg.starts_with('-') {
			if lower.ends_with('.def') {
				link << '/DEF:${arg}'
			} else {
				inputs << arg
			}
			continue
		}
		if arg.starts_with('-I') {
			compile << '/I${arg[2..]}'
		} else if arg.starts_with('-D') {
			compile << '/D${arg[2..]}'
		} else if arg.starts_with('-U') {
			compile << '/U${arg[2..]}'
		} else if arg.starts_with('-L') {
			link << '/LIBPATH:${arg[2..]}'
		} else if arg.starts_with('-l') {
			msvc_add_lib(mut libs, arg[2..])
		} else if arg.starts_with('-Wl,') {
			msvc_add_linker_options(mut link, mut inputs, arg[4..].split(','))
		} else if arg.starts_with('-O') {
			level := arg[2..]
			compile << match level {
				'0' { '/Od' }
				's', 'z', '1' { '/O1' }
				else { '/O2' }
			}
		} else if arg == '-Werror=implicit-function-declaration' {
			// Already enabled by the default `/we4013`.
		} else if arg.starts_with('/') && !os.exists(arg) {
			// An MSVC option given directly, for example with `-cflags`.
			compile << arg
		} else if !arg.starts_with('-') {
			// Another linker input, such as an extensionless library path.
			inputs << arg
		}
		// Any other gcc-style option (`-W...`, `-f...`, `-m...`, `-pthread`,
		// `-municode`, `-M...`) has no MSVC equivalent that V relies on.
	}
	// In C11 mode libatomic_ops asserts alignment with `__alignof__(*(addr))`, an
	// expression, while MSVC's `__alignof` only takes a type. The bundled Boehm objects
	// compile separately from the program, so they keep MSVC's default C mode.
	mut boehm_object := false
	if !generated && selected_standard in ['/std:c11', '/std:c17'] && inputs.len == 1 {
		source := '/' + inputs[0].replace('\\', '/')
		boehm_object = source.ends_with('/thirdparty/libatomic_ops/atomic_ops.c')
			|| source.ends_with('/thirdparty/libgc/gc.c')
	}
	if selected_standard != '' && !boehm_object {
		compile << selected_standard
	}
	if generated && !has_cpp {
		// C11 mode also enables MSVC's conforming preprocessor. It defines `__STDC__`,
		// which hides the POSIX names (`popen`, `fileno`, ...) that V calls.
		if use_default_c11 && !has_standard_selection {
			compile << '/std:c11'
		}
		compile << '/D_CRT_DECLARE_NONSTDC_NAMES=1'
	}
	if is_debug {
		// `/Zi` would write the `vc140.pdb` of the working directory, which the `cl` runs of
		// builds side by side there share (C1090). `/Z7` keeps the debug information in the
		// object; the linker's `/DEBUG` still writes the program's PDB from it.
		compile << '/Z7'
		link << '/DEBUG'
	}
	if compile_only {
		compile << '/c'
		if output.len > 0 {
			compile << '/Fo${output}'
		}
	} else {
		if is_shared {
			compile << '/LD'
		}
		if output.len > 0 {
			compile << '/Fe${output}'
		}
	}
	mut res := compile.clone()
	res << inputs
	if !compile_only {
		if target_os == 'windows' {
			for lib in msvc_default_libs {
				if lib !in libs {
					res << lib
				}
			}
		}
		res << libs
		if link.len > 0 {
			res << '/link'
			res << link
		}
	}
	return res
}

fn msvc_add_lib(mut libs []string, name string) {
	mut lib := name.trim_space()
	if lib.starts_with(':') {
		lib = lib[1..]
	}
	if lib.len == 0 || lib in msvc_ignored_libs {
		return
	}
	if !lib.to_lower_ascii().ends_with('.lib') {
		lib += '.lib'
	}
	if lib !in libs {
		libs << lib
	}
}

// msvc_add_linker_options translates the gcc-style linker arguments of one `-Wl,` or
// `-Xlinker`. An object or a library among them is an input of the link, as it is
// for GNU ld.
fn msvc_add_linker_options(mut link []string, mut inputs []string, options []string) {
	for option in options {
		lower := option.to_lower_ascii()
		if option.len > 0 && !option.starts_with('-') && !(option.starts_with('/')
			&& !os.exists(option)) && msvc_linker_input_extensions.any(lower.ends_with(it)) {
			if lower.ends_with('.def') {
				link << '/DEF:${option}'
			} else {
				inputs << option
			}
			continue
		}
		msvc_add_linker_option(mut link, option)
	}
}

// msvc_add_linker_option translates one gcc-style linker option (the operand of
// `-Wl,` or `-Xlinker`) for MSVC's `link`.
fn msvc_add_linker_option(mut link []string, option string) {
	if option.len == 0 {
		return
	}
	if option.starts_with('/') {
		link << option
		return
	}
	if option.starts_with('--stack=') {
		link << '/STACK:${option.all_after('=')}'
	} else if option.starts_with('--subsystem=') || option.starts_with('-subsystem=') {
		link << '/SUBSYSTEM:${option.all_after('=').to_upper_ascii()}'
	} else if option.starts_with('-L') {
		link << '/LIBPATH:${option[2..]}'
	}
	// Other GNU linker options (`-rpath`, `--as-needed`, ...) have no MSVC equivalent.
}

// msvc_lower_c_file rewrites a generated C file in place, so MSVC can compile it.
fn msvc_lower_c_file(path string) ! {
	source := os.read_file(path)!
	os.write_file(path, cgen.msvc_compat_c_source(source))!
}

// msvc_require_cl prepares the environment MSVC's compiler needs on Windows (see
// msvc_prepare_environment), and exits with an explanation when the compiler cannot be run. It
// returns the variables it set, which are for the C compiler only: the caller hands them to
// msvc_restore_environment once the C compiler is done, before the built program can start.
fn msvc_require_cl(c_compiler string, host_os string, target pref.Target) []MsvcSavedVariable {
	prepared := if host_os == 'windows' {
		msvc_prepare_environment(c_compiler, target)
	} else {
		MsvcPreparation{}
	}
	os.find_abs_path_of_executable(c_compiler) or {
		eprintln(msvc_missing_cl_message(c_compiler, host_os, target))
		if prepared.problem != '' {
			eprintln(prepared.problem)
		}
		msvc_restore_environment(prepared.saved)
		exit(1)
	}
	if prepared.problem != '' {
		eprintln('warning: ${prepared.problem}')
	}
	return prepared.saved
}

// msvc_missing_cl_message explains why `cl` cannot run. Off Windows, it suggests generating
// the C file instead, for a Windows target: C generated for the host target contains the
// host's platform code, which MSVC cannot compile.
fn msvc_missing_cl_message(c_compiler string, host_os string, target pref.Target) string {
	if host_os == 'windows' {
		return '`-cc msvc` could not find `${c_compiler}`. Run V from a Visual Studio Developer Command Prompt (or after `vcvars64.bat`), so that `cl` and its INCLUDE/LIB environment are available.'
	}
	mut flags := []string{}
	if target.os != 'windows' {
		flags << '-os windows'
		// The target architecture follows the host otherwise. V's MSVC code paths (for
		// example the `math.bits` intrinsics) target x64.
		if target.arch != 'amd64' {
			flags << '-arch amd64'
		}
	}
	flags << ['-cc msvc', '-o file.c']
	return '`-cc msvc` can only compile on Windows. To generate C for MSVC on ${host_os}, use `${flags.join(' ')}`, and compile `file.c` with `cl` on Windows.'
}

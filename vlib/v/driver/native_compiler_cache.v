module driver

import os
import v.pref

// The cache can rely on the platform toolchain and V's bundled TinyCC. An
// arbitrary command can choose different tools or options on every invocation
// while reporting the same --version. Its outputs stay local to the build.
fn v_native_compiler_cacheable(compiler string) bool {
	return v_native_compiler_cacheable_in_root(compiler, '')
}

fn v_native_compiler_cacheable_in_root(compiler string, vroot string) bool {
	path := os.find_abs_path_of_executable(compiler) or { return false }
	resolved := os.real_path(path)
	bundled := os.join_path('thirdparty', 'tcc', 'tcc.exe')
	// A standalone compiler can run from vlib/v or an output directory.
	// Its selected bundled TinyCC belongs to the resolved source checkout.
	if !(vroot != '' && resolved == os.real_path(os.join_path(vroot, bundled)))
		&& resolved != os.real_path(os.join_path(@VEXEROOT, bundled))
		&& resolved != os.real_path(os.join_path(os.dir(os.executable()), bundled)) {
		if !v_system_compiler_path(path, resolved) {
			return false
		}
		if v_compiler_tools_are_redirected() {
			return false
		}
	}
	return v_is_native_executable(resolved)
}

// v_native_object_compiler_cacheable_in_root reports whether the native object cache can rely on
// `compiler`. Next to the compilers that every cache trusts, these are the GCC installations of
// Windows, which are in a directory of the user's choice. Without this, each build of a program
// with a MinGW GCC compiles the garbage collector and the other native helpers again.
fn v_native_object_compiler_cacheable_in_root(compiler string, vroot string) bool {
	if v_native_compiler_cacheable_in_root(compiler, vroot) {
		return true
	}
	$if windows {
		path := os.find_abs_path_of_executable(compiler) or { return false }
		resolved := os.real_path(path)
		return v_is_gcc_installation_driver(resolved) && !v_compiler_tools_are_redirected()
			&& v_is_native_executable(resolved)
	}
	return false
}

// v_is_gcc_installation_driver reports whether `path` is the driver of a complete GCC installation
// for Windows: `<root>/bin/gcc.exe`, with the compiler proper that this driver starts,
// `cc1.exe`, below the same root. A launcher (of Scoop, Chocolatey or ccache, for example) is an
// executable with the same name, but it has no such files next to it, and can start anything.
fn v_is_gcc_installation_driver(path string) bool {
	normalized := path.replace('\\', '/')
	name := normalized.all_after_last('/').to_lower_ascii()
	if name !in ['gcc.exe', 'g++.exe', 'cc.exe', 'c++.exe'] && !name.ends_with('-w64-mingw32-gcc.exe')
		&& !name.ends_with('-w64-mingw32-g++.exe') {
		return false
	}
	bin := normalized.all_before_last('/')
	if bin.all_after_last('/').to_lower_ascii() != 'bin' {
		return false
	}
	root := bin.all_before_last('/')
	for library in ['libexec', 'lib'] {
		// <root>/libexec/gcc/x86_64-w64-mingw32/15.2.0/cc1.exe
		machines := os.join_path(root, library, 'gcc')
		for machine in os.ls(machines) or { continue } {
			versions := os.join_path(machines, machine)
			for version in os.ls(versions) or { continue } {
				if os.is_file(os.join_path(versions, version, 'cc1.exe')) {
					return true
				}
			}
		}
	}
	return false
}

// v_compiler_tools_are_redirected reports settings that make a compiler driver start other tools
// than its own.
fn v_compiler_tools_are_redirected() bool {
	return ['GCC_EXEC_PREFIX', 'COMPILER_PATH', 'DEVELOPER_DIR', 'TOOLCHAINS'].any(os.getenv(it) != '')
}

// v_is_native_executable reads the file magic: even trusted directories can hold a shell shim.
fn v_is_native_executable(path string) bool {
	magic := v_read_file_start(path, 4).hex()
	return magic in ['7f454c46', 'cffaedfe', 'feedfacf', 'cafebabe', 'bebafeca', 'cafebabf', 'bfbafeca'] || magic.starts_with('4d5a')
}

fn v_system_compiler_path(path string, resolved string) bool {
	if os.dir(path) !in ['/usr/bin', '/bin'] {
		return false
	}
	name := os.file_name(path)
	base := name.trim_right('0123456789').trim_right('-')
	if base !in ['cc', 'gcc', 'g++', 'c++', 'clang', 'clang++', 'tcc', 'tinyc'] {
		return false
	}
	dir := os.dir(resolved)
	// Debian and Ubuntu package Clang under /usr/lib/llvm-N/bin, with
	// links in /usr/bin. The other platform drivers live in /usr/bin.
	return dir in ['/usr/bin', '/bin'] || (dir.starts_with('/usr/lib/llvm-') && os.file_name(dir) == 'bin'
		&& os.dir(dir).all_after_last('llvm-').bytes().all(it.is_digit()))
}

// TinyCC's generated -B points at its own runtime files, not at an external
// compiler or assembler. User-supplied -B is still checked before cache setup.
fn v_native_compiler_args_cacheable(compiler string, args []string) bool {
	mut has_search_prefix := false
	for arg in args {
		clean := arg.trim_space()
		if v_native_flag_is_opaque(clean) {
			return false
		}
		has_search_prefix = has_search_prefix || v_native_search_prefix_option(clean)
	}
	// Only `-B` depends on the kind of the compiler. Asking it starts the compiler, and the
	// cache asks for every native object of a build: about 120 starts for a gg program.
	return !has_search_prefix || pref.ccompiler_is_tinycc(compiler)
}

fn v_native_compiler_option_is_opaque(flag string, tinycc bool) bool {
	clean := flag.trim_space()
	return v_native_flag_is_opaque(clean) || (!tinycc && v_native_search_prefix_option(clean))
}

// v_native_search_prefix_option reports a `-B` search prefix, not a linker mode switch.
fn v_native_search_prefix_option(clean string) bool {
	return clean.starts_with('-B') && clean !in ['-Bstatic', '-Bdynamic']
}

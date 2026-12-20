module main

import os
import v.pref

// full_compiler_is_required checks the selected target, not backends being compiled into V.
fn full_compiler_is_required(args []string) bool {
	missing_backend := match selected_backend(args) {
		'fastc' {
			$if skip_fastc ? {
				true
			} $else {
				false
			}
		}
		'arm64' {
			$if skip_arm64 ? {
				true
			} $else {
				false
			}
		}
		'amd64', 'x64', 'x86_64', 'x86-64' {
			$if skip_amd64 ?|| skip_x64 ? {
				// The driver rejects -syscalls before it needs the amd64 backend.
				!compiler_option_requested(args, '-syscalls')
			} $else {
				false
			}
		}
		'riscv64', 'riscv', 'rv64' {
			$if skip_riscv64 ? {
				true
			} $else {
				false
			}
		}
		'loongarch64', 'loongarch', 'la64' {
			$if skip_loongarch64 ? {
				true
			} $else {
				false
			}
		}
		'arm32', 'arm', 'aarch32' {
			$if skip_arm32 ? {
				true
			} $else {
				false
			}
		}
		'wasm' {
			$if skip_wasm ? {
				true
			} $else {
				false
			}
		}
		'eval' {
			$if skip_eval ? {
				true
			} $else {
				false
			}
		}
		else {
			false
		}
	}
	// The driver rejects tracing and vlibc on these backends before loading backend code.
	return missing_backend && !compiler_option_requested(args, '-trace-calls')
		&& !compiler_define_is_enabled(args, 'vlibc')
}

fn compiler_define_is_enabled(args []string, name string) bool {
	for i := 0; i < args.len; i++ {
		arg := args[i]
		define := if arg in ['-d', '-define'] {
			i++
			args[i] or { return false }
		} else if arg in ['-prof', '-profile'] {
			if profile_option_consumes_value(args, i) {
				i++
			}
			continue
		} else if arg == '-cf' || pref.option_may_consume_value(arg) {
			i++
			continue
		} else if arg.starts_with('-d') {
			arg[2..]
		} else {
			continue
		}
		// An explicitly empty value does not add the bare name to the driver's defines.
		if define.all_before('=').trim_space() == name
			&& (!define.contains('=') || define.all_after_first('=').len > 0) {
			return true
		}
	}
	return false
}

// full_compiler_build_args returns the options that build the full compiler a `-b fastc` (or
// other optional backend) compilation is handed to. For `-b fastc`, a `-prod` compiler builds an
// optimized one: otherwise `vprod -b fastc` would generate C with an unoptimized helper.
fn full_compiler_build_args(ownership bool, is_prod bool) []string {
	mut build_args := ['-all-backends', '-gc', 'none', '-prealloc', '-nocache']
	if is_prod {
		build_args << '-prod'
	}
	// Keep both capabilities together instead of bouncing between helper compilers.
	if ownership {
		build_args << ['-d', 'ownership']
	}
	return build_args
}

// launch_full_compiler builds all optional backends once, then forwards the original request.
@[noreturn]
fn launch_full_compiler(args []string) {
	vexe := os.real_path(os.executable())
	vroot := find_vroot(vexe) or {
		find_vroot(@VEXEROOT) or {
			eprintln('the V source tree could not be found')
			exit(1)
		}
	}
	// Only FastC needs an optimized helper: it generates the C of the program. A
	// `-prod` build of the whole compiler takes minutes (and is too large for the
	// MinGW assembler), so `vprod -b wasm` and the other backends keep a plain helper.
	mut is_prod := false
	$if prod {
		is_prod = selected_backend(args) == 'fastc'
	}
	build_args := full_compiler_build_args(ownership_checker_is_compiled()
		|| ownership_compiler_is_required(compiler_args_before_program(args)), is_prod)
	// The child merges VFLAGS itself. Forwarding the already merged arguments would
	// apply options such as -cflags twice and change the requested compilation.
	launch_optional_compiler(vexe, vroot, 'v3_full', 'full V3', build_args, os.args[1..])
}

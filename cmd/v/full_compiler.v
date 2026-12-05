module main

import os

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
	// The driver rejects tracing on these backends before loading backend code.
	return missing_backend && !compiler_option_requested(args, '-trace-calls')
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
	mut build_args := ['-all-backends', '-gc', 'none', '-prealloc', '-nocache']
	// Keep both capabilities together instead of bouncing between helper compilers.
	if ownership_checker_is_compiled() || ownership_compiler_is_required(compiler_args_before_program(args)) {
		build_args << ['-d', 'ownership']
	}
	// The child merges VFLAGS itself. Forwarding the already merged arguments would
	// apply options such as -cflags twice and change the requested compilation.
	launch_optional_compiler(vexe, vroot, 'v3_full', 'full V3', build_args, os.args[1..])
}

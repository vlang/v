module main

import os
import v.pref

// The interpreter is linked only into the optional compiler built with `-d vmeta`.
fn meta_compiler_is_compiled() bool {
	$if vmeta ? {
		return true
	}
	return false
}

fn meta_compiler_is_required(args []string) bool {
	return compiler_option_requested(args, pref.internal_meta_compiler_flag)
}

const meta_compiler_build_args = ['-d', 'vmeta', '-gc', 'none', '-prealloc']

// meta_compiler_args keeps requested capabilities in one helper executable. Compiling in
// support uses a define, so bootstrapping never requests compile-time evaluation itself.
fn meta_compiler_args(args []string) []string {
	options := compiler_args_before_program(args)
	mut build_args := meta_compiler_build_args.clone()
	if ownership_checker_is_compiled() || ownership_compiler_is_required(options) {
		build_args << ['-d', 'ownership']
	}
	// Discovery can happen inside an all-backend helper. Carry its requested
	// backend into this helper instead of building another full compiler afterward.
	if selected_backend(options) in ['fastc', 'arm64', 'amd64', 'x64', 'x86_64', 'x86-64', 'wasm',
		'eval'] {
		build_args << '-all-backends'
	}
	return build_args
}

@[noreturn]
fn launch_meta_compiler(args []string) {
	vexe := os.real_path(os.executable())
	vroot := find_vroot(vexe) or {
		find_vroot(@VEXEROOT) or {
			eprintln('the V source tree could not be found')
			exit(1)
		}
	}
	// The child merges VFLAGS and applies the project's backend itself. Forward only
	// the original arguments, so flags with additive values are not applied twice.
	launch_optional_compiler(vexe, vroot, 'vmeta', 'V meta', meta_compiler_args(args), os.args[1..])
}

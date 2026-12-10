module main

import v.pref

fn test_meta_compiler_dispatch_respects_argument_boundaries() {
	flag := pref.internal_meta_compiler_flag
	for args in [
		[flag, 'main.v'],
		['main.v', flag],
		[flag, 'run', 'main.v', 'argument'],
		[flag, '-e', 'println(1)'],
		['-meta-limit', '100', flag, 'main.v'],
	] {
		assert meta_compiler_is_required(compiler_args_before_program(args)), args.str()
	}
	for args in [
		['main.v'],
		['-meta', 'main.v'],
		['--meta', 'main.v'],
		['-d', 'vmeta', 'cmd/v'],
		['-dvmeta', 'cmd/v'],
		['-cflags', flag, 'main.v'],
		['-o', flag, 'main.v'],
		['-meta-limit', flag, 'main.v'],
		['run', 'main.v', flag],
		['crun', 'main.v', flag],
		['script.vsh', flag],
		['-e', 'println(1)', flag],
		['-e=println(1)', flag],
	] {
		assert !meta_compiler_is_required(compiler_args_before_program(args)), args.str()
	}
}

fn test_meta_compiler_bootstrap_does_not_request_execution() {
	assert !meta_compiler_is_required(meta_compiler_build_args)
	assert compiler_define_is_enabled(meta_compiler_build_args, 'vmeta')
	assert !compiler_option_requested(meta_compiler_build_args, pref.internal_meta_compiler_flag)
}

fn test_meta_compiler_keeps_requested_ownership_support() {
	for mode in ['-ownership', '--ownership', '-autofree'] {
		args := meta_compiler_args([pref.internal_meta_compiler_flag, mode, 'main.v'])
		assert compiler_define_is_enabled(args, 'vmeta')
		assert compiler_define_is_enabled(args, 'ownership')
	}
	$if !ownership ? {
		assert !compiler_define_is_enabled(meta_compiler_args([
			pref.internal_meta_compiler_flag,
			'run',
			'main.v',
			'-ownership',
		]),
			'ownership')
	}
}

fn test_meta_compiler_keeps_requested_backend_support() {
	for backend in ['arm64', 'amd64', 'wasm', 'eval', 'fastc'] {
		requested := [pref.internal_meta_compiler_flag, '-b', backend, 'main.v']
		args := meta_compiler_args(requested)
		assert '-all-backends' in args, backend
		assert compiler_define_is_enabled(args, 'vmeta')
	}
	assert '-all-backends' !in meta_compiler_args([pref.internal_meta_compiler_flag, 'run', 'main.v',
		'-b', 'wasm'])
}

module main

fn test_meta_compiler_dispatch_respects_argument_boundaries() {
	for args in [
		['-meta', 'main.v'],
		['--meta', 'main.v'],
		['main.v', '-meta'],
		['-meta', 'run', 'main.v', 'argument'],
		['-meta', '-e', 'println(1)'],
		['-meta-limit', '100', '-meta', 'main.v'],
	] {
		assert meta_compiler_is_required(compiler_args_before_program(args)), args.str()
	}
	for args in [
		['main.v'],
		['-d', 'vmeta', 'cmd/v'],
		['-dvmeta', 'cmd/v'],
		['-cflags', '-meta', 'main.v'],
		['-o', '--meta', 'main.v'],
		['-meta-limit', '-meta', 'main.v'],
		['run', 'main.v', '-meta'],
		['crun', 'main.v', '--meta'],
		['script.vsh', '-meta'],
		['-e', 'println(1)', '-meta'],
		['-e=println(1)', '--meta'],
	] {
		assert !meta_compiler_is_required(compiler_args_before_program(args)), args.str()
	}
}

fn test_meta_compiler_bootstrap_does_not_request_execution() {
	assert !meta_compiler_is_required(meta_compiler_build_args)
	assert compiler_define_is_enabled(meta_compiler_build_args, 'vmeta')
	assert !compiler_option_requested(meta_compiler_build_args, '-meta')
}

fn test_meta_compiler_keeps_requested_ownership_support() {
	for mode in ['-ownership', '--ownership', '-autofree'] {
		args := meta_compiler_args(['-meta', mode, 'main.v'])
		assert compiler_define_is_enabled(args, 'vmeta')
		assert compiler_define_is_enabled(args, 'ownership')
	}
	$if !ownership ? {
		assert !compiler_define_is_enabled(meta_compiler_args(['-meta', 'run', 'main.v', '-ownership']),
			'ownership')
	}
}

fn test_meta_compiler_keeps_requested_backend_support() {
	for backend in ['arm64', 'amd64', 'wasm', 'eval', 'fastc'] {
		requested := ['-meta', '-b', backend, 'main.v']
		args := meta_compiler_args(requested)
		assert ('-all-backends' in args) == full_compiler_is_required(requested), backend
		assert compiler_define_is_enabled(args, 'vmeta')
	}
	assert '-all-backends' !in meta_compiler_args(['-meta', 'run', 'main.v', '-b', 'wasm'])
}

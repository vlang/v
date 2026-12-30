// vtest batch: allowed
module main

fn test_optional_compiler_inherits_launcher_build_mode() {
	for base_args in [ownership_compiler_build_args, ['-all-backends', '-gc', 'none']] {
		args := optional_compiler_build_args(base_args, '')
		msan := optional_compiler_build_args(base_args, 'sanitize-memory-clang')
		// Other CI jobs build the helper inside a test's time limit.
		ci := optional_compiler_build_args(base_args, 'tcc-linux')
		assert ci == base_args
		$if prod {
			assert args == [...base_args, '-prod']
			assert msan == [...args, '-cc', 'clang', '-parallel-cc', '-no-prod-options', '-cflags',
				'-O2']
		} $else {
			assert args == base_args
			assert msan == base_args
		}
	}
}

fn test_ci_jobs_build_the_fastc_helper_without_prod() {
	for ownership in [false, true] {
		plain := full_compiler_build_args(ownership, false)
		optimized := full_compiler_build_args(ownership, true)
		assert '-prod' in optimized
		assert optional_compiler_build_args(optimized, 'docker-ubuntu-musl') == plain
		assert '-prod' in optional_compiler_build_args(optimized, '')
		assert '-prod' in optional_compiler_build_args(optimized, 'sanitize-memory-clang')
	}
}

fn test_full_compiler_dispatch_respects_argument_boundaries() {
	for args in [
		['-compile-backend', 'arm64', 'cmd/v'],
		['-all-backends', 'cmd/v'],
		['-b', 'arm64', '-b', 'c', 'main.v'],
		['-cflags', '-b=arm64', 'main.v'],
		['run', 'main.v', '-b', 'arm64'],
		['script.vsh', '-b', 'arm64'],
		['-e', 'println(1)', '-b', 'arm64'],
	] {
		assert !full_compiler_is_required(compiler_args_before_program(args)), args.str()
	}
	$if skip_arm64 ? {
		for args in [
			['-b', 'arm64', 'main.v'],
			['-backend=arm64', 'main.v'],
			['main.v', '-b', 'arm64'],
			['-b', 'c', '-backend', 'arm64', 'run', 'main.v'],
			['-backend=arm64', '-cflags', '-trace-calls', 'main.v'],
			['-backend=arm64', 'run', 'main.v', '-trace-calls'],
		] {
			assert full_compiler_is_required(compiler_args_before_program(args)), args.str()
		}
	}
	$if skip_amd64 ?|| skip_x64 ? {
		for name in ['amd64', 'x64', 'x86_64', 'x86-64'] {
			assert full_compiler_is_required(['-b', name, 'main.v']), name
			assert full_compiler_is_required(['-b', name, '-cflags', '-syscalls', 'main.v']), name
			args := ['-b', name, 'run', 'main.v', '-syscalls']
			assert full_compiler_is_required(compiler_args_before_program(args)), args.str()
		}
	}
	$if skip_loongarch64 ? {
		for name in ['loongarch64', 'loongarch', 'la64'] {
			assert full_compiler_is_required(['-b', name, 'main.v']), name
		}
		assert !full_compiler_is_required(['-compile-backend', 'loongarch64', 'cmd/v'])
	}
	$if skip_arm32 ? {
		for name in ['arm32', 'arm', 'aarch32'] {
			assert full_compiler_is_required(['-b', name, 'main.v']), name
		}
		args := ['-b', 'arm32', 'run', 'main.v']
		assert full_compiler_is_required(compiler_args_before_program(args)), args.str()
	}
}

fn test_trace_calls_reaches_driver_without_full_compiler_dispatch() {
	for backend in ['arm64', 'amd64', 'wasm', 'eval', 'fastc'] {
		assert !full_compiler_is_required(['-b', backend, '-trace-calls', 'main.v']), backend
	}
}

fn test_syscalls_reaches_driver_without_full_compiler_dispatch() {
	for backend in ['amd64', 'x64', 'x86_64', 'x86-64'] {
		assert !full_compiler_is_required(['-b', backend, '-syscalls', 'main.v']), backend
	}
	assert !full_compiler_is_required(['-native', '-arch', 'amd64', '-syscalls', 'main.v'])
}

fn test_vlibc_reaches_driver_without_full_compiler_dispatch() {
	for backend in ['arm64', 'amd64', 'wasm', 'eval', 'fastc'] {
		for define in [['-d', 'vlibc'], ['-define', 'vlibc=1'], ['-dvlibc=1'],
			['-d', 'other', '-d', 'vlibc=1']] {
			args := ['-b', backend, ...define, 'main.v']
			assert !full_compiler_is_required(args), args.str()
		}
	}
	$if skip_fastc ? {
		for args in [
			['-b', 'fastc', '-d', 'vlibc=', 'main.v'],
			['-b', 'fastc', '-dvlibc=', 'main.v'],
			['-b', 'fastc', '-cflags', '-dvlibc', 'main.v'],
			['-b', 'fastc', 'run', 'main.v', '-d', 'vlibc'],
		] {
			assert full_compiler_is_required(compiler_args_before_program(args)), args.str()
		}
	}
}

fn test_full_compiler_build_args_follow_the_launcher_optimization() {
	assert full_compiler_build_args(false, false) == ['-all-backends', '-gc', 'none', '-prealloc',
		'-nocache']
	assert full_compiler_build_args(false, true) == ['-all-backends', '-gc', 'none', '-prealloc',
		'-nocache', '-prod']
	assert full_compiler_build_args(true, true) == ['-all-backends', '-gc', 'none', '-prealloc',
		'-nocache', '-prod', '-d', 'ownership']
}

// vtest build: !self_sandboxed_packaging?
module main

import os

const sokol_backend_macros = ['SOKOL_GLCORE', 'SOKOL_D3D11', 'SOKOL_GLES3', 'SOKOL_METAL',
	'SOKOL_VULKAN', 'SOKOL_WGPU']

fn sokol_windows_gcc() ?string {
	mut name := os.getenv('VCROSS_COMPILER_NAME')
	$if windows {
		name = 'gcc'
	}
	if name == '' {
		name = 'x86_64-w64-mingw32-gcc'
	}
	compiler := os.find_abs_path_of_executable(name) or { return none }
	target := os.exec([compiler, '-dumpmachine'])
	if target.exit_code != 0 || !target.output.trim_space().starts_with('x86_64-')
		|| !target.output.contains('mingw') {
		return none
	}
	return compiler
}

fn assert_windows_backend_flags(cflags string, expected string) {
	mut enabled := map[string]bool{}
	mut defined := map[string]bool{}
	for line in cflags.split_into_lines() {
		flag := line.trim_space()
		if !flag.starts_with('-D') && !flag.starts_with('-U') {
			continue
		}
		name := flag[2..].trim_space().all_before('=')
		if name in sokol_backend_macros {
			enabled[name] = flag.starts_with('-D')
			if flag.starts_with('-D') {
				defined[name] = true
			}
		}
	}
	for name in sokol_backend_macros {
		assert defined[name], 'missing ambient definition ${name}:\n${cflags}'
		assert enabled[name] == (name == expected), cflags
	}
}

fn test_windows_sokol_backends_ignore_ambient_backend_defines() {
	test_root := os.join_path(os.vtmp_dir(), 'sokol_windows_backend_selection_${os.getpid()}')
	os.mkdir_all(test_root) or { panic(err) }
	previous_cflags := os.getenv('CFLAGS')
	mut had_cflags := false
	if _ := os.getenv_opt('CFLAGS') {
		had_cflags = true
	}
	defer {
		if had_cflags {
			os.setenv('CFLAGS', previous_cflags, true)
		} else {
			os.unsetenv('CFLAGS')
		}
		os.rmdir_all(test_root) or {}
	}
	// Ambient flags precede module flags; explicit -cflags overrides are unaffected.
	os.setenv('CFLAGS', sokol_backend_macros.map('-D${it}').join(' '), true)
	compiler := sokol_windows_gcc() or { '' }
	if compiler == '' {
		eprintln('> skipping native Windows sokol builds: no amd64 MinGW GCC toolchain')
	}
	source_path := os.join_path(test_root, 'probe.v')
	os.write_file(source_path, 'import sokol.gfx\nfn main() { _ = gfx.Desc{} }\n') or {
		panic(err)
	}
	for backend in ['SOKOL_GLCORE', 'SOKOL_D3D11'] {
		mut base := [@VEXE, '-nocache', '-gc', 'none', '-os', 'windows', '-arch', 'amd64']
		if backend == 'SOKOL_D3D11' {
			base << ['-d', 'sokol_d3d11']
		}
		flags_path := os.join_path(test_root, '${backend}.cflags')
		mut generate_cmd := base.clone()
		generate_cmd << ['-cc', 'gcc', '-generate-c-project', os.join_path(test_root, backend),
			'-dump-c-flags', flags_path, source_path]
		generated := os.exec(generate_cmd)
		assert generated.exit_code == 0, '${backend}: ${generated.output}'
		cflags := os.read_file(flags_path) or { panic(err) }
		assert_windows_backend_flags(cflags, backend)
		if compiler != '' {
			mut build_cmd := base.clone()
			build_cmd << ['-cc', compiler, '-o', os.join_path(test_root, '${backend}.exe'),
				source_path]
			built := os.exec(build_cmd)
			assert built.exit_code == 0, '${backend}: ${built.output}'
		}
	}
}

module main

import os

// exe_suffix is needed because os.exec spawns an absolute path as written, without adding .exe.
const exe_suffix = $if windows { '.exe' } $else { '' }

fn test_main_locals_can_use_argument_names() {
	root := os.join_path(os.vtmp_dir(), 'main_argument_names_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	body := 'mut argc := 7
mut argv := "local"
argc += 1
argv += "-value"
assert argc == 8
assert argv == "local-value"
assert os.args.len == 3
assert os.args[1..] == ["first", "second"]
assert argument_names(argc, argv) == "8:local-value"
'
	helper := 'fn argument_names(argc int, argv string) string {
return "\${argc}:\${argv}"
}
'
	mut compiler := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		$if glibc ? {
			if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
				// Keep the inferred define order to share the module cache.
				compiler << '-glibc'
			}
		}
		if job == 'sanitize-address-clang-without-gc' {
			compiler << ['-d', 'no_segfault_handler']
		}
	}
	for index, source in [
		'module main\nimport os\nfn main() {\n${body}}\n${helper}',
		'import os\n${helper}\n${body}',
		'@[translated]\nmodule main\nimport os\nfn main() {\n${body}}\n${helper}',
	] {
		path := os.join_path(root, 'main_${index}.v')
		os.write_file(path, source)!
		for flags in ['', '-no-parallel -nocache'] {
			executable := os.join_path(root, 'program_${index}${exe_suffix}')
			build := os.exec([...compiler, ...(os.split_args(flags) or { panic(err) }), '-gc',
				'none', '-o', executable, path])
			assert build.exit_code == 0, build.output
			run := os.exec([executable, 'first', 'second'])
			assert run.exit_code == 0, run.output
		}
	}
}

fn test_no_main_object_keeps_void_returns() {
	root := os.join_path(os.vtmp_dir(), 'no_main_returns_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main
import os
fn main() {
 if os.args.len > 0 { return }
 println("unreachable")
}
')!
	for flags in ['', '-no-parallel -nocache'] {
		object := os.join_path(root, 'main.o')
		result := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), '-gc', 'none', '-d',
			'no_main', '-o', '${object}', source])
		assert result.exit_code == 0, result.output
		assert os.exists(object)
	}
	mut compiler := [@VEXE]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			// Keep the inferred define order to share the module cache.
			compiler << '-glibc'
		}
	}
	executable := os.join_path(root, 'program${exe_suffix}')
	result := os.exec([...compiler, '-gc', 'none', '-o', executable, source])
	assert result.exit_code == 0, result.output
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output == ''
}

fn test_reflected_bound_method_with_scalar_return_remains_a_callback() {
	root := os.join_path(os.vtmp_dir(), 'reflected_method_value_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	os.write_file(source_path, 'struct App { mut: value int }
fn (mut app App) add(x int) int {
 app.value += x
 return app.value
}
fn reflected[T](mut app T) {
 \$for method in T.methods {
  \$if method.name == "add" {
   callback := app.\$method
   assert callback(1) == 1
   assert callback(2) == 3
  }
 }
}
fn main() {
 mut app := App{}
 reflected[App](mut app)
 assert app.value == 3
 println("passed")
}
')!
	mut compiler := [@VEXE, '-no-retry-compilation', '-nocache']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			compiler << ['-gc', 'none']
			$if glibc ? {
				compiler << '-glibc'
			}
		}
	}
	for flags in [[]string{}, ['-prealloc']] {
		result := os.exec([...compiler, ...flags, 'run', source_path])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'passed', result.output
	}
}

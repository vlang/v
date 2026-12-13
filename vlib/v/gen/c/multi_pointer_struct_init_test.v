module main

import os
import time
import v.cmdexec

// A generic `T{}` with `T = &&S` (and `&T{}` with `T = &S`) is a pointer value, so its
// heap slot has the pointer's C type. A `S*` slot stored in a `S**` is rejected by
// gcc 14 and later; `-Werror` makes older compilers and clang reject it too.
fn test_multi_pointer_struct_init_has_the_pointer_c_type() ! {
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'multi_pointer_struct_init_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(@VEXEROOT, 'vlib', 'v', 'tests',
		'generic_multi_pointer_struct_init_test.v')
	generated := os.join_path(root, 'probe.c')
	compiled := cmdexec.run(@VEXE, ['-gc', 'none', '-nocache', '-o', generated, source])
	assert compiled.exit_code == 0, compiled.output
	mut cc_args := ['-std=gnu11', '-fsyntax-only']
	if os.exec([cc, '--version']).output.contains('clang') {
		// clang counts dropped `const` qualifiers in this group; only the pointee
		// types matter here.
		cc_args << ['-Wno-everything', '-Werror=incompatible-pointer-types',
			'-Wno-error=incompatible-pointer-types-discards-qualifiers']
	} else {
		cc_args << '-Werror=incompatible-pointer-types'
	}
	checked := os.exec([cc, ...cc_args, generated])
	assert checked.exit_code == 0, checked.output
}

const embedded_defaults_root = os.join_path(os.vtmp_dir(),
	'embedded_defaults_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(embedded_defaults_root) or {}
}

const embedded_struct_defaults_source = 'interface Value {
	value() int
}
struct Number {
	number int = 7
}
fn (n Number) value() int { return n.number }
struct Inner {
	payload Value = Number{}
	answer int = 42
}
struct Middle {
	Inner
}
struct Outer {
	Middle
}
fn check_embedded_struct_defaults() {
	x := Outer{}
	assert x.answer == 42
	assert x.payload.value() == 7
	y := Outer{answer: 13}
	assert y.answer == 13
	assert y.payload.value() == 7
}
'

// use_stdout builds its logger from log_default_level (info by default), so the
// level it leaves is info. The embedded Log default (debug) applies only to direct use.
const embedded_logger_defaults_source = 'import log
fn check_embedded_logger_defaults() {
	mut direct := log.ThreadSafeLog{}
	assert direct.get_level() == .debug
	log.use_stdout()
	slevel := \$d("log_default_level", "info")
	expected := log.level_from_tag(slevel.to_upper()) or { panic("invalid log level") }
	assert log.get_level() == expected
	log.info("logger-defaults-ok")
}
'

fn test_embedded_struct_preserves_interface_and_scalar_defaults() {
	run_embedded_interface_defaults_source('nested')
}

fn test_log_use_stdout_preserves_embedded_defaults() {
	output := run_embedded_interface_defaults_source('logger')
	assert output.contains('logger-defaults-ok'), output
}

fn run_embedded_interface_defaults_source(name string) string {
	program := os.join_path(embedded_defaults_root, 'program' + $if windows { '.exe' } $else { '' })
	if !os.is_executable(program) {
		os.mkdir_all(embedded_defaults_root) or { panic(err) }
		os.write_file(os.join_path(embedded_defaults_root, 'nested.v'),
			embedded_struct_defaults_source) or { panic(err) }
		os.write_file(os.join_path(embedded_defaults_root, 'logger.v'),
			embedded_logger_defaults_source) or { panic(err) }
		os.write_file(os.join_path(embedded_defaults_root, 'main.v'), 'import os

fn main() {
	match os.args[1] {
		"nested" { check_embedded_struct_defaults() }
		"logger" { check_embedded_logger_defaults() }
		else { panic("unknown embedded defaults probe") }
	}
}
') or { panic(err) }
		mut flags := ['-nocache']
		$if linux {
			if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
				flags << ['-gc', 'none']
				$if glibc ? {
					flags << '-glibc'
				}
			}
		}
		built := cmdexec.run(@VEXE, [...flags, '-o', program, embedded_defaults_root])
		assert built.exit_code == 0, built.output
	}
	// Each probe gets a fresh process so the logger's globals stay isolated.
	result := cmdexec.run(program, [name])
	assert result.exit_code == 0, '${name}: ${result.output}'
	return result.output
}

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

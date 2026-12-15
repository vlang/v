module main

import os
import time
import v.cmdexec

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

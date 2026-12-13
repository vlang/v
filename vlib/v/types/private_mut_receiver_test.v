module main

import os

fn private_receiver_compiler_args() []string {
	mut args := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			args << ['-gc', 'none']
		}
		$if glibc ? {
			if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
				args << ['-d', 'glibc']
			}
		}
	}
	return args
}

const private_receiver_module = 'module counter

pub struct Counter {
mut:
 value int
}

pub fn (mut c Counter) inc() {
 c.value++
}

pub fn (c Counter) get() int {
 return c.value
}
'

fn private_receiver_fixture(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'private_mut_receiver_${name}_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'counter'))!
	os.write_file(os.join_path(root, 'counter', 'counter.v'), private_receiver_module)!
	return root
}

fn test_private_mut_methods_reject_immutable_receivers() {
	root := private_receiver_fixture('immutable')!
	defer { os.rmdir_all(root) or {} }
	cases := {
		'local':      'fn check_local() {
 c := counter.Counter{}
 c.inc()
}'
		'parameter':  'fn start(c counter.Counter) {
 c.inc()
}
fn check_parameter() {
 mut c := counter.Counter{}
 start(c)
}'
		'loop':       'fn check_loop() {
 values := [counter.Counter{}]
 for c in values {
  c.inc()
 }
}'
		'receiver':   'fn (c counter.Counter) start() {
 c.inc()
}
fn check_receiver() {
 mut c := counter.Counter{}
 c.start()
}'
		'os_command': 'import os

fn (c os.Command) start_it() {
 c.start() or { panic(err) }
}
fn check_os_command() {
 mut cmd := os.Command{path: "echo hello"}
 cmd.start_it()
}'
	}
	mut calls := []string{cap: cases.len}
	for name, source in cases {
		os.write_file(os.join_path(root, 'case_${name}.v'), 'import counter\n' + source + '\n')!
		calls << 'check_${name}()'
	}
	os.write_file(os.join_path(root, 'main.v'), 'fn main() { ${calls.join('; ')} }\n')!
	result := os.exec([...private_receiver_compiler_args(), '-check', root])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
	for name in cases.keys() {
		assert diagnostics.any(it.contains('case_${name}.v:')
			&& it.contains('`c` is immutable, declare it with `mut`')), result.output
	}
}

fn test_private_mut_methods_preserve_mutable_receiver_state() {
	root := private_receiver_fixture('mutable')!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, 'import counter
fn start(mut c counter.Counter) {
 c.inc()
}
fn check_mutable_parameter() {
 mut c := counter.Counter{}
 start(mut c)
 assert c.get() == 1
 c.inc()
 assert c.get() == 2
 println("ok")
}
fn check_pointer_receiver() {
 c := &counter.Counter{}
 c.inc()
 assert c.get() == 1
 println("ok")
}
fn main() {
 check_mutable_parameter()
 check_pointer_receiver()
}
')!
	result := os.exec([...private_receiver_compiler_args(), 'run', path])
	assert result.exit_code == 0, result.output
	assert result.output.split_into_lines() == ['ok', 'ok'], result.output
}

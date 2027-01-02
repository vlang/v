module main

import os
import wasm

// These tests cover `v -b wasm -component -wit file.wit`: the options, the files that it writes
// and the errors. vlib/wit tests the components themselves.

const guest = "module main

__global start = int(0)

fn init() {
	start = 1
}

@[export: 'add_one']
pub fn add_one(x u32) u32 {
	return x + u32(start)
}

@[export: 'greet']
pub fn greet(name string) string {
	return 'Hello, ' + name + '!'
}
"

const guest_wit = 'package example:demo;

world guest {
	export add-one: func(x: u32) -> u32;
	export greet: func(name: string) -> string;
}
'

const workdir = os.join_path(os.vtmp_dir(), 'wasm_component_cli_${os.getpid()}')

fn testsuite_begin() {
	// A filter of the outer `v test` must not hide the test file that a case here passes to v.
	os.unsetenv('VTEST_ONLY')
	os.mkdir_all(workdir)!
	os.chdir(workdir)!
	os.write_file('guest.v', guest)!
	os.write_file('guest.wit', guest_wit)!
}

fn testsuite_end() {
	os.chdir(os.dir(workdir))!
	os.rmdir_all(workdir) or {}
}

fn v(args ...string) os.Result {
	mut command := [@VEXE, '-enable-globals']
	command << args
	return os.exec(command)
}

// compile_component returns the component that the options write to `path`.
fn compile_component(path string, args ...string) []u8 {
	result := v(...args)
	assert result.exit_code == 0, result.output
	component := os.read_bytes(path) or { panic(err) }
	assert wasm.is_component(component)
	return component
}

fn test_component_has_the_functions_of_the_wit() {
	files := os.ls('.')!
	component := compile_component('out.wasm', '-b', 'wasm', '-component', '-wit', 'guest.wit',
		'-o', 'out.wasm', 'guest.v').bytestr()
	// The core module is not written to a file of its own.
	assert os.ls('.')!.len == files.len + 1
	for name in ['add-one', 'greet', 'cabi_realloc'] {
		assert component.contains(name), name
	}
	tools := os.find_abs_path_of_executable('wasm-tools') or {
		eprintln('> wasm-tools unavailable; skipping the validation of the component')
		return
	}
	for args in [
		['validate', '--features', 'component-model', 'out.wasm'],
		['component', 'targets', 'guest.wit', 'out.wasm'],
	] {
		mut command := [tools]
		command << args
		result := os.exec(command)
		assert result.exit_code == 0, result.output
	}
}

fn test_component_runs_init_functions_on_instantiation() {
	node := os.find_abs_path_of_executable('node') or {
		eprintln('> node unavailable; skipping the execution of the core module')
		return
	}
	// Node cannot run components, but the core module is its section 1.
	os.write_file('core.cjs', "const bytes = require('fs').readFileSync(process.argv[2]);
const assert = require('assert');
let at = 8, id = 0, size = 0;
while (id != 1) {
  at += size;
  id = bytes[at++];
  size = 0;
  let shift = 0;
  do {
    size |= (bytes[at] & 127) << shift;
    shift += 7;
  } while (bytes[at++] & 128);
}
const core = new WebAssembly.Module(bytes.subarray(at, at + size));
assert.equal(new WebAssembly.Instance(core).exports.add_one(41), 42);
")!
	os.write_file('with_main.v', guest + '\nfn main() {\n}\n')!
	for file in ['guest.v', 'with_main.v'] {
		compile_component('init.wasm', '-b', 'wasm', '-component', '-wit', 'guest.wit', '-o', 'init.wasm',
			file)
		result := os.exec([node, 'core.cjs', 'init.wasm'])
		assert result.exit_code == 0, '${file}: ${result.output}'
	}
}

fn test_component_options_in_any_order() {
	expected := compile_component('order.wasm', '-b', 'wasm', '-component', '-wit', 'guest.wit', '-o',
		'order.wasm', 'guest.v')
	// `test` is also the name of a command.
	os.cp('guest.wit', 'test')!
	for args in [
		['-wit', 'test', '-component', '-b', 'wasm', '-o', 'order.wasm', 'guest.v'],
		['guest.v', '-o', 'order.wasm', '-wit', 'test', '-b', 'wasm', '-component'],
		['-component', 'guest.v', '-backend', 'wasm', '-o', 'order.wasm', '-wit', 'guest.wit'],
	] {
		os.rm('order.wasm')!
		assert compile_component('order.wasm', ...args) == expected, args.str()
	}
}

fn test_component_default_output_and_project_backend() {
	expected := compile_component('guest.wasm', '-b', 'wasm', '-component', '-wit', 'guest.wit',
		'guest.v')
	os.mkdir('project')!
	os.cp('guest.v', 'project/guest.v')!
	os.write_file('project/v.mod', "Module {\n\tname: 'project'\n\tbackend: 'wasm'\n}\n")!
	project := compile_component('project.wasm', '-component', '-wit', 'guest.wit', '-o',
		'project.wasm', 'project')
	assert project.len == expected.len
}

fn test_core_module_does_not_depend_on_wit_files() {
	os.mkdir('core')!
	os.cp('guest.v', 'core/guest.v')!
	mut modules := [][]u8{}
	for _ in 0 .. 2 {
		result := v('-b', 'wasm', 'core/guest.v')
		assert result.exit_code == 0, result.output
		modules << os.read_bytes('core/guest.wasm')!
		os.write_file('core/guest.wit', guest_wit)!
	}
	assert modules[0] == modules[1]
	assert !wasm.is_component(modules[0])
	assert !modules[0].bytestr().contains('cabi_realloc')
}

// check_error compiles with an existing output file, which an error must not change.
fn check_error(message string, args ...string) {
	os.write_file('old.wasm', 'old') or { panic(err) }
	files := os.ls('.') or { panic(err) }
	result := v(...args)
	assert result.exit_code == 1, '${args}: ${result.output}'
	assert result.output.contains(message), '${args}: ${result.output}'
	assert os.ls('.') or { panic(err) } == files, args.str()
	assert os.read_file('old.wasm') or { panic(err) } == 'old', args.str()
}

fn test_option_errors() {
	os.write_file('x_test.v', 'fn test_x() {\n}\n')!
	component := ['-b', 'wasm', '-component', '-wit', 'guest.wit', '-o', 'old.wasm']
	check_error('error: -component requires -wit', '-b', 'wasm', '-component', '-o', 'old.wasm',
		'guest.v')
	check_error('error: -wit requires -component', '-b', 'wasm', '-wit', 'guest.wit', '-o', 'old.wasm',
		'guest.v')
	check_error('error: -component requires -b wasm', '-component', '-wit', 'guest.wit', '-o',
		'old.wasm', 'guest.v')
	check_error('error: -component requires -b wasm', '-b', 'js', '-component', '-wit', 'guest.wit',
		'-o', 'old.wasm', 'guest.v')
	check_error('option `-wit` requires a value', '-b', 'wasm', '-o', 'old.wasm', '-component',
		'guest.v', '-wit')
	for args in [['run', 'guest.v'], ['crun', 'guest.v'], ['test', 'x_test.v'], ['x_test.v']] {
		mut all := component.clone()
		all << args
		check_error('error: -component cannot be used with run, crun or test', ...all)
	}
	mut shared_args := component.clone()
	shared_args << ['-shared', 'guest.v']
	check_error('error: -component cannot be used with -shared', ...shared_args)
	check_error('error: -component cannot write to standard output', '-b', 'wasm', '-component',
		'-wit', 'guest.wit', '-o', '-', 'guest.v')
}

fn test_wit_errors() {
	os.write_file('broken.v', 'module main\n\npub fn f() int {\n\treturn unknown\n}\n')!
	for body, message in {
		'world w { export f: func(; }':            'bad.wit:2:26: error_syntax'
		'world w { export f: func(x: nothing); }': 'bad.wit:2:29: error_unknown_type'
		'interface i {}':                          'exactly one world, but this one has 0'
		'world a {}\nworld b {}':                  'exactly one world, but this one has 2'
	} {
		os.write_file('bad.wit', 'package a:b;\n${body}\n')!
		// The WIT file is checked before the program.
		check_error(message, '-b', 'wasm', '-component', '-wit', 'bad.wit', '-o', 'old.wasm',
			'broken.v')
	}
	check_error('error: cannot read `missing.wit`', '-b', 'wasm', '-component', '-wit', 'missing.wit',
		'-o', 'old.wasm', 'guest.v')
}

fn test_guest_that_does_not_match_the_wit() {
	os.write_file('pair.v',
		"module main\n\nstruct Pair {\n\ta int\n}\n\n@[export: 'f']\npub fn f(s string) Pair {\n\treturn Pair{s.len}\n}\n")!
	for body, message in {
		'export g: func();':                    'does not export a function with this name'
		'export f: func(s: string) -> u64;':    'but `f` has'
		'export f: func(s: list<u8>);':         'is not supported in components'
		'export f: func(s: string) -> string;': 'wasm: export `f` has no canonical-ABI signature'
	} {
		os.write_file('bad.wit', 'package a:b;\nworld w { ${body} }\n')!
		args := ['-b', 'wasm', '-component', '-wit', 'bad.wit', '-o', 'old.wasm', 'pair.v']
		check_error(message, ...args)
		check_error('error: bad.wit:2:', ...args)
	}
}

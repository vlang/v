module eval

import os
import v.parser

fn test_eval_script_args_are_isolated_and_retained_across_runs() {
	mut first := create()
	mut second := create()
	mut args := ['compiler.v', '-o', 'output with spaces', '--flag']
	first.set_script_args(args)
	second.set_script_args(['other.v'])
	args[1] = 'changed'
	for _ in 0 .. 2 {
		first.run_text('import os\nfn main() { println(os.args.join("|")) }') or { panic(err) }
		assert first.stdout() == 'compiler.v|-o|output with spaces|--flag\n'
		second.run_text('import os\nfn main() { println(os.args.join("|")) }') or { panic(err) }
		assert second.stdout() == 'other.v\n'
	}
	first.set_script_args([]string{})
	first.run_text('import os\nfn main() { assert os.args.len == 0 }') or { panic(err) }
}

fn test_eval_script_args_are_available_in_global_initializers() {
	mut e := create()
	e.set_script_args(['compiler.v', 'input.v'])
	e.run_text('
import os
__global input = os.args[1]
fn main() { assert input == "input.v" }
') or { panic(err) }
}

fn test_eval_script_args_preserve_user_module_constants() {
	mut e := create()
	e.set_script_args(['program.v'])
	mut p := parser.Parser.new(&e.prefs)
	p.parse_text('custom_os.v', 'module os\npub const args = ["custom"]')
	a := p.parse_text('main.v', 'import os\nfn main() { println(os.args[0]) }')
	e.run_files(a) or { panic(err) }
	assert e.stdout() == 'custom\n'
}

fn test_eval_cli_forwards_program_arguments() {
	dir := os.join_path(os.vtmp_dir(), 'eval_script_args_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'args.v')
	os.write_file(source, 'import os\n__global first = os.args[1]\nfn main() { println(first); println(os.args[1..].join("|")) }') or { panic(err) }
	result := os.exec([@VEXE, '-enable-globals', '-b', 'eval', 'run', source, '-o', 'output with spaces',
		'--flag'])
	assert result.exit_code == 0, result.output
	assert result.output == '-o\n-o|output with spaces|--flag\n'
}

fn test_eval_script_args_preserve_user_module_globals() {
	mut e := create()
	e.set_script_args(['program.v'])
	mut p := parser.Parser.new(&e.prefs)
	p.parse_text('custom_os.v', 'module os\n__global args = ["custom"]')
	a := p.parse_text('main.v', 'import os\nfn main() { println(os.args[0]) }')
	e.run_files(a) or { panic(err) }
	assert e.stdout() == 'custom\n'

	mut empty := create()
	empty.set_script_args(['program.v'])
	mut empty_parser := parser.Parser.new(&empty.prefs)
	empty_parser.parse_text('custom_os.v', 'module os')
	empty_ast := empty_parser.parse_text('main.v', 'import os\nfn main() {}')
	empty.run_files(empty_ast) or { panic(err) }
	assert 'args' !in empty.globals['os']
}

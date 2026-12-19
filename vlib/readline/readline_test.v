module readline

import os

// The test executable doubles as a probe: `read_line` reads stdin, so the
// input-driven test runs it as a child with `Process.set_stdin_path`.
const readline_probe_arg = '--vtest-readline-probe'

fn no_lines(s string) string {
	return s.replace('\n', ' ')
}

fn testsuite_begin() {
	if os.args.len != 2 || os.args[1] != readline_probe_arg {
		return
	}
	mut r := Readline{}
	line := r.read_line('') or {
		eprintln('read_line failed: ${err.msg()}')
		exit(1)
	}
	empty := r.read_line('') or {
		eprintln('read_line failed on an empty line: ${err.msg()}')
		exit(1)
	}
	println('line=[${line}]')
	println('empty=[${empty}]')
	exit(0)
}

fn test_read_line_strips_the_trailing_line_ending() {
	input := os.join_path(os.vtmp_dir(), 'readline_stdin_${os.getpid()}.txt')
	os.write_file(input, 'hello\n\n') or { panic(err) }
	defer {
		os.rm(input) or {}
	}
	mut child := os.new_process(os.executable())
	child.set_args([readline_probe_arg])
	child.set_redirect_stdio()
	child.set_stdin_path(input)
	child.run()
	out := child.stdout_slurp()
	errs := child.stderr_slurp()
	child.wait()
	code := child.code
	child.close()
	assert code == 0, errs
	assert out.replace('\r\n', '\n').trim_space() == 'line=[hello]\nempty=[]', out
}

fn test_struct_readline() {
	// mut rl := readline.Readline{}
	// eprintln('rl: ${rl}')
	// line := rl.read_line('Please, enter your name: ') or { panic(err) }
	// eprintln('line: ${line}')
	mut methods := []string{}
	$for method in Readline.methods {
		// eprintln('  method: ${method.name} | ' + no_lines('${method}'))
		methods << method.name
	}
	// eprintln('methods: ${methods}')
	assert 'read_line_utf8' in methods
	assert 'read_line' in methods
}

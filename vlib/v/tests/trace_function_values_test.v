import os

fn test_trace_hooks_wrap_function_values_and_preserve_returns() {
	root := os.join_path(os.vtmp_dir(), 'trace_function_values_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	os.write_file(path, 'import v.debug

fn label(value string) string {
	return value
}

fn main() {
	before := debug.add_before_call(fn (name string) {
		println(label("> before " + name))
	})
	after := debug.add_after_call(fn (name string) {
		println(label("> after " + name))
	})
	anon := fn () {
		println("call")
	}
	anon()
	inc := fn (value int) int {
		return value + 1
	}
	incremented := inc(4)
	assert incremented == 5
	maybe := fn () ?int {
		return none
	}
	empty := maybe()
	assert empty == none
	pair := fn () (int, string) {
		return 7, "seven"
	}
	number, word := pair()
	assert number == 7
	assert word == "seven"
	debug.remove_before_call(before)
	debug.remove_after_call(after)
	anon()
}
')!
	expected := ['> before anon', 'call', '> after anon', '> before inc', '> after inc',
		'> before maybe', '> after maybe', '> before pair', '> after pair', 'call']
	for production in [false, true] {
		mut args := [@VEXE, '-d', 'trace']
		if production {
			args << '-prod'
		}
		result := os.exec([...args, 'run', path])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space().split_into_lines() == expected, result.output
	}
	plain := os.exec([@VEXE, 'run', path])
	assert plain.exit_code == 0, plain.output
	assert plain.output.trim_space().split_into_lines() == ['call', 'call'], plain.output
}

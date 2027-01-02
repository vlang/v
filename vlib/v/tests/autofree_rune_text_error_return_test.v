import os

// `rune.str()` makes a new string, and `return err` gives no value that the caller could share.
const autofree_rune_text_source = "struct Errors {
	list []IError
}

fn (e &Errors) find(n int) ?IError {
	if n >= e.list.len {
		return none
	}
	return e.list[n]
}

fn words(e &Errors, s string, n int) ![]string {
	if err := e.find(n) {
		return err
	}
	return [s.clone(), s + '!']
}

fn spelled(s string) int {
	mut text := ''
	for r in s.runes() {
		text += r.str()
	}
	text += rune(text.len + 40).str()
	return text.len
}

fn run(e &Errors, list []string) int {
	mut n := 0
	for word in words(e, list[0], 1) or { return 0 } {
		n += word.len
	}
	return n + spelled(list[1])
}

fn main() {
	e := &Errors{[error('first')]}
	list := ['ab'.repeat(3), 'b c'.repeat(3)]
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run(e, list)
	}
	eprintln('END')
	if _ := words(e, list[0], 0) {
		assert false
	} else {
		assert err.msg() == 'first'
	}
	assert e.list[0].msg() == 'first'
	assert total == 69
	println('ok')
}
"

fn test_autofree_frees_rune_text_and_results_next_to_an_error() {
	root := os.join_path(os.vtmp_dir(), 'autofree_rune_text_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_rune_text_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}

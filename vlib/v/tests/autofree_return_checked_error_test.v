import os

// `return err` after `if err is ParseError` returns a copy of the error, or the error itself.
const autofree_return_checked_error_source = "struct ParseError {
	Error
	text string
}

struct LimitError {
	Error
	limit int
}

fn parse(i int) !int {
	if i == 1 {
		return ParseError{
			text: 'parse \${i}'
		}
	}
	if i == 2 {
		return LimitError{
			limit: i
		}
	}
	if i == 3 {
		return error('other \${i}')
	}
	return i
}

fn with_text(i int) !int {
	return parse(i) or {
		if err is ParseError {
			return err
		}
		return error('wrapped')
	}
}

fn without_text(i int) !int {
	return parse(i) or {
		if err is LimitError {
			return err
		}
		return error('wrapped')
	}
}

fn chain(i int) !int {
	x := parse(i) or {
		if err is ParseError {
			return err
		} else if err is LimitError {
			return err
		}
		return err
	}
	return x + 1
}

fn some(i int) ?ParseError {
	parse(i) or {
		if err is ParseError {
			return err
		}
	}
	return none
}

fn check_text(i int) string {
	with_text(i) or {
		if err is ParseError {
			println('text: \${err.text}')
			return 'parse'
		}
		return 'wrapped'
	}
	return 'none'
}

fn check_limit(i int) string {
	without_text(i) or {
		if err is LimitError {
			println('limit: \${err.limit}')
			return 'limit'
		}
		return 'wrapped'
	}
	return 'none'
}

fn check_chain(i int) string {
	chain(i) or {
		if err is ParseError {
			println('text: \${err.text}')
			return 'parse'
		}
		if err is LimitError {
			println('limit: \${err.limit}')
			return 'limit'
		}
		return 'other'
	}
	return 'none'
}

fn check_some(i int) {
	if e := some(i) {
		assert e.text == 'parse 1'
	}
}

fn main() {
	eprintln('BEGIN text')
	assert check_text(1) == 'parse'
	assert check_text(2) == 'wrapped'
	eprintln('END text')
	eprintln('BEGIN limit')
	assert check_limit(1) == 'wrapped'
	assert check_limit(2) == 'limit'
	eprintln('END limit')
	eprintln('BEGIN chain')
	assert check_chain(1) == 'parse'
	assert check_chain(2) == 'limit'
	assert check_chain(3) == 'other'
	eprintln('END chain')
	eprintln('BEGIN some')
	check_some(1)
	check_some(2)
	eprintln('END some')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_return_checked_error() {
	root := os.join_path(os.vtmp_dir(), 'autofree_return_checked_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_return_checked_error_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['text', 'limit', 'chain', 'some'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

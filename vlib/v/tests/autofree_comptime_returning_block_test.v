import os

// With -autofree, a function whose `$if autofree` block returns, as in
// `$if autofree { return s.clone() } return s`, returns a new string: the return after the
// block never runs. So a caller frees the string that it gets.
const autofree_comptime_returning_block_source = "module main

struct Val {
	t string
}

fn own(s string) string {
	\$if autofree {
		return s.clone()
	}
	return s
}

fn (v Val) text() string {
	return own(v.t)
}

fn lengths(values []Val) int {
	mut total := 0
	for value in values {
		total += value.text().len
	}
	return total
}

fn uppers(values []Val) int {
	mut total := 0
	for value in values {
		total += value.text().to_upper().len
	}
	return total
}

fn main() {
	values := [Val{'ab '.repeat(2)}, Val{'cd '.repeat(2)}]
	eprintln('BEGIN len')
	n := lengths(values)
	eprintln('END len')
	eprintln('BEGIN upper')
	m := uppers(values)
	eprintln('END upper')
	assert n == 12
	assert m == 12
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_comptime_returning_block() {
	root := os.join_path(os.vtmp_dir(), 'autofree_comptime_returning_block_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_comptime_returning_block_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['len', 'upper'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// A `goto` that jumps past the returning block reaches the last return, so that return copies the
// parameter, and a caller can free the string that it gets. The label is a statement of the
// function in `own`, and is inside a later block in `own_nested`.
const autofree_goto_past_returning_block_source = "module main

struct Val {
	t string
}

fn own(s string, skip bool) string {
	if skip {
		unsafe {
			goto done
		}
	}
	\$if autofree {
		return s.clone()
	}
	done:
	return s
}

fn own_nested(s string, skip bool) string {
	if skip {
		unsafe {
			goto done
		}
	}
	\$if autofree {
		return s.clone()
	}
	{
		done:
		return s
	}
}

fn (v Val) text(skip bool) string {
	return own(v.t, skip)
}

fn (v Val) text_nested(skip bool) string {
	return own_nested(v.t, skip)
}

fn lengths(values []Val, skip bool) int {
	mut total := 0
	for value in values {
		total += value.text(skip).len
	}
	return total
}

fn lengths_nested(values []Val, skip bool) int {
	mut total := 0
	for value in values {
		total += value.text_nested(skip).len
	}
	return total
}

fn lengths_of_locals(values []Val, skip bool) int {
	mut total := 0
	for value in values {
		direct := value.text(skip)
		nested := value.text_nested(skip)
		total += direct.len + nested.len
	}
	return total
}

fn main() {
	values := [Val{'ab '.repeat(2)}, Val{'cd '.repeat(2)}]
	eprintln('BEGIN direct')
	a := lengths(values, true)
	eprintln('END direct')
	eprintln('BEGIN nested')
	b := lengths_nested(values, true)
	eprintln('END nested')
	eprintln('BEGIN locals')
	c := lengths_of_locals(values, true)
	eprintln('END locals')
	assert c == 24
	assert a == 12
	assert b == 12
	assert lengths(values, false) == 12
	assert lengths_nested(values, false) == 12
	assert values[0].t == 'ab ab '
	assert values[1].t == 'cd cd '
	println('ok')
}
"

fn test_autofree_goto_past_returning_block_keeps_the_borrowed_string() {
	root := os.join_path(os.vtmp_dir(), 'autofree_goto_past_returning_block_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_goto_past_returning_block_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['direct', 'nested', 'locals'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

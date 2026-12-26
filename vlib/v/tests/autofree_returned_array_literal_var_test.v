import os

// With -autofree, an array literal gets its own copy of each variable that it names,
// directly or as the value of an `if`. A function that returns such a literal, or a
// local built from one, returns a new array that its callers own and free.
const autofree_returned_array_literal_var_source = "module main

struct Val {
	s string
}

type Vals = []Val

fn new_val(s string) Val {
	return Val{s.clone()}
}

fn with_names(c bool, p Val, q Val) []Val {
	mut row := [if c { p } else { q }]
	row << if c { q } else { p }
	return row
}

fn with_alias(p Val) Vals {
	mut row := Vals([]Val{})
	row << p
	return row
}

fn with_local(n string) []Val {
	none_val := new_val('')
	return [new_val(n), none_val, none_val]
}

fn with_param(n string, p Val) []Val {
	return [new_val(n), p]
}

fn with_branch(n string) []Val {
	none_val := new_val('')
	mut row := [new_val(n), if n == '' { none_val } else { new_val(n) }]
	row << none_val
	return row
}

fn main() {
	p := new_val('param')
	mut total := 0
	eprintln('BEGIN local')
	for i in 0 .. 3 {
		row := with_local('a'.repeat(i + 1))
		total += row.len
	}
	eprintln('END local')
	eprintln('BEGIN param')
	for i in 0 .. 3 {
		row := with_param('b'.repeat(i + 1), p)
		total += row.len
	}
	eprintln('END param')
	eprintln('BEGIN branch')
	for i in 0 .. 3 {
		row := with_branch('c'.repeat(i))
		total += row.len
	}
	eprintln('END branch')
	eprintln('BEGIN names')
	for i in 0 .. 3 {
		row := with_names(i == 1, p, p)
		total += row.len
	}
	eprintln('END names')
	eprintln('BEGIN alias')
	for _ in 0 .. 3 {
		row := with_alias(p)
		total += row.len
	}
	eprintln('END alias')
	assert p.s == 'param'
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_array_literal_var() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_array_literal_var_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_array_literal_var_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['local', 'param', 'branch', 'names', 'alias'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// The array also gets its own copy when an `if` yields only names, at any nesting level, and
// when a local of an alias type takes the variable. The parameters must stay valid after the
// array and its elements are freed.
const autofree_kept_param_source = "module main

struct Val {
	s string
}

type Vals = []Val

fn new_val(s string) Val {
	return Val{s.clone()}
}

fn only_params(c bool, p Val, q Val) []Val {
	return [if c { p } else { q }]
}

fn unsafe_param(c bool, p Val, q Val) []Val {
	return [if c { unsafe { p } } else { q }]
}

fn paren_param(c bool, p Val, q Val) []Val {
	return [if c { (p) } else { q }]
}

fn statement_before_param(c bool, p Val, q Val) []Val {
	return [if c {
		println('then')
		p
	} else {
		q
	}]
}

fn nested_params(c bool, p Val, q Val) []Val {
	return [if c { if p.s.len > 2 { p } else { q } } else { new_val('new') }]
}

fn else_if_params(c bool, p Val, q Val) []Val {
	return [if c { new_val('new') } else if p.s.len > 2 { p } else { q }]
}

fn one_param(c bool, p Val, q Val) []Val {
	return [if c { p } else { new_val(q.s) }]
}

fn appended_params(c bool, p Val, q Val) []Val {
	mut row := []Val{}
	row << if c { p } else { q }
	return row
}

fn appended_else_if(c bool, p Val, q Val) []Val {
	mut row := []Val{}
	row << if c { new_val('new') } else if p.s.len > 2 { p } else { q }
	return row
}

fn appended_param(c bool, p Val, q Val) []Val {
	mut row := []Val{}
	row << p
	row << if c { q } else { new_val(p.s) }
	return row
}

fn alias_param(c bool, p Val, q Val) Vals {
	mut row := Vals([]Val{})
	row << p
	return row
}

fn alias_if(c bool, p Val, q Val) Vals {
	mut row := Vals([]Val{})
	row << if c { p } else { new_val(q.s) }
	return row
}

fn alias_init(c bool, p Val, q Val) Vals {
	mut row := Vals{}
	row << if c { p } else { q }
	return row
}

fn match_params(c bool, p Val, q Val) []Val {
	return [match c {
		true { p }
		else { q }
	}]
}

fn dropped_array(c bool, p Val, q Val) []Val {
	row := [if c { p } else { q }]
	return [new_val(row[0].s)]
}

fn dropped_map(c bool, p Val, q Val) []Val {
	m := {
		'a': if c { p } else { q }
	}
	return [new_val(m['a'].s)]
}

// check allocates strings of the size of the values, which reuse storage freed too early.
fn check(name string, p Val, q Val) {
	mut fill := []string{}
	for _ in 0 .. 8 {
		fill << 'z'.repeat(40)
	}
	assert fill.len == 8
	assert p.s == 'p'.repeat(40), name
	assert q.s == 'q'.repeat(40), name
}

fn check_only_params() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := only_params(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('only_params', p, q)
	}
}

fn check_unsafe_param() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := unsafe_param(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('unsafe_param', p, q)
	}
}

fn check_paren_param() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := paren_param(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('paren_param', p, q)
	}
}

fn check_statement_before_param() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := statement_before_param(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('statement_before_param', p, q)
	}
}

fn check_nested_params() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := nested_params(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('nested_params', p, q)
	}
}

fn check_else_if_params() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := else_if_params(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('else_if_params', p, q)
	}
}

fn check_one_param() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := one_param(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('one_param', p, q)
	}
}

fn check_appended_params() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := appended_params(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('appended_params', p, q)
	}
}

fn check_appended_else_if() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := appended_else_if(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('appended_else_if', p, q)
	}
}

fn check_appended_param() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := appended_param(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('appended_param', p, q)
	}
}

fn check_alias_param() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := alias_param(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('alias_param', p, q)
	}
}

fn check_alias_if() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := alias_if(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('alias_if', p, q)
	}
}

fn check_alias_init() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := alias_init(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('alias_init', p, q)
	}
}

fn check_match_params() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := match_params(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('match_params', p, q)
	}
}

fn check_dropped_array() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := dropped_array(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('dropped_array', p, q)
	}
}

fn check_dropped_map() {
	p := new_val('p'.repeat(40))
	q := new_val('q'.repeat(40))
	for i in 0 .. 4 {
		row := dropped_map(i % 2 == 0, p, q)
		assert row[0].s.len > 2
		check('dropped_map', p, q)
	}
}

fn main() {
	check_only_params()
	check_unsafe_param()
	check_paren_param()
	check_statement_before_param()
	check_nested_params()
	check_else_if_params()
	check_one_param()
	check_appended_params()
	check_appended_else_if()
	check_appended_param()
	check_alias_param()
	check_alias_if()
	check_alias_init()
	check_match_params()
	check_dropped_array()
	check_dropped_map()
	println('ok')
}
"

fn test_autofree_returned_array_keeps_params() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_array_keeps_params_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_kept_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.ends_with('ok\n'), '${jobs}: ${out.output}'
	}
}

import os

// With -autofree, a caller frees an argument that the callee only uses in a `match` or an
// `is`, or in a struct literal that it passes to a function that only reads it. A callee that
// keeps such a value must not lose it.
const autofree_match_param_borrow_source = "import os

struct Name {
	text string
}

struct Number {
	n    int
	unit string
}

type Any = Name | Number

struct Pair {
	left  Any
	right string
}

struct Store {
mut:
	items []Any
	texts []string
}

fn by_string(s string) int {
	return match s {
		'a', 'b' { 1 }
		else { 2 }
	}
}

fn by_match(a Any) int {
	return match a {
		Name { a.text.len }
		Number { a.n + a.unit.len }
	}
}

fn by_is(a Any) int {
	if a is Name {
		return a.text.len
	}
	if a !is Number {
		return 0
	}
	return 1
}

fn by_field(p Pair) int {
	return by_is(p.left) + p.right.len
}

fn name_len(n Name) int {
	return n.text.len
}

fn in_struct(s string) int {
	return name_len(Name{s})
}

fn in_sum(s string) int {
	return by_match(Name{s}) + by_is(Number{
		n:    1
		unit: s
	})
}

fn (n Name) in_method(s string) int {
	return by_match(Name{
		text: s
	}) + n.text.len
}

fn (mut st Store) keep(a Any) int {
	match a {
		Name { st.texts << a.text }
		Number { st.items << a }
	}
	return st.texts.len + st.items.len
}

fn (mut st Store) keep_literal(s string) int {
	return st.keep(Number{ n: 1, unit: s }) + st.keep(Name{s})
}

fn ref_len(n &Name) int {
	return n.text.len
}

fn in_ref(s string) int {
	return ref_len(Name{s})
}

fn (mut st Store) keep_ref(n &Name) {
	st.texts << n.text
}

fn (mut st Store) keep_literal_ref(s string) {
	st.keep_ref(Name{s})
}

fn text(a Any) string {
	return match a {
		Name { a.text }
		Number { a.unit }
	}
}

fn text_of(s string) string {
	return text(Name{s})
}

fn main() {
	// Not a constant, because V folds a constant repeat() into a literal.
	n := os.args.len + 1
	mut total := 0
	eprintln('BEGIN borrowed')
	for _ in 0 .. 3 {
		total += by_string('x'.repeat(n))
		total += in_struct('x'.repeat(n))
		total += in_sum('x'.repeat(n))
		total += Name{'y'}.in_method('x'.repeat(n))
	}
	eprintln('END borrowed')
	assert total == 30
	mut st := Store{}
	mut texts := []string{}
	for i in 0 .. 3 {
		total += st.keep_literal('k'.repeat(n + i))
		texts << text_of('t'.repeat(n + i))
		total += by_field(Pair{ left: Name{'z'.repeat(n)}, right: 'r' })
	}
	assert st.texts == ['kk', 'kkk', 'kkkk']
	assert st.items.map(text(it)) == ['kk', 'kkk', 'kkkk']
	assert texts == ['tt', 'ttt', 'tttt']
	// The literal is passed by its address to a `&T` parameter.
	mut refs := Store{}
	for i in 0 .. 3 {
		assert in_ref('r'.repeat(n + i)) == n + i
		refs.keep_literal_ref('r'.repeat(n + i))
	}
	assert refs.texts == ['rr', 'rrr', 'rrrr']
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_match_param_borrow() {
	root := os.join_path(os.vtmp_dir(), 'autofree_match_param_borrow_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_match_param_borrow_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['borrowed'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

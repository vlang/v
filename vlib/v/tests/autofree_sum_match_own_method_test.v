import os

// With -autofree, a method of a sum type can call a `match` that calls the method with the same
// name of each variant. The string is new if the methods of the variants give new strings.
const autofree_sum_match_own_method_source = "type Expr = Name | Num | Paren

struct Name {
	s string
}

struct Num {
	n int
}

struct Paren {
	e &Expr = unsafe { nil }
}

fn (e Name) text() string {
	return '<\${e.s}>'
}

fn (e Num) text() string {
	return '\${e.n}#'
}

fn (e Paren) text() string {
	return '(\${e.e.text()})'
}

fn (e Expr) unfolded() string {
	return match e {
		Name, Num { e.text() }
		Paren { e.text() }
	}
}

fn (e Expr) text() string {
	return e.unfolded()
}

type Kept = Label | Num

struct Label {
	s string
}

// The caller does not own this string.
fn (l Label) text() string {
	return l.s
}

fn (k Kept) unfolded() string {
	return match k {
		Label, Num { k.text() }
	}
}

fn (k Kept) text() string {
	return k.unfolded()
}

fn main() {
	name := Expr(Name{'a'})
	paren := Expr(Paren{&name})
	num := Expr(Num{4})
	mut total := 0
	eprintln('BEGIN')
	for _ in 0 .. 3 {
		two := '\${name.text()} ASC'
		five := 'x \${name.text()} y \${paren.text()} z'
		plus := num.text() + '!'
		local := paren.text()
		total += two.len + five.len + plus.len + local.len
	}
	eprintln('END')
	assert total == 90
	label := Kept(Label{'label '.repeat(2)})
	for _ in 0 .. 3 {
		s := '\${label.text()}!'
		assert s == 'label label !'
	}
	more := ['x'.repeat(12), 'y'.repeat(12)]
	assert more.len == 2
	assert label.text() == 'label label '
	println('ok')
}
"

fn test_autofree_frees_the_string_of_a_sum_type_method_that_matches_its_variants() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_match_own_method_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_match_own_method_source) or { panic(err) }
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

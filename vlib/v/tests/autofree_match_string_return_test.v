import os

// A string returned from a `match` expression whose every branch makes a new
// string is owned by the caller and freed, like a returned interpolated
// string. A branch that returns a string parameter returns a copy, because the
// caller frees the result and still owns the argument.
const autofree_match_string_return_source = "struct A {
	prec int
}

struct B {
	prec int
}

type Fn = A | B

fn interp_name(i int) string {
	return 'even \${i}'
}

fn match_name(i int) string {
	return match i % 2 {
		0 { 'even \${i}' }
		else { 'odd \${i}' }
	}
}

fn (e Fn) str_of() string {
	return match e {
		A { 'A(\${e.prec})' }
		B { 'B(\${e.prec})' }
	}
}

fn borrowed(i int, s string) string {
	return match i {
		0 { s }
		else { 'other' }
	}
}

fn main() {
	mut n := 0
	eprintln('BEGIN interp')
	for i in 0 .. 3 {
		text := interp_name(i)
		n += text.len
	}
	eprintln('END interp')
	eprintln('BEGIN match')
	for i in 0 .. 3 {
		text := match_name(i)
		n += text.len
	}
	eprintln('END match')
	eprintln('BEGIN sum')
	for i in 0 .. 3 {
		e := Fn(B{i})
		s := e.str_of()
		n += s.len
	}
	eprintln('END sum')
	base := 'x'.repeat(3)
	eprintln('BEGIN borrowed')
	for i in 0 .. 2 {
		s := borrowed(i, base)
		n += s.len
	}
	eprintln('END borrowed')
	assert base == 'xxx'
	assert n == 18 + 6 + 5 + 6 + 12 + 3 + 5
}
"

fn frees_in(output string, name string) int {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n').count('free ptr:')
}

fn run_traced(name string, src string) []string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, src) or { panic(err) }
	mut outputs := []string{}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_frees_string_returned_from_match() {
	for output in run_traced('autofree_match_string_return', autofree_match_string_return_source) {
		interp := frees_in(output, 'interp')
		assert interp > 0, output
		assert frees_in(output, 'match') == interp, output
		assert frees_in(output, 'sum') == interp, output
		// Only `borrowed(0, base)` allocates: the copy of `base` that it returns.
		assert frees_in(output, 'borrowed') == 1, output
	}
}

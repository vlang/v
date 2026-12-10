import os

const autofree_conditional_string_source = 'struct Label {
	text string
}

fn label(big bool, n int) Label {
	s := if big { "" } else { "VALUE \${n}" }
	return Label{text: s}
}

fn direct(big bool, n int) string {
	s := if big { "" } else { "VALUE \${n}" }
	return s
}

fn nested(n int) string {
	return if n == 0 { "zero" } else if n == 1 { "one" } else { "VALUE \${n}" }
}

fn nested_then(outer bool, inner bool, n int) string {
	s := if outer {
		if inner { "VALUE \${n}" } else { "" }
	} else {
		""
	}
	return s
}

fn cloned(flag bool) string {
	s := if flag { "cloned".clone() } else { "" }
	return s
}

fn use_fresh_strings() {
	a := label(false, 3)
	b := label(true, 3)
	c := direct(false, 4)
	d := nested(5)
	assert a.text == "VALUE 3"
	assert b.text == ""
	assert c == "VALUE 4"
	assert d == "VALUE 5"
	assert direct(true, 4) == ""
	assert nested(0) == "zero"
	assert nested(1) == "one"
}

fn use_nested_and_cloned_strings() {
	a := nested_then(true, true, 6)
	b := nested_then(true, false, 6)
	c := nested_then(false, true, 6)
	d := cloned(true)
	e := cloned(false)
	assert a == "VALUE 6"
	assert b == ""
	assert c == ""
	assert d == "cloned"
	assert e == ""
}

fn use_borrowed_strings(text string, flag bool) {
	s := if flag { text } else { text }
	assert s == "borrowed"
	mixed := if flag { text } else { "literal" }
	assert mixed == if flag { "borrowed" } else { "literal" }
}

fn main() {
	eprintln("BEGIN fresh")
	use_fresh_strings()
	eprintln("END fresh")
	eprintln("BEGIN nested")
	use_nested_and_cloned_strings()
	eprintln("END nested")
	text := "borrowed".clone()
	eprintln("BEGIN borrowed")
	use_borrowed_strings(text, true)
	use_borrowed_strings(text, false)
	assert text == "borrowed"
	eprintln("END borrowed")
}
'

fn test_autofree_owns_conditional_strings_with_fresh_or_literal_arms() {
	root := os.join_path(os.vtmp_dir(), 'autofree_conditional_string_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_conditional_string_source)!
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cflags', '-fsanitize=address -g']
	}
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, ...extra_args, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		fresh := out.output.all_after('BEGIN fresh\n').all_before('END fresh\n')
		assert fresh.count('free ptr:') == 3, '${mode}: ${out.output}'
		nested := out.output.all_after('BEGIN nested\n').all_before('END nested\n')
		assert nested.count('free ptr:') == 2, '${mode}: ${out.output}'
		borrowed := out.output.all_after('BEGIN borrowed\n').all_before('END borrowed\n')
		assert !borrowed.contains('free ptr:'), '${mode}: ${out.output}'
	}
}

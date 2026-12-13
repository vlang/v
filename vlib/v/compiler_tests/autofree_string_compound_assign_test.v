import os
import x

const autofree_string_compound_assign_source = 'import strings

fn append_temporary(a string) {
	mut x := a.clone()
	x += strings.repeat(` `, 2)
	assert x == "abc  "
}

fn append_in_branch(a string, flag bool) {
	mut x := a.clone()
	if flag {
		x += "z"
	}
	assert x == if flag { "abcz" } else { "abc" }
}

fn append_self(a string) {
	mut x := a.clone()
	x += x
	x += x
	assert x == "abcabcabcabc"
}

fn append_evaluated_temporaries(a string) {
	mut x := a.clone()
	x += "\${x.len}"
	x += `z`
	x += x[1..2]
	assert x == "abc3zb"
}

fn append_borrowed(a string) {
	mut x := a
	x += "z"
	assert x == "abcz"
	assert a == "abc"
}

fn append_borrowed_in_branch(a string, flag bool) {
	mut x := a
	if flag {
		x += "z"
	}
	assert x == if flag { "abcz" } else { "abc" }
	assert a == "abc"
}

fn append_reassigned_borrow_in_branch(a string, flag bool) {
	mut x := ""
	x = a
	if flag {
		x += "z"
	}
	assert x == if flag { "abcz" } else { "abc" }
	assert a == "abc"
}

fn main() {
	eprintln("BEGIN temporary")
	append_temporary("abc")
	eprintln("END temporary")
	eprintln("BEGIN branch")
	append_in_branch("abc", true)
	append_in_branch("abc", false)
	eprintln("END branch")
	eprintln("BEGIN self")
	append_self("abc")
	eprintln("END self")
	eprintln("BEGIN evaluated")
	append_evaluated_temporaries("abc")
	eprintln("END evaluated")
	owner := "abc".clone()
	eprintln("BEGIN borrowed")
	append_borrowed(owner)
	assert owner == "abc"
	eprintln("END borrowed")
	eprintln("BEGIN borrowed_branch")
	append_borrowed_in_branch(owner, false)
	assert owner == "abc"
	append_borrowed_in_branch(owner, true)
	assert owner == "abc"
	eprintln("END borrowed_branch")
	eprintln("BEGIN reassigned_branch")
	append_reassigned_borrow_in_branch(owner, false)
	assert owner == "abc"
	append_reassigned_borrow_in_branch(owner, true)
	assert owner == "abc"
	eprintln("END reassigned_branch")
}
'

fn test_autofree_replaces_string_compound_assignment_owners() {
	root := os.join_path(os.vtmp_dir(), 'autofree_string_compound_assign_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_string_compound_assign_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'temporary':         3
			'branch':            3
			'self':              3
			'evaluated':         7
			'borrowed':          2
			'borrowed_branch':   3
			'reassigned_branch': 3
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

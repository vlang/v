import os

fn test_autofree_releases_fresh_literal_arguments() {
	root := os.join_path(os.vtmp_dir(), 'autofree_literal_arg_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/autofree_literal_arg.vv'),
		source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'track_heap', ...mode, '-o', os.join_path(root, 'program'), 'run',
			source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == '15\nPROBE DROP\nok', out.output
	}
}

const autofree_print_fresh_arg_source = 'struct Box {
	name string
}

fn (b Box) str() string {
	return b.name
}

fn id(s string) string {
	return s
}

fn ints(n int) {
	println(n)
	print(i64(n))
	eprintln(i16(n))
	eprint(i32(n))
}

fn strings(s string, n int) {
	println("v \${n}")
	println(s + "!")
	eprintln(s.clone())
	println(n.str())
}

fn borrowed(s string, b Box) {
	println(s)
	println(b)
	println(b.str())
	println(id(s))
}

fn in_loop(n int) {
	for i in 1 .. n + 1 {
		if i == 2 {
			println(i)
			continue
		}
		println(i)
	}
}

fn main() {
	s := "ab".repeat(2)
	b := Box{"x".repeat(3)}
	eprintln("BEGIN ints")
	ints(12345)
	eprintln("END ints")
	eprintln("BEGIN strings")
	strings(s, 7)
	eprintln("END strings")
	eprintln("BEGIN borrowed")
	borrowed(s, b)
	eprintln("END borrowed")
	eprintln("BEGIN loop")
	in_loop(3)
	eprintln("END loop")
	assert s == "abab"
	assert b.name == "xxx"
}
'

// A fresh string passed straight to a print builtin is freed after the call: a
// `.str()` temporary of a number, an interpolation, a concatenation or a clone.
// Strings the caller doesn't own (locals, parameters, user `str()` results that
// return a field, results of a function returning its parameter) are left alone.
fn test_autofree_frees_fresh_print_args() {
	root := os.join_path(os.vtmp_dir(), 'autofree_print_fresh_arg_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_print_fresh_arg_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'ints':     4
			'strings':  4
			'borrowed': 0
			'loop':     3
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

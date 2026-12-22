import os

// With -autofree, a function that returned a variant literal as its sum type
// (`return Leaf{}` from `fn f() Pred`) recorded the fields of the literal as
// the owned parts of the result. The result has no such paths, so the caller
// never freed it. The result must also copy a part that a parameter owns, because the caller
// frees both.
const autofree_returned_sum_variant_source = "struct Leaf {
	s string
}

struct Num {
	s string
}

type Pred = Leaf | Num

fn make(i int) Pred {
	return Leaf{'a'.repeat(i + 1)}
}

fn ret_in_branch(i int) int {
	p := make(i)
	if p is Leaf {
		return p.s.len
	}
	return 0
}

fn no_branch_ret(i int) int {
	p := make(i)
	mut n := 0
	if p is Leaf {
		n = p.s.len
	}
	return n
}

fn no_cast(i int) int {
	p := make(i)
	return p.type_name().len
}

fn match_ret(i int) int {
	p := make(i)
	match p {
		Leaf { return p.s.len }
		Num { return 0 }
	}
}

struct Named {
	name string
}

fn from_param(n Named) Pred {
	return Leaf{n.name}
}

fn from_local(n Named) Pred {
	s := n.name + '!'
	return Num{s}
}

fn parts(i int) int {
	n := Named{'n'.repeat(i + 1)}
	a := from_param(n)
	b := from_local(n)
	size := if a is Leaf { a.s.len } else { 0 }
	assert n.name[0] == `n`
	return size + if b is Num { b.s.len } else { 0 }
}

fn main() {
	mut t := 0
	eprintln('BEGIN ret_in_branch')
	for i in 0 .. 3 {
		t += ret_in_branch(i)
	}
	eprintln('END ret_in_branch')
	eprintln('BEGIN no_branch_ret')
	for i in 0 .. 3 {
		t += no_branch_ret(i)
	}
	eprintln('END no_branch_ret')
	eprintln('BEGIN no_cast')
	for i in 0 .. 3 {
		t += no_cast(i)
	}
	eprintln('END no_cast')
	eprintln('BEGIN match_ret')
	for i in 0 .. 3 {
		t += match_ret(i)
	}
	eprintln('END match_ret')
	eprintln('BEGIN parts')
	for i in 0 .. 3 {
		t += parts(i)
	}
	eprintln('END parts')
	println(t)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_sum_variant() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_sum_variant_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_sum_variant_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['ret_in_branch', 'no_branch_ret', 'no_cast', 'match_ret', 'parts'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

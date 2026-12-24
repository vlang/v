import os

// A local sum value built from a struct literal that reads a field of a by-value
// receiver must clone that field, so destroying the local cannot free the string
// that the receiver (and the returned sum) still uses.
const autofree_local_sum_receiver_field_source = "module main

struct Match {
	name string
}

struct NoData {}

type Data = Match | NoData

struct Expr {
	op   string
	data Data
}

fn new_expr(op string, data Data) Expr {
	return Expr{
		op:   op
		data: data
	}
}

struct Predicate {
	name string
}

fn (p Predicate) compile() Expr {
	data := Data(Match{
		name: p.name
	})
	return new_expr('MATCH', data)
}

fn main() {
	p := Predicate{5.str()}
	e := p.compile()
	println(e.op)
}
"

fn test_autofree_local_sum_receiver_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_local_sum_recv_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_local_sum_receiver_field_source) or { panic(err) }
	base := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	mut args := base.clone()
	args << ['run', source]
	out := os.exec(args)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == 'MATCH', out.output
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		mut asan_args := base.clone()
		asan_args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(asan_args)
		assert asan.exit_code == 0, asan.output
		assert asan.output.trim_space() == 'MATCH', asan.output
	}
}

import os

// With -autofree, a struct literal that is the receiver of a by-value method, and that has
// a local in a field (`Expr{op: op, args: [...]}.size()`), is freed like the same literal
// as an argument: its new fields after the call, and the local at the end of its scope.
// A method that can return its receiver itself (`Kept.fold`) keeps the fields, so the
// caller must not free them.
const autofree_struct_literal_receiver_source = "module main

struct Expr {
	op   string
	args []string
}

fn (e Expr) size() int {
	return e.op.len + e.args.len
}

fn (e Expr) same() Expr {
	return e
}

fn (e Expr) fold(always bool) Expr {
	if !always {
		return e
	}
	return Expr{
		op:   'folded'
		args: [e.op]
	}
}

fn compile(i int) Expr {
	op := 'c'.repeat(i + 1)
	return Expr{
		op:   op
		args: ['a'.repeat(i + 1)]
	}.fold(i % 2 == 0)
}

struct Box {
	n int
}

type Data = &Box | int

// A copy of a struct with a pointer sum variant is not independent, so `return e`
// returns the receiver itself. The caller must not free the fields it lent to it.
struct Kept {
	op   string
	args []string
	data Data = 0
}

fn (e Kept) fold(always bool) Kept {
	if !always {
		return e
	}
	return Kept{
		op:   'folded'
		args: [e.op.clone()]
	}
}

fn keep(i int) Kept {
	op := 'k'.repeat(i + 1)
	return Kept{
		op:   op
		args: ['a'.repeat(i + 1)]
	}.fold(i % 2 == 0)
}

fn main() {
	mut total := 0
	eprintln('BEGIN read')
	for i in 0 .. 3 {
		op := 'x'.repeat(i + 1)
		total += Expr{
			op:   op
			args: ['a'.repeat(i + 1)]
		}.size()
		total += op.len
	}
	eprintln('END read')
	eprintln('BEGIN same')
	for i in 0 .. 3 {
		op := 'y'.repeat(i + 1)
		e := Expr{
			op:   op
			args: ['b'.repeat(i + 1)]
		}.same()
		total += e.size()
	}
	eprintln('END same')
	eprintln('BEGIN fold')
	for i in 0 .. 3 {
		e := compile(i)
		total += e.size()
	}
	eprintln('END fold')
	for i in 0 .. 4 {
		k := keep(i)
		total += k.op.len + k.args.len
	}
	assert total == 41 + 7 + 3 + 7 + 5
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_struct_literal_receiver() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_literal_receiver_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_literal_receiver_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['read', 'same', 'fold'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

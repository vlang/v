import os

// With -autofree, an array literal of borrowed values, such as `keep([l, r])`,
// owns only its buffer. The callee stores a clone of the array, so the caller
// frees the buffer after the call. This is also true when the elements have a
// pointer field, which the clone shares, and when the callee passes the array
// on to another function.
const autofree_borrowed_array_literal_arg_source = "module main

struct Slot {
	v int
}

struct Expr {
	op   string
	slot &Slot = unsafe { nil }
}

struct Holder {
	args []Expr
}

fn keep(args []Expr) Holder {
	return Holder{
		args: args
	}
}

fn forward(name string, args []Expr) Holder {
	if name.len == 0 {
		return Holder{}
	}
	return keep(args)
}

fn store(i int) int {
	l := Expr{
		op: 'l'.repeat(i + 1)
	}
	r := Expr{
		op: 'r'.repeat(i + 1)
	}
	h := keep([l, r])
	return h.args[1].op.len + l.op.len
}

fn forwarded(i int) int {
	l := Expr{
		op: 'l'.repeat(i + 1)
	}
	r := Expr{
		op: 'r'.repeat(i + 1)
	}
	h := forward('||', [l, r])
	return h.args[0].op.len + r.op.len
}

fn main() {
	mut total := 0
	eprintln('BEGIN store')
	for i in 0 .. 3 {
		total += store(i)
	}
	eprintln('END store')
	eprintln('BEGIN forward')
	for i in 0 .. 3 {
		total += forwarded(i)
	}
	eprintln('END forward')
	println(if total == 24 { 'ok' } else { total.str() })
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_borrowed_array_literal_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_borrowed_array_literal_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_borrowed_array_literal_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['store', 'forward'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// The clone() of these elements keeps a pointer to its receiver, which is inside the
// buffer of the argument, so the caller must not free that buffer. churn() reuses freed
// memory, so a kept pointer to a freed buffer would not give the expected names.
const autofree_array_arg_custom_clone_source = "module main

struct Node {
	name   string
	origin &Node = unsafe { nil }
}

fn (n &Node) clone() Node {
	return Node{
		name:   n.name.clone()
		origin: unsafe { n }
	}
}

struct Tree {
	nodes []Node
}

fn keep(nodes []Node) Tree {
	return Tree{
		nodes: nodes
	}
}

fn forward(nodes []Node) Tree {
	return keep(nodes)
}

fn churn(name string) int {
	mut total := 0
	for _ in 0 .. 50 {
		other := []Node{len: 2, init: Node{
			name: name
		}}
		total += other.len
	}
	return total
}

fn main() {
	for i in 0 .. 3 {
		l := Node{
			name: 'l'.repeat(i + 3)
		}
		r := Node{
			name: 'r'.repeat(i + 3)
		}
		stored := keep([l, r])
		forwarded := forward([l, r])
		if churn('other') != 100 {
			return
		}
		println(stored.nodes[1].origin.name)
		println(forwarded.nodes[0].origin.name)
	}
}
"

fn test_autofree_array_literal_arg_with_clone_that_keeps_its_receiver() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_arg_custom_clone_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_arg_custom_clone_source) or { panic(err) }
	expected := 'rrr\nlll\nrrrr\nllll\nrrrrr\nlllll'
	base := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		mut args := base.clone()
		args << ['run', source]
		out := os.exec(args)
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space().replace('\r\n', '\n') == expected, '${jobs}: ${out.output}'
	}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		mut args := base.clone()
		args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(args)
		assert asan.exit_code == 0, asan.output
		assert asan.output.contains(expected), asan.output
	}
}

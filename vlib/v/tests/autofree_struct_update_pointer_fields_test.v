import os

// A struct update of a parameter copies the other fields, also if the struct has a reference or a
// sum type with a pointer variant.
const autofree_struct_update_pointer_fields_source = "import os

type Node = &Leaf | Leaf

struct Leaf {
	text string
}

struct Fun {
	name string
	args []Node
	text string
}

struct Ref {
	name string
	leaf &Leaf = unsafe { nil }
	text string
}

fn new_fun(n int, is_pointer bool) Fun {
	leaf := Leaf{'b'.repeat(n)}
	return Fun{
		name: 'a'.repeat(n)
		args: if is_pointer { [Node(&Leaf{'b'.repeat(n)})] } else { [Node(leaf)] }
	}
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
}

fn leaf_text(node Node) string {
	return match node {
		Leaf { node.text }
		&Leaf { node.text }
	}
}

fn with_text(f Fun, text string) Fun {
	mut g := Fun{
		...f
		text: text
	}
	return g
}

fn returned(f Fun, text string) Fun {
	return Fun{
		...f
		text: text
	}
}

fn maybe(f Fun, text string) ?Fun {
	if text == '' {
		return none
	}
	return Fun{
		...f
		text: text
	}
}

fn returned_ref(r Ref, text string) Ref {
	return Ref{
		...r
		text: text
	}
}

fn check_fun(f Fun, n int, text string) {
	assert f.name == 'a'.repeat(n)
	assert leaf_text(f.args[0]) == 'b'.repeat(n)
	assert f.text == text
}

fn check(n int) {
	for is_pointer in [false, true] {
		f := new_fun(n, is_pointer)
		{
			check_fun(with_text(f, 'x'), n, 'x')
			g := with_text(f, 'y')
			check_fun(g, n, 'y')
		}
		reuse(n)
		check_fun(f, n, '')
		{
			g := returned(f, 'z')
			check_fun(g, n, 'z')
		}
		reuse(n)
		check_fun(f, n, '')
		if g := maybe(f, 'w') {
			check_fun(g, n, 'w')
		}
		reuse(n)
		check_fun(f, n, '')
	}
	r := Ref{
		name: 'a'.repeat(n)
		leaf: &Leaf{'b'.repeat(n)}
	}
	{
		q := returned_ref(r, 'x')
		assert q.name == r.name
		assert q.leaf.text == 'b'.repeat(n)
	}
	reuse(n)
	assert r.name == 'a'.repeat(n)
	assert r.leaf.text == 'b'.repeat(n)
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_struct_update_pointer_fields() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_update_pointer_fields_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_update_pointer_fields_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}

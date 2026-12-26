import os

// With -autofree, a statement that calls a recursive function frees the result.
const autofree_recursive_result_statement_source = "import os

struct Item {
	name string
}

struct Nil {}

type Data = Item | Nil

struct Expr {
	op   string
	args []Expr
	data Data = Nil{}
}

type Node = Leaf | Tree

struct Leaf {
	name string
}

struct Tree {
	kids []Node
}

fn (n Node) rec(s string) !Expr {
	match n {
		Leaf { return Expr{ op: n.name.repeat(2) } }
		Tree { return Expr{ op: s.repeat(2), args: [n.kids[0].rec(s)!] } }
	}
}

fn (n Node) disp(s string) !Expr {
	return match n {
		Leaf { n.go(s)! }
		Tree { n.go(s)! }
	}
}

fn (l Leaf) go(s string) !Expr {
	if s == '' {
		return error('e')
	}
	return Expr{ op: l.name.repeat(2) }
}

fn (l Tree) go(s string) !Expr {
	if s == '' {
		return error('e')
	}
	return Expr{ op: s.repeat(2), args: [l.kids[0].disp(s)!] }
}

fn main() {
	s := 's'.repeat(os.args.len + 5)
	node := Node(Leaf{s})
	tree := Node(Tree{[node]})
	eprintln('BEGIN direct')
	for _ in 0 .. 3 {
		tree.rec(s)!
	}
	eprintln('END direct')
	eprintln('BEGIN mutual')
	for _ in 0 .. 3 {
		tree.disp(s)!
	}
	eprintln('END mutual')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_recursive_result_statement() {
	root := os.join_path(os.vtmp_dir(), 'autofree_recursive_result_statement_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_recursive_result_statement_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['direct', 'mutual'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

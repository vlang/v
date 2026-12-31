import os

// With -autofree, the caller frees the string of a function that returns a match or an if whose
// branches call a method, when each variant of the sum type has a method that returns a new
// string.
const autofree_match_arm_method_string_source = "import os

__global shared string

struct Leaf {
	name string
}

struct Not {
	kids []Expr
}

type Expr = Leaf | Not

fn (l Leaf) text() string {
	return '<\${l.name}>'
}

fn (n Not) text() string {
	return 'NOT ' + n.kids[0].text()
}

fn (e Expr) text() string {
	return match e {
		Leaf { e.text() }
		Not { e.text() }
	}
}

fn (e Expr) short(limit int) string {
	return if e is Leaf { e.text() } else { 'x'.repeat(limit) }
}

// One of the methods gives the global, so the caller does not own the result.
fn (l Leaf) label() string {
	return shared
}

fn (n Not) label() string {
	return 'n'.repeat(n.kids.len)
}

fn (e Expr) label() string {
	return match e {
		Leaf { e.label() }
		Not { e.label() }
	}
}

fn (l Leaf) branch_label() string {
	return shared
}

fn (n Not) branch_label() string {
	return 'n'.repeat(n.kids.len)
}

fn (e Expr) branch_label() string {
	match e {
		Leaf { return e.branch_label() }
		Not { return e.branch_label() }
	}
}

fn main() {
	n := os.args.len + 5
	leaf := Leaf{'l'.repeat(n)}
	items := [Expr(leaf), Not{[Expr(leaf)]}]
	mut total := 0
	eprintln('BEGIN match')
	for i in 0 .. 4 {
		s := items[i % 2].text()
		total += s.len
	}
	eprintln('END match')
	eprintln('BEGIN if')
	for i in 0 .. 4 {
		s := items[i % 2].short(9)
		total += s.len
	}
	eprintln('END if')
	shared = 'g'.repeat(n)
	for i in 0 .. 4 {
		s := items[i % 2].label()
		b := items[i % 2].branch_label()
		assert b == s
		total += s.len
	}
	assert shared == 'g'.repeat(n) && leaf.name == 'l'.repeat(n)
	assert total > 0
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_match_arm_method_string() {
	root := os.join_path(os.vtmp_dir(), 'autofree_match_arm_method_string_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_match_arm_method_string_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-enable-globals', '-d', 'trace_free', '-d', 'trace_malloc', '-d',
			'trace_vcalloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['match', 'if'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

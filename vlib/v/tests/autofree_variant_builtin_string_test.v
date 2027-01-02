import os

// With -autofree, a method of a variant can return the result of a builtin method that always
// makes a new string. A caller that gets it through a `match` in the method of the sum type
// must free it.
const autofree_variant_builtin_string_source = "import strings

struct Replaced {
	x int
}

fn (n Replaced) text() string {
	s := n.x.str()
	return s.replace('1', '2')
}

struct Trimmed {
	x int
}

fn (n Trimmed) text() string {
	s := ' \${n.x} '
	return s.trim_space()
}

struct Joined {
	x int
}

fn (n Joined) text() string {
	s := n.x.str()
	return [s, 'b'].join('.')
}

struct Built {
	x int
}

fn (n Built) text() string {
	mut sb := strings.new_builder(8)
	sb.write_decimal(n.x)
	return sb.str()
}

struct Stored {
	x int
}

fn (n Stored) text() string {
	s := n.x.str()
	r := s.replace('1', '2')
	return r
}

struct Cut {
	x int
}

fn (n Cut) text() string {
	s := n.x.str()
	return s.all_before('3')
}

struct Chained {
	x int
}

fn (n Chained) text() string {
	s := ' \${n.x} '
	return s.trim_space().replace('1', '2').reverse()
}

type Expr = Replaced | Trimmed | Joined | Built | Stored | Cut | Chained

fn (e Expr) text() string {
	return match e {
		Replaced, Trimmed, Joined, Built, Stored, Cut, Chained { e.text() }
	}
}

// This type has its own methods, which return the text itself.
type Label = string

fn (l Label) trim_space() string {
	return string(l)
}

struct Kept {
	l Label
}

fn (k Kept) text() string {
	l := k.l
	return l.trim_space()
}

struct Plain {
	s string
}

fn (p Plain) text() string {
	return p.s.clone()
}

type Item = Kept | Plain

fn (i Item) text() string {
	return match i {
		Kept { i.text() }
		Plain { i.text() }
	}
}

fn main() {
	exprs := [Expr(Replaced{1234}), Trimmed{1234}, Joined{1234}, Built{1234}, Stored{1234}, Cut{1234}, Chained{1234}]
	mut total := 0
	eprintln('BEGIN')
	for _ in 0 .. 3 {
		for e in exprs {
			t := '[\${e.text()}]'
			total += t.len
		}
	}
	eprintln('END')
	assert total == 126
	label := 'label '.repeat(2)
	item := Item(Kept{Label(label)})
	for _ in 0 .. 3 {
		s := '[\${item.text()}]'
		assert s == '[label label ]'
	}
	more := ['x'.repeat(12), 'y'.repeat(12)]
	assert more.len == 2
	assert item.text() == 'label label '
	assert label == 'label label '
	println('ok')
}
"

fn test_autofree_frees_the_new_string_of_a_builtin_method_that_a_variant_returns() {
	root := os.join_path(os.vtmp_dir(), 'autofree_variant_builtin_string_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_variant_builtin_string_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}

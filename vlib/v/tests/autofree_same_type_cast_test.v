import os

// With -autofree, a cast to the type that a value already has shares the storage of the value. Where
// the value is copied without the cast, it must also be copied with it.
const autofree_same_type_cast_source = "struct Term {
	text string
}

struct Row {
	n int
}

type Expr = Row | Term

type Name = string

struct Default {}

type Source = Default | Term

struct Clause {
	name   string
	names  []string
	term   Term
	source Source
}

struct Box {
	term Term
}

fn keep(t Term) Term {
	return t
}

fn smart_casts(set []Clause) []Term {
	mut out := []Term{}
	for clause in set {
		if clause.source is Term {
			out << Term(clause.source)
			out << (Term(Term(clause.source)))
			t := Term(clause.source)
			out << t
			box := Box{Term(clause.source)}
			out << box.term
			out << keep(Term(clause.source))
		}
	}
	return out
}

fn smart_cast_variables(set []Source) []Term {
	mut out := []Term{}
	for source in set {
		if source is Term {
			out << Term(source)
		}
	}
	return out
}

fn sums(set []Clause) []Expr {
	mut out := []Expr{}
	for clause in set {
		if clause.source is Term {
			e := Expr(clause.source)
			out << Expr(e)
		}
	}
	return out
}

fn names(set []Clause) []string {
	mut out := []string{}
	for clause in set {
		out << string(clause.name)
		out << []string(clause.names)
		if clause.term.text != '' {
			out << Term(clause.term).text
		}
	}
	return out
}

fn aliases(set []Clause) []Name {
	mut out := []Name{}
	for clause in set {
		out << Name(clause.name)
	}
	return out
}

fn first(set []Clause) Term {
	for clause in set {
		if clause.source is Term {
			return Term(clause.source)
		}
	}
	return Term{}
}

fn local(n int) string {
	s := 'n'.repeat(n)
	t := string(s)
	return t
}

type Terms = []Term

interface Lister {
	list() Terms
}

struct Casted {
	names []string
}

// The cast of a literal is a new value.
fn (c &Casted) list() Terms {
	mut out := Terms([]Term{cap: c.names.len})
	for name in c.names {
		out << Term{name.clone()}
	}
	return out
}

struct Plain {
	names []string
}

fn (p &Plain) list() Terms {
	mut out := []Term{cap: p.names.len}
	for name in p.names {
		out << Term{name.clone()}
	}
	return out
}

struct Group {
	listers []Lister
}

fn (g Group) last() Terms {
	return g.listers[g.listers.len - 1].list()
}

fn count(g Group) int {
	list := g.last()
	return list.len
}

fn check(set []Clause, group Group) {
	sources := [set[0].source, set[1].source]
	terms := smart_casts(set)
	variables := smart_cast_variables(sources)
	exprs := sums(set)
	texts := names(set)
	short := aliases(set)
	n := local(3)
	assert count(group) == 2
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(3), 'w'.repeat(3)]
	assert more.len == 4
	assert terms.len == 5
	for term in terms {
		assert term.text == 'aaa'
	}
	assert variables.len == 1
	assert variables[0].text == 'aaa'
	assert exprs.len == 1
	e := exprs[0]
	if e is Term {
		assert e.text == 'aaa'
	}
	assert texts == ['bbb', 'ccc', 'ddd', 'eee', 'fff']
	assert short.len == 2
	assert string(short[1]) == 'eee'
	assert n == 'nnn'
}

fn main() {
	set := [
		Clause{'b'.repeat(3), ['c'.repeat(3)], Term{'d'.repeat(3)}, Source(Term{'a'.repeat(3)})},
		Clause{'e'.repeat(3), ['f'.repeat(3)], Term{}, Source(Default{})},
	]
	group := Group{[Lister(Plain{['s'.repeat(3)]}), Lister(Casted{['d'.repeat(3), 'e'.repeat(3)]})]}
	eprintln('BEGIN')
	for _ in 0 .. 3 {
		check(set, group)
	}
	eprintln('END')
	one := first(set)
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(3), 'w'.repeat(3)]
	assert more.len == 4
	assert one.text == 'aaa'
	println('ok')
}
"

fn test_autofree_copies_the_value_of_a_cast_to_the_same_type() {
	root := os.join_path(os.vtmp_dir(), 'autofree_same_type_cast_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_same_type_cast_source) or { panic(err) }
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

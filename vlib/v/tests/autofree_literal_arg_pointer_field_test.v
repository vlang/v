import os

// With -autofree, the temporary of a struct literal argument frees the fields that own new
// values, also when the literal has a pointer field, which a copy of the argument shares.
const autofree_literal_arg_pointer_field_source = "import os

@[heap]
struct Plan {
	n int
}

struct Match {
	unique bool
	name   string
	tags   []string
	plan   &Plan
}

struct Expr {
	op   string
	data Match
}

struct Pred {
	name string
	tags []string
}

struct Store {
mut:
	last Match
	all  []Match
	name string
}

fn new_expr(op string, data Match) Expr {
	return Expr{
		op:   op
		data: data
	}
}

fn name_of(data Match) string {
	name := data.name
	return name
}

fn same(data Match) Match {
	return data
}

fn (mut s Store) keep(data Match) {
	s.last = data
	s.all << data
	s.name = data.name
}

fn total(data Match) int {
	return data.name.len + data.tags[0].len
}

// The fields are read from a local, so the literal has copies of them.
fn from_local(n int, plan &Plan) int {
	p := Pred{'n'.repeat(n), ['t'.repeat(n)]}
	e := new_expr('match', Match{true, p.name, p.tags, plan})
	assert e.data.name == p.name && e.data.tags == p.tags
	return e.data.name.len + e.data.plan.n
}

fn from_new_values(n int, plan &Plan) int {
	e := new_expr('match', Match{
		name: 'n'.repeat(n)
		tags: ['t'.repeat(n), 'u'.repeat(n)]
		plan: plan
	})
	return e.data.name.len + e.data.tags[1].len
}

fn only_read(n int, plan &Plan) int {
	return total(Match{true, 'n'.repeat(n), ['t'.repeat(n)], plan})
}

fn kept(n int, plan &Plan) int {
	p := Pred{'n'.repeat(n), ['t'.repeat(n)]}
	mut s := Store{
		last: Match{
			plan: plan
		}
	}
	for _ in 0 .. 2 {
		s.keep(Match{true, p.name, p.tags, plan})
	}
	name := name_of(Match{true, p.name, p.tags, plan})
	m := same(Match{true, p.name, p.tags, plan})
	assert s.last.name == name && s.all[0].name == name && s.all[1].tags == p.tags
	assert s.name == name && m.name == name && m.tags == p.tags
	return name.len + s.all.len
}

fn main() {
	n := os.args.len + 20
	plan := &Plan{3}
	mut sum := 0
	eprintln('BEGIN results')
	for _ in 0 .. 3 {
		sum += from_local(n, plan) + from_new_values(n, plan) + only_read(n, plan)
	}
	eprintln('END results')
	for _ in 0 .. 3 {
		sum += kept(n, plan)
	}
	assert sum > 0
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_literal_arg_pointer_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_literal_arg_pointer_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_literal_arg_pointer_field_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['results'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

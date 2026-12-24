import os

// With -autofree, a sum type value owns the parts of a literal that its constructor wraps, as in
// `Data(Match{ name: p.name })`. A part that is read from other storage must be a copy.
const autofree_sum_cast_literal_parts_source = "import os

struct Match {
	name string
}

struct NoData {}

type Data = Match | NoData | []string | map[string]string

struct Expr {
	op   string
	data Data
}

struct Predicate {
	name  string
	names []string
}

struct Holder {
mut:
	data Data
	all  []Data
}

fn new_expr(op string, data Data) Expr {
	return Expr{
		op:   op
		data: data
	}
}

fn size(data Data) int {
	return match data {
		Match { data.name.len }
		NoData { 0 }
		[]string { data[0].len }
		map[string]string { data['k'].len }
	}
}

fn (p Predicate) compile() Expr {
	data := Data(Match{
		name: p.name
	})
	return new_expr('M', data)
}

fn (p Predicate) literal() Expr {
	return Expr{
		op:   'L'
		data: Data(Match{
			name: p.names[0]
		})
	}
}

fn locals(p Predicate) int {
	mut total := 0
	mut data := Data(NoData{})
	data = Data(Match{p.name})
	total += size(data)
	other := if p.names.len > 0 { Data(Match{p.name}) } else { Data(NoData{}) }
	total += size(other)
	list := Data([p.name])
	total += size(list)
	table := Data({
		'k': p.name
	})
	total += size(table)
	return total
}

fn containers(p Predicate) int {
	mut holder := Holder{
		data: Data(NoData{})
	}
	holder.data = Data(Match{p.name})
	holder.all << Data(Match{p.name})
	all := [Data(Match{p.name}), Data([p.names[0]])]
	return size(holder.data) + size(holder.all[0]) + size(all[0]) + size(all[1])
}

fn owned_parts(p Predicate) int {
	// The sum takes over the string of the local.
	name := p.name + 'x'
	data := Data(Match{
		name: name
	})
	mut total := size(data)
	for item in p.names {
		each := Data(Match{
			name: item
		})
		total += size(each)
	}
	return total
}

fn main() {
	// Not a constant, because V folds a constant repeat() into a literal.
	n := os.args.len + 1
	mut total := 0
	eprintln('BEGIN results')
	for _ in 0 .. 3 {
		p := Predicate{'n'.repeat(n), ['m'.repeat(n + 1)]}
		compiled := p.compile()
		literal := p.literal()
		total += size(compiled.data) + size(literal.data)
		assert p.name == 'nn' && p.names[0] == 'mmm'
	}
	eprintln('END results')
	eprintln('BEGIN values')
	for _ in 0 .. 3 {
		p := Predicate{'n'.repeat(n), ['m'.repeat(n + 1)]}
		total += locals(p) + containers(p) + owned_parts(p)
		assert p.name == 'nn' && p.names[0] == 'mmm'
	}
	eprintln('END values')
	assert total == 84
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_sum_cast_literal_parts() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_cast_literal_parts_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_cast_literal_parts_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['results', 'values'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

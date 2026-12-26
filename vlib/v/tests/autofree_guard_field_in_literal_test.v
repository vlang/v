import os

// With -autofree, a struct literal that takes a field of an `if` guard variable gets a copy, because
// the source of the guard keeps the field and frees it.
const autofree_guard_field_in_literal_source = "import os

struct Query {
	names []string
}

struct Holder {
	query Query
}

struct Named {
	name string
	list []string
}

struct Maybe {
	query ?Query
}

struct Keep {
	inner ?Holder
}

fn literal(holder ?Holder) int {
	if h := holder {
		other := Holder{
			query: h.query
		}
		return other.query.names.len
	}
	return 0
}

fn option_field(holder ?Holder) int {
	if h := holder {
		other := Maybe{
			query: h.query
		}
		if q := other.query {
			return q.names.len
		}
	}
	return 0
}

fn string_and_list(named ?Named) int {
	if n := named {
		other := Named{
			name: n.name
			list: n.list
		}
		return other.name.len + other.list.len
	}
	return 0
}

fn field_source(keep Keep) int {
	if h := keep.inner {
		other := Holder{
			query: h.query
		}
		return other.query.names.len
	}
	return 0
}

fn make(n int) ?Holder {
	if n == 0 {
		return none
	}
	return Holder{Query{['m'.repeat(n)]}}
}

fn call_source(n int) int {
	if h := make(n) {
		other := Holder{
			query: h.query
		}
		return other.query.names.len
	}
	return 0
}

fn main() {
	n := os.args.len + 20
	holder := ?Holder(Holder{Query{['a'.repeat(n)]}})
	named := ?Named(Named{'n'.repeat(n), ['l'.repeat(n)]})
	keep := Keep{Holder{Query{['k'.repeat(n)]}}}
	mut total := 0
	eprintln('BEGIN literal')
	for _ in 0 .. 3 {
		total += literal(holder)
	}
	eprintln('END literal')
	eprintln('BEGIN option')
	for _ in 0 .. 3 {
		total += option_field(holder)
	}
	eprintln('END option')
	eprintln('BEGIN strings')
	for _ in 0 .. 3 {
		total += string_and_list(named)
	}
	eprintln('END strings')
	eprintln('BEGIN field')
	for _ in 0 .. 3 {
		total += field_source(keep)
	}
	eprintln('END field')
	eprintln('BEGIN call')
	for _ in 0 .. 3 {
		total += call_source(n)
	}
	eprintln('END call')
	assert total == 3 * (4 + n + 1), '\${total}'
	if h := holder {
		assert h.query.names == ['a'.repeat(n)]
	}
	if x := named {
		assert x.name == 'n'.repeat(n) && x.list == ['l'.repeat(n)]
	}
	if h := keep.inner {
		assert h.query.names == ['k'.repeat(n)]
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_guard_field_in_literal() {
	root := os.join_path(os.vtmp_dir(), 'autofree_guard_field_in_literal_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_guard_field_in_literal_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['literal', 'option', 'strings', 'field', 'call'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

import os

// A method that returns the result of an interface method with the same name returns what the other implementations return.
const autofree_interface_delegate_source = "interface Op {
	columns() []string
}

struct Table {
	names []string
}

fn (t Table) columns() []string {
	mut out := []string{cap: t.names.len}
	for name in t.names {
		out << name.clone()
	}
	return out
}

struct Plan {
	operations []Op
}

fn (p Plan) columns() []string {
	return p.operations[0].columns()
}

struct Filter {
	source Plan
}

fn (f Filter) columns() []string {
	return f.source.columns()
}

// The names of this one belong to the struct, so its result is a copy.
struct Fixed {
	names []string
}

fn (f Fixed) columns() []string {
	return f.names
}

fn plan_columns(p &Plan) {
	columns := p.columns()
	assert columns.len == 2 && columns[1] == 'bbb'
}

fn filter_columns(f &Filter) {
	columns := f.columns()
	assert columns.len == 2 && columns[1] == 'bbb'
}

fn op_columns(p &Plan) {
	columns := p.operations[0].columns()
	assert columns.len == 2 && columns[1] == 'bbb'
}

fn fixed_columns(p &Plan) {
	columns := p.columns()
	assert columns.len == 2 && columns[1] == 'bbb'
}

fn main() {
	names := ['a'.repeat(3), 'b'.repeat(3)]
	plan := Plan{[Op(Table{names.clone()})]}
	filter := Filter{Plan{[Op(Table{names.clone()})]}}
	fixed := Plan{[Op(Fixed{names.clone()})]}
	for _ in 0 .. 3 {
		eprintln('BEGIN plan')
		plan_columns(&plan)
		eprintln('END plan')
		eprintln('BEGIN filter')
		filter_columns(&filter)
		eprintln('END filter')
		eprintln('BEGIN op')
		op_columns(&plan)
		eprintln('END op')
		eprintln('BEGIN fixed')
		fixed_columns(&fixed)
		eprintln('END fixed')
	}
	assert fixed.operations[0].columns() == names
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_interface_delegate() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interface_delegate_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interface_delegate_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['plan', 'filter', 'op', 'fixed'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

import os

// The result of a method called through an interface is owned by the caller
// when the method of every implementation returns an owned value, so the
// caller frees it. One implementation returns an empty array literal, and the
// implementations are declared after their callers.
const autofree_interface_method_result_source = "struct Column {
	name string
}

interface Op {
	columns() []Column
}

struct Holder {
	op Op
}

fn iface_len(ops []Op) int {
	c := ops[0].columns()
	return c.len
}

fn chain_len(h Holder) int {
	c := h.op.columns()
	return c.len
}

fn main() {
	ops := [Op(ExprOp{[Column{'a'.repeat(3)}]}), Op(EmptyOp{})]
	h := Holder{Op(ExprOp{[Column{'b'.repeat(3)}]})}
	eprintln('BEGIN iface')
	assert iface_len(ops) == 1
	eprintln('END iface')
	eprintln('BEGIN chain')
	assert chain_len(h) == 1
	eprintln('END chain')
	assert (ops[0] as ExprOp).cols[0].name == 'aaa'
	assert (h.op as ExprOp).cols[0].name == 'bbb'
}

// The implementations come after their callers.
struct ExprOp {
	cols []Column
}

fn (o ExprOp) columns() []Column {
	return o.cols
}

struct EmptyOp {}

fn (o EmptyOp) columns() []Column {
	return []Column{}
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn run_traced(name string, src string) []string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, src) or { panic(err) }
	mut outputs := []string{}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_frees_interface_method_result() {
	for output in run_traced('autofree_interface_method_result', autofree_interface_method_result_source) {
		for name in ['iface', 'chain'] {
			r := region(output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, output
			assert r.count('free ptr:') == allocs, '${name}: ${output}'
		}
	}
}

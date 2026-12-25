import os

// With -autofree, a function that returned a literal with a field or an element
// of its by-value parameter (`T{typ: p.typ}`) was recorded as returning storage
// of the parameter, although autofree copies it. So `xs.map(f(it))` copied each
// result again and leaked the original.
const autofree_returned_param_field_copy_source = "struct Typ {
	name string
}

struct Expr {
	op    string
	typ   Typ
	parts []string
}

struct Pair {
	value Expr
	ref   Expr
}

// with_field stores a field of the parameter in a nested literal.
fn with_field(value Expr) Pair {
	return Pair{
		value: value
		ref:   Expr{
			op:  'ref'
			typ: value.typ
		}
	}
}

// with_element stores an element of the parameter in a nested literal.
fn with_element(value Expr) Pair {
	return Pair{
		value: value
		ref:   Expr{
			op: value.parts[0]
		}
	}
}

fn make(i int) []Expr {
	return [Expr{'a'.repeat(i + 1), Typ{'t'.repeat(i + 1)}, ['p'.repeat(i + 1)]},
		Expr{'b'.repeat(i + 1), Typ{'u'.repeat(i + 1)}, ['q'.repeat(i + 1)]}]
}

fn total(pairs []Pair) int {
	mut n := 0
	for p in pairs {
		n += p.value.op.len + p.ref.op.len + p.ref.typ.name.len
	}
	return n
}

fn main() {
	mut n := 0
	eprintln('BEGIN field')
	for i in 0 .. 3 {
		exprs := make(i)
		pairs := exprs.map(with_field(it))
		n += total(pairs)
	}
	eprintln('END field')
	eprintln('BEGIN element')
	for i in 0 .. 3 {
		exprs := make(i)
		pairs := exprs.map(with_element(it))
		n += total(pairs)
	}
	eprintln('END element')
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_param_field_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_param_field_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_param_field_copy_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['field', 'element'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

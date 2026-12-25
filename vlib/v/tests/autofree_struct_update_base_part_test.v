import os

// With -autofree, a struct update that also stores a part of its base in a field that it
// sets has its own copy of that part, so each string has one owner. An update of a reference
// or of a field copies its base, because another value still owns it. This includes an update
// of a field of the base inside a returned update (`T{...c, id: Id{...c.id}}`).
const autofree_struct_update_base_part_source = "module main

struct Id {
	a string
	b string
}

struct Col {
	name Id
	kind string
}

fn mk(n int) Col {
	return Col{Id{'a\${n}', 'b\${n}'}, 'k\${n}'}
}

fn other(cols []Col) []Col {
	mut out := []Col{}
	for c in cols {
		out << Col{
			...c
			name: Id{
				a: c.kind
				b: c.name.b
			}
		}
	}
	return out
}

fn swapped(n int) Col {
	c := mk(n)
	return Col{
		...c
		name: Id{
			a: c.name.b
			b: c.name.a
		}
	}
}

fn returned(n int) Col {
	c := mk(n)
	return Col{
		...c
		name: Id{
			a: c.kind
			b: 'lit'
		}
	}
}

fn local(n int) int {
	c := mk(n)
	d := Col{
		...c
		name: Id{
			a: 'x\${n}'
			b: c.name.b
		}
	}
	assert d.name.a == 'x3' && d.name.b == 'b3' && d.kind == 'k3'
	return d.kind.len
}

struct Box {
	col Col
}

fn from_reference(c &Col) Col {
	return Col{
		...c
	}
}

fn (mut c Col) with_kind(kind string) Col {
	return Col{
		...c
		kind: kind.repeat(2)
	}
}

fn from_field(b &Box) Col {
	return Col{
		...b.col
		kind: 'lit'
	}
}

fn local_reference(c &Col) int {
	d := Col{
		...c
		kind: 'lit'
	}
	return d.name.a.len
}

fn (mut c Col) set_kind(n int) {
	c = Col{
		...c
		kind: n.str()
	}
}

fn nested(n int) Col {
	c := mk(n)
	return Col{
		...c
		name: Id{
			...c.name
			a: 'lit'
		}
	}
}

fn nested_part(n int) Col {
	c := mk(n)
	return Col{
		...c
		name: Id{
			...c.name
			a: c.kind
		}
	}
}

fn nested_option(n int) ?Col {
	c := mk(n)
	return Col{
		...c
		name: Id{
			...c.name
			a: 'lit'
		}
	}
}

fn nested_array(n int) []Col {
	c := mk(n)
	return [Col{
		...c
		name: Id{
			...c.name
			a: 'lit'
		}
	}]
}

fn nested_field(n int) Box {
	c := mk(n)
	return Box{
		col: Col{
			...c
			name: Id{
				...c.name
				a: 'lit'
			}
		}
	}
}

fn nested_field_update(n int) Box {
	b := Box{mk(n)}
	return Box{
		...b
		col: Col{
			...b.col
			name: Id{
				...b.col.name
				a: 'lit'
			}
		}
	}
}

fn nested_multi(n int) (Col, int) {
	c := mk(n)
	return Col{
		...c
		name: Id{
			...c.name
			a: 'lit'
		}
	}, n
}

fn check_nested(c Col, a string) {
	churn := ['q'.repeat(2), 'r'.repeat(2), 's'.repeat(2)]
	assert c.name.a == a && c.name.b == 'b3' && c.kind == 'k3' && churn.len == 3
}

fn run(n int) ! {
	eprintln('BEGIN swapped')
	for _ in 0 .. 2 {
		r := swapped(n)
		churn := 'q'.repeat(2)
		assert r.name.a == 'b3' && r.name.b == 'a3' && churn == 'qq'
	}
	eprintln('END swapped')
	eprintln('BEGIN returned')
	for _ in 0 .. 2 {
		r := returned(n)
		churn := 'q'.repeat(2)
		assert r.name.a == 'k3' && r.kind == 'k3' && churn == 'qq'
	}
	eprintln('END returned')
	eprintln('BEGIN local')
	for _ in 0 .. 2 {
		size := local(n)
		assert size == 2
	}
	eprintln('END local')
	eprintln('BEGIN reference')
	for _ in 0 .. 2 {
		mut c := mk(n)
		x := from_reference(&c)
		y := c.with_kind('w')
		size := local_reference(&c)
		c.set_kind(7)
		assert x.name.a == 'a3' && y.name.b == 'b3' && y.kind == 'ww' && size == 2
		assert c.name.a == 'a3' && c.kind == '7'
	}
	eprintln('END reference')
	eprintln('BEGIN field')
	for _ in 0 .. 2 {
		b := Box{mk(n)}
		x := from_field(&b)
		assert x.name.a == 'a3' && x.kind == 'lit' && b.col.name.a == 'a3' && b.col.kind == 'k3'
	}
	eprintln('END field')
	eprintln('BEGIN nested')
	for _ in 0 .. 2 {
		r := nested(n)
		check_nested(r, 'lit')
	}
	eprintln('END nested')
	eprintln('BEGIN nested_part')
	for _ in 0 .. 2 {
		r := nested_part(n)
		check_nested(r, 'k3')
	}
	eprintln('END nested_part')
	eprintln('BEGIN nested_option')
	for _ in 0 .. 2 {
		r := nested_option(n) or { return error('none') }
		check_nested(r, 'lit')
	}
	eprintln('END nested_option')
	eprintln('BEGIN nested_array')
	for _ in 0 .. 2 {
		r := nested_array(n)
		check_nested(r[0], 'lit')
	}
	eprintln('END nested_array')
	eprintln('BEGIN nested_field')
	for _ in 0 .. 2 {
		r := nested_field(n)
		check_nested(r.col, 'lit')
	}
	eprintln('END nested_field')
	eprintln('BEGIN nested_field_update')
	for _ in 0 .. 2 {
		r := nested_field_update(n)
		check_nested(r.col, 'lit')
	}
	eprintln('END nested_field_update')
	eprintln('BEGIN nested_multi')
	for _ in 0 .. 2 {
		r, k := nested_multi(n)
		check_nested(r, 'lit')
		assert k == 3
	}
	eprintln('END nested_multi')
	for _ in 0 .. 3 {
		cols := [mk(n)]
		r := other(cols)
		churn := ['q'.repeat(2), 'r'.repeat(2)]
		assert r[0].name.a == 'k3' && r[0].name.b == 'b3' && r[0].kind == 'k3'
		assert cols[0].name.a == 'a3' && cols[0].kind == 'k3' && churn.len == 2
	}
}

fn main() {
	run(3)!
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_struct_update_base_part() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_update_base_part_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_update_base_part_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['swapped', 'returned', 'local', 'reference', 'field', 'nested', 'nested_part',
			'nested_option', 'nested_array', 'nested_field', 'nested_field_update', 'nested_multi'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			frees := r.count('free ptr:')
			if name == 'nested_array' {
				// The caller does not free an array literal of struct updates yet.
				assert frees <= allocs, '${jobs} ${name}: ${out.output}'
			} else {
				assert frees == allocs, '${jobs} ${name}: ${out.output}'
			}
		}
	}
}

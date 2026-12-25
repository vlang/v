import os

// With -autofree, a field of a by-value parameter that goes in a struct literal is
// copied, and so is the base of a struct update (`Id{...p.id}`), also when a caller passes an owned value for that field. The caller still
// owns the parameter and frees it.
const autofree_nested_literal_param_field_source = "module main

struct Id {
	a string
}

struct Col {
	name Id
}

fn one(t Id) []Col {
	mut out := []Col{}
	out << Col{Id{
		a: t.a
	}}
	return out
}

fn many(t Id) []Col {
	mut out := []Col{}
	for _ in 0 .. 3 {
		out << Col{Id{
			a: t.a
		}}
	}
	return out
}

struct Src {
	first Id
	ids   []Id
}

fn (s Src) update_of_field() []Id {
	mut out := []Id{}
	out << Id{
		...s.first
	}
	return out
}

fn (s Src) update_of_element() []Id {
	mut out := []Id{}
	for c in s.ids {
		out << Id{
			...c
		}
	}
	return out
}

fn from_update(l string) int {
	s := Src{Id{l.clone()}, [Id{l.clone()}]}
	c := s.update_of_field()
	d := s.update_of_element()
	assert c[0].a == 'xxx' && d[0].a == 'xxx' && s.first.a == 'xxx' && s.ids[0].a == 'xxx'
	return c.len + d.len
}

fn from_temporary(l string) int {
	c := one(Id{l.clone()})
	d := many(Id{l.clone()})
	assert c[0].name.a == 'xxx' && d[2].name.a == 'xxx'
	return c.len + d.len
}

fn from_local(l string) int {
	id := Id{l.clone()}
	c := one(id)
	d := many(id)
	assert c[0].name.a == 'xxx' && d[2].name.a == 'xxx' && id.a == 'xxx'
	return c.len + d.len
}

fn main() {
	x := 'x'.repeat(3)
	eprintln('BEGIN temporary')
	for _ in 0 .. 3 {
		assert from_temporary(x) == 4
	}
	eprintln('END temporary')
	eprintln('BEGIN local')
	for _ in 0 .. 3 {
		assert from_local(x) == 4
	}
	eprintln('END local')
	eprintln('BEGIN update')
	for _ in 0 .. 3 {
		assert from_update(x) == 2
	}
	eprintln('END update')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_copies_param_field_in_nested_literal() {
	root := os.join_path(os.vtmp_dir(), 'autofree_nested_literal_param_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_nested_literal_param_field_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['temporary', 'local', 'update'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

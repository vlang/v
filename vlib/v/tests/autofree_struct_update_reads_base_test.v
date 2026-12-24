import os

// With -autofree, a struct update whose replacements clone the base's own fields
// (`Obj{...object, key: object.key.clone(), value: object.value.clone()}`) frees the
// base's replaced fields, also in a loop. The inherited fields move to the result.
const autofree_struct_update_reads_base_source = "module main

struct Obj {
	name  string
	key   string
	value []u8
	tags  []string
}

struct Iter {
mut:
	i int
	n int
}

fn (mut it Iter) next() ?Obj {
	if it.i >= it.n {
		return none
	}
	it.i++
	return Obj{
		name:  'n\${it.i}'
		key:   'k\${it.i}'
		value: [u8(1), 2]
	}
}

fn get(i int) Obj {
	return Obj{
		name:  'n\${i}'
		key:   'k\${i}'
		value: [u8(3)]
	}
}

fn local(i int) int {
	object := get(i)
	c := Obj{
		...object
		key:   object.key.clone()
		value: object.value.clone()
	}
	return c.name.len + c.key.len + c.value.len
}

fn appended(n int) int {
	mut iter := Iter{0, n}
	mut objects := []Obj{}
	for {
		object := iter.next() or { break }
		objects << Obj{
			...object
			key:   object.key.clone()
			value: object.value.clone()
		}
	}
	mut total := 0
	for o in objects {
		assert o.name.starts_with('n')
		total += o.name.len + o.key.len + o.value.len
	}
	return total
}

fn tagged(i int) int {
	object := Obj{
		name: 'n\${i}'
		tags: ['t\${i}', 'u\${i}']
	}
	c := Obj{
		...object
		tags: object.tags.clone()
	}
	return c.tags[0].len + c.tags[1].len
}

fn main() {
	mut total := 0
	eprintln('BEGIN local')
	for i in 0 .. 3 {
		total += local(i)
	}
	eprintln('END local')
	eprintln('BEGIN loop')
	for _ in 0 .. 3 {
		total += appended(2)
	}
	eprintln('END loop')
	for i in 0 .. 3 {
		total += tagged(i)
	}
	assert total == 63
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_struct_update_reads_base() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_update_reads_base_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_update_reads_base_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['local', 'loop'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

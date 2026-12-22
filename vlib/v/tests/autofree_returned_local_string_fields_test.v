import os

// With -autofree, a function that returns string fields of a local struct, such as
// `return name.schema, name.entity`, gives its caller new strings, which the caller frees.
// The function frees the fields that it does not return. A field that it returns twice, such as
// `return one.s, one.s`, is a separate string in each slot.
const autofree_returned_local_string_fields_source = "module main

struct Ident {
	catalog string
	schema  string
	entity  string
}

struct Two {
	schema string
	entity string
}

struct One {
	s string
}

fn new_ident(n int) Ident {
	return Ident{'c'.repeat(n), 's'.repeat(n), 'e'.repeat(n)}
}

fn new_two(n int) Two {
	return Two{'s'.repeat(n), 'e'.repeat(n)}
}

fn new_one(n int) One {
	return One{'o'.repeat(n)}
}

fn same_twice(n int) (string, string) {
	one := new_one(n)
	return one.s, one.s
}

fn same_and_other(n int) (string, string, string) {
	two := new_two(n)
	return two.schema, two.schema, two.entity
}

fn same_option(n int) (string, ?string) {
	one := new_one(n)
	return one.s, one.s
}

struct Mix {
	s  string
	xs []string
}

fn new_mix(n int) Mix {
	return Mix{'m'.repeat(n), ['x'.repeat(n)]}
}

fn same_after_array(n int) ([]string, string, string) {
	mix := new_mix(n)
	return mix.xs, mix.s, mix.s
}

fn take_same_after_array() {
	xs, a, b := same_after_array(4)
	assert xs[0] == 'xxxx' && a == 'mmmm' && b == 'mmmm'
}

type Coll = int

fn (c Coll) name() Ident {
	return new_ident(int(c))
}

struct Typ {
	n    int
	coll Coll
}

fn (t Typ) names() (string, string) {
	name := new_ident(t.n)
	return name.schema, name.entity
}

fn (t Typ) coll_names() (string, string) {
	name := t.coll.name()
	return name.schema, name.entity
}

fn (t Typ) schema() string {
	name := new_ident(t.n)
	return name.schema
}

fn main() {
	t := Typ{3, 3}
	eprintln('BEGIN fields')
	mut total := 0
	for _ in 0 .. 3 {
		schema, entity := t.names()
		total += schema.len + entity.len
	}
	eprintln('END fields')
	eprintln('BEGIN alias')
	for _ in 0 .. 3 {
		schema, entity := t.coll_names()
		total += schema.len + entity.len
	}
	eprintln('END alias')
	eprintln('BEGIN one')
	for _ in 0 .. 3 {
		schema := t.schema()
		total += schema.len
	}
	eprintln('END one')
	assert total == 45
	eprintln('BEGIN twice')
	for _ in 0 .. 3 {
		a, b := same_twice(4)
		assert a == 'oooo' && b == 'oooo'
	}
	eprintln('END twice')
	eprintln('BEGIN twice_other')
	for _ in 0 .. 3 {
		a, b, c := same_and_other(4)
		assert a == 'ssss' && b == 'ssss' && c == 'eeee'
	}
	eprintln('END twice_other')
	eprintln('BEGIN twice_option')
	for _ in 0 .. 3 {
		a, b := same_option(4)
		assert a == 'oooo' && b? == 'oooo'
	}
	eprintln('END twice_option')
	eprintln('BEGIN twice_after_array')
	take_same_after_array()
	eprintln('END twice_after_array')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_local_string_fields() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_local_string_fields_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_local_string_fields_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['fields', 'alias', 'one', 'twice', 'twice_other', 'twice_option'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
		// The array moves the whole local, so its string is shared by both slots. Nothing
		// here allocates after the first free, so a repeated address is a double free.
		mut freed := map[string]bool{}
		for line in region(out.output, 'twice_after_array').split_into_lines() {
			if line.starts_with('free ptr:') {
				assert line !in freed, '${jobs}: ${out.output}'
				freed[line] = true
			}
		}
	}
}

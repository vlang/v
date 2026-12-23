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

struct Pair {
	t string
	u string
}

fn new_pair(n int) Pair {
	return Pair{'t'.repeat(n), 'u'.repeat(n)}
}

struct WithOne {
	t   string
	one One
}

fn new_with_one(n int) WithOne {
	return WithOne{'t'.repeat(n), new_one(n)}
}

struct WithTwo {
	t   string
	two Two
}

fn new_with_two(n int) WithTwo {
	return WithTwo{'t'.repeat(n), new_two(n)}
}

struct WithArray {
	t  string
	xs []string
}

fn new_with_array(n int) WithArray {
	return WithArray{'t'.repeat(n), ['x'.repeat(n)]}
}

struct WithMap {
	t string
	m map[string]string
}

fn new_with_map(n int) WithMap {
	return WithMap{'t'.repeat(n), {
		'k': 'v'.repeat(n)
	}}
}

struct WithOption {
	t string
	o ?string
}

fn new_with_option(n int) WithOption {
	return WithOption{'t'.repeat(n), 'p'.repeat(n)}
}

fn nested_field(n int) (string, string) {
	x := new_with_one(n)
	eprintln('RETURN')
	return x.t, x.one.s
}

fn nested_fields(n int) (string, string, string) {
	x := new_with_two(n)
	eprintln('RETURN')
	return x.t, x.two.schema, x.two.entity
}

fn struct_update(n int) (string, Two) {
	x := new_with_two(n)
	eprintln('RETURN')
	return x.t, Two{
		...x.two
		schema: 'n'
	}
}

fn conditional(n int) (string, string) {
	x := new_pair(n)
	eprintln('RETURN')
	return x.t, if n > 1 { x.u } else { 'm' }
}

fn struct_literal(n int) (string, One) {
	x := new_pair(n)
	eprintln('RETURN')
	return x.t, One{x.u}
}

fn array_literal(n int) (string, []string) {
	x := new_pair(n)
	eprintln('RETURN')
	return x.t, [x.u]
}

fn array_element(n int) (string, string) {
	x := new_with_array(n)
	eprintln('RETURN')
	return x.t, x.xs[0]
}

fn map_element(n int) (string, string) {
	x := new_with_map(n)
	eprintln('RETURN')
	return x.t, x.m['k']
}

fn option_field(n int) (string, string) {
	x := new_with_option(n)
	eprintln('RETURN')
	return x.t, x.o or { 'no' }
}

// Reports the strings that a call returned, and checks their text after more allocations.
fn use(a string, b string, text string) {
	eprintln('USED 0x\${voidptr(a.str)}')
	eprintln('USED 0x\${voidptr(b.str)}')
	for i in 0 .. 8 {
		filler := 'q'.repeat(3 + i % 3)
		assert filler.len > 0
	}
	assert a == 'tttt' && b == text
}

fn take_shared() {
	a1, b1 := nested_field(4)
	use(a1, b1, 'oooo')
	a2, b2, c2 := nested_fields(4)
	use(a2, b2, 'ssss')
	use(a2, c2, 'eeee')
	a3, b3 := struct_update(4)
	use(a3, b3.entity, 'eeee')
	assert b3.schema == 'n'
	a4, b4 := conditional(4)
	use(a4, b4, 'uuuu')
	a5, b5 := struct_literal(4)
	use(a5, b5.s, 'uuuu')
	a6, b6 := array_literal(4)
	use(a6, b6[0], 'uuuu')
	a7, b7 := array_element(4)
	use(a7, b7, 'xxxx')
	a8, b8 := map_element(4)
	use(a8, b8, 'vvvv')
	a9, b9 := option_field(4)
	use(a9, b9, 'pppp')
	a10, b10 := concat(4)
	use(a10, b10, 'ttttuuuu')
}

fn length_and_clone(n int) (string, int, string) {
	two := new_two(n)
	return two.schema, two.entity.len, two.entity.clone()
}

// Both returns make the caller free the slots, so the slots of the first one must not share
// a string.
fn same_and_nested(n int, last bool) (string, string, string) {
	x := new_with_one(n)
	if last {
		return x.t, x.t, x.one.s
	}
	return x.t, x.t, 'l'.repeat(n)
}

fn same_and_conditional(n int, last bool) (string, string) {
	x := new_pair(n)
	if last {
		return x.t, if n > 3 { x.t } else { 'm' }
	}
	return x.t, x.t
}

fn take_same_in_two_returns() {
	a, b, c := same_and_nested(4, true)
	assert a == 'tttt' && b == 'tttt' && c == 'oooo'
	assert voidptr(a.str) != voidptr(b.str)
	d, e := same_and_conditional(4, true)
	assert d == 'tttt' && e == 'tttt'
	assert voidptr(d.str) != voidptr(e.str)
}

struct Outer {
	two Two
	s   string
}

struct Generic[T] {
	t T
	s string
}

fn new_generic[T](t T, n int) Generic[T] {
	return Generic[T]{t, 'g'.repeat(n)}
}

// The fields that a struct update does not set still belong to the updated struct.
fn update_all(o Outer) (string, string) {
	x := Two{
		...o.two
	}
	return x.schema, x.entity
}

fn update_two(o Outer, n int) (string, string) {
	x := Two{
		...o.two
		schema: 'n'.repeat(n)
	}
	return x.schema, x.entity
}

fn update_one(o Outer, n int) string {
	x := Two{
		...o.two
		schema: 'n'.repeat(n)
	}
	return x.entity
}

fn update_and_new(o Outer, n int) (string, string) {
	x := Two{
		...o.two
		schema: 'n'.repeat(n)
	}
	return x.schema, 'z'.repeat(n)
}

fn update_of_local(n int) (string, string) {
	y := new_two(n)
	x := Two{
		...y
		schema: 'n'.repeat(n)
	}
	return x.entity, y.entity
}

fn generic_call(o Outer, n int) string {
	x := new_generic[Two](o.two, n)
	return x.s
}

fn generic_literal(o Outer, n int) string {
	x := Generic[Two]{o.two, 'g'.repeat(n)}
	return x.s
}

fn two_values(o Outer, n int) (string, string) {
	x, y := new_two(n), o.two
	return x.schema, y.entity
}

fn alias_twice(n int, last bool) (string, string) {
	x := new_two(n)
	y := x.schema
	if last {
		return x.schema, x.entity
	}
	return y, y
}

fn repeated_twice(p string, last bool) (string, string) {
	y := p.repeat(2)
	if last {
		return p.repeat(2), p.repeat(3)
	}
	return y, y
}

fn alias_of_alias(n int, last bool) (string, string) {
	x := new_two(n)
	y := x.schema
	z := y
	if last {
		return x.schema, x.entity
	}
	return y, z
}

// Uses strings that a function returned, and frees them before the next check of their source.
fn use_two(a string, b string, text string) {
	assert voidptr(a.str) != voidptr(b.str)
	assert '\${a},\${b}' == text
}

fn take_updates(o Outer) {
	a1, b1 := update_all(o)
	use_two(a1, b1, 'ssss,eeee')
	a2, b2 := update_two(o, 4)
	use_two(a2, b2, 'nnnn,eeee')
	a3 := update_one(o, 4)
	assert a3 == 'eeee'
	a4, b4 := update_and_new(o, 4)
	use_two(a4, b4, 'nnnn,zzzz')
	a5, b5 := update_of_local(4)
	assert a5 == 'eeee' && b5 == 'eeee'
	a6 := generic_call(o, 4)
	assert a6 == 'gggg'
	a7 := generic_literal(o, 4)
	assert a7 == 'gggg'
	a8, b8 := two_values(o, 4)
	use_two(a8, b8, 'ssss,eeee')
}

fn take_aliases() {
	a1, b1 := alias_twice(4, false)
	use_two(a1, b1, 'ssss,ssss')
	a2, b2 := repeated_twice('pp', false)
	use_two(a2, b2, 'pppp,pppp')
	a3, b3 := alias_of_alias(4, false)
	use_two(a3, b3, 'ssss,ssss')
}

fn concat(n int) (string, string) {
	x := new_pair(n)
	eprintln('RETURN')
	return x.t, x.t + x.u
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
	eprintln('BEGIN length_and_clone')
	for _ in 0 .. 3 {
		a, b, c := length_and_clone(4)
		assert a == 'ssss' && b == 4 && c == 'eeee'
	}
	eprintln('END length_and_clone')
	take_same_in_two_returns()
	a, b, c := same_and_nested(4, false)
	assert a == 'tttt' && b == 'tttt' && c == 'llll'
	d, e := same_and_conditional(4, false)
	assert d == 'tttt' && e == 'tttt'
	eprintln('BEGIN updates')
	outer := Outer{new_two(4), 'o'.repeat(4)}
	for _ in 0 .. 3 {
		take_updates(outer)
		eprintln('KEEP 0x\${voidptr(outer.two.schema.str)}')
		eprintln('KEEP 0x\${voidptr(outer.two.entity.str)}')
		assert outer.two.schema == 'ssss' && outer.two.entity == 'eeee'
	}
	eprintln('END updates')
	take_aliases()
	eprintln('BEGIN shared')
	take_shared()
	eprintln('END shared')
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
		for name in ['fields', 'alias', 'one', 'twice', 'twice_other', 'twice_option',
			'length_and_clone'] {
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
		// `outer` keeps the strings that the updates of its field read.
		updates := region(out.output, 'updates').split_into_lines()
		kept := updates.filter(it.starts_with('KEEP ')).map(it.all_after_last(' '))
		assert kept.len == 6, out.output
		for line in updates {
			if line.starts_with('free ptr:') {
				assert line.all_after_last(' ') !in kept, '${jobs}: ${line}: ${out.output}'
			}
		}
		// These returns give the caller memory of the local that is not a string field, so
		// the function must not free the local.
		mut freed_by_return := map[string]bool{}
		mut used := 0
		for line in region(out.output, 'shared').split_into_lines() {
			if line == 'RETURN' {
				freed_by_return.clear()
			} else if line.starts_with('free ptr:') {
				freed_by_return[line.all_after_last(' ')] = true
			} else if line.starts_with('USED ') {
				used++
				assert line.all_after_last(' ') !in freed_by_return, '${jobs}: ${line} is freed: ${out.output}'
			}
		}
		assert used == 22, out.output
	}
}

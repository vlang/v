import os

// With -autofree, a function that returns its by-value struct parameter on one path and
// another value on another path returns a copy of the parameter, so the caller owns
// every result and does not clone it again. Array, map and sum type parameters are passed
// through.
const autofree_mixed_param_return_source = "module main

struct Id {
	a string
	b string
}

struct Opts {
	no bool
}

// Both branches give a copy, but the caller cloned the result again.
fn (o Opts) name_if(name Id) Id {
	return if o.no {
		Id{
			...name
			b: ''
		}
	} else {
		name
	}
}

// The new value leaked, because the caller cloned the result.
fn (o Opts) name_branch(name Id) Id {
	if o.no {
		return Id{
			...name
			b: ''
		}
	}
	return name
}

fn if_len(o Opts, name Id) int {
	x := o.name_if(name)
	return x.a.len
}

fn branch_len(o Opts, name Id) int {
	y := o.name_branch(name)
	return y.a.len
}

// Below, the other path can hand the argument back, so its result is not known to be new. The
// caller must not free it without a copy of its own.
struct Outer {
	id Id
	n  string
}

type Cb = fn (Id) Id

interface Mapper {
	run(id Id) Id
}

struct Same {}

fn (s Same) run(id Id) Id {
	return id
}

struct Holder {
	cb Cb = same
}

fn mk(s string) Id {
	return Id{s.repeat(2), s.repeat(3)}
}

fn same(id Id) Id {
	return id
}

fn wrap(cb Cb, id Id) Id {
	return cb(id)
}

fn by_callback(cb Cb, f bool, id Id) Id {
	if f {
		return cb(id)
	}
	return id
}

fn by_field(h Holder, f bool, id Id) Id {
	if f {
		return h.cb(id)
	}
	return id
}

fn by_index(cbs []Cb, f bool, id Id) Id {
	if f {
		return cbs[0](id)
	}
	return id
}

fn by_interface(m Mapper, f bool, id Id) Id {
	if f {
		return m.run(id)
	}
	return id
}

fn by_wrapper(cb Cb, f bool, id Id) Id {
	if f {
		return wrap(cb, id)
	}
	return id
}

fn by_local(cb Cb, f bool, id Id) Id {
	if f {
		x := cb(id)
		return x
	}
	return id
}

fn by_if(cb Cb, f bool, id Id) Id {
	return if f { cb(id) } else { id }
}

// One path gives a new value, but another one can still give the argument.
fn by_three(cb Cb, n int, id Id) Id {
	if n == 0 {
		return cb(id)
	}
	if n == 1 {
		return Id{id.b, id.a}
	}
	return id
}

// An `if` whose branches are all parameters does not copy them.
fn by_params(n int, id Id, id2 Id) Id {
	if n == 0 {
		return if id.a.len > 100 { id } else { id2 }
	}
	if n == 1 {
		return Id{id.b, id.a}
	}
	return id
}

fn by_literal(cb Cb, f bool, o Outer) Outer {
	if f {
		return Outer{cb(o.id), o.n}
	}
	return o
}

// The caller does not drop every owned array, map or sum type, so a copy of the parameter
// would leak: these keep passing it through.
struct Empty {}

type Sum = Empty | Id

fn strings_or_new(a []string, s string) []string {
	if a.len == 0 {
		return [s]
	}
	return a
}

fn ids_or_new(a []Id) []Id {
	if a.len == 0 {
		return [Id{'x', 'y'}]
	}
	return a
}

fn map_or_new(m map[string]Id, id Id) map[string]Id {
	if m.len == 0 {
		return {
			'k': id
		}
	}
	return m
}

fn sum_or_new(n int, s Sum, x string) Sum {
	if n < 0 {
		return Id{x, x}
	}
	return s
}

fn strings_len(a []string) int {
	l := strings_or_new(a, 'qq')
	return l.len
}

fn ids_len(a []Id) int {
	l := ids_or_new(a)
	return l.len
}

fn map_len(m map[string]Id, id Id) int {
	l := map_or_new(m, id)
	return l.len
}

fn sum_len(n int, s Sum) int {
	l := sum_or_new(n, s, 'qq')
	return if l is Id { l.b.len } else { 0 }
}

fn main() {
	mixed := Id{'a'.repeat(2), 'b'.repeat(2)}
	mut n := 0
	eprintln('BEGIN if')
	for i in 0 .. 4 {
		n += if_len(Opts{i % 2 == 0}, mixed)
	}
	eprintln('END if')
	eprintln('BEGIN branch')
	for i in 0 .. 4 {
		n += branch_len(Opts{i % 2 == 0}, mixed)
	}
	eprintln('END branch')
	assert mixed.a == 'aa' && mixed.b == 'bb'
	assert n == 16
	id := mk('i')
	id2 := mk('j')
	o := Outer{mk('o'), 'n'.repeat(3)}
	h := Holder{}
	cbs := [Cb(same)]
	m := Mapper(Same{})
	eprintln('BEGIN callback')
	for i in 0 .. 4 {
		r := by_callback(same, i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END callback')
	eprintln('BEGIN field')
	for i in 0 .. 4 {
		r := by_field(h, i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END field')
	eprintln('BEGIN index')
	for i in 0 .. 4 {
		r := by_index(cbs, i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END index')
	eprintln('BEGIN interface')
	for i in 0 .. 4 {
		r := by_interface(m, i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END interface')
	eprintln('BEGIN wrapper')
	for i in 0 .. 4 {
		r := by_wrapper(same, i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END wrapper')
	eprintln('BEGIN local')
	for i in 0 .. 4 {
		r := by_local(same, i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END local')
	eprintln('BEGIN callback_if')
	for i in 0 .. 4 {
		r := by_if(same, i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END callback_if')
	eprintln('BEGIN three')
	for i in 0 .. 6 {
		r := by_three(same, i % 3, id)
		n += r.b.len
	}
	eprintln('END three')
	eprintln('BEGIN params')
	for i in 0 .. 6 {
		r := by_params(i % 3, id, id2)
		n += r.b.len
	}
	eprintln('END params')
	eprintln('BEGIN literal')
	for i in 0 .. 4 {
		r := by_literal(same, i % 2 == 0, o)
		n += r.id.b.len
	}
	eprintln('END literal')
	assert id.a == 'ii' && id.b == 'iii'
	assert id2.a == 'jj' && id2.b == 'jjj'
	assert o.id.a == 'oo' && o.id.b == 'ooo' && o.n == 'nnn'
	strs := ['s'.repeat(2), 't'.repeat(3)]
	ids := [mk('p'), mk('q')]
	id_map := {
		'm': mk('m')
	}
	sum := Sum(mk('u'))
	mut total := 0
	eprintln('BEGIN array')
	for _ in 0 .. 4 {
		total += strings_len(strs)
	}
	eprintln('END array')
	eprintln('BEGIN struct_array')
	for _ in 0 .. 4 {
		total += ids_len(ids)
	}
	eprintln('END struct_array')
	eprintln('BEGIN map')
	for _ in 0 .. 4 {
		total += map_len(id_map, id)
	}
	eprintln('END map')
	eprintln('BEGIN sum')
	for i in 0 .. 4 {
		total += sum_len(i, sum)
	}
	eprintln('END sum')
	assert total == 32
	assert strs == ['ss', 'ttt']
	assert ids[0].a == 'pp' && ids[1].b == 'qqq'
	assert id_map['m'].a == 'mm' && id_map['m'].b == 'mmm'
	assert sum is Id && sum.a == 'uu' && sum.b == 'uuu'
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn count_allocs_and_frees(trace string) (int, int) {
	allocs := trace.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
	return allocs, trace.count('free ptr:')
}

fn test_autofree_mixed_param_return() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mixed_param_return_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mixed_param_return_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['if', 'branch'] {
			allocs, frees := count_allocs_and_frees(region(out.output, name))
			assert allocs > 0, out.output
			assert frees == allocs, '${jobs} ${name}: ${out.output}'
		}
		for name in ['array', 'struct_array', 'map', 'sum'] {
			// Passing the parameter through must not leave a copy that nothing frees.
			allocs, frees := count_allocs_and_frees(region(out.output, name))
			assert frees == allocs, '${jobs} ${name}: ${out.output}'
		}
		for name in ['callback', 'field', 'index', 'interface', 'wrapper', 'local', 'callback_if',
			'three', 'params', 'literal'] {
			// A leak is acceptable here, but a free of the argument's storage is not.
			allocs, frees := count_allocs_and_frees(region(out.output, name))
			assert frees <= allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

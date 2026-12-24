import os

// With -autofree, a function that returns its by-value struct parameter on one path and
// another value on another path returns a copy of the parameter, so the caller owns
// every result and does not clone it again.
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

fn main() {
	id := Id{'a'.repeat(2), 'b'.repeat(2)}
	mut n := 0
	eprintln('BEGIN if')
	for i in 0 .. 4 {
		n += if_len(Opts{i % 2 == 0}, id)
	}
	eprintln('END if')
	eprintln('BEGIN branch')
	for i in 0 .. 4 {
		n += branch_len(Opts{i % 2 == 0}, id)
	}
	eprintln('END branch')
	assert id.a == 'aa' && id.b == 'bb'
	assert n == 16
	println(n)
	println('ok')
}
"

// The other path can hand the argument back, so its result is not known to be new. The
// caller must not free it without a copy of its own.
const autofree_aliased_param_return_source = "module main

struct Id {
	a string
	b string
}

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

fn main() {
	id := mk('i')
	id2 := mk('j')
	o := Outer{mk('o'), 'n'.repeat(3)}
	h := Holder{}
	cbs := [Cb(same)]
	m := Mapper(Same{})
	mut n := 0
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
	eprintln('BEGIN if')
	for i in 0 .. 4 {
		r := by_if(same, i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END if')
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
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

// run_traced returns the output of `source`, compiled with VJOBS=`jobs` and with a trace of
// its allocations and frees.
fn run_traced(name string, source string, jobs string) string {
	root := os.join_path(os.vtmp_dir(), 'autofree_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, source) or { panic(err) }
	os.setenv('VJOBS', jobs, true)
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
		path])
	assert out.exit_code == 0, '${jobs}: ${out.output}'
	assert out.output.contains('ok'), out.output
	return out.output
}

fn count_allocs_and_frees(trace string) (int, int) {
	allocs := trace.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
	return allocs, trace.count('free ptr:')
}

fn test_autofree_mixed_param_return() {
	for jobs in ['1', '4'] {
		output := run_traced('mixed_param_return', autofree_mixed_param_return_source, jobs)
		for name in ['if', 'branch'] {
			allocs, frees := count_allocs_and_frees(region(output, name))
			assert allocs > 0, output
			assert frees == allocs, '${jobs} ${name}: ${output}'
		}
	}
}

fn test_autofree_aliased_param_return() {
	for jobs in ['1', '4'] {
		output := run_traced('aliased_param_return', autofree_aliased_param_return_source, jobs)
		for name in ['callback', 'field', 'index', 'interface', 'wrapper', 'local', 'if', 'three',
			'params', 'literal'] {
			// A leak is acceptable here, but a free of the argument's storage is not.
			allocs, frees := count_allocs_and_frees(region(output, name))
			assert frees <= allocs, '${jobs} ${name}: ${output}'
		}
	}
}

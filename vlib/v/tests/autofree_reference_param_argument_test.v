import os

// With -autofree, a new value that is the argument for a `&T` parameter is freed after the call,
// if the callee only reads it.
const autofree_reference_param_argument_source = "module main

@[heap]
struct Obj {
	key   string
	items []string
	pos   []Pos
}

@[heap]
struct Pos {
	x int
}

struct Keep {
mut:
	obj &Obj = unsafe { nil }
	pos &Pos = unsafe { nil }
}

type Any = &Obj | int

struct Holder {
mut:
	any Any = 0
}

fn new_obj(l string) Obj {
	return Obj{l.repeat(2), [l.repeat(3)], [Pos{l.len}]}
}

fn size(o &Obj) int {
	return o.key.len
}

fn (o &Obj) count() int {
	return o.items.len
}

fn sizes(a &Obj, b &Obj) int {
	return a.key.len + b.items.len
}

fn forward(o &Obj) int {
	return size(o) + o.count()
}

fn forward_value(o Obj) int {
	return size(o) + o.count()
}

fn size_of[T](o &T) int {
	return o.key.len
}

fn same(o &Obj) &Obj {
	return o
}

fn (mut k Keep) keep(o &Obj) {
	k.obj = o
}

fn (p &Pos) me() &Pos {
	return p
}

fn (mut k Keep) set_pos(p &Pos) {
	k.pos = p
}

fn keep_element(o &Obj, mut k Keep) int {
	k.set_pos(o.pos[0])
	return 1
}

fn element(o &Obj) &Pos {
	return o.pos[0].me()
}

// Recursive calls that only read the value do not refute the proof.
fn countdown(o &Obj, n int) int {
	if n == 0 {
		return o.key.len
	}
	return countdown(o, n - 1)
}

fn even(o &Obj, n int) int {
	if n == 0 {
		return o.key.len
	}
	return odd(o, n - 1)
}

fn odd(o &Obj, n int) int {
	if n == 0 {
		return o.items.len
	}
	return even(o, n - 1)
}

// The value escapes from one function of the cycle, so no call in it borrows the value.
fn keep_even(o &Obj, mut k Keep, n int) int {
	if n == 0 {
		return o.key.len
	}
	return keep_odd(o, mut k, n - 1)
}

fn keep_odd(o &Obj, mut k Keep, n int) int {
	r := keep_even(o, mut k, n - 1)
	k.keep(o)
	return r
}

// A sum type with a `&Obj` variant keeps the reference.
fn keep_in_sum(o &Obj, mut h Holder) {
	h.any = o
}

fn append_to_sums(o &Obj, mut a []Any) {
	a << o
}

fn sum_of(o &Obj) Any {
	return o
}

fn holder_of(o &Obj) Holder {
	return Holder{
		any: o
	}
}

fn keep_alias(o &Obj, mut h Holder) {
	r := o
	h.any = r
}

fn key_of(a Any) string {
	return match a {
		&Obj { a.key + a.items[0] }
		int { 'int' }
	}
}

fn copied(o &Obj) Obj {
	return *o
}

fn run(l string) {
	eprintln('BEGIN read')
	for _ in 0 .. 2 {
		n := size(new_obj(l))
		assert n == 6
	}
	eprintln('END read')
	eprintln('BEGIN two')
	for _ in 0 .. 2 {
		n := sizes(new_obj(l), new_obj(l))
		assert n == 7
	}
	eprintln('END two')
	eprintln('BEGIN forward')
	for _ in 0 .. 2 {
		n := forward(new_obj(l))
		m := forward_value(new_obj(l))
		assert n == 7 && m == 7
	}
	eprintln('END forward')
	eprintln('BEGIN recursive')
	for _ in 0 .. 2 {
		n := countdown(new_obj(l), 3)
		m := even(new_obj(l), 3)
		assert n == 6 && m == 1
	}
	eprintln('END recursive')
	assert size_of(new_obj(l)) == 6
	// These keep the reference, so the value must stay.
	returned := same(new_obj(l))
	mut k := Keep{}
	k.keep(new_obj(l))
	// So does a reference to storage that the value owns.
	mut kp := Keep{}
	assert keep_element(new_obj(l), mut kp) == 1
	pos := element(new_obj(l))
	mut kr := Keep{}
	assert keep_even(new_obj(l), mut kr, 2) == 6
	mut h := Holder{}
	keep_in_sum(new_obj(l), mut h)
	mut anys := []Any{}
	append_to_sums(new_obj(l), mut anys)
	sum := sum_of(new_obj(l))
	holder := holder_of(new_obj(l))
	mut aliased := Holder{}
	keep_alias(new_obj(l), mut aliased)
	clone := copied(new_obj(l))
	churn_pos := [[Pos{91}], [Pos{92}], [Pos{93}], [Pos{94}]]
	churn := [l.repeat(2), l.repeat(3), 'q'.repeat(6), 'r'.repeat(9)]
	assert returned.key == 'abcabc' && returned.items == ['abcabcabc']
	assert k.obj.key == 'abcabc' && k.obj.items == ['abcabcabc'] && churn.len == 4
	assert kr.obj.key == 'abcabc' && kr.obj.items == ['abcabcabc']
	assert kp.pos.x == 3 && pos.x == 3 && churn_pos.len == 4
	for a in [h.any, anys[0], sum, holder.any, aliased.any] {
		assert key_of(a) == 'abcabcabcabcabc'
	}
	assert clone.key == 'abcabc' && clone.items == ['abcabcabc']
	// A variable keeps its value.
	named := new_obj(l)
	assert size(named) + size(&named) == 12
	assert named.key == 'abcabc'
}

fn main() {
	run('abc')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_reference_param_argument() {
	root := os.join_path(os.vtmp_dir(), 'autofree_reference_param_argument_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_reference_param_argument_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['read', 'two', 'forward', 'recursive'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

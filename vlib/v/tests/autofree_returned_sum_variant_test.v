import os

// With -autofree, a function that returned a variant literal as its sum type
// (`return Leaf{}` from `fn f() Pred`) recorded the fields of the literal as
// the owned parts of the result. The result has no such paths, so the caller
// never freed it. The result must also copy a part that a parameter owns, because the caller
// frees both.
const autofree_returned_sum_variant_source = "struct Leaf {
	s string
}

struct Num {
	s string
}

type Pred = Leaf | Num

fn make(i int) Pred {
	return Leaf{'a'.repeat(i + 1)}
}

fn ret_in_branch(i int) int {
	p := make(i)
	if p is Leaf {
		return p.s.len
	}
	return 0
}

fn no_branch_ret(i int) int {
	p := make(i)
	mut n := 0
	if p is Leaf {
		n = p.s.len
	}
	return n
}

fn no_cast(i int) int {
	p := make(i)
	return p.type_name().len
}

fn match_ret(i int) int {
	p := make(i)
	match p {
		Leaf { return p.s.len }
		Num { return 0 }
	}
}

struct Named {
	name string
}

fn from_param(n Named) Pred {
	return Leaf{n.name}
}

fn from_local(n Named) Pred {
	s := n.name + '!'
	return Num{s}
}

fn parts(i int) int {
	n := Named{'n'.repeat(i + 1)}
	a := from_param(n)
	b := from_local(n)
	size := if a is Leaf { a.s.len } else { 0 }
	assert n.name[0] == `n`
	return size + if b is Num { b.s.len } else { 0 }
}

fn main() {
	mut t := 0
	eprintln('BEGIN ret_in_branch')
	for i in 0 .. 3 {
		t += ret_in_branch(i)
	}
	eprintln('END ret_in_branch')
	eprintln('BEGIN no_branch_ret')
	for i in 0 .. 3 {
		t += no_branch_ret(i)
	}
	eprintln('END no_branch_ret')
	eprintln('BEGIN no_cast')
	for i in 0 .. 3 {
		t += no_cast(i)
	}
	eprintln('END no_cast')
	eprintln('BEGIN match_ret')
	for i in 0 .. 3 {
		t += match_ret(i)
	}
	eprintln('END match_ret')
	eprintln('BEGIN parts')
	for i in 0 .. 3 {
		t += parts(i)
	}
	eprintln('END parts')
	println(t)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_sum_variant() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_sum_variant_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_sum_variant_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['ret_in_branch', 'no_branch_ret', 'no_cast', 'match_ret', 'parts'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// A generic method stores its argument as a `T` without a copy, so the caller copies the
// result that it still frees.
const autofree_sum_variant_containers_source = "import datatypes
import json2

struct Leaf {
	s string
}

struct Num {
	s string
}

type Pred = Leaf | Num

type Mixed = &Num | Leaf

struct Holder {
	p Pred
	l Leaf
}

struct Box[T] {
mut:
	v    []T
	m    map[string]T
	last T
}

fn (mut b Box[T]) add(x T) {
	b.v << x
}

fn (mut b Box[T]) set(x T) {
	b.last = x
}

fn (mut b Box[T]) put(k string, x T) {
	b.m[k] = x
}

fn (mut b Box[T]) forward(x T) {
	y := x
	b.add(y)
}

fn wrap[T](x T) []T {
	return [x]
}

fn same[T](x T) T {
	return x
}

fn make(i int) Pred {
	return Leaf{'a'.repeat(i + 1)}
}

fn make_mixed(i int) Mixed {
	return Leaf{'m'.repeat(i + 1)}
}

fn text(p Pred) string {
	return if p is Leaf { p.s.clone() } else { 'num' }
}

fn from_param(p Pred) Box[Pred] {
	mut b := Box[Pred]{}
	b.add(p)
	return b
}

fn boxes(i int) {
	mut b := Box[Pred]{}
	q := make(i)
	b.add(q)
	b.set(q)
	b.set(q)
	b.put('k', q)
	b.put('k', q)
	b.forward(q)
	k := b.m['k'] or { return }
	l := Leaf{'l'.repeat(i + 1)}
	b.add(l)
	b.add(Pred(l))
	h := Holder{make(i), Leaf{'h'.repeat(i + 1)}}
	b.add(h.p)
	b.add(h.l)
	other := make(i + 1)
	b.add(if i > 0 { q } else { other })
	parts := b.v.map(text(it))
	println(parts.join(' '))
	println(text(b.last) + text(k) + text(q) + l.s + text(h.p) + h.l.s + text(other))
	c := from_param(q)
	w := wrap(q)
	r := same(q)
	println(text(c.v[0]) + text(w[0]) + text(r) + text(q))
	mut leaves := Box[Leaf]{}
	leaves.add(l)
	println(leaves.v[0].s + l.s)
	mut mixed := Box[Mixed]{}
	m := make_mixed(i)
	mixed.add(m)
	println(mixed.v.len)
	if m is Leaf {
		println(m.s)
	}
}

fn containers(i int) {
	q := make(i)
	mut list := datatypes.LinkedList[Pred]{}
	list.push(q)
	list.push(q)
	x := list.pop() or { return }
	mut stack := datatypes.Stack[Pred]{}
	stack.push(q)
	y := stack.pop() or { return }
	mut queue := datatypes.Queue[Pred]{}
	queue.push(q)
	z := queue.pop() or { return }
	println(text(x) + text(y) + text(z) + text(q))
}

fn encode_only(i int) int {
	l := Leaf{'j'.repeat(i + 1)}
	return json2.encode(l).len
}

fn main() {
	for i in 0 .. 3 {
		boxes(i)
		containers(i)
	}
	mut t := 0
	eprintln('BEGIN encode_only')
	for i in 0 .. 3 {
		t += encode_only(i)
	}
	eprintln('END encode_only')
	println(t)
}
"

fn autofree_sum_variant_containers_expected() string {
	mut lines := []string{}
	for i in 0 .. 3 {
		a := 'a'.repeat(i + 1)
		l := 'l'.repeat(i + 1)
		h := 'h'.repeat(i + 1)
		o := 'a'.repeat(i + 2)
		lines << [a, a, l, l, a, h, if i > 0 { a } else { o }].join(' ')
		lines << a.repeat(3) + l + a + h + o
		lines << a.repeat(4)
		lines << l + l
		lines << '1'
		lines << 'm'.repeat(i + 1)
		lines << a.repeat(4)
	}
	lines << '30'
	return lines.join('\n')
}

fn without_markers(output string) string {
	return output.split_into_lines().filter(!it.starts_with('BEGIN ') && !it.starts_with('END ')).join('\n')
}

fn test_autofree_returned_sum_variant_in_generic_containers() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_variant_containers_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_variant_containers_source) or { panic(err) }
	expected := autofree_sum_variant_containers_expected()
	base := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	os.setenv('VJOBS', '4', true)
	mut args := base.clone()
	args << ['run', source]
	out := os.exec(args)
	assert out.exit_code == 0, out.output
	assert without_markers(out.output) == expected, out.output
	// json2.encode only reads its argument, so the call must not copy it: the last call has one
	// allocation for `jjj`.
	os.setenv('VJOBS', '1', true)
	args = base.clone()
	args << ['-d', 'trace_malloc', 'run', source]
	traced := os.exec(args)
	assert traced.exit_code == 0, traced.output
	allocs := region(traced.output, 'encode_only').split_into_lines().filter(it.starts_with('malloc_noscan')).map(it.fields())
	assert allocs.filter(it.len > 1 && it[1] == '4').len == 1, traced.output
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		args = base.clone()
		args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(args)
		assert asan.exit_code == 0, asan.output
		assert without_markers(asan.output).contains(expected), asan.output
	}
}

// The parts of a returned variant literal still move out of their locals under -ownership.
const ownership_returned_sum_variant_source = "struct One {
	a string
}

struct Two {
	a string
	b string
}

type Pred = One | Two

fn make(i int) string {
	return 'k'.repeat(i + 3).to_owned()
}

fn two(i int) Pred {
	s := make(i)
	return Two{s, s}
}

fn deferred(i int) Pred {
	s := make(i)
	defer {
		println(s)
	}
	return One{s}
}

fn main() {
	println(two(1))
	println(deferred(1))
}
"

fn test_ownership_returned_sum_variant_moves_its_parts() {
	root := os.join_path(os.vtmp_dir(), 'ownership_returned_sum_variant_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, ownership_returned_sum_variant_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-ownership', '-gc', 'none', 'run',
		source])
	assert out.exit_code != 0, out.output
	assert out.output.count('use of moved value: `s`') == 2, out.output
	assert out.output.contains('value moved to `two__return_0.a`'), out.output
	assert out.output.contains('value moved to `deferred__return_0.a`'), out.output
}

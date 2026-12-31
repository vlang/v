import os

// With -autofree, a function that returned a variant literal as its sum type
// (`return Leaf{}` from `fn f() Pred`) recorded the fields of the literal as
// the owned parts of the result. The result has no such paths, so the caller
// never freed it. The caller now drops a local with such a result when it only reads the local.
// The result must also copy a part that a parameter owns, because the caller frees both.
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

fn (p Pred) size() int {
	return if p is Leaf { p.s.len } else { 0 }
}

fn length(p Pred) int {
	return match p {
		Leaf { p.s.len }
		Num { p.s.len + 1 }
	}
}

fn passed(i int) int {
	p := make(i)
	if p.size() == 0 {
		return 1
	}
	return length(p)
}

fn in_loop() int {
	mut n := 0
	for i in 0 .. 5 {
		p := make(i)
		if i == 1 {
			continue
		}
		if p.size() == 4 {
			break
		}
		n += length(p)
	}
	return n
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
	eprintln('BEGIN passed')
	for i in 0 .. 3 {
		t += passed(i)
	}
	eprintln('END passed')
	eprintln('BEGIN in_loop')
	t += in_loop()
	eprintln('END in_loop')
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
		for name in ['ret_in_branch', 'no_branch_ret', 'no_cast', 'match_ret', 'parts', 'passed',
			'in_loop'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// A generic method stores its argument as a `T` without a copy, so the caller must not free a
// result that it passes to one.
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
	// The compiler first warns that LinkedList does not free its nodes without a GC.
	assert ('\n' + without_markers(out.output)).ends_with('\n' + expected), out.output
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

// A function that returns or stores a part of a local sum, or passes the sum to a generic
// function with a `mut x T`, must not free the sum: the part is not always a copy.
const autofree_sum_variant_parts_source = "struct Leaf {
	s string
}

struct Num {
	s string
}

struct Many {
	items []string
	o     ?string
	inner Leaf
}

type Pred = Leaf | Num | Many

struct Named {
	name string
}

struct Box[T] {
mut:
	v    []T
	last T
}

fn (mut b Box[T]) fill(mut x T, y T) {
	x = y
	b.v << y
}

fn (mut b Box[T]) keep(mut x T, y T) {
	x = y
	b.v << x
}

fn (mut b Box[T]) take(mut x T) {
	x = b.last
}

fn (mut b Box[T]) set(y T) {
	b.last = y
}

fn put_two[T](mut x T, mut z T, y T) {
	x = y
	z = y
}

fn mk(i int) string {
	return 'a'.repeat(i + 3)
}

fn r1(i int) Pred {
	return Leaf{mk(i)}
}

fn r2(i int) Pred {
	return Many{
		items: [mk(i), mk(i + 1)]
		o:     mk(i)
		inner: Leaf{mk(i)}
	}
}

fn text(p Pred) string {
	return if p is Leaf { p.s.clone() } else { 'num' }
}

fn match_field(i int) string {
	p := r1(i)
	return match p {
		Leaf { p.s }
		else { 'x' }
	}
}

fn if_field(i int) string {
	p := r1(i)
	return if p is Leaf { p.s } else { 'x' }
}

fn else_if_field(i int) string {
	p := r1(i)
	return if p is Num {
		p.s
	} else if p is Leaf {
		p.s
	} else {
		'x'
	}
}

fn all_variants(i int) string {
	p := r1(i)
	return match p {
		Leaf { p.s }
		Num { p.s }
		Many { p.items[0] }
	}
}

fn match_items(i int) []string {
	p := r2(i)
	return match p {
		Many { p.items }
		else { []string{} }
	}
}

fn if_items(i int) []string {
	p := r2(i)
	return if p is Many { p.items } else { []string{} }
}

fn option_result(i int) ?string {
	p := r1(i)
	return match p {
		Leaf { p.s }
		else { none }
	}
}

fn option_field(i int) string {
	p := r2(i)
	return if p is Many { p.o or { 'z' } } else { 'x' }
}

fn reference(i int) string {
	p := r1(i)
	q := &p
	return match q {
		Leaf { q.s }
		else { 'x' }
	}
}

fn unsafe_branch(i int) string {
	p := r1(i)
	return unsafe {
		if p is Leaf { p.s } else { 'x' }
	}
}

fn wrapped(i int) Pred {
	p := r1(i)
	return if p is Leaf { Pred(Leaf{p.s}) } else { p }
}

fn cast_field(i int) string {
	p := r1(i)
	return (p as Leaf).s
}

fn cast_unsafe(i int) string {
	p := r1(i)
	return unsafe { (p as Leaf).s }
}

fn cast_items(i int) []string {
	p := r2(i)
	return (p as Many).items
}

fn cast_first(i int) string {
	p := r2(i)
	return (p as Many).items.first()
}

fn cast_nested(i int) string {
	p := r2(i)
	return (p as Many).inner.s
}

fn cast_literal(i int) Named {
	p := r1(i)
	return Named{(p as Leaf).s}
}

fn cast_update(i int) Leaf {
	p := r1(i)
	return Leaf{
		...(p as Leaf)
	}
}

fn cast_local(i int) string {
	p := r1(i)
	x := (p as Leaf).s
	return x
}

fn cast_append(i int) []string {
	p := r1(i)
	mut x := []string{}
	x << (p as Leaf).s
	return x
}

fn fill(i int) string {
	mut b := Box[Pred]{}
	mut p := r1(i)
	q := r1(i + 1)
	for _ in 0 .. 2 {
		b.fill(mut p, q)
	}
	return text(p) + text(q) + text(b.v[0]) + text(b.v[1])
}

fn fill_result(i int) Pred {
	mut b := Box[Pred]{}
	mut p := r1(i)
	b.fill(mut p, r1(i + 1))
	return p
}

fn keep(i int) string {
	mut b := Box[Pred]{}
	mut p := r1(i)
	q := r1(i + 1)
	b.keep(mut p, q)
	return text(p) + text(q) + text(b.v[0])
}

fn take(i int) string {
	mut b := Box[Pred]{}
	mut p := r1(i)
	q := r1(i + 1)
	b.set(q)
	b.take(mut p)
	return text(p) + text(q) + text(b.last)
}

fn two(i int) string {
	mut p := r1(i)
	mut z := r1(i)
	q := r1(i + 1)
	put_two(mut p, mut z, q)
	return text(p) + text(z) + text(q)
}

fn main() {
	for i in 0 .. 3 {
		parts := [match_field(i), if_field(i), else_if_field(i), all_variants(i),
			option_result(i) or { 'none' }, option_field(i), reference(i), unsafe_branch(i),
			cast_field(i), cast_unsafe(i), cast_first(i), cast_nested(i), cast_local(i)]
		items := [match_items(i), if_items(i), cast_items(i)]
		wrap := wrapped(i)
		named := cast_literal(i)
		update := cast_update(i)
		appended := cast_append(i)
		filled := fill_result(i)
		generic := [fill(i), keep(i), take(i), two(i)]
		other := 'z'.repeat(i + 3) + 'y'.repeat(i + 4)
		println(parts.join(' '))
		println(items)
		println(text(wrap) + named.name + update.s + appended[0] + text(filled))
		println(generic.join(' '))
		println(other)
	}
}
"

fn autofree_sum_variant_parts_expected() string {
	mut lines := []string{}
	for i in 0 .. 3 {
		a := 'a'.repeat(i + 3)
		b := 'a'.repeat(i + 4)
		lines << []string{len: 13, init: a}.join(' ')
		lines << [[a, b], [a, b], [a, b]].str()
		lines << a.repeat(4) + b
		lines << [b.repeat(4), b.repeat(3), b.repeat(3), b.repeat(3)].join(' ')
		lines << 'z'.repeat(i + 3) + 'y'.repeat(i + 4)
	}
	return lines.join('\n')
}

fn test_autofree_returned_parts_of_sum_variants() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_variant_parts_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_variant_parts_source) or { panic(err) }
	expected := autofree_sum_variant_parts_expected()
	os.setenv('VJOBS', '4', true)
	mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	mut plain := args.clone()
	plain << ['run', source]
	out := os.exec(plain)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == expected, out.output
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(args)
		assert asan.exit_code == 0, asan.output
		assert asan.output.contains(expected), asan.output
	}
}

// Any use of the local that is not proven to be a read keeps the value alive.
const autofree_sum_variant_stored_source = "struct Leaf {
	s string
}

struct Num {
	s string
}

struct Many {
	items []string
	m     map[string]string
	inner Leaf
	subs  []Pred
}

type Pred = Leaf | Num | Many

struct Cfg[T] {
	x T
	n int
}

struct Box[T] {
mut:
	v []T
}

fn (mut b Box[T]) add(x T) {
	b.v << x
}

fn (mut b Box[T]) named(c Cfg[T]) {
	b.v << c.x
}

struct Store {
mut:
	v []Pred
}

fn (mut s Store) put(p Pred) {
	s.v.insert(0, p)
}

fn put(mut s Store, p Pred) {
	s.v.insert(0, p)
}

fn id2[T](x T) T {
	y := x
	return y
}

fn mk(i int) string {
	return 'a'.repeat(i + 3)
}

fn r1(i int) Pred {
	return Leaf{mk(i)}
}

fn many(i int) Pred {
	return Many{
		items: [mk(i), mk(i + 1)]
		m:     {
			'k': mk(i)
		}
		inner: Leaf{mk(i)}
		subs:  [r1(i), Pred(Num{mk(i)})]
	}
}

fn none_of(i int) ?Pred {
	if i > 90 {
		return none
	}
	return Leaf{mk(i)}
}

fn text(p Pred) string {
	return match p {
		Leaf { p.s.clone() }
		Num { p.s.clone() }
		Many { p.items.join(',') + p.m['k'] + p.inner.s }
	}
}

fn insert(i int) string {
	h := r1(i)
	mut a := []Pred{}
	a.insert(0, h)
	return text(a[0]) + text(h)
}

fn prepend(i int) string {
	h := r1(i)
	mut a := []Pred{}
	a.prepend(h)
	return text(a[0]) + text(h)
}

fn insert_in_callee(i int) string {
	mut s := Store{}
	h := r1(i)
	put(mut s, h)
	return text(s.v[0]) + text(h)
}

fn insert_in_method(i int) string {
	mut s := Store{}
	h := r1(i)
	s.put(h)
	return text(s.v[0]) + text(h)
}

fn cast_arg(i int) string {
	mut b := Box[Leaf]{}
	p := r1(i)
	b.add(p as Leaf)
	return b.v[0].s + text(p)
}

fn cast_result(i int) string {
	p := r1(i)
	x := id2(p as Leaf)
	return x.s + text(p)
}

fn cast_parts(i int) string {
	mut b := Box[Leaf]{}
	mut c := Box[Pred]{}
	z := many(i)
	b.add((z as Many).inner)
	c.add((z as Many).subs[0])
	return b.v[0].s + text(c.v[0]) + text((z as Many).subs[0]) + text(z)
}

fn deref(i int) string {
	mut b := Box[Pred]{}
	h := r1(i)
	r := &h
	b.add(*r)
	return text(b.v[0]) + text(h)
}

fn add_ref(mut b Box[Pred], h &Pred) {
	b.add(*h)
}

fn deref_param(i int) string {
	mut b := Box[Pred]{}
	h := r1(i)
	add_ref(mut b, &h)
	return text(b.v[0]) + text(h)
}

fn unsafe_arg(i int) string {
	mut b := Box[Pred]{}
	h := r1(i)
	b.add(unsafe { h })
	return text(b.v[0]) + text(h)
}

fn unsafe_append(i int) string {
	mut a := []Pred{}
	h := r1(i)
	a << unsafe { h }
	return text(a[0]) + text(h)
}

fn or_block(i int) string {
	mut b := Box[Pred]{}
	p := r1(i)
	b.add(none_of(99) or { p })
	return text(b.v[0]) + text(p)
}

fn struct_arg(i int) string {
	mut b := Box[Pred]{}
	p := r1(i)
	b.named(Cfg[Pred]{x: p})
	return text(b.v[0]) + text(p)
}

fn named_arg(i int) string {
	mut b := Box[Pred]{}
	p := r1(i)
	b.named(x: p)
	return text(b.v[0]) + text(p)
}

fn array_part(i int) string {
	mut b := Box[[]Pred]{}
	z := many(i)
	if z is Many {
		b.add(z.subs)
	}
	return text(b.v[0][0]) + text(z)
}

fn map_part(i int) string {
	mut b := Box[map[string]string]{}
	z := many(i)
	if z is Many {
		b.add(z.m)
	}
	return b.v[0]['k'] + text(z)
}

fn main() {
	for i in 0 .. 3 {
		one := mk(i)
		whole := one + ',' + mk(i + 1) + one + one
		single := [insert(i), prepend(i), insert_in_callee(i), insert_in_method(i), cast_arg(i),
			cast_result(i), deref(i), deref_param(i), or_block(i), struct_arg(i), named_arg(i),
			unsafe_arg(i), unsafe_append(i)]
		for n, s in single {
			assert s == one + one, n.str()
		}
		assert cast_parts(i) == one + one + one + whole
		assert array_part(i) == one + whole
		assert map_part(i) == one + whole
	}
	println('ok')
}
"

fn test_autofree_returned_sum_variant_stays_alive_when_it_is_stored() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_variant_stored_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_variant_stored_source) or { panic(err) }
	mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	os.setenv('VJOBS', '4', true)
	mut plain := args.clone()
	plain << ['run', source]
	out := os.exec(plain)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == 'ok', out.output
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source]
		asan := os.exec(args)
		assert asan.exit_code == 0, asan.output
		assert asan.output.contains('ok'), asan.output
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

import os

// With -autofree, a function that returns its by-value struct parameter on one path and an
// update of a parameter on another path returns a copy of the parameter, so the caller owns
// every result and does not clone it again. Array, map and sum type parameters are passed
// through, and the caller copies the result of every other function.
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

// A call can also give back the storage of a string argument, so a literal that stores its
// result does not own all of its parts: the caller has to keep copying the result.
const autofree_mixed_param_return_strings_source = "module main

import os

struct Id {
	a string
	b string
}

struct Holder {
	name string
	cb   fn (string) string = named
}

fn named(s string) string {
	return s
}

fn (h Holder) nm() string {
	return h.name
}

fn mk(s string) Id {
	return Id{s.repeat(2), s.repeat(3)}
}

fn ident[T](x T) T {
	return x
}

@[manualfree]
fn man(s string) string {
	return s
}

fn view(s string) string {
	return unsafe { tos(s.str, s.len) }
}

fn local_view(s string) string {
	x := unsafe { tos(s.str, s.len) }
	return x
}

fn forward(s string) string {
	return man(s)
}

fn branch(s string) string {
	return if s.len > 100 { 'x' } else { s }
}

fn pick(a []string) string {
	return a[0]
}

fn by_callback(cb fn (string) string, f bool, id Id) Id {
	if f {
		return Id{cb(id.a), cb(id.b)}
	}
	return id
}

fn by_field(h Holder, f bool, id Id) Id {
	if f {
		return Id{
			...id
			b: h.cb(id.b)
		}
	}
	return id
}

fn by_closure(f bool, id Id) Id {
	if f {
		c := fn (s string) string {
			return s
		}
		return Id{c(id.a), id.b}
	}
	return id
}

fn by_generic(f bool, id Id) Id {
	if f {
		return Id{ident(id.a), ident[string](id.b)}
	}
	return id
}

fn by_manualfree(f bool, id Id) Id {
	if f {
		return Id{man(id.a), man(id.b)}
	}
	return id
}

fn by_tos(f bool, id Id) Id {
	if f {
		return Id{view(id.a), unsafe { tos(id.b.str, id.b.len) }}
	}
	return id
}

fn by_local_tos(f bool, id Id) Id {
	if f {
		return Id{local_view(id.a), forward(id.b)}
	}
	return id
}

fn by_branch(f bool, id Id) Id {
	if f {
		return Id{branch(id.a), unsafe { id.b }}
	}
	return id
}

fn by_nested(f bool, id Id) Id {
	if f {
		return Id{if id.a.len > 100 { 'x' } else { man(id.a) }, id.b}
	}
	return id
}

// The instance of a generic function stores its parameters without a copy.
fn by_generic_fn[T](t T, f bool, id Id) Id {
	if f {
		return Id{t, id.a}
	}
	return id
}

// The strings of these literals are copies, but the caller still clones the results.
fn owned_methods(h Holder, f bool, id Id) Id {
	if f {
		return Id{h.nm(), id.b.trim_left('z')}
	}
	return id
}

fn owned_calls(names []string, f bool, id Id) Id {
	if f {
		return Id{pick(names), os.file_name(id.b)}
	}
	return id
}

fn owned_reads(m map[string]string, f bool, id Id) Id {
	if f {
		return Id{m['k'] or { id.a }, if id.a.len > 100 { 'x' } else { id.b }}
	}
	return id
}

// The local moves into the literal, and the callback can give the argument back.
fn stored_local(cb fn (string) string, f bool, id Id) Id {
	if f {
		x := cb(id.a)
		return Id{x, id.b + 'q'}
	}
	return id
}

fn methods_len(h Holder, f bool, id Id) int {
	r := owned_methods(h, f, id)
	return r.b.len
}

fn calls_len(names []string, f bool, id Id) int {
	r := owned_calls(names, f, id)
	return r.b.len
}

fn reads_len(m map[string]string, f bool, id Id) int {
	r := owned_reads(m, f, id)
	return r.b.len
}

fn local_len(f bool, id Id) int {
	r := stored_local(named, f, id)
	return r.b.len
}

fn main() {
	id := mk('i')
	h := Holder{
		name: 'n'.repeat(3)
		cb:   fn (s string) string {
			return s
		}
	}
	names := ['p'.repeat(2)]
	m := {
		'k': 'v'.repeat(3)
	}
	mut n := 0
	eprintln('BEGIN callback')
	for i in 0 .. 4 {
		r := by_callback(fn (s string) string {
			return s
		}, i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END callback')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN field')
	for i in 0 .. 4 {
		r := by_field(h, i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END field')
	eprintln('BEGIN closure')
	for i in 0 .. 4 {
		r := by_closure(i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END closure')
	eprintln('BEGIN generic')
	for i in 0 .. 4 {
		r := by_generic(i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END generic')
	eprintln('BEGIN manualfree')
	for i in 0 .. 4 {
		r := by_manualfree(i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END manualfree')
	eprintln('BEGIN tos')
	for i in 0 .. 4 {
		r := by_tos(i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END tos')
	eprintln('BEGIN local_tos')
	for i in 0 .. 4 {
		r := by_local_tos(i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END local_tos')
	eprintln('BEGIN branch')
	for i in 0 .. 4 {
		r := by_branch(i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END branch')
	eprintln('BEGIN nested')
	for i in 0 .. 4 {
		r := by_nested(i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END nested')
	eprintln('BEGIN generic_fn')
	for i in 0 .. 4 {
		r := by_generic_fn(id.b, i % 2 == 0, id)
		n += r.b.len
	}
	eprintln('END generic_fn')
	eprintln('BEGIN methods')
	for i in 0 .. 4 {
		n += methods_len(h, i % 2 == 0, id)
	}
	eprintln('END methods')
	eprintln('BEGIN calls')
	for i in 0 .. 4 {
		n += calls_len(names, i % 2 == 0, id)
	}
	eprintln('END calls')
	eprintln('BEGIN reads')
	for i in 0 .. 4 {
		n += reads_len(m, i % 2 == 0, id)
	}
	eprintln('END reads')
	eprintln('BEGIN local')
	for i in 0 .. 4 {
		n += local_len(i % 2 == 0, id)
	}
	eprintln('END local')
	assert id.a == 'ii' && id.b == 'iii'
	assert h.name == 'nnn' && names[0] == 'pp' && m['k'] == 'vvv'
	assert n == 168
	println('ok')
}
"

// A field of a global, a string alias, an element of a local that shares its array, and a local
// that holds the value of an `if` are stored in a literal without a copy, so a literal with one of
// them does not own all of its parts.
const autofree_mixed_param_return_borrowed_parts_source = "module main

type MyS = string

struct Id {
	a string
	b string
}

struct Wrap {
	id Id
}

__global gid Id
__global gw Wrap
__global gs string

fn mk(s string) Id {
	return Id{s.repeat(2), s.repeat(3)}
}

@[manualfree]
fn man(s string) string {
	return s
}

fn gfield() string {
	return gid.a
}

fn same(m MyS) MyS {
	return m
}

fn via_alias(m MyS) string {
	return same(m)
}

fn (m MyS) same() MyS {
	return m
}

fn via_method(m MyS) string {
	return m.same()
}

fn array_alias(a []string) string {
	x := unsafe { a }
	return x[0]
}

fn by_global_field(n int, id Id) Id {
	if n < 2 {
		return Id{gid.a, id.b}
	}
	return id
}

fn by_global_fields(n int, id Id) Id {
	if n < 2 {
		return Id{gid.a, gid.b}
	}
	return id
}

fn by_nested_global(n int, id Id) Id {
	if n < 2 {
		return Id{gw.id.a, id.b}
	}
	return id
}

fn by_global_fn(n int, id Id) Id {
	if n < 2 {
		return Id{gfield(), id.b}
	}
	return id
}

fn by_global_string(n int, id Id) Id {
	if n < 2 {
		return Id{gs, id.b}
	}
	return id
}

fn by_global_local(n int, id Id) Id {
	if n < 2 {
		x := gid.a
		return Id{x, id.b}
	}
	return id
}

fn by_alias_fn(n int, id Id) Id {
	if n < 2 {
		return Id{via_alias(id.a), id.b}
	}
	return id
}

fn by_alias_method(n int, id Id) Id {
	if n < 2 {
		return Id{via_method(MyS(id.a)), id.b}
	}
	return id
}

fn by_array_alias(n int, id Id) Id {
	if n < 2 {
		return Id{array_alias([id.a]), id.b}
	}
	return id
}

fn by_mixed_local(n int, id Id) Id {
	if n < 2 {
		x := if n == 0 { man(id.a) } else { id.a }
		return Id{x, id.b}
	}
	return id
}

fn by_mixed_update(n int, id Id) Id {
	if n < 2 {
		x := if n == 0 { man(id.a) } else { id.a }
		return Id{
			...id
			a: x
		}
	}
	return id
}

fn by_mixed_chain(n int, id Id) Id {
	if n < 2 {
		x := if n == 0 { man(id.a) } else { id.a }
		y := x
		return Id{y, id.b}
	}
	return id
}

fn main() {
	gid = mk('J')
	gw = Wrap{mk('W')}
	gs = 's'.repeat(4)
	id := mk('i')
	eprintln('BEGIN global_field')
	for i in 0 .. 6 {
		r := by_global_field(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END global_field')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	eprintln('BEGIN global_fields')
	for i in 0 .. 6 {
		r := by_global_fields(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END global_fields')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	eprintln('BEGIN nested_global')
	for i in 0 .. 6 {
		r := by_nested_global(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END nested_global')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	eprintln('BEGIN global_fn')
	for i in 0 .. 6 {
		r := by_global_fn(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END global_fn')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	eprintln('BEGIN global_string')
	for i in 0 .. 6 {
		r := by_global_string(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END global_string')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	eprintln('BEGIN global_local')
	for i in 0 .. 6 {
		r := by_global_local(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END global_local')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	eprintln('BEGIN alias_fn')
	for i in 0 .. 6 {
		r := by_alias_fn(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END alias_fn')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	eprintln('BEGIN alias_method')
	for i in 0 .. 6 {
		r := by_alias_method(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END alias_method')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	eprintln('BEGIN array_alias')
	for i in 0 .. 6 {
		r := by_array_alias(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END array_alias')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	eprintln('BEGIN mixed_local')
	for i in 0 .. 6 {
		r := by_mixed_local(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END mixed_local')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	eprintln('BEGIN mixed_update')
	for i in 0 .. 6 {
		r := by_mixed_update(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END mixed_update')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	eprintln('BEGIN mixed_chain')
	for i in 0 .. 6 {
		r := by_mixed_chain(i % 3, id)
		println(r.a + r.b)
	}
	eprintln('END mixed_chain')
	assert id.a == 'ii' && id.b == 'iii'
	assert gid.a == 'JJ' && gid.b == 'JJJ' && gw.id.a == 'WW' && gs == 'ssss'
	println('ok')
}
"

// A literal does not copy the default of a field that it leaves out, and a literal that is
// spelled with a struct alias does not copy its parts, so neither owns all of its parts.
const autofree_mixed_param_return_defaults_source = "module main

struct Id {
	a string
	b string
}

type AId = Id

__global gid Id

struct Dyn {
	a string
	b string = gid.a
}

struct WithId {
	n  string
	id Id = gid
}

struct WithCall {
	a string
	b string = gfield()
}

struct Box {
	d Dyn
	n string
}

struct Embedded {
	Dyn
	n string
}

struct Fixed {
	n string
	f [2]Dyn
}

struct Items {
	n string
	l []Dyn
}

struct WithAlias {
	id AId
	n  string
}

struct AliasItems {
	l []AId
	n string
}

struct Plain {
	a string
	b string = 'lit'
	c string
}

fn mk(s string) Id {
	return Id{s.repeat(2), s.repeat(3)}
}

fn gfield() string {
	return gid.a
}

fn new_dyn(s string) Dyn {
	return Dyn{
		a: s
	}
}

// Every default is a new value here, but the caller still clones the literal.
fn by_plain(n int, v Plain) Plain {
	if n < 2 {
		return Plain{
			a: v.a
		}
	}
	return v
}

fn plain_len(n int, v Plain) int {
	r := by_plain(n, v)
	return r.a.len + r.b.len
}

fn by_default_field(n int, v Dyn) Dyn {
	if n < 2 {
		return Dyn{a: v.a}
	}
	return v
}

fn by_default_empty(n int, v Dyn) Dyn {
	if n < 2 {
		return Dyn{}
	}
	return v
}

fn by_default_struct(n int, v WithId) WithId {
	if n < 2 {
		return WithId{n: v.n}
	}
	return v
}

fn by_default_fn(n int, v WithCall) WithCall {
	if n < 2 {
		return WithCall{a: v.a}
	}
	return v
}

fn by_default_nested(n int, v Box) Box {
	if n < 2 {
		return Box{n: v.n}
	}
	return v
}

fn by_default_embedded(n int, v Embedded) Embedded {
	if n < 2 {
		return Embedded{n: v.n}
	}
	return v
}

fn by_default_fixed(n int, v Fixed) Fixed {
	if n < 2 {
		return Fixed{n: v.n}
	}
	return v
}

fn by_default_elements(n int, v Items) Items {
	if n < 2 {
		return Items{n: v.n, l: []Dyn{len: 1}}
	}
	return v
}

fn by_default_call(n int, v Dyn) Dyn {
	if n < 2 {
		return new_dyn(v.a)
	}
	return v
}

fn by_alias_literal(n int, v AId) AId {
	if n < 2 {
		return AId{v.a, v.b}
	}
	return v
}

fn by_alias_nested(n int, v WithAlias) WithAlias {
	if n < 2 {
		return WithAlias{id: AId{v.id.a, v.id.b}, n: v.n}
	}
	return v
}

fn by_alias_element(n int, v AliasItems) AliasItems {
	if n < 2 {
		return AliasItems{l: [AId{v.n, v.n}], n: v.n}
	}
	return v
}

fn main() {
	gid = mk('J')
	default_field := Dyn{'d'.repeat(2), 'e'.repeat(3)}
	eprintln('BEGIN default_field')
	for i in 0 .. 6 {
		r := by_default_field(i % 3, default_field)
		println(r.a + r.b)
	}
	eprintln('END default_field')
	assert default_field.a + default_field.b == 'ddeee'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	default_empty := Dyn{'d'.repeat(2), 'e'.repeat(3)}
	eprintln('BEGIN default_empty')
	for i in 0 .. 6 {
		r := by_default_empty(i % 3, default_empty)
		println(r.a + r.b)
	}
	eprintln('END default_empty')
	assert default_empty.a + default_empty.b == 'ddeee'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	default_struct := WithId{'n'.repeat(2), mk('q')}
	eprintln('BEGIN default_struct')
	for i in 0 .. 6 {
		r := by_default_struct(i % 3, default_struct)
		println(r.n + r.id.a + r.id.b)
	}
	eprintln('END default_struct')
	assert default_struct.n + default_struct.id.a + default_struct.id.b == 'nnqqqqq'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	default_fn := WithCall{'c'.repeat(2), 'f'.repeat(3)}
	eprintln('BEGIN default_fn')
	for i in 0 .. 6 {
		r := by_default_fn(i % 3, default_fn)
		println(r.a + r.b)
	}
	eprintln('END default_fn')
	assert default_fn.a + default_fn.b == 'ccfff'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	default_nested := Box{Dyn{'d'.repeat(2), 'e'.repeat(3)}, 'n'.repeat(2)}
	eprintln('BEGIN default_nested')
	for i in 0 .. 6 {
		r := by_default_nested(i % 3, default_nested)
		println(r.n + r.d.a + r.d.b)
	}
	eprintln('END default_nested')
	assert default_nested.n + default_nested.d.a + default_nested.d.b == 'nnddeee'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	default_embedded := Embedded{
		Dyn: Dyn{'d'.repeat(2), 'e'.repeat(3)}
		n:   'n'.repeat(2)
	}
	eprintln('BEGIN default_embedded')
	for i in 0 .. 6 {
		r := by_default_embedded(i % 3, default_embedded)
		println(r.n + r.a + r.b)
	}
	eprintln('END default_embedded')
	assert default_embedded.n + default_embedded.a + default_embedded.b == 'nnddeee'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	default_fixed := Fixed{'n'.repeat(2), [Dyn{'d'.repeat(2), 'e'.repeat(3)}, Dyn{'d'.repeat(2), 'e'.repeat(3)}]!}
	eprintln('BEGIN default_fixed')
	for i in 0 .. 6 {
		r := by_default_fixed(i % 3, default_fixed)
		println(r.n + r.f[1].b)
	}
	eprintln('END default_fixed')
	assert default_fixed.n + default_fixed.f[1].b == 'nneee'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	default_elements := Items{'n'.repeat(2), [Dyn{'d'.repeat(2), 'e'.repeat(3)}]}
	eprintln('BEGIN default_elements')
	for i in 0 .. 6 {
		r := by_default_elements(i % 3, default_elements)
		println(r.n + r.l[0].b)
	}
	eprintln('END default_elements')
	assert default_elements.n + default_elements.l[0].b == 'nneee'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	default_call := Dyn{'d'.repeat(2), 'e'.repeat(3)}
	eprintln('BEGIN default_call')
	for i in 0 .. 6 {
		r := by_default_call(i % 3, default_call)
		println(r.a + r.b)
	}
	eprintln('END default_call')
	assert default_call.a + default_call.b == 'ddeee'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	alias_literal := AId(mk('i'))
	eprintln('BEGIN alias_literal')
	for i in 0 .. 6 {
		r := by_alias_literal(i % 3, alias_literal)
		println(r.a + r.b)
	}
	eprintln('END alias_literal')
	assert alias_literal.a + alias_literal.b == 'iiiii'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	alias_nested := WithAlias{mk('i'), 'n'.repeat(2)}
	eprintln('BEGIN alias_nested')
	for i in 0 .. 6 {
		r := by_alias_nested(i % 3, alias_nested)
		println(r.n + r.id.a + r.id.b)
	}
	eprintln('END alias_nested')
	assert alias_nested.n + alias_nested.id.a + alias_nested.id.b == 'nniiiii'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	alias_element := AliasItems{[AId(mk('i'))], 'n'.repeat(2)}
	eprintln('BEGIN alias_element')
	for i in 0 .. 6 {
		r := by_alias_element(i % 3, alias_element)
		println(r.n + r.l[0].b)
	}
	eprintln('END alias_element')
	assert alias_element.n + alias_element.l[0].b == 'nniii'
	assert gid.a == 'JJ' && gid.b == 'JJJ'
	plain := Plain{
		a: 'p'.repeat(2)
		b: 'q'.repeat(3)
	}
	mut n := 0
	eprintln('BEGIN plain')
	for i in 0 .. 6 {
		n += plain_len(i % 3, plain)
	}
	eprintln('END plain')
	assert n == 30
	assert plain.a == 'pp' && plain.b == 'qqq'
	println('ok')
}
"

// The parts of a literal that is returned in an `unsafe` block are not copied, so such a
// function does not own all of its results. The caller copies them, as it does for an update
// that is not known to store only new strings.
const autofree_mixed_param_return_unsafe_source = "module main

type MyS = string

fn (a MyS) + (b MyS) MyS {
	return if a.len > 0 { a } else { b }
}

struct Id {
	a string
	b string
	n int
}

fn mk(s string) Id {
	return Id{s.repeat(2), s.repeat(3), 0}
}

fn by_literal(n int, id Id) Id {
	unsafe {
		if n == 0 {
			return Id{id.a, id.b, n}
		}
		return id
	}
}

fn by_outside(n int, id Id) Id {
	unsafe {
		if n == 0 {
			return Id{id.a, id.b, n}
		}
	}
	return id
}

fn by_match(n int, id Id) Id {
	unsafe {
		match n {
			0 { return Id{id.a, id.b, n} }
			else { return id }
		}
	}
}

fn by_result(n int, id Id) !Id {
	unsafe {
		if n == 0 {
			return Id{id.a, id.b, n}
		}
		return id
	}
}

fn by_defer(n int, id Id) Id {
	defer {
		eprintln('defer')
	}
	unsafe {
		if n == 0 {
			return Id{id.a, id.b, n}
		}
		return id
	}
}

fn by_local(n int, id Id) Id {
	if n == 0 {
		unsafe {
			x := id.a
			return Id{x, id.b, n}
		}
	}
	return id
}

fn by_update(n int, id Id) Id {
	unsafe {
		if n == 0 {
			return Id{
				...id
				b: 'x'
			}
		}
		return id
	}
}

fn by_branch(n int, id Id) Id {
	return if n == 0 {
		Id{
			...id
			b: 'x'
		}
	} else {
		unsafe { id }
	}
}

// An update can also store a field without a new string.
fn by_field(n int, id Id) Id {
	if n == 0 {
		return Id{
			...id
			b: id.a
		}
	}
	return id
}

// The interpolation of a single part can be the part itself.
fn by_single(n int, id Id) Id {
	if n == 0 {
		return Id{
			...id
			b: '\${id.a}'
		}
	}
	return id
}

// The `+` of a string alias can return one of its operands.
fn by_plus(n int, id Id) Id {
	if n == 0 {
		return Id{
			...id
			b: MyS(id.a) + MyS('')
		}
	}
	return id
}

// The caller owns every result of these functions.
fn update_strings(n int, id Id, s string) Id {
	if n == 0 {
		return Id{
			...id
			b: id.a + s + 'x'
		}
	}
	if n == 1 {
		return Id{
			...id
			a: '\${id.b}\${n}'
		}
	}
	return id
}

fn strings_len(n int, id Id, s string) int {
	r := update_strings(n, id, s)
	return r.a.len + r.b.len
}

fn update_number(n int, id Id, s string) Id {
	return match n {
		0 {
			Id{
				...id
				n: s.len
			}
		}
		else {
			id
		}
	}
}

fn number_len(n int, id Id, s string) int {
	r := update_number(n, id, s)
	return r.a.len + r.b.len
}

fn main() {
	id := mk('i')
	s := 's'.repeat(2)
	mut n := 0
	eprintln('BEGIN literal')
	for i in 0 .. 4 {
		r := by_literal(i % 2, id)
		println(r.a + r.b)
	}
	eprintln('END literal')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN outside')
	for i in 0 .. 4 {
		r := by_outside(i % 2, id)
		println(r.a + r.b)
	}
	eprintln('END outside')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN match')
	for i in 0 .. 4 {
		r := by_match(i % 2, id)
		println(r.a + r.b)
	}
	eprintln('END match')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN result')
	for i in 0 .. 4 {
		r := by_result(i % 2, id) or { panic(err) }
		println(r.a + r.b)
	}
	eprintln('END result')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN defer')
	for i in 0 .. 4 {
		r := by_defer(i % 2, id)
		println(r.a + r.b)
	}
	eprintln('END defer')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN local')
	for i in 0 .. 4 {
		r := by_local(i % 2, id)
		println(r.a + r.b)
	}
	eprintln('END local')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN update')
	for i in 0 .. 4 {
		r := by_update(i % 2, id)
		println(r.a + r.b)
	}
	eprintln('END update')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN branch')
	for i in 0 .. 4 {
		r := by_branch(i % 2, id)
		println(r.a + r.b)
	}
	eprintln('END branch')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN field')
	for i in 0 .. 4 {
		r := by_field(i % 2, id)
		println(r.a + r.b)
	}
	eprintln('END field')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN single')
	for i in 0 .. 4 {
		r := by_single(i % 2, id)
		println(r.a + r.b)
	}
	eprintln('END single')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN plus')
	for i in 0 .. 4 {
		r := by_plus(i % 2, id)
		println(r.a + r.b)
	}
	eprintln('END plus')
	assert id.a == 'ii' && id.b == 'iii'
	eprintln('BEGIN strings')
	for i in 0 .. 6 {
		n += strings_len(i % 3, id, s)
	}
	eprintln('END strings')
	assert id.a == 'ii' && id.b == 'iii' && s == 'ss'
	eprintln('BEGIN number')
	for i in 0 .. 6 {
		n += number_len(i % 3, id, s)
	}
	eprintln('END number')
	assert id.a == 'ii' && id.b == 'iii' && s == 'ss'
	assert n == 68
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

fn test_autofree_mixed_param_return_string_parts() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mixed_param_return_strings_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mixed_param_return_strings_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['callback', 'field', 'closure', 'generic', 'manualfree', 'tos', 'local_tos',
			'branch', 'nested', 'generic_fn', 'local', 'methods', 'calls', 'reads'] {
			// A leak is acceptable here, but a free of the argument's storage is not.
			allocs, frees := count_allocs_and_frees(region(out.output, name))
			assert frees <= allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_mixed_param_return_borrowed_parts() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mixed_param_return_borrowed_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mixed_param_return_borrowed_parts_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
			'-enable-globals', '-autofree', '-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc',
			'-d', 'trace_vcalloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['global_field', 'global_fields', 'nested_global', 'global_fn', 'global_string',
			'global_local', 'alias_fn', 'alias_method', 'array_alias', 'mixed_local', 'mixed_update',
			'mixed_chain'] {
			// A leak is acceptable here, but a free of storage that is still in use is not.
			allocs, frees := count_allocs_and_frees(region(out.output, name))
			assert allocs > 0, out.output
			assert frees <= allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_mixed_param_return_defaults() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mixed_param_return_defaults_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mixed_param_return_defaults_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
			'-enable-globals', '-autofree', '-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc',
			'-d', 'trace_vcalloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['default_field', 'default_empty', 'default_struct', 'default_fn', 'default_nested',
			'default_embedded', 'default_fixed', 'default_elements', 'default_call', 'alias_literal',
			'alias_nested', 'alias_element', 'plain'] {
			// A leak is acceptable here, but a free of storage that is still in use is not.
			allocs, frees := count_allocs_and_frees(region(out.output, name))
			assert allocs > 0, out.output
			assert frees <= allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_mixed_param_return_unsafe() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mixed_param_return_unsafe_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mixed_param_return_unsafe_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['literal', 'outside', 'match', 'result', 'defer', 'local', 'update', 'branch',
			'field', 'single', 'plus'] {
			// A leak is acceptable here, but a free of storage that is still in use is not.
			allocs, frees := count_allocs_and_frees(region(out.output, name))
			assert allocs > 0, out.output
			assert frees <= allocs, '${jobs} ${name}: ${out.output}'
		}
		for name in ['strings', 'number'] {
			allocs, frees := count_allocs_and_frees(region(out.output, name))
			assert allocs > 0, out.output
			assert frees == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

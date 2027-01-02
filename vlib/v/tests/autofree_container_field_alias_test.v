import os

// Each case has its own types, because one use decides for a whole type.
const decls = 'module main

import os

fn reuse(n int) {
	// This reuses storage that was freed by mistake: a name, or an array of any small size.
	mut other := ["x".repeat(n), "y".repeat(n), "z".repeat(n)]
	for size in 1 .. 16 {
		other << "x".repeat(8 * size)
	}
	assert other.len == 18
}

fn check_number(name string, number int) {
	if number != 7 {
		println("\${name}: freed")
	}
}

fn check(name string, text string, n int) {
	if text != "v".repeat(n) {
		println("\${name}: freed")
	}
}
'

const case_types = '
struct Pos@ {
mut:
	x int = 7
}

struct Item@ {
mut:
	buf  [2]int = [7, 7]!
	pos  Pos@
	name string
}

fn (mut i Item@) free() {
	unsafe { i.name.free() }
}

struct Holder@ {
mut:
	items []Item@
	by    map[string]Item@
}

fn new_holder@(n int) Holder@ {
	return Holder@{
		items: [Item@{ name: "v".repeat(n) }]
		by:    {"a": Item@{ name: "v".repeat(n) }}
	}
}

fn (mut h Holder@) replace(n int) {
	h.items = [Item@{ name: "n".repeat(5) }]
	h.by = {"b": Item@{ name: "n".repeat(5) }}
	reuse(n)
}
'

struct Case {
	name  string
	decls string
	body  string // `h` is a new holder, and `n` the length of the name of each element
}

const replace_in_method = 'fn (mut i Item@) reset(mut h Holder@, n int) string {
	h.replace(n)
	return i.name.clone()
}'

const replace_in_ref_method = 'fn (i &Item@) reset(mut h Holder@, n int) string {
	h.replace(n)
	return i.name.clone()
}'

// These make every type leak, so each of them needs a program of its own.
const alone_cases = ['method in a global', 'global']

const cases = [
	Case{'method of an element', replace_in_method, 'check(name, h.items[0].reset(mut h, n), n)'},
	Case{'method of an element in parentheses', replace_in_method, 'check(name, (h.items[0]).reset(mut h, n), n)'},
	Case{'method of a map value', replace_in_ref_method, 'check(name, h.by["a"].reset(mut h, n), n)'},
	Case{'method of an element in unsafe', replace_in_ref_method, 'check(name, unsafe { h.items[0] }.reset(mut h, n), n)'},
	Case{'element in unsafe as an argument', 'fn reset@(i &Item@, mut h Holder@, n int) string {
	h.replace(n)
	return i.name.clone()
}', 'check(name, reset@(unsafe { h.items[0] }, mut h, n), n)'},
	Case{'method of a plain part', 'fn (mut p Pos@) reset(mut h Holder@, n int) ?int {
	h.replace(n)
	return p.x
}', 'check_number(name, h.items[0].pos.reset(mut h, n) or { 0 })'},
	Case{'mutable loop over a plain part', '', 'for mut b in h.items[0].buf {
		h.replace(n)
		check_number(name, b)
		break
	}'},
	Case{'loop over a part', 'struct Sub@ {
mut:
	name string
	raw  &Pos@ // V does not clone what it points to
}

fn (mut s Sub@) free() {
	unsafe { s.name.free() }
}

struct Row@ {
mut:
	subs []Sub@
	raw  &Pos@
}

fn (mut r Row@) free() {
	unsafe { r.subs.free() }
}

struct Table@ {
mut:
	rows []Row@
}

fn new_sub@(text string, n int) Sub@ {
	return Sub@{ name: text.repeat(n), raw: &Pos@{} }
}

fn new_row@(text string, n int) Row@ {
	return Row@{ subs: [new_sub@(text, n)], raw: &Pos@{} }
}

fn (mut r Row@) replace(n int) {
	r.subs = [new_sub@("n", n)]
}

fn (mut t Table@) replace(n int) {
	t.rows = [new_row@("n", n)]
	reuse(n)
}

fn use_row@(n int) {
	mut row := new_row@("n", n)
	row.replace(n)
}', 'use_row@(n)
	mut t := Table@{ rows: [new_row@("v", n)] }
	for sub in t.rows[0].subs {
		t.replace(n)
		check(name, sub.name, n)
	}'},
	Case{'copied holder', '', 'mut other := Holder@{}
	unsafe { vmemcpy(&other, &h, int(sizeof(Holder@))) }
	h.replace(n)
	check(name, other.items[0].name, n)'},
	Case{'mutable argument', 'fn reset@(mut i Item@, mut h Holder@, n int) string {
	h.replace(n)
	return i.name.clone()
}', 'check(name, reset@(mut h.items[0], mut h, n), n)'},
	Case{'nested field', 'struct Outer@ {
mut:
	h Holder@
}

fn (mut i Item@) reset(mut o Outer@, n int) string {
	o.h.replace(n)
	return i.name.clone()
}', 'mut o := Outer@{ h: new_holder@(n) }
	check(name, (o.h.items[0]).reset(mut o, n), n)'},
	Case{'pointer', '', 'x := unsafe { &(h.items[0]) }
	h.replace(n)
	check(name, x.name, n)'},
	Case{'pointer to a map value', '', 'x := unsafe { &(h.by["a"]) }
	h.replace(n)
	check(name, x.name, n)'},
	Case{'data', '', 'x := unsafe { &Item@(h.items.data) }
	h.replace(n)
	check(name, x.name, n)'},
	Case{'voidptr of data', '', 'p := h.items.data
	h.replace(n)
	check(name, unsafe { &Item@(p) }.name, n)'},
	Case{'number', '', 'p := unsafe { u64(&(h.items[0])) }
	h.replace(n)
	check(name, unsafe { &Item@(voidptr(p)) }.name, n)'},
	Case{'struct with a pointer', 'struct Ref@ {
	item &Item@
}', 'x := Ref@{ item: unsafe { &(h.items[0]) } }
	h.replace(n)
	check(name, x.item.name, n)'},
	Case{'method that keeps its receiver', 'struct Ref@ {
mut:
	item &Item@ = unsafe { nil }
}

fn (i &Item@) keep(mut r Ref@) {
	r.item = unsafe { i }
}', 'mut x := Ref@{}
	h.items[0].keep(mut x)
	h.replace(n)
	check(name, x.item.name, n)'},
	Case{'array of pointers', '', 'mut x := []&Item@{}
	x << unsafe { &(h.items[0]) }
	h.replace(n)
	check(name, x[0].name, n)'},
	Case{'mutable loop variable', '', 'mut x := []&Item@{}
	for mut item in h.items {
		x << item
	}
	h.replace(n)
	check(name, x[0].name, n)'},
	Case{'returned pointer', 'fn (h &Holder@) first() ?&Item@ {
	return unsafe { &(h.items[0]) }
}', 'x := h.first() or { return }
	h.replace(n)
	check(name, x.name, n)'},
	Case{'closure', '', 'x := unsafe { &(h.items[0]) }
	f := fn [x, name, n] () {
		check(name, x.name, n)
	}
	h.replace(n)
	f()'},
	Case{'closure that replaces the field', 'fn (i &Item@) reset(f fn ()) string {
	f()
	return i.name.clone()
}', 'mut p := &Holder@{ items: [Item@{ name: "v".repeat(n) }] }
	f := fn [mut p, n] () {
		p.replace(n)
	}
	check(name, p.items[0].reset(f), n)'},
	Case{'method in a global', '__global replace_global@ fn (int)

fn (i Item@) reset(n int) string {
	replace_global@(n)
	return i.name.clone()
}', 'mut p := &Holder@{ items: [Item@{ name: "v".repeat(n) }] }
	replace_global@ = unsafe { p.replace }
	check(name, p.items[0].reset(n), n)'},
	Case{'global', '__global holder@ voidptr

fn (i &Item@) reset(n int) string {
	mut p := unsafe { &Holder@(holder@) }
	p.replace(n)
	return i.name.clone()
}', 'mut p := &Holder@{ items: [Item@{ name: "v".repeat(n) }] }
	holder@ = voidptr(p)
	check(name, p.items[0].reset(n), n)'},
	// A guard: no version of the compiler is known to fail this one.
	Case{'constant', 'const holder@ = &Holder@{}

fn (i &Item@) reset(n int) string {
	mut p := unsafe { holder@ }
	p.replace(n)
	return i.name.clone()
}', 'mut p := unsafe { holder@ }
	p.items = [Item@{ name: "v".repeat(n) }]
	check(name, p.items[0].reset(n), n)'},
	Case{'error', 'struct Error@ {
	Error
	item &Item@
}

fn (e Error@) msg() string {
	return e.item.name.clone()
}

fn fail@(h &Holder@) ! {
	return Error@{ item: unsafe { &(h.items[0]) } }
}', 'fail@(&h) or {
		h.replace(n)
		check(name, err.msg(), n)
	}'},
]

// Nothing shares the elements of these types, so each new value must free the previous one. This
// also shows that no case makes all types leak.
const freed_types = '
__global control_frees int
__global direct_frees int

struct Control {
mut:
	name string
}

fn (mut c Control) free() {
	unsafe { c.name.free() }
	control_frees++
}

struct ControlHolder {
mut:
	items []Control
	by    map[string]Control
}

struct Direct {
mut:
	name string
}

fn (mut d Direct) free() {
	unsafe { d.name.free() }
	direct_frees++
}

fn (d &Direct) size() int {
	return d.name.len
}

struct DirectHolder {
mut:
	one Direct
	all []Direct
}

fn check_frees(n int) {
	mut c := ControlHolder{
		items: [Control{"c".repeat(n)}]
		by:    {"a": Control{"c".repeat(n)}}
	}
	mut d := DirectHolder{
		one: Direct{"d".repeat(n)}
		all: [Direct{"d".repeat(n)}]
	}
	mut size := 0
	for _ in 0 .. 3 {
		c.items = [Control{"c".repeat(n)}]
		c.by = {"a": Control{"c".repeat(n)}}
		// A method of an element of another field does not keep `one` from being freed.
		d.one = Direct{"d".repeat(n)}
		size += d.all[0].size()
	}
	// `free` gets a `voidptr`, but does not keep it.
	heap := &ControlHolder{}
	unsafe { free(heap) }
	println("frees: \${control_frees} \${direct_frees}, size: \${size / n}")
}
'

fn run_cases(path string, selected []int, extra_decls string, extra_call string) string {
	mut source := decls + extra_decls
	mut calls := extra_call
	for i in selected {
		c := cases[i]
		text := '${case_types}\n${c.decls}\n
fn check@(name string, n int) {
	mut h := new_holder@(n)
	${c.body}
}
'
		source += text.replace('@', i.str())
		calls += '\tcheck${i}("${c.name}", n)\n'
	}
	source += '\nfn main() {\n\tn := os.args.len + 40\n${calls}\tprintln("done")\n}\n'
	os.write_file(path, source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-enable-globals', '-autofree',
		'-gc', 'none', 'run', path])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().ends_with('done'), out.output
	// A warning can quote the source, which has the text too.
	assert !out.output.split_into_lines().any(it.ends_with(': freed')), out.output
	return out.output
}

// A new value of an array or map field must not free the previous elements while the program can
// still use one of them.
fn test_autofree_container_field_alias() {
	root := os.join_path(os.vtmp_dir(), 'autofree_container_field_alias_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	shared_program := []int{len: cases.len, init: index}.filter(cases[it].name !in alone_cases)
	output := run_cases(path, shared_program, freed_types, '\tcheck_frees(n)\n')
	assert output.contains('frees: 6 3, size: 3'), output
	for i, c in cases {
		if c.name in alone_cases { run_cases(path, [i], '', '') }
	}
}

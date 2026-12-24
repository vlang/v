import os

// With -autofree, assigning to a field whose struct type declares its own `free`
// frees the previous value, as an assignment to a local does.
const autofree_custom_drop_field_assign_source = "module main

union Inner {
mut:
	n i64
	s string
}

// A value with its own destructor, like a tagged union of a number or a string.
struct Value {
	is_text bool
	v       Inner
}

fn text(s string) Value {
	return Value{
		is_text: true
		v:       Inner{
			s: s
		}
	}
}

fn (v Value) clone() Value {
	if v.is_text {
		return text(unsafe { v.v.s }.clone())
	}
	return v
}

@[unsafe]
fn (mut v Value) free() {
	if v.is_text {
		unsafe { v.v.s.free() }
	}
}

struct Slot {
mut:
	value Value
}

struct Pair {
mut:
	prev    Value
	current Value
}

fn (mut p Pair) next(n int) {
	p.prev = p.current
	p.current = text('t'.repeat(n))
}

fn eval(mut slot Slot, n int) int {
	value := text('x'.repeat(n))
	previous := slot.value
	slot.value = value
	result := unsafe { slot.value.v.s }.len
	slot.value = previous
	return result
}

fn moves() int {
	mut p := Pair{}
	for i in 0 .. 3 {
		p.next(i + 1)
	}
	assert unsafe { p.current.v.s } == 'ttt'
	assert unsafe { p.prev.v.s } == 'tt'
	return unsafe { p.current.v.s }.len
}

fn main() {
	mut slot := &Slot{}
	mut n := 0
	eprintln('BEGIN slot')
	for i in 0 .. 3 {
		n += eval(mut slot, i + 1)
	}
	eprintln('END slot')
	eprintln('BEGIN move')
	n += moves()
	eprintln('END move')
	assert n == 9
	assert !slot.value.is_text
	println(n)
	println('ok')
}
"

// The previous value of a field is not freed when the program may still use it, or has
// already freed it: the assignment leaks it instead. The decision is made by type, so each
// case has its own types.
const autofree_custom_drop_field_shared_source = "module main

fn text(c string) string {
	return c.repeat(20)
}

interface Getter {
	get() int
}

struct Boxed {
mut:
	s string
}

@[unsafe]
fn (mut b Boxed) free() {
	unsafe { b.s.free() }
}

struct BoxedSlot {
mut:
	value Boxed
	arr   []Boxed
	m     map[string]Boxed
}

fn (s BoxedSlot) get() int {
	return s.arr.len
}

// The slot is also converted to an interface, so its elements are not cloned.
fn converted() {
	mut s := BoxedSlot{
		value: Boxed{text('q')}
	}
	s.arr << Boxed{text('a')}
	s.arr << Boxed{text('b')}
	i := Getter(s)
	assert i.get() == 2
	s.value = s.arr[0]
	s.value = Boxed{text('g')}
	assert s.arr[0].s == text('a')
	assert s.value.s == text('g')
	s.value = s.m['zz'] or { s.arr[1] }
	s.value = Boxed{text('h')}
	assert s.arr[1].s == text('b')
	assert s.value.s == text('h')
}

struct Sent {
mut:
	s string
}

@[unsafe]
fn (mut b Sent) free() {
	unsafe { b.s.free() }
}

struct SentSlot {
mut:
	value Sent
}

fn send(ch chan Sent, slot &SentSlot) {
	ch <- slot.value
}

fn sent() {
	mut s := SentSlot{
		value: Sent{text('q')}
	}
	ch := chan Sent{cap: 2}
	ch <- s.value
	s.value = Sent{text('d')}
	first := <-ch
	assert first.s == text('q')
	send(ch, &s)
	s.value = Sent{text('e')}
	second := <-ch
	assert second.s == text('d')
	assert s.value.s == text('e')
}

struct Raw {
mut:
	p &u8 = unsafe { nil }
}

fn new_raw(c u8) Raw {
	unsafe {
		mut p := malloc(8)
		p[0] = c
		return Raw{
			p: p
		}
	}
}

@[unsafe]
fn (mut r Raw) free() {
	unsafe { free(r.p) }
}

struct Owner {
mut:
	r Raw
}

fn (mut o Owner) reset(c u8) {
	unsafe { o.r.free() }
	o.r = new_raw(c)
}

fn (mut o Owner) close() {
	unsafe { o.r.free() }
}

fn (mut o Owner) open(c u8) {
	o.r = new_raw(c)
}

fn freed_by_hand() {
	mut o := Owner{
		r: new_raw(1)
	}
	o.reset(2)
	o.reset(3)
	o.close()
	o.open(4)
	assert unsafe { o.r.p[0] } == 4
}

struct Item {
mut:
	p &u8 = unsafe { nil }
}

@[unsafe]
fn (mut i Item) free() {
	unsafe { free(i.p) }
}

struct Cell[T] {
mut:
	value T
}

fn (mut c Cell[T]) reset(value T) {
	unsafe { c.value.free() }
	c.value = value
}

fn freed_in_generic() {
	mut c := Cell[Item]{
		value: Item{
			p: unsafe { malloc(8) }
		}
	}
	c.reset(Item{ p: unsafe { malloc(8) } })
	unsafe {
		c.value.p[0] = 5
		assert c.value.p[0] == 5
	}
}

struct Read {
mut:
	s string
}

@[unsafe]
fn (mut b Read) free() {
	unsafe { b.s.free() }
}

struct ReadSlot {
mut:
	value Read
}

fn read_in_unsafe() {
	mut s := ReadSlot{
		value: Read{text('q')}
	}
	old := unsafe { s.value }
	s.value = Read{text('d')}
	assert old.s == text('q')
	assert s.value.s == text('d')
}

fn main() {
	eprintln('BEGIN converted')
	converted()
	eprintln('END converted')
	eprintln('BEGIN sent')
	sent()
	eprintln('END sent')
	eprintln('BEGIN freed_by_hand')
	freed_by_hand()
	eprintln('END freed_by_hand')
	eprintln('BEGIN freed_in_generic')
	freed_in_generic()
	eprintln('END freed_in_generic')
	eprintln('BEGIN read_in_unsafe')
	read_in_unsafe()
	eprintln('END read_in_unsafe')
	println('ok')
}
"

// A field whose value is zero holds nothing, and its destructor need not accept that.
const autofree_custom_drop_zero_field_source = "module main

struct Header {
mut:
	refs  int
	value int
}

struct Rc {
mut:
	h &Header = unsafe { nil }
}

@[unsafe]
fn (mut r Rc) free() {
	unsafe {
		r.h.refs--
		if r.h.refs == 0 {
			free(r.h)
		}
	}
}

fn new_rc(value int) Rc {
	return Rc{
		h: &Header{
			refs:  1
			value: value
		}
	}
}

struct RcOwner {
mut:
	a Rc
}

fn main() {
	eprintln('BEGIN zero')
	{
		mut x := RcOwner{}
		x.a = new_rc(5)
		assert x.a.h.value == 5
		x.a = new_rc(6)
		assert x.a.h.value == 6
	}
	eprintln('END zero')
	println('ok')
}
"

fn count_allocations(output string) int {
	return output.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
}

fn run_traced(source string) os.Result {
	return os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
		source])
}

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_custom_drop_field_assign() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_drop_field_assign_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_drop_field_assign_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := run_traced(source)
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['slot', 'move'] {
			r := region(out.output, name)
			allocs := count_allocations(r)
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_custom_drop_field_assign_keeps_shared_values() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_drop_field_shared_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_drop_field_shared_source) or { panic(err) }
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		asan := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source])
		assert asan.exit_code == 0, asan.output
	}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := run_traced(source)
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['converted', 'sent', 'freed_by_hand', 'freed_in_generic', 'read_in_unsafe'] {
			r := region(out.output, name)
			allocs := count_allocations(r)
			assert allocs > 0, out.output
			assert r.count('free ptr:') <= allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_custom_drop_field_assign_skips_zero_value() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_drop_field_zero_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_drop_zero_field_source) or { panic(err) }
	out := run_traced(source)
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
	r := region(out.output, 'zero')
	assert count_allocations(r) == 2, out.output
	assert r.count('free ptr:') == 2, out.output
}

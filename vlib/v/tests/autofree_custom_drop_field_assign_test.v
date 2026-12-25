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

// Copies that are clones do not keep the previous value from being freed.
const autofree_custom_drop_field_cloned_source = "module main

struct Buf {
mut:
	s string
}

@[unsafe]
fn (mut b Buf) free() {
	unsafe { b.s.free() }
}

struct Slot {
mut:
	value Buf
}

fn (s &Slot) get() Buf {
	return s.value
}

fn (mut s Slot) set(b Buf) {
	s.value = b
}

fn copies() {
	mut s := Slot{
		value: Buf{'q'.repeat(20)}
	}
	x := s.value
	y := s.get()
	s.value = Buf{'a'.repeat(20)}
	s.set(y)
	s.value = Buf{'b'.repeat(20)}
	s.value.s = x.s
	assert x.s == 'q'.repeat(20)
	assert y.s == x.s
	assert s.value.s == x.s
}

fn main() {
	eprintln('BEGIN copies')
	copies()
	eprintln('END copies')
	println('ok')
}
"

// These copy a field or a part of it without a clone, or replace the field while the copy is
// in use. Each case has its own types, since one blocked type would hide another case.
const autofree_custom_drop_field_copied_source = "module main

fn text(c string) string {
	return c.repeat(20)
}

struct MultiDeclBuf {
mut:
	s string
}

fn new_multi_decl_buf(c string) MultiDeclBuf {
	return MultiDeclBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b MultiDeclBuf) free() {
	unsafe { b.s.free() }
}

struct MultiDeclSlot {
mut:
	value MultiDeclBuf
	other MultiDeclBuf
}

fn new_multi_decl_slot() MultiDeclSlot {
	return MultiDeclSlot{
		value: new_multi_decl_buf('q')
		other: new_multi_decl_buf('o')
	}
}

fn multi_decl() {
	mut s := new_multi_decl_slot()
	a, b := s.value, 1
	s.value = new_multi_decl_buf('z')
	assert a.s == text('q')
	assert b == 1
}

struct MultiDeclPartBuf {
mut:
	s string
}

fn new_multi_decl_part_buf(c string) MultiDeclPartBuf {
	return MultiDeclPartBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b MultiDeclPartBuf) free() {
	unsafe { b.s.free() }
}

struct MultiDeclPartSlot {
mut:
	value MultiDeclPartBuf
	other MultiDeclPartBuf
}

fn new_multi_decl_part_slot() MultiDeclPartSlot {
	return MultiDeclPartSlot{
		value: new_multi_decl_part_buf('q')
		other: new_multi_decl_part_buf('o')
	}
}

fn multi_decl_part() {
	mut s := new_multi_decl_part_slot()
	a, b := s.value.s, 1
	s.value = new_multi_decl_part_buf('z')
	assert a == text('q')
	assert b == 1
}

struct MultiAssignBuf {
mut:
	s string
}

fn new_multi_assign_buf(c string) MultiAssignBuf {
	return MultiAssignBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b MultiAssignBuf) free() {
	unsafe { b.s.free() }
}

struct MultiAssignSlot {
mut:
	value MultiAssignBuf
	other MultiAssignBuf
}

fn new_multi_assign_slot() MultiAssignSlot {
	return MultiAssignSlot{
		value: new_multi_assign_buf('q')
		other: new_multi_assign_buf('o')
	}
}

fn multi_assign() {
	mut s := new_multi_assign_slot()
	mut x := new_multi_assign_buf('x')
	mut n := 0
	x, n = s.value, 2
	s.value = new_multi_assign_buf('z')
	assert x.s == text('q')
	assert n == 2
}

struct UpdateBuf {
mut:
	s string
}

fn new_update_buf(c string) UpdateBuf {
	return UpdateBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b UpdateBuf) free() {
	unsafe { b.s.free() }
}

struct UpdateSlot {
mut:
	value UpdateBuf
	other UpdateBuf
}

fn new_update_slot() UpdateSlot {
	return UpdateSlot{
		value: new_update_buf('q')
		other: new_update_buf('o')
	}
}

fn update() {
	mut s := new_update_slot()
	t := UpdateSlot{
		...s
	}
	s.value = new_update_buf('z')
	assert t.value.s == text('q')
}

struct UpdateOtherBuf {
mut:
	s string
}

fn new_update_other_buf(c string) UpdateOtherBuf {
	return UpdateOtherBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b UpdateOtherBuf) free() {
	unsafe { b.s.free() }
}

struct UpdateOtherSlot {
mut:
	value UpdateOtherBuf
	other UpdateOtherBuf
}

fn new_update_other_slot() UpdateOtherSlot {
	return UpdateOtherSlot{
		value: new_update_other_buf('q')
		other: new_update_other_buf('o')
	}
}

fn update_other() {
	mut s := new_update_other_slot()
	t := UpdateOtherSlot{
		...s
		other: new_update_other_buf('t')
	}
	s.value = new_update_other_buf('z')
	assert t.value.s == text('q')
}

struct UpdateRefBuf {
mut:
	s string
}

fn new_update_ref_buf(c string) UpdateRefBuf {
	return UpdateRefBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b UpdateRefBuf) free() {
	unsafe { b.s.free() }
}

struct UpdateRefSlot {
mut:
	value UpdateRefBuf
	other UpdateRefBuf
}

fn new_update_ref_slot() UpdateRefSlot {
	return UpdateRefSlot{
		value: new_update_ref_buf('q')
		other: new_update_ref_buf('o')
	}
}

fn update_ref() {
	mut s := new_update_ref_slot()
	t := &UpdateRefSlot{
		...s
		other: new_update_ref_buf('t')
	}
	s.value = new_update_ref_buf('z')
	assert t.value.s == text('q')
}

struct HeapLiteralBuf {
mut:
	s string
}

fn new_heap_literal_buf(c string) HeapLiteralBuf {
	return HeapLiteralBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b HeapLiteralBuf) free() {
	unsafe { b.s.free() }
}

struct HeapLiteralSlot {
mut:
	value HeapLiteralBuf
	other HeapLiteralBuf
}

fn new_heap_literal_slot() HeapLiteralSlot {
	return HeapLiteralSlot{
		value: new_heap_literal_buf('q')
		other: new_heap_literal_buf('o')
	}
}

fn heap_literal() {
	s := new_heap_literal_slot()
	mut h := &HeapLiteralSlot{
		value: s.value
	}
	h.value = new_heap_literal_buf('z')
	assert s.value.s == text('q')
}

struct HeapCopyBuf {
mut:
	s string
}

fn new_heap_copy_buf(c string) HeapCopyBuf {
	return HeapCopyBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b HeapCopyBuf) free() {
	unsafe { b.s.free() }
}

struct HeapCopySlot {
mut:
	value HeapCopyBuf
	other HeapCopyBuf
}

fn new_heap_copy_slot() HeapCopySlot {
	return HeapCopySlot{
		value: new_heap_copy_buf('q')
		other: new_heap_copy_buf('o')
	}
}

fn heap_copy() {
	mut h := &HeapCopySlot{
		value: new_heap_copy_buf('h')
	}
	h2 := &HeapCopySlot{
		value: h.value
	}
	h.value = new_heap_copy_buf('z')
	assert h2.value.s == text('h')
}

struct HeapStringBuf {
mut:
	s string
}

fn new_heap_string_buf(c string) HeapStringBuf {
	return HeapStringBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b HeapStringBuf) free() {
	unsafe { b.s.free() }
}

struct HeapStringSlot {
mut:
	value HeapStringBuf
	other HeapStringBuf
}

fn new_heap_string_slot() HeapStringSlot {
	return HeapStringSlot{
		value: new_heap_string_buf('q')
		other: new_heap_string_buf('o')
	}
}

fn heap_string() {
	x := text('x')
	mut h := &HeapStringSlot{
		value: HeapStringBuf{x}
	}
	h.value = new_heap_string_buf('z')
	assert x == text('x')
}

struct NestedLiteralBuf {
mut:
	s string
}

fn new_nested_literal_buf(c string) NestedLiteralBuf {
	return NestedLiteralBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b NestedLiteralBuf) free() {
	unsafe { b.s.free() }
}

struct NestedLiteralSlot {
mut:
	value NestedLiteralBuf
	other NestedLiteralBuf
}

fn new_nested_literal_slot() NestedLiteralSlot {
	return NestedLiteralSlot{
		value: new_nested_literal_buf('q')
		other: new_nested_literal_buf('o')
	}
}

struct WrapNestedLiteralSlot {
	inner NestedLiteralSlot
	p     &NestedLiteralSlot
}

fn nested_literal() {
	mut s := new_nested_literal_slot()
	w := WrapNestedLiteralSlot{
		inner: s
		p:     &NestedLiteralSlot{
			value: s.value
		}
	}
	s.value = new_nested_literal_buf('z')
	assert w.inner.value.s == text('q')
	assert w.p.value.s == text('q')
}

struct VariadicBuf {
mut:
	s string
}

fn new_variadic_buf(c string) VariadicBuf {
	return VariadicBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b VariadicBuf) free() {
	unsafe { b.s.free() }
}

struct VariadicSlot {
mut:
	value VariadicBuf
	other VariadicBuf
}

fn new_variadic_slot() VariadicSlot {
	return VariadicSlot{
		value: new_variadic_buf('q')
		other: new_variadic_buf('o')
	}
}

fn list_variadic_buf(b ...VariadicBuf) []VariadicBuf {
	return b
}

fn variadic() {
	mut s := new_variadic_slot()
	x := list_variadic_buf(s.value, s.other)
	s.value = new_variadic_buf('z')
	assert x[0].s == text('q')
}

struct GenericGetBuf {
mut:
	s string
}

fn new_generic_get_buf(c string) GenericGetBuf {
	return GenericGetBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b GenericGetBuf) free() {
	unsafe { b.s.free() }
}

struct GenericGetSlot {
mut:
	value GenericGetBuf
	other GenericGetBuf
}

fn new_generic_get_slot() GenericGetSlot {
	return GenericGetSlot{
		value: new_generic_get_buf('q')
		other: new_generic_get_buf('o')
	}
}

struct GetGenericGetSlot[T] {
mut:
	v T
}

fn (g GetGenericGetSlot[T]) take() T {
	return g.v
}

fn generic_get() {
	mut g := GetGenericGetSlot[GenericGetBuf]{
		v: new_generic_get_buf('g')
	}
	x := g.take()
	g.v = new_generic_get_buf('y')
	assert x.s == text('g')
}

struct GenericSetBuf {
mut:
	s string
}

fn new_generic_set_buf(c string) GenericSetBuf {
	return GenericSetBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b GenericSetBuf) free() {
	unsafe { b.s.free() }
}

struct GenericSetSlot {
mut:
	value GenericSetBuf
	other GenericSetBuf
}

fn new_generic_set_slot() GenericSetSlot {
	return GenericSetSlot{
		value: new_generic_set_buf('q')
		other: new_generic_set_buf('o')
	}
}

struct SetGenericSetSlot[T] {
mut:
	v T
}

fn (mut g SetGenericSetSlot[T]) put(v T) {
	g.v = v
}

fn generic_set() {
	mut g := SetGenericSetSlot[GenericSetBuf]{
		v: new_generic_set_buf('g')
	}
	x := new_generic_set_buf('x')
	g.put(x)
	g.v = new_generic_set_buf('w')
	assert x.s == text('x')
}

struct GenericPushBuf {
mut:
	s string
}

fn new_generic_push_buf(c string) GenericPushBuf {
	return GenericPushBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b GenericPushBuf) free() {
	unsafe { b.s.free() }
}

struct GenericPushSlot {
mut:
	value GenericPushBuf
	other GenericPushBuf
}

fn new_generic_push_slot() GenericPushSlot {
	return GenericPushSlot{
		value: new_generic_push_buf('q')
		other: new_generic_push_buf('o')
	}
}

fn push_generic_push_buf[T](mut a []T, v T) {
	a << v
}

fn generic_push() {
	mut s := new_generic_push_slot()
	mut a := []GenericPushBuf{}
	push_generic_push_buf(mut a, s.value)
	s.value = new_generic_push_buf('z')
	assert a[0].s == text('q')
}

struct GenericFirstBuf {
mut:
	s string
}

fn new_generic_first_buf(c string) GenericFirstBuf {
	return GenericFirstBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b GenericFirstBuf) free() {
	unsafe { b.s.free() }
}

struct GenericFirstSlot {
mut:
	value GenericFirstBuf
	other GenericFirstBuf
}

fn new_generic_first_slot() GenericFirstSlot {
	return GenericFirstSlot{
		value: new_generic_first_buf('q')
		other: new_generic_first_buf('o')
	}
}

fn first_generic_first_buf[T](a []T) T {
	return a[0]
}

fn generic_first() {
	mut s := new_generic_first_slot()
	a := [new_generic_first_buf('a')]
	s.value = first_generic_first_buf(a)
	s.value = new_generic_first_buf('z')
	assert a[0].s == text('a')
}

struct FnValueBuf {
mut:
	s string
}

fn new_fn_value_buf(c string) FnValueBuf {
	return FnValueBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b FnValueBuf) free() {
	unsafe { b.s.free() }
}

struct FnValueSlot {
mut:
	value FnValueBuf
	other FnValueBuf
}

fn new_fn_value_slot() FnValueSlot {
	return FnValueSlot{
		value: new_fn_value_buf('q')
		other: new_fn_value_buf('o')
	}
}

type FnFnValueBuf = fn (b FnValueBuf) FnValueBuf

fn same_fn_value_buf(b FnValueBuf) FnValueBuf {
	return b
}

fn call_fn_value_buf(f FnFnValueBuf, b FnValueBuf) FnValueBuf {
	return f(b)
}

fn fn_value() {
	mut s := new_fn_value_slot()
	x := call_fn_value_buf(same_fn_value_buf, s.value)
	s.value = new_fn_value_buf('z')
	assert x.s == text('q')
}

struct ReplacedInCallBuf {
mut:
	s string
}

fn new_replaced_in_call_buf(c string) ReplacedInCallBuf {
	return ReplacedInCallBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b ReplacedInCallBuf) free() {
	unsafe { b.s.free() }
}

struct ReplacedInCallSlot {
mut:
	value ReplacedInCallBuf
	other ReplacedInCallBuf
}

fn new_replaced_in_call_slot() ReplacedInCallSlot {
	return ReplacedInCallSlot{
		value: new_replaced_in_call_buf('q')
		other: new_replaced_in_call_buf('o')
	}
}

fn (mut s ReplacedInCallSlot) put(b ReplacedInCallBuf) string {
	s.value = new_replaced_in_call_buf('z')
	return b.s + '!'
}

fn replaced_in_call() {
	mut s := new_replaced_in_call_slot()
	assert s.put(s.value) == text('q') + '!'
}

struct ReplacedInOperandBuf {
mut:
	s string
}

fn new_replaced_in_operand_buf(c string) ReplacedInOperandBuf {
	return ReplacedInOperandBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b ReplacedInOperandBuf) free() {
	unsafe { b.s.free() }
}

struct ReplacedInOperandSlot {
mut:
	value ReplacedInOperandBuf
	other ReplacedInOperandBuf
}

fn new_replaced_in_operand_slot() ReplacedInOperandSlot {
	return ReplacedInOperandSlot{
		value: new_replaced_in_operand_buf('q')
		other: new_replaced_in_operand_buf('o')
	}
}

fn (mut s ReplacedInOperandSlot) next() string {
	s.value = new_replaced_in_operand_buf('z')
	return '!'
}

fn replaced_in_operand() {
	mut s := new_replaced_in_operand_slot()
	assert s.value.s + s.next() == text('q') + '!'
}

struct LoopBuf {
mut:
	s string
}

fn new_loop_buf(c string) LoopBuf {
	return LoopBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b LoopBuf) free() {
	unsafe { b.s.free() }
}

struct LoopSlot {
mut:
	value LoopBuf
	other LoopBuf
}

fn new_loop_slot() LoopSlot {
	return LoopSlot{
		value: new_loop_buf('q')
		other: new_loop_buf('o')
	}
}

fn loop() {
	mut l := [new_loop_slot()]
	for x in l {
		l[0].value = new_loop_buf('z')
		assert x.value.s == text('q')
	}
}

struct ArrayMethodsBuf {
mut:
	s string
}

fn new_array_methods_buf(c string) ArrayMethodsBuf {
	return ArrayMethodsBuf{
		s: text(c)
	}
}

@[unsafe]
fn (mut b ArrayMethodsBuf) free() {
	unsafe { b.s.free() }
}

struct ArrayMethodsSlot {
mut:
	value ArrayMethodsBuf
	other ArrayMethodsBuf
}

fn new_array_methods_slot() ArrayMethodsSlot {
	return ArrayMethodsSlot{
		value: new_array_methods_buf('q')
		other: new_array_methods_buf('o')
	}
}

fn array_methods() {
	mut s := new_array_methods_slot()
	mut a := []ArrayMethodsBuf{}
	a.insert(0, s.value)
	s.value = new_array_methods_buf('z')
	assert a[0].s == text('q')
}

fn main() {
	multi_decl()
	multi_decl_part()
	multi_assign()
	update()
	update_other()
	update_ref()
	heap_literal()
	heap_copy()
	heap_string()
	nested_literal()
	variadic()
	generic_get()
	generic_set()
	generic_push()
	generic_first()
	fn_value()
	replaced_in_call()
	replaced_in_operand()
	loop()
	array_methods()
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

// Only a field of a heap object has a value of the type, so no other code needs its
// destructor.
const autofree_custom_drop_heap_owner_source = "module main

struct Buf {
mut:
	s string
}

@[unsafe]
fn (mut b Buf) free() {
	unsafe { b.s.free() }
}

struct Page {
mut:
	buf Buf
}

fn (mut p Page) set(c string) {
	p.buf = Buf{
		s: c.repeat(20)
	}
}

struct MadeBuf {
mut:
	s string
}

@[unsafe]
fn (mut b MadeBuf) free() {
	unsafe { b.s.free() }
}

@[heap]
struct MadePage {
mut:
	buf MadeBuf
}

// made_text keeps the compiler from folding the text into a literal, which nothing frees.
fn made_text(c string) string {
	return c.repeat(20)
}

fn new_page() &MadePage {
	return &MadePage{}
}

struct RawBuf {
mut:
	p &u8 = unsafe { nil }
	n int
}

@[unsafe]
fn (mut b RawBuf) free() {
	unsafe { free(b.p) }
}

struct RawPage {
mut:
	buf RawBuf
}

fn main() {
	mut p := &Page{}
	mut m := new_page()
	mut r := &RawPage{}
	eprintln('BEGIN heap')
	p.set('a')
	p.set('b')
	eprintln('END heap')
	eprintln('BEGIN made')
	m.buf = MadeBuf{
		s: made_text('a')
	}
	m.buf = MadeBuf{
		s: made_text('b')
	}
	eprintln('END made')
	eprintln('BEGIN raw')
	for i in 0 .. 2 {
		q := unsafe { malloc(20) }
		r.buf = RawBuf{
			p: q
			n: i
		}
	}
	eprintln('END raw')
	assert p.buf.s == 'b'.repeat(20)
	assert m.buf.s == 'b'.repeat(20)
	assert r.buf.n == 1
	println('ok')
}
"

// These share storage with a constant through a field default, or with a local pointer. Each
// case has its own types.
const autofree_custom_drop_field_default_source = "module main

struct B0 {
mut:
	s string
}

fn new_b0(c string) B0 {
	return B0{
		s: c.repeat(20)
	}
}

fn (b &B0) clone() B0 {
	return B0{
		s: b.s.clone()
	}
}

@[unsafe]
fn (mut b B0) free() {
	unsafe { b.s.free() }
}

const shared0 = new_b0('c')

struct D0 {
mut:
	v B0 = shared0
	n int
}

fn default_literal() {
	mut d := D0{}
	d.v = new_b0('1')
	assert d.v.s == '1'.repeat(20)
	assert shared0.s == 'c'.repeat(20)
}

struct B1 {
mut:
	s string
}

fn new_b1(c string) B1 {
	return B1{
		s: c.repeat(20)
	}
}

fn (b &B1) clone() B1 {
	return B1{
		s: b.s.clone()
	}
}

@[unsafe]
fn (mut b B1) free() {
	unsafe { b.s.free() }
}

const shared1 = new_b1('c')

struct D1 {
mut:
	v B1 = shared1
	n int
}

fn default_literal_with_field() {
	mut d := D1{
		n: 1
	}
	d.v = new_b1('1')
	assert d.v.s == '1'.repeat(20)
	assert shared1.s == 'c'.repeat(20)
}

struct B2 {
mut:
	s string
}

fn new_b2(c string) B2 {
	return B2{
		s: c.repeat(20)
	}
}

fn (b &B2) clone() B2 {
	return B2{
		s: b.s.clone()
	}
}

@[unsafe]
fn (mut b B2) free() {
	unsafe { b.s.free() }
}

const shared2 = new_b2('c')

struct D2 {
mut:
	v B2 = shared2
	n int
}

fn default_array_len() {
	mut d := []D2{len: 1}
	d[0].v = new_b2('1')
	assert d[0].v.s == '1'.repeat(20)
	assert shared2.s == 'c'.repeat(20)
}

struct B3 {
mut:
	s string
}

fn new_b3(c string) B3 {
	return B3{
		s: c.repeat(20)
	}
}

fn (b &B3) clone() B3 {
	return B3{
		s: b.s.clone()
	}
}

@[unsafe]
fn (mut b B3) free() {
	unsafe { b.s.free() }
}

const shared3 = new_b3('c')

struct D3 {
mut:
	v B3 = shared3
	n int
}

struct Outer3 {
mut:
	d D3
}

fn default_nested() {
	mut o := Outer3{}
	o.d.v = new_b3('1')
	assert o.d.v.s == '1'.repeat(20)
	assert shared3.s == 'c'.repeat(20)
}

struct B5 {
mut:
	s string
}

fn new_b5(c string) B5 {
	return B5{
		s: c.repeat(20)
	}
}

fn (b &B5) clone() B5 {
	return B5{
		s: b.s.clone()
	}
}

@[unsafe]
fn (mut b B5) free() {
	unsafe { b.s.free() }
}

const shared5 = new_b5('c')

struct D5 {
mut:
	v B5 = shared5
	n int
}

fn default_heap() {
	mut d := &D5{}
	d.v = new_b5('1')
	assert d.v.s == '1'.repeat(20)
	assert shared5.s == 'c'.repeat(20)
}

const shared_text = 'k'.repeat(20)

struct TextOwner {
mut:
	s string = shared_text
	n int
}

@[unsafe]
fn (mut t TextOwner) free() {
	unsafe { t.s.free() }
}

struct TextSlot {
mut:
	t TextOwner
}

fn default_in_destroyed_type() {
	mut o := &TextSlot{}
	for i in 0 .. 3 {
		o.t = TextOwner{
			n: i
		}
	}
	assert o.t.n == 2
	assert shared_text == 'k'.repeat(20)
}

struct RawReused {
mut:
	p &u8 = unsafe { nil }
	n int
}

@[unsafe]
fn (mut r RawReused) free() {
	unsafe { free(r.p) }
}

struct RawSlotReused {
mut:
	r RawReused
}

fn raw_reused() {
	p := unsafe { malloc(20) }
	mut o := RawSlotReused{}
	for i in 0 .. 1 {
		o.r = RawReused{
			p: p
			n: i
		}
	}
	o.r = RawReused{
		p: p
		n: 2
	}
	assert o.r.n == 2
}

struct RawAlias {
mut:
	p &u8 = unsafe { nil }
	n int
}

@[unsafe]
fn (mut r RawAlias) free() {
	unsafe { free(r.p) }
}

struct RawSlotAlias {
mut:
	r RawAlias
}

fn raw_alias() {
	p := unsafe { malloc(20) }
	q := p
	mut o := RawSlotAlias{}
	o.r = RawAlias{
		p: q
		n: 1
	}
	o.r = RawAlias{
		p: unsafe { &u8(p) }
		n: 2
	}
	assert o.r.n == 2
}

fn main() {
	// A second run would free a constant again.
	for _ in 0 .. 2 {
		default_literal()
		default_literal_with_field()
		default_array_len()
		default_nested()
		default_heap()
		default_in_destroyed_type()
		raw_reused()
		raw_alias()
	}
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

fn test_autofree_custom_drop_field_assign_keeps_copied_values() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_drop_field_copied_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_drop_field_copied_source) or { panic(err) }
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

fn test_autofree_custom_drop_field_assign_frees_after_clones() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_drop_field_cloned_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_drop_field_cloned_source) or { panic(err) }
	out := run_traced(source)
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
	r := region(out.output, 'copies')
	allocs := count_allocations(r)
	assert allocs > 0, out.output
	assert r.count('free ptr:') == allocs, out.output
}

fn test_autofree_custom_drop_field_assign_keeps_destructor_of_heap_owner() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_drop_field_heap_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_drop_heap_owner_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := run_traced(source)
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['heap', 'made', 'raw'] {
			assert region(out.output, name).count('free ptr:') == 1, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_custom_drop_field_assign_keeps_shared_defaults() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_drop_field_default_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_drop_field_default_source) or { panic(err) }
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
	}
}

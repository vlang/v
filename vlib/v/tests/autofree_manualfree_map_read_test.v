import os

// With -autofree, a `@[manualfree]` function that reads a value from a map leaves the value in
// the map. The function gets its own copy, unless it only reads the value in code that cannot
// change a map.
const autofree_manualfree_map_read_source = "module main

struct State {
	n     int
mut:
	names []string
}

struct Conn {
mut:
	states map[string]State
	texts  map[string]string
	last   State
}

@[manualfree]
fn or_block(mut c Conn, key string) int {
	mut state := c.states[key] or { State{
		n: -1
	} }
	n := state.names.len
	unsafe {
		state.names.free()
	}
	return n
}

@[manualfree]
fn plain(c Conn, key string) int {
	state := c.states[key]
	return state.names.len
}

@[manualfree]
fn assigned(c Conn, key string) int {
	mut state := State{}
	state = c.states[key] or { State{} }
	return state.names.len
}

@[manualfree]
fn returned(c Conn, key string) State {
	return c.states[key] or { State{} }
}

@[manualfree]
fn branch(c Conn, key string) int {
	state := if key != '' { c.states[key] } else { State{} }
	return state.names.len
}

@[manualfree]
fn text(c Conn, key string) int {
	s := c.texts[key] or { '' }
	return s.len
}

@[manualfree]
fn kept(c Conn, key string) []string {
	state := c.states[key]
	return state.names
}

@[manualfree]
fn changed(c Conn, key string) int {
	mut state := c.states[key]
	state.names << 'z'
	return state.names.len
}

// The function reads the value after its map entry is replaced, deleted or freed.
@[manualfree]
fn replaced(mut c Conn, key string) int {
	old := c.states[key]
	c.states[key] = State{2, ['new'.repeat(9)]}
	return old.names[0].len
}

@[manualfree]
fn deleted(mut c Conn, key string) int {
	old := c.states[key]
	c.states.delete(key)
	return old.names[0].len
}

fn reset(mut c Conn, key string) {
	c.states[key] = State{}
}

fn (mut c Conn) reset_method(key string) {
	c.states[key] = State{}
}

@[manualfree]
fn replaced_in_call(mut c Conn, key string) int {
	old := c.states[key]
	reset(mut c, key)
	return old.names[0].len
}

@[manualfree]
fn replaced_in_method(mut c Conn, key string) int {
	old := c.states[key] or { return -1 }
	c.reset_method(key)
	return old.names[0].len
}

@[manualfree]
fn replaced_in_closure(mut c Conn, key string) int {
	old := c.states[key]
	mut p := unsafe { &c }
	change := fn [mut p, key] () {
		p.states[key] = State{}
	}
	change()
	return old.names[0].len
}

@[manualfree]
fn replaced_in_defer(mut c Conn, key string) int {
	old := c.states[key]
	defer {
		println(old.names[0].len)
	}
	c.states[key] = State{}
	return 0
}

@[manualfree]
fn replaced_in_loop(mut c Conn, key string) int {
	mut n := 0
	for i in 0 .. 2 {
		old := c.states[key]
		for j in 0 .. 2 {
			if old.names.len > 0 {
				n += old.names[0].len
			}
			if i == 0 && j == 0 {
				c.states[key] = State{3, ['in loop'.repeat(1)]}
			}
		}
	}
	return n
}

@[manualfree]
fn replaced_text(mut c Conn, key string) int {
	old := c.texts[key]
	c.texts[key] = 'new'.repeat(9)
	return old.len + int(old[0])
}

struct Outer {
mut:
	conn Conn
}

@[manualfree]
fn replaced_parent(mut o Outer, key string) int {
	old := o.conn.states[key]
	o.conn = Conn{}
	return old.names[0].len
}

@[manualfree]
fn through_alias(mut a Conn, b &Conn, key string) int {
	old := b.states[key]
	reset(mut a, key)
	return old.names[0].len
}

// The same for a map that is a local of the function.
@[manualfree]
fn local_replaced() int {
	mut m := map[string]State{}
	m['a'] = State{1, ['x'.repeat(4)]}
	old := m['a']
	m['a'] = State{2, ['y'.repeat(9)]}
	return old.names[0].len
}

@[manualfree]
fn local_stored_twice(mut c Conn) {
	mut m := map[string]State{}
	m['a'] = State{1, ['x'.repeat(4)]}
	c.states['p'] = m['a']
	c.states['q'] = m['a']
}

@[manualfree]
fn local_both_returned() (State, map[string]State) {
	mut m := map[string]State{}
	m['a'] = State{1, ['x'.repeat(4)]}
	s := m['a']
	return s, m
}

@[manualfree]
fn array_both_returned() (string, []string) {
	mut a := []string{}
	a << 'x'.repeat(4)
	s := a[0]
	return s, a
}

@[manualfree]
fn kept_in_field(mut c Conn, key string) {
	state := c.states[key]
	c.last = state
}

@[manualfree]
fn kept_name(c Conn, key string) string {
	state := c.states[key]
	return state.names[0]
}

@[manualfree]
fn kept_option(c Conn, key string) ?State {
	state := c.states[key]
	return state
}

@[manualfree]
fn kept_loop_name(c Conn, key string) string {
	state := c.states[key]
	for name in state.names {
		return name
	}
	return ''
}

@[manualfree]
fn read_only(c Conn, key string) int {
	mut n := 0
	state := c.states[key] or { return -1 }
	for i in 0 .. state.names.len {
		n += state.names[i].len
	}
	if state.names.len > 1 && state.names[1] == 'yy' {
		n++
	}
	return n
}

fn use_after_change() {
	for _ in 0 .. 2 {
		mut c := Conn{}
		fill := fn (mut c Conn) {
			c.states['a'] = State{1, ['x'.repeat(4), 'y'.repeat(4)]}
			c.texts['a'] = 'A'.repeat(4)
		}
		fill(mut c)
		assert replaced(mut c, 'a') == 4
		assert c.states['a'].names == ['new'.repeat(9)]
		fill(mut c)
		assert deleted(mut c, 'a') == 4
		assert c.states.len == 0
		fill(mut c)
		assert replaced_in_call(mut c, 'a') == 4
		fill(mut c)
		assert replaced_in_method(mut c, 'a') == 4
		fill(mut c)
		assert replaced_in_closure(mut c, 'a') == 4
		fill(mut c)
		assert replaced_in_defer(mut c, 'a') == 0
		fill(mut c)
		assert replaced_in_loop(mut c, 'a') == 22
		fill(mut c)
		assert replaced_text(mut c, 'a') == 69
		fill(mut c)
		assert through_alias(mut c, &c, 'a') == 4
		fill(mut c)
		kept_in_field(mut c, 'a')
		kept_in_field(mut c, 'a')
		assert c.last.names == c.states['a'].names
		for _ in 0 .. 2 {
			assert kept(c, 'a') == ['xxxx', 'yyyy']
			assert kept_name(c, 'a') == 'xxxx'
			option := kept_option(c, 'a') or { State{} }
			assert option.names == ['xxxx', 'yyyy']
			assert kept_loop_name(c, 'a') == 'xxxx'
		}
		mut o := Outer{}
		fill(mut o.conn)
		assert replaced_parent(mut o, 'a') == 4
		assert local_replaced() == 4
		local_stored_twice(mut c)
		assert c.states['p'].names == ['xxxx']
		assert c.states['q'].names == ['xxxx']
		c.states.delete('p')
		assert c.states['q'].names == ['xxxx']
		s, m := local_both_returned()
		assert s.names == ['xxxx']
		assert m['a'].names == ['xxxx']
		t, a := array_both_returned()
		assert t == 'xxxx'
		assert a == ['xxxx']
	}
}

// A local that takes a value from a map can be stored more than once. Each store then owns its
// own copy.
struct Item {
mut:
	tag   string
	tag2  string
	names []string
}

struct Holder {
mut:
	texts map[string]string
	items map[string]Item
	lists map[string][]string
	names []string
	other []string
	first string
	last  string
}

@[manualfree]
fn stored_in_fields(m map[string]string) Item {
	s := m['a']
	return Item{
		tag:  s
		tag2: s
	}
}

@[manualfree]
fn stored_in_array(h Holder) Item {
	s := h.texts['a']
	return Item{
		names: [s, s]
	}
}

@[manualfree]
fn stored_in_array_and_field(h &Holder) Item {
	s := h.texts['a']
	return Item{
		names: [s]
		tag:   s
	}
}

@[manualfree]
fn stored_by_two_pushes(h Holder) Item {
	mut o := Item{}
	s := h.texts['a']
	o.names << s
	o.names << s
	return o
}

@[manualfree]
fn stored_by_two_assignments(h &Holder) Item {
	mut o := Item{}
	s := h.texts['a']
	o.tag = s
	o.tag2 = s
	return o
}

@[manualfree]
fn stored_through_local(h Holder) Item {
	s := h.texts['a']
	t := s
	return Item{
		tag:  s
		tag2: t
	}
}

@[manualfree]
fn stored_in_loop(h &Holder) Item {
	mut o := Item{}
	s := h.texts['a']
	for _ in 0 .. 2 {
		o.names << s
	}
	return o
}

@[manualfree]
fn stored_after_reassignment(h &Holder) Item {
	mut o := Item{}
	mut s := ''
	for i in 0 .. 3 {
		if i == 0 {
			s = h.texts['a']
		}
		o.names << s
	}
	return o
}

@[manualfree]
fn stored_field(h Holder) Item {
	item := h.items['a']
	s := item.tag
	return Item{
		tag:   s
		tag2:  s
		names: [item.tag]
	}
}

@[manualfree]
fn stored_in_mut_fields(mut h Holder) {
	s := h.texts['a'] or { return }
	h.first = s
	h.last = s
}

@[manualfree]
fn stored_in_mut_arrays(mut h Holder) {
	s := h.texts['a']
	h.names << s
	h.other << s
}

@[manualfree]
fn stored_in_mut_map(mut h Holder) {
	s := h.texts['a']
	h.texts['p'] = s
	h.texts['q'] = s
}

@[manualfree]
fn stored_in_mut_literal(mut h Holder) {
	s := h.texts['a']
	h.names = [s, s]
}

@[manualfree]
fn stored_element(mut h Holder) {
	s := h.names[0]
	h.first = s
	h.last = s
}

@[manualfree]
fn stored_list(mut h Holder) {
	list := h.lists['a']
	h.names << list
	h.other << list
	for name in list {
		h.other << name
	}
}

@[manualfree]
fn stored_default(h &Holder, key string) Item {
	d := h.texts['a']
	s := h.texts[key] or { d }
	return Item{
		tag:   s
		tag2:  s
		names: [d]
	}
}

@[manualfree]
fn stored_and_returned(mut h Holder) string {
	s := h.texts['a']
	h.first = s
	return s
}

@[manualfree]
fn stored_and_freed(mut h Holder) {
	s := h.texts['a']
	h.first = s
	unsafe { s.free() }
}

fn store_twice() {
	x := 'ta'.repeat(4)
	for _ in 0 .. 2 {
		mut h := Holder{}
		h.texts['a'] = 'ta'.repeat(4)
		h.items['a'] = Item{
			tag: 'ta'.repeat(4)
		}
		h.lists['a'] = ['ta'.repeat(4), 'ta'.repeat(4)]
		fields := stored_in_fields(h.texts)
		assert fields.tag + fields.tag2 == x + x
		assert stored_in_array(h).names == [x, x]
		both := stored_in_array_and_field(&h)
		assert both.names == [x] && both.tag == x
		assert stored_by_two_pushes(h).names == [x, x]
		assigned := stored_by_two_assignments(&h)
		assert assigned.tag + assigned.tag2 == x + x
		second := stored_through_local(h)
		assert second.tag + second.tag2 == x + x
		assert stored_in_loop(&h).names == [x, x]
		assert stored_after_reassignment(&h).names == [x, x, x]
		field := stored_field(h)
		assert field.tag + field.tag2 + field.names[0] == x + x + x
		stored_in_mut_fields(mut h)
		assert h.first + h.last == x + x
		stored_in_mut_arrays(mut h)
		assert h.names == [x] && h.other == [x]
		stored_in_mut_map(mut h)
		assert h.texts['p'] + h.texts['q'] == x + x
		stored_in_mut_literal(mut h)
		assert h.names == [x, x]
		stored_element(mut h)
		assert h.first + h.last == x + x
		assert h.names == [x, x]
		stored_list(mut h)
		assert h.names == [x, x, x, x]
		assert h.other == [x, x, x, x, x]
		for key in ['a', 'missing'] {
			item := stored_default(&h, key)
			assert item.tag + item.tag2 + item.names[0] == x + x + x
		}
		returned := stored_and_returned(mut h)
		assert returned + h.first == x + x
		stored_and_freed(mut h)
		assert h.first == x
		assert h.texts['a'] == x
		assert h.items['a'].tag == x
		assert h.lists['a'] == [x, x]
	}
}

// Each element of an array gets the value of `init:`.
@[manualfree]
fn stored_by_init(m map[string]string) Item {
	s := m['a']
	return Item{
		names: []string{len: 3, init: s}
	}
}

@[manualfree]
fn stored_by_init_in_mut_field(mut h Holder) {
	s := h.texts['a']
	h.names = []string{len: 3, init: s}
}

@[manualfree]
fn stored_by_fixed_init(h &Holder) [3]string {
	s := h.texts['a']
	return [3]string{init: s}
}

@[manualfree]
fn stored_items_by_init(h &Holder) []Item {
	item := h.items['a']
	return []Item{len: 2, init: item}
}

@[manualfree]
fn stored_lists_by_init(h &Holder) [][]string {
	list := h.lists['a']
	return [][]string{len: 2, init: list}
}

// A `@[manualfree]` function stores its argument without a copy.
@[manualfree]
fn push(mut o Item, s string) {
	o.names << s
}

@[manualfree]
fn (mut o Item) push_method(s string) {
	o.names << s
}

@[manualfree]
fn same(s string) string {
	return s
}

@[manualfree]
fn (item Item) own_tag() string {
	return item.tag
}

interface Pusher {
mut:
	push_method(s string)
}

fn wrapped_push(mut o Item, s string) {
	push(mut o, s)
}

fn plain_push(mut o Item, s string) {
	o.names << s
}

fn push_value[T](mut list []T, value T) {
	list << value
}

fn pack(values ...string) []string {
	return values
}

@[manualfree]
fn passed_twice(m map[string]string) Item {
	mut o := Item{}
	s := m['a']
	push(mut o, s)
	push(mut o, s)
	return o
}

@[manualfree]
fn passed_and_stored(h &Holder) Item {
	mut o := Item{}
	s := h.texts['a']
	push(mut o, s)
	o.tag = s
	return o
}

@[manualfree]
fn passed_in_loop(h &Holder) Item {
	mut o := Item{}
	s := h.texts['a']
	for _ in 0 .. 2 {
		o.push_method(s)
	}
	return o
}

@[manualfree]
fn passed_to_methods(h &Holder) Item {
	mut o := Item{}
	s := h.texts['a']
	o.push_method(s)
	mut p := Pusher(&o)
	p.push_method(s)
	return o
}

@[manualfree]
fn passed_to_function_value(h &Holder) Item {
	mut o := Item{}
	s := h.texts['a']
	f := push
	f(mut o, s)
	f(mut o, s)
	return o
}

@[manualfree]
fn passed_through(h &Holder) Item {
	s := h.texts['a']
	return Item{
		tag:  same(s)
		tag2: same(s)
	}
}

@[manualfree]
fn passed_receiver(h &Holder) Item {
	item := h.items['a']
	return Item{
		tag:  item.own_tag()
		tag2: item.own_tag()
	}
}

@[manualfree]
fn passed_to_plain_functions(h &Holder) Item {
	mut o := Item{}
	s := h.texts['a']
	wrapped_push(mut o, s)
	wrapped_push(mut o, s)
	plain_push(mut o, s)
	push_value(mut o.names, s)
	push_value(mut o.names, s)
	o.names << pack(s, s)
	o.tag = s
	return o
}

@[manualfree]
fn sent_twice(m map[string]string) Item {
	s := m['a']
	ch := chan string{cap: 2}
	ch <- s
	ch <- s
	a := <-ch
	b := <-ch
	return Item{
		tag:  a
		tag2: b
	}
}

@[manualfree]
fn sent_and_stored(h &Holder) Item {
	s := h.texts['a']
	ch := chan string{cap: 1}
	select {
		ch <- s {}
	}
	a := <-ch
	return Item{
		tag:  a
		tag2: s
	}
}

@[manualfree]
fn sent_in_ordered_select(h &Holder) Item {
	s := h.texts['a']
	ch := chan string{cap: 1}
	other := chan string{}
	select {
		ch <- s {}
		other <- if s.len > 100 { 'x' } else { 'y' } {}
	}
	a := <-ch
	return Item{
		tag:  a
		tag2: s
	}
}

// The `defer` block runs after `return` took its value.
@[manualfree]
fn stored_in_defer(mut h Holder) string {
	s := h.texts['a']
	defer {
		h.last = s
	}
	return s
}

@[manualfree]
fn stored_through_pointer(h &Holder) Item {
	s := h.texts['a']
	p := &s
	return Item{
		tag:  *p
		tag2: *p
	}
}

@[manualfree]
fn stored_from_first(h &Holder) Item {
	list := h.lists['a']
	return Item{
		tag:   list.first()
		tag2:  list.first()
		names: list
	}
}

type Name = string

@[manualfree]
fn stored_through_casts(h &Holder) Item {
	s := h.texts['a']
	name := Name(s)
	return Item{
		tag:   string(name)
		tag2:  string(name)
		names: [dump(s), s]
	}
}

@[manualfree]
fn stored_from_multi_declaration(h &Holder) Item {
	s, item := h.texts['a'], h.items['a']
	t, u := s, item.tag
	return Item{
		tag:   s
		tag2:  item.tag
		names: [t, u]
	}
}

@[manualfree]
fn sent_from_branches(h &Holder) Item {
	s := h.texts['a']
	ch := chan string{cap: 2}
	ch <- if s.len > 0 { s } else { '' }
	ch <- match s.len {
		0 { '' }
		else { s }
	}
	a := <-ch
	b := <-ch
	return Item{
		tag:  a
		tag2: b
	}
}

// Each call of a lambda returns its value.
@[manualfree]
fn returned_by_lambda(h &Holder) Item {
	s := h.texts['a']
	f := || s
	return Item{
		tag:  f()
		tag2: f()
	}
}

@[manualfree]
fn returned_by_lambda_of_value(h Holder) Item {
	mut o := Item{}
	s := h.texts['a']
	f := || s
	o.names << f()
	o.names << f()
	return o
}

fn (h &Holder) each(f fn (int) string) []string {
	mut r := []string{}
	for i in 0 .. 3 {
		r << f(i)
	}
	return r
}

@[manualfree]
fn collected_from_lambda(h &Holder) Item {
	s := h.texts['a']
	return Item{
		names: h.each(|i| s)
	}
}

@[manualfree]
fn collected_from_lambda_branch(h &Holder) Item {
	s := h.texts['a']
	return Item{
		names: h.each(|i| if i > 0 { s } else { 'n' })
	}
}

fn store_unlisted_uses() {
	x := 'ta'.repeat(4)
	for _ in 0 .. 2 {
		mut h := Holder{}
		h.texts['a'] = 'ta'.repeat(4)
		h.items['a'] = Item{
			tag: 'ta'.repeat(4)
		}
		h.lists['a'] = ['ta'.repeat(4), 'ta'.repeat(4)]
		assert stored_by_init(h.texts).names == [x, x, x]
		stored_by_init_in_mut_field(mut h)
		assert h.names == [x, x, x]
		fixed := stored_by_fixed_init(&h)
		assert fixed[0] + fixed[1] + fixed[2] == x + x + x
		items := stored_items_by_init(&h)
		assert items[0].tag + items[1].tag == x + x
		assert stored_lists_by_init(&h) == [[x, x], [x, x]]
		assert passed_twice(h.texts).names == [x, x]
		both := passed_and_stored(&h)
		assert both.names == [x] && both.tag == x
		assert passed_in_loop(&h).names == [x, x]
		assert passed_to_methods(&h).names == [x, x]
		assert passed_to_function_value(&h).names == [x, x]
		through := passed_through(&h)
		assert through.tag + through.tag2 == x + x
		receiver := passed_receiver(&h)
		assert receiver.tag + receiver.tag2 == x + x
		plain := passed_to_plain_functions(&h)
		assert plain.names == [x, x, x, x, x, x, x] && plain.tag == x
		sent := sent_twice(h.texts)
		assert sent.tag + sent.tag2 == x + x
		selected := sent_and_stored(&h)
		assert selected.tag + selected.tag2 == x + x
		ordered := sent_in_ordered_select(&h)
		assert ordered.tag2 == x
		deferred := stored_in_defer(mut h)
		assert deferred + h.last == x + x
		pointer := stored_through_pointer(&h)
		assert pointer.tag + pointer.tag2 == x + x
		first := stored_from_first(&h)
		assert first.tag + first.tag2 == x + x && first.names == [x, x]
		casts := stored_through_casts(&h)
		assert casts.tag + casts.tag2 == x + x && casts.names == [x, x]
		multi := stored_from_multi_declaration(&h)
		assert multi.tag + multi.tag2 == x + x && multi.names == [x, x]
		branches := sent_from_branches(&h)
		assert branches.tag + branches.tag2 == x + x
		lambda := returned_by_lambda(&h)
		assert lambda.tag + lambda.tag2 == x + x
		assert returned_by_lambda_of_value(h).names == [x, x]
		assert collected_from_lambda(&h).names == [x, x, x]
		assert collected_from_lambda_branch(&h).names == ['n', x, x]
		assert h.texts['a'] == x
		assert h.items['a'].tag == x
		assert h.lists['a'] == [x, x]
	}
}

@[manualfree]
fn maybe(s string) ?string {
	return s
}

@[manualfree]
fn inserted_twice(h &Holder) Item {
	mut a := []string{}
	s := h.texts['a']
	a.insert(0, s)
	a.insert(0, s)
	return Item{
		names: a
	}
}

@[manualfree]
fn prepended_twice(h Holder) Item {
	mut a := []string{}
	s := h.texts['a']
	a.prepend(s)
	a.prepend(s)
	return Item{
		names: a
	}
}

@[manualfree]
fn inserted_in_loop(mut h Holder) Item {
	mut o := Item{}
	s := h.texts['a']
	for _ in 0 .. 3 {
		o.names.insert(0, s)
	}
	return o
}

@[manualfree]
fn list_inserted_twice(h &Holder) Item {
	mut a := []string{}
	s := h.texts['a']
	list := [s]
	a.insert(0, list)
	a.insert(0, list)
	return Item{
		names: a
	}
}

@[manualfree]
fn try_pushed_twice(h &Holder) Item {
	mut a := []string{cap: 4}
	s := h.texts['a']
	a.try_push(s)
	a.try_push(s)
	return Item{
		names: a
	}
}

@[manualfree]
fn try_inserted_twice(h &Holder) Item {
	mut a := []string{cap: 4}
	s := h.texts['a']
	a.try_insert(0, s)
	a.try_insert(0, s)
	return Item{
		names: a
	}
}

@[manualfree]
fn try_pushed_and_stored(h Holder) Item {
	mut o := Item{
		names: []string{cap: 4}
	}
	s := h.texts['a']
	o.names.try_push(s)
	o.tag = s
	return o
}

@[manualfree]
fn stored_call_result(h &Holder) Item {
	s := h.texts['a']
	t := same(s)
	return Item{
		tag:  t
		tag2: t
	}
}

@[manualfree]
fn stored_option_call_result(h &Holder) Item {
	mut o := Item{}
	s := h.texts['a']
	if t := maybe(s) {
		o.tag = t
		o.tag2 = t
	}
	return o
}

@[manualfree]
fn stored_lambda_result(h &Holder) Item {
	s := h.texts['a']
	f := || s
	t := f()
	return Item{
		tag:  t
		tag2: t
	}
}

@[manualfree]
fn stored_received_value(h &Holder) Item {
	s := h.texts['a']
	ch := chan string{cap: 1}
	ch <- s
	t := <-ch
	return Item{
		tag:  t
		tag2: t
	}
}

@[manualfree]
fn stored_filled_lists(h &Holder) [][]string {
	mut a := []string{}
	mut o := Item{}
	s := h.texts['a']
	a.insert(0, s)
	push(mut o, s)
	return [a, a, o.names, o.names]
}

// The parameters keep the compiler from folding the text to a literal, which nothing frees.
fn heap_text(part string, count int) string {
	return part.repeat(count)
}

fn store_inserted_values() {
	x := 'tatatata'
	for _ in 0 .. 2 {
		mut h := Holder{}
		h.texts['a'] = heap_text('ta', 4)
		assert inserted_twice(&h).names == [x, x]
		assert prepended_twice(h).names == [x, x]
		assert inserted_in_loop(mut h).names == [x, x, x]
		assert list_inserted_twice(&h).names == [x, x]
		assert try_pushed_twice(&h).names == [x, x]
		assert try_inserted_twice(&h).names == [x, x]
		pushed := try_pushed_and_stored(h)
		assert pushed.names == [x] && pushed.tag == x
		result := stored_call_result(&h)
		assert result.tag == x && result.tag2 == x
		option := stored_option_call_result(&h)
		assert option.tag == x && option.tag2 == x
		lambda := stored_lambda_result(&h)
		assert lambda.tag == x && lambda.tag2 == x
		received := stored_received_value(&h)
		assert received.tag == x && received.tag2 == x
		assert stored_filled_lists(&h) == [[x], [x], [x], [x]]
		assert h.texts['a'] == x
	}
}

fn main() {
	mut c := Conn{}
	c.states['a'] = State{1, ['x'.repeat(2), 'y'.repeat(2)]}
	c.texts['a'] = 'z'.repeat(3)
	for _ in 0 .. 2 {
		assert or_block(mut c, 'a') == 2
		assert plain(c, 'a') == 2
		assert assigned(c, 'a') == 2
		assert returned(c, 'a').names.len == 2
		assert branch(c, 'a') == 2
		assert text(c, 'a') == 3
		assert kept(c, 'a') == ['xx', 'yy']
		assert changed(c, 'a') == 3
	}
	eprintln('BEGIN read')
	for _ in 0 .. 2 {
		size := plain(c, 'a')
		assert size == 2
		total := read_only(c, 'a')
		assert total == 5
	}
	eprintln('END read')
	assert or_block(mut c, 'b') == 0
	assert c.states['a'].names == ['xx', 'yy']
	use_after_change()
	store_twice()
	store_unlisted_uses()
	store_inserted_values()
	println('ok')
}
"

fn write_source(name string) (string, string) {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_manualfree_map_read_source) or { panic(err) }
	return root, source
}

// AddressSanitizer finds each read of a value that its map already freed.
fn test_autofree_manualfree_map_read_uses_no_freed_value() {
	$if windows {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root, source := write_source('autofree_manualfree_map_read_asan')
	defer { os.rmdir_all(root) or {} }
	// Some systems have clang without the sanitizer runtime.
	probe := os.join_path(root, 'probe.c')
	os.write_file(probe, 'int main(void) { return 0; }') or { panic(err) }
	if os.exec([clang, '-fsanitize=address', '-o', os.join_path(root, 'probe'), probe]).exit_code != 0 {
		return
	}
	old_options := os.getenv_opt('ASAN_OPTIONS')
	os.setenv('ASAN_OPTIONS', 'detect_leaks=0', true)
	defer {
		if options := old_options {
			os.setenv('ASAN_OPTIONS', options, true)
		} else {
			os.unsetenv('ASAN_OPTIONS')
		}
	}
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-cc', 'clang', '-cflags', '-fsanitize=address', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().ends_with('ok'), out.output
}

fn test_autofree_manualfree_map_read() {
	root, source := write_source('autofree_manualfree_map_read')
	defer { os.rmdir_all(root) or {} }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space().ends_with('ok'), '${jobs}: ${out.output}'
		// Only reading the value does not copy it.
		read := out.output.all_after('BEGIN read\n').all_before('END read\n')
		assert !read.contains('malloc'), '${jobs}: ${out.output}'
	}
}

// vtest vflags: -autofree -gc none
// Copying a local with `a := b` or `a = b` must not let `a` take over `b`'s
// storage: reassigning `a` would free the value that `b` still uses.

struct Item {
mut:
	name string
	tags []string
}

fn parts(s string) []string {
	mut rest := s.trim(' ')
	mut out := []string{}
	for _ in 0 .. 2 {
		mut part := rest
		if rest.contains('-') {
			part = rest.all_before('-')
			rest = rest.all_after_first('-')
		}
		out << part
	}
	return out
}

fn copy_param(x string, n int) string {
	mut t := x
	if n > 0 {
		t = 'c'.repeat(n)
	}
	return x + t
}

fn assign_copy(n int) string {
	mut s := 'a'.repeat(n)
	mut t := 'b'.repeat(n)
	t = s
	t = 'c'.repeat(n)
	return s + t
}

fn copy_array(n int) []string {
	mut a := ['x'.repeat(n), 'y'.repeat(n)]
	mut b := a
	b = ['z'.repeat(n)]
	a << 'w'.repeat(n)
	return a
}

fn copy_struct(n int) string {
	mut it := Item{
		name: 'n'.repeat(n)
		tags: ['t'.repeat(n)]
	}
	mut c := it
	c = Item{
		name: 'm'.repeat(n)
	}
	return it.name + it.tags[0] + c.name
}

fn test_mut_copy_of_string_keeps_source() {
	assert parts(' 12-34 ') == ['12', '34']
	assert parts(' 56 ') == ['56', '56']
}

fn test_mut_copy_of_param_keeps_param() {
	x := 'z'.repeat(3)
	assert copy_param(x, 2) == 'zzzcc'
	assert x == 'zzz'
}

fn test_assigned_copy_keeps_source() {
	assert assign_copy(2) == 'aacc'
}

fn test_mut_copy_of_array_and_struct_keeps_source() {
	assert copy_array(1) == ['x', 'y', 'w']
	assert copy_struct(2) == 'nnttmm'
}

// A sum with a pointer variant nested in the value carries a runtime owner, so
// the copy takes it over: reassigning the original must not free the pointee.
struct Empty {}

type Choice = Empty | &Item

struct Holder {
	c Choice
}

fn text(s string) string {
	return s.repeat(2)
}

fn copy_nested_pointer_sum() string {
	mut h := Holder{
		c: Choice(&Item{
			name: text('i')
		})
	}
	copy := h
	h = Holder{
		c: Empty{}
	}
	c := copy.c
	if c is &Item {
		return c.name
	}
	return 'empty'
}

fn test_copy_of_nested_pointer_sum_keeps_pointee() {
	assert copy_nested_pointer_sum() == 'ii'
}

// A type with its own free() and a handle field is only copied with its own
// clone(); without one the copy takes it over, so it's freed once.
struct Res {
	id    int
	frees &int = unsafe { nil }
}

fn (r &Res) free() {
	if r.frees != unsafe { nil } {
		unsafe {
			(*r.frees)++
		}
	}
}

struct ClonedRes {
	id    int
	frees &int = unsafe { nil }
}

fn (r &ClonedRes) free() {
	if r.frees != unsafe { nil } {
		unsafe {
			(*r.frees)++
		}
	}
}

fn (r &ClonedRes) clone() ClonedRes {
	return ClonedRes{
		id:    r.id
		frees: r.frees
	}
}

fn test_copy_of_handle_without_clone_is_freed_once() {
	mut frees := 0
	{
		r := Res{
			id:    1
			frees: &frees
		}
		r2 := r
		assert r2.id == 1
	}
	assert frees == 1
}

fn test_copy_of_handle_with_clone_is_copied() {
	mut frees := 0
	{
		r := ClonedRes{
			id:    2
			frees: &frees
		}
		mut r2 := r
		assert r2.id == 2
		r2 = ClonedRes{
			id: 3
		}
		assert r.id == 2
		assert frees == 1
	}
	assert frees == 2
}

// `a = b` where `a` is an option keeps `a` an option: it's dropped as one.
fn step(i int) ! {
	if i == 2 {
		return error('bad ${i}')
	}
}

fn first_error() ! {
	mut first_err := ?IError(none)
	for i in 0 .. 4 {
		step(i) or {
			if first_err == none {
				first_err = err
			}
		}
	}
	if err := first_err {
		return err
	}
}

fn opt_tags(tags []string) bool {
	mut s := ?[]string(none)
	if tags.len > 0 {
		s = tags
	}
	return s != none
}

fn test_copy_into_option_keeps_the_option() {
	mut msg := ''
	first_error() or { msg = err.msg() }
	assert msg == 'bad 2'
	tags := ['a'.repeat(2), 'b'.repeat(2)]
	assert opt_tags(tags)
	assert opt_tags(tags)
	assert tags == ['aa', 'bb']
}

// A `map` whose argument is an `if` expression is checked once more to find its element
// type. The later blocks' drops must stay in their own blocks: here `name`'s drop isn't
// emitted after the next block's `goto`, where `name` isn't declared.
fn copy_tokens(s string, xs []string) []string {
	mut out := []string{}
	mut i := 0
	for i < s.len {
		if s[i] == `x` {
			out << xs.map(if it == 'a' { 'b' } else { it })
			i++
			unsafe {
				goto next
			}
		}
		if s[i] == `"` {
			mut name := ''
			if i > 0 {
				fixed := s[..i].repeat(2)
				if fixed.len > 0 {
					name = fixed
				}
			}
			out << name.clone()
			i++
			unsafe {
				goto next
			}
		}
		if i < s.len - 1 {
			if s[i] == `+` {
				out << ''
				i += 2
				unsafe {
					goto next
				}
			}
		}
		i++
		next:
	}
	return out
}

fn test_drops_after_a_map_of_an_if_expression_stay_in_their_block() {
	assert copy_tokens('x"a+b', ['a', 'c']) == ['b', 'c', 'xx', '']
}

// Storing a local into a map value gives the map its own copy, which the map frees; the
// local still frees its own buffer at the end of its scope.
struct Pager {
mut:
	cache map[int][]u8
}

fn (mut p Pager) load(n int) int {
	mut buf := []u8{len: 4}
	buf[0] = u8(n)
	p.cache[n] = buf
	buf[1] = 7
	return buf.len
}

fn test_a_local_stored_into_a_map_value_keeps_its_value() {
	mut p := Pager{}
	for i in 0 .. 3 {
		assert p.load(i) == 4
		assert p.cache[i][0] == u8(i)
		assert p.cache[i][1] == 0
	}
	p.cache[1][0] = 9
	assert p.cache[0][0] == 0
	assert p.cache[1][0] == 9
	assert p.cache[2][0] == 2
}

// A map read with an `or` block (`m[k] or { ... }`) lowers to an `if`, whose found branch
// has no checker scope. A later block's drop of `connection_name` must stay in that block
// instead of moving into the next map read's found branch.
struct TestConn {
	name string
}

fn new_test_conn(name string) !&TestConn {
	if name == 'bad' {
		return error('bad')
	}
	return &TestConn{
		name: name.clone()
	}
}

fn run_conns(stmts []string) string {
	mut connections := map[string]&TestConn{}
	mut db := &TestConn(unsafe { nil })
	mut current_connection_name := ''
	mut actual := ''
	for stmt in stmts {
		if stmt.starts_with('disconnect ') {
			connection_name := stmt[11..]
			conn := connections[connection_name] or {
				panic('unknown connection: ${connection_name}')
			}
			actual += 'closed ${conn.name}\n'
			connections.delete(connection_name)
			continue
		}
		if stmt.starts_with('connection ') {
			connection_name := stmt[11..]
			if connection_name !in connections {
				conn := new_test_conn(connection_name) or {
					actual += '${connection_name}: error\n'
					continue
				}
				connections[connection_name] = conn
			}
			db = connections[connection_name] or { panic('unknown connection: ${connection_name}') }
			current_connection_name = connection_name
			continue
		}
		prefix := if current_connection_name == '' { '' } else { '${current_connection_name}: ' }
		actual += '${prefix}${stmt} ${db.name}\n'
	}
	return actual
}

fn test_a_local_read_as_a_map_key_with_or_is_dropped_in_its_block() {
	assert run_conns(['connection a'.clone(), 'x'.clone(), 'connection b'.clone(), 'y'.clone(),
		'connection a'.clone(), 'z'.clone(), 'disconnect b'.clone()]) == 'a: x a\nb: y b\na: z a\nclosed b\n'
}

struct Feature {
	id string
}

fn split_ids(features []Feature) ([]string, []string) {
	mut heads := []string{}
	mut tails := []string{}
	for f in features {
		mut head := f.id
		mut tail := ''
		if f.id.len > 4 {
			head = f.id[..4]
			tail = f.id[5..]
		}
		heads << head.clone()
		tails << tail.clone()
	}
	return heads, tails
}

fn test_mut_copy_of_field_keeps_source() {
	features := [Feature{text('B0')}, Feature{text('B011-01')}]
	heads, tails := split_ids(features)
	assert heads == ['B0B0', 'B011']
	assert tails == ['', '01B011-01']
	assert features[0].id == 'B0B0'
	assert features[1].id == 'B011-01B011-01'
}

struct Counted {
mut:
	p &int = unsafe { nil }
}

fn new_counted(n int) Counted {
	mut p := unsafe { &int(malloc(8)) }
	unsafe {
		*p = n
	}
	return Counted{p}
}

@[unsafe]
fn (mut c Counted) free() {
	unsafe { free(c.p) }
	c.p = unsafe { nil }
}

fn (c Counted) clone() Counted {
	return new_counted(*c.p)
}

struct Slot {
mut:
	value  ?Counted
	plain  Counted
	values []Counted
}

fn store_and_return(mut slot Slot, n int) Counted {
	value := new_counted(n)
	slot.value = value
	return value
}

fn store_plain_and_return(mut slot Slot, n int) Counted {
	value := new_counted(n)
	slot.plain = value
	return value
}

fn push_and_return(mut slot Slot, n int) Counted {
	value := new_counted(n)
	slot.values << value
	return value
}

fn read_stored(mut slot Slot) int {
	a := store_and_return(mut slot, 1)
	b := store_plain_and_return(mut slot, 2)
	c := push_and_return(mut slot, 3)
	return *a.p + *b.p + *c.p
}

// A local stored in a field or an element and then returned is a copy: the caller frees
// it, and the storage keeps its own value.
fn test_local_stored_then_returned_is_copied() {
	mut slot := &Slot{}
	for _ in 0 .. 3 {
		assert read_stored(mut slot) == 6
	}
	if value := slot.value {
		assert *value.p == 1
	}
	assert *slot.plain.p == 2
	assert slot.values.map(*it.p) == [3, 3, 3]
}

struct Routine {
	args []string
}

struct NoRoutine {}

type Aggregate = NoRoutine | Routine

fn aggregate_of(routine Routine, none_ bool) Aggregate {
	mut e := Aggregate(routine)
	if none_ {
		e = Aggregate(NoRoutine{})
	}
	return e
}

// `mut e := Sum(param)` copies the parameter, so replacing `e` frees only the copy.
fn test_copy_of_a_parameter_into_a_sum_keeps_source() {
	r := Routine{
		args: [text('a')]
	}
	for _ in 0 .. 3 {
		assert aggregate_of(r, true) is NoRoutine
		e := aggregate_of(r, false)
		assert (e as Routine).args == ['aa']
	}
	assert r.args == ['aa']
}

struct Window {
	name string
}

type Arg = &Window | int

struct Invocation {
	name string
	args []Arg
}

struct Ordered {
	invocation Invocation
	order      string
}

type Call = Invocation | Ordered

fn call_of(invocation Invocation, ordered bool) Call {
	mut e := Call(invocation)
	if ordered {
		e = Call(Ordered{
			invocation: Invocation{
				name: invocation.name.clone()
			}
			order:      text('o')
		})
	}
	return e
}

fn copy_invocation(invocation Invocation) Invocation {
	mut t := invocation
	t = Invocation{
		name: text('t')
	}
	return t
}

// A parameter holding a sum with a pointer variant has no owner here to move, so a copy of
// it, plain or in a sum, is a copy too.
fn test_copy_of_a_parameter_holding_a_pointer_sum_keeps_source() {
	invocation := Invocation{
		name: text('m')
		args: [Arg(&Window{text('w')})]
	}
	for _ in 0 .. 3 {
		plain := call_of(invocation, false)
		assert plain is Invocation
		ordered := call_of(invocation, true)
		assert ordered is Ordered
		t := copy_invocation(invocation)
		assert t.name == 'tt'
	}
	assert invocation.name == 'mm'
	w := invocation.args[0]
	if w is &Window {
		assert w.name == 'ww'
	}
}

// A `@[manualfree]` body gets no implicit cleanup, so it keeps move semantics: a copy
// would leave an owner that nothing frees. The callers check the shared identity and
// free each value once themselves.
@[manualfree]
fn manualfree_store_plain_and_return(mut slot Slot, n int) Counted {
	value := new_counted(n)
	slot.plain = value
	return value
}

@[manualfree]
fn manualfree_stored_return_is_moved() bool {
	mut slot := Slot{}
	returned := manualfree_store_plain_and_return(mut slot, 4)
	same := returned.p == slot.plain.p && *returned.p == 4
	unsafe { slot.plain.free() }
	return same
}

@[manualfree]
fn manualfree_assigned_local_is_moved() bool {
	mut first := new_counted(5)
	mut second := new_counted(6)
	unsafe { second.free() }
	second = first
	same := second.p == first.p && *second.p == 5
	unsafe { first.free() }
	return same
}

fn test_manualfree_body_keeps_move_semantics() {
	assert manualfree_stored_return_is_moved()
	assert manualfree_assigned_local_is_moved()
}

// A local whose address is stored in a variable of an outer block outlives its own
// block, and a loop body reuses its storage in the next iteration: it is moved to the
// heap, as in V 0.5.2. vsql's parser builds its left-recursive expressions this way.

import os

struct Node {
	next   &Node = unsafe { nil }
	factor int
}

struct Term {
	term   ?&Term
	op     string
	factor int
}

type Sym = Term | int

struct SymType {
mut:
	v Sym
}

@[unsafe]
fn node_depth(n Node) int {
	if n.next == unsafe { nil } {
		return 0
	}
	return 1 + node_depth(*n.next)
}

fn (t Term) eval() int {
	if inner := t.term {
		return inner.eval() * t.factor
	}
	return t.factor
}

fn test_loop_body_local_stored_in_an_outer_variable() {
	mut cur := Node{
		factor: 1
	}
	for f in [2, 3, 5] {
		prev := cur
		cur = Node{&prev, f}
	}
	assert node_depth(cur) == 3
	assert cur.next.next.factor == 2
}

fn test_option_reference_field_of_a_parser_rule() {
	mut stack := []SymType{len: 1}
	stack[0].v = Term{
		factor: 2
	}
	mut val := SymType{}
	mut dollar := []SymType{}
	for f in [3, 5, 7] {
		dollar = stack[0..1].clone()
		match f {
			3, 5, 7 {
				{
					t := dollar[0].v as Term
					val.v = Term{&t, '*', f}
				}
			}
			else {}
		}
		stack[0] = val
	}
	result := stack[0].v as Term
	assert result.eval() == 210
}

struct Holder {
	next &Node = unsafe { nil }
}

fn maybe_node(n Node) ?Node {
	return n
}

fn test_c_style_and_infinite_for_loop_bodies() {
	mut cur := Node{
		factor: 1
	}
	for i := 0; i < 3; i++ {
		prev := cur
		cur = Node{&prev, i}
	}
	assert node_depth(cur) == 3
	mut n := 0
	for {
		if n == 2 {
			break
		}
		prev := cur
		cur = Node{&prev, n}
		n++
	}
	assert node_depth(cur) == 5
}

fn test_multi_assignment_pairs() {
	mut cur := Node{
		factor: 1
	}
	mut count := 0
	for f in [2, 3, 5] {
		prev := cur
		count, cur = count + 1, Node{&prev, f}
	}
	assert count == 3
	assert node_depth(cur) == 3
	mut saved := Holder{}
	mut steps := 0
	for f in [2, 3] {
		x := Node{
			next:   saved.next
			factor: f
		}
		steps, saved = steps + 1, Holder{&x}
	}
	assert steps == 2
	assert saved.next.factor == 3
	assert saved.next.next.factor == 2
}

@[unsafe]
fn holder_depth(h Holder) int {
	if h.next == unsafe { nil } {
		return 0
	}
	return 1 + node_depth(*h.next)
}

// link_through_guard keeps `&x` past its `if`, in a `mut` parameter that is declared
// in the same block as that `if`. Each call reuses the frame of the previous one.
fn link_through_guard(mut saved Holder, f int) {
	if x := maybe_node(Node{
		next:   saved.next
		factor: f
	})
	{
		saved = Holder{&x}
	}
}

fn test_if_guard_binding() {
	mut saved := Holder{}
	for f in [2, 3, 5] {
		link_through_guard(mut saved, f)
	}
	assert holder_depth(saved) == 3
	assert saved.next.factor == 5
	mut cur := Node{
		factor: 1
	}
	for f in [2, 3, 5] {
		if prev := maybe_node(cur) {
			cur = Node{&prev, f}
		}
	}
	assert node_depth(cur) == 3
}

fn test_select_receive_binding() {
	ch := chan Node{cap: 1}
	mut cur := Node{
		factor: 1
	}
	for f in [2, 3, 5] {
		ch <- cur
		select {
			prev := <-ch {
				cur = Node{&prev, f}
			}
		}
	}
	assert node_depth(cur) == 3
}

struct Chain {
mut:
	next &Node = unsafe { nil }
}

fn test_store_through_a_pointer_alias_of_outer_storage() {
	mut saved := Chain{}
	for f in [2, 3, 5] {
		mut p := &saved
		mut x := Node{
			next:   saved.next
			factor: f
		}
		p.next = &x
	}
	assert saved.next.factor == 5
	assert node_depth(*saved.next) == 2
}

type Shape = Box(Node) | Nothing

fn test_named_variant_payload_binding() {
	mut cur := Node{
		factor: 1
	}
	for f in [2, 3, 5] {
		shape := Shape.Box(cur)
		match shape {
			Shape.Box(n) {
				cur = Node{&n, f}
			}
			Shape.Nothing {}
		}
	}
	assert node_depth(cur) == 3
}

@[unsafe]
fn chain_depth(n &Node) int {
	if n == unsafe { nil } {
		return 0
	}
	return 1 + chain_depth(n.next)
}

struct FixedNodes {
	items [1]Node
}

// `&w.items[0]` addresses the inline storage of the local `w` (a fixed array
// local itself can only be referenced in `unsafe`).
fn test_address_of_an_element_of_a_fixed_array_field() {
	mut saved := unsafe { &Node(nil) }
	for f in [2, 3, 5] {
		x := Node{
			next:   saved
			factor: f
		}
		w := FixedNodes{
			items: [Node{
				next:   &x
				factor: f * 10
			}]!
		}
		saved = &w.items[0]
	}
	assert saved.factor == 50
	assert chain_depth(saved) == 6
}

fn test_address_stored_through_an_aggregate_projection() {
	mut saved := Holder{}
	for f in [2, 3, 5] {
		x := Node{
			next:   saved.next
			factor: f
		}
		saved = [Holder{&x}][0]
	}
	assert saved.next.factor == 5
	assert holder_depth(saved) == 3
}

fn test_address_read_through_a_pointer_to_an_aggregate() {
	mut saved := Holder{}
	for f in [2, 3, 5] {
		x := Node{
			next:   saved.next
			factor: f
		}
		h := Holder{&x}
		p := &h
		saved = Holder{p.next}
	}
	assert saved.next.factor == 5
	assert holder_depth(saved) == 3
}

fn test_local_declared_in_a_branch_of_the_assigned_value() {
	mut saved := Holder{}
	for f in [2, 3, 5] {
		saved = if f > 0 {
			x := Node{
				next:   saved.next
				factor: f
			}
			Holder{&x}
		} else {
			Holder{}
		}
	}
	assert saved.next.factor == 5
	assert holder_depth(saved) == 3
}

fn test_address_written_into_a_field_of_a_local_aggregate() {
	mut saved := Chain{}
	for f in [2, 3, 5] {
		mut tmp := Chain{}
		mut x := Node{
			next:   saved.next
			factor: f
		}
		tmp.next = &x
		saved = tmp
	}
	assert saved.next.factor == 5
	assert node_depth(*saved.next) == 2
}

struct ErrHolder {
	err &IError = unsafe { nil }
}

fn fail(n int) !int {
	return error('fail ${n}')
}

fn test_implicit_err_binding_of_an_or_block() {
	mut first := ErrHolder{}
	for i in 0 .. 3 {
		mut saved := ErrHolder{}
		n := fail(i) or {
			saved = ErrHolder{&err}
			0
		}
		assert n == 0
		if i == 0 {
			first = saved
		}
	}
	// Each execution of the `or` block has an `err` of its own.
	assert first.err.msg() == 'fail 0'
}

fn test_implicit_err_binding_of_an_if_guard_else() {
	mut first := ErrHolder{}
	for i in 0 .. 3 {
		mut saved := ErrHolder{}
		if n := fail(i) {
			assert n < 0
		} else {
			saved = ErrHolder{&err}
		}
		if i == 0 {
			first = saved
		}
	}
	assert first.err.msg() == 'fail 0'
}

struct LoopState {
mut:
	i     int
	saved &Node = unsafe { nil }
}

fn test_c_style_loop_header_outlives_its_body() {
	mut depth := -1
	for state := LoopState{}; state.i < 3; state.i++ {
		mut x := Node{
			next:   state.saved
			factor: state.i
		}
		state.saved = &x
		depth = node_depth(*state.saved)
	}
	assert depth == 2
}

fn test_address_written_into_an_element_of_a_dynamic_array_local() {
	mut saved := [Holder{}]
	for f in [2, 3, 5] {
		mut tmp := [Holder{}]
		x := Node{
			next:   saved[0].next
			factor: f
		}
		tmp[0] = Holder{&x}
		// The clone copies the elements, with the address of `x` in them.
		saved = tmp.clone()
	}
	assert saved[0].next.factor == 5
	assert holder_depth(saved[0]) == 3
}

fn test_address_stored_through_dump() {
	mut saved := Holder{}
	for f in [2, 3, 5] {
		x := Node{
			next:   saved.next
			factor: f
		}
		saved = dump(Holder{&x})
	}
	assert saved.next.factor == 5
	assert holder_depth(saved) == 3
}

fn test_generated_c_preserves_pointer_storage() {
	source_path := os.join_path(os.vtmp_dir(), 'heap_storage_cgen_${os.getpid()}.v')
	defer { os.rm(source_path) or {} }
	source := [
		'module main',
		'',
		'struct StructA {',
		'\tcommands []string',
		'}',
		'',
		'struct StructB {',
		'\ts StructA',
		'}',
		'',
		'fn check_shared_copy() {',
		'\tmut src := &StructB{}',
		'\tshared copy := src',
		'\trlock copy {',
		'\t\tprintln(copy.s)',
		'\t}',
		'}',
		'',
		'struct Node {',
		'\tfactor int',
		'}',
		'',
		'struct Holder {',
		'\tnext &Node = unsafe { nil }',
		'}',
		'',
		'fn pick(ok bool) int {',
		'\tholder := if ok {',
		'\t\tx := Node{',
		'\t\t\tfactor: 7',
		'\t\t}',
		'\t\tHolder{&x}',
		'\t} else {',
		'\t\tHolder{}',
		'\t}',
		'\treturn holder.next.factor',
		'}',
		'',
		'fn main() {',
		'\tcheck_shared_copy()',
		'\tprintln(pick(true))',
		'\tcheck_interface_smartcasts()',
		'}',
	].join_lines()
	os.write_file(source_path, source + '\n' + interface_smartcast_source) or { panic(err) }
	res := os.exec([@VEXE, '-no-builtin', '-o', '-', source_path])
	assert res.exit_code == 0, res.output
	csrc := res.output
	assert csrc.contains('__shared__main__StructB* copy = (__shared__main__StructB*)__dup__shared__main__StructB')
	assert csrc.contains('*src}, sizeof(__shared__main__StructB))')
	assert !csrc.contains('__shared__main__StructB* copy = src;')
	// The block local in pick needs storage that survives the branch.
	x_decls := csrc.split_into_lines().filter(it.contains(' x = ') && it.contains('main__Node'))
	assert x_decls.len > 0 && x_decls.all(it.contains('main__Node* x = ')), x_decls.str()
	// The stringifier uses the stored object pointer directly.
	assert csrc.contains('(main__Record*)(item._object)')
	assert !csrc.contains('(main__Record**)')
	assert csrc.contains('(main__CustomRecord*)(item->_object)')
	assert !csrc.contains('(main__CustomRecord**)')
}

const interface_smartcast_source = 'interface Named { name() string }
struct Record { label string }
fn (r &Record) name() string { return r.label }
struct CustomRecord { label string }
fn (r &CustomRecord) name() string { return r.label }
fn (r &CustomRecord) str() string { return r.label }
fn render_if(item Named) string {
	if item is Record { return "\${item}" }
	return ""
}
fn render_explicit(item Named) string {
	if item is &Record { return "\${item}" }
	return ""
}
fn render_assert(item Named) string {
	assert item is Record
	return "\${item}"
}
fn render_match(item Named) string {
	return match item {
		Record { "\${item}" }
		else { "" }
	}
}
fn render_custom_str(item &Named) string {
	return match item {
		CustomRecord { item.str() }
		else { "" }
	}
}
fn check_interface_smartcasts() {
	item := Named(&Record{ label: "record" })
	println(render_if(item))
	println(render_explicit(item))
	println(render_assert(item))
	println(render_match(item))
	custom := Named(&CustomRecord{ label: "custom" })
	println(render_custom_str(&custom))
}
'

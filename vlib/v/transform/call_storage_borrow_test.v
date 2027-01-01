// vtest batch: allowed
module transform

import os
import v.gen.c as cgen
import v.parser
import v.pref
import v.types

// `mut v.field` handed to a `!` function that keeps no copy of the address must leave the
// value local `v` on the stack (issue #33845: the heap copy leaked under -autofree -gc none).
const call_storage_borrow_field_arg_source = 'module main
struct Inner { mut: n int; pointer &int = unsafe { nil } }
struct Outer { name string; mut: inner Inner }
struct Wrapper { mut: outer Outer }
struct Sink { mut: inner &Inner = unsafe { nil }; pointer &int = unsafe { nil } }
fn set_n(mut i Inner, n int) !bool {
 if n < 0 { return error("negative") }
 i.n = n
 return true
}
fn make(name string) !Outer {
 mut o := Outer{name: name}
 set_n(mut o.inner, 3)!
 return o
}
fn make_nested(name string) !Wrapper {
 mut w := Wrapper{outer: Outer{name: name}}
 set_n(mut w.outer.inner, 4)!
 return w
}
fn keep_field(mut i Inner, mut sink Sink) !bool {
 sink.inner = &i
 return true
}
fn retain_field(n int, mut sink Sink) ! {
 mut o := Outer{inner: Inner{n: n}}
 keep_field(mut o.inner, mut sink)!
}
fn keep_payload(mut i Inner, mut sink Sink) !bool {
 sink.pointer = i.pointer
 return true
}
fn retain_payload(n int, mut sink Sink) ! {
 local := n
 mut o := Outer{inner: Inner{pointer: &local}}
 keep_payload(mut o.inner, mut sink)!
}
fn main() {
 o := make("abc") or { panic("unreachable") }
 assert o.inner.n == 3
 w := make_nested("def") or { panic("unreachable") }
 assert w.outer.inner.n == 4
 mut sink := Sink{}
 retain_field(5, mut sink) or { panic("unreachable") }
 retain_payload(6, mut sink) or { panic("unreachable") }
 assert sink.inner.n == 5
 assert *sink.pointer == 6
}
'

fn call_storage_borrow_function_body(generated string, name string) string {
	headers := generated.split_into_lines().filter((it.contains(' ${name}(')
		|| it.contains(' main__${name}(')) && it.ends_with(' {'))
	assert headers.len == 1, name
	return generated.all_after(headers[0]).all_before('\n}')
}

fn test_mut_field_argument_of_storage_borrow_keeps_local_on_stack() {
	path := os.join_path(os.vtmp_dir(), 'call_storage_borrow_field_arg_${os.getpid()}.v')
	os.write_file(path, call_storage_borrow_field_arg_source)!
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = true
	t.cur_module = 'main'
	t.cur_file = path
	t.transformed_fns = []bool{len: a.nodes.len}
	t.prepare_with_pre_scans()
	mut used := map[string]bool{}
	for node in a.nodes {
		if node.kind == .fn_decl {
			used[node.value] = true
		}
	}
	t.transform_all()
	assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
	mut gen := cgen.FlatGen.new()
	generated := gen.gen_with_used(a, used, &tc)
	for name in ['make', 'make_nested'] {
		body := call_storage_borrow_function_body(generated, name)
		assert !body.contains('memdup'), '${name}: ${body}'
	}
	// A callee that keeps the field address, or a pointer held in the field, still
	// moves the matching local to the heap.
	retain_field := call_storage_borrow_function_body(generated, 'retain_field')
	assert retain_field.split_into_lines().any(it.contains(' o =') && it.contains('memdup(')), retain_field
	retain_payload := call_storage_borrow_function_body(generated, 'retain_payload')
	assert retain_payload.split_into_lines().any(it.contains(' local =')
		&& it.contains('memdup(')), retain_payload
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', 'run', path])
	assert run.exit_code == 0, run.output
}

const call_provenance_dependency_source = 'module main
struct Res { frames []u8 }
struct Row { b []u8 }
struct RowIter {
 res &Res = unsafe { nil }
mut:
 pos int
}
struct Cols { n int; idx [16]int }
fn (r &Res) rows() RowIter { return RowIter{res: r} }
fn (mut it RowIter) next() ?Row {
 if it.pos >= it.res.frames.len { return none }
 it.pos++
 return Row{b: unsafe { it.res.frames[it.pos - 1..it.pos] }}
}
fn (r Row) at(i int) !u8 {
 if i < 0 || i >= r.b.len { return error("no such column") }
 return r.b[i]
}
fn (c &Cols) is_zero(row Row, k int) !bool {
 if k < 0 || k >= c.n { return error("bad k") }
 return row.at(c.idx[k])! == 0
}
fn render(cols &Cols, row Row) !int { return int(row.at(cols.idx[0])!) }
fn resolve(n int) !Cols {
 if n > 16 { return error("too many") }
 return Cols{n: n}
}
@[noinline]
fn shape1(row Row) int {
 cols := resolve(1) or { return -1 }
 zero := cols.is_zero(row, 0) or { return -1 }
 v := render(&cols, row) or { return -1 }
 return if zero { 0 } else { v }
}
@[noinline]
fn shape2(cols &Cols, res &Res) !int {
 mut rows := res.rows()
 mut n := 0
 for {
  row := rows.next() or { break }
  if cols.is_zero(row, 0)! { continue }
  n += row.b[0]
 }
 return n
}
struct Holder { p &u8 }
struct Holders { ps []&u8 }
struct Sink {
mut:
 p &u8 = unsafe { nil }
 h &Holder = unsafe { nil }
}
fn peek(h Holder) !u8 { return *h.p }
fn peek_relay(h Holder) !bool { return peek(h)! == 42 }
fn peek_relay2(h Holder) !bool { return peek_relay(h)! == true }
@[noinline]
fn read_chain() int {
 x := u8(42)
 h := Holder{p: &x}
 ok := peek_relay2(h) or { return -1 }
 return if ok { 1 } else { 0 }
}
fn stash(h Holder, mut s Sink) !u8 {
 s.p = h.p
 return 0
}
fn stash_relay(h Holder, mut s Sink) !bool { return stash(h, mut s)! == 0 }
fn stash_relay2(h Holder, mut s Sink) !bool { return stash_relay(h, mut s)! == true }
@[noinline]
fn retain_chain(mut s Sink) int {
 x := u8(7)
 h := Holder{p: &x}
 ok := stash_relay2(h, mut s) or { return -1 }
 return if ok { 1 } else { 0 }
}
fn (h Holder) keep(mut s Sink) !u8 {
 s.p = h.p
 return 0
}
fn (h Holder) keep_relay(mut s Sink) !bool { return h.keep(mut s)! == 0 }
@[noinline]
fn retain_method(mut s Sink) int {
 x := u8(8)
 h := Holder{p: &x}
 ok := h.keep_relay(mut s) or { return -1 }
 return if ok { 1 } else { 0 }
}
fn rec_a(h Holder, n int, mut s Sink) !bool {
 if n == 0 {
  s.p = h.p
  return true
 }
 return rec_b(h, n - 1, mut s)! == true
}
fn rec_b(h Holder, n int, mut s Sink) !bool { return rec_a(h, n, mut s)! == true }
@[noinline]
fn retain_recursive(mut s Sink) int {
 x := u8(9)
 h := Holder{p: &x}
 ok := rec_a(h, 2, mut s) or { return -1 }
 return if ok { 1 } else { 0 }
}
fn keep_address(h &Holder, mut s Sink) !int {
 s.h = h
 return 0
}
@[noinline]
fn retain_address(mut s Sink) int {
 x := u8(10)
 h := Holder{p: &x}
 return keep_address(&h, mut s) or { return -1 }
}
fn id8(n u8) !u8 { return n + 0 }
fn peek_or_77(h Holder) !u8 {
 if *h.p == 77 { return error("e") }
 return *h.p
}
__global g_loop_p = &u8(unsafe { nil })
fn relay_loop_in_if(h Holders) !bool {
 return id8(if h.ps.len > 0 { for q in h.ps { g_loop_p = q } u8(1) } else { u8(0) })! == 1
}
@[noinline]
fn retain_loop_in_if() int {
 x := u8(11)
 h := Holders{ps: [&x]}
 ok := relay_loop_in_if(h) or { return -1 }
 return if ok { 1 } else { 0 }
}
fn relay_loop_in_or(h Holder) !bool {
 return id8(peek_or_77(h) or {
  for q in [h.p] { g_loop_p = q }
  u8(0)
 })! == 0
}
@[noinline]
fn retain_loop_in_or() int {
 x := u8(77)
 h := Holder{p: &x}
 ok := relay_loop_in_or(h) or { return -1 }
 return if ok { 1 } else { 0 }
}
__global g_cols = &Cols(unsafe { nil })
fn read_cols(p &Cols) !u8 { return u8(p.n) }
fn nar(n int) !u8 {
 if n < 0 { return error("n") }
 return u8(n)
}
@[noinline]
fn retain_alias_and_borrow() int {
 _ = nar(1) or { 0 }
 cols := Cols{n: 12}
 q := &cols
 g_cols = q
 return read_cols(&cols) or { 1 }
}
fn clobber() int {
 mut a := [64]int{}
 for i in 0 .. 64 { a[i] = 1000 + i }
 return a[7]
}
fn main() {
 res := &Res{frames: [u8(1), 2, 3]}
 cols := Cols{n: 1}
 assert shape1(Row{b: [u8(0)]}) == 0
 assert shape1(Row{b: [u8(5)]}) == 5
 assert shape2(&cols, res)! == 6
 assert read_chain() == 1
 mut s := Sink{}
 assert retain_chain(mut s) == 1
 clobber()
 assert *s.p == 7
 assert retain_method(mut s) == 1
 clobber()
 assert *s.p == 8
 assert retain_recursive(mut s) == 1
 clobber()
 assert *s.p == 9
 assert retain_address(mut s) == 0
 clobber()
 assert *s.h.p == 10
 assert retain_loop_in_if() == 1
 clobber()
 assert *g_loop_p == 11
 assert retain_loop_in_or() == 1
 clobber()
 assert *g_loop_p == 77
 assert retain_alias_and_borrow() == 12
 clobber()
 assert g_cols.n == 12
}
'

fn test_relayed_and_explicitly_borrowed_locals_stay_on_the_stack() {
	path := os.join_path(os.vtmp_dir(), 'call_provenance_dependency_${os.getpid()}.v')
	os.write_file(path, call_provenance_dependency_source)!
	defer { os.rm(path) or {} }
	// The helper threads of the borrow prescan need at least two jobs.
	old_vjobs := os.getenv_opt('VJOBS')
	if os.getenv('VJOBS').int() < 2 {
		os.setenv('VJOBS', '2', true)
	}
	defer {
		if value := old_vjobs {
			os.setenv('VJOBS', value, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	for parallel in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.enable_globals = true
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.enable_globals = true
		tc.collect(a)
		tc.check_semantics()
		assert tc.errors.len == 0, tc.errors.str()
		mut t := new_transformer(mut a, &tc, map[string]bool{})
		t.parallel_enabled = parallel
		t.force_borrow_prescan = parallel
		t.scope_parallel_workers = true
		t.skip_generics = true
		t.cur_module = 'main'
		t.cur_file = path
		t.transformed_fns = []bool{len: a.nodes.len}
		t.prepare_with_pre_scans()
		mut used := map[string]bool{}
		mut provenance := map[string][]bool{}
		for i, node in a.nodes {
			if node.kind != .fn_decl {
				continue
			}
			used[node.value] = true
			provenance[node.value] = (t.call_provenance_borrow_params[i] or { []bool{} }).clone()
		}
		// Each relay is proven only through the summary of the callee it hands to.
		assert provenance['Cols.is_zero'][1]
		assert provenance['peek_relay2'] == [true]
		for name in ['stash_relay', 'stash_relay2', 'Holder.keep_relay', 'rec_a', 'rec_b',
			'relay_loop_in_if', 'relay_loop_in_or'] {
			summary := provenance[name] or { []bool{} }
			assert summary.len > 0 && !summary[0], name
		}
		t.transform_all()
		assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
		mut gen := cgen.FlatGen.new()
		generated := gen.gen_with_used(a, used, &tc)
		for name in ['shape1', 'shape2', 'read_chain'] {
			body := call_storage_borrow_function_body(generated, name)
			assert !body.contains('memdup'), '${name}: ${body}'
		}
		for name in ['retain_chain', 'retain_method', 'retain_recursive', 'retain_address',
			'retain_loop_in_if', 'retain_loop_in_or', 'retain_alias_and_borrow'] {
			body := call_storage_borrow_function_body(generated, name)
			// `Cols` holds no pointers, unlike the other promoted locals.
			assert body.contains('memdup'), '${name}: ${body}'
		}
	}
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', '-enable-globals',
		'run', path])
	assert run.exit_code == 0, run.output
}

const fn_value_mut_arg_source = 'module main
struct Loop {
	fd int
mut:
	last_watched int = -1
}
type Cont = fn (mut el Loop) int
struct Slot {
	cont Cont = unsafe { nil }
}
struct Reactor {
	slots []Slot
}
struct Padded {
mut:
	pad [8]int
}
__global saved = []int{}
type Save = fn (mut el Padded) int
type View = fn (mut el Padded) []int
fn save(mut el Padded) int {
	saved = el.pad[..]
	return 1
}
fn via_save(h Save) int {
	mut el := Padded{}
	el.pad[0] = 7
	return h(mut el)
}
fn via_save_alias(h Save) int {
	cont := h
	mut el := Padded{}
	el.pad[0] = 9
	return cont(mut el)
}
fn via_view(h View) []int {
	mut el := Padded{}
	return h(mut el)
}
fn via_copy(r &Reactor) int {
	slot := r.slots[0]
	mut el := Loop{fd: 3}
	return slot.cont(mut el) + el.last_watched
}
fn via_ref(r &Reactor) int {
	slot := &r.slots[0]
	mut el := Loop{fd: 3}
	return slot.cont(mut el) + el.last_watched
}
fn via_loop(r &Reactor) int {
	mut n := 0
	for slot in r.slots {
		mut el := Loop{fd: 3}
		n += slot.cont(mut el) + el.last_watched
	}
	return n
}
fn via_cast(r &Reactor) int {
	mut cont := Cont(unsafe { nil })
	cont = r.slots[0].cont
	mut el := Loop{fd: 3}
	return cont(mut el) + el.last_watched
}
fn cont_impl(mut el Loop) int {
	el.last_watched = el.fd
	return 1
}
fn via_param(h Cont) int {
	mut el := Loop{
		fd: 3
	}
	return h(mut el) + el.last_watched
}
fn via_field(slot &Slot) int {
	mut el := Loop{
		fd: 3
	}
	return slot.cont(mut el) + el.last_watched
}
fn via_local(slot &Slot) int {
	mut el := Loop{
		fd: 3
	}
	cont := slot.cont
	return cont(mut el) + el.last_watched
}
fn get_view(mut el Padded) []int {
	el.pad[0] = 3
	return el.pad[..]
}
fn main() {
	assert via_view(get_view)[0] == 3
	assert via_save(save) == 1
	assert saved[0] == 7
	assert via_save_alias(save) == 1
	assert saved[0] == 9
	slot := &Slot{
		cont: cont_impl
	}
	assert via_param(slot.cont) == 4
	assert via_field(slot) == 4
	assert via_local(slot) == 4
	r := &Reactor{slots: [Slot{cont: cont_impl}]}
	assert via_copy(r) == 4
	assert via_ref(r) == 4
	assert via_loop(r) == 4
	assert via_cast(r) == 4
}
'

fn test_fn_value_callee_borrows_mut_argument() {
	path := os.join_path(os.vtmp_dir(), 'fn_value_mut_arg_${os.getpid()}.v')
	os.write_file(path, fn_value_mut_arg_source)!
	defer { os.rm(path) or {} }
	for parallel in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.enable_globals = true
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.enable_globals = true
		tc.collect(a)
		tc.check_semantics()
		assert tc.errors.len == 0, tc.errors.str()
		mut t := new_transformer(mut a, &tc, map[string]bool{})
		t.parallel_enabled = parallel
		t.scope_parallel_workers = true
		t.skip_generics = true
		t.cur_module = 'main'
		t.cur_file = path
		t.transformed_fns = []bool{len: a.nodes.len}
		t.prepare_with_pre_scans()
		mut used := map[string]bool{}
		for node in a.nodes {
			if node.kind == .fn_decl { used[node.value] = true }
		}
		t.transform_all()
		assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
		mut gen := cgen.FlatGen.new()
		generated := gen.gen_with_used(a, used, &tc)
		for name in ['via_view', 'via_save', 'via_save_alias'] {
			body := call_storage_borrow_function_body(generated, name)
			assert body.contains('memdup'), '${name}: ${body}'
		}
		for name in ['via_param', 'via_field', 'via_local', 'via_copy', 'via_ref', 'via_loop',
			'via_cast'] {
			body := call_storage_borrow_function_body(generated, name)
			assert !body.contains('memdup'), '${name}: ${body}'
		}
	}
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', '-enable-globals',
		'run', path])
	assert run.exit_code == 0, run.output
}

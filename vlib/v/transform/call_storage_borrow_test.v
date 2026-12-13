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

fn call_storage_borrow_field_arg_body(generated string, name string) string {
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
		body := call_storage_borrow_field_arg_body(generated, name)
		assert !body.contains('memdup('), '${name}: ${body}'
	}
	// A callee that keeps the field address, or a pointer held in the field, still
	// moves the matching local to the heap.
	retain_field := call_storage_borrow_field_arg_body(generated, 'retain_field')
	assert retain_field.split_into_lines().any(it.contains(' o =') && it.contains('memdup(')), retain_field
	retain_payload := call_storage_borrow_field_arg_body(generated, 'retain_payload')
	assert retain_payload.split_into_lines().any(it.contains(' local =')
		&& it.contains('memdup(')), retain_payload
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', 'run', path])
	assert run.exit_code == 0, run.output
}

const call_storage_borrow_result_source = 'module main
struct Row { payload []u8 }
struct Cols { n int; idx [16]int }
struct Payload { pointer &int }
struct Envelope { inner Payload }
struct Sink { mut: pointer &int = unsafe { nil } }
fn (row Row) at(i int) !u8 {
 if i < 0 || i >= row.payload.len { return error("no column") }
 return row.payload[i]
}
fn (cols &Cols) is_zero(row Row) !bool { return row.at(cols.idx[0])! == 0 }
fn zero_from_cols(cols &Cols, row Row) !bool { return row.at(cols.idx[0])! == 0 }
fn resolve_cols() !Cols { return Cols{n: 1} }
fn read_receiver(row Row) int {
 cols := Cols{n: 1}
 zero := cols.is_zero(row) or { return -1 }
 return if zero { 0 } else { 1 }
}
fn read_argument(row Row) int {
 cols := Cols{n: 1}
 zero := zero_from_cols(cols, row) or { return -1 }
 return if zero { 0 } else { 1 }
}
fn read_unwrapped(row Row) int {
 cols := resolve_cols() or { return -1 }
 zero := cols.is_zero(row) or { return -1 }
 return if zero { 0 } else { 1 }
}
fn (cols &Cols) slice(row Row) ![]u8 {
 index := cols.idx[0]
 _ = row.at(index)!
 return row.payload[index..]
}
fn read_slice(row Row) []u8 {
 cols := Cols{n: 1}
 _ = row.at(0) or { return []u8{} }
 return cols.slice(row) or { return []u8{} }
}
fn (cols &Cols) slice_direct(row Row) ![]u8 {
 _ = row.at(cols.idx[0])!
 return row.payload[cols.idx[0]..]
}
fn read_slice_direct(row Row) []u8 {
 cols := Cols{n: 1}
 _ = row.at(0) or { return []u8{} }
 return cols.slice_direct(row) or { return []u8{} }
}
fn retain_copy(copy Payload, mut sink Sink) !bool {
 sink.pointer = copy.pointer
 return true
}
fn (envelope &Envelope) retain(mut sink Sink) !bool {
 return retain_copy(envelope.inner, mut sink)
}
fn retain_payload(value int, mut sink Sink) {
 local := value
 envelope := Envelope{inner: Payload{pointer: &local}}
 _ = envelope.retain(mut sink) or { return }
}
fn retain_argument(mut envelope Envelope, mut sink Sink) !bool {
 return retain_copy(envelope.inner, mut sink)
}
fn retain_indirect_receiver(value int, mut sink Sink) {
 local := value
 envelope := Envelope{inner: Payload{pointer: &local}}
 alias := &envelope
 _ = (*alias).retain(mut sink) or { return }
}
fn retain_indirect_argument(value int, mut sink Sink) {
 local := value
 mut envelope := Envelope{inner: Payload{pointer: &local}}
 alias := &envelope
 _ = retain_argument(mut *alias, mut sink) or { return }
}
fn retain_loop_receiver(value int, mut sink Sink) {
 local := value
 mut items := [Envelope{inner: Payload{pointer: &local}}]!
 for mut item in items {
  _ = item.retain(mut sink) or { return }
 }
}
fn retain_loop_argument(value int, mut sink Sink) {
 local := value
 mut items := [Envelope{inner: Payload{pointer: &local}}]!
 for mut item in items {
  _ = retain_argument(mut item, mut sink) or { return }
 }
}
fn retain_receiver(cols &Cols) !&Cols { return cols }
fn escaping_receiver() &Cols {
 cols := Cols{n: 1}
 return retain_receiver(cols) or { panic("unreachable") }
}
fn main() {
 mut sink := Sink{}
 retain_payload(11, mut sink)
 assert *sink.pointer == 11
 retain_indirect_receiver(12, mut sink)
 assert *sink.pointer == 12
 retain_indirect_argument(13, mut sink)
 assert *sink.pointer == 13
 retain_loop_receiver(14, mut sink)
 assert *sink.pointer == 14
 retain_loop_argument(15, mut sink)
 assert *sink.pointer == 15
}
'

fn call_storage_borrow_result_function_body(generated string, name string) string {
	headers := generated.split_into_lines().filter((it.contains(' ${name}(') || it.contains(' main__${name}(')) && it.ends_with(' {'))
	assert headers.len == 1, name
	return generated.all_after(headers[0]).all_before('\n}')
}

fn test_consumed_result_keeps_proven_storage_borrows_without_losing_embedded_aliases() {
	path := os.join_path(os.vtmp_dir(), 'call_storage_borrow_result_${os.getpid()}.v')
	os.write_file(path, call_storage_borrow_result_source)!
	defer { os.rm(path) or {} }
	for parallel in [false, true] {
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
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
		for i, node in a.nodes {
			if node.kind != .fn_decl { continue }
			used[node.value] = true
			// Direct receiver reads in returned slice bounds remain conservative.
			if node.value == 'Cols.slice_direct' {
				summary := t.fixed_array_borrow_params[i] or { []bool{} }
				assert summary.len == 0 || !summary[0], node.value
			}
			if node.value in ['Cols.is_zero', 'zero_from_cols', 'Cols.slice', 'Envelope.retain',
				'retain_argument'] {
				summary := t.fixed_array_borrow_params[i] or { []bool{} }
				assert summary.len > 0, node.value
				assert summary[0], node.value
			}
		}
		t.transform_all()
		assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
		mut gen := cgen.FlatGen.new()
		generated := gen.gen_with_used(a, used, &tc)
		for name in ['read_receiver', 'read_argument', 'read_unwrapped', 'read_slice'] {
			body := call_storage_borrow_result_function_body(generated, name)
			assert !body.contains('memdup('), '${name}: ${body}'
		}
		for name in ['retain_payload', 'retain_indirect_receiver', 'retain_indirect_argument',
			'retain_loop_receiver', 'retain_loop_argument', 'escaping_receiver', 'read_slice_direct'] {
			body := call_storage_borrow_result_function_body(generated, name)
			if name.starts_with('retain_') {
				assert body.split_into_lines().any(it.contains('local =') && it.contains('memdup(')), body
			} else {
				assert body.contains('memdup('), '${name}: ${body}'
			}
		}
	}
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', 'run', path])
	assert run.exit_code == 0, run.output
}

fn test_imported_result_borrow_has_no_per_call_heap_allocation() {
	root := os.join_path(os.vtmp_dir(), 'imported_result_borrow_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'storagecols'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "borrow_fixture" }')!
	os.write_file(os.join_path(root, 'storagecols', 'cols.v'), 'module storagecols
pub struct Row { pub: payload []u8 }
pub struct Cols { idx [16]int }
fn (row Row) at(i int) !u8 {
 if i >= row.payload.len { return error("no column") }
 return row.payload[i]
}
pub fn (cols &Cols) is_zero(row Row) !bool { return row.at(cols.idx[0])! == 0 }
pub fn zero(cols &Cols, row Row) !bool { return row.at(cols.idx[0])! == 0 }
pub fn resolve() !Cols { return Cols{} }
')!
	os.write_file(os.join_path(root, 'main.v'), 'module main
import storagecols
@[noinline]
fn read_method(row storagecols.Row) int {
 cols := storagecols.Cols{}
 zero := cols.is_zero(row) or { return -1 }
 return if zero { 0 } else { 1 }
}
@[noinline]
fn read_parameter(row storagecols.Row) int {
 cols := storagecols.Cols{}
 zero := storagecols.zero(cols, row) or { return -1 }
 return if zero { 0 } else { 1 }
}
@[noinline]
fn read_or(row storagecols.Row) int {
 cols := storagecols.resolve() or { return -1 }
 zero := cols.is_zero(row) or { return -1 }
 return if zero { 0 } else { 1 }
}
fn main() {
 one := storagecols.Row{payload: [u8(1)]}
 zero := storagecols.Row{payload: [u8(0)]}
 empty := storagecols.Row{}
 assert read_method(one) == 1
 assert read_parameter(one) == 1
 assert read_or(one) == 1
 assert read_method(zero) == 0
 assert read_parameter(zero) == 0
 assert read_or(zero) == 0
 assert read_method(empty) == -1
 assert read_parameter(empty) == -1
 assert read_or(empty) == -1
 before := gc_heap_usage().total_bytes
 mut sum := 0
 for _ in 0 .. 2000 {
  sum += read_method(one) + read_parameter(one) + read_or(one)
 }
 assert gc_heap_usage().total_bytes == before
 assert sum == 6000
}
')!
	main := os.join_path(root, 'main.v')
	program := os.join_path(root, 'borrow')
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', '-b', 'c', '-o',
		program, 'run', main])
	assert run.exit_code == 0, run.output
	generated := os.read_file('${program}.c')!
	for name in ['read_method', 'read_parameter', 'read_or'] {
		body := call_storage_borrow_result_function_body(generated, name)
		assert !body.contains('memdup('), '${name}: ${body}'
	}
}

// Issue #32124: a local is kept on the stack when it is handed, as `&local`, to
// a storage-borrowing parameter, or when its provenance reaches only callee
// parameters that relay it to narrow Result calls which retain nothing.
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
			body := call_storage_borrow_result_function_body(generated, name)
			assert !body.contains('memdup('), '${name}: ${body}'
		}
		for name in ['retain_chain', 'retain_method', 'retain_recursive', 'retain_address',
			'retain_loop_in_if', 'retain_loop_in_or', 'retain_alias_and_borrow'] {
			body := call_storage_borrow_result_function_body(generated, name)
			assert body.contains('memdup('), '${name}: ${body}'
		}
	}
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', '-enable-globals',
		'run', path])
	assert run.exit_code == 0, run.output
}

module transform

import os
import v.gen.c as cgen
import v.parser
import v.pref
import v.types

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
}
'

fn call_provenance_dependency_function_body(generated string, name string) string {
	headers := generated.split_into_lines().filter((it.contains(' ${name}(')
		|| it.contains(' main__${name}(')) && it.ends_with(' {'))
	assert headers.len == 1, name
	return generated.all_after(headers[0]).all_before('\n}')
}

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
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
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
		for name in ['stash_relay', 'stash_relay2', 'Holder.keep_relay', 'rec_a', 'rec_b'] {
			summary := provenance[name] or { []bool{} }
			assert summary.len > 0 && !summary[0], name
		}
		t.transform_all()
		assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
		mut gen := cgen.FlatGen.new()
		generated := gen.gen_with_used(a, used, &tc)
		for name in ['shape1', 'shape2', 'read_chain'] {
			body := call_provenance_dependency_function_body(generated, name)
			assert !body.contains('memdup('), '${name}: ${body}'
		}
		for name in ['retain_chain', 'retain_method', 'retain_recursive', 'retain_address'] {
			body := call_provenance_dependency_function_body(generated, name)
			assert body.contains('memdup('), '${name}: ${body}'
		}
	}
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', 'run', path])
	assert run.exit_code == 0, run.output
}

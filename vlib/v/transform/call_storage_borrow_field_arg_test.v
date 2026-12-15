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

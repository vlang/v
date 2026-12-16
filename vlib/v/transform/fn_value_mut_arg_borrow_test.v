module transform

import os
import v.gen.c as cgen
import v.parser
import v.pref
import v.types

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
fn main() {
	slot := &Slot{
		cont: cont_impl
	}
	assert via_param(slot.cont) == 4
	assert via_field(slot) == 4
	assert via_local(slot) == 4
}
'

fn fn_value_mut_arg_function_body(generated string, name string) string {
	headers := generated.split_into_lines().filter((it.contains(' ${name}(') || it.contains(' main__${name}(')) && it.ends_with(' {'))
	assert headers.len == 1, name
	return generated.all_after(headers[0]).all_before('\n}')
}

fn test_fn_value_callee_borrows_mut_argument() {
	path := os.join_path(os.vtmp_dir(), 'fn_value_mut_arg_${os.getpid()}.v')
	os.write_file(path, fn_value_mut_arg_source)!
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
		for node in a.nodes {
			if node.kind == .fn_decl { used[node.value] = true }
		}
		t.transform_all()
		assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
		mut gen := cgen.FlatGen.new()
		generated := gen.gen_with_used(a, used, &tc)
		for name in ['via_param', 'via_field', 'via_local'] {
			body := fn_value_mut_arg_function_body(generated, name)
			assert !body.contains('memdup('), '${name}: ${body}'
		}
	}
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', 'run', path])
	assert run.exit_code == 0, run.output
}

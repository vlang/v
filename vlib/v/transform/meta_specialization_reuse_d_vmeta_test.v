// vtest vflags: -d vmeta
module transform

import os
import v.flat
import v.parser
import v.pref
import v.types

fn test_meta_retained_specialization_is_reused_inside_scoped_batch() {
	$if v3_no_parallel ? {
		return
	}
	$if linux && arm64 {
		return
	}
	path := os.join_path(os.vtmp_dir(), 'meta_retained_specialization_${os.getpid()}.v')
	os.write_file(path, 'fn retained[T](value T) T { return value }
fn wrapper[T](value T) T { return retained[T](value) }
fn main() {}
')!
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	args := [flat.source_type_int]
	mut initial := new_transformer(mut a, &tc, map[string]bool{})
	initial.prepare()
	retained := initial.cached_generic_fn_decls()['retained'] or { panic('missing retained') }
	retained_id := initial.emit_generic_fn_specialization(retained, args)
	assert a.specialized_fn_nodes.len == 1
	retained_name := a.node(retained_id).value
	// The final pass starts with a fresh specialization table. Its scoped
	// workers also have empty AST specialization maps, hiding this earlier node.
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.prepare()
	t.parallel_monomorphize = false
	t.scope_parallel_workers = true
	t.scoped_monomorphize = true
	t.direct_monomorph_specs = direct_monomorph_spec_budget
	t.defer_nested_generic_emissions = true
	wrapper := t.cached_generic_fn_decls()['wrapper'] or { panic('missing wrapper') }
	t.request_generic_fn_specialization(wrapper, args)
	assert t.pending_generic_fn_specs.len == 1
	mut emitted := GenericFnSpecBoolMap{}
	mut generated := []string{}
	assert t.drain_pending_generic_fn_specs(map[u32]GenericStructDecl{}, map[u32]GenericSumDecl{}, mut emitted, mut generated)
	assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
	assert isnil(a.worker_pool)
	assert t.pending_generic_fn_specs.len == 0
	assert a.specialized_fn_nodes.len == 2
	assert a.nodes.filter(it.kind == .fn_decl && it.value == retained_name).len == 1
	assert a.specialized_fn_nodes[int(retained_id)]
	wrapper_id := t.generic_fn_spec_nodes.get(generic_fn_spec_key(wrapper.key, args)) or {
		panic('missing wrapper instance')
	}
	assert wrapper_id != retained_id
	assert a.node(wrapper_id).value == specialized_generic_fn_value(wrapper.node.value, args)
	// A later request must keep the original root, not relocate it as if a worker
	// had appended a duplicate. Reuse also retains dependency reachability.
	t.request_generic_fn_specialization(retained, args)
	assert t.pending_generic_fn_specs.len == 0
	assert t.generic_fn_spec_nodes.get(generic_fn_spec_key(retained.key, args))? == retained_id
	assert t.used_fn_contains_name(retained_name)
}

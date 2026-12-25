// vtest batch: allowed
module types

import os
import v.flat
import v.parser
import v.pref

fn test_ierror_cache_owner_and_scoped_payload_context() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.cur_file = 'first.v'
	tc.cur_module = 'pkg'
	tc.structs[flat.source_type_id('pkg.Payload')] = []StructField{}
	payload := tc.ierror_compat_cache_key(flat.source_type_id('Payload'))
	assert payload.owner_id == flat.source_type_id('pkg.Payload')
	assert payload.scope.len == 0
	first := tc.ierror_compat_cache_key(flat.source_type_id('Error'))
	assert first.owner_id == flat.source_type_id('Error')
	tc.cur_file = 'second.v'
	assert tc.ierror_compat_cache_key(flat.source_type_id('Error')).scope != first.scope
	tc.cur_file = 'first.v'
	tc.cur_module = 'other'
	assert tc.ierror_compat_cache_key(flat.source_type_id('Error')).scope != first.scope
	assert tc.ierror_compat_cache_key(flat.source_type_id('pkg.Error')).scope.len == 0
	tc.cur_file = ''
	tc.cur_module = ''
	assert tc.ierror_compat_cache_key(flat.source_type_id('MessageError')).scope.len > 0
}

fn test_ierror_cache_base_priority_and_overlay_merge_own_scoped_entries() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.cur_file = 'query.v'
	tc.cur_module = 'main'
	error_id := flat.source_type_id('Error')
	payload_id := flat.source_type_id('Payload')
	error_key := tc.ierror_compat_cache_key(error_id)
	payload_key := tc.ierror_compat_cache_key(payload_id)
	mut base := new_type_cache(false)
	base.remember_ierror_compat_entry(error_key, -1)
	base.remember_ierror_compat_entry(payload_key, 1)
	tc.type_cache = new_type_cache_with_base(false, base)
	mut overlay := tc.type_cache
	overlay.remember_ierror_compat_entry(error_key, 1)
	overlay.remember_ierror_compat_entry(payload_key, -1)
	assert !tc.named_type_compatible_with_ierror(error_id)
	assert tc.named_type_compatible_with_ierror(payload_id)
	tc.restore_type_cache_base()
	assert tc.named_type_compatible_with_ierror(error_id)
	assert !tc.named_type_compatible_with_ierror(payload_id)
	// Clearing the old overlay must not release the parent's merged context table.
	overlay.clear_ierror_compat_entries()
	assert tc.named_type_compatible_with_ierror(error_id)
}

fn test_source_error_embed_keys_keep_qualified_and_file_scope_rules() {
	owner_id := flat.source_type_id('Holder')
	local := source_error_embed_lookup_key(owner_id, 'holder.v', '')
	assert local == source_error_embed_entry_key(owner_id, 'holder.v', '')
	assert source_error_embed_lookup_key(owner_id, 'holder.v', 'main') == source_error_embed_entry_key(owner_id, '', '')
	assert source_error_embed_lookup_key(flat.source_type_id('main.Holder'), 'other.v', 'other') == source_error_embed_entry_key(owner_id, '', '')
	assert source_error_embed_lookup_key(flat.source_type_id('pkg.Holder'), 'holder.v', 'other') == source_error_embed_entry_key(owner_id, '', 'pkg')
	assert source_error_embed_lookup_key(owner_id, 'holder.v', 'builtin') == source_error_embed_entry_key(owner_id, '', 'builtin')
}

fn test_source_error_embed_worker_cleanup_keeps_frozen_owner_tables() {
	owner_id := flat.source_type_id('Holder')
	key := source_error_embed_entry_key(owner_id, 'holder.v', '')
	mut frozen := new_type_cache(false)
	remember_type_query_scope_entry(mut frozen.source_error_embed_entries, key, 1)
	frozen.source_error_embed_indexed = true
	mut worker := new_type_cache(false)
	worker.source_error_embed_entries = frozen.source_error_embed_entries
	worker.source_error_embed_indexed = true
	worker.source_error_embed_shared = true
	worker.free_source_error_embed_entries()
	assert (type_query_scope_entry(frozen.source_error_embed_entries, key) or { 0 }) == 1
	assert !worker.source_error_embed_indexed
}

fn test_struct_error_shadow_flags_use_exact_source_identity() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.cur_module = 'pkg'
	shadow_id := flat.source_type_id('pkg.Shadowed')
	other_id := flat.source_type_id('other.Shadowed')
	tc.set_struct_fields(shadow_id, []StructField{}, []string{}, []string{}, map[string]string{}, true)
	tc.set_struct_fields(other_id, []StructField{}, []string{}, []string{}, map[string]string{}, false)
	assert tc.struct_error_embeds_shadow_builtin[shadow_id]
	assert !tc.struct_error_embeds_shadow_builtin[other_id]
	assert !tc.struct_error_embeds_shadow_builtin[flat.source_type_id('&pkg.Shadowed')]
	assert tc.named_type_has_non_builtin_error_embed(shadow_id)
	// Qualification must probe the resolved spelling ID, retaining the same
	// module lookup that the previous string-keyed metadata used.
	assert tc.named_type_has_non_builtin_error_embed(flat.source_type_id('Shadowed'))
	assert !tc.named_type_has_non_builtin_error_embed(other_id)
	worker := tc.fork_for_parallel_codegen()
	assert worker.struct_error_embeds_shadow_builtin[shadow_id]
	assert worker.named_type_has_non_builtin_error_embed(shadow_id)
	// Numeric keys and scalar values need only a map clone when promoting the
	// side metadata out of an arena; its payload contains no borrowed strings.
	cloned := tc.struct_error_embeds_shadow_builtin.clone()
	tc.struct_error_embeds_shadow_builtin.clear()
	assert cloned[shadow_id]
	assert !cloned[other_id]
}

fn generic_param_cache_fixture() !&flat.FlatAst {
	path := os.join_path(os.vtmp_dir(), 'v_generic_param_cache_${os.getpid()}.v')
	os.write_file(path, 'struct Box[T] { value T }
fn plain(value int) int { return value }
fn identity[U](value U) U { return value }
fn (box Box[T]) get() T { return box.value }
fn main() {
	_ := plain(1)
	_ := identity(2)
}
')!
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	return a
}

fn test_generic_param_cache_keeps_empty_and_inferred_parameters() {
	a := generic_param_cache_fixture()!
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	plain_id := tc.fn_decl_short_name_ids['plain'] or { panic('missing plain declaration') }
	identity_id := tc.fn_decl_short_name_ids['identity'] or { panic('missing identity declaration') }
	get_id := tc.fn_decl_short_name_ids['get'] or { panic('missing get declaration') }
	assert plain_id in tc.enclosing_generic_params_by_node
	assert tc.enclosing_generic_params_by_node[plain_id] == []u32{}
	assert 'plain' !in tc.fn_generic_params
	assert tc.enclosing_generic_params_by_node[identity_id] == generic_param_ids(['U'])
	// The method's generic parameter comes from its receiver rather than a `[T]` fn list.
	assert a.nodes[get_id].generic_params().len == 0
	assert tc.enclosing_generic_params_by_node[get_id] == generic_param_ids(['T'])
	assert !tc.node_has_enclosing_generic_param(flat.NodeId(plain_id), 'T')
	assert tc.node_has_enclosing_generic_param(flat.NodeId(get_id), 'T')
}

fn test_library_reachability_keeps_inferred_generic_receiver_roots() {
	a := generic_param_cache_fixture()!
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	file := a.nodes[a.file_node_ids[0]].value
	get_id := tc.fn_decl_short_name_ids['get'] or { panic('missing get declaration') }
	get := a.nodes[get_id]
	// No call reaches this method, but its receiver's generic body must still be checked.
	assert get.generic_params().len == 0
	tc.skip_unreachable_library_bodies({
		file: true
	}, []string{}, true)
	assert tc.reachable_library_fns[get.value]
	tc.cur_file = file
	assert !tc.skips_library_body(get)
}

fn test_library_reachability_keeps_top_level_compile_messages() {
	path := os.join_path(os.vtmp_dir(), 'v_library_compile_messages_${os.getpid()}.v')
	os.write_file(path, 'module dependency
\$compile_error("library error")
\$compile_warn("library warning")
fn unused() {
	\$compile_error("unreachable error")
}
')!
	defer { os.rm(path) or {} }
	for follow_names in [false, true] {
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.collect(a)
		tc.diagnostic_files[path] = true
		tc.skip_unreachable_library_bodies({
			path: true
		}, []string{}, follow_names)
		tc.check_semantics()
		assert tc.errors.len == 1, tc.errors.str()
		assert tc.errors[0].msg == 'library error', tc.errors.str()
		assert tc.errors[0].kind == .compile_error
		assert tc.notices.any(it.msg == 'library warning' && it.severity == 'warning:'), tc.notices.str()
	}
}

fn test_library_reachability_follows_references_without_literal_or_declaration_names() {
	root := os.join_path(os.vtmp_dir(), 'v_library_reference_names_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	main_path := os.join_path(root, 'main.v')
	library_path := os.join_path(root, 'dependency.v')
	os.write_file(main_path, 'module main
import dependency { value_target, CastTarget }
struct Record { field_name int }
fn accept(parameter_name int) {}
fn main() {
	_ := "literal_name"
	_ := Record{field_name: 1}
	callback := value_target
	callback()
	item := dependency.Item{}
	_ := item.method_target
	dependency.direct_target()
	_ := CastTarget(1)
}
')!
	os.write_file(library_path, 'module dependency
pub struct Item {}
pub fn literal_name() {}
pub fn parameter_name() {}
pub fn field_name() {}
pub fn value_target() {}
pub fn direct_target() {}
pub fn (item Item) method_target() {}
pub fn CastTarget(value int) int { return value }
')!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_files([main_path, library_path])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.skip_unreachable_library_bodies({
		library_path: true
	}, []string{}, true)
	for name in ['literal_name', 'parameter_name', 'field_name'] {
		assert !tc.reachable_library_fns['dependency.${name}'], name
	}
	for name in ['value_target', 'direct_target', 'Item.method_target', 'CastTarget'] {
		assert tc.reachable_library_fns['dependency.${name}'], name
	}
}

fn test_generic_diagnostic_walks_share_instantiation_without_changing_notices() {
	path := os.join_path(os.vtmp_dir(), 'v_generic_diagnostic_walks_${os.getpid()}.v')
	os.write_file(path, 'fn diagnostics[T](value T) T {
	\$if T is int {
		\$compile_error("integer specialization")
		\$compile_warn("integer warning")
	}
	return value
}
fn main() { _ := diagnostics(1) }
')!
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut original := TypeChecker.new(a)
	original.collect(a)
	mut shared := TypeChecker.new(a)
	shared.collect(a)
	mut call_id := flat.empty_node
	for idx, node in a.nodes {
		if node.kind == .call && node.children_count > 0
			&& a.child_node(&node, 0).value == 'diagnostics' {
			call_id = flat.NodeId(idx)
			break
		}
	}
	assert call_id != flat.empty_node
	call := a.node(call_id)
	info := CallInfo{ name: 'diagnostics' }
	original.check_instantiated_generic_as_casts(info,
		original.generic_compile_error_instantiation(call, info) or { panic('missing generic instance') })
	original.check_instantiated_generic_noinit_structs(call_id, info,
		original.generic_compile_error_instantiation(call, info) or { panic('missing generic instance') })
	original.check_instantiated_generic_ordering_ops(call, info,
		original.generic_compile_error_instantiation(call, info) or { panic('missing generic instance') })
	original.check_instantiated_generic_compile_errors(call_id, call,
		original.generic_compile_error_instantiation(call, info) or { panic('missing generic instance') })
	original.check_instantiated_generic_compile_warnings(original.generic_compile_error_instantiation(call, info) or { panic('missing generic instance') })
	shared.check_instantiated_generic_diagnostics(call_id, call, info)
	assert original.errors.len == 1, original.errors.str()
	assert original.errors[0].msg == 'integer specialization'
	assert original.notices.any(it.msg == 'integer warning')
	assert shared.errors == original.errors
	assert shared.notices == original.notices
	assert shared.generic_decl_file == original.generic_decl_file
}

fn test_generic_instantiation_falls_back_for_uncached_declarations() {
	a := generic_param_cache_fixture()!
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	for name in ['plain', 'identity'] {
		decl_id := tc.fn_decl_short_name_ids[name] or { panic('missing ${name} declaration') }
		mut call_id := flat.empty_node
		for idx, node in a.nodes {
			if node.kind == .call && node.children_count > 0 {
				callee := a.child_node(&node, 0)
				if callee.kind == .ident && callee.value == name {
					call_id = flat.NodeId(idx)
					break
				}
			}
		}
		assert call_id != flat.empty_node
		call := a.node(call_id)
		info := CallInfo{ name: name }
		// Force both the node-indexed path and the fallback used by generated nodes.
		tc.fn_generic_params.delete(name)
		if name == 'plain' {
			assert tc.generic_compile_error_instantiation(call, info) == none
			tc.enclosing_generic_params_by_node.delete(decl_id)
			assert tc.generic_compile_error_instantiation(call, info) == none
			continue
		}
		cached := tc.generic_compile_error_instantiation(call, info) or {
			panic('missing cached generic instantiation')
		}
		assert cached.generic_params == generic_param_ids(['U'])
		assert cached.concrete_args_text() == ['int']
		tc.enclosing_generic_params_by_node.delete(decl_id)
		fallback := tc.generic_compile_error_instantiation(call, info) or {
			panic('missing uncached generic instantiation')
		}
		assert fallback.decl_id == cached.decl_id
		assert fallback.generic_params == cached.generic_params
		assert fallback.concrete_args_text() == cached.concrete_args_text()
		assert fallback.symbol_types.ids == cached.symbol_types.ids
	}
}

fn reflected_generic_method_fixture(argument string) !&flat.FlatAst {
	path := os.join_path(os.vtmp_dir(), 'v_reflected_generic_method_${os.getpid()}.v')
	os.write_file(path, 'module main
struct Context { mut: value int }
struct App {}
fn (_ App) index(mut ctx &Context) {}
fn call[A](app A, mut ptr &Context, mut val Context) {
	\$for method in A.methods {
		if method.name == "index" {
			app.\$method(mut ${argument})
		}
	}
}
fn main() {
	mut val := Context{}
	mut ptr := &val
	call(App{}, mut ptr, mut val)
}
')!
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	return a
}

fn test_recollect_checks_reflected_generic_arguments_again() {
	valid := reflected_generic_method_fixture('ptr')!
	invalid := reflected_generic_method_fixture('val')!
	mut tc := TypeChecker.new(valid)
	tc.collect(valid)
	call_id := tc.fn_decl_short_name_ids['call'] or { panic('missing call declaration') }
	tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()

	mut fresh := TypeChecker.new(invalid)
	fresh.collect(invalid)
	fresh.check_semantics_opt(false)
	assert fresh.errors.len == 1, fresh.errors.str()
	assert fresh.errors[0].kind == .call_arg_mismatch

	tc.collect(invalid)
	assert tc.fn_decl_short_name_ids['call'] == call_id
	tc.check_semantics_opt(false)
	assert tc.errors.len == 1, tc.errors.str()
	assert tc.errors[0].kind == .call_arg_mismatch
	assert tc.errors[0].msg == fresh.errors[0].msg
}

fn test_generic_method_metadata_routes_remain_independent() {
	a := flat.FlatAst.new()
	for route in 0 .. 3 {
		mut tc := TypeChecker.new(&a)
		name := if route == 1 { 'Alias' } else { 'Box' }
		key := if route == 2 { 'Box[u8].read' } else { '${name}.read' }
		tc.fn_ret_types[key] = tc.parse_type(flat.source_type_u64)
		if route == 0 {
			tc.struct_generic_params[flat.source_type_id('Box')] = generic_param_ids(['T'])
		} else if route == 1 {
			tc.type_alias_generic_params[flat.source_type_id('Alias')] = generic_param_ids(['T'])
		} else {
			tc.register_generated_fn_param_types(key, []Type{})
		}
		info := tc.resolve_generic_struct_method(flat.source_type_id('${name}[u8]'), 'read') or { panic('missing route ${route}') }
		assert info.name == key
		assert info.return_type.name() == 'u64'
	}
}

fn test_plain_signatures_and_aliases_do_not_supply_generic_parameters() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('Concrete'), flat.source_type_id('Box'))
	tc.fn_ret_types['Box.read'] = tc.parse_type(flat.source_type_u64)
	tc.fn_param_types['Box.read'] = []Type{}
	assert tc.resolve_generic_struct_method(flat.source_type_id('Box[u8]'), 'read') == none
	assert tc.resolve_generic_struct_method(flat.source_type_id('Concrete'), 'read') == none
}

fn test_comptime_method_call_cache_preserves_declaration_and_ordered_arguments() {
	mut calls := map[u64][]ComptimeMethodCallInstance{}
	decl := flat.NodeId(1)
	other_decl := flat.NodeId(2)
	integer := flat.source_type_id('int')
	text := flat.source_type_id('string')
	callback := flat.source_type_id('fn (int, string)')
	assert remember_comptime_method_call(mut calls, decl, [integer, text])
	assert !remember_comptime_method_call(mut calls, decl, [integer, text])
	assert remember_comptime_method_call(mut calls, decl, [text, integer])
	assert remember_comptime_method_call(mut calls, decl, [integer, integer])
	assert remember_comptime_method_call(mut calls, decl, [integer])
	assert remember_comptime_method_call(mut calls, decl, [callback])
	assert remember_comptime_method_call(mut calls, decl, [integer, text, integer])
	assert remember_comptime_method_call(mut calls, other_decl, [integer, text])
	assert remember_comptime_method_call(mut calls, decl, []u32{})
	assert !remember_comptime_method_call(mut calls, decl, []u32{})
	assert remember_comptime_method_call(mut calls, decl, [u32(0)])
	assert !remember_comptime_method_call(mut calls, decl, [u32(0)])
	mut instances := 0
	for _, bucket in calls {
		instances += bucket.len
	}
	assert instances == 9
}

fn test_comptime_method_call_cache_verifies_hash_collisions_and_fork_snapshots() {
	mut calls := map[u64][]ComptimeMethodCallInstance{}
	decl := flat.NodeId(1)
	other_decl := flat.NodeId(2)
	integer := flat.source_type_id('int')
	text := flat.source_type_id('string')
	mut args := [integer, text]
	key := comptime_method_call_key(decl, args)
	// Seed nonmatching instances in the requested hash bucket to force collisions
	// without relying on a particular hash or adding a test-only cache API.
	calls[key] = [
		ComptimeMethodCallInstance{
			decl_id: other_decl
			args:    [integer, text]
		},
		ComptimeMethodCallInstance{
			decl_id: decl
			args:    [text, integer]
		},
		ComptimeMethodCallInstance{
			decl_id: decl
			args:    [integer]
		},
	]
	mut fork := clone_checked_comptime_method_calls(calls)
	assert remember_comptime_method_call(mut fork, decl, args)
	assert !remember_comptime_method_call(mut fork, decl, args)
	assert calls[key].len == 3
	assert fork[key].len == 4
	args[0] = text
	assert fork[key][3].args == [integer, text]
	mut nested := clone_checked_comptime_method_calls(fork)
	assert !remember_comptime_method_call(mut nested, decl, [integer, text])
	assert remember_comptime_method_call(mut calls, decl, [integer, text])
	assert remember_comptime_method_call(mut fork, other_decl, [text])
	assert remember_comptime_method_call(mut nested, other_decl, [text])
	fork.clear()
	calls.clear()
	assert !remember_comptime_method_call(mut nested, decl, [integer, text])
	assert !remember_comptime_method_call(mut nested, other_decl, [text])
	assert remember_comptime_method_call(mut calls, decl, [integer, text])
}

fn test_qualification_cache_preserves_context_and_late_generic_declarations() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.qualify_name_cache = &QualifyNameCache{}
	tc.resolution_type_mode = true
	tc.cur_module = 'generic'
	tc.cur_file = 'generic.v'
	assert tc.qualify_name('Cell') == 'Cell'
	assert tc.qualify_name('[]Cell') == '[]Cell'
	tc.structs[flat.source_type_id('generic.Cell')] = []StructField{}
	assert tc.qualify_name('Cell') == 'generic.Cell'
	assert tc.qualify_name('[]Cell') == '[]generic.Cell'
	tc.cur_module = 'caller'
	tc.cur_file = 'caller.v'
	assert tc.qualify_name('Cell') == 'Cell'
	tc.structs[flat.source_type_id('caller.Cell')] = []StructField{}
	assert tc.qualify_name('[]Cell') == '[]caller.Cell'
	tc.cur_module = 'generic'
	tc.cur_file = 'generic.v'
	assert tc.qualify_name('[]Cell') == '[]generic.Cell'
	for name in ['int', 'string', 'voidptr', 'u128'] {
		assert tc.qualify_name(name) == tc.qualify_name_uncached(name)
	}
}

fn test_numeric_qualification_preserves_builtin_set_and_string_cache_interoperation() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.qualify_name_cache = &QualifyNameCache{}
	tc.cur_module = 'names'
	tc.cur_file = 'names.v'
	for name in ['i8', 'u8', 'int', 'i16', 'i32', 'i64', 'u16', 'u32', 'u64', 'f32', 'f64', 'map',
		'nil', 'bool', 'char', 'i128', 'rune', 'u128', 'uint', 'void', 'none', 'isize', 'usize',
		'array', 'string', 'voidptr', 'charptr', 'byteptr'] {
		id := flat.source_type_id(name)
		assert tc.qualify_type_name(id) == id
		assert tc.qualify_name(name) == name
	}
	for name in ['unknown', 'generic', 'Cell', ' int', ''] {
		id := flat.source_type_id(name)
		qualified := tc.qualify_type_name(id)
		assert flat.source_type_name(qualified) == 'names.${name}'
		assert tc.qualify_name(name) == flat.source_type_name(qualified)
		assert tc.qualify_type_name(id) == qualified
	}
	tc.qualify_name_cache = unsafe { nil }
	assert tc.qualify_type_name(flat.source_type_id('Cell')) == flat.source_type_id('names.Cell')
	assert tc.qualify_type_name(flat.source_type_u64) == flat.source_type_u64
}

fn test_numeric_qualification_keeps_file_imports_separate() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.qualify_name_cache = &QualifyNameCache{}
	tc.cur_module = 'main'
	tc.structs[flat.source_type_id('one.Cell')] = []StructField{}
	tc.structs[flat.source_type_id('two.Cell')] = []StructField{}
	tc.cur_file = 'one.v'
	tc.register_file_import('dep', 'one')
	tc.cur_file = 'two.v'
	tc.register_file_import('dep', 'two')
	id := flat.source_type_id('dep.Cell')
	array_id := flat.source_type_id('[]dep.Cell')
	for _ in 0 .. 3 {
		tc.cur_file = 'one.v'
		assert tc.qualify_type_name(id) == flat.source_type_id('one.Cell')
		assert tc.qualify_name('dep.Cell') == 'one.Cell'
		assert tc.qualify_type_name(array_id) == flat.source_type_id('[]one.Cell')
		tc.cur_file = 'two.v'
		assert tc.qualify_name('dep.Cell') == 'two.Cell'
		assert tc.qualify_type_name(id) == flat.source_type_id('two.Cell')
		assert tc.qualify_type_name(array_id) == flat.source_type_id('[]two.Cell')
	}
}

fn test_numeric_qualification_invalidates_for_module_mode_and_late_types() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.qualify_name_cache = &QualifyNameCache{}
	tc.resolution_type_mode = true
	tc.cur_file = 'shared.v'
	tc.cur_module = 'generic'
	id := flat.source_type_id('Cell')
	array_id := flat.source_type_id('[]Cell')
	assert tc.qualify_type_name(id) == id
	assert tc.qualify_type_name(array_id) == array_id
	tc.structs[flat.source_type_id('generic.Cell')] = []StructField{}
	assert tc.qualify_type_name(id) == flat.source_type_id('generic.Cell')
	assert tc.qualify_type_name(array_id) == flat.source_type_id('[]generic.Cell')
	tc.cur_module = 'caller'
	assert tc.qualify_type_name(id) == id
	tc.resolution_type_mode = false
	assert tc.qualify_type_name(id) == flat.source_type_id('caller.Cell')
	tc.resolution_type_mode = true
	assert tc.qualify_type_name(id) == id
	tc.structs[flat.source_type_id('caller.Cell')] = []StructField{}
	assert tc.qualify_type_name(array_id) == flat.source_type_id('[]caller.Cell')
	tc.cur_module = 'generic'
	assert tc.qualify_type_name(array_id) == flat.source_type_id('[]generic.Cell')
}

fn test_numeric_resolution_qualification_preserves_global_fallback_and_local_priority() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.qualify_name_cache = &QualifyNameCache{}
	tc.cur_module = 'generic'
	tc.cur_file = 'generic.v'
	global_id := flat.source_type_id('Cell')
	local_id := flat.source_type_id('generic.Cell')
	tc.structs[flat.source_type_id('Cell')] = []StructField{}
	// The resolution helper keeps an existing capitalized global even while
	// ordinary registration qualification still adds the current module.
	assert tc.qualify_type_name(global_id) == local_id
	assert tc.qualify_resolution_type_name(global_id) == global_id
	assert tc.qualify_resolution_type_name(global_id) == global_id
	tc.structs[flat.source_type_id('generic.Cell')] = []StructField{}
	assert tc.qualify_resolution_type_name(global_id) == local_id
	tc.structs[flat.source_type_id('lower')] = []StructField{}
	assert tc.qualify_resolution_type_name(flat.source_type_id('lower')) == flat.source_type_id('generic.lower')
	assert tc.qualify_resolution_type_name(flat.source_type_id('Missing')) == flat.source_type_id('generic.Missing')
	assert tc.qualify_resolution_type_name(u32(0)) == flat.source_type_id('generic.')
	assert tc.qualify_resolution_type_name(flat.source_type_int) == flat.source_type_int
	tc.resolution_type_mode = true
	missing_id := flat.source_type_id('Missing')
	assert tc.qualify_resolution_type_name(missing_id) == missing_id
	tc.cur_module = 'main'
	assert tc.qualify_resolution_type_name(global_id) == global_id
}

// Two fixed arrays whose length is written as the same const spelling (`[size]int`)
// but resolves to different lengths share `ArrayFixed.name()`, yet must fold to
// different C representations. The c_type cache must therefore key on semantic
// identity, not on the textual name.
fn test_c_type_cache_distinguishes_same_named_fixed_arrays() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)

	t3 := Type(ArrayFixed{
		elem_type: &Type(int_)
		len:       3
		len_expr:  'size'
	})
	t5 := Type(ArrayFixed{
		elem_type: &Type(int_)
		len:       5
		len_expr:  'size'
	})

	// Same source spelling: this is what a textual cache key would collapse.
	assert t3.name() == t5.name()
	assert t3.name() == '[size]int'

	c3 := tc.c_type(t3)
	c5 := tc.c_type(t5)

	// The second lookup must not receive the first type's cached C representation.
	assert c3 != c5, 'c_type folded [3]int and [5]int to the same C type: ${c3}'
	assert c3.ends_with('_3'), c3
	assert c5.ends_with('_5'), c5

	// Re-querying returns the same per-type result (cache hit stays correct).
	assert tc.c_type(t3) == c3
	assert tc.c_type(t5) == c5
}

// Interning the same semantic type twice yields the same cached C representation.
fn test_c_type_cache_reuses_entry_for_equal_types() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	first := Type(ArrayFixed{
		elem_type: &Type(int_)
		len:       7
		len_expr:  'n'
	})
	again := Type(ArrayFixed{
		elem_type: &Type(int_)
		len:       7
		len_expr:  'n'
	})
	assert tc.c_type(first) == tc.c_type(again)
}

fn test_c_type_cache_preserves_types_after_recent_slot_eviction() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	mut expected := []string{}
	for size in 1 .. 2050 {
		expected << tc.c_type(Type(ArrayFixed{
			elem_type: &Type(int_)
			len:       size
			len_expr:  'size'
		}))
	}
	for i, name in expected {
		assert name.ends_with('_${i + 1}')
		assert tc.c_type(Type(ArrayFixed{
			elem_type: &Type(int_)
			len:       i + 1
			len_expr:  'size'
		})) == name
	}
}

fn test_private_c_struct_names_keep_the_struct_tag() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	stat_type := Type(Struct{
		name_id: flat.source_type_id('C.__stat64')
	})
	assert tc.c_type(stat_type) == 'struct __stat64'
}

fn test_wsa_data_keeps_the_windows_struct_tag() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	wsa_data_type := Type(Struct{
		name_id: flat.source_type_id('C.WSAData')
	})
	assert tc.c_type(wsa_data_type) == 'struct WSAData'
}

fn test_private_typedef_c_struct_names_keep_the_typedef_name() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.c_typedef_structs[flat.source_type_id('C._Foo')] = true
	typedef_type := Type(Struct{
		name_id: flat.source_type_id('C._Foo')
	})
	assert tc.c_type(typedef_type) == '_Foo'
}

fn test_tagged_c_unions_keep_the_union_keyword() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	for name in ['C.__ReplyUnion__demo_subsystem', 'C.payload', 'C.payload_s'] {
		id := flat.source_type_id(name)
		tc.unions[id] = true
		typ := Type(Struct{ name_id: id })
		assert tc.c_type(typ) == 'union ${name[2..]}'
		assert tc.c_type(Type(Pointer{ base_type: &typ })) == 'union ${name[2..]}*'
		// Exercise the cached representation as well as the first lookup.
		assert tc.c_type(typ) == 'union ${name[2..]}'
	}
}

fn test_typedef_c_unions_keep_the_typedef_name() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	id := flat.source_type_id('C.__ReplyAlias_t')
	tc.unions[id] = true
	tc.c_typedef_structs[id] = true
	typ := Type(Struct{ name_id: id })
	assert tc.c_type(typ) == '__ReplyAlias_t'
	assert tc.c_type(Type(Pointer{ base_type: &typ })) == '__ReplyAlias_t*'
}

fn test_receiver_pattern_cache_keys_keep_source_argument_order_and_context() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.cur_file = 'caller.v'
	tc.cur_module = 'main'
	tc.fn_context.generic_params = generic_param_ids(['T'])
	first := flat.source_type_id('Item[int]')
	second := flat.source_type_id('Item[string]')
	ordered := tc.generic_receiver_pattern_cache_key(flat.source_type_id('Box'), [
		first,
		second,
	], 'take')
	reversed := tc.generic_receiver_pattern_cache_key(flat.source_type_id('Box'), [
		second,
		first,
	], 'take')
	shorter := tc.generic_receiver_pattern_cache_key(flat.source_type_id('Box'), [first], 'take')
	empty := tc.generic_receiver_pattern_cache_key(flat.source_type_id('Box'), []u32{}, 'take')
	empty_arg := tc.generic_receiver_pattern_cache_key(flat.source_type_id('Box'), [u32(0)], 'take')
	keys := {
		ordered:   1
		reversed:  2
		shorter:   3
		empty:     4
		empty_arg: 5
	}
	assert keys.len == 5
	assert keys[ordered] == 1
	assert keys[reversed] == 2
	tc.cur_file = 'other.v'
	assert tc.generic_receiver_pattern_cache_key(flat.source_type_id('Box'), [first, second], 'take') != ordered
	tc.cur_file = 'caller.v'
	tc.cur_module = 'other'
	assert tc.generic_receiver_pattern_cache_key(flat.source_type_id('Box'), [first, second], 'take') != ordered
	tc.cur_module = 'main'
	tc.fn_context.generic_params = generic_param_ids(['U'])
	assert tc.generic_receiver_pattern_cache_key(flat.source_type_id('Box'), [first, second], 'take') != ordered
}

fn test_wrapped_single_letter_concrete_types_preserve_their_semantic_type() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.cur_module = 'single'
	tc.cur_file = 'single.v'
	tc.structs[flat.source_type_id('single.M')] = []StructField{}
	for prefix in ['!', '?', '&', '[]', 'chan ', 'thread '] {
		for _ in 0 .. 2 {
			parsed := tc.parse_resolution_type(flat.source_type_id('${prefix}M'))
			assert parsed.name() == '${prefix}single.M'
			assert parsed !is Unknown
		}
	}
	assert tc.parse_type(flat.source_type_id('!single.M')) is ResultType
	assert tc.parse_type(flat.source_type_id('?single.M')) is OptionType
	assert tc.parse_type(flat.source_type_id('[2]single.M')) is ArrayFixed
	assert tc.parse_type(flat.source_type_id('single.T')) is Unknown
	assert tc.parse_type(flat.source_type_id('!single.T')) is ResultType
	assert tc.parse_type(flat.source_type_id('?single.T')) is OptionType
}

fn test_node_cache_reset_clears_string_slots_and_set_bits() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	for n in [0, 1, 257, 33] {
		tc.reset_node_caches(n)
		assert tc.resolved_calls.len == n
		assert tc.resolved_call_set.len == n
		for i in 0 .. n {
			assert tc.resolved_calls[i] == 0
			assert !tc.resolved_call_set[i]
			tc.resolved_calls[i] = flat.source_type_id('previous.call')
			tc.resolved_call_set[i] = true
		}
	}
}

fn test_seeded_field_types_preserve_direct_precedence_and_generic_substitution() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Inner')] = [StructField{ name: 'value', typ: Type(bool_) }]
	tc.structs[flat.source_type_id('Outer')] = [
		StructField{ name: 'Inner', typ: Type(Struct{ name_id: flat.source_type_id('Inner') }), is_embed: true },
		StructField{ name: 'value', typ: Type(int_) },
		StructField{ name: 'value', typ: Type(string_) },
	]
	tc.structs[flat.source_type_id('Box')] = [StructField{ name: 'item', typ: unknown_type('T') }]
	tc.structs[flat.source_type_id('Promoted')] = [
		StructField{ name: 'Inner', typ: Type(Struct{ name_id: flat.source_type_id('Inner') }) },
	]
	tc.struct_generic_params[flat.source_type_id('Box')] = generic_param_ids(['T'])
	mut expected := []string{}
	for owner in ['Outer', 'Box[int]', 'Box[string]'] {
		field := if owner == 'Outer' { 'value' } else { 'item' }
		expected << flat.source_type_name(tc.struct_field_type_name(flat.source_type_id(owner), field)?)
	}
	tc.clear_field_lookup_cache()
	tc.cache_direct_struct_field_types()
	tc.scope_parallel_check_workers = true
	mut worker := tc.fork_for_parallel_check()
	assert worker.type_cache.struct_field_shared.len == tc.type_cache.struct_field_shared.len
	assert worker.type_cache.struct_field_shared.len > 0
	assert worker.type_cache.struct_field_complete[flat.source_type_id('Inner')]
	assert !worker.type_cache.struct_field_complete[flat.source_type_id('Outer')]
	assert !worker.type_cache.struct_field_complete[flat.source_type_id('Promoted')]
	assert worker.struct_field_type(flat.source_type_id('Inner'), 'missing') == none
	assert worker.struct_field_type(flat.source_type_id('Promoted'), 'value')? == Type(bool_)
	for i, owner in ['Outer', 'Box[int]', 'Box[string]'] {
		field := if owner == 'Outer' { 'value' } else { 'item' }
		assert flat.source_type_name(worker.struct_field_type_name(flat.source_type_id(owner), field)?) == expected[i]
	}
	worker.clear_field_lookup_cache()
	assert tc.type_cache.struct_field_shared.len > 0
	assert tc.type_cache.struct_field_complete[flat.source_type_id('Inner')]
	tc.structs[flat.source_type_id('Inner')] << StructField{ name: 'missing', typ: Type(string_) }
	tc.clear_field_lookup_cache()
	assert tc.struct_field_type(flat.source_type_id('Inner'), 'missing')? == Type(string_)
}

fn test_field_cache_handles_collisions_missing_fields_and_invalidation() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Box')] = [
		StructField{ name: 'abba', typ: Type(int_) },
		StructField{ name: 'acca', typ: Type(string_) },
	]
	for _ in 0 .. 3 {
		assert tc.struct_field_type(flat.source_type_id('Box'.clone()), 'abba'.clone())? == Type(int_)
		assert tc.struct_field_type(flat.source_type_id('Box'), 'acca')? == Type(string_)
		assert tc.struct_field_type(flat.source_type_id('Box'), 'adda') == none
	}
	tc.structs[flat.source_type_id('Box')] = [StructField{ name: 'adda', typ: Type(bool_) }]
	tc.clear_field_lookup_cache()
	assert tc.struct_field_type(flat.source_type_id('Box'), 'adda')? == Type(bool_)
	assert tc.struct_field_type(flat.source_type_id('Box'), 'acca') == none
}

fn test_type_text_id_cache_keeps_colliding_ids_and_file_context_distinct() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.type_cache.parse_enabled = true
	tc.cur_module = 'app'
	tc.cur_file = 'one.v'
	tc.structs[flat.source_type_id('one.Item')] = []StructField{}
	tc.structs[flat.source_type_id('two.Item')] = []StructField{}
	tc.register_file_import('dep', 'one')
	item_id := flat.source_type_id('dep.Item')
	mut collision_id := u32(0)
	mut collision_name := ''
	// Spellings now own their IDs. Find a real collision in the bounded front cache.
	for i in 0 .. 8192 {
		name := 'collision.Item_${item_id}_${i}'
		id := flat.source_type_id(name)
		if id != item_id && id & 4095 == item_id & 4095 {
			collision_id = id
			collision_name = name
			break
		}
	}
	assert collision_id != 0
	tc.structs[flat.source_type_id(collision_name)] = []StructField{}
	for _ in 0 .. 3 {
		assert tc.parse_type_ref(item_id).name() == 'one.Item'
		assert tc.parse_type_ref(collision_id).name() == collision_name
		assert tc.parse_type_ref(flat.source_type_string).name() == 'string'
		assert tc.parse_type_ref(flat.source_type_bool).name() == 'bool'
	}
	tc.cur_file = 'two.v'
	tc.register_file_import('dep', 'two')
	assert tc.parse_type_ref(item_id).name() == 'two.Item'
	tc.cur_file = 'one.v'
	assert tc.parse_type_ref(item_id).name() == 'one.Item'
}

fn test_parse_type_cache_keeps_context_components_without_joined_keys() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.type_cache.parse_enabled = true
	tc.cur_file = 'one.v'
	tc.cur_module = 'one'
	// Nominal names require the source context; builtin scalars do not.
	tc.structs[flat.source_type_id('one.Item')] = []StructField{}
	tc.structs[flat.source_type_id('two.Item')] = []StructField{}
	assert tc.parse_type(flat.source_type_id('Item')).name() == 'one.Item'
	assert tc.parse_type(flat.source_type_id('Item')).name() == 'one.Item'
	assert tc.type_cache.parse_entries.len == 1

	tc.cur_module = 'two'
	assert tc.parse_type(flat.source_type_id('Item')).name() == 'two.Item'
	assert tc.type_cache.parse_entries.len == 2

	tc.cur_file = 'two.v'
	assert tc.parse_type(flat.source_type_id('Item')).name() == 'two.Item'
	assert tc.type_cache.parse_entries.len == 3
}

fn test_parse_resolution_type_prefers_file_import_over_known_short_symbol() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('token.Pos')] = []StructField{}
	tc.structs[flat.source_type_id('v.token.Pos')] = []StructField{}
	tc.structs[flat.source_type_id('Box')] = []StructField{}
	tc.cur_file = 'ast.v'
	tc.cur_module = 'v.ast'
	tc.register_file_import('token', 'v.token')

	assert tc.parse_resolution_type(flat.source_type_id('token.Pos')).name() == 'v.token.Pos'
	assert tc.parse_resolution_type(flat.source_type_id('[]token.Pos')).name() == '[]v.token.Pos'
	assert tc.parse_resolution_type(flat.source_type_id('?token.Pos')).name() == '?v.token.Pos'
	assert tc.parse_resolution_type(flat.source_type_id('Box[token.Pos]')).name() == 'Box[v.token.Pos]'
}

fn test_parse_resolution_type_in_file_does_not_require_an_active_file_cursor() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('token.Pos')] = []StructField{}
	tc.structs[flat.source_type_id('v.token.Pos')] = []StructField{}
	tc.cur_file = 'parser.v'
	tc.cur_module = 'parser'
	tc.register_file_import('token', 'v.token')
	tc.file_modules['parser.v'] = 'parser'
	tc.cur_file = ''
	tc.cur_module = ''

	assert tc.parse_resolution_type_in_file(flat.source_type_id('token.Pos'), 'parser.v').name() == 'v.token.Pos'
	tc.fn_type_files['parser.read'] = 'parser.v'
	tc.fn_type_modules['parser.read'] = 'parser'
	for text in ['', '!', '?', 'int', 'bool', 'string', 'voidptr', '&[]u8', '?int', '![]string'] {
		fresh := tc.fork_type_parse_view('parser.v', 'parser')
		expected := fresh.parse_resolution_type(flat.source_type_id(text))
		assert tc.parse_resolution_type_in_file(flat.source_type_id(text), 'parser.v') == expected
		assert tc.fn_signature_type('parser.read', flat.source_type_id(text)) == expected
	}
	assert tc.fn_signature_type('parser.read', flat.source_type_id('token.Pos')).name() == 'v.token.Pos'
}

fn test_parse_thread_type_qualifies_concrete_payloads() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.cur_file = 'fixturetest.v'
	tc.cur_module = 'fixturetest'
	tc.structs[flat.source_type_id('fixturetest.FixtureResult')] = []StructField{}

	assert tc.parse_type(flat.source_type_id('thread FixtureResult')).name() == 'thread fixturetest.FixtureResult'
	assert tc.parse_type(flat.source_type_id('thread ?FixtureResult')).name() == 'thread ?fixturetest.FixtureResult'
	assert tc.parse_type(flat.source_type_id('thread T')).name() == 'thread T'
}

fn test_alias_target_parsing_preserves_declaration_module() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.cur_module = 'caller'
	tc.cur_file = 'caller.v'
	tc.type_alias_modules[flat.source_type_id('dep.Alias')] = 'dep'
	tc.structs[flat.source_type_id('caller.Item')] = []StructField{}
	tc.structs[flat.source_type_id('dep.Item')] = []StructField{}
	for text in ['int', 'string', ' &[]u8 ', '?int', '![]string', 'shared int', 'Item', '&Item'] {
		fresh := tc.fork_type_parse_view('caller.v', 'dep')
		expected := if text == 'shared int' {
			Type(Pointer{ base_type: &Type(int_) })
		} else {
			fresh.parse_type(flat.source_type_id(text))
		}
		parsed := tc.parse_alias_type(flat.source_type_id('dep.Alias'), flat.source_type_id(text))
		assert parsed is Alias
		assert parsed.name() == 'dep.Alias'
		assert *parsed.base_type == expected
	}
	assert tc.parse_alias_target_type(flat.source_type_id('dep.Alias'), flat.source_type_id('Item')).name() == 'dep.Item'
	assert tc.cur_module == 'caller'
}

fn test_context_independent_container_types_match_declaration_views() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.cur_file = 'caller.v'
	tc.cur_module = 'caller'
	tc.file_modules['dep.v'] = 'dep'
	tc.type_alias_modules[flat.source_type_id('dep.Alias')] = 'dep'
	tc.fn_type_files['dep.read'] = 'dep.v'
	tc.fn_type_modules['dep.read'] = 'dep'
	assert context_independent_type(0)
	for text in ['map[string]int', '?map[string][]u8', '[]map[int]&string', '[32]u8', '&[2][3]int',
		'map[[4]u8][]map[string]bool'] {
		assert context_independent_type(flat.source_type_id(text))
		fresh := tc.fork_type_parse_view('dep.v', 'dep')
		expected := fresh.parse_resolution_type(flat.source_type_id(text))
		assert tc.parse_resolution_type_in_file(flat.source_type_id(text), 'dep.v') == expected
		assert tc.fn_signature_type('dep.read', flat.source_type_id(text)) == expected
		alias_typ := tc.parse_alias_type(flat.source_type_id('dep.Alias'), flat.source_type_id(text))
		assert alias_typ is Alias
		assert *alias_typ.base_type == fresh.parse_type(flat.source_type_id(text))
	}
	for text in ['map', 'array', 'map[string]Item', 'map[Key]int', 'map[string]int ', '[size]int',
		'[2 + 3]int', '[0x10]int', 'map[string', '[2', '[2]'] {
		assert !context_independent_type(flat.source_type_id(text))
	}
}

fn test_parse_resolution_fn_type_preserves_nested_main_type_lock() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Context')] = []StructField{}
	tc.structs[flat.source_type_id('veb.Context')] = []StructField{}
	tc.cur_file = 'veb/middleware.v'
	tc.cur_module = 'veb'

	locked := tc.parse_resolution_type(flat.source_type_id('fn (mut main.Context) bool'))
	assert locked is FnType
	assert locked.params.len == 1
	locked_param := locked.params[0].typ
	if locked_param is Pointer {
		assert locked_param.base_type.name() == 'Context'
	} else {
		assert false, locked_param.name()
	}
	assert locked.params.map(it.is_mut) == [true]

	local := tc.parse_resolution_type(flat.source_type_id('fn (mut Context) bool'))
	assert local is FnType
	local_param := local.params[0].typ
	if local_param is Pointer {
		assert local_param.base_type.name() == 'veb.Context'
	} else {
		assert false, local_param.name()
	}
}

fn test_parse_resolution_main_alias_uses_alias_declaration_scope() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Context')] = []StructField{}
	tc.struct_modules[flat.source_type_id('Context')] = 'main'
	tc.structs[flat.source_type_id('veb.Context')] = []StructField{}
	tc.struct_modules[flat.source_type_id('veb.Context')] = 'veb'
	tc.type_aliases.set_id(flat.source_type_id('AliasContext'), flat.source_type_id('Context'))
	tc.type_alias_modules[flat.source_type_id('AliasContext')] = 'main'
	tc.cur_file = 'veb/veb.v'
	tc.cur_module = 'veb'

	locked := tc.parse_resolution_type(flat.source_type_id('main.AliasContext'))
	if locked is Alias {
		assert locked.name() == 'AliasContext'
		assert locked.base_type is Struct
		assert locked.base_type.name() == 'Context'
	} else {
		assert false, locked.name()
	}
	assert tc.c_type(locked) == 'main__Context'
}

fn test_embedded_field_type_trusts_collected_embed_metadata() {
	field := StructField{
		name:     'Middleware[Context]'
		typ:      Type(Struct{
			name_id: flat.source_type_id('veb.Middleware[veb.Context]')
		})
		is_embed: true
	}
	embedded := embedded_field_type(field) or { panic('missing embedded field type') }
	assert embedded.name() == 'veb.Middleware[veb.Context]'
}

fn test_receiver_embeds_through_alias() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Context')] = [
		StructField{
			name:     'Context'
			typ:      Type(Struct{
				name_id: flat.source_type_id('veb.Context')
			})
			is_embed: true
		},
	]
	actual := Type(Alias{
		name_id:   flat.source_type_id('AliasContext')
		base_type: &Type(Struct{
			name_id: flat.source_type_id('Context')
		})
	})
	expected := Type(Pointer{
		base_type: &Type(Struct{
			name_id: flat.source_type_id('veb.Context')
		})
	})
	assert tc.receiver_embeds(actual, expected)
}

fn test_parse_resolution_type_handles_locked_main_generic_application() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.struct_generic_params[flat.source_type_id('StructType')] = generic_param_ids(['T'])
	tc.cur_file = 'decode.v'
	tc.cur_module = 'json2'

	assert tc.parse_resolution_type(flat.source_type_id('main.StructType[string]')).name() == 'StructType[string]'
	assert tc.parse_resolution_type(flat.source_type_id('main.StructType[main.string]')).name() == 'StructType[string]'
	assert tc.parse_type(flat.source_type_id('main.StructType[string]')).name() == 'StructType[string]'
}

fn test_type_cache_overlay_rebinds_resolution_type_views() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.type_cache.parse_enabled = true
	tc.cur_file = 'main.v'
	tc.cur_module = 'main'
	tc.structs[flat.source_type_id('Item')] = []StructField{}

	assert tc.parse_resolution_type(flat.source_type_id('Item')).name() == 'Item'
	base := tc.type_cache
	base_view := tc.resolution_type_views.by_file['main.v'] or { panic('missing base view') }
	assert base_view.type_cache == base

	tc.freeze_type_cache_for_forks()
	overlay := tc.type_cache
	assert overlay != base
	assert overlay.base == base
	assert tc.resolution_type_views.by_file.len == 0
	assert tc.parse_resolution_type(flat.source_type_id('[]Item')).name() == '[]Item'
	overlay_view := tc.resolution_type_views.by_file['main.v'] or { panic('missing overlay view') }
	assert overlay_view.type_cache == overlay

	tc.unfreeze_type_cache_after_forks()
	assert tc.type_cache == base
	assert tc.resolution_type_views.by_file.len == 0
	assert tc.parse_resolution_type(flat.source_type_id('?Item')).name() == '?Item'
	restored_view := tc.resolution_type_views.by_file['main.v'] or {
		panic('missing restored view')
	}
	assert restored_view.type_cache == base
}

fn test_type_cache_restore_preserves_disabled_resolution_type_views() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)

	tc.disable_resolution_type_view_cache()
	tc.freeze_type_cache_for_forks()
	assert isnil(tc.resolution_type_views)
	tc.unfreeze_type_cache_after_forks()
	assert isnil(tc.resolution_type_views)

	tc.reset_resolution_type_view_cache()
	tc.freeze_type_cache_for_forks()
	assert !isnil(tc.resolution_type_views)
	tc.disable_resolution_type_view_cache()
	assert isnil(tc.resolution_type_views)

	tc.unfreeze_type_cache_after_forks()
	assert isnil(tc.resolution_type_views)
}

fn test_type_cache_overlay_can_be_discarded_without_publishing_entries() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.type_cache.parse_enabled = true
	tc.cur_file = 'main.v'
	tc.cur_module = 'main'

	assert tc.parse_type(flat.source_type_int).name() == 'int'
	base := tc.type_cache
	base_entries := base.parse_entries.len
	tc.freeze_type_cache_for_forks()
	assert tc.parse_type(flat.source_type_string).name() == 'string'
	assert tc.type_cache.parse_entries.len > 0

	tc.discard_type_cache_overlay_after_forks()
	assert tc.type_cache == base
	assert base.parse_entries.len == base_entries
}

fn test_c_type_cache_uses_existing_named_type_identity() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	typ := Type(Struct{
		name_id: flat.source_type_id('sample.Item')
	})
	assert tc.c_type(typ) == 'sample__Item'
	assert tc.c_type(typ) == 'sample__Item'
	assert tc.type_cache.c_entries.len == 1
}

fn test_c_type_recent_cache_distinguishes_reassigned_sum_payloads() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	mut typ := Type(Struct{
		name_id: flat.source_type_id('mcp.Request')
	})
	assert tc.c_type(typ) == 'mcp__Request'
	typ = Type(Struct{
		name_id: flat.source_type_id('http.Request')
	})
	assert tc.c_type(typ) == 'http__Request'
}

fn test_semantic_type_interner_uses_structural_identity() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	first_id, first := tc.intern_type(Type(Map{
		key_type:   &Type(string_)
		value_type: &Type(Array{
			elem_type: &Type(int_)
		})
	}))
	second_id, second := tc.intern_type(Type(Map{
		key_type:   &Type(string_)
		value_type: &Type(Array{
			elem_type: &Type(int_)
		})
	}))
	assert first_id == second_id
	assert semantic_types_equal(first, second)

	int_alias, _ := tc.intern_type(Type(Alias{
		name_id:   flat.source_type_id('sample.Number')
		base_type: &Type(int_)
	}))
	string_alias, _ := tc.intern_type(Type(Alias{
		name_id:   flat.source_type_id('sample.Number')
		base_type: &Type(string_)
	}))
	assert int_alias != string_alias
}

fn test_fn_param_mutability_participates_in_type_identity() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	immutable := Type(tc.fn_type([Type(int_)], &Type(void_), [false]))
	mutable := Type(tc.fn_type([Type(int_)], &Type(void_), [true]))
	default_immutable := Type(tc.fn_type([Type(int_)], &Type(void_), []bool{}))

	assert immutable.name() == 'fn(int)'
	assert mutable.name() == 'fn(mut int)'
	assert semantic_types_equal(immutable, default_immutable)
	assert semantic_type_hash(immutable) == semantic_type_hash(default_immutable)
	assert !semantic_types_equal(immutable, mutable)
	assert semantic_type_hash(immutable) != semantic_type_hash(mutable)
	immutable_id, _ := tc.intern_type(immutable)
	mutable_id, _ := tc.intern_type(mutable)
	assert immutable_id != mutable_id
	assert tc.c_type(immutable) == 'fn_ptr:void|i64'
	assert tc.c_type(mutable) == 'fn_ptr:void|i64*'

	cloned := clone_owned_type(mutable)
	assert cloned is FnType
	cloned_fn := cloned as FnType
	assert cloned_fn.params.map(it.is_mut) == [true]
	assert cloned.name() == 'fn(mut int)'
}

fn test_c_type_cache_keys_composite_types_by_type_id() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	typ := Type(Pointer{
		base_type: &Type(Struct{
			name_id: flat.source_type_id('sample.Item')
		})
	})
	assert tc.c_type(typ) == 'sample__Item*'
	entries_after_first := tc.type_cache.c_entries.len
	assert entries_after_first >= 2
	assert tc.c_type(typ) == 'sample__Item*'
	assert tc.type_cache.c_entries.len == entries_after_first
}

fn test_type_name_is_lazily_cached_by_type_id() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	typ := Type(Map{
		key_type:   &Type(string_)
		value_type: &Type(Array{
			elem_type: &Type(int_)
		})
	})
	first := tc.type_name(typ)
	second := tc.type_name(typ)
	assert first == flat.source_type_id('map[string][]int')
	assert first == second
}

fn test_recursive_callback_alias_parses_once_and_keeps_its_abi() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('Handlers'), flat.source_type_id('map[string]fn (Handlers) int'))
	tc.type_cache.parse_enabled = true

	typ := tc.parse_type(flat.source_type_id('Handlers'))
	assert typ is Alias
	base := (typ as Alias).base_type
	assert base is Map
	callback := (base as Map).value_type
	assert callback is FnType
	param := (callback as FnType).params[0].typ
	assert param is Alias
	assert (param as Alias).name() == 'Handlers'
	assert tc.c_type(param) == 'map'
	assert tc.parse_type(flat.source_type_id('Handlers')).name() == 'Handlers'
	assert tc.type_cache.alias_parse_stack.len == 0
}

fn test_fn_type_with_spaced_empty_parameter_list_has_no_void_parameter() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)

	typ := tc.parse_type(flat.source_type_id('fn ( ) int'))
	assert typ is FnType
	fn_typ := typ as FnType
	assert fn_typ.params.len == 0
	assert fn_typ.return_type.name() == 'int'
	assert Type(fn_typ).name() == 'fn() int'
}

fn test_voidptr_is_not_implicitly_compatible_with_callback_type() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)

	void_pointer := tc.parse_type(flat.source_type_voidptr)
	callback := tc.parse_type(flat.source_type_id('fn ()'))
	assert !tc.type_compatible(void_pointer, callback)
}

fn test_postfix_fixed_array_of_generic_struct_parses_before_generic_application() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	generic := tc.parse_type(flat.source_type_id('arc.Arc[Resource]'))
	assert generic is Struct
	assert generic.name() == 'arc.Arc[Resource]'
	nested_map := tc.parse_type(flat.source_type_id('map[string]map[string]arc.Arc[Resource]'))
	assert nested_map is Map
	inner_map := (nested_map as Map).value_type
	assert inner_map is Map
	inner_value := (inner_map as Map).value_type
	assert inner_value is Struct
	assert inner_value.name() == 'arc.Arc[Resource]'
	typ := tc.parse_type(flat.source_type_id('arc.Arc[Resource][2]'))
	assert typ is ArrayFixed
	fixed := typ as ArrayFixed
	assert fixed.len == 2
	assert fixed.elem_type.name() == 'arc.Arc[Resource]'
}

fn test_generic_text_substitution_recurses_through_wrappers() {
	assert flat.source_type_name(subst_generic_text(flat.source_type_id('chan T'), flat.TypeTextList.from_names(['int']).ids, generic_param_ids(['T']))) == 'chan int'
	assert flat.source_type_name(subst_generic_text(flat.source_type_id('thread T'), flat.TypeTextList.from_names(['string']).ids, generic_param_ids(['T']))) == 'thread string'
	assert flat.source_type_name(subst_generic_text(flat.source_type_id('atomic T'), flat.TypeTextList.from_names(['u64']).ids, generic_param_ids(['T']))) == 'atomic u64'
	assert flat.source_type_name(subst_generic_text(flat.source_type_id('chan ?[]T'), flat.TypeTextList.from_names(['i16']).ids, generic_param_ids(['T']))) == 'chan ?[]i16'
}

fn test_generic_type_substitution_preserves_padded_source_argument_semantics() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	typ := tc.parse_type(flat.source_type_id('fn (T) ?[]T'))
	args := [flat.source_type_id(' \tint\n')]
	substituted := tc.substitute_generic_type(typ, args, generic_param_ids(['T']))
	expected := tc.parse_type(flat.source_type_id('fn (int) ?[]int'))
	assert substituted.name() == expected.name()
	assert flat.source_type_name(args[0]) == ' \tint\n'
}

fn test_generic_type_substitution_updates_fixed_array_length_expr() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	typ := tc.parse_type(flat.source_type_id('[cache_line_size - sizeof(T)]u8'))
	assert typ is ArrayFixed

	text_substituted := tc.substitute_generic_type(typ, flat.TypeTextList.from_names(['int']).ids, generic_param_ids(['T']))
	assert text_substituted is ArrayFixed
	assert (text_substituted as ArrayFixed).len_expr == 'cache_line_size - sizeof(int)'

	value_substituted := tc.substitute_generic_type_values(typ, [Type(int_)], generic_param_ids(['T']))
	assert value_substituted is ArrayFixed
	assert (value_substituted as ArrayFixed).len_expr == 'cache_line_size - sizeof(int)'
	assert subst_generic_const_expr('sizeof(T) + T_SIZE', flat.TypeTextList.from_names(['u64']).ids, generic_param_ids(['T'])) ==
		'sizeof(u64) + T_SIZE'
}

fn test_generic_text_substitution_preserves_mut_fn_pointer_params() {
	substituted := flat.source_type_name(subst_generic_text(flat.source_type_id('fn (mut T) string'), flat.TypeTextList.from_names(['&Dog']).ids, generic_param_ids(['T'])))
	assert substituted == 'fn(mut &Dog) string'

	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	callback_type := tc.parse_type(flat.source_type_id(substituted))
	assert callback_type is FnType
	fn_type := callback_type as FnType
	assert fn_type.params.map(it.is_mut) == [true]
	assert fn_compatible_param_type(fn_type, 0).name() == '&&Dog'
	assert tc.c_type(callback_type) == 'fn_ptr:string|Dog**'
	assert subst_generic_signature_param_type(flat.source_type_id('f fn (mut it T) string'), flat.TypeTextList.from_names(['&Dog']).ids, generic_param_ids(['T'])) == flat.source_type_id('fn(mut &Dog) string')
}

fn test_mut_callback_param_keeps_declared_and_slot_pointers_apart() {
	assert normalize_fn_type_param_text('Dog') == 'Dog'
	assert normalize_fn_type_param_text('mut Dog') == '&Dog'
	assert normalize_fn_type_param_text('&Dog') == '&Dog'
	assert normalize_fn_type_param_text('mut &Dog') == '&&Dog'
	assert normalize_fn_type_param_text('mut it &Dog') == '&&Dog'

	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	assert tc.c_type(tc.parse_type(flat.source_type_id('fn (Dog)'))) == 'fn_ptr:void|Dog'
	assert tc.c_type(tc.parse_type(flat.source_type_id('fn (mut Dog)'))) == 'fn_ptr:void|Dog*'
	assert tc.c_type(tc.parse_type(flat.source_type_id('fn (&Dog)'))) == 'fn_ptr:void|Dog*'
	assert tc.c_type(tc.parse_type(flat.source_type_id('fn (mut &Dog)'))) == 'fn_ptr:void|Dog**'

	for text in ['fn(Dog)', 'fn(mut Dog)', 'fn(&Dog)', 'fn(mut &Dog)'] {
		parsed := tc.parse_type(flat.source_type_id(text))
		assert parsed.name() == text
		assert tc.c_type(tc.parse_type(parsed.source_type_id())) == tc.c_type(parsed)
	}
}

fn test_concrete_generic_method_signature_candidates_flatten_nested_pointer_args() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	candidates := tc.concrete_generic_method_signature_candidates(flat.source_type_id('SimpleCache[string, &CacheItem[string, int]]'), 'set')
	assert 'SimpleCache[string, ptr_CacheItem_string_int].set' in candidates
}

fn test_resolved_symbols_have_stable_ids_and_storage() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	first := tc.canonical_symbol('sample.run')
	second := tc.canonical_symbol('sample.' + 'run')
	assert first == second
	assert first.str == second.str
	id, canonical := tc.intern_symbol('sample.run')
	assert canonical.str == first.str
	assert tc.symbol_name(id) == first
}

fn test_node_cache_reset_drops_stale_fn_values() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.reset_node_caches(8)
	tc.set_resolved_fn_value(3, 'previous.callback')
	assert tc.resolved_fn_value_name(3)? == 'previous.callback'
	// A checker reused on another AST must not resolve recycled ids to the
	// previous program's targets.
	tc.reset_node_caches(8)
	assert tc.resolved_fn_value_name(3) == none
}

fn test_caller_type_name_qualification_preserves_enclosing_generic_parameters() {
	mut a := flat.FlatAst.new()
	id := a.add_val(.ident, 'T')
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('consumer.T')] = []StructField{}
	tc.structs[flat.source_type_id('consumer.Payload')] = []StructField{}
	tc.cur_module = 'unrelated'
	tc.enclosing_generic_param_masks = []u32{len: a.nodes.len, init: u32(1) << u32(`T` - `A`)}
	assert flat.source_type_name(tc.qualify_type_name_at(flat.source_type_id('T'), id, 'consumer')) == 'T'
	assert flat.source_type_name(tc.qualify_type_name_at(flat.source_type_id('Payload'), id, 'consumer')) == 'consumer.Payload'
	assert flat.source_type_name(tc.qualify_type_name_at(flat.source_type_id('int'), id, 'consumer')) == 'int'
	assert flat.source_type_name(tc.qualify_type_name_at(flat.source_type_id('UnknownName'), id, 'consumer')) == 'UnknownName'
	assert tc.cur_module == 'unrelated'
}

fn test_node_types_share_stable_canonical_storage() {
	ast := flat.FlatAst.new()
	mut tc := TypeChecker.new(&ast)
	tc.reset_node_caches(4096)
	first := Type(Array{ elem_type: &Type(int_) })
	second := Type(Array{ elem_type: &Type(int_) })
	tc.remember_expr_type(flat.NodeId(0), first)
	tc.remember_expr_type(flat.NodeId(1), second)
	stored := tc.expr_type_values[0]
	assert voidptr(stored) == voidptr(tc.expr_type_values[1])
	for i in 2 .. 4096 {
		typ := Type(Struct{ name_id: flat.source_type_id('Item${i}') })
		tc.remember_expr_type(flat.NodeId(i), typ)
	}
	assert voidptr(stored) == voidptr(tc.expr_type_values[0])
	assert stored.name() == '[]int'
	assert tc.cached_expr_type(flat.NodeId(4095))? == Type(Struct{ name_id: flat.source_type_id('Item4095') })
}

fn test_integer_widening_uses_semantic_types_and_operand_positions() {
	mut a := flat.FlatAst.new()
	left := a.add_node(flat.Node{ kind: .ident, value: 'left' })
	right := a.add_node(flat.Node{ kind: .ident, value: 'right' })
	a.children << [left, right]
	expr := a.add_node(flat.Node{
		kind:           .infix
		op:             .plus
		children_count: 2
	})
	mut tc := TypeChecker.new(&a)
	tc.reset_node_caches(a.nodes.len)
	tc.trust_checked_expr_types = true
	tc.remember_expr_type(left, Type(u64_))
	tc.remember_expr_type(right, Type(u128_))
	narrow := [Type(int_), Type(u64_), Type(usize_), Type(rune_)]
	for typ in narrow {
		assert tc.widen_mixed_integer_expr_type(expr, typ) == Type(u128_)
	}
	alias := Type(Alias{ name_id: flat.source_type_id('user.int'), base_type: &Type(int_) })
	unchanged := [Type(bool_), Type(f64_), Type(string_), alias]
	for typ in unchanged {
		assert tc.widen_mixed_integer_expr_type(expr, typ) == typ
	}
	for op in [flat.Op.eq, .logical_and, .left_shift, .right_shift] {
		a.nodes[int(expr)].op = op
		assert tc.widen_mixed_integer_expr_type(expr, Type(u64_)) == Type(u64_)
	}
	tc.remember_expr_type(left, Type(i128_))
	assert tc.widen_mixed_integer_expr_type(expr, Type(int_)) == Type(i128_)
}

fn test_parsed_descriptors_borrow_canonical_storage() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.fast_type_text_refs = true
	parsed := tc.parse_type(flat.source_type_id('[]int'))
	annotated := tc.parse_type_ref(flat.source_type_id('[]int'))
	canonical := tc.parse_canonical_type_cached(flat.source_type_id('[]int'))
	assert voidptr(parsed) == voidptr(annotated)
	assert voidptr(parsed) == voidptr(canonical)
	for i in 1 .. 1024 {
		tc.parse_type(flat.source_type_id('[${i}]int'))
	}
	assert voidptr(parsed) == voidptr(tc.parse_type(flat.source_type_id('[]int')))
	mut value := *parsed
	value = Type(string_)
	assert value.name() == 'string'
	assert parsed.name() == '[]int'
}

fn test_field_caches_share_canonical_descriptors() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	integer := tc.parse_type(flat.source_type_id('int'))
	fields := [
		StructField{ name: 'left', typ: *integer },
		StructField{ name: 'right', typ: *integer },
	]
	owner := flat.source_type_id('Pair')
	tc.structs[flat.source_type_id('Pair')] = fields
	tc.cache_direct_struct_field_types()
	shared := tc.type_cache.struct_field_shared[owner] or { panic('missing Pair') }
	left := shared.values['left'] or { panic('missing left') }
	right := shared.values['right'] or { panic('missing right') }
	assert voidptr(left) == voidptr(integer)
	assert voidptr(right) == voidptr(integer)
	assert tc.struct_field_type(owner, 'left')? == Type(int_)
	slot := struct_field_cache_slot(owner, 'left')
	assert voidptr(tc.type_cache.struct_field_recent_values[slot]) == voidptr(integer)
	tc.clear_field_lookup_cache()
	// A computed lookup must repopulate the private table with the same descriptor.
	tc.type_cache.struct_field_shared.clear()
	tc.type_cache.struct_field_complete.clear()
	assert tc.struct_field_type(owner, 'right')? == Type(int_)
	private := tc.type_cache.struct_field_entries[owner] or { panic('missing Pair') }
	cached := private.values['right'] or { panic('missing right') }
	assert voidptr(cached) == voidptr(integer)
}

fn test_function_signature_owns_canonical_parameter_edges() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	integer := tc.parse_type(flat.source_type_id('int'))
	mut parameters := [Type(int_), Type(int_)]
	result := Type(string_)
	signature := tc.fn_type(parameters, result, [false, true])
	parameters[0] = Type(bool_)
	assert signature.params.len == 2
	assert signature.params[0].typ.name() == 'int'
	assert !signature.params[0].is_mut
	assert signature.params[1].is_mut
	assert voidptr(signature.params[0].typ) == voidptr(integer)
	assert voidptr(signature.params[1].typ) == voidptr(integer)
	assert voidptr(signature.return_type) == voidptr(tc.parse_type(flat.source_type_id('string')))
}

fn test_type_traversal_borrows_each_recursive_edge() {
	integer := &Type(int_)
	mut aliases := integer
	mut pointers := integer
	mut mixed := integer
	for i in 0 .. 128 {
		aliases = &Type(Alias{ name_id: flat.source_type_id('Alias${i}'), base_type: aliases })
		pointers = &Type(Pointer{ base_type: pointers })
		parent := &Type(Pointer{ base_type: mixed })
		mixed = &Type(Alias{ name_id: flat.source_type_id('Mixed${i}'), base_type: parent })
	}
	assert *unalias_type(aliases) == *integer
	assert unwrap_all_pointers(pointers) == *integer
	assert unwrap_pointer(pointers) is Pointer
	assert unalias_and_unwrap_pointer_type(mixed) == *integer
	assert aliases is Alias
	assert pointers is Pointer
	assert mixed is Alias
}

fn test_unalias_borrows_the_original_descriptor() {
	base := Type(Array{ elem_type: &Type(int_) })
	inner := Type(Alias{ name_id: flat.source_type_id('Inner'), base_type: &base })
	outer := Type(Alias{ name_id: flat.source_type_id('Outer'), base_type: &inner })
	assert voidptr(unalias_type(&base)) == voidptr(&base)
	assert voidptr(unalias_type(&inner)) == voidptr(&base)
	assert voidptr(unalias_type(&outer)) == voidptr(&base)
	mut replacement := *unalias_type(&outer)
	replacement = Type(string_)
	assert replacement is String
	assert base is Array
	assert outer.name() == 'Outer'
}

fn retained_type_reference() &Type {
	local := Type(Primitive{ props: .integer, size: 16 })
	return new_type_reference(local)
}

fn test_new_type_reference_owns_its_descriptor_copy() {
	reference := retained_type_reference()
	mut original := Type(int_)
	copy := new_type_reference(original)
	original = Type(string_)
	for i in 0 .. 128 {
		other := new_type_reference(Type(Primitive{ props: .integer, size: u8(i) }))
		assert other is Primitive
		assert other.size == u8(i)
	}
	assert original is String
	assert copy is Primitive
	assert copy.size == 0
	assert reference is Primitive
	assert reference.size == 16
}

fn test_cached_expr_type_references_preserve_storage_and_visibility() {
	ast := flat.FlatAst.new()
	mut tc := TypeChecker.new(&ast)
	tc.reset_node_caches(8)
	tc.remember_expr_type(flat.NodeId(1), Type(int_))
	tc.remember_expr_type(flat.NodeId(5), Type(string_))
	dense := unsafe { tc.cached_expr_type_ref(flat.NodeId(1)) }
	assert !isnil(dense)
	assert voidptr(dense) == voidptr(tc.expr_type_values[1])
	tc.parallel_check_sparse = true
	tc.check_range_lo = 0
	tc.check_range_hi = 4
	assert isnil(unsafe { tc.cached_expr_type_ref(flat.NodeId(5)) })
	tc.sparse_expr_type_values[5] = Type(bool_)
	sparse := unsafe { tc.cached_expr_type_ref(flat.NodeId(5)) }
	assert !isnil(sparse)
	assert *sparse == Type(bool_)
	for i in 8 .. 4096 {
		tc.sparse_expr_type_values[i] = Type(int_)
	}
	tc.sparse_expr_type_values[5] = Type(string_)
	assert *sparse == Type(bool_)
	assert *dense == Type(int_)
	assert tc.cached_expr_type(flat.NodeId(5))? == Type(string_)

	mut probe := tc.fork_storage_observation_view()
	assert *unsafe { probe.cached_expr_type_ref(flat.NodeId(1)) } == Type(int_)
	assert *unsafe { probe.cached_expr_type_ref(flat.NodeId(5)) } == Type(string_)
	probe.sparse_expr_type_values[5] = Type(u64_)
	assert *unsafe { probe.cached_expr_type_ref(flat.NodeId(5)) } == Type(u64_)
	assert *unsafe { tc.cached_expr_type_ref(flat.NodeId(5)) } == Type(string_)
	tc.invalidate_checked_expr_type(1)
	assert isnil(unsafe { tc.cached_expr_type_ref(flat.NodeId(1)) })
	assert *dense == Type(int_)
}

fn test_expr_type_references_preserve_call_precedence_and_canonical_storage() {
	mut ast := flat.FlatAst.new()
	ident := ast.add_node(flat.Node{ kind: .ident, value: 'value' })
	call := ast.add_node(flat.Node{ kind: .call, typ: flat.source_type_id('string') })
	mut tc := TypeChecker.new(&ast)
	tc.reset_node_caches(ast.nodes.len)
	assert tc.expr_type_reference(ident) == none
	assert tc.expr_type_reference(flat.NodeId(-1)) == none
	tc.remember_expr_type(ident, Type(int_))
	assert voidptr(tc.expr_type_reference(ident)?) == voidptr(tc.expr_type_values[int(ident)])
	assert *tc.expr_type_reference(ident)? == tc.expr_type(ident)?
	assert *tc.expr_type_reference(call)? == Type(string_)
	tc.remember_resolved_call(call, 'main.target')
	tc.fn_ret_types['main.target'] = Type(bool_)
	resolved := tc.expr_type_reference(call)?
	assert *resolved == Type(bool_)
	tc.fn_ret_types['main.target'] = Type(string_)
	assert *resolved == Type(bool_)
	tc.remember_expr_type(call, Type(int_))
	assert voidptr(tc.expr_type_reference(call)?) == voidptr(tc.expr_type_values[int(call)])
	assert *tc.expr_type_reference(call)? == tc.expr_type(call)?
	// Legacy call metadata can retain Void even though new writes skip it.
	tc.expr_type_values[int(call)] = tc.intern_type_reference(Type(void_))
	assert *tc.expr_type_reference(call)? == Type(string_)
	tc.fn_ret_types.delete('main.target')
	assert *tc.expr_type_reference(call)? == Type(string_)
	ast.nodes[int(call)].typ = flat.source_type_int
	assert *tc.expr_type_reference(call)? == Type(void_)
	tc.invalidate_checked_expr_type(int(call))
	assert tc.expr_type_reference(call) == none
	for placeholder in [u32(0), flat.source_type_int, flat.source_type_unknown,
		qualify_source_type_array, qualify_source_type_map] {
		ast.nodes[int(call)].typ = placeholder
		assert tc.expr_type(call) == none
		assert tc.expr_type_reference(call) == none
	}
	tc.parallel_check_sparse = true
	tc.check_range_lo = int(call)
	tc.check_range_hi = int(call)
	assert tc.expr_type_reference(ident) == none
	tc.sparse_expr_type_values[int(ident)] = Type(bool_)
	sparse := tc.expr_type_reference(ident)?
	for i in 8 .. 4096 {
		tc.sparse_expr_type_values[i] = Type(string_)
	}
	tc.sparse_expr_type_values[int(ident)] = Type(string_)
	assert *sparse == Type(bool_)
	assert *tc.expr_type_reference(ident)? == tc.expr_type(ident)?
}

fn test_nested_query_views_preserve_parallel_node_cache_ownership() {
	mut a := flat.FlatAst.new()
	for _ in 0 .. 3 {
		a.add(.ident)
	}
	mut master := TypeChecker.new(&a)
	master.extend_node_caches(a.nodes.len)
	outside := flat.NodeId(0)
	inside := flat.NodeId(1)
	original := Type(Array{ elem_type: &builtin_int_type })
	replacement := Type(Array{ elem_type: &builtin_string_type })
	master.remember_expr_type(outside, original)
	master.remember_expr_type(inside, original)
	master.remember_resolved_call(outside, 'main.original')
	master.remember_resolved_call(inside, 'main.inside')
	mut worker := master.fork_for_parallel_check()
	worker.check_range_lo = 1
	worker.check_range_hi = 1
	mut views := [worker.fork_type_parse_view('query.v', 'main'), worker.fork_smartcast_query_view()]
	for mut view in views {
		// A helper may read its worker's item, but another item's dense slots
		// can be changing concurrently or point into a disposable worker arena.
		assert !isnil(unsafe { view.cached_expr_type_ref(inside) })
		assert view.resolved_call_name(inside)? == 'main.inside'
		assert isnil(unsafe { view.cached_expr_type_ref(outside) })
		assert view.resolved_call_name(outside) == none
		view.remember_expr_type(outside, replacement)
		view.remember_resolved_call(outside, 'main.replacement')
		assert unsafe { view.cached_expr_type_ref(outside) }.name() == '[]string'
		assert view.resolved_call_name(outside)? == 'main.replacement'
		assert unsafe { master.cached_expr_type_ref(outside) }.name() == '[]int'
		assert master.resolved_call_name(outside)? == 'main.original'
		assert isnil(unsafe { worker.cached_expr_type_ref(outside) })
		assert worker.resolved_call_name(outside) == none
	}
	worker.free_parallel_check_worker_cache()
}

fn test_reachability_query_views_keep_all_node_cache_writes_private() {
	mut a := flat.FlatAst.new()
	id := a.add(.ident)
	mut master := TypeChecker.new(&a)
	master.extend_node_caches(a.nodes.len)
	master.remember_expr_type(id, Type(Array{ elem_type: &builtin_int_type }))
	mut worker := master.fork_for_parallel_check()
	// Reachability forks do not own a checked function's node range.
	mut views := [worker.fork_type_parse_view('query.v', 'main'), worker.fork_smartcast_query_view()]
	for mut view in views {
		assert isnil(unsafe { view.cached_expr_type_ref(id) })
		view.remember_expr_type(id, Type(Array{ elem_type: &builtin_string_type }))
		assert unsafe { view.cached_expr_type_ref(id) }.name() == '[]string'
		assert unsafe { master.cached_expr_type_ref(id) }.name() == '[]int'
	}
	worker.free_parallel_check_worker_cache()
}

fn test_cached_parse_views_refresh_node_ownership_on_recent_and_map_hits() {
	mut a := flat.FlatAst.new()
	for _ in 0 .. 3 {
		a.add(.ident)
	}
	mut tc := TypeChecker.new(&a)
	tc.extend_node_caches(a.nodes.len)
	for i in 0 .. a.nodes.len {
		tc.remember_expr_type(flat.NodeId(i), Type(Array{ elem_type: &builtin_int_type }))
	}
	tc.file_modules['left.v'] = 'left'
	tc.file_modules['right.v'] = 'right'
	tc.structs[flat.source_type_id('left.Item')] = []StructField{}
	tc.structs[flat.source_type_id('right.Item')] = []StructField{}
	source := flat.source_type_id('[]Item')
	// Top-level checks can warm both caches before the master enters sparse mode.
	for file in ['left.v', 'right.v'] {
		tc.cur_file = file
		tc.cur_module = tc.file_modules[file]
		_ = tc.parse_resolution_type(source)
		_ = tc.parse_resolution_type_in_file(source, file)
	}
	for i, file in ['right.v', 'right.v', 'left.v', 'left.v', 'right.v'] {
		tc.cur_file = file
		tc.cur_module = tc.file_modules[file]
		tc.parallel_check_sparse = i < 4
		tc.check_range_lo = i % 3
		tc.check_range_hi = i % 3
		_ = tc.parse_resolution_type(source)
		direct := tc.resolution_type_views.by_file[file] or { panic('missing direct parse view') }
		assert !isnil(unsafe { direct.cached_expr_type_ref(flat.NodeId(i % 3)) })
		assert isnil(unsafe { direct.cached_expr_type_ref(flat.NodeId((i + 1) % 3)) }) == tc.parallel_check_sparse
		scoped := tc.type_parse_view_in_file(file)
		_ = scoped.parse_resolution_type(source)
		unscoped := tc.resolution_type_views.by_file[file] or { panic('missing parse view') }
		for view in [scoped, unscoped] {
			for j in 0 .. a.nodes.len {
				cached := unsafe { view.cached_expr_type_ref(flat.NodeId(j)) }
				if tc.parallel_check_sparse && j != tc.check_range_lo {
					assert isnil(cached)
				} else {
					assert !isnil(cached)
					assert cached.name() == '[]int'
				}
			}
		}
	}
}

fn test_transform_expr_types_keep_parent_and_sibling_caches_unchanged() {
	mut a := flat.FlatAst.new()
	cached := a.add(.ident)
	uncached := a.add(.ident)
	untouched := a.add(.ident)
	mut parent := TypeChecker.new(&a)
	parent.reset_node_caches(a.nodes.len)
	parent.remember_expr_type(cached, Type(Array{ elem_type: &builtin_int_type }))
	parent.remember_expr_type(untouched, Type(Array{ elem_type: &builtin_bool_type }))
	original := unsafe { parent.cached_expr_type_ref(cached) }
	mut forked := parent.fork_for_parallel_transform(&a)
	sibling := parent.fork_for_parallel_transform(&a)
	assert voidptr(forked.expr_type_values.data) == voidptr(parent.expr_type_values.data)
	assert voidptr(forked.expr_type_set.data) == voidptr(parent.expr_type_set.data)
	warm_id := forked.checked_expr_type_id(cached)?
	warm_type := forked.type_by_id(warm_id)?
	assert warm_type.name() == '[]int'

	forked.remember_expr_type(cached, Type(Array{ elem_type: &builtin_string_type }))
	forked.remember_expr_type(uncached, Type(Array{ elem_type: &builtin_bool_type }))

	assert voidptr(parent.expr_type_values[int(cached)]) == voidptr(original)
	assert parent.expr_type_set[int(cached)]
	assert !parent.expr_type_set[int(uncached)]
	assert unsafe { parent.cached_expr_type_ref(cached) }.name() == '[]int'
	assert isnil(unsafe { parent.cached_expr_type_ref(uncached) })
	assert unsafe { sibling.cached_expr_type_ref(cached) }.name() == '[]int'
	assert isnil(unsafe { sibling.cached_expr_type_ref(uncached) })
	assert unsafe { forked.cached_expr_type_ref(cached) }.name() == '[]string'
	assert unsafe { forked.cached_expr_type_ref(uncached) }.name() == '[]bool'
	untouched_ref := unsafe { parent.cached_expr_type_ref(untouched) }
	assert voidptr(unsafe { forked.cached_expr_type_ref(untouched) }) == voidptr(untouched_ref)
	local_id := forked.checked_expr_type_id(cached)?
	local_type := forked.type_by_id(local_id)?
	assert local_type.name() == '[]string'
	assert local_id != warm_id
}

fn test_transform_expr_types_keep_generated_nodes_in_dense_cache() {
	mut a := flat.FlatAst.new()
	source_id := a.add(.ident)
	mut parent := TypeChecker.new(&a)
	parent.reset_node_caches(a.nodes.len)
	parent.remember_expr_type(source_id, Type(Array{ elem_type: &builtin_int_type }))
	// This node already exists in the AST when the fork starts, but its cache
	// slot is beyond the shared dense prefix.
	generated := a.add(.ident)
	mut forked := parent.fork_for_parallel_transform(&a)
	forked.remember_expr_type(generated, Type(Array{ elem_type: &builtin_string_type }))
	assert forked.expr_type_set[int(generated)]
	assert forked.expr_type_values[int(generated)].name() == '[]string'
	assert int(generated) !in forked.sparse_expr_type_values
	assert parent.expr_type_values.len == int(generated)

	// Growing the fork's arrays must not change which slots belong to its parent.
	forked.remember_expr_type(source_id, Type(Array{ elem_type: &builtin_bool_type }))
	assert unsafe { forked.cached_expr_type_ref(source_id) }.name() == '[]bool'
	assert unsafe { parent.cached_expr_type_ref(source_id) }.name() == '[]int'
	assert int(source_id) in forked.sparse_expr_type_values
}

fn test_transform_expr_type_invalidation_clears_private_annotations() {
	mut a := flat.FlatAst.new()
	cached := a.add(.ident)
	uncached := a.add(.ident)
	mut parent := TypeChecker.new(&a)
	parent.reset_node_caches(a.nodes.len)
	parent.remember_expr_type(cached, Type(Array{ elem_type: &builtin_int_type }))
	mut forked := parent.fork_for_parallel_transform(&a)
	for id in [cached, uncached] {
		forked.remember_expr_type(id, Type(Array{ elem_type: &builtin_string_type }))
		retained := unsafe { forked.cached_expr_type_ref(id) }
		_ = forked.checked_expr_type_id(id)?
		forked.invalidate_checked_expr_type(int(id))
		assert isnil(unsafe { forked.cached_expr_type_ref(id) })
		assert forked.checked_expr_type_id(id) == none
		assert int(id) !in forked.sparse_expr_type_values
		assert retained.name() == '[]string'
		forked.remember_expr_type(id, Type(Array{ elem_type: &builtin_bool_type }))
		assert unsafe { forked.cached_expr_type_ref(id) }.name() == '[]bool'
		assert isnil(unsafe { parent.cached_expr_type_ref(id) })
	}
}

fn test_nested_transform_query_views_keep_expression_writes_private() {
	mut a := flat.FlatAst.new()
	id := a.add(.ident)
	mut parent := TypeChecker.new(&a)
	parent.reset_node_caches(a.nodes.len)
	parent.remember_expr_type(id, Type(Array{ elem_type: &builtin_int_type }))
	mut forked := parent.fork_for_parallel_transform(&a)
	forked.remember_expr_type(id, Type(Array{ elem_type: &builtin_string_type }))
	mut views := [
		forked.fork_type_parse_view('query.v', 'main'),
		forked.fork_smartcast_query_view(),
		forked.fork_storage_query_view(),
		forked.fork_storage_observation_view(),
		forked.fork_for_parallel_transform(&a),
	]
	for mut view in views {
		view.remember_expr_type(id, Type(Array{ elem_type: &builtin_bool_type }))
		assert unsafe { view.cached_expr_type_ref(id) }.name() == '[]bool'
		assert unsafe { parent.cached_expr_type_ref(id) }.name() == '[]int'
		assert unsafe { forked.cached_expr_type_ref(id) }.name() == '[]string'
	}
}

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
	path := os.join_path(os.vtmp_dir(), 'v3_generic_param_cache_${os.getpid()}.v')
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
	path := os.join_path(os.vtmp_dir(), 'v3_library_compile_messages_${os.getpid()}.v')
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
	root := os.join_path(os.vtmp_dir(), 'v3_library_reference_names_${os.getpid()}')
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
	path := os.join_path(os.vtmp_dir(), 'v3_generic_diagnostic_walks_${os.getpid()}.v')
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
	path := os.join_path(os.vtmp_dir(), 'v3_reflected_generic_method_${os.getpid()}.v')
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

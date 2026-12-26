module c

import os
import v.flat
import v.parser
import v.pref
import v.token
import v.types { unalias_type }

fn test_codegen_generic_inference_retains_source_ids_and_first_binding() {
	mut inferred := map[u32]u32{}
	infer_codegen_generic_type_args(flat.source_type_id('fn (map[string][]T) ?U'),
		flat.source_type_id('fn (map[string][]int) ?string'), mut inferred)
	assert inferred[flat.source_type_id('T')] == flat.source_type_int
	assert inferred[flat.source_type_id('U')] == flat.source_type_string
	infer_codegen_generic_type_args(flat.source_type_id('T'), flat.source_type_f64, mut inferred)
	assert inferred[flat.source_type_id('T')] == flat.source_type_int
	infer_codegen_generic_type_args(flat.source_type_id('V'), flat.source_type_unknown, mut inferred)
	assert flat.source_type_id('V') !in inferred
	assert codegen_variadic_elem_param_text(flat.source_type_id('... int ')) == flat.source_type_int
	assert codegen_generic_arg_is_unresolved(flat.source_type_id('map[string][]T'))
	assert !codegen_generic_arg_is_unresolved(flat.source_type_id('map[string][]int'))
}

// https://github.com/vlang/v/issues/30842
fn test_codegen_generic_inference_binds_chan_element_type() {
	mut inferred := map[u32]u32{}
	infer_codegen_generic_type_args(flat.source_type_id('chan T'), flat.source_type_id('chan string'),
		mut inferred)
	assert inferred[flat.source_type_id('T')] == flat.source_type_string
	mut mismatched := map[u32]u32{}
	infer_codegen_generic_type_args(flat.source_type_id('chan T'), flat.source_type_id('[]string'),
		mut mismatched)
	assert flat.source_type_id('T') !in mismatched
}

// sibling of https://github.com/vlang/v/issues/30842 for `thread T`
fn test_codegen_generic_inference_binds_thread_payload_type() {
	mut inferred := map[u32]u32{}
	infer_codegen_generic_type_args(flat.source_type_id('thread T'), flat.source_type_id('thread string'),
		mut inferred)
	assert inferred[flat.source_type_id('T')] == flat.source_type_string
	mut mismatched := map[u32]u32{}
	infer_codegen_generic_type_args(flat.source_type_id('thread T'), flat.source_type_id('[]string'),
		mut mismatched)
	assert flat.source_type_id('T') !in mismatched
}

fn test_fixed_array_alias_chains_and_pointer_sizes_use_array_typedefs() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	fixed := types.Type(types.ArrayFixed{
		elem_type: types.Type(types.u8_)
		len:       3
	})
	alias := types.Type(types.Alias{
		name_id:   flat.source_type_id('Bytes')
		base_type: fixed
	})
	chain := types.Type(types.Alias{
		name_id:   flat.source_type_id('BytesAlias')
		base_type: alias
	})
	assert array_fixed_type(chain) != none
	pointer := types.Type(types.Pointer{
		base_type: chain
	})
	assert g.value_c_type(pointer) == 'Array_fixed_u8_3*'
	assert g.value_sizeof_target(pointer) == 'Array_fixed_u8_3*'
	assert g.value_c_type(types.Type(types.Pointer{
		base_type: pointer
	})) == 'Array_fixed_u8_3**'
	assert g.sizeof_target(flat.source_type_id('&[3]u8')) == 'void*'
	assert g.sizeof_target(flat.source_type_id('&u8[3]')) == 'u8*[3]'
}

fn test_type_references_thread_through_containers() {
	thread_type := types.Type(types.Struct{
		name_id: flat.source_type_id('thread')
	})
	thread_array := types.Type(types.Array{
		elem_type: types.new_type_reference(thread_type)
	})
	assert type_references_thread(thread_type)
	assert type_references_thread(thread_array)
	assert type_references_thread(types.Type(types.Struct{
		name_id: flat.source_type_id('thread dep.Result')
	}))
	assert type_references_thread(types.Type(types.Pointer{
		base_type: types.new_type_reference(thread_array)
	}))
	assert !type_references_thread(types.Type(types.Array{
		elem_type: &types.Type(types.int_)
	}))
}

fn test_precompute_thread_type_usage_scans_interface_fields() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	tc.interface_fields[flat.source_type_id('ThreadHolder')] = [
		types.StructField{
			name: 'worker'
			typ:  types.Type(types.Struct{ name_id: flat.source_type_id('thread') })
		},
	]
	mut g := FlatGen.new()
	g.tc = &tc
	g.set_target_libc_headers(true)
	g.precompute_thread_type_usage()
	assert g.needs_thread_type
}

fn test_precompute_thread_type_usage_scans_pthread_backed_fields() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	tc.structs[flat.source_type_id('sync.Mutex')] = [
		types.StructField{
			name: 'mutex'
			typ:  types.Type(types.Struct{ name_id: flat.source_type_id('C.pthread_mutex_t') })
		},
	]
	mut g := FlatGen.new()
	g.tc = &tc
	g.set_target_libc_headers(true)
	g.precompute_thread_type_usage()
	assert g.needs_pthread_header
	assert !g.needs_thread_type
}

fn test_optional_selection_handoff_preserves_signature_context_and_types() {
	$if !v3_no_parallel ? {
		mut ast := flat.FlatAst.new()
		fn_id := ast.add_node(flat.Node{ kind: .fn_decl, value: 'load', typ: flat.source_type_id('?Data') })
		pair_id := ast.add_node(flat.Node{ kind: .fn_decl, value: 'pair', typ: flat.source_type_id('(int, string)') })
		ast.specialized_fn_nodes[int(fn_id)] = true
		ast.specialized_fn_modules[int(fn_id)] = 'payload'
		ast.specialized_fn_files[int(fn_id)] = 'payload.v'
		mut tc := types.TypeChecker.new(&ast)
		tc.structs[flat.source_type_id('payload.Data')] = []types.StructField{}
		tc.struct_modules[flat.source_type_id('payload.Data')] = 'payload'
		tc.fn_ret_types['payload.pair'] = types.Type(types.MultiReturn{
			types: [
				types.Type(types.int_),
				types.Type(types.string_),
			]
		})
		tc.cur_module = 'caller'
		tc.cur_file = 'caller.v'
		mut serial := FlatGen.new()
		serial.scope_parallel_workers = true
		serial.a = &ast
		serial.tc = &tc
		items := [
			FlatFnGenItem{ node_id: fn_id, module: 'payload', file: 'payload.v', c_name: 'load' },
			FlatFnGenItem{ node_id: pair_id, module: 'payload', file: 'payload.v', c_name: 'pair' },
		]
		serial.fn_gen_items = items
		mut worker := serial.new_parallel_worker(0)
		serial.collect_declaration_signature_types()
		args := OptionalSelectionArgs{ worker: voidptr(worker), items: chan []FlatFnGenItem{cap: 1} }
		support_thread := spawn optional_support_selection_thread(voidptr(&args))
		args.items <- items.clone()
		support_thread.wait()
		assert worker.needed_optional_types.ids == serial.needed_optional_types.ids
		assert worker.needed_optional_types.contains('__Vo_payload__Data')
		assert worker.optional_types_ready
		assert worker.decl_types_ready
		assert worker.multi_return_types_ready
		assert worker.tc.cur_module == 'caller'
		assert worker.tc.cur_file == 'caller.v'
		assert worker.multi_return_type_names == serial.multi_return_type_names
		mut serial_emitted := map[string]bool{}
		mut parallel_emitted := map[string]bool{}
		serial.walk_multi_return_typedefs(mut serial_emitted, false)
		worker.walk_multi_return_typedefs(mut parallel_emitted, false)
		assert serial_emitted.len == 1
		assert worker.sb.str() == serial.sb.str()
		serial.publish_optional_support(mut worker)
		$if prealloc {
			assert serial.parallel_worker_scopes.len == 2
		}
		serial.free_parallel_worker_scopes()
	}
}

fn test_receiver_param_method_scan_preserves_suffix_and_tie_breaking() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	receiver := types.Type(types.Struct{ name_id: flat.source_type_id('Box') })
	for name in ['z.Box.show', 'a.Box.show', 'mod.Box.show', 'mod.Box.shower', '__hidden.Box.show'] {
		g.fn_decl_param_types[name] = [receiver]
	}
	tc.cur_module = 'mod'
	assert g.method_name_by_receiver_param_type(receiver, 'show')? == 'mod.Box.show'
	tc.cur_module = 'elsewhere'
	assert g.method_name_by_receiver_param_type(receiver, 'show')? == 'a.Box.show'
	assert g.method_name_by_receiver_param_type(receiver, 'Box.show') == none
	assert g.method_name_by_receiver_param_type(receiver, 'missing') == none
}

fn test_field_type_cache_preserves_collisions_and_module_context() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	mut fields := [
		types.StructField{ name: 'abba', typ: types.Type(types.int_) },
		types.StructField{ name: 'acca', typ: types.Type(types.string_) },
	]
	for i in 0 .. 64 {
		fields << types.StructField{ name: 'field_${i}', typ: types.Type(types.int_) }
	}
	fields << types.StructField{ name: 'abba', typ: types.Type(types.string_) }
	tc.structs[flat.source_type_id('one.Box')] = fields
	tc.structs[flat.source_type_id('two.Box')] = [
		types.StructField{ name: 'abba', typ: types.Type(types.bool_) },
	]
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	g.cache_struct_fields = true
	g.struct_decl_pref_cache = &StructDeclPrefCache{}
	for _ in 0 .. 3 {
		tc.cur_module = 'one'
		assert g.struct_field_type(flat.source_type_id('Box'.clone()), 'abba'.clone())? == types.Type(types.int_)
		assert g.struct_field_type(flat.source_type_id('Box'), 'acca')? == types.Type(types.string_)
		assert g.struct_field_type(flat.source_type_id('Box'), 'adda') == none
		assert g.direct_struct_field_exists(flat.source_type_id('Box'), 'acca')
		assert !g.direct_struct_field_exists(flat.source_type_id('Box'), 'adda')
		tc.cur_module = 'two'
		assert g.struct_field_type(flat.source_type_id('Box'), 'abba')? == types.Type(types.bool_)
		assert g.struct_field_type(flat.source_type_id('Box'), 'acca') == none
		assert g.direct_struct_field_exists(flat.source_type_id('Box'), 'abba')
		assert !g.direct_struct_field_exists(flat.source_type_id('Box'), 'acca')
	}
}

fn generic_box_default_fields(elem types.Type) []types.StructField {
	return [
		types.StructField{
			name:        'x'
			typ:         types.Type(types.int_)
			has_default: true
		},
		types.StructField{
			name: 'items'
			typ:  types.Type(types.Array{
				elem_type: elem
			})
		},
		types.StructField{
			name:        'ch'
			typ:         types.Type(types.Channel{
				elem_type: elem
			})
			has_default: true
		},
		types.StructField{
			name:        'size'
			typ:         types.Type(types.int_)
			has_default: true
		},
		types.StructField{
			name:        'name'
			typ:         types.Type(types.string_)
			has_default: true
		},
	]
}

fn test_specialized_generic_struct_default_value_preserves_field_defaults() {
	mut ast := flat.FlatAst.new()
	default_value := ast.add_node(flat.Node{
		kind:  .int_literal
		value: '5'
	})
	field_start := ast.children.len
	ast.children << default_value
	x_field := ast.add_node(flat.Node{
		kind:           .field_decl
		value:          'x'
		typ:            flat.source_type_int
		children_start: field_start
		children_count: 1
	})
	items_field := ast.add_node(flat.Node{
		kind:  .field_decl
		value: 'items'
		typ:   flat.source_type_id('[]T')
	})
	channel_cap := ast.add_node(flat.Node{
		kind:  .int_literal
		value: '1'
	})
	channel_cap_start := ast.children.len
	ast.children << channel_cap
	channel_cap_field := ast.add_node(flat.Node{
		kind:           .field_init
		value:          'cap'
		children_start: channel_cap_start
		children_count: 1
	})
	channel_init_start := ast.children.len
	ast.children << channel_cap_field
	channel_init := ast.add_node(flat.Node{
		kind:           .struct_init
		value:          'chan T'
		typ:            flat.source_type_id('chan T')
		children_start: channel_init_start
		children_count: 1
	})
	channel_field_start := ast.children.len
	ast.children << channel_init
	channel_field := ast.add_node(flat.Node{
		kind:           .field_decl
		value:          'ch'
		typ:            flat.source_type_id('chan T')
		children_start: channel_field_start
		children_count: 1
	})
	size_value := ast.add_node(flat.Node{
		kind:  .sizeof_expr
		value: 'T'
	})
	size_field_start := ast.children.len
	ast.children << size_value
	size_field := ast.add_node(flat.Node{
		kind:           .field_decl
		value:          'size'
		typ:            flat.source_type_int
		children_start: size_field_start
		children_count: 1
	})
	name_base := ast.add_node(flat.Node{
		kind:  .ident
		value: 'T'
	})
	name_base_start := ast.children.len
	ast.children << name_base
	name_value := ast.add_node(flat.Node{
		kind:           .selector
		value:          'name'
		children_start: name_base_start
		children_count: 1
	})
	name_field_start := ast.children.len
	ast.children << name_value
	name_field := ast.add_node(flat.Node{
		kind:           .field_decl
		value:          'name'
		typ:            flat.source_type_string
		children_start: name_field_start
		children_count: 1
	})
	struct_start := ast.children.len
	ast.children << x_field
	ast.children << items_field
	ast.children << channel_field
	ast.children << size_field
	ast.children << name_field
	mut box_decl := flat.Node{
		kind:           .struct_decl
		value:          'GenericBox'
		children_start: struct_start
		children_count: 5
	}
	box_decl.set_generic_params(['T'])
	box_id := ast.add_node(box_decl)
	mut tc := types.TypeChecker.new(&ast)
	tc.structs[flat.source_type_id('GenericBox[int]')] = generic_box_default_fields(types.Type(types.int_))
	tc.structs[flat.source_type_id('GenericBox[string]')] = generic_box_default_fields(types.Type(types.string_))
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	g.register_struct_decl_info_at(int(box_id), 'GenericBox', 'GenericBox', 'main', 'main.v',
		'main.v', box_decl)

	// `GenericBox[int]` has no declaration of its own; its defaults come from the
	// generic source, specialized with the concrete argument.
	default_value_text := g.default_value_to_string(types.Type(types.Struct{
		name_id: flat.source_type_id('GenericBox[int]')
	}))
	assert default_value_text.contains('.x = 5'), default_value_text
	assert default_value_text.contains('.items = __new_array_noscan'), default_value_text
	string_default_value_text := g.default_value_to_string(types.Type(types.Struct{
		name_id: flat.source_type_id('GenericBox[string]')
	}))
	assert string_default_value_text.contains('.x = 5'), string_default_value_text
	assert string_default_value_text.contains('.ch = sync__new_channel_st((u32)(1), (u32)(sizeof(string)))'), string_default_value_text
	assert string_default_value_text.contains('.size = sizeof(string)'), string_default_value_text
	string_sid := g.intern_string('string')
	assert string_default_value_text.contains('.name = _s${string_sid}'), string_default_value_text
	// The specialization context is restored after the defaults were emitted.
	assert g.struct_default_generic_params.len == 0
	assert g.struct_default_generic_args_text().len == 0
}

fn test_generic_text_substitution_preserves_fn_field_type_params() {
	assert flat.source_type_name(substitute_shared_generic_type_text(flat.source_type_id('fn (T) u32'), ['T'], flat.TypeTextList.from_names(['int']).ids)) == 'fn (int) u32'
	mut_fn := flat.source_type_name(substitute_shared_generic_type_text(flat.source_type_id('fn (mut T, []T) ?T'), ['T'], flat.TypeTextList.from_names(['string']).ids))
	assert mut_fn == 'fn (mut string, []string) ?string'
	nested_fn := flat.source_type_name(substitute_shared_generic_type_text(flat.source_type_id('fn (next fn (T) T) T'), ['T'], flat.TypeTextList.from_names(['int']).ids))
	assert nested_fn == 'fn (next fn (int) int) int'
	assert shared_type_text_uses_generic_params(flat.source_type_id('fn (mut it T) T'), ['T'])
	assert shared_fn_param_type_text('mut it &Dog') == '&Dog'
}

fn test_struct_default_generic_args_preserve_caller_module() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	tc.cur_module = 'main'
	tc.cur_file = 'main.v'
	tc.structs[flat.source_type_id('Local')] = []types.StructField{}
	tc.structs[flat.source_type_id('lib.Local')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	g.register_struct_decl_info('Local', 'Local', 'main', 'main.v', flat.Node{
		kind:  .struct_decl
		value: 'Local'
	})
	g.register_struct_decl_info('Local', 'lib.Local', 'lib', 'lib.v', flat.Node{
		kind:  .struct_decl
		value: 'Local'
	})

	args := g.struct_default_canonical_generic_args(flat.TypeTextList.from_names([
		'Local',
		'&Local',
		'fn (Local) Local',
	]).ids)
	assert args == flat.TypeTextList.from_names([
		'main.Local',
		'&main.Local',
		'fn (main.Local) main.Local',
	]).ids
	resolved := g.struct_default_field_type_text(g.struct_decl_infos[flat.source_type_id('lib.Local')], args[0])
	assert resolved.name() == 'main.Local'
	// Builtin types are never program types, even with a builtin struct entry.
	tc.structs[flat.source_type_id('string')] = []types.StructField{}
	assert g.struct_default_canonical_generic_args(flat.TypeTextList.from_names([
		'string',
		'[]int',
	]).ids) == flat.TypeTextList.from_names(['string', '[]int']).ids
	// A bare field type of a `lib` struct still resolves in `lib` first, not to
	// the program's same-named type.
	lib_local := g.struct_default_field_type_text(g.struct_decl_infos[flat.source_type_id('lib.Local')], flat.source_type_id('Local'))
	assert lib_local.name() == 'lib.Local'
}

fn test_shared_alias_short_registry_preserves_qualified_identity_and_ambiguity() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	tc.cur_module = 'main'
	tc.type_aliases.set(flat.source_type_id('alpha.Duplicate'), 'shared int')
	tc.type_aliases.set(flat.source_type_id('beta.Duplicate'), 'shared string')
	tc.type_aliases.set(flat.source_type_id('alpha.Same'), 'shared int')
	tc.type_aliases.set(flat.source_type_id('beta.Same'), 'shared int')
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	g.precompute_shared_alias_pointer_shorts()

	duplicate_id := flat.source_type_id('Duplicate')
	assert duplicate_id in g.shared_alias_pointer_shorts
	assert g.shared_alias_pointer_shorts[duplicate_id] == 0
	assert g.shared_alias_pointer_type_from_text(duplicate_id) == none
	assert g.shared_alias_pointer_type_from_text(flat.source_type_id('Missing')) == none
	alpha_type := g.shared_alias_pointer_type_from_text(flat.source_type_id('alpha.Duplicate')) or {
		panic('qualified alias was lost')
	}
	beta_type := g.shared_alias_pointer_type_from_text(flat.source_type_id('beta.Duplicate')) or {
		panic('qualified alias was conflated')
	}
	same_type := g.shared_alias_pointer_type_from_text(flat.source_type_id('Same')) or {
		panic('matching short aliases became ambiguous')
	}
	assert alpha_type.source_type_id() == flat.source_type_id('&int')
	assert beta_type.source_type_id() == flat.source_type_id('&string')
	assert same_type.source_type_id() == flat.source_type_id('&int')
}

fn test_optional_scan_lanes_preserve_declaration_and_unresolved_call_types() {
	mut ast := flat.FlatAst.new()
	ast.add_node(flat.Node{ kind: .call, typ: flat.source_type_id('?string') })
	ast.add_node(flat.Node{ kind: .call, typ: flat.source_type_id('?([]') })
	mut tc := types.TypeChecker.new(&ast)
	tc.fn_ret_types['resolved'] = types.Type(types.OptionType{ base_type: &types.Type(types.int_) })
	mut serial := FlatGen.new()
	serial.a = &ast
	serial.tc = &tc
	serial.collect_optional_typedefs()
	mut split := FlatGen.new()
	split.a = &ast
	split.tc = &tc
	split.scope_parallel_workers = true
	mut declarations := split.new_parallel_worker(0)
	mut calls := split.new_parallel_worker(1)
	optional_support_thread(voidptr(declarations))
	unresolved_call_optional_thread(voidptr(calls))
	split.publish_optional_support(mut declarations)
	split.publish_unresolved_call_optional_types(mut calls)
	assert split.needed_optional_types.ids == serial.needed_optional_types.ids
	assert split.needed_optional_types.ids.len == 2
	assert split.optional_types_ready
	assert split.decl_types_ready
	assert split.multi_return_types_ready
}

fn test_unresolved_call_wrappers_use_the_call_site_type_scope() {
	mut ast := flat.FlatAst.new()
	mut files := token.FileSet.new()
	ast.source_files[1] = files.add_file('left.v', 4)
	ast.source_files[2] = files.add_file('right.v', 4)
	for module_name in ['left', 'right'] {
		ast.add_node(flat.Node{ kind: .file, value: '${module_name}.v' })
		ast.add_node(flat.Node{ kind: .module_decl, value: module_name })
		ast.add_node(flat.Node{ kind: .sizeof_expr, value: '?&OnlySizeof' })
	}
	wrapped := flat.source_type_id('?&Item')
	ast.add_node(flat.Node{ kind: .call, typ: wrapped, pos: token.new_pos(1, 1) })
	ast.add_node(flat.Node{ kind: .call, typ: wrapped, pos: token.new_pos(2, 1) })
	for file_id in [1, 2, 1, 2] {
		child := ast.add_node(flat.Node{ kind: .ident, pos: token.new_pos(file_id, 1) })
		start := ast.begin_children()
		ast.add_child(child)
		ast.add_node(flat.Node{
			kind:           .call
			typ:            flat.source_type_id('!&Item')
			children_start: start
			children_count: 1
		})
	}
	mut tc := types.TypeChecker.new(&ast)
	tc.file_modules['left.v'] = 'left'
	tc.file_modules['right.v'] = 'right'
	tc.structs[flat.source_type_id('left.Item')] = []types.StructField{}
	tc.structs[flat.source_type_id('right.Item')] = []types.StructField{}
	tc.structs[flat.source_type_id('left.OnlySizeof')] = []types.StructField{}
	tc.structs[flat.source_type_id('right.OnlySizeof')] = []types.StructField{}
	tc.cur_file = 'right.v'
	tc.cur_module = 'right'
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	g.collect_unresolved_call_optional_types()
	assert g.needed_optional_types.contains('__Vo_left__Itemptr')
	assert g.needed_optional_types.contains('__Vo_right__Itemptr')
	assert g.needed_optional_types.contains('__Vr_left__Itemptr')
	assert g.needed_optional_types.contains('__Vr_right__Itemptr')
	assert g.needed_optional_types.contains('__Vo_left__OnlySizeofptr')
	assert g.needed_optional_types.contains('__Vo_right__OnlySizeofptr')
	assert g.needed_optional_types.keys().last() == '__Vo_right__OnlySizeofptr'
	assert tc.cur_file == 'right.v'
	assert tc.cur_module == 'right'
}

fn test_void_pointer_predicate_preserves_alias_and_named_type_rules() {
	void_alias := types.Type(types.Alias{ name_id: flat.source_type_id('Nothing'), base_type: &types.Type(types.void_) })
	for typ in [types.Type(types.voidptr_),
		types.Type(types.Pointer{ base_type: types.new_type_reference(void_alias) }),
		types.Type(types.Alias{ name_id: flat.source_type_id('Opaque'), base_type: &types.Type(types.voidptr_) }),
		types.Type(types.Alias{ name_id: flat.source_type_voidptr, base_type: &types.Type(types.int_) }),
		types.Type(types.Struct{ name_id: flat.source_type_voidptr }),
		types.Type(types.Enum{ name_id: flat.source_type_voidptr }),
		types.Type(types.Interface{ name_id: flat.source_type_voidptr }),
		types.Type(types.SumType{ name_id: flat.source_type_voidptr })] {
		assert type_is_void_pointer(typ)
	}
	for typ in [types.Type(types.int_), types.Type(types.void_), void_alias,
		types.Type(types.Pointer{ base_type: &types.Type(types.voidptr_) }),
		types.Type(types.Array{ elem_type: &types.Type(types.voidptr_) }),
		types.Type(types.Map{ key_type: &types.Type(types.String{}), value_type: &types.Type(types.voidptr_) }),
		types.Type(types.FnType{ return_type: &types.Type(types.voidptr_) })] {
		assert !type_is_void_pointer(typ)
	}
}

fn test_enum_autostr_emission_follows_used_function_filter() {
	test_dir := os.join_path(os.vtmp_dir(), 'v_enum_autostr_used_${os.getpid()}')
	os.rmdir_all(test_dir) or {}
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	source_path := os.join_path(test_dir, 'main.v')
	os.write_file(source_path, 'module main

enum Used {
	one
}

enum Unused {
	two
}

fn main() {}
') or {
		panic(err)
	}
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(source_path)
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	mut g := FlatGen.new()
	c_source := g.gen_with_used_options(a, {
		'main':          true
		'Used__autostr': true
	}, &tc, true)
	assert c_source.contains('string Used__autostr(main__Used it)'), c_source
	assert !c_source.contains('Unused__autostr'), c_source
}

// cgen names `<Enum>__autostr` helpers from checked `types.Enum` names, which already
// identify the declaring module. Reading them through the current file's imports would
// retarget them: with `import a as real_a` and `import b as a`, a value returned by
// `real_a.make()` has type `a.Kind`, and it must not become `b.Kind`.
fn test_enum_autostr_c_name_ignores_current_file_imports() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	tc.enum_names[flat.source_type_id('Kind')] = true
	tc.enum_names[flat.source_type_id('a.Kind')] = true
	tc.enum_names[flat.source_type_id('b.Kind')] = true
	tc.cur_file = '/tmp/main.v'
	tc.cur_module = 'main'
	tc.file_imports['/tmp/main.v\nreal_a'] = 'a'
	tc.file_imports['/tmp/main.v\na'] = 'b'
	tc.selective_import_files['/tmp/main.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('Kind'): [flat.source_type_id('b.Kind')]
		}
	}
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc

	assert g.enum_autostr_c_name(flat.source_type_id('a.Kind')) == 'a__Kind'
	assert g.enum_autostr_c_name(flat.source_type_id('b.Kind')) == 'b__Kind'
	assert g.enum_autostr_c_name(flat.source_type_id('Kind')) == 'Kind'
	assert g.enum_autostr_c_name(flat.source_type_id('main.Kind')) == 'Kind'
}

fn test_optional_typedef_collection_ignores_incomplete_call_type_text() {
	mut ast := &flat.FlatAst{}
	ast.nodes = [flat.Node{
		kind: .call
		typ:  flat.source_type_id('?([]')
	}, flat.Node{
		kind: .call
		typ:  flat.source_type_id('?string')
	}]
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	g.collect_optional_typedefs()
	assert g.needed_optional_types.contains('__Vo_string')
	assert g.needed_optional_types.ids.len == 1
}

fn test_optional_payload_qualifies_concrete_generic_struct() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.structs[flat.source_type_id('json2.StructKeyDecodeResult_TestEchoArgs')] = []types.StructField{}
	tc.structs[flat.source_type_id('AnyStruct[json2.Any]')] = []types.StructField{}
	tc.struct_modules[flat.source_type_id('AnyStruct[json2.Any]')] = 'main'
	tc.structs[flat.source_type_id('async.Task_mcp__Response')] = []types.StructField{}
	tc.structs[flat.source_type_id('types.Array')] = []types.StructField{}
	tc.file_imports['main.v\njson'] = 'json2'
	tc.cur_file = 'main.v'
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	value_type := types.Type(types.Struct{
		name_id: flat.source_type_id('StructKeyDecodeResult_TestEchoArgs')
	})
	pointer_type := types.Type(types.Pointer{
		base_type: &types.Type(types.Struct{
			name_id: flat.source_type_id('Task_mcp__Response')
		})
	})
	assert g.optional_payload_c_type(value_type) == 'json2__StructKeyDecodeResult_TestEchoArgs'
	assert g.optional_payload_c_type(pointer_type) == 'async__Task_mcp__Response*'
	alias_payload := g.optional_payload_c_type(types.Type(types.Struct{
		name_id: flat.source_type_id('main.AnyStruct[json.Any]')
	}))
	assert alias_payload == 'AnyStruct_json2__Any'
	assert g.optional_payload_c_type(types.Type(types.Array{
		elem_type: &types.Type(types.int_)
	})) == 'Array'
	result_type := types.Type(types.ResultType{
		base_type: types.new_type_reference(value_type)
	})
	assert g.optional_type_name(result_type) == '__Vr_json2__StructKeyDecodeResult_TestEchoArgs'
	assert flat.source_type_name(g.needed_optional_types.value_id('__Vr_json2__StructKeyDecodeResult_TestEchoArgs')) == 'json2__StructKeyDecodeResult_TestEchoArgs'
}

fn test_concrete_optional_enum_uses_common_int_abi() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	option_enum := types.Type(types.OptionType{
		base_type: &types.Type(types.Enum{ name_id: flat.source_type_id('State') })
	})
	assert g.optional_type_name(option_enum) == '__v_option'
	assert g.optional_type_name(option_enum) == '__v_option'
	assert !g.needed_optional_types.contains('__Vo_int')
}

fn test_value_type_qualifies_concrete_generic_struct() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.structs[flat.source_type_id('orm.QueryBuilder_User')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	value_type := types.Type(types.Struct{
		name_id: flat.source_type_id('QueryBuilder_User')
	})
	pointer_type := types.Type(types.Pointer{
		base_type: types.new_type_reference(value_type)
	})
	assert g.value_c_type(value_type) == 'orm__QueryBuilder_User'
	assert g.value_c_type(pointer_type) == 'orm__QueryBuilder_User*'
}

fn test_optional_payload_ignores_import_aliases_from_other_files() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.cur_file = 'json/any.v'
	tc.structs[flat.source_type_id('json.Any')] = []types.StructField{}
	tc.structs[flat.source_type_id('json2.Any')] = []types.StructField{}
	tc.structs[flat.source_type_id('AnyStruct[json.Any]')] = []types.StructField{}
	tc.structs[flat.source_type_id('AnyStruct[json2.Any]')] = []types.StructField{}
	tc.file_imports['unrelated.v\njson'] = 'json2'
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	alias_payload := g.optional_payload_c_type(types.Type(types.Struct{
		name_id: flat.source_type_id('main.AnyStruct[json.Any]')
	}))
	assert alias_payload == 'main__AnyStruct_json__Any'
}

fn test_import_alias_type_text_uses_the_node_source_file() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.cur_file = 'unrelated.v'
	tc.file_imports['driver.v\npref'] = 'v.pref'
	tc.file_imports['unrelated.v\npref'] = 'v.pref'
	tc.file_imports['parser.v\ntoken'] = 'v.token'
	tc.structs[flat.source_type_id('token.Pos')] = []types.StructField{}
	tc.structs[flat.source_type_id('v.token.Pos')] = []types.StructField{}
	tc.struct_modules[flat.source_type_id('token.Pos')] = 'v.token'
	tc.file_modules['parser.v'] = 'parser'
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(flat.source_type_id('&pref.Preferences'), 'driver.v')) == '&v.pref.Preferences'
	assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(flat.source_type_id('map[string][]pref.Target'), 'driver.v')) == 'map[string][]v.pref.Target'
	assert g.canonical_import_alias_type_in_file(flat.source_type_id('token.Pos'), 'parser.v').name() == 'v.token.Pos'
	for _ in 0 .. 3 {
		for file in ['driver.v', 'unrelated.v'] {
			expected := if file == 'driver.v' {
				'&v.pref.Preferences'
			} else {
				'&v.pref.Preferences'
			}
			assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(flat.source_type_id('&pref.Preferences'.clone()), file.clone())) == expected
			assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(flat.source_type_id(' &pref.Preferences '), file)) == expected
		}
	}
	assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(flat.source_type_id(' &&int '), 'driver.v')) == '&&int'
	assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(flat.source_type_id('map[ string ] []int'), 'driver.v')) == 'map[string][]int'
	assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(flat.source_type_id('Box[int,string]'), 'driver.v')) == 'Box[int, string]'
}

fn test_exact_import_type_lookup_uses_qualified_declaration_keys() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	for module_name in ['dep.nested', 'main', 'builtin'] {
		key := qualify_name_in_module(module_name, 'Item')
		g.register_struct_decl_info('Item', key, module_name, '', flat.Node{
			kind:  .struct_decl
			value: 'Item'
		})
		resolved := g.exact_known_import_type_text(flat.source_type_id('${module_name}.Item')) or { panic('missing declaration') }
		assert resolved is types.Struct
		assert resolved.name() == '${module_name}.Item'
	}
	assert g.exact_known_import_type_text(flat.source_type_id('other.Item')) == none
	// The bare declaration now belongs to builtin, so it cannot satisfy main.
	assert g.exact_known_import_type_text(flat.source_type_id('main.Item')) == none
	tc.sum_types.set(flat.source_type_id('dep.Value'), ['int', 'string'])
	assert g.exact_known_import_type_text(flat.source_type_id('dep.Value'))? is types.SumType
}

fn test_import_type_cache_keeps_file_contexts_separate() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.file_imports['first.v\nmodel'] = 'first.model'
	tc.file_imports['second.v\nmodel'] = 'second.model'
	tc.structs[flat.source_type_id('first.model.Item')] = []types.StructField{}
	tc.structs[flat.source_type_id('second.model.Item')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.skip_generics = true
	for _ in 0 .. 3 {
		for file in ['first.v', 'second.v'] {
			for typ in ['model.Item', '&model.Item', '[]model.Item', '?model.Item'] {
				cached := g.canonical_import_alias_type_in_file(flat.source_type_id(typ.clone()), file.clone())
				uncached := g.canonical_import_alias_type_in_file_uncached(flat.source_type_id(typ), file)
				assert cached == uncached
				assert cached.name().contains(file.all_before('.') + '.model.Item')
			}
		}
	}
	// A new generation must not retain types from the previous declaration table.
	g.reset_context_lookup_caches()
	tc.file_imports['first.v\nmodel'] = 'second.model'
	assert g.canonical_import_alias_type_in_file(flat.source_type_id('model.Item'), 'first.v').name() == 'second.model.Item'
}

fn test_unqualified_type_normalization_cache_preserves_spacing_and_nesting() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	for input, expected in {
		'&&int':                          '&&int'
		'& ? []int':                      '&?[]int'
		'[]map[ string ] []int':          '[]map[string][]int'
		'map[string]Box[int,string]':     'map[string]Box[int, string]'
		'Box[int,string]':                'Box[int, string]'
		'Box[ int ,string ]':             'Box[int, string]'
		'Box[map[string][]int, ?string]': 'Box[map[string][]int, ?string]'
		'[3]int':                         '[3]int'
	} {
		for file in ['one.v', 'two.v', 'one.v'] {
			assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(flat.source_type_id(input.clone()), file)) == expected
		}
	}
	assert g.import_type_cache.unqualified_texts.entries.len > 0
	assert g.import_type_cache.by_file.len == 0
	g.reset_context_lookup_caches()
	assert g.import_type_cache.unqualified_texts.entries.len == 0
}

fn test_import_alias_type_normalization_preserves_primitive_containers_and_named_types() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.cur_file = 'driver.v'
	tc.file_imports['driver.v\nmodel'] = 'app.model'
	tc.structs[flat.source_type_id('app.model.Item')] = []types.StructField{}
	tc.structs[flat.source_type_id('Box[int, string]')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	node := flat.Node{ kind: .ident }
	for text in ['int', 'string', 'voidptr', '&&int', '?[]int', '!map[string][]u8', '[3]int'] {
		typ := tc.parse_type(flat.source_type_id(text))
		assert g.canonical_import_alias_type_for_node(typ, &node) == typ
		assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(typ.source_type_id(), 'driver.v')) == typ.name()
	}
	for text, expected in {
		'model.Item':      'app.model.Item'
		'&model.Item':     '&app.model.Item'
		'[]model.Item':    '[]app.model.Item'
		'?model.Item':     '?app.model.Item'
		'Box[int,string]': 'Box[int, string]'
	} {
		// Stale nominal spellings still require import and generic normalization.
		typ := types.Type(types.Struct{ name_id: flat.source_type_id(text) })
		assert g.canonical_import_alias_type_for_node(typ, &node).name() == expected
	}
	wrapped := types.Type(types.Array{
		elem_type: &types.Type(types.Pointer{
			base_type: &types.Type(types.Struct{ name_id: flat.source_type_id('model.Item') })
		})
	})
	assert g.canonical_import_alias_type_for_node(wrapped, &node).name() == '[]&app.model.Item'
}

fn test_optional_payload_qualifies_interface() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.interface_names[flat.source_type_id('firebird.Value')] = true
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	value_type := types.Type(types.Interface{
		name_id: flat.source_type_id('Value')
	})
	assert g.optional_payload_c_type(value_type) == 'firebird__Value'
	result_type := types.Type(types.ResultType{
		base_type: types.new_type_reference(value_type)
	})
	assert g.optional_type_name(result_type) == '__Vr_firebird__Value'
}

fn test_optional_payload_keeps_concrete_c_type_with_interface_collision() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.interface_names[flat.source_type_id('pkg.Value')] = true
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	value_type := types.Type(types.Struct{
		name_id: flat.source_type_id('C.Value')
	})
	assert g.value_c_type(value_type) == 'Value'
	assert g.optional_payload_c_type(value_type) == 'Value'
	result_type := types.Type(types.ResultType{
		base_type: types.new_type_reference(value_type)
	})
	assert g.optional_type_name(result_type) == '__Vr_Value'
}

fn test_c_alias_value_type_preserves_the_system_typedef() {
	mut g := FlatGen.new()
	c_alias := types.Type(types.Alias{
		name_id:   flat.source_type_id('C.DWORD')
		base_type: &types.Type(types.u32_)
	})
	assert g.value_c_type(c_alias) == 'DWORD'
	assert g.value_c_type(types.Type(types.Pointer{ base_type: types.new_type_reference(c_alias) })) == 'DWORD*'
}

fn test_optional_typedef_keeps_qualified_interface_with_struct_collision() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.interface_names[flat.source_type_id('cipher.Block')] = true
	tc.structs[flat.source_type_id('hash.Block')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	assert g.emit_optional_typedef('__Vo_cipher__Block', 'cipher__Block')
	assert g.sb.str().contains('cipher__Block value; } __Vo_cipher__Block;')
}

fn test_precomputed_qualified_struct_c_types_preserve_ambiguity_checks() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.structs[flat.source_type_id('first.Entry')] = []types.StructField{}
	tc.structs[flat.source_type_id('second.Entry')] = []types.StructField{}
	tc.structs[flat.source_type_id('outer.inner.Value')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	g.precompute_qualified_struct_c_types()
	assert g.qualified_struct_c_types_ready
	assert g.qualified_struct_c_types('Entry').len == 2
	assert g.qualified_struct_c_types('inner__Value') == ['outer__inner__Value']
	assert g.stale_ambiguous_qualified_struct_c_type('Entry')
	assert !g.stale_missing_qualified_struct_c_type('first__Entry')
	assert g.stale_missing_qualified_struct_c_type('missing__Entry')
}

fn test_optional_payload_does_not_qualify_ambiguous_interface() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.cur_module = 'json2'
	tc.interface_names[flat.source_type_id('firebird.Value')] = true
	tc.interface_names[flat.source_type_id('json2.Value')] = true
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	value_type := types.Type(types.Interface{
		name_id: flat.source_type_id('Value')
	})
	assert g.optional_payload_c_type(value_type) == 'Value'
	assert g.stale_ambiguous_qualified_interface_c_type('Value')
}

fn test_optional_array_typedef_ignores_nominal_name_collisions() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.interface_names[flat.source_type_id('first.Array')] = true
	tc.interface_names[flat.source_type_id('second.Array')] = true
	tc.structs[flat.source_type_id('first.Array')] = []types.StructField{}
	tc.structs[flat.source_type_id('second.Array')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	assert g.stale_ambiguous_qualified_interface_c_type('Array')
	assert g.stale_ambiguous_qualified_struct_c_type('Array')
	assert g.emit_optional_typedef('__Vo_Array', 'Array')
	assert g.sb.str().contains('Array value; } __Vo_Array;')
}

fn test_optional_builtin_typedef_ignores_nominal_name_collisions() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.structs[flat.source_type_id('first.u64')] = []types.StructField{}
	tc.structs[flat.source_type_id('second.u64')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	assert g.stale_ambiguous_qualified_struct_c_type('u64')
	assert g.emit_optional_typedef('__Vo_u64', 'u64')
	assert g.sb.str().contains('u64 value; } __Vo_u64;')
}

fn test_optional_enum_typedef_ignores_struct_name_collisions() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.enum_names[flat.source_type_id('input.Key')] = true
	tc.structs[flat.source_type_id('config.Key')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	assert g.stale_missing_qualified_struct_c_type('input__Key')
	assert g.emit_optional_typedef('__v_option_input__Key', 'input__Key')
	assert g.sb.str().contains('input__Key value; } __v_option_input__Key;')
}

fn test_optional_flag_enum_typedef_ignores_struct_name_collisions() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.flag_enums[flat.source_type_id('input.Mods')] = true
	tc.structs[flat.source_type_id('config.Mods')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	assert g.stale_missing_qualified_struct_c_type('input__Mods')
	assert g.emit_optional_typedef('__v_option_input__Mods', 'input__Mods')
	assert g.sb.str().contains('input__Mods value; } __v_option_input__Mods;')
}

fn test_optional_sum_typedef_ignores_struct_name_collisions() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.sum_types.set(flat.source_type_id('types.Type'), ['types.Primitive', 'types.Struct'])
	tc.structs[flat.source_type_id('first.Type')] = []types.StructField{}
	tc.structs[flat.source_type_id('second.Type')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	assert g.stale_missing_qualified_struct_c_type('types__Type')
	assert g.is_known_sum_c_type('types__Type')
	assert g.emit_optional_typedef('__Vo_types__Type', 'types__Type')
	assert g.sb.str().contains('types__Type value; } __Vo_types__Type;')
}

fn test_sum_name_resolution_keeps_a_qualified_concrete_type_out_of_a_namesake_sum() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.sum_types.set(flat.source_type_id('sum_mod.Any'), ['int', 'string'])
	tc.interface_names[flat.source_type_id('pkg.iface_mod.Any')] = true
	tc.structs[flat.source_type_id('struct_mod.Any')] = []types.StructField{}
	tc.enum_names[flat.source_type_id('enum_mod.Any')] = true
	tc.type_aliases.set_id(flat.source_type_id('alias_mod.Any'), flat.source_type_id('struct_mod.Any'))
	tc.cur_file = 'main.v'
	tc.file_imports['main.v\niface_mod'] = 'pkg.iface_mod'
	tc.file_imports['main.v\npkg'] = 'unrelated.module'
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	g.precompute_sum_name_lookup()

	assert flat.source_type_name(g.resolve_sum_name(flat.source_type_id('sum_mod.Any'))) == 'sum_mod.Any'
	// The short name still reaches the only sum type that declares it.
	assert flat.source_type_name(g.resolve_sum_name(flat.source_type_id('Any'))) == 'sum_mod.Any'
	// Namesakes resolve to their concrete declarations, so they are not boxed
	// into `sum_mod.Any` when a value is converted to them.
	assert flat.source_type_name(g.resolve_source_sum_name(flat.source_type_id('iface_mod.Any'), 'main.v')) == 'pkg.iface_mod.Any'
	// A canonical name is not expanded again when its first component also
	// happens to be an import alias in the current file.
	assert flat.source_type_name(g.resolve_sum_name(flat.source_type_id('pkg.iface_mod.Any'))) == 'pkg.iface_mod.Any'
	assert flat.source_type_name(g.resolve_sum_name(flat.source_type_id('struct_mod.Any'))) == 'struct_mod.Any'
	assert flat.source_type_name(g.resolve_sum_name(flat.source_type_id('enum_mod.Any'))) == 'enum_mod.Any'
	assert flat.source_type_name(g.resolve_sum_name(flat.source_type_id('alias_mod.Any'))) == 'alias_mod.Any'
	// An unknown qualified name keeps the short-name fallback, which is what
	// resolves aliased module paths such as `x.json2.Any`.
	assert flat.source_type_name(g.resolve_sum_name(flat.source_type_id('unknown_mod.Any'))) == 'sum_mod.Any'
}

fn test_sum_name_resolution_prefers_a_live_import_alias_over_an_exact_namesake_sum() {
	mut ast := &flat.FlatAst{}
	ast.add_node(flat.Node{ kind: .file, value: 'main.v' })
	ast.add_node(flat.Node{ kind: .module_decl, value: 'main' })
	ast.add_node(flat.Node{ kind: .import_decl, value: 'pkg.iface_mod', typ: flat.source_type_id('iface_mod') })
	mut tc := types.TypeChecker.new(ast)
	tc.collect(ast)
	tc.sum_types.set(flat.source_type_id('iface_mod.Any'), ['int', 'string'])
	tc.interface_names[flat.source_type_id('pkg.iface_mod.Any')] = true
	tc.cur_file = 'main.v'
	tc.file_imports['main.v\niface_mod'] = 'pkg.iface_mod'
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	g.precompute_sum_name_lookup()

	assert flat.source_type_name(g.resolve_source_sum_name(flat.source_type_id('iface_mod.Any'), 'main.v')) == 'pkg.iface_mod.Any'
	// Resolved type metadata is canonical and must not be interpreted through the
	// current source file's imports.
	assert flat.source_type_name(g.resolve_sum_name(flat.source_type_id('iface_mod.Any'))) == 'iface_mod.Any'
	assert flat.source_type_name(g.resolve_source_sum_name(flat.source_type_id('iface_mod.Any'), 'dependency.v')) == 'iface_mod.Any'
	typ_field := ast.add_node(flat.Node{ kind: .field_init, value: 'typ' })
	payload_field := ast.add_node(flat.Node{ kind: .field_init, value: '_string' })
	children_start := ast.children.len
	ast.children << typ_field
	ast.children << payload_field
	generated := flat.Node{
		kind:           .struct_init
		children_start: i32(children_start)
		children_count: 2
		value:          'iface_mod.Any'
		typ:            flat.source_type_id('iface_mod.Any')
	}
	assert flat.source_type_name(g.lowered_struct_init_sum_name(generated)) == 'iface_mod.Any'
	// The literal's canonical sum metadata also controls whether it needs
	// runtime storage; the source-file alias must not make it static.
	assert !g.is_const_expr(ast.add_node(generated))
}

fn test_sum_const_storage_ignores_a_namesake_struct_import() {
	mut ast := &flat.FlatAst{}
	ast.add_node(flat.Node{ kind: .file, value: 'main.v' })
	ast.add_node(flat.Node{ kind: .module_decl, value: 'main' })
	ast.add_node(flat.Node{ kind: .import_decl, value: 'pkg.value_mod', typ: flat.source_type_id('value_mod') })
	mut tc := types.TypeChecker.new(ast)
	tc.collect(ast)
	tc.sum_types.set(flat.source_type_id('value_mod.Any'), ['int', 'string'])
	tc.structs[flat.source_type_id('pkg.value_mod.Any')] = []types.StructField{}
	tc.cur_file = 'main.v'
	tc.file_imports['main.v\nvalue_mod'] = 'pkg.value_mod'
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	g.precompute_sum_name_lookup()
	assert cgen_unalias_type(tc.parse_type(flat.source_type_id('value_mod.Any'))).name() == 'pkg.value_mod.Any'
	tag_value := ast.add_val(.int_literal, '1')
	payload_value := ast.add_val(.string_literal, 'payload')
	typ_field := ast.add_node(flat.Node{ kind: .field_init, value: 'typ', children_start: i32(ast.children.len), children_count: 1 })
	ast.children << tag_value
	payload_field := ast.add_node(flat.Node{ kind: .field_init, value: '_string', children_start: i32(ast.children.len), children_count: 1 })
	ast.children << payload_value
	children_start := ast.children.len
	ast.children << typ_field
	ast.children << payload_field
	generated := flat.Node{
		kind:           .struct_init
		children_start: i32(children_start)
		children_count: 2
		value:          'value_mod.Any'
		typ:            flat.source_type_id('value_mod.Any')
	}
	assert flat.source_type_name(g.lowered_struct_init_sum_name(generated)) == 'value_mod.Any'
	assert !g.is_const_expr(ast.add_node(generated))
}

fn test_declaration_signature_scan_ignores_unscoped_regular_fn_nodes() {
	mut ast := flat.FlatAst.new()
	ast.add_node(flat.Node{
		kind:  .fn_decl
		value: 'load'
		typ:   flat.source_type_id('!Image')
	})
	mut tc := types.TypeChecker.new(&ast)
	tc.cur_module = 'json2'
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc

	g.collect_declaration_signature_types()
	assert !g.needed_optional_types.contains('__Vo_json2__Image')
}

fn test_declaration_signature_scan_collects_specialized_fn_nodes() {
	mut ast := flat.FlatAst.new()
	fn_id := ast.add_node(flat.Node{
		kind:  .fn_decl
		value: 'decode_T_Data'
		typ:   flat.source_type_id('!Data')
	})
	ast.specialized_fn_nodes[int(fn_id)] = true
	mut tc := types.TypeChecker.new(&ast)
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc

	g.collect_declaration_signature_types()
	assert g.needed_optional_types.contains('__Vr_Data')
}

fn test_specialized_signature_scan_uses_declaration_module() {
	mut ast := flat.FlatAst.new()
	fn_id := ast.add_node(flat.Node{
		kind:  .fn_decl
		value: 'QueryBuilder_Entity_update'
		typ:   flat.source_type_id('!&QueryBuilder[Entity]')
	})
	ast.specialized_fn_nodes[int(fn_id)] = true
	ast.specialized_fn_modules[int(fn_id)] = 'orm'
	mut tc := types.TypeChecker.new(&ast)
	tc.structs[flat.source_type_id('Entity')] = []types.StructField{}
	tc.structs[flat.source_type_id('orm.QueryBuilder[Entity]')] = []types.StructField{}
	tc.struct_modules[flat.source_type_id('orm.QueryBuilder')] = 'orm'
	tc.struct_modules[flat.source_type_id('orm.QueryBuilder[Entity]')] = 'orm'
	tc.struct_generic_params[flat.source_type_id('orm.QueryBuilder')] = types.generic_param_ids(['T'])
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc

	g.collect_declaration_signature_types()
	assert g.needed_optional_types.contains('__Vr_orm__QueryBuilder_Entityptr')
	assert !g.needed_optional_types.contains('__Vr_QueryBuilder_Entityptr')
}

fn test_optional_value_info_preserves_pointer_payload_abi() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc

	option_type := types.Type(types.OptionType{
		base_type: &types.Type(types.Struct{
			name_id: flat.source_type_id('Data')
		})
	})
	payload_ct, payload_type := g.optional_value_info(option_type, '__Vo_Dataptr')
	assert payload_ct == 'Data*'
	assert payload_type is types.Pointer
	assert (payload_type as types.Pointer).base_type.name() == 'Data'
}

fn test_array_equality_depth_follows_the_resolved_element_type() {
	mut elem_type := types.Type(types.int_)
	for _ in 0 .. 8 {
		elem_type = types.Type(types.Array{
			elem_type: types.new_type_reference(elem_type)
		})
	}
	assert array_equality_depth_from_elem_type(elem_type) == 9
}

fn test_enum_decls_resets_checker_module_at_file_boundary() {
	test_dir := os.join_path(os.vtmp_dir(), 'v_enum_decls_module_reset_${os.getpid()}')
	os.rmdir_all(test_dir) or {}
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	main_path := os.join_path(test_dir, 'main.v')
	shadow_path := os.join_path(test_dir, 'shadow.v')
	os.write_file(main_path, 'module main

type Storage = u64

const base = 300

enum Example as Storage {
	a = base + 2
	b
}
') or {
		panic(err)
	}
	os.write_file(shadow_path, 'module shadow

type Storage = u8

const base = 4
') or {
		panic(err)
	}

	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_files([main_path, shadow_path])
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	tc.cur_file = main_path
	tc.cur_module = 'shadow'

	mut g := FlatGen.new()
	g.a = a
	g.tc = &tc
	g.enum_decls()
	c_source := g.sb.str()
	assert c_source.contains('typedef u64 Example;'), c_source
	assert c_source.contains('#define Example__a ((Example)(302))'), c_source
	assert tc.cur_module == 'shadow'
}

fn test_promoted_root_declared_default_recovers_generic_source() {
	mut ast := flat.FlatAst.new()
	size_value := ast.add_node(flat.Node{
		kind:  .sizeof_expr
		value: 'T'
	})
	a_start := ast.children.len
	ast.children << size_value
	a_field := ast.add_node(flat.Node{
		kind:           .field_init
		value:          'a'
		children_start: a_start
		children_count: 1
	})
	b_value := ast.add_node(flat.Node{
		kind:  .int_literal
		value: '4'
	})
	b_start := ast.children.len
	ast.children << b_value
	b_field := ast.add_node(flat.Node{
		kind:           .field_init
		value:          'b'
		children_start: b_start
		children_count: 1
	})
	init_start := ast.children.len
	ast.children << a_field
	ast.children << b_field
	inner_init := ast.add_node(flat.Node{
		kind:           .struct_init
		value:          'Inner'
		typ:            flat.source_type_id('Inner')
		children_start: init_start
		children_count: 2
	})
	embed_start := ast.children.len
	ast.children << inner_init
	embed_field := ast.add_node(flat.Node{
		kind:           .field_decl
		value:          'Inner'
		children_start: embed_start
		children_count: 1
	})
	struct_start := ast.children.len
	ast.children << embed_field
	mut outer_decl := flat.Node{
		kind:           .struct_decl
		value:          'Outer'
		children_start: struct_start
		children_count: 1
	}
	outer_decl.set_generic_params(['T'])
	outer_id := ast.add_node(outer_decl)
	mut tc := types.TypeChecker.new(&ast)
	tc.structs[flat.source_type_id('Inner')] = [
		types.StructField{ name: 'a', typ: types.Type(types.int_) },
		types.StructField{ name: 'b', typ: types.Type(types.int_) },
	]
	tc.structs[flat.source_type_id('Outer[i64]')] = [
		types.StructField{
			name:        'Inner'
			typ:         types.Type(types.Struct{ name_id: flat.source_type_id('Inner') })
			is_embed:    true
			has_default: true
		},
	]
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	g.struct_decl_infos[flat.source_type_id('Outer')] = StructDeclInfo{
		node:      outer_decl
		node_id:   int(outer_id)
		module:    'main'
		file:      'main.v'
		full_name: flat.source_type_id('Outer')
	}
	g.struct_decl_short_infos[flat.source_type_id('Outer')] = g.struct_decl_infos[flat.source_type_id('Outer')]

	// Outer[i64]{ b: 7 } promotes b into the embedded root. Only a is still
	// owed by the root's declared initializer.
	mut set := map[string]bool{}
	set['Inner.b'] = true
	assert g.gen_promoted_root_declared_default(flat.source_type_id('Outer[i64]'), 'Inner', flat.source_type_id('Inner'), 'Inner', mut set, false)
	out := g.sb.str()
	assert out == '.Inner.a = sizeof(i64)'
	assert g.struct_default_generic_params.len == 0
	assert g.struct_default_generic_args_text().len == 0
}

fn test_unalias_type_traverses_without_a_depth_limit() {
	mut typ := types.Type(types.int_)
	for i in 0 .. 2048 {
		alias := types.Alias{
			name_id:   flat.source_type_id('Alias${i}')
			base_type: types.new_type_reference(typ)
		}
		typ = types.Type(alias)
	}
	assert *unalias_type(typ) == types.Type(types.int_)
}

fn test_parameter_descriptor_survives_parameter_table_reuse() {
	a := flat.FlatAst.new()
	tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.tc = &tc
	original := tc.parse_type(flat.source_type_id('[]int'))
	g.cur_param_types['first'] = original
	borrowed := g.current_param_type('first') or { panic('missing parameter') }
	g.cur_param_types.clear()
	for i in 0 .. 1024 {
		g.cur_param_types['next${i}'] = tc.parse_type(flat.source_type_id('string'))
	}
	assert voidptr(borrowed) == voidptr(original)
	assert borrowed.name() == '[]int'
	assert g.current_param_type('first') == none
}

fn test_import_alias_canonicalization_is_idempotent_for_module_path_prefix() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.file_imports['other.v\ntsc'] = 'tsc.execute.tsc'
	tc.file_imports['other.v\ngort'] = 'gostd.gort'
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	for source in ['tsc.CompileTimes', '&tsc.CompileTimes', 'gort.Cell[tsc.CompileTimes]',
		'map[string][]tsc.CompileTimes'] {
		canonical_source_id := g.canonical_import_alias_type_text_in_file(flat.source_type_id(source), 'other.v')
		canonical := flat.source_type_name(canonical_source_id)
		assert canonical.contains('tsc.execute.tsc.CompileTimes')
		assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(canonical_source_id, 'other.v')) == canonical
		assert g.canonical_import_alias_type_text_in_file_uncached(canonical_source_id, 'other.v') == canonical_source_id
	}
}

fn test_import_type_ids_preserve_padded_wrapper_normalization() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	for source in ['Foo', 'fn () int', 'shared Foo', ' Foo ', ' & ? Foo ', ' & ! Foo '] {
		id := flat.source_type_id(source)
		numeric := g.canonical_import_alias_type_text_in_file(id, 'clean.v')
		parsed := g.canonical_import_alias_type_text_in_file_uncached(id, 'clean.v')
		assert numeric == parsed
	}
	assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(flat.source_type_id(' & ? Foo '), 'clean.v')) == '&?Foo'
	assert flat.source_type_name(g.canonical_import_alias_type_text_in_file(flat.source_type_id(' & ! Foo '), 'clean.v')) == '&!Foo'
}

fn test_field_type_cache_distinguishes_many_owners_with_the_same_field() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	tc.cur_module = 'main'
	mut ids := []u32{}
	for i in 0 .. 320 {
		name := 'main.CacheOwner_${i}'
		ids << flat.source_type_id(name)
		tc.structs[flat.source_type_id(name)] = [types.StructField{
			name: 'value'
			typ:  if i % 2 == 0 { types.Type(types.int_) } else { types.Type(types.string_) }
		}]
	}
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	g.cache_struct_fields = true
	g.struct_decl_pref_cache = &StructDeclPrefCache{}
	for _ in 0 .. 2 {
		for i, id in ids {
			expected := if i % 2 == 0 { types.Type(types.int_) } else { types.Type(types.string_) }
			assert g.struct_field_type(id, 'value')? == expected
			assert g.struct_field_type(id, 'missing') == none
			assert g.struct_field_type(id, 'value')? == expected
		}
	}
}

fn test_shared_generic_substitution_keeps_exact_source_ids() {
	type_param := flat.source_type_id('T')
	concrete := flat.source_type_id('lib.Box[map[string][]lib.Item]')
	assert substitute_shared_generic_type_text(type_param, ['T'], [concrete]) == concrete
	assert substitute_shared_generic_type_text(flat.source_type_id(' \tT '), ['T'], [concrete]) == concrete
	assert substitute_shared_generic_type_text(type_param, ['T'], [u32(0)]) == 0
	assert substitute_shared_generic_type_text(type_param, ['T', 'T'], [concrete, flat.source_type_int]) == concrete
	unchanged := flat.source_type_id('Unrelated')
	assert substitute_shared_generic_type_text(unchanged, ['T'], [concrete]) == unchanged
	padded := flat.source_type_id(' T ')
	assert substitute_shared_generic_type_text(padded, ['T'], []u32{}) == padded
	blank := flat.source_type_id(' \t ')
	assert substitute_shared_generic_type_text(blank, ['T'], [concrete]) == blank
	assert substitute_shared_generic_type_text(flat.source_type_id(' U '), ['T', 'U'], [concrete]) == flat.source_type_id('U')
}

fn test_shared_generic_substitution_preserves_composite_spelling_rules() {
	params := ['T', 'U']
	args := [flat.source_type_id('lib.Item'), flat.source_type_int]
	inputs := ['&T', 'mut T', '?T', '!T', '...T', 'shared T', 'atomic T', 'chan T', 'thread T',
		'[]T', 'map[T][]U', '[T]U', '(T, []U)', 'Box[T, map[string]U]',
		'fn (mut item T, next fn (U) T) ?T']
	expected := ['&lib.Item', 'mut lib.Item', '?lib.Item', '!lib.Item', '...lib.Item', 'shared lib.Item',
		'atomic lib.Item', 'chan lib.Item', 'thread lib.Item', '[]lib.Item', 'map[lib.Item][]int',
		'[T]int', '(lib.Item, []int)', 'Box[lib.Item, map[string]int]',
		'fn (mut item lib.Item, next fn (int) lib.Item) ?lib.Item']
	for i, input in inputs {
		assert substitute_shared_generic_type_text(flat.source_type_id(input), params, args) == flat.source_type_id(expected[i])
	}
}

module markused

import v.flat
import v.types

fn test_runtime_helper_queries_keep_wrapped_errors_after_scalar_comparisons() {
	mut a := flat.FlatAst{}
	mut tc := types.TypeChecker.new(&a)
	mut cache := map[u32]int{}
	for scalar in [types.Type(types.int_), types.Type(types.f64_), types.Type(types.string_),
		types.Type(types.char_), types.Type(types.rune_), types.Type(types.isize_),
		types.Type(types.usize_), types.Type(types.void_), types.Type(types.nil_),
		types.Type(types.none_), types.Type(types.bool_)] {
		assert !markused_type_equality_uses_ierror(scalar, &tc, mut cache)
	}
	error_type := types.Type(types.Interface{ name_id: flat.source_type_id('builtin.IError') })
	alias := types.Type(types.Alias{ name_id: flat.source_type_id('support.int'), base_type: error_type })
	for wrapped in [alias, types.Type(types.OptionType{ base_type: alias }),
		types.Type(types.ResultType{ base_type: alias }), types.Type(types.Array{ elem_type: alias }),
		types.Type(types.ArrayFixed{ elem_type: alias, len: 2 }),
		types.Type(types.Map{ key_type: types.string_, value_type: alias }),
		types.Type(types.MultiReturn{ types: [types.Type(types.int_), alias] })] {
		assert markused_type_equality_uses_ierror(wrapped, &tc, mut cache)
	}
	// Equality does not descend into pointers, even when their base is IError.
	assert !markused_type_equality_uses_ierror(types.Pointer{ base_type: error_type }, &tc,
		mut cache)
	assert !markused_type_equality_uses_ierror(types.Unknown{ reason: 'generic placeholder T' },
		&tc, mut cache)
}

fn test_channel_stringification_keeps_alias_module_context_after_scalar_prints() {
	mut a := flat.FlatAst{}
	mut tc := types.TypeChecker.new(&a)
	mut scan := RuntimeHelpersScan{}
	channel := types.Type(types.Channel{ elem_type: types.int_ })
	alias := types.Type(types.Alias{ name_id: flat.source_type_id('Value'), base_type: channel })
	tc.fn_ret_types['first.Value.str'] = types.string_
	for current_module in ['first', 'second'] {
		for scalar in [types.Type(types.string_), types.Type(types.int_), types.Type(types.nil_),
			types.Type(types.none_)] {
			assert !markused_type_stringifies_channel(scalar, current_module, &tc,
				mut scan.channel_stringify_cache)
		}
	}
	assert !markused_type_stringifies_channel(alias, 'first', &tc,
		mut scan.channel_stringify_cache)
	assert markused_type_stringifies_channel(alias, 'second', &tc,
		mut scan.channel_stringify_cache)
	assert !markused_type_stringifies_channel(alias, 'first', &tc,
		mut scan.channel_stringify_cache)
	assert markused_type_stringifies_channel(types.Pointer{ base_type: channel }, 'first', &tc,
		mut scan.channel_stringify_cache)
	assert !markused_type_stringifies_channel(types.Unknown{ reason: 'generic placeholder T' },
		'second', &tc, mut scan.channel_stringify_cache)
}

fn test_runtime_helper_queries_keep_recursive_nominal_payloads_and_custom_str() {
	mut a := flat.FlatAst{}
	mut tc := types.TypeChecker.new(&a)
	mut equality_cache := map[u32]int{}
	mut channel_cache := map[string]&MarkusedTypeResults{}
	error_type := types.Type(types.Interface{ name_id: flat.source_type_id('IError') })
	channel := types.Type(types.Channel{ elem_type: types.int_ })
	error_box := types.Type(types.Struct{ name_id: flat.source_type_id('support.int') })
	channel_box := types.Type(types.Struct{ name_id: flat.source_type_id('support.string') })
	tc.structs[flat.source_type_id('support.int')] = [
		types.StructField{ name: 'recursive', typ: error_box },
		types.StructField{ name: 'code', typ: types.int_ },
		types.StructField{ name: 'cause', typ: error_type },
	]
	tc.structs[flat.source_type_id('support.string')] = [
		types.StructField{ name: 'recursive', typ: channel_box },
		types.StructField{ name: 'label', typ: types.string_ },
		types.StructField{ name: 'events', typ: channel },
	]
	assert !markused_type_equality_uses_ierror(types.int_, &tc, mut equality_cache)
	assert !markused_type_stringifies_channel(types.string_, 'support', &tc, mut channel_cache)
	// Nominal payloads with builtin-like suffixes must retain their own dependency traversal.
	assert markused_type_equality_uses_ierror(error_box, &tc, mut equality_cache)
	assert markused_type_stringifies_channel(channel_box, 'support', &tc, mut channel_cache)
	assert markused_type_stringifies_channel(types.Map{
		key_type:   types.string_
		value_type: channel_box
	}, 'support', &tc, mut channel_cache)
	tc.fn_ret_types['support.Custom.str'] = types.string_
	tc.structs[flat.source_type_id('support.Custom')] = [types.StructField{ name: 'events', typ: channel }]
	assert !markused_type_stringifies_channel(types.Struct{ name_id: flat.source_type_id('support.Custom') }, 'support',
		&tc, mut channel_cache)
	assert markused_type_equality_uses_ierror(error_box, &tc, mut equality_cache)
}

fn map_runtime_leaf_values() []types.Type {
	return [
		types.Type(types.bool_),
		types.Type(types.int_),
		types.Type(types.i8_),
		types.Type(types.i64_),
		types.Type(types.u8_),
		types.Type(types.u64_),
		types.Type(types.i128_),
		types.Type(types.u128_),
		types.Type(types.f32_),
		types.Type(types.f64_),
		types.Type(types.String{}),
		types.Type(types.Char{}),
		types.Type(types.Rune{}),
		types.Type(types.ISize{}),
		types.Type(types.USize{}),
		types.Type(types.Void{}),
		types.Type(types.Nil{}),
		types.Type(types.None{}),
	]
}

fn test_map_runtime_semantic_leaves_do_not_require_map_helpers() {
	mut a := flat.FlatAst.new()
	tc := types.TypeChecker.new(&a)
	mut scan := RuntimeHelpersScan{}
	for typ in map_runtime_leaf_values() {
		assert !scan.type_needs_map_runtime(typ, &tc), typ.name()
	}
	assert scan.map_type_cache.len == 0
}

fn test_map_runtime_wrappers_preserve_leaf_and_map_results() {
	mut a := flat.FlatAst.new()
	tc := types.TypeChecker.new(&a)
	for elem in [types.Type(types.int_), types.Type(types.Map{
		key_type:   types.Type(types.String{})
		value_type: types.Type(types.int_)
	})] {
		expected := elem is types.Map
		for typ in [
			types.Type(types.Alias{ name_id: flat.source_type_id('Values'), base_type: elem }),
			types.Type(types.Pointer{ base_type: elem }),
			types.Type(types.OptionType{ base_type: elem }),
			types.Type(types.ResultType{ base_type: elem }),
			types.Type(types.Array{ elem_type: elem }),
			types.Type(types.ArrayFixed{ elem_type: elem, len: 3 }),
			types.Type(types.Channel{ elem_type: elem }),
		] {
			mut scan := RuntimeHelpersScan{}
			assert scan.type_needs_map_runtime(typ, &tc) == expected, typ.name()
			assert scan.type_needs_map_runtime(typ, &tc) == expected, typ.name()
		}
	}
}

fn test_map_runtime_mixed_signatures_and_recursive_structs_keep_maps() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mapped := types.Type(types.Map{
		key_type:   types.Type(types.String{})
		value_type: types.Type(types.int_)
	})
	self_type := types.Type(types.Struct{ name_id: flat.source_type_id('Recursive') })
	tc.structs[flat.source_type_id('Recursive')] = [
		types.StructField{ name: 'marker', typ: types.Type(types.int_) },
		types.StructField{ name: 'next', typ: types.Type(types.Pointer{ base_type: self_type }) },
		types.StructField{ name: 'values', typ: types.Type(types.ArrayFixed{ elem_type: mapped, len: 2 }) },
	]
	for typ in [
		self_type,
		types.Type(types.FnType{
			params:      [types.FnParam{ typ: types.Type(types.int_) },
				types.FnParam{ typ: types.Type(types.Pointer{ base_type: mapped }) }]
			return_type: types.Type(types.Void{})
		}),
		types.Type(types.FnType{
			params:      [types.FnParam{ typ: types.Type(types.String{}) }]
			return_type: types.Type(types.ResultType{ base_type: mapped })
		}),
		types.Type(types.MultiReturn{
			types: [types.Type(types.int_), types.Type(types.OptionType{ base_type: mapped })]
		}),
	] {
		mut scan := RuntimeHelpersScan{}
		assert scan.type_needs_map_runtime(typ, &tc), typ.name()
		assert scan.type_needs_map_runtime(typ, &tc), typ.name()
	}
}

fn test_map_runtime_generic_placeholders_and_unknowns_keep_existing_results() {
	mut a := flat.FlatAst.new()
	tc := types.TypeChecker.new(&a)
	generic := types.Type(types.Unknown{ reason: 'generic placeholder T', generic: true })
	unknown := types.Type(types.Unknown{ reason: 'unresolved value' })
	mut scan := RuntimeHelpersScan{}
	assert scan.type_needs_map_runtime(generic, &tc)
	assert !scan.type_needs_map_runtime(unknown, &tc)
	assert scan.type_needs_map_runtime(types.Type(types.Alias{
		name_id:   flat.source_type_id('Deferred')
		base_type: generic
	}), &tc)
	assert scan.type_needs_map_runtime(generic, &tc)
	assert !scan.type_needs_map_runtime(unknown, &tc)
}

fn test_map_runtime_nominal_primitive_spelling_keeps_semantic_cache_order() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mapped := types.Type(types.Map{
		key_type:   types.Type(types.String{})
		value_type: types.Type(types.int_)
	})
	// Hand-built metadata can reuse a primitive spelling; its semantic tag differs.
	for leaf in [types.Type(types.int_), types.Type(types.String{})] {
		name := leaf.name()
		nominal := types.Type(types.Struct{ name_id: flat.source_type_id(name) })
		tc.structs[flat.source_type_id(name)] = [types.StructField{ name: 'values', typ: mapped }]
		for leaf_first in [false, true] {
			mut scan := RuntimeHelpersScan{}
			if leaf_first {
				assert !scan.type_needs_map_runtime(leaf, &tc)
			}
			assert scan.type_needs_map_runtime(nominal, &tc)
			assert !scan.type_needs_map_runtime(leaf, &tc)
			assert scan.type_needs_map_runtime(nominal, &tc)
		}
	}
}

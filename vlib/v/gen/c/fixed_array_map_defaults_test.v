module c

import v.flat
import v.types

fn test_partial_cache_discovers_omitted_map_fields_before_helper_definitions() {
	mut a := flat.FlatAst.new()
	file_id := a.add_val(.file, 'builtin.vh')
	module_id := a.add_val(.module_decl, 'builtin')
	fn_id := a.add_node(flat.Node{
		kind:   .fn_decl
		value:  'fast_string_eq'
		typ:    flat.source_type_bool
		is_mut: true
	})
	mut tc := types.TypeChecker.new(&a)
	tc.fn_ret_types['fast_string_eq'] = types.bool_
	tc.structs[flat.source_type_id('sample.Box')] = [types.StructField{
		name: 'counts'
		typ:  types.Map{
			key_type:   &types.Type(types.ArrayFixed{
				elem_type: types.Type(types.string_)
				len:       2
			})
			value_type: &types.Type(types.int_)
		}
	}]
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.top_level_node_ids = [int(file_id), int(module_id), int(fn_id)]
	g.cache_const_source_modules['sample'] = true
	g.precompute_fixed_array_map_key_types()
	g.gen_pre_body_support_declarations()
	source := g.sb.str()
	prototype := source.index('bool fast_string_eq(') or { panic(source) }
	definition := source.index('static u64 Array_fixed_string_2_map_key_hash(void* pkey) {') or {
		panic(source)
	}
	assert prototype < definition, source
	assert source.contains('fast_string_eq((*left)[i], (*right)[i])'), source
}

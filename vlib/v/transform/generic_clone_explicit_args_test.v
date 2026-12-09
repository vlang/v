module transform

import v.flat
import v.types

fn clone_type_args_test_decl(mut a flat.FlatAst, name string, module_name string, generic_params []string, parameter_types []string) GenericFnDecl {
	mut children := []flat.NodeId{}
	for i, typ in parameter_types {
		children << a.add_node(flat.Node{
			kind:  .param
			value: 'value_${i}'
			typ:   flat.source_type_id(typ)
		})
	}
	start := a.children.len
	a.children << children
	mut node := flat.Node{
		kind:           .fn_decl
		value:          name
		typ:            flat.source_type_id(generic_params.last())
		children_start: start
		children_count: flat.child_count(children.len)
	}
	node.set_generic_params(generic_params)
	return GenericFnDecl{
		id:     a.add_node(node)
		node:   node
		module: module_name
		key:    name
	}
}

fn clone_type_args_test_call(mut a flat.FlatAst, name string, explicit []string, argument_types []string) flat.Node {
	mut children := [a.add_val(.ident, name)]
	for i, typ in argument_types {
		children << a.add_node(flat.Node{
			kind:  .ident
			value: 'argument_${i}'
			typ:   flat.source_type_id(typ)
		})
	}
	start := a.children.len
	a.children << children
	mut node := flat.Node{
		kind:           .call
		children_start: start
		children_count: flat.child_count(children.len)
	}
	node.set_call_type_args(explicit.map(flat.source_type_id(it)))
	return node
}

fn test_cloned_explicit_args_override_argument_and_return_inference() {
	mut a := flat.FlatAst.new()
	decl := clone_type_args_test_decl(mut a, 'identity', 'main', ['T'], ['T'])
	call := clone_type_args_test_call(mut a, 'identity', ['i64'], ['int'])
	implicit := clone_type_args_test_call(mut a, 'identity', []string{}, ['int'])
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	// The explicit argument remains authoritative even if both the value's type
	// and the surrounding return type would infer a different specialization.
	assert t.generic_clone_call_type_args(call, decl, []u32{}, flat.source_type_f64) == [
		flat.source_type_i64,
	]
	assert t.generic_clone_call_type_args(implicit, decl, []u32{}, u32(0)) == [
		flat.source_type_int,
	]
}

fn test_cloned_explicit_args_substitute_enclosing_type_parameters() {
	mut a := flat.FlatAst.new()
	decl := clone_type_args_test_decl(mut a, 'identity', 'main', ['T'], ['T'])
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.active_generic_params = ['U']
	for explicit, expected in {
		'U':   'i64'
		'[]U': '[]i64'
	} {
		call := clone_type_args_test_call(mut a, 'identity', [explicit], [expected])
		assert t.generic_clone_call_type_args(call, decl, [flat.source_type_i64], u32(0)) == [
			flat.source_type_id(expected),
		]
	}
}

fn test_cloned_explicit_args_preserve_caller_alias_and_module_provenance() {
	mut a := flat.FlatAst.new()
	decl := clone_type_args_test_decl(mut a, 'identity', 'dep', ['T'], ['T'])
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('Distance'), flat.source_type_i64)
	tc.type_alias_modules[flat.source_type_id('Distance')] = 'main'
	tc.type_aliases.set_id(flat.source_type_id('dep.Distance'), flat.source_type_string)
	tc.type_alias_modules[flat.source_type_id('dep.Distance')] = 'dep'
	tc.type_aliases.set_id(flat.source_type_id('other.Distance'), flat.source_type_int)
	tc.type_alias_modules[flat.source_type_id('other.Distance')] = 'other'
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'dep'
	t.active_generic_params = ['U']
	t.structs[flat.source_type_id('Item')] = StructInfo{
		name:   flat.source_type_id('Item')
		module: 'main'
	}
	t.structs[flat.source_type_id('dep.Item')] = StructInfo{
		name:   flat.source_type_id('Item')
		module: 'dep'
	}
	for outer in ['Item', '[]Item', 'Distance', 'other.Distance'] {
		call := clone_type_args_test_call(mut a, 'identity', ['U'], [outer])
		outer_id := flat.source_type_id(outer)
		assert t.generic_clone_call_type_args(call, decl, [outer_id], u32(0)) == [outer_id], outer
	}
	qualified := clone_type_args_test_call(mut a, 'identity', ['other.Distance'], ['int'])
	assert t.generic_clone_call_type_args(qualified, decl, []u32{}, u32(0)) == [
		flat.source_type_id('other.Distance'),
	]
}

fn test_cloned_explicit_args_reject_unresolved_bindings() {
	mut a := flat.FlatAst.new()
	decl := clone_type_args_test_decl(mut a, 'identity', 'main', ['T'], ['T'])
	call := clone_type_args_test_call(mut a, 'identity', ['U'], ['i64'])
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.active_generic_params = ['U']
	assert t.generic_clone_call_type_args(call, decl, []u32{}, flat.source_type_i64).len == 0
}

fn test_cloned_partial_explicit_args_keep_argument_inference() {
	mut a := flat.FlatAst.new()
	decl := clone_type_args_test_decl(mut a, 'choose', 'main', ['T', 'U'], ['T', 'U'])
	call := clone_type_args_test_call(mut a, 'choose', ['i64'], ['int', 'string'])
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	assert t.generic_clone_call_type_args(call, decl, []u32{}, u32(0)) == [
		flat.source_type_i64,
		flat.source_type_string,
	]
}

fn test_cloned_method_explicit_args_keep_receiver_inference() {
	mut a := flat.FlatAst.new()
	decl := clone_type_args_test_decl(mut a, 'Box[T].choose', 'main', ['T', 'U'], [
		'Box[T]',
		'U',
	])
	call := clone_type_args_test_call(mut a, 'Box.choose', ['string'], ['Box[i64]', 'string'])
	mut tc := types.TypeChecker.new(&a)
	tc.struct_generic_params[flat.source_type_id('Box')] = types.generic_param_ids(['T'])
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	assert t.generic_decl_is_receiver_method(decl.node)
	assert t.generic_clone_call_type_args(call, decl, []u32{}, u32(0)) == [
		flat.source_type_i64,
		flat.source_type_string,
	]
}

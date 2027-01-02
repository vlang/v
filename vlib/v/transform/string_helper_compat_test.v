module transform

import v.flat
import v.types

fn test_normalized_literal_compare_requires_builtin_helper() {
	for method, helper in {
		'trim_space':     'string.trim_space_eq'
		'to_lower_ascii': 'string.to_lower_ascii_eq'
	} {
		for available in [false, true] {
			mut a := flat.FlatAst.new()
			mut tc := types.TypeChecker.new(&a)
			tc.begin_sparse_transform_node_caches(0)
			mut t := new_transformer(mut a, &tc, map[string]bool{})
			name := 'string.${method}'
			t.fn_ret_types.set_id(name, flat.source_type_string)
			if available {
				t.fn_ret_types.set_id(helper, flat.source_type_bool)
			}
			t.set_var_type('text', flat.source_type_string)
			receiver := t.make_ident('text')
			selector := t.make_selector(receiver, method, flat.source_type_string)
			call := t.make_call_expr_typed(selector, [], flat.source_type_string)
			tc.sparse_resolved_calls[int(call)] = flat.source_type_id(name)
			lit := t.make_string_literal('x')
			expr := t.make_infix(.eq, call, lit)
			assert t.resolve_receiver_method_name(receiver, method) == name
			assert t.call_resolved_to_method(call, name)
			before := a.nodes.len
			lowered := t.lower_normalized_string_literal_compare(a.nodes[int(expr)])
			if available {
				assert lowered != none
			} else {
				assert lowered == none
				assert a.nodes.len == before
			}
		}
	}
}

fn test_split_for_in_requires_builtin_helper() {
	// split_next calls string_index_byte, which the WASM backend does not have.
	for known in [[]string{}, ['string.split_next'], ['string.split_next', 'string_index_byte']] {
		available := known.len == 2
		mut a := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&a)
		tc.begin_sparse_transform_node_caches(0)
		mut t := new_transformer(mut a, &tc, map[string]bool{})
		t.fn_ret_types.set_id('string.split', flat.source_type_id('[]string'))
		if known.len > 0 {
			t.fn_ret_types.set_id('string.split_next', flat.source_type_string)
		}
		if available {
			t.fn_ret_types.set_id('string_index_byte', flat.source_type_int)
		}
		t.set_var_type('text', flat.source_type_string)
		receiver := t.make_ident('text')
		selector := t.make_selector(receiver, 'split', flat.source_type_id('[]string'))
		delim := t.make_string_literal(',')
		call := t.make_call_expr_typed(selector, [delim], flat.source_type_id('[]string'))
		tc.sparse_resolved_calls[int(call)] = flat.source_type_id('string.split')
		binding := t.make_ident('part')
		start := a.children.len
		a.children << [binding, flat.empty_node, call]
		loop := a.add_node(flat.Node{
			kind:           .for_in_stmt
			value:          '3'
			children_start: start
			children_count: 3
		})
		assert t.resolve_receiver_method_name(receiver, 'split') == 'string.split'
		assert t.call_resolved_to_method(call, 'string.split')
		before := a.nodes.len
		lowered := t.lower_split_for_in(a.nodes[int(loop)], binding, flat.empty_node, call)
		if available {
			assert lowered != none
		} else {
			assert lowered == none
			assert a.nodes.len == before
		}
	}
}

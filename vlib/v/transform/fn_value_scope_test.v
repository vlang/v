module transform

import v.flat
import v.types

fn test_monomorphization_callback_inference_uses_checked_binding() {
	mut a := flat.FlatAst.new()
	argument := a.add_node(flat.Node{ kind: .ident, value: 'initial', typ: flat.source_type_id('fn (int) int') })
	mut tc := types.TypeChecker.new(&a)
	tc.register_synth_type(argument, types.Type(types.FnType{
		params:      [types.FnParam{ typ: tc.intern_type_reference(types.Type(types.int_)) }]
		return_type: tc.intern_type_reference(types.Type(types.int_))
	}))
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('initial', flat.source_type_id('fn (string) string'))
	t.in_monomorphize_scan = true
	callback_type := flat.source_type_name(t.fn_value_type_name(argument) or { u32(0) })
	assert callback_type.replace(' ', '') == 'fn(int)int'
}

fn test_specialization_callback_inference_uses_live_parameter_binding() {
	mut a := flat.FlatAst.new()
	argument := a.add_node(flat.Node{ kind: .ident, value: 'initial', typ: flat.source_type_id('T') })
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.in_monomorphize_scan = true
	t.cloning_generic_fn_depth = 1
	t.set_var_type('initial', flat.source_type_id('fn (string) string'))
	assert flat.source_type_name(t.fn_value_type_name(argument) or { u32(0) }) == 'fn (string) string'
	t.set_var_type('initial', flat.source_type_int)
	tc.fn_param_types['initial'] = [types.Type(types.int_)]
	tc.fn_ret_types['initial'] = types.int_
	assert t.fn_value_type_name(argument) == none
}

fn test_raw_generic_callback_specialization_ignores_previous_function_locals() {
	mut a := flat.FlatAst.new()
	argument := a.add_node(flat.Node{ kind: .ident, value: 'initial', typ: flat.source_type_id('fn (int) int') })
	parameter := a.add_node(flat.Node{ kind: .param, value: 'value', typ: flat.source_type_id('T') })
	declaration_start := a.children.len
	a.children << parameter
	mut function := flat.Node{
		kind:           .fn_decl
		value:          'duplicate'
		typ:            flat.source_type_id('T')
		children_start: declaration_start
		children_count: 1
	}
	function.set_generic_params(['T'])
	declaration := GenericFnDecl{ node: function, module: 'main', key: 'duplicate' }
	callee := a.add_val(.ident, 'duplicate')
	call_start := a.children.len
	a.children << callee
	a.children << argument
	call := flat.Node{ kind: .call, children_start: call_start, children_count: 2 }
	mut tc := types.TypeChecker.new(&a)
	tc.register_synth_type(argument, tc.parse_type(flat.source_type_id('fn (int) int')))
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('initial', flat.source_type_id('fn (string) string'))
	t.in_monomorphize_scan = true
	arguments := flat.TypeTextList{
		ids: t.infer_generic_call_args_from_raw_node_types(declaration, call) or {
			assert false, 'checked callback type must infer T'
			return
		}
	}.names()
	assert arguments.len == 1
	assert arguments[0].replace(' ', '') == 'fn(int)int'
}

fn test_type_text_of_a_literal_has_the_parameters_after_the_captures() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	first := a.add_node(flat.Node{ kind: .ident, value: 'first' })
	second := a.add_node(flat.Node{ kind: .ident, value: 'second', is_mut: true })
	param := a.add_node(flat.Node{ kind: .param, value: 'x', typ: flat.source_type_int })
	body := a.add_node(flat.Node{ kind: .return_stmt })
	literal := t.add_with_children([first, second, param, body], flat.Node{
		kind: .fn_literal
		typ:  flat.source_type_string
	})
	// The scan that stops after the parameters is only on when V builds itself.
	for prefix_scan in [false, true] {
		t.prefix_param_scan = prefix_scan
		assert flat.source_type_name(t.fn_literal_type_text(a.nodes[literal])) == 'fn (int) string'
	}
}

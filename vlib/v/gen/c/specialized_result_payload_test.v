module c

import v.flat
import v.types

fn test_return_expr_preserves_checked_selector_with_matching_storage() {
	mut ast := flat.FlatAst.new()
	entry := ast.add_val(.ident, 'entry')
	ast.children << entry
	selector := ast.add_node(flat.Node{
		kind:           .selector
		value:          'value'
		children_start: 0
		children_count: 1
	})
	ast.children << selector
	return_stmt := flat.Node{
		kind:           .return_stmt
		children_start: 1
		children_count: 1
	}
	mut checker := types.TypeChecker.new(&ast)
	checker.cur_module = 'main'
	payload_id := flat.source_type_id('Payload')
	stale_entry_id := flat.source_type_id('TextEntry')
	actual_entry_id := flat.source_type_id('PayloadEntry')
	checker.structs[payload_id] = []types.StructField{}
	payload := checker.parse_type(payload_id)
	checker.structs[stale_entry_id] = [types.StructField{
		name: 'value'
		typ:  types.Type(types.String{})
	}]
	checker.structs[actual_entry_id] = [types.StructField{
		name: 'value'
		typ:  *payload
	}]
	// The checked base retained the other instantiation. The emitted local
	// and the checked selector both still describe the actual payload.
	checker.register_synth_type(entry, checker.parse_type(stale_entry_id))
	checker.register_synth_type(selector, payload)
	mut scope := types.new_scope(checker.file_scope)
	scope.insert_id(flat.source_type_id('entry'), 'entry', *checker.parse_type(actual_entry_id))
	checker.cur_scope = scope
	mut generator := FlatGen.new()
	generator.a = &ast
	generator.tc = &checker
	generator.set_cur_fn_ret(checker.parse_resolution_type(flat.source_type_id('!Payload')))
	assert generator.usable_expr_type(selector) is types.String
	assert generator.selector_declared_type(selector)?.name() == 'Payload'
	expression := generator.return_expr_string(return_stmt, selector, ast.node(selector), 'test_result')
	assert expression.contains('.ok = true'), expression
	assert expression.contains('entry.value'), expression
}

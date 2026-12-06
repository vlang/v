module transform

import v.flat
import v.types

fn test_plain_array_repeat_cleans_up_through_array_free() {
	mut a := flat.FlatAst.new()
	tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, tc, map[string]bool{})
	array_type := flat.source_type_id('[]u8')
	source := t.make_array_literal_typed([t.make_int_literal(9)], array_type)
	count := t.make_int_literal(2)
	_ = t.make_plain_array_repeat_value(source, count, array_type)

	cleanup := a.nodes[int(t.pending_stmts.last())]
	assert cleanup.kind == .expr_stmt
	call := a.child_node(&cleanup, 0)
	assert call.kind == .call
	assert a.child_node(call, 0).value == 'array__free'
	receiver := a.child_node(call, 1)
	assert receiver.kind == .prefix
	assert receiver.op == .amp
}

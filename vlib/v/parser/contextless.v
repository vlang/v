module parser

import v.flat
import v.token

// contextless_prologue is the entry boundary of an `@[contextless]` function:
// it replaces the caller's context with the default one and restores it when
// the function exits, so ambient `with` overrides are not observable.
fn (mut p Parser) contextless_prologue(offset int) []flat.NodeId {
	pos := token.new_pos(p.cur_file_id, offset)
	saved_name := '__v_contextless_saved_${offset}'
	snapshot := p.with_call(p.with_ident('__v_context_snapshot', pos), [], pos)
	saved_decl := p.with_decl(saved_name, snapshot, pos)
	reset_stmt := p.with_expr_stmt(p.with_call(p.with_ident('__v_context_reset', pos), [], pos),
		pos)
	restore_call := p.with_call(p.with_ident('__v_context_restore', pos), [
		p.with_ident(saved_name, pos),
	], pos)
	restore_stmt := p.with_expr_stmt(restore_call, pos)
	restore_block := p.add_node(flat.Node{
		kind:           .block
		children_start: p.add_child(restore_stmt)
		children_count: 1
		pos:            pos
	})
	restore := p.add_node(flat.Node{
		kind:           .defer_stmt
		children_start: p.add_child(restore_block)
		children_count: 1
		pos:            pos
	})
	return [saved_decl, reset_stmt, restore]
}

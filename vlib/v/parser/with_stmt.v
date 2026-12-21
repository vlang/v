module parser

import v.flat
import v.token

// with_stmt parses `with expr { ... }`.
//
// For compilation it is lowered here to ordinary statements:
//
//	{
//		__v_with_value_N := expr
//		__v_with_old_N := __v_context_snapshot()
//		__v_with_guard_N := __v_with_value_N.enter_context()
//		defer {
//			__v_with_guard_N.leave_context()
//			__v_context_restore(__v_with_old_N)
//		}
//		body
//	}
//
// so every later pass sees the ordinary function ABI. The formatter keeps the
// source form as a `.with_stmt` node.
fn (mut p Parser) with_stmt() flat.NodeId {
	with_start := p.span_start()
	offset := p.tok_pos
	p.next() // skip `with`
	value_expr := p.expr(.lowest)
	body := p.block_stmt()
	if p.prefs.is_fmt {
		start := p.add_children2(value_expr, body)
		return p.add_node(flat.Node{
			kind:           .with_stmt
			children_start: start
			children_count: 2
			pos:            p.span_to(with_start)
		})
	}
	prologue := p.with_context_prologue(offset, value_expr)
	mut block_ids := []flat.NodeId{cap: prologue.len + 16}
	block_ids << prologue
	block_ids << p.a.children_of(p.a.node(body))
	start := p.add_children(block_ids)
	mut block := p.a.nodes[int(body)]
	block.children_start = start
	block.children_count = flat.child_count(block_ids.len)
	p.a.nodes[int(body)] = block
	return body
}

fn (mut p Parser) with_ident(name string, pos token.Pos) flat.NodeId {
	return p.add_node(flat.Node{
		kind:  .ident
		value: name
		pos:   pos
	})
}

fn (mut p Parser) with_selector(receiver flat.NodeId, field string, pos token.Pos) flat.NodeId {
	return p.add_node(flat.Node{
		kind:           .selector
		value:          field
		children_start: p.add_child(receiver)
		children_count: 1
		pos:            pos
	})
}

fn (mut p Parser) with_call(callee flat.NodeId, args []flat.NodeId, pos token.Pos) flat.NodeId {
	mut children := []flat.NodeId{cap: args.len + 1}
	children << callee
	children << args
	return p.add_node(flat.Node{
		kind:           .call
		children_start: p.add_children(children)
		children_count: flat.child_count(children.len)
		pos:            pos
	})
}

fn (mut p Parser) with_expr_stmt(expr flat.NodeId, pos token.Pos) flat.NodeId {
	return p.add_node(flat.Node{
		kind:           .expr_stmt
		children_start: p.add_child(expr)
		children_count: 1
		pos:            pos
	})
}

fn (mut p Parser) with_decl(name string, rhs flat.NodeId, pos token.Pos) flat.NodeId {
	lhs := p.with_ident(name, pos)
	return p.add_node(flat.Node{
		kind:           .decl_assign
		children_start: p.add_children2(lhs, rhs)
		children_count: 2
		pos:            pos
	})
}

// with_context_prologue builds the context save/enter/leave/restore pair around
// a `with` body. The value is evaluated once, and the guard restores the
// enclosing allocator selection when the block scope ends, including on
// `return`, `break` and `continue`.
fn (mut p Parser) with_context_prologue(offset int, value_expr flat.NodeId) []flat.NodeId {
	pos := token.new_pos(p.cur_file_id, offset)
	value_name := '__v_with_value_${offset}'
	guard_name := '__v_with_guard_${offset}'
	old_name := '__v_with_old_${offset}'
	value_decl := p.with_decl(value_name, value_expr, pos)
	snapshot_call := p.with_call(p.with_ident('__v_context_snapshot', pos), [], pos)
	old_decl := p.with_decl(old_name, snapshot_call, pos)
	enter := p.with_selector(p.with_ident(value_name, pos), 'enter_context', pos)
	guard_decl := p.with_decl(guard_name, p.with_call(enter, [], pos), pos)
	leave := p.with_selector(p.with_ident(guard_name, pos), 'leave_context', pos)
	leave_stmt := p.with_expr_stmt(p.with_call(leave, [], pos), pos)
	restore_call := p.with_call(p.with_ident('__v_context_restore', pos), [
		p.with_ident(old_name, pos),
	], pos)
	restore_stmt := p.with_expr_stmt(restore_call, pos)
	restore_block := p.add_node(flat.Node{
		kind:           .block
		children_start: p.add_children([leave_stmt, restore_stmt])
		children_count: 2
		pos:            pos
	})
	restore := p.add_node(flat.Node{
		kind:           .defer_stmt
		children_start: p.add_child(restore_block)
		children_count: 1
		pos:            pos
	})
	return [value_decl, old_decl, guard_decl, restore]
}

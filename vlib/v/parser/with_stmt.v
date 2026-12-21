module parser

import v.flat
import v.token

// with_stmt parses `with expr { ... }`.
//
// For compilation it is lowered here to ordinary statements:
//
//	{
//		__v_with_value_N := expr
//		__v_with_guard_N := unsafe { __v_with_value_N.enter() }
//		defer {
//			unsafe {
//				__v_with_guard_N.leave()
//			}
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

// with_context_prologue builds the enter/leave pair around a `with` body. The
// value is evaluated once and the guard restores the enclosing selection when
// the block scope ends, including on `return`, `break` and `continue`.
fn (mut p Parser) with_context_prologue(offset int, value_expr flat.NodeId) []flat.NodeId {
	pos := token.new_pos(p.cur_file_id, offset)
	value_name := '__v_with_value_${offset}'
	guard_name := '__v_with_guard_${offset}'
	value_decl_ident := p.add_node(flat.Node{
		kind:  .ident
		value: value_name
		pos:   pos
	})
	value_decl := p.add_node(flat.Node{
		kind:           .decl_assign
		children_start: p.add_children2(value_decl_ident, value_expr)
		children_count: 2
		pos:            pos
	})
	value_use := p.add_node(flat.Node{
		kind:  .ident
		value: value_name
		pos:   pos
	})
	enter := p.add_node(flat.Node{
		kind:           .selector
		value:          'enter'
		children_start: p.add_child(value_use)
		children_count: 1
		pos:            pos
	})
	enter_call := p.add_node(flat.Node{
		kind:           .call
		children_start: p.add_child(enter)
		children_count: 1
		pos:            pos
	})
	enter_stmt := p.add_node(flat.Node{
		kind:           .expr_stmt
		children_start: p.add_child(enter_call)
		children_count: 1
		pos:            pos
	})
	enter_block := p.add_node(flat.Node{
		kind:           .block
		value:          'unsafe'
		children_start: p.add_child(enter_stmt)
		children_count: 1
		pos:            pos
	})
	guard_decl_ident := p.add_node(flat.Node{
		kind:  .ident
		value: guard_name
		pos:   pos
	})
	guard_decl := p.add_node(flat.Node{
		kind:           .decl_assign
		children_start: p.add_children2(guard_decl_ident, enter_block)
		children_count: 2
		pos:            pos
	})
	guard_use := p.add_node(flat.Node{
		kind:  .ident
		value: guard_name
		pos:   pos
	})
	leave := p.add_node(flat.Node{
		kind:           .selector
		value:          'leave'
		children_start: p.add_child(guard_use)
		children_count: 1
		pos:            pos
	})
	leave_call := p.add_node(flat.Node{
		kind:           .call
		children_start: p.add_child(leave)
		children_count: 1
		pos:            pos
	})
	leave_stmt := p.add_node(flat.Node{
		kind:           .expr_stmt
		children_start: p.add_child(leave_call)
		children_count: 1
		pos:            pos
	})
	leave_block := p.add_node(flat.Node{
		kind:           .block
		value:          'unsafe'
		children_start: p.add_child(leave_stmt)
		children_count: 1
		pos:            pos
	})
	restore := p.add_node(flat.Node{
		kind:           .defer_stmt
		children_start: p.add_child(leave_block)
		children_count: 1
		pos:            pos
	})
	return [value_decl, guard_decl, restore]
}

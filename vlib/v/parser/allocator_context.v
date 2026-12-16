module parser

import v.flat
import v.token

// Materialize allocator contexts as ordinary V parameters and statements before
// type collection. Backends, reflection and function values then share one ABI.
fn (mut p Parser) add_allocator_context_parameter(mut params []flat.NodeId, has_receiver bool, offset int) {
	index := if has_receiver { 1 } else { 0 }
	mut allocator_type := 'arena.Allocator'
	mut found_import := p.cur_module == 'arena'
	if found_import {
		allocator_type = 'Allocator'
	} else {
		for i := p.a.nodes.len - 1; i >= 0; i-- {
			node := p.a.nodes[i]
			if node.kind == .file { break }
			if node.kind == .import_decl && node.value == 'arena' {
				alias := if node.typ != 0 { node.typ_text() } else { 'arena' }
				if alias != '_' {
					allocator_type = '${alias}.Allocator'
					found_import = true
				}
				break
			}
		}
	}
	if !found_import {
		p.record_diagnostic_span('@[allocator] requires `import arena` in the declaration file',
			offset, offset + 1)
	}
	for i, id in params {
		param := p.a.node(id)
		// A variadic parameter is supported: the allocator is inserted before it
		// and stays a fixed parameter, so the variadic tail keeps its position.
		if flat.source_type_shape(param.typ).has(.option_type) {
			p.record_diagnostic_span('@[allocator] requires non-optional parameters; pass optional data in a struct or unpack it at the call site',
				param.pos.offset, param.pos.end)
		}
		if param.value != 'allocator' {
			continue
		}
		// Cached headers contain the already materialized public signature.
		if p.cur_file.ends_with('.vh') && i == index
			&& param.typ == flat.source_type_id(allocator_type) && !param.is_mut {
			return
		}
		p.record_diagnostic_span('@[allocator] supplies the `allocator` parameter; remove the explicit parameter',
			param.pos.offset, param.pos.end)
		return
	}
	param := p.add_node(flat.Node{
		kind:  .param
		value: 'allocator'
		typ:   flat.source_type_id(allocator_type)
		pos:   token.new_pos(p.cur_file_id, offset)
	})
	params.insert(index, param)
}

fn (mut p Parser) allocator_context_prologue(offset int) []flat.NodeId {
	pos := token.new_pos(p.cur_file_id, offset)
	selection_name := '__v3_allocator_selection_${offset}'
	allocator := p.add_node(flat.Node{ kind: .ident, value: 'allocator', pos: pos })
	enter := p.add_node(flat.Node{
		kind:           .selector
		value:          'enter'
		children_start: p.add_child(allocator)
		children_count: 1
		pos:            pos
	})
	call := p.add_node(flat.Node{
		kind:           .call
		children_start: p.add_child(enter)
		children_count: 1
		pos:            pos
	})
	enter_stmt := p.add_node(flat.Node{
		kind:           .expr_stmt
		children_start: p.add_child(call)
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
	selection := p.add_node(flat.Node{ kind: .ident, value: selection_name, pos: pos })
	declaration := p.add_node(flat.Node{
		kind:           .decl_assign
		children_start: p.add_children2(selection, enter_block)
		children_count: 2
		pos:            pos
	})
	selection_use := p.add_node(flat.Node{ kind: .ident, value: selection_name, pos: pos })
	leave := p.add_node(flat.Node{
		kind:           .selector
		value:          'leave'
		children_start: p.add_child(selection_use)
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
	return [declaration, restore]
}

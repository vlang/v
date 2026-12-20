module parser

import os
import v.flat
import v.token

// These bits belong to trailing file nodes only. Workers transfer them with the AST.
const association_feature = u8(1)
const invariant_feature = u8(2)
const range_feature = u8(4)
const frame_feature = u8(8)

// lower_modules resolves declarations after all files in a parse batch are available.
// The verifier supplies a batch of in-memory snapshots instead of compiler input paths.
pub fn (mut p Parser) lower_modules(first_file int) {
	if p.a.file_index_incomplete || (p.prefs.is_fmt && !p.prefs.preserve_fn_contracts) { return }
	mut features := map[string]u8{}
	for index in first_file .. p.a.file_node_ids.len {
		raw := p.a.file_node_ids[index]
		file := p.a.nodes[raw]
		if file.children_count == 0 || file.flags == 0 { continue }
		dir := os.dir(file.value)
		features[dir] |= file.flags
	}
	if features.len == 0 { return }
	mut groups := map[string][]int{}
	mut starts := map[int]int{}
	mut start := 0
	for index in first_file .. p.a.file_node_ids.len {
		raw := p.a.file_node_ids[index]
		file := p.a.nodes[raw]
		if file.children_count == 0 {
			start = int(raw)
			continue
		}
		if file.flags & frame_feature != 0 { starts[int(raw)] = start }
		dir := os.dir(file.value)
		if dir in features { groups[dir] << int(raw) }
	}
	for dir, group in groups {
		flags := features[dir]
		mut declarations := []flat.NodeId{}
		mut predicates := map[string]flat.NodeId{}
		for raw in group {
			file := p.a.nodes[raw]
			declarations << p.a.children_of(file)
			if p.prefs.is_fmt || file.flags & invariant_feature == 0 { continue }
			for id in p.a.children_of(file) {
				decl := p.a.node(id)
				if decl.kind != .struct_decl || decl.children_count == 0 { continue }
				clause := p.a.child_node(decl, decl.children_count - 1)
				if clause.kind != .fn_contract { continue }
				predicates[decl.value] = p.a.child(clause, 0)
				p.a.nodes[id].children_count--
			}
		}
		if flags & frame_feature != 0 {
			mut globals := map[string]bool{}
			for id in declarations {
				decl := p.a.node(id)
				if decl.kind != .global_decl { continue }
				for field in p.a.children_of(decl) { globals[p.a.node(field).value] = true }
			}
			for raw in group {
				first := starts[raw] or { continue }
				for i in first .. raw {
					clause := p.a.nodes[i]
					if clause.kind == .fn_contract && clause.value == 'modifies' && clause.is_mut {
						root := p.frame_path(p.a.child_node(clause, 0)).all_before('.')
						if !globals[root] {
							p.module_error('unknown global `${root}` in modifies clause', clause.pos)
						}
					}
				}
			}
		}
		if flags & association_feature != 0 { p.lower_associations(declarations, group) }
		if predicates.len > 0 {
			for id in declarations { p.check_constructors(id, predicates) }
		}
		if flags & range_feature != 0 { p.lower_ranges(declarations) }
	}
}

fn (mut p Parser) module_error(message string, pos token.Pos) {
	location := p.a.source_position(pos) or {
		p.record_diagnostic(message, pos.offset)
		return
	}
	p.append_diagnostic(Diagnostic{ file: location.filename, pos: pos, line: location.line, column: location.column, message: message })
}

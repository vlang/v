module parser

import os
import v.flat
import v.token

// These bits belong to trailing file nodes only. Workers transfer them with the AST.
const association_feature = u8(1)
const invariant_feature = u8(2)
const range_feature = u8(4)
const frame_feature = u8(8)
const qualified_feature = u8(16)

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
				condition := p.a.child(clause, 0)
				predicates[decl.value] = condition
				if decl.op == .arrow { p.public_predicates[id] = condition }
				if clause.typ_text() == 'dynamic_predicate' {
					p.dynamic_predicates[condition] = true
				}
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

// lower_imported_features resolves qualified names after import discovery.
// Use the resolver's directory identities and the importing file's own aliases.
pub fn (mut p Parser) lower_imported_features() {
	if p.a.file_index_incomplete || p.a.resolved_module_dirs.len == 0 { return }
	mut by_dir := map[string][]int{}
	mut constrained := map[string]bool{}
	for raw in p.a.file_node_ids {
		file := p.a.nodes[raw]
		if file.children_count == 0 { continue }
		dir := os.dir(p.a.real_source_path(file.value))
		by_dir[dir] << int(raw)
		if file.flags & (range_feature | invariant_feature) != 0 { constrained[dir] = true }
	}
	for raw in p.a.file_node_ids {
		file := p.a.nodes[raw]
		named := file.flags & qualified_feature != 0
		if file.children_count == 0 || (!named && constrained.len == 0) { continue }
		mut scope := AssociationScope{}
		mut ranges := RangeFile{}
		mut predicates := map[string]flat.NodeId{}
		for child in p.a.children_of(file) {
			imp := p.a.node(child)
			if imp.kind != .import_decl { continue }
			dir := p.a.resolved_module_dirs[imp.value] or { continue }
			if !named && !constrained[dir] { continue }
			alias := if imp.typ_text() == '' {
				imp.value.all_after_last('.')
			} else {
				imp.typ_text()
			}
			mut selective := map[string]bool{}
			for selected_id in p.a.children_of(imp) {
				selected := p.a.node(selected_id)
				if selected.kind == .ident && selected.value.len > 0 {
					selective[selected.value] = true
				}
			}
			for index in by_dir[dir] {
				for id in p.a.children_of(p.a.node(flat.NodeId(index))) {
					decl := p.a.node(id)
					if decl.op != .arrow { continue }
					key := alias + '.' + decl.value
					unqualified := decl.value in selective
					if decl.kind == .fn_decl && !decl.is_static_type_method() {
						if named { scope.functions[key] = *decl }
						if constrained[dir] && !decl.value.contains('.') {
							ranges.functions[key] = *decl
							if unqualified {
								ranges.functions[decl.value] = *decl
							}
						}
					} else if decl.kind == .enum_decl && named {
						scope.enums[key] = *decl
					} else if decl.kind == .type_decl && decl.integer_range() != '' {
						ranges.bounds[key] = decl.integer_range()
						is_distinct := decl.flags & flat.node_flag_distinct != 0
						if is_distinct {
							ranges.distinct[key] = true
						}
						if unqualified {
							ranges.bounds[decl.value] = decl.integer_range()
							if is_distinct {
								ranges.distinct[decl.value] = true
							}
						}
					} else if decl.kind == .struct_decl {
						if named { scope.records[key] = *decl }
						if !constrained[dir] { continue }
						p.collect_range_fields(*decl, alias + '.', mut ranges)
						if unqualified {
							p.collect_range_fields(*decl, '', mut ranges)
						}
						if id in p.public_predicates { predicates[key] = p.public_predicates[id] }
					}
				}
			}
		}
		if scope.functions.len == 0 && scope.enums.len == 0 && ranges.bounds.len == 0 && predicates.len == 0 {
			continue
		}
		if ranges.bounds.len != 0 {
			// A local record can use an imported range under this file's alias.
			for id in p.a.children_of(file) {
				decl := p.a.node(id)
				if decl.kind == .struct_decl { p.collect_range_fields(*decl, '', mut ranges) }
			}
		}
		for i in 0 .. file.children_count {
			id := p.a.child(file, i)
			if scope.functions.len != 0 || scope.enums.len != 0 {
				mut arrays := map[string]string{}
				p.associate_expr(id, scope, mut arrays)
			}
			if predicates.len != 0 { p.check_constructors(id, predicates) }
			if ranges.bounds.len != 0 {
				mut locals := map[string]string{}
				p.range_expr(id, ranges, mut locals, p.a.node(id).typ_text())
			}
		}
	}
}

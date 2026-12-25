module verify

import v.flat

// SourceEdit describes a replacement in the input snapshot. Offsets are bytes
// and end is exclusive. Only the CLI can mark a whole edited snapshot verified.
pub struct SourceEdit {
pub:
	file          string
	function_name string
	kind          string
	start         int
	end           int
	original      string
	replacement   string
}

// apply_edits applies non-overlapping edits against unchanged source bytes.
pub fn apply_edits(input SourceFile, edits []SourceEdit) !string {
	mut ordered := edits.clone()
	ordered.sort(a.start < b.start)
	mut parts := []string{}
	mut offset := 0
	mut previous := -1
	for edit in ordered {
		if edit.file != input.file || edit.start < offset || edit.start == previous
			|| edit.end < edit.start || edit.end > input.source.len
			|| input.source[edit.start..edit.end] != edit.original {
			return error('invalid, overlapping or stale source edits')
		}
		parts << input.source[offset..edit.start]
		parts << edit.replacement
		offset = edit.end
		previous = edit.start
	}
	parts << input.source[offset..]
	return parts.join('')
}

// Remove only the label, preserving the exact assertion and its terminator.
fn (g &Generator) hole_edit(step &flat.Node) SourceEdit {
	condition := g.a.child_node(step, 0)
	message := g.a.child_node(step, 1)
	start := int(condition.pos.end)
	end := int(message.pos.end)
	file, source := g.node_source(step)
	if start < 0 || end <= start || end > source.len { return SourceEdit{} }
	original := source[start..end]
	label := original.trim_space()
	if !label.starts_with(',') { return SourceEdit{} }
	literal := label[1..].trim_space()
	if literal !in ["'${message.value}'", '"${message.value}"'] { return SourceEdit{} }
	return SourceEdit{ file: file, function_name: g.function_name, kind: 'hole', start: start, end: end, original: original }
}

// Only repair a single unit step toward a fixed bound. More general guards
// still get advisory hints, without an edit that might hide a diverging loop.
fn (g &Generator) loop_edit(node &flat.Node, guard &flat.Node, body []flat.NodeId, candidate string) SourceEdit {
	if node.value != '' || body.len != 1 { return SourceEdit{} }
	step := g.a.node(body[0])
	if step.kind != .expr_stmt || step.children_count != 1 { return SourceEdit{} }
	update := g.a.child_node(step, 0)
	if update.kind != .postfix || update.children_count != 1
		|| (guard.op == .lt && update.op != .inc) || (guard.op == .gt && update.op != .dec) {
		return SourceEdit{}
	}
	variable := g.a.child_node(update, 0)
	if variable.kind != .ident || variable.value != g.a.child_node(guard, 0).value {
		return SourceEdit{}
	}
	file, source := g.node_source(node)
	mut brace := int(guard.pos.end)
	if brace < 0 { return SourceEdit{} }
	for brace < source.len && source[brace].is_space() { brace++ }
	if brace >= source.len || source[brace] != `{` { return SourceEdit{} }
	indent := source[..brace].all_after_last('\n')
	padding := indent[..indent.len - indent.trim_left(' \t').len] + '\t'
	text := if guard.op == .gt && g.a.child_node(guard, 1).value == '0' {
		candidate.replace("'invariant'", "'decreases'")
	} else {
		candidate
	}
	tail := if source[brace + 1..].trim_left(' \t').starts_with('\n') { '' } else { '\n' + padding }
	return SourceEdit{
		file:          file
		function_name: g.function_name
		kind:          'loop'
		start:         brace + 1
		end:           brace + 1
		replacement:   '\n${padding}${text}${tail}'
	}
}

// Infer a contract only for expressions over unchanged scalar parameters.
// Leading assertions become explicit caller requirements. Suggestions that
// restrict the input domain are always reviewed separately from proof repairs.
fn (g &Generator) infer_contract(f Function) !SourceEdit {
	if f.requires.len + f.ensures.len > 0 || f.body.len == 0 || f.calls.len > 0
		|| f.measure != '' || !f.result_type.is_scalar() || f.return_mode != ''
		|| f.return_bindings.len > 0 || f.generic_names.len > 0 || f.template_name != ''
		|| f.parameters.any(it.is_mut || !it.typ.is_scalar() || it.name in ['_', 'result']) {
		return error('inference requires a scalar function without contracts or calls')
	}
	for p in f.parameters {
		decl := g.a.node(p.node)
		if decl.op != .none || decl.typ_text() != p.typ.name() {
			return error('inference requires built-in scalar parameters')
		}
	}
	mut guards := []string{}
	for id in f.body[..f.body.len - 1] {
		step := g.a.node(id)
		if step.kind != .assert_stmt || step.children_count != 1 {
			return error('inference accepts leading assertions and one return expression')
		}
		g.reference_expression(g.a.child(step, 0), f.parameters)!
		guards << g.source_text(g.a.child_node(step, 0))
	}
	ret := g.a.node(f.body.last())
	if ret.kind != .return_stmt || ret.children_count != 1 {
		return error('inference requires one return expression')
	}
	g.reference_expression(g.a.child(ret, 0), f.parameters)!
	expr := g.a.child_node(ret, 0)
	if expr.kind == .infix && expr.children_count == 2 {
		left := g.a.child_node(expr, 0)
		right := g.a.child_node(expr, 1)
		maximum := g.maximum(f.result_type)
		if expr.op in [.div, .mod] && right.kind == .ident {
			guard := '${right.value} != 0'
			if guard !in guards { guards << guard }
			if left.kind == .ident && !f.result_type.is_unsigned() {
				guards << '${right.value} != -1 || ${left.value} >= -${maximum}'
			}
		}
		if expr.op == .plus && left.kind == .ident && right.kind == .ident && f.result_type == .integer {
			guards << '${right.value} <= 0 || ${left.value} <= ${maximum} - ${right.value}'
			guards << '${right.value} >= 0 || ${left.value} >= (-${maximum} - ${right.value}) - 1'
		}
		if expr.op in [.plus, .minus] && left.kind == .ident && right.kind == .int_literal
			&& right.value == '1' {
			bound := if expr.op == .plus {
				'< ${maximum}'
			} else if f.result_type.is_unsigned() {
				'> 0'
			} else {
				'>= -${maximum}'
			}
			guards << '${left.value} ${bound}'
		}
	}
	start := int(g.a.node(f.body[0]).pos.offset)
	if start < 1 || start > g.source.len { return error('missing function body span') }
	header := g.source[..start].trim_right(' \t\r\n')
	if !header.ends_with('{') { return error('could not locate the function body') }
	mut lines := guards.map('\trequires ${it}')
	lines << '\tensures result == (${g.source_text(expr)})'
	pos := header.len - 1
	begin := header[..pos].trim_right(' \t\r\n').len
	return SourceEdit{
		file:          f.file
		function_name: f.name
		kind:          'contract'
		start:         begin
		end:           pos
		original:      g.source[begin..pos]
		replacement:   '\n' + lines.join('\n') + '\n'
	}
}

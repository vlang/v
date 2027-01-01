module fix

import v.flat

// BoolCompareFixer removes redundant comparisons of a boolean condition
// with `true` or `false`, e.g. `if enabled == true` becomes `if enabled`.
struct BoolCompareFixer {}

fn (f BoolCompareFixer) name() string {
	return 'bool_compare'
}

fn (f BoolCompareFixer) edits(a &flat.FlatAst, source string) []Edit {
	mut out := []Edit{}
	for raw_id in a.file_node_ids {
		collect_bool_compare_edits(a, source, flat.NodeId(raw_id), mut out)
	}
	return out
}

fn collect_bool_compare_edits(a &flat.FlatAst, source string, id flat.NodeId, mut out []Edit) {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return
	}
	node := a.node(id)
	if node.kind == .if_expr && node.children_count >= 1 {
		if edit := bool_compare_edit(a, source, a.child(node, 0)) {
			out << edit
		}
	}
	for child in a.children_of(node) {
		collect_bool_compare_edits(a, source, child, mut out)
	}
}

fn bool_compare_edit(a &flat.FlatAst, source string, cond_id flat.NodeId) ?Edit {
	cond := a.node(cond_id)
	if cond.kind != .infix || cond.op != .eq || cond.children_count != 2 {
		return none
	}
	lhs_id, rhs_id := a.child(cond, 0), a.child(cond, 1)
	lhs, rhs := a.node(lhs_id), a.node(rhs_id)
	mut expr_id := flat.empty_node
	mut negate := false
	if rhs.kind == .bool_literal {
		expr_id = lhs_id
		negate = rhs.value == 'false'
	} else if lhs.kind == .bool_literal {
		expr_id = rhs_id
		negate = lhs.value == 'false'
	} else {
		return none
	}
	expr := a.node(expr_id)
	if cond.pos.id != lhs.pos.id || cond.pos.id != rhs.pos.id || cond.pos.id != expr.pos.id {
		return none
	}
	start, end := int(cond.pos.offset), int(cond.pos.end)
	if start < 0 || end > source.len || end <= start {
		return none
	}
	cond_text := source[start..end]
	if cond_text.contains('//') || cond_text.contains('/*') {
		return none
	}
	expr_start, expr_end := int(expr.pos.offset), int(expr.pos.end)
	if expr_start < start || expr_end > end || expr_end <= expr_start {
		return none
	}
	expr_text := source[expr_start..expr_end]
	if !negate {
		return Edit{
			start:       start
			end:         end
			replacement: expr_text
			message:     'remove redundant comparison with `true`'
		}
	}
	replacement := if is_simple_bool_expr(expr.kind) {
		'!${expr_text}'
	} else {
		'!(${expr_text})'
	}
	return Edit{
		start:       start
		end:         end
		replacement: replacement
		message:     'replace comparison with `false` using `!`'
	}
}

fn is_simple_bool_expr(kind flat.NodeKind) bool {
	return kind in [.ident, .selector, .call, .index, .paren, .bool_literal, .is_expr, .in_expr]
}

module parser

import strconv
import v.flat

fn (mut p Parser) range_bound() int {
	start := p.tok_pos
	negative := p.tok == .minus
	if negative { p.next() }
	digits := p.expect(.number)
	text := if negative { '-' + digits } else { digits }
	value := strconv.parse_int(text, 10, 32) or {
		p.record_diagnostic_span('expected a decimal int range bound', start, p.prev_tok_end)
		return 0
	}
	return int(value)
}

struct RangeFile {
mut:
	bounds    map[string]string
	fields    map[string]string
	records   map[string][]flat.NodeId
	functions map[string]flat.Node
}

// Lower explicit conversions and scalar stores before type checking. Verification
// keeps the casts, so it can prove their safety independently of the runtime.
fn (mut p Parser) lower_ranges(ids []flat.NodeId) {
	mut file := RangeFile{}
	for id in ids {
		n := p.a.node(id)
		if n.kind == .struct_decl { p.collect_range_fields(n, '', mut file) }
		if n.integer_range() != '' { file.bounds[n.value] = n.integer_range() }
		// Direct calls use bare identifiers. Instance methods have qualified names.
		if n.kind == .fn_decl && !n.is_static_type_method() && !n.value.contains('.') {
			file.functions[n.value] = n
		}
	}
	for id in ids {
		mut locals := map[string]string{}
		p.range_expr(id, file, mut locals, p.a.node(id).typ_text())
	}
}

fn (mut p Parser) range_expr(id flat.NodeId, file &RangeFile, mut locals map[string]string, result string) string {
	if int(id) < 0 { return '' }
	n := *p.a.node(id)
	if n.kind == .for_in_stmt && n.value == '3' {
		container := p.a.child(n, 2)
		site := *p.a.node(container)
		if site.kind == .selector && site.value == 'range' && site.children_count == 1 {
			base := p.frame_path(p.a.child_node(site, 0))
			if base in file.bounds {
				bounds := file.bounds[base]
				high := bounds.all_after('..').int()
				if high == max_int || n.op == .amp || int(p.a.child(n, 1)) >= 0 {
					p.module_error('range iteration requires one immutable variable and an upper bound below max_int', site.pos)
					return ''
				}
				first := p.range_number(site, bounds.all_before('..'))
				end := p.range_number(site, (high + 1).str())
				p.a.nodes[container] = flat.Node{ kind: .range, children_start: p.add_children2(first, end), children_count: 2, pos: site.pos }
			}
		}
	}
	if !p.prefs.is_fmt && n.kind in [.fn_decl, .fn_literal] {
		p.guard_range_parameters(id, n, file)
	}
	if n.kind == .fn_literal {
		// Only explicit captures (leading identifiers) share outer range bindings.
		mut inner := map[string]string{}
		for i in 0 .. n.children_count {
			capture := p.a.child_node(n, i)
			if capture.kind != .ident { break }
			if name := locals[capture.value] { inner[capture.value] = name }
		}
		for i in 0 .. n.children_count {
			p.range_expr(p.a.child(n, i), file, mut inner, n.typ_text())
		}
		return ''
	}
	if n.kind == .ident { return locals[n.value] }
	if n.kind == .param { locals[n.value] = n.typ_text().trim_left('&') }
	if n.kind == .selector && n.children_count == 1 && n.value in ['min', 'max'] {
		base := p.frame_path(p.a.child_node(n, 0))
		if base in file.bounds {
			bounds := file.bounds[base]
			number := if n.value == 'min' {
				bounds.all_before('..')
			} else {
				bounds.all_after('..')
			}
			p.a.nodes[id] = p.a.node(p.range_number(n, number))
			return ''
		}
	}
	mut types := []string{}
	for i in 0 .. n.children_count {
		child := p.a.child(n, i)
		types << p.range_expr(child, file, mut locals, result)
	}
	if n.kind in [.array_init, .array_literal, .map_init] {
		mut container := if n.kind == .map_init { n.value_text() } else { n.typ_text() }
		if container == '' {
			first := if n.kind == .map_init { 1 } else { 0 }
			if first >= types.len || types[first] !in file.bounds { return '' }
			container = if first == 1 { 'map[]' + types[first] } else { '[]' + types[first] }
		}
		p.check_range_container(n, container, file)
		return container
	}
	if n.kind == .index && types.len == 2 {
		if p.a.child_node(n, 1).kind == .range { return types[0] }
		return range_element(types[0])
	}
	if n.kind == .infix && n.op == .left_shift && types.len == 2 && types[0].starts_with('[]') {
		element := range_element(types[0])
		if element in file.bounds {
			rhs := *p.a.child_node(n, 1)
			if rhs.kind == .array_literal {
				if types[1] != types[0] { p.check_range_container(rhs, types[0], file) }
			} else if rhs.kind == .int_literal || types[1] == element {
				p.checked_operand(n, 1, element, file.bounds[element], true)
			} else {
				p.check_range_input(n, 1, file.bounds[element])
			}
		}
	}
	if n.kind == .match_stmt && types.len > 0 && types[0] in file.bounds {
		p.check_range_patterns(n, file.bounds[types[0]])
	}
	if n.kind == .cast_expr && n.children_count == 1 && n.value_text() in file.bounds {
		name := n.value_text()
		if !p.prefs.is_fmt { p.checked_operand(n, 0, name, file.bounds[name], false) }
		return name
	}
	if n.kind == .field_decl && n.children_count == 1 && n.typ_text() in file.bounds {
		p.checked_operand(n, 0, n.typ_text(), file.bounds[n.typ_text()], true)
	}
	if n.kind in [.struct_init, .assoc] {
		p.check_range_record(n, file)
		return n.value_text()
	}
	if n.kind == .selector && types.len == 1 {
		return file.fields[types[0] + '.' + n.value]
	}
	if n.kind == .decl_assign && n.children_count == 2 {
		locals[p.a.child_node(n, 0).value] = types[1]
	}
	if n.kind == .prefix && types.len == 1 {
		if n.op == .amp && types[0] in file.bounds { return '&' + types[0] }
		if n.op == .mul { return types[0].trim_left('&') }
	}
	if n.kind in [.assign, .selector_assign, .index_assign] {
		// Multiple assignments alternate targets and values.
		for i := 0; i + 1 < types.len; i += 2 {
			if types[i].starts_with('[]') {
				if bounds := file.bounds[range_element(types[i])] {
					p.check_range_input(n, i + 1, bounds)
				}
				continue
			}
			bounds := file.bounds[types[i]] or { continue }
			if n.op !in [.assign, .none] {
				p.module_error('use a simple assignment for a range subtype', n.pos)
			} else {
				p.checked_operand(n, i + 1, types[i], bounds, true)
			}
		}
	}
	if n.kind == .postfix && types.len > 0 && types[0] in file.bounds {
		p.module_error('use a simple assignment for a range subtype', n.pos)
	}
	if n.kind == .return_stmt && n.children_count == 1 && result.starts_with('[]') {
		if bounds := file.bounds[range_element(result)] { p.check_range_input(n, 0, bounds) }
	}
	if n.kind == .return_stmt && n.children_count == 1 && result in file.bounds {
		p.checked_operand(n, 0, result, file.bounds[result], true)
	}
	if n.kind == .call && n.children_count > 0 {
		target := p.frame_path(p.a.child_node(n, 0))
		if target in file.functions {
			decl := file.functions[target]
			prefix := if target.contains('.') { target.all_before_last('.') + '.' } else { '' }
			mut index := 1
			for j in 0 .. decl.children_count {
				param := p.a.child_node(decl, j)
				if param.kind != .param || index >= n.children_count { break }
				name := prefix + param.typ_text()
				if name in file.bounds {
					p.checked_operand(n, index, name, file.bounds[name], true)
				}
				index++
			}
			return prefix + decl.typ_text()
		}
	}
	return ''
}

fn range_element(container string) string {
	if !container.starts_with('[') && !container.starts_with('map[') { return '' }
	return container.all_after(']')
}

fn (mut p Parser) check_range_container(n flat.Node, container string, file &RangeFile) {
	element := range_element(container)
	bounds := file.bounds[element] or { return }
	if n.kind == .map_init {
		for i := 1; i < n.children_count; i += 2 {
			if p.a.child_node(n, i).kind != .empty {
				p.checked_operand(n, i, element, bounds, true)
			}
		}
		return
	}
	if n.kind == .array_literal {
		for i in 0 .. n.children_count {
			p.checked_operand(n, i, element, bounds, true)
		}
		return
	}
	mut needs_init := !container.starts_with('[]')
	for i in 0 .. n.children_count {
		field := *p.a.child_node(n, i)
		if field.kind != .field_init || field.children_count != 1 { continue }
		if field.value == 'init' {
			p.checked_operand(field, 0, element, bounds, true)
			return
		}
		if field.value == 'len' {
			length := p.a.child_node(field, 0)
			needs_init = length.kind != .int_literal || length.value != '0'
		}
	}
	if needs_init && (bounds.all_before('..').int() > 0 || bounds.all_after('..').int() < 0) {
		p.module_error('implicit zero outside ${element} range ${bounds}; provide an init value', n.pos)
	}
}

fn (mut p Parser) range_number(site flat.Node, text string) flat.NodeId {
	literal := p.add_node(flat.Node{ kind: .int_literal, value: text.trim_left('-'), pos: site.pos })
	if !text.starts_with('-') { return literal }
	return p.add_node(flat.Node{ kind: .prefix, op: .minus, children_start: p.add_child(literal), children_count: 1, pos: site.pos })
}

// Array append accepts both one item and an array. Resolve that distinction
// during generic specialization, after the type of the source is known.
fn (mut p Parser) check_range_input(parent flat.Node, index int, bounds string) {
	if p.prefs.is_fmt { return }
	slot := parent.children_start + index
	value := p.a.children[slot]
	site := *p.a.node(value)
	helper := p.add_node(flat.Node{ kind: .ident, value: 'v_checked_range_input', pos: site.pos })
	args := [helper, value, p.range_number(site, bounds.all_before('..')),
		p.range_number(site, bounds.all_after('..'))]
	call := p.add_node(flat.Node{ kind: .call, children_start: p.add_children(args), children_count: 4, pos: site.pos })
	p.a.children[slot] = call
}

fn (mut p Parser) checked_operand(parent flat.Node, index int, name string, bounds string, wrap bool) {
	slot := parent.children_start + index
	mut value := p.a.children[slot]
	n := *p.a.node(value)
	if wrap && n.kind == .cast_expr && n.value_text() == name { return }
	low := bounds.all_before('..')
	high := bounds.all_after('..')
	if !p.prefs.is_fmt {
		if n.kind == .int_literal && n.value.bytes().all(it.is_digit()) {
			number := strconv.parse_int(n.value, 10, 32) or { i64(2147483648) }
			if number < low.int() || number > high.int() {
				p.module_error('value ${n.value} outside ${name} range ${bounds}', n.pos)
			}
		} else {
			helper := p.add_node(flat.Node{ kind: .ident, value: 'v_checked_range', pos: n.pos })
			args := [helper, value, p.range_number(n, low), p.range_number(n, high)]
			value = p.add_node(flat.Node{ kind: .call, children_start: p.add_children(args), children_count: 4, pos: n.pos })
		}
	}
	if wrap {
		value = p.add_node(flat.Node{ kind: .cast_expr, value: name, children_start: p.add_child(value), children_count: 1, pos: n.pos })
	}
	p.a.children[slot] = value
}

struct CoveredInterval {
	low  i64
	high i64
}

fn (p &Parser) pattern_bound(n flat.Node) ?i64 {
	if n.kind == .int_literal { return strconv.parse_int(n.value, 10, 32) or { return none } }
	if n.kind == .prefix && n.op == .minus && n.children_count == 1 {
		child := p.a.child_node(n, 0)
		if child.kind == .int_literal {
			return strconv.parse_int('-' + child.value, 10, 32) or { return none }
		}
	}
	return none
}

fn (mut p Parser) check_range_patterns(n flat.Node, bounds string) {
	mut intervals := []CoveredInterval{}
	for i in 1 .. n.children_count {
		branch := p.a.child_node(n, i)
		if branch.value == 'else' { return }
		for j in 0 .. branch.value.int() {
			pattern := p.a.child_node(branch, j)
			if pattern.kind == .range && pattern.children_count == 2 {
				lo := p.pattern_bound(p.a.child_node(pattern, 0)) or { continue }
				hi := p.pattern_bound(p.a.child_node(pattern, 1)) or { continue }
				intervals << CoveredInterval{lo, hi}
			} else {
				single := p.pattern_bound(pattern) or { continue }
				intervals << CoveredInterval{single, single}
			}
		}
	}
	intervals.sort(a.low < b.low)
	mut next := bounds.all_before('..').i64()
	for span in intervals {
		if span.low > next { break }
		if span.high >= next { next = span.high + 1 }
	}
	if next <= bounds.all_after('..').i64() {
		p.module_error('range match does not cover ${next}; add a pattern or an else branch', n.pos)
	}
}

fn (mut p Parser) check_range_record(n flat.Node, file &RangeFile) {
	record := n.value_text()
	fields := file.records[record] or { return }
	mut provided := map[string]bool{}
	for i in 0 .. n.children_count {
		field := *p.a.child_node(n, i)
		if field.kind != .field_init || field.children_count != 1 { continue }
		key := if field.value == '' && i < fields.len {
			p.a.node(fields[i]).value
		} else {
			field.value
		}
		name := file.fields[record + '.' + key] or { continue }
		bounds := file.bounds[name] or { continue }
		provided[key] = true
		p.checked_operand(field, 0, name, bounds, true)
	}
	// Record updates inherit omitted values from the original instance.
	if n.kind == .assoc { return }
	for id in fields {
		field := p.a.node(id)
		if field.children_count != 0 || provided[field.value] { continue }
		name := file.fields[record + '.' + field.value]
		bounds := file.bounds[name] or { continue }
		if bounds.all_before('..').int() > 0 || bounds.all_after('..').int() < 0 {
			p.module_error('implicit zero for ${record}.${field.value} outside ${name} range ${bounds}', n.pos)
		}
	}
}

fn (p &Parser) collect_range_fields(decl flat.Node, prefix string, mut file RangeFile) {
	for child in p.a.children_of(decl) {
		field := p.a.node(child)
		if field.kind == .field_decl {
			file.records[prefix + decl.value] << child
			file.fields[prefix + decl.value + '.' + field.value] = prefix + field.typ_text()
		}
	}
}

// Check the callee too. A function value or interface dispatch has no statically
// known target at the call site, and the verifier assumes the declared bounds.
fn (mut p Parser) guard_range_parameters(id flat.NodeId, n flat.Node, file &RangeFile) {
	mut checks := []flat.NodeId{}
	mut offset := 0
	for offset < n.children_count {
		param := *p.a.child_node(n, offset)
		if n.kind == .fn_literal && param.kind == .ident {
			offset++
			continue
		}
		if param.kind != .param { break }
		offset++
		typ := param.typ_text().trim_left('&')
		array := typ.starts_with('[]')
		name := if array { range_element(typ) } else { param.typ_text() }
		bounds := file.bounds[name] or { continue }
		if param.value in ['', '_'] { continue }
		helper_name := if array { 'v_checked_range_input' } else { 'v_checked_range' }
		helper := p.add_node(flat.Node{ kind: .ident, value: helper_name, pos: param.pos })
		value := p.add_node(flat.Node{ kind: .ident, value: param.value, pos: param.pos })
		args := [helper, value, p.range_number(param, bounds.all_before('..')),
			p.range_number(param, bounds.all_after('..'))]
		call := p.add_node(flat.Node{ kind: .call, children_start: p.add_children(args), children_count: 4, pos: param.pos })
		checks << p.add_node(flat.Node{ kind: .expr_stmt, children_start: p.add_child(call), children_count: 1, pos: param.pos })
	}
	if checks.len == 0 { return }
	mut children := p.a.children_of(n).clone()
	children.insert(offset, checks)
	p.a.nodes[id].children_start = p.add_children(children)
	p.a.nodes[id].children_count = flat.child_count(children.len)
}

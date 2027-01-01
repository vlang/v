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
	distinct  map[string]bool
	fields    map[string]string
	records   map[string][]flat.NodeId
	functions map[string]flat.Node
}

// range_attr_base_bounds returns the accepted inclusive bounds of an underlying
// integer type for `@[range: 'low..high']`. Types wider than 32 bits are excluded
// because the shared range bounds and runtime checks use 32-bit signed ints.
fn range_attr_base_bounds(base string) (bool, i64, i64) {
	return match base {
		'int', 'i32' { true, -2147483648, 2147483647 }
		'i8' { true, -128, 127 }
		'i16' { true, -32768, 32767 }
		'u8' { true, 0, 255 }
		'u16' { true, 0, 65535 }
		'u32' { true, 0, 2147483647 }
		else { false, 0, 0 }
	}
}

// parse_range_attribute parses the quoted bounds of `@[range: 'low..high']`,
// validates them against the underlying integer base type, and returns the
// canonical inclusive bounds string (empty after recording a diagnostic).
fn (mut p Parser) parse_range_attribute(value string, base string, start int, end int) string {
	fits_base, base_min, base_max := range_attr_base_bounds(base)
	if !fits_base {
		p.record_diagnostic_span('@[range] requires a non-generic integer base type up to 32 bits',
			start, end)
		return ''
	}
	text := value.trim_space()
	if !text.contains('..') {
		p.record_diagnostic_span('invalid @[range] bounds `${value}`; expected `low..high` decimal integers fitting a 32-bit signed integer',
			start, end)
		return ''
	}
	low_text := text.all_before('..').trim_space()
	high_text := text.all_after('..').trim_space()
	if low_text.len == 0 || high_text.len == 0 {
		p.record_diagnostic_span('invalid @[range] bounds `${value}`; expected `low..high` decimal integers fitting a 32-bit signed integer',
			start, end)
		return ''
	}
	low := strconv.parse_int(low_text, 10, 32) or {
		p.record_diagnostic_span('invalid @[range] bound `${low_text}`; expected a decimal integer fitting a 32-bit signed integer',
			start, end)
		return ''
	}
	high := strconv.parse_int(high_text, 10, 32) or {
		p.record_diagnostic_span('invalid @[range] bound `${high_text}`; expected a decimal integer fitting a 32-bit signed integer',
			start, end)
		return ''
	}
	if low < base_min || high > base_max {
		p.record_diagnostic_span('@[range] bounds `${low}..${high}` do not fit `${base}`', start, end)
		return ''
	}
	if low > high {
		p.record_diagnostic_span('invalid @[range] bounds `${low}..${high}`; lower bound must not exceed upper bound',
			start, end)
		return ''
	}
	return '${low}..${high}'
}

// Lower explicit conversions and scalar stores before type checking. Verification
// keeps the casts, so it can prove their safety independently of the runtime.
fn (mut p Parser) lower_ranges(ids []flat.NodeId) {
	mut file := RangeFile{}
	for id in ids {
		n := p.a.node(id)
		if n.kind == .struct_decl { p.collect_range_fields(n, '', mut file) }
		if n.integer_range() != '' {
			file.bounds[n.value] = n.integer_range()
			if n.flags & flat.node_flag_distinct != 0 {
				file.distinct[n.value] = true
			}
		}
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
	if !p.prefs.is_fmt && n.kind == .or_expr && n.children_count == 2 {
		// `Type.from(raw)!` and `Type.from(raw) or { ... }` are lowered to the
		// fallible runtime check followed by an outer check and cast, so both the
		// success and fallback paths stay inside the range.
		call := p.a.child_node(n, 0)
		if call.kind == .call && call.children_count == 2 {
			callee := p.a.child_node(call, 0)
			if callee.kind == .selector && callee.value == 'from' && callee.children_count == 1 {
				base := p.a.child_node(callee, 0)
				name := p.frame_path(base)
				if name.len > 0 && name in file.bounds {
					bounds := file.bounds[name]
					arg_id := p.a.child(call, 1)
					handler_id := p.a.child(n, 1)
					p.range_expr(arg_id, file, mut locals, result)
					p.range_expr(handler_id, file, mut locals, result)
					value_arg := p.add_node(flat.Node{
						kind:           .cast_expr
						value:          'f64'
						children_start: p.add_child(arg_id)
						children_count: 1
						pos:            call.pos
					})
					from_helper := p.add_node(flat.Node{
						kind:  .ident
						value: 'v_checked_range_from'
						pos:   callee.pos
					})
					type_arg := p.add_node(flat.Node{
						kind:         .ident
						source_value: flat.source_type_id(name)
						pos:          base.pos
					})
					from_callee := p.add_node(flat.Node{
						kind:           .index
						children_start: p.add_children([from_helper, type_arg])
						children_count: 2
						pos:            callee.pos
					})
					from_args := [from_callee, value_arg,
						p.range_number(call, bounds.all_before('..')),
						p.range_number(call, bounds.all_after('..'))]
					from_call := p.add_node(flat.Node{
						kind:           .call
						children_start: p.add_children(from_args)
						children_count: 4
						pos:            call.pos
					})
					or_children := [from_call, handler_id]
					p.a.nodes[id] = flat.Node{
						kind:           .or_expr
						value:          n.value
						children_start: p.add_children(or_children)
						children_count: 2
						pos:            n.pos
					}
					return name
				}
			}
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
		if element in file.bounds && !file.distinct[element] {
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
	if n.kind == .field_decl && n.children_count == 1 && n.typ_text() in file.bounds
		&& !file.distinct[n.typ_text()] {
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
					if !file.distinct[range_element(types[i])] {
						p.check_range_input(n, i + 1, bounds)
					}
				}
				continue
			}
			bounds := file.bounds[types[i]] or { continue }
			if n.op !in [.assign, .none] {
				p.module_error('use a simple assignment for a range subtype', n.pos)
			} else if !file.distinct[types[i]] {
				p.checked_operand(n, i + 1, types[i], bounds, true)
			}
		}
	}
	if n.kind == .postfix && types.len > 0 && types[0] in file.bounds {
		p.module_error('use a simple assignment for a range subtype', n.pos)
	}
	if n.kind == .return_stmt && n.children_count == 1 && result.starts_with('[]') {
		element := range_element(result)
		if bounds := file.bounds[element] {
			if !file.distinct[element] { p.check_range_input(n, 0, bounds) }
		}
	}
	if n.kind == .return_stmt && n.children_count == 1 && result in file.bounds
		&& !file.distinct[result] {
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
				if name in file.bounds && !file.distinct[name] {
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
	is_distinct := file.distinct[element]
	if n.kind == .map_init {
		if !is_distinct {
			for i := 1; i < n.children_count; i += 2 {
				if p.a.child_node(n, i).kind != .empty {
					p.checked_operand(n, i, element, bounds, true)
				}
			}
		}
		return
	}
	if n.kind == .array_literal {
		if !is_distinct {
			for i in 0 .. n.children_count {
				p.checked_operand(n, i, element, bounds, true)
			}
		}
		return
	}
	mut needs_init := !container.starts_with('[]')
	for i in 0 .. n.children_count {
		field := *p.a.child_node(n, i)
		if field.kind != .field_init || field.children_count != 1 { continue }
		if field.value == 'init' {
			if !is_distinct {
				p.checked_operand(field, 0, element, bounds, true)
			}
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
		mut is_literal := false
		mut literal_value := i64(0)
		if n.kind == .int_literal && n.value.bytes().all(it.is_digit()) {
			literal_value = strconv.parse_int(n.value, 10, 32) or { i64(2147483648) }
			is_literal = true
		} else if n.kind == .prefix && n.op == .minus && n.children_count == 1 {
			inner := p.a.child_node(n, 0)
			if inner.kind == .int_literal && inner.value.bytes().all(it.is_digit()) {
				literal_value = -(strconv.parse_int(inner.value, 10, 32) or { i64(2147483648) })
				is_literal = true
			}
		}
		if is_literal {
			if literal_value < low.int() || literal_value > high.int() {
				p.module_error('value ${literal_value} outside ${name} range ${bounds}', n.pos)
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
		if !file.distinct[name] {
			p.checked_operand(field, 0, name, bounds, true)
		}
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

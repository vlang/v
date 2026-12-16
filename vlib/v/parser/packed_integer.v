module parser

import v.flat

fn (mut p Parser) starts_packed_integer() bool {
	return p.tok == .dollar && p.peek() == .name && p.peek_lit == 'packed'
}

// A packed scalar has an integral byte size. A packed fixed array has one
// continuous bit sequence with padding only after the final element.
fn (mut p Parser) packed_integer_type() string {
	start := p.tok_pos
	p.next()
	p.next()
	p.check(.lpar)
	mut count := 0
	array := p.tok == .lsbr
	if array {
		p.next()
		text := p.lit
		count = text.int()
		if count < 1 || text != count.str() {
			p.record_diagnostic('expected a positive decimal array length in `\$packed`', p.tok_pos)
		}
		if p.tok != .rsbr { p.next() }
		p.check(.rsbr)
	}
	name := p.expect_name()
	p.check(.rpar)
	width := int(flat.integer_width(name))
	if width == 0 || count > 2147483640 / width {
		p.record_diagnostic_span('`\$packed` expects a fixed-width integer or a fixed array of integers', start, p.prev_tok_end)
		return 'u8'
	}
	inner := if array { '[${count}]${name}' } else { name }
	// Standard widths can use ordinary fixed arrays wherever those have a
	// lowering. JS and WASM need the packed marker even for whole bytes.
	if !p.prefs.is_fmt && (!array || (!flat.is_custom_integer_name(name)
		&& p.prefs.backend !in ['js', 'wasm'])) {
		return inner
	}
	return '\$packed(${inner})'
}

fn (mut p Parser) packed_integer_expr() flat.NodeId {
	start := p.tok_pos
	name := p.packed_integer_type()
	typ := flat.source_type_id(name)
	if name.contains('[') {
		p.check(.lcbr)
		p.check(.rcbr)
		return p.add_node(flat.Node{
			kind:         .array_init
			source_value: typ
			typ:          typ
			pos:          p.span_to(start)
		})
	}
	p.check(.lpar)
	inner := p.cast_value_expr()
	p.check(.rpar)
	return p.add_node(flat.Node{
		kind:           .cast_expr
		source_value:   typ
		children_start: p.add_child(inner)
		children_count: 1
		pos:            p.span_to(start)
	})
}

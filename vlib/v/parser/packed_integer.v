module parser

import v.flat

// Both [8]u7{packed: true} and []u7{len: 8, packed: true} denote the
// same fixed array, including in signatures, fields and sizeof.
fn (mut p Parser) packed_array_type(size string, elem string, start int) ?string {
	if p.tok != .lcbr || p.peek() != .name || (p.peek_lit != 'packed'
		&& (size != '' || p.peek_lit != 'len')) {
		return none
	}
	mut probe := p.s
	count := probe.packed_array_length(size)?
	for p.tok != .rcbr && p.tok != .eof { p.next() }
	p.check(.rcbr)
	width := int(flat.integer_width(elem))
	n := count.int()
	if p.prefs.is_fmt { return flat.packed_array_name(count, elem) }
	if n < 1 || count != n.str() {
		p.record_diagnostic_span('packed arrays need a positive decimal literal length', start, p.prev_tok_end)
	} else if width == 0 || elem[0] !in [`i`, `u`] {
		p.record_diagnostic_span('packed arrays require a fixed-width integer element', start, p.prev_tok_end)
	} else if n > 2147483640 / width {
		p.record_diagnostic_span('packed array is too large', start, p.prev_tok_end)
	} else if !flat.is_custom_integer_name(elem) && p.prefs.backend !in ['js', 'wasm'] {
		// Standard widths already occupy a whole number of bytes.
		return '[${count}]${elem}'
	} else {
		return flat.packed_array_name(count, elem)
	}
	return '[1]u8'
}

fn (mut p Parser) packed_array_init(size string, elem string, start int) ?flat.NodeId {
	// Keep the original initializer fields and their comments for vfmt.
	if p.prefs.is_fmt { return none }
	name := p.packed_array_type(size, elem, start)?
	typ := flat.source_type_id(name)
	return p.add_node(flat.Node{
		kind:         .array_init
		source_value: typ
		typ:          typ
		pos:          p.span_to(start)
	})
}

// Valid packed initializers have already been consumed. Reject a misplaced
// attribute instead of silently constructing an ordinary array.
fn (mut p Parser) invalid_packed_field(start int, end int, dynamic bool) {
	if p.prefs.is_fmt { return }
	message := if dynamic {
		'expected `[]T{len: N, packed: true}` with a positive decimal literal length'
	} else {
		'expected `[N]T{packed: true}` with no other initializer fields'
	}
	p.record_diagnostic_span(message, start, end)
}

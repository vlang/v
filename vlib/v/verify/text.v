module verify

import v.flat

// A concatenation is a byte lookup function. This keeps symbolic lengths in
// quantifier-free logic without copying either operand or unrolling its bytes.
fn (value Value) element_at(index string) string {
	if value.text_parts > 0 { return '(${value.term} ${index})' }
	return '(select ${value.term} ${index})'
}

// Bound solver macro expansion for repeated self-concatenations and merges.
const max_text_parts = 256

fn (mut g Generator) text_value(node &flat.Node, body string, length string, known int, parts int) !Value {
	if parts > max_text_parts { return g.failure(node, 'string expansion budget exceeded') }
	symbol := 't${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(define-fun ${symbol} ((i ${g.sort(.integer)})) (_ BitVec 8) ${body})'
	return Value{ term: symbol, typ: .text, element_type: .unsigned8, length: length, fixed_length: known, text_parts: parts }
}

fn (mut g Generator) string_operation(node &flat.Node, op flat.Op, left Value, right Value, mut state State) !Value {
	if op == .plus {
		length := g.grown_length(node, left.length, right.length, true, mut state)
		offset := '(bvsub i ${left.length})'
		body := '(ite (bvult i ${left.length}) ${left.element_at('i')} ${right.element_at(offset)})'
		known := if left.fixed_length >= 0 && right.fixed_length >= 0 && left.fixed_length <= max_text_parts && right.fixed_length <= max_text_parts {
			left.fixed_length + right.fixed_length
		} else {
			-1
		}
		return g.text_value(node, body, length, known, left.text_parts + right.text_parts + 1)
	}
	if op !in [.eq, .ne] { return g.failure(node, 'unsupported string operator') }
	// Equal lengths plus pointwise agreement is exact when one length is
	// known. Never compare unconstrained bytes past the end of a string.
	count := if left.fixed_length >= 0 && left.fixed_length <= max_text_parts {
		left.fixed_length
	} else {
		right.fixed_length
	}
	if count < 0 || count > max_text_parts {
		return g.failure(node, 'string comparison needs one known length of at most 256 bytes')
	}
	mut equal := '(= ${left.length} ${right.length})'
	for i in 0 .. count {
		index := '(_ bv${i} ${g.word_bits})'
		equal = g.path_and(equal, '(= ${left.element_at(index)} ${right.element_at(index)})')
	}
	return g.define(if op == .eq { equal } else { negate(equal) }, .boolean)
}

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
	if parts > max_text_parts {
		if g.in_contract || g.constant_stack.len > 0 {
			return g.failure(node, 'string expansion budget exceeded')
		}
		// Only the length of a longer concatenation is known.
		return g.text_of_length(length)
	}
	symbol := g.text_function(body, parts)
	return Value{ term: symbol, typ: .text, element_type: .unsigned8, length: length, fixed_length: known, text_parts: parts }
}

fn (mut g Generator) text_function(body string, parts int) string {
	symbol := 't${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(define-fun ${symbol} ((i ${g.sort(.integer)})) (_ BitVec 8) ${body})'
	g.text_function_parts[symbol] = parts
	return symbol
}

// text_of_length returns a string of unknown bytes and a known length.
fn (mut g Generator) text_of_length(length string) Value {
	g.uses_arrays = true
	return Value{
		typ:          .text
		element_type: .unsigned8
		term:         g.fresh_array(.unsigned8)
		length:       length
		fixed_length: -1
	}
}

fn joined_byte(left Value, right Value, index string) string {
	offset := '(bvsub ${index} ${left.length})'
	return '(ite (bvult ${index} ${left.length}) ${left.element_at(index)} ${right.element_at(offset)})'
}

fn (mut g Generator) string_operation(node &flat.Node, op flat.Op, left Value, right Value, mut state State) !Value {
	if op == .plus {
		length := g.grown_length(node, left.length, right.length, true, mut state)
		body := joined_byte(left, right, 'i')
		known := if left.fixed_length >= 0 && right.fixed_length >= 0 && left.fixed_length <= max_text_parts && right.fixed_length <= max_text_parts {
			left.fixed_length + right.fixed_length
		} else {
			-1
		}
		return g.text_value(node, body, length, known, left.text_parts + right.text_parts + 1)
	}
	if op !in [.eq, .ne, .lt, .le, .gt, .ge] {
		return g.failure(node, 'unsupported string operator')
	}
	// Compare decoded literals directly, without expanding stores in the solver.
	if left.term in g.text_literals && right.term in g.text_literals {
		a := g.text_literals[left.term]
		b := g.text_literals[right.term]
		result := match op {
			.eq { a == b }
			.ne { a != b }
			.lt { a < b }
			.le { a <= b }
			.gt { a > b }
			else { a >= b }
		}
		return Value{ typ: .boolean, term: result.str() }
	}
	// The shorter known length bounds the common prefix.
	count := if left.fixed_length >= 0 && (right.fixed_length < 0
		|| left.fixed_length < right.fixed_length) {
		left.fixed_length
	} else {
		right.fixed_length
	}
	if op in [.lt, .le, .gt, .ge] {
		return g.string_order(node, op, left, right, count)
	}
	return g.string_equality(node, op, left, right, count, '')
}

fn (mut g Generator) string_equality(node &flat.Node, op flat.Op, left Value, right Value, count int, field string) Value {
	// Compare only bytes inside both strings. A shared byte lookup needs
	// only the length check, including for a copy of a symbolic string.
	mut equal := '(= ${left.length} ${right.length})'
	symbolic := count < 0 || count > max_text_parts
	mut predicate := ''
	if left.term != right.term {
		if symbolic {
			predicate = g.byte_agreement(left, right, left.length)
			equal = g.path_and(equal, g.symbolic_bytes_equal(left.length, predicate))
		} else {
			for i in 0 .. count {
				index := '(_ bv${i} ${g.word_bits})'
				equal = g.path_and(equal, '(= ${left.element_at(index)} ${right.element_at(index)})')
			}
		}
	}
	result := g.define(if op == .eq { equal } else { negate(equal) }, .boolean)
	// Keep the result in counterexamples even when slice bounds let us
	// unroll a comparison between two computed strings.
	if symbolic || (left.term !in g.text_literals && right.term !in g.text_literals) {
		label := if field == '' {
			g.source_text(node)
		} else {
			'equal field ${field} in ${g.source_text(node)}'
		}
		g.inputs << Input{ name: label, symbol: result.term, type_name: 'bool' }
	}
	if symbolic && predicate != '' && g.text_comparisons.len < max_text_observations {
		g.link_text_classes(left, right, equal)
		g.record_text_comparison(left, right, result.term, equal, predicate, '')
	} else if !symbolic && g.mixed_comparisons < max_text_observations {
		// Even two fixed-length slices can be part of a symbolic chain.
		// Link the exact result without consuming the byte read budget.
		g.mixed_comparisons++
		g.link_text_classes(left, right, equal)
	}
	return result
}

// string_order mirrors string__lt. When the common prefix has no mismatch,
// the shorter string sorts first. Build the test backwards so the earliest
// differing pair of unsigned bytes wins, ignoring bytes past either end.
fn (mut g Generator) string_order(node &flat.Node, op flat.Op, left Value, right Value, count int) !Value {
	reverse := op in [.gt, .le]
	a := if reverse { right } else { left }
	b := if reverse { left } else { right }
	mut less := '(bvult ${a.length} ${b.length})'
	if a.term != b.term {
		if count < 0 || count > max_text_parts {
			if known := g.previous_text_order(a, b) {
				return g.order_result(node, op, known)
			}
			if g.text_comparisons.len < max_text_observations {
				return g.symbolic_string_order(node, op, a, b)
			}
			if g.in_contract || g.constant_stack.len > 0 {
				return g.failure(node, 'unsupported string operator')
			}
			return g.fresh_scalar(g.source_text(node), .boolean)
		}
		for i := count - 1; i >= 0; i-- {
			index := '(_ bv${i} ${g.word_bits})'
			x := a.element_at(index)
			y := b.element_at(index)
			mut differs := '(distinct ${x} ${y})'
			if a.fixed_length < 0 {
				differs = '(and (bvult ${index} ${a.length}) ${differs})'
			}
			if b.fixed_length < 0 {
				differs = '(and (bvult ${index} ${b.length}) ${differs})'
			}
			less = g.define('(ite ${differs} (bvult ${x} ${y}) ${less})', .boolean).term
		}
		if g.mixed_comparisons < max_text_observations {
			g.mixed_comparisons++
			g.link_text_order(a, b, less)
		}
	}
	return g.order_result(node, op, less)
}

fn (mut g Generator) order_result(node &flat.Node, op flat.Op, less string) Value {
	result := g.define(if op in [.le, .ge] { negate(less) } else { less }, .boolean)
	g.inputs << Input{ name: g.source_text(node), symbol: result.term, type_name: 'bool' }
	return result
}

// Reuse the common prefix for either orientation of unchanged operands.
// A discarded translation's input slot can be reused with a new symbol.
fn (g &Generator) previous_text_order(a Value, b Value) ?string {
	for c in g.text_comparisons {
		if c.less == '' || c.input >= g.inputs.len || g.inputs[c.input].symbol != c.symbol {
			continue
		}
		if c.left == a.term && c.right == b.term && c.left_length == a.length
			&& c.right_length == b.length {
			return c.less
		}
		if c.left == b.term && c.right == a.term && c.left_length == b.length
			&& c.right_length == a.length {
			return '(not (or ${c.less} ${c.equal}))'
		}
	}
	return none
}

// Choose a possible common prefix length. It must end at a string boundary
// or a differing byte. Check the ends of the prefix and positions read by
// the program. An unchecked earlier difference can leave the order unproved.
fn (mut g Generator) symbolic_string_order(node &flat.Node, op flat.Op, a Value, b Value) Value {
	prefix := 'v${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(declare-fun ${prefix} () ${g.sort(.integer)})'
	g.definitions << '(assert (and (bvule ${prefix} ${a.length}) (bvule ${prefix} ${b.length})))'
	end_a := '(= ${prefix} ${a.length})'
	end_b := '(= ${prefix} ${b.length})'
	x := a.element_at(prefix)
	y := b.element_at(prefix)
	g.definitions << '(assert (or ${end_a} ${end_b} (distinct ${x} ${y})))'
	predicate := g.byte_agreement(a, b, prefix)
	first := g.zero_term(.integer)
	last := '(bvsub ${prefix} (_ bv1 ${g.word_bits}))'
	g.definitions << '(assert (and (${predicate} ${first}) (${predicate} ${last})))'
	equal := g.path_and(end_a, end_b)
	less := g.define('(and (not ${end_b}) (or ${end_a} (bvult ${x} ${y})))', .boolean).term
	g.link_text_classes(a, b, equal)
	g.link_text_order(a, b, less)
	result := g.order_result(node, op, less)
	g.record_text_comparison(a, b, result.term, equal, predicate, less)
	return result
}

// Link the strict comparison before negation, including for <= and >=.
fn (mut g Generator) link_text_order(a Value, b Value, less string) {
	left := g.text_class(a)
	right := g.text_class(b)
	g.definitions << '(assert (= ${less} (bvult ${left} ${right})))'
}

// A read can be on a different branch from the comparison. Require agreement
// only inside the whole string for equality or the common prefix for ordering.
fn (mut g Generator) byte_agreement(left Value, right Value, length string) string {
	predicate := 't${g.next_symbol}'
	g.next_symbol++
	same := '(= ${left.element_at('i')} ${right.element_at('i')})'
	g.definitions << '(define-fun ${predicate} ((i ${g.sort(.integer)})) Bool (=> (bvult i ${length}) ${same}))'
	return predicate
}

// A fresh index per comparison lets a counterexample choose any differing byte.
// Also check the ends so a known difference at either end proves inequality.
fn (mut g Generator) symbolic_bytes_equal(length string, predicate string) string {
	first := g.zero_term(.integer)
	last := '(bvsub ${length} (_ bv1 ${g.word_bits}))'
	index := 'v${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(declare-fun ${index} () ${g.sort(.integer)})'
	return '(and (${predicate} ${index}) (${predicate} ${first}) (${predicate} ${last}))'
}

// Bound the cross product of reads and comparisons. Dropping additional
// instances of byte agreement only loses precision.
const max_text_observations = 256

struct TextRead {
	input  int
	symbol string
	term   string
	index  string
}

struct TextComparison {
	input        int
	symbol       string
	left         string
	right        string
	left_length  string
	right_length string
	equal        string
	less         string
	predicate    string
}

// Match by immutable string term, in either evaluation order. Speculative
// loop and defer translations can be discarded. Their input slots are reused
// but their symbols are not, so only link observations still in the proof.
fn (mut g Generator) link_text_read(read TextRead, comparison TextComparison) {
	if g.text_links.len >= max_text_observations { return }
	if read.term != comparison.left && read.term != comparison.right { return }
	if read.input >= g.inputs.len || g.inputs[read.input].symbol != read.symbol
		|| comparison.input >= g.inputs.len || g.inputs[comparison.input].symbol != comparison.symbol {
		return
	}
	// Reading both sides at the same index needs only one constraint.
	// The ordering predicate is already guarded by the prefix length.
	guard := if comparison.less == '' { comparison.equal } else { 'true' }
	link := '(assert (=> ${guard} (${comparison.predicate} ${read.index})))'
	if slot := g.text_links[link] {
		if slot < g.definitions.len && g.definitions[slot] == link { return }
	}
	g.text_links[link] = g.definitions.len
	g.definitions << link
}

fn (mut g Generator) record_text_read(term string, index string, symbol string) {
	if g.text_reads.len >= max_text_observations { return }
	read := TextRead{ input: g.inputs.len - 1, symbol: symbol, term: term, index: index }
	for comparison in g.text_comparisons {
		g.link_text_read(read, comparison)
	}
	g.text_reads << read
}

struct TextClass {
	symbol string
	slot   int
}

// Class names stay stable when a later comparison introduces a new literal.
// Each query uses the ranks of the literals known at that point, ordered by
// decoded bytes. Cache the definitions across goals until the next insertion.
fn (mut g Generator) known_literal_ranks() string {
	if g.literal_classes.len == 0 { return '' }
	if g.literal_ranks != '' { return g.literal_ranks }
	mut literals := g.literal_classes.keys()
	literals.sort()
	// At most two operands for each symbolic or mixed comparison. Leave
	// space for all of them before, between or after any literal ranks.
	stride := 4 * max_text_observations + 1
	mut ranks := []string{cap: literals.len}
	for i, bytes in literals {
		rank := (i + 1) * stride
		ranks << '(define-fun lit${g.literal_classes[bytes]} () ${g.sort(.integer)} (_ bv${rank} ${g.word_bits}))'
	}
	g.literal_ranks = ranks.join('\n') + '\n'
	return g.literal_ranks
}

fn (mut g Generator) text_class(value Value) string {
	if bytes := g.text_literals[value.term] {
		if bytes !in g.literal_classes {
			g.literal_classes[bytes] = g.literal_classes.len
			g.literal_ranks = ''
		}
		return 'lit${g.literal_classes[bytes]}'
	}
	key := '${value.term} ${value.length}'
	if known := g.text_classes[key] {
		// A speculative loop or defer translation may have lost this declaration.
		if known.slot < g.definitions.len
			&& g.definitions[known.slot].starts_with('(declare-fun ${known.symbol} ') {
			return known.symbol
		}
	}
	symbol := 'v${g.next_symbol}'
	g.next_symbol++
	g.text_classes[key] = TextClass{ symbol: symbol, slot: g.definitions.len }
	g.definitions << '(declare-fun ${symbol} () ${g.sort(.integer)})'
	return symbol
}

// Link equality before negation so both == and != use the same relation.
fn (mut g Generator) link_text_classes(left Value, right Value, equal string) {
	left_class := g.text_class(left)
	right_class := g.text_class(right)
	g.definitions << '(assert (= ${equal} (= ${left_class} ${right_class})))'
}

fn (mut g Generator) record_text_comparison(left Value, right Value, symbol string, equal string, predicate string, less string) {
	comparison := TextComparison{
		input:        g.inputs.len - 1
		symbol:       symbol
		left:         left.term
		right:        right.term
		left_length:  left.length
		right_length: right.length
		equal:        equal
		less:         less
		predicate:    predicate
	}
	for read in g.text_reads {
		g.link_text_read(read, comparison)
	}
	g.text_comparisons << comparison
}

// string_interpolation evaluates every interpolated expression with its own
// obligations and returns a fresh string. The formatted text, including calls
// to `str()` methods, is not modeled; a panic in them only removes paths.
fn (mut g Generator) string_interpolation(node &flat.Node, mut state State) !Value {
	// Interpolating a struct, an unmodeled value or an array of them calls its
	// `str` method, which can be user code, like an abstract call.
	mut runs_code := false
	mut receives_opaque := false
	parts := g.a.children_of(node).filter(g.a.node(it).kind != .string_literal)
	// V builds the arrays and maps in the parts before it evaluates any part.
	active := parts.len > 1 && parts.any(g.can_change(it)) && parts.any(g.builds_container(it))
	mut marks := [g.order_mark(active, state)]
	for index, child_id in parts {
		if active && index > 0 {
			marks << g.order_mark(true, state)
			restart_operand(marks, mut state)
		}
		child := g.a.node(child_id)
		expr_id := if child.kind == .directive && child.value == 'string_interp_format'
			&& child.children_count > 0 {
			g.a.child(child, 0)
		} else {
			child_id
		}
		if _ := g.forwarded_opaque(expr_id, state) {
			runs_code = true
			receives_opaque = true
			continue
		}
		value := g.expression(expr_id, mut state)!
		// A `str` method assumes the struct's invariant.
		if value.typ == .record { g.record_invariant(child, value, mut state, false)! }
		if value.typ in [.channel, .worker, .reference, .dictionary] {
			return g.failure(child, 'interpolating maps, handles or references is unsupported')
		}
		// An array alias can define `str`, which can write the array's memory.
		if value.typ in [.record, .opaque] || (value.typ == .array && value.element_type == .opaque)
			|| (value.alias_name != '' && g.alias_method(value.alias_name, 'str') != '')
			|| g.hidden_method(value, 'str') != '' {
			runs_code = true
			if g.carries_pointers(value) { receives_opaque = true }
		}
	}
	if active {
		marks << g.order_mark(true, state)
		g.join_operands(parts, marks, mut state)
		g.check_operand_goals(parts, marks, state)!
	}
	if runs_code {
		g.unseen_effect(node, receives_opaque, mut state)!
	}
	line, column := source_position(g.source, node.pos.offset)
	return g.loop_sequence('interpolation at ${line}:${column}', Value{
		typ:          .text
		element_type: .unsigned8
	}, true, mut state)
}

// unsafe_value evaluates `unsafe { ...; value }` like a block whose last
// expression is its value. Locals declared inside go out of scope.
fn (mut g Generator) unsafe_value(node &flat.Node, mut state State) !Value {
	// `unsafe { f(x) }` runs on the current path, unlike a branch.
	children := g.a.children_of(node)
	if children.len == 1 {
		only := g.a.node(children[0])
		if only.kind == .expr_stmt && only.children_count == 1 {
			// `unsafe { p }` of an unmodeled local forwards it, like `p`.
			if forwarded := g.forwarded_opaque(g.a.child(only, 0), state) {
				return forwarded
			}
			return g.expression(g.a.child(only, 0), mut state)
		}
	}
	outer_names := state.bindings.keys()
	value := g.value_statements(node, g.a.children_of(node), mut state)!
	for name in state.bindings.keys() {
		if name !in outer_names { state.bindings.delete(name) }
	}
	return value
}

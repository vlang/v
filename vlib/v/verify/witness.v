module verify

import math.bits

// A search for values that satisfy a term. It looks at no more than a few assignments,
// so it can miss one. What it finds only decides how a loop is translated: neither
// answer is part of a proof, and an operation that it does not know has any value.

const max_witness_rounds = 2000

const max_witness_steps = 2_000_000

// Alternatives inside alternatives are tried recursively, up to this depth.
const max_witness_depth = 1500

// The distance that a value gets from a bound that it has to pass.
const witness_slack = u64(1024)

// Word is a Boolean, or a bit vector of at most 128 bits.
struct Word {
	width int // 0 for a Boolean
	high  u64
	low   u64
}

struct TermNode {
	// The operation, or the text of a term without arguments.
	op       string
	children []int
	// Indices of an operation, such as the bounds of `extract`.
	first  int
	second int
}

struct TermDefinition {
	sort string
	body string
}

struct Witness {
mut:
	nodes       []TermNode
	definitions map[string]TermDefinition
	bodies      map[string]int
	roots       []int
	values      map[string]Word
	// The value of each node, and the round that computed it.
	known    []Word
	computed []int
	round    int
	depth    int
	// The nodes that this round tried to repair or assign.
	tried     map[string]bool
	steps     int
	backwards bool
}

// has_witness reports whether some values are known to make `condition` true.
fn has_witness(definitions []string, condition string) bool {
	if condition == 'false' { return false }
	mut w := Witness{}
	mut needed := map[string]bool{}
	for symbol in term_symbols(condition) { needed[symbol] = true }
	mut order := []string{}
	mut facts := []string{}
	// A definition uses only earlier ones, so this finds all that the condition uses.
	for i := definitions.len - 1; i >= 0; i-- {
		definition := definitions[i]
		if definition.starts_with('(assert ') {
			symbols := term_symbols(definition)
			if symbols.any(needed[it]) {
				facts << definition[8..definition.len - 1]
				for symbol in symbols { needed[symbol] = true }
			}
			continue
		}
		symbol := definition.all_after_first(' ').all_before(' ')
		if !needed[symbol] { continue }
		parts := split_terms(definition[1..definition.len - 1])
		if parts.len == 5 && parts[2] == '()' {
			w.definitions[symbol] = TermDefinition{ sort: parts[3], body: parts[4] }
			for used in term_symbols(parts[4]) { needed[used] = true }
		} else if parts.len == 4 {
			w.definitions[symbol] = TermDefinition{ sort: parts[3] }
		}
		order << symbol
	}
	mut bodies := []int{cap: order.len}
	for i := order.len - 1; i >= 0; i-- {
		body := w.body(order[i])
		if body >= 0 { bodies << body }
	}
	w.roots << w.parse(condition)
	for fact in facts { w.roots << w.parse(fact) }
	w.known = []Word{len: w.nodes.len}
	w.computed = []int{len: w.nodes.len}
	for round in 1 .. max_witness_rounds + 1 {
		w.round = round
		w.tried.clear()
		w.backwards = round % 32 > 16
		// In this order, no value needs a long chain of others.
		for body in bodies { w.value(body) }
		mut failed := -1
		for root in w.roots {
			if !w.holds(root) {
				failed = root
				break
			}
		}
		if w.steps > max_witness_steps { return false }
		if failed < 0 { return true }
		if !w.repair(failed, true) { return false }
	}
	return false
}

// term_symbols gives the words of a term, which include all its symbols.
fn term_symbols(text string) []string {
	return text.split_any(' ()').filter(it != '')
}

// split_terms gives the terms of a list. A closing parenthesis at depth zero
// ends an argument list whose opening parenthesis the caller already consumed.
fn split_terms(text string) []string {
	mut parts := []string{}
	mut depth := 0
	mut start := -1
	for i, c in text {
		if c in [` `, `)`] && depth == 0 {
			if start >= 0 { parts << text[start..i] }
			start = -1
			continue
		}
		if start < 0 { start = i }
		if c == `(` {
			depth++
		} else if c == `)` {
			depth--
		}
	}
	if start >= 0 { parts << text[start..] }
	return parts
}

fn (mut w Witness) parse(text string) int {
	if !text.starts_with('(') || text.starts_with('(_ bv') {
		w.nodes << TermNode{ op: text }
		return w.nodes.len - 1
	}
	// Each byte of a literal adds a store around the preceding stores. Read
	// their arguments from the inside out in one scan, without recursing
	// through the entire table or copying every prefix.
	if text.starts_with('(store (store ') {
		prefix := '(store '
		mut start := 0
		for start + prefix.len <= text.len && text[start..start + prefix.len] == prefix {
			start += prefix.len
		}
		parts := split_terms(text[start..])
		mut array := w.parse(parts[0])
		for i := 1; i < parts.len; i += 2 {
			index := w.parse(parts[i])
			value := w.parse(parts[i + 1])
			w.nodes << TermNode{ op: 'store', children: [array, index, value] }
			array = w.nodes.len - 1
		}
		return array
	}
	parts := split_terms(text[1..text.len - 1])
	mut op := parts[0]
	mut first := 0
	mut second := 0
	if op.starts_with('(_ ') {
		indices := split_terms(op[1..op.len - 1])
		op = indices[1]
		first = if indices.len > 2 { indices[2].int() } else { 0 }
		second = if indices.len > 3 { indices[3].int() } else { 0 }
	} else if op.starts_with('(') || op == 'let' || op == 'forall' || op == 'exists' {
		op = text
	}
	mut children := []int{}
	if op != text && !op.starts_with('fp') && !op.starts_with('to_fp') {
		for part in parts[1..] { children << w.parse(part) }
	} else {
		op = text
	}
	w.nodes << TermNode{ op: op, children: children, first: first, second: second }
	return w.nodes.len - 1
}

// body gives the node of the definition of a symbol, or -1.
fn (mut w Witness) body(symbol string) int {
	if index := w.bodies[symbol] { return index }
	definition := w.definitions[symbol] or { return -1 }
	index := if definition.body == '' { -1 } else { w.parse(definition.body) }
	w.bodies[symbol] = index
	return index
}

fn (w &Witness) given(name string) Word {
	if value := w.values[name] { return value }
	sort := w.definitions[name] or { return Word{} }.sort
	return Word{ width: sort_width(sort) }
}

fn sort_width(sort string) int {
	return if sort.starts_with('(_ BitVec ') {
		sort[10..sort.len - 1].int()
	} else if sort.starts_with('(Array ') {
		sort_width(split_terms(sort[1..sort.len - 1])[2])
	} else {
		0
	}
}

fn (mut w Witness) holds(index int) bool {
	value := w.value(index)
	return value.width == 0 && value.low == 1
}

fn truth(condition bool) Word {
	return Word{ low: u64(condition) }
}

fn masked_word(width int, high u64, low u64) Word {
	if width >= 128 { return Word{ width: 128, high: high, low: low } }
	if width > 64 {
		return Word{ width: width, high: high & ((u64(1) << (width - 64)) - 1), low: low }
	}
	return Word{ width: width, low: if width == 64 { low } else { low & ((u64(1) << width) - 1) } }
}

fn (a Word) add(b Word) Word {
	low, carry := bits.add_64(a.low, b.low, 0)
	high, _ := bits.add_64(a.high, b.high, carry)
	return masked_word(a.width, high, low)
}

fn (a Word) negated() Word {
	return masked_word(a.width, ~a.high, ~a.low).add(Word{ width: a.width, low: 1 })
}

fn (a Word) is_negative() bool {
	return if a.width > 64 {
		(a.high >> (a.width - 65)) & 1 == 1
	} else {
		a.width > 0 && (a.low >> (a.width - 1)) & 1 == 1
	}
}

fn (a Word) equals(b Word) bool {
	return a.high == b.high && a.low == b.low
}

fn (a Word) below(b Word, signed bool) bool {
	if signed && a.is_negative() != b.is_negative() { return a.is_negative() }
	return a.high < b.high || (a.high == b.high && a.low < b.low)
}

fn (a Word) extended(width int, signed bool) Word {
	if !signed || !a.is_negative() { return masked_word(width, a.high, a.low) }
	positive := a.negated()
	return Word{ width: width, high: positive.high, low: positive.low }.negated()
}

// value evaluates a term for the current values.
fn (mut w Witness) value(index int) Word {
	if w.computed[index] == w.round { return w.known[index] }
	w.steps++
	if w.steps > max_witness_steps { return Word{} }
	value := w.evaluate(index)
	w.known[index] = value
	w.computed[index] = w.round
	return value
}

fn (mut w Witness) evaluate(index int) Word {
	node := w.nodes[index]
	children := node.children
	if children.len == 0 {
		if node.op == 'true' { return truth(true) }
		if node.op == 'false' { return truth(false) }
		if node.op.starts_with('(_ bv') {
			parts := split_terms(node.op[1..node.op.len - 1])
			return masked_word(parts[2].int(), 0, parts[1][2..].u64())
		}
		body := w.body(node.op)
		return if body < 0 { w.given(node.op) } else { w.value(body) }
	}
	match node.op {
		'not' {
			return truth(!w.holds(children[0]))
		}
		'and' {
			for child in children {
				if !w.holds(child) { return truth(false) }
			}
			return truth(true)
		}
		'or' {
			for child in children {
				if w.holds(child) { return truth(true) }
			}
			return truth(false)
		}
		'=>' {
			return truth(!w.holds(children[0]) || w.holds(children[1]))
		}
		'ite' {
			return if w.holds(children[0]) {
				w.value(children[1])
			} else {
				w.value(children[2])
			}
		}
		'store' {
			// Only a select needs the contents. cell walks the stores iteratively.
			return Word{}
		}
		'select' {
			return w.element(children[0], w.value(children[1]))
		}
		else {}
	}
	a := w.value(children[0])
	b := if children.len > 1 { w.value(children[1]) } else { a }
	match node.op {
		'=' {
			return truth(a.equals(b))
		}
		'bvult', 'bvslt' {
			return truth(a.below(b, node.op == 'bvslt'))
		}
		'bvugt', 'bvsgt' {
			return truth(b.below(a, node.op == 'bvsgt'))
		}
		'bvule', 'bvsle' {
			return truth(!b.below(a, node.op == 'bvsle'))
		}
		'bvuge', 'bvsge' {
			return truth(!a.below(b, node.op == 'bvsge'))
		}
		'bvadd' {
			return a.add(b)
		}
		'bvsub' {
			return a.add(b.negated())
		}
		'bvneg' {
			return a.negated()
		}
		'bvnot' {
			return masked_word(a.width, ~a.high, ~a.low)
		}
		'bvand' {
			return masked_word(a.width, a.high & b.high, a.low & b.low)
		}
		'bvor' {
			return masked_word(a.width, a.high | b.high, a.low | b.low)
		}
		'bvxor' {
			return masked_word(a.width, a.high ^ b.high, a.low ^ b.low)
		}
		'zero_extend' {
			return a.extended(a.width + node.first, false)
		}
		'sign_extend' {
			return a.extended(a.width + node.first, true)
		}
		'extract' {
			width := node.first - node.second + 1
			if node.second == 0 { return masked_word(width, a.high, a.low) }
			if a.width <= 64 { return masked_word(width, 0, a.low >> node.second) }
		}
		'bvmul' {
			if a.width <= 64 { return masked_word(a.width, 0, a.low * b.low) }
			negative := a.is_negative() != b.is_negative()
			x := if a.is_negative() { a.negated() } else { a }
			y := if b.is_negative() { b.negated() } else { b }
			if x.high == 0 && y.high == 0 {
				high, low := bits.mul_64(x.low, y.low)
				product := masked_word(a.width, high, low)
				return if negative { product.negated() } else { product }
			}
		}
		'bvshl', 'bvlshr' {
			if a.width <= 64 {
				if b.low >= u64(a.width) { return Word{ width: a.width } }
				return masked_word(a.width, 0, if node.op == 'bvshl' {
					a.low << b.low
				} else {
					a.low >> b.low
				})
			}
		}
		'bvudiv', 'bvurem' {
			if a.width <= 64 && b.low != 0 {
				return masked_word(a.width, 0, if node.op == 'bvudiv' {
					a.low / b.low
				} else {
					a.low % b.low
				})
			}
		}
		'bvsdiv', 'bvsrem' {
			if a.width <= 64 && b.low != 0 {
				x := if a.is_negative() { a.negated() } else { a }
				y := if b.is_negative() { b.negated() } else { b }
				if node.op == 'bvsrem' {
					rest := masked_word(a.width, 0, x.low % y.low)
					return if a.is_negative() { rest.negated() } else { rest }
				}
				quotient := masked_word(a.width, 0, x.low / y.low)
				return if a.is_negative() != b.is_negative() {
					quotient.negated()
				} else {
					quotient
				}
			}
		}
		else {}
	}
	// Any value will do, but a comparison needs one of the right width.
	return w.values['#${index}'] or { Word{ width: w.width(index) } }
}

// width gives the width of a term that is not evaluated.
fn (mut w Witness) width(index int) int {
	node := w.nodes[index]
	if node.children.len == 0 { return 0 }
	if node.op == 'concat' {
		return w.value(node.children[0]).width + w.value(node.children[1]).width
	}
	if node.op == 'extract' { return node.first - node.second + 1 }
	return if node.op.starts_with('bv') { w.value(node.children[0]).width } else { 0 }
}

// cell finds what a read of an array gives: the node of a stored value, or the name of
// an element that nothing in the term sets.
fn (mut w Witness) cell(array int, at Word) (int, string, int) {
	mut index := array
	for {
		w.steps++
		node := w.nodes[index]
		if node.op == 'store' && node.children.len == 3 {
			if w.value(node.children[1]).equals(at) { return node.children[2], '', 0 }
			index = node.children[0]
		} else if node.op == 'ite' && node.children.len == 3 {
			index = if w.holds(node.children[0]) { node.children[1] } else { node.children[2] }
		} else if node.children.len == 0 {
			body := w.body(node.op)
			if body < 0 {
				sort := w.definitions[node.op] or { TermDefinition{} }.sort
				return -1, '${node.op}@${at.low}', sort_width(sort)
			}
			index = body
		} else {
			return -1, '#${index}@${at.low}', 0
		}
	}
	return -1, '', 0
}

fn (mut w Witness) element(array int, at Word) Word {
	stored, name, width := w.cell(array, at)
	if stored >= 0 { return w.value(stored) }
	return w.values[name] or { Word{ width: width } }
}

// starts reports whether an attempt is new in this round. The terms share their parts, so
// repeated attempts would take exponential time.
fn (mut w Witness) starts(attempt string) bool {
	w.steps++
	if w.steps > max_witness_steps || w.tried[attempt] { return false }
	w.tried[attempt] = true
	return true
}

// repair changes a value to make a failed Boolean term `wanted`. The values that other
// terms need can be lost, so the caller checks all of them again.
fn (mut w Witness) repair(index int, wanted bool) bool {
	mut at := index
	// Long chains, such as the conditions of a path, do not take part in the depth.
	for {
		node := w.nodes[at]
		if node.children.len == 0 {
			body := w.body(node.op)
			if body < 0 { break }
			at = body
		} else if node.op == 'and' && wanted {
			mut next := -1
			for child in node.children {
				if !w.holds(child) {
					next = child
					break
				}
			}
			if next < 0 { return false }
			at = next
		} else {
			break
		}
	}
	if w.depth > max_witness_depth || !w.starts('${at}:${wanted}') { return false }
	w.depth++
	defer { w.depth-- }
	return w.repair_node(at, wanted)
}

fn (mut w Witness) repair_node(index int, wanted bool) bool {
	node := w.nodes[index]
	children := node.children
	if children.len == 0 {
		if node.op in ['true', 'false'] { return false }
		body := w.body(node.op)
		if body >= 0 { return w.repair(body, wanted) }
		w.values[node.op] = truth(wanted)
		return true
	}
	match node.op {
		'not' {
			return w.repair(children[0], !wanted)
		}
		'and', 'or' {
			if wanted == (node.op == 'and') {
				for child in children {
					if w.holds(child) != wanted { return w.repair(child, wanted) }
				}
				return false
			}
			return w.repair_any(children, wanted)
		}
		'=>' {
			if !wanted {
				return if w.holds(children[0]) {
					w.repair(children[1], false)
				} else {
					w.repair(children[0], true)
				}
			}
			return w.repair(children[1], true) || w.repair(children[0], false)
		}
		'ite' {
			return w.repair(if w.holds(children[0]) { children[1] } else { children[2] }, wanted)
		}
		'=' {
			a := w.value(children[0])
			b := w.value(children[1])
			if a.width == 0 && b.width == 0 {
				return w.repair(children[1], (a.low == 1) == wanted)
					|| w.repair(children[0], (b.low == 1) == wanted)
			}
			if wanted { return w.assign(children[0], b) || w.assign(children[1], a) }
			one := Word{ width: a.width, low: 1 }
			return w.assign(children[0], b.add(one)) || w.assign(children[1], a.add(one))
		}
		'bvult', 'bvslt', 'bvule', 'bvsle' {
			return if wanted {
				w.order(children[0], children[1], node.op.ends_with('t'), node.op[2] == `s`)
			} else {
				w.order(children[1], children[0], !node.op.ends_with('t'), node.op[2] == `s`)
			}
		}
		'bvugt', 'bvsgt', 'bvuge', 'bvsge' {
			return if wanted {
				w.order(children[1], children[0], node.op.ends_with('t'), node.op[2] == `s`)
			} else {
				w.order(children[0], children[1], !node.op.ends_with('t'), node.op[2] == `s`)
			}
		}
		else {
			w.values['#${index}'] = truth(wanted)
			return true
		}
	}
}

fn (mut w Witness) repair_any(children []int, wanted bool) bool {
	for i in 0 .. children.len {
		child := children[if w.backwards { children.len - 1 - i } else { i }]
		if w.repair(child, wanted) { return true }
	}
	return false
}

// order gives a value to one of two terms so that the first is below the second.
fn (mut w Witness) order(low int, high int, strict bool, signed bool) bool {
	a := w.value(low)
	b := w.value(high)
	gap := Word{ width: a.width, low: u64(strict) }
	// A loop that has ended often leaves its index equal to the bound.
	distances := if strict || w.backwards {
		[witness_slack, 64, gap.low]
	} else {
		[u64(0), 64, witness_slack]
	}
	for distance in distances {
		raised := a.add(masked_word(a.width, 0, distance))
		if a.below(raised, signed) || distance == 0 {
			if w.assign(high, raised) { return true }
		}
	}
	lowered := b.add(gap.negated())
	return (lowered.below(b, signed) || !strict) && w.assign(low, lowered)
}

// assign changes a value so that a term gets the value `wanted`.
fn (mut w Witness) assign(index int, wanted Word) bool {
	if !w.starts('${index}=${wanted.high}:${wanted.low}') { return false }
	if w.depth > max_witness_depth { return false }
	w.depth++
	defer { w.depth-- }
	node := w.nodes[index]
	children := node.children
	if children.len == 0 {
		if node.op.starts_with('(_ bv') { return false }
		body := w.body(node.op)
		if body >= 0 { return w.assign(body, wanted) }
		w.values[node.op] = wanted
		return true
	}
	// A 32-bit slice length takes the low bits of a 64-bit difference.
	// Try zero for the discarded bits and check the full condition as usual.
	if node.op == 'extract' && node.second == 0 {
		inner := w.value(children[0])
		return w.assign(children[0], wanted.extended(inner.width, false))
	}
	match node.op {
		'ite' {
			// A loop bound may select a literal length or an input length.
			// If the active arm is fixed, try the other arm and its guard.
			taken := w.holds(children[0])
			if w.assign(if taken { children[1] } else { children[2] }, wanted) { return true }
			return w.assign(if taken { children[2] } else { children[1] }, wanted)
				&& w.repair(children[0], !taken)
		}
		'select' {
			stored, name, _ := w.cell(children[0], w.value(children[1]))
			if stored >= 0 { return w.assign(stored, wanted) }
			w.values[name] = wanted
			return true
		}
		'bvadd' {
			a := w.value(children[0])
			b := w.value(children[1])
			return w.assign(children[0], wanted.add(b.negated()))
				|| w.assign(children[1], wanted.add(a.negated()))
		}
		'bvsub' {
			a := w.value(children[0])
			b := w.value(children[1])
			return w.assign(children[0], wanted.add(b))
				|| w.assign(children[1], a.add(wanted.negated()))
		}
		'bvneg' {
			return w.assign(children[0], wanted.negated())
		}
		'zero_extend', 'sign_extend' {
			inner := w.value(children[0])
			narrow := masked_word(inner.width, wanted.high, wanted.low)
			return narrow.extended(wanted.width, node.op == 'sign_extend').equals(wanted)
				&& w.assign(children[0], narrow)
		}
		'bvlshr' {
			by := w.value(children[1]).low
			if wanted.width > 64 || by >= u64(wanted.width) { return false }
			moved := masked_word(wanted.width, 0, wanted.low << by)
			return moved.low >> by == wanted.low && w.assign(children[0], moved)
		}
		'bvmul', 'bvsdiv', 'bvudiv' {
			by := w.value(children[1])
			if wanted.width > 64 || by.low == 0 || by.is_negative() || wanted.is_negative() {
				return false
			}
			if node.op == 'bvmul' {
				return wanted.low % by.low == 0
					&& w.assign(children[0], masked_word(wanted.width, 0, wanted.low / by.low))
			}
			high, low := bits.mul_64(wanted.low, by.low)
			product := masked_word(wanted.width, 0, low)
			return high == 0 && product.low == low && !product.is_negative()
				&& w.assign(children[0], product)
		}
		else {
			if '#${index}' in w.values || node.op in ['concat', 'extract'] {
				w.values['#${index}'] = wanted
				return true
			}
			return false
		}
	}
}

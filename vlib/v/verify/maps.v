module verify

import v.flat

// A finite write history handles symbolic keys without quantifiers. Each
// branch appends to the same prefix, guarded by the path of the write.
struct MapEntry {
	key  string
	term string
	path string
}

const max_map_entries = 64

// unmodeled_map_literal translates the literal of a map with other keys or
// values, such as `map[string]string{}`. Nothing is known about its entries.
fn (mut g Generator) unmodeled_map_literal(node &flat.Node, name string, mut state State) !Value {
	file, _ := g.node_source(node)
	if g.in_contract || g.checked_type(g.modules[file], name, true) {
		return g.failure(node, 'unsupported map initializer')
	}
	return Value{
		...g.unmodeled_entries(node, mut state)!
		type_name: g.type_name_in(g.modules[file], name)
	}
}

fn (mut g Generator) map_literal(node &flat.Node, mut state State) !Value {
	if node.children_count % 2 != 0 || g.constant_stack.len > 0 {
		return g.failure(node, 'unsupported map initializer')
	}
	mut key_type := Scalar.integer
	mut element := Scalar.integer
	name := node.value_text()
	if g.opaque_maps && !g.in_contract && (name != '' || node.children_count > 0) {
		return if name != '' {
			g.unmodeled_map_literal(node, name, mut state)
		} else {
			g.unmodeled_entries(node, mut state)
		}
	}
	if name.starts_with('map[string]') && g.has_variable_keys(node) {
		return g.unmodeled_map_literal(node, name, mut state)
	}
	if name != '' {
		if !name.starts_with('map[') || !name.contains(']') {
			return g.failure(node, 'invalid map type')
		}
		key_type = g.scalar(node, name[4..].all_before(']')) or { Scalar.void }
		element = g.scalar(node, name.all_after(']')) or { Scalar.void }
		if key_type !in [.integer, .text] || (!element.is_integer() && element != .boolean) {
			return g.unmodeled_map_literal(node, name, mut state)
		}
	} else if node.children_count == 0 {
		if g.in_contract { return g.failure(node, 'map requires a key and element type') }
		// `{}` takes the type of the place that receives it.
		return Value{ typ: .opaque }
	} else if g.a.child_node(node, 0).kind == .string_literal {
		key_type = .text
	}
	if key_type !in [.integer, .text] || (!element.is_integer() && element != .boolean) {
		return g.failure(node, 'expected int or literal string keys and scalar values')
	}
	children := g.a.children_of(node)
	if children.any(g.can_change(it)) && children.any(g.builds_container(it)) {
		return g.unmodeled_entries(node, mut state)
	}
	start := g.checkpoint(state)
	if name == '' {
		// The first entry gives the type of the map.
		first_key := g.a.child(node, 0)
		key_known := key_type == .text || g.expression(first_key, mut state)!.typ == .integer
		first := g.expression(g.a.child(node, 1), mut state)!
		if !key_known || (!first.typ.is_integer() && first.typ != .boolean) {
			if g.in_contract || g.declares_checked_types() {
				return g.failure(node, 'map values must be scalar')
			}
			g.escape_value(first, state)
			g.restore(start, mut state)
			return g.unmodeled_entries(node, mut state)
		}
		element = first.typ
		g.restore(start, mut state)
	}
	mut table := Value{ typ: .dictionary, key_type: key_type, element_type: element, length: '(_ bv0 ${g.word_bits})' }
	for i := 0; i < node.children_count; i += 2 {
		key := g.map_key(key_type, g.a.child(node, i), mut state)!
		value := g.expression(g.a.child(node, i + 1), mut state)!
		table = g.map_store(node, table, key, value, state.path)!
	}
	return table
}

// unmodeled_entries evaluates the keys and values of a map literal and returns a map
// of a type that is not known here.
fn (mut g Generator) unmodeled_entries(node &flat.Node, mut state State) !Value {
	children := g.a.children_of(node)
	if children.any(g.can_change(it)) {
		// The entries are evaluated in any order.
		active := true
		mut marks := [g.order_mark(active, state)]
		for id in children {
			g.forget_value(id, mut state)!
			marks << g.order_mark(active, state)
			restart_operand(marks, mut state)
		}
		g.join_operands(children, marks, mut state)
		g.check_operand_goals(children, marks, state)!
	} else {
		for id in children { g.forget_value(id, mut state)! }
	}
	return Value{ typ: .opaque, type_name: 'map[]' }
}

// has_variable_keys reports whether the function looks up a string key that is no
// literal in the map that the declaration of the literal `node` names.
fn (g &Generator) has_variable_keys(node &flat.Node) bool {
	function := g.functions[g.function_name] or { return false }
	name := g.declared_name(function.node, node) or { return false }
	return g.uses_variable_key(function.node, name)
}

fn (g &Generator) declared_name(id flat.NodeId, value &flat.Node) ?string {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return none }
	node := g.a.node(id)
	if node.kind == .decl_assign && node.children_count == 2
		&& voidptr(g.a.child_node(node, 1)) == voidptr(value) {
		return g.a.child_node(node, 0).value
	}
	for child in g.a.children_of(node) {
		if found := g.declared_name(child, value) { return found }
	}
	return none
}

fn (g &Generator) uses_variable_key(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.index, .in_expr] && node.children_count == 2 {
		owner := g.a.child_node(node, if node.kind == .index { 0 } else { 1 })
		key := g.a.child_node(node, if node.kind == .index { 1 } else { 0 })
		if owner.kind == .ident && owner.value == name && key.kind != .string_literal {
			return true
		}
	}
	return g.a.children_of(node).any(g.uses_variable_key(it, name))
}

fn (mut g Generator) map_key(typ Scalar, id flat.NodeId, mut state State) !string {
	node := g.a.node(id)
	if typ == .text {
		if node.kind != .string_literal || g.source_text(node).contains('\\')
			|| (!g.source_text(node).starts_with("'") && !g.source_text(node).starts_with('"')) {
			g.map_overflow = true
			return g.failure(node, 'expected an unescaped literal string key')
		}
		return node.value
	}
	value := g.expression(id, mut state)!
	if value.typ != .integer { return g.failure(node, 'expected an int key') }
	return value.term
}

fn (mut g Generator) map_find(table Value, key string) Value {
	mut found := 'false'
	mut term := g.absent(table.element_type).term
	for entry in table.entries {
		equal := if table.key_type == .text {
			(key == entry.key).str()
		} else {
			'(= ${entry.key} ${key})'
		}
		active := g.path_and(entry.path, equal)
		found = g.path_or(found, active)
		term = '(ite ${active} ${entry.term} ${term})'
	}
	return Value{ typ: table.element_type, term: term, present: found }
}

// map_lookup finds the key `id` in the map `owner`, whose value was `table` before the key
// was evaluated.
fn (mut g Generator) map_lookup(owner flat.NodeId, table Value, id flat.NodeId, mut state State) !Value {
	key := g.map_key(table.key_type, id, mut state)!
	mut current := table
	name := g.a.node(g.unwrap_value(owner))
	if name.kind == .ident {
		// The key can change the map, as in `m[f() or { m[8] = 1 8 }]`.
		if binding := state.bindings[name.value] {
			if binding.value.typ == .dictionary { current = binding.value }
		}
	}
	found := g.map_find(current, key)
	// Share nested lookups when keys or values depend on earlier reads.
	payload := g.define(found.term, found.typ)
	return Value{ ...payload, present: found.present }
}

fn (mut g Generator) map_contains(node &flat.Node, mut state State) !Value {
	if node.children_count != 2 { return g.failure(node, 'expected a map membership test') }
	if g.a.child_node(node, 1).kind == .array_literal {
		return g.literal_membership(node, mut state)
	}
	if items := g.searchable_records(g.a.child_node(node, 1), g.a.child(node, 0), state) {
		return g.search_records(node, items, g.a.child(node, 0), 'contains', mut state)
	}
	// Membership in an unmodeled map or array is a fresh Boolean; the key is
	// still checked.
	if owner := g.opaque_operand(g.a.child(node, 1), state) {
		if container_kind(owner.type_name) in ['array', 'map'] {
			key := g.a.child(node, 0)
			g.forget_value(key, mut state)!
			result := g.fresh_scalar(g.source_text(node), .boolean)
			// Comparing elements of other types can call an `==` overload.
			text := container_text(owner.type_name)
			element := if text.starts_with('map[') {
				text.all_after('map[').all_before(']')
			} else {
				text.all_after(']')
			}
			if element !in snapshot_element_names && element != 'string' {
				g.unseen_effect(node, true, mut state)!
			}
			return result
		}
	}
	owner := g.a.child_node(node, 1)
	local_map := owner.kind == .ident
		&& (state.bindings[owner.value] or { Binding{} }).value.typ == .dictionary
	if !local_map {
		writes := g.memory_writes
		operands := [g.a.child(node, 0), g.a.child(node, 1)]
		active := g.can_change(operands[1]) || g.search_key_can_change(operands[0], state)
		mut marks := [g.order_mark(active, state)]
		needle := g.forgotten_value(operands[0], mut state)!
		if active {
			marks << g.order_mark(true, state)
			restart_operand(marks, mut state)
		}
		values := g.expression(operands[1], mut state)!
		if active {
			marks << g.order_mark(true, state)
			g.join_operands(operands, marks, mut state)
			g.check_operand_goals(operands, marks, state)!
		}
		if values.typ != .array && (values.typ != .opaque || values.pointer) {
			return g.failure(node, 'expected a local map')
		}
		if values.typ == .opaque || (values.element_type == .opaque
			&& element_type_name(values.type_name) != 'string') {
			g.unseen_effect(node, true, mut state)!
		} else if !active && writes == g.memory_writes && !g.numbers_overload(.eq) {
			if matched := g.array_search(node, owner, operands[0], needle, values, 'contains', state) {
				return matched
			}
		}
		return g.fresh_scalar(g.source_text(node), .boolean)
	}
	table := g.expression(g.a.child(node, 1), mut state)!
	if table.typ != .dictionary { return g.failure(node, 'expected a local map') }
	value := g.map_lookup(g.a.child(node, 1), table, g.a.child(node, 0), mut state)!
	return Value{ typ: .boolean, term: value.present }
}

fn (mut g Generator) map_store(node &flat.Node, table Value, key string, value Value, path string) !Value {
	if table.entries.len >= max_map_entries {
		g.map_overflow = true
		return g.failure(node, 'map write budget exceeded')
	}
	payload := g.convert_value(node, value, table.element_type, '')!
	exists := g.map_find(table, key).present
	length := g.define('(ite ${exists} ${table.length} (bvadd ${table.length} (_ bv1 ${g.word_bits})))', .integer)
	mut entries := table.entries.clone()
	entries << MapEntry{ key: key, term: payload.term, path: path }
	return Value{ ...table, entries: entries, length: length.term }
}

fn (mut g Generator) map_assignment(node &flat.Node, mut state State) ! {
	if node.children_count != 2 || node.value != '' || node.op != .assign {
		return g.failure(node, 'unsupported indexed assignment')
	}
	index := g.a.child_node(node, 0)
	if index.kind != .index || index.children_count != 2 || index.op != .none || index.value != '' {
		return g.failure(node, 'expected a map index')
	}
	owner := g.a.child_node(index, 0)
	binding := state.bindings[owner.value] or { return g.failure(owner, 'unknown map') }
	if owner.kind != .ident || !binding.is_mut || binding.value.typ != .dictionary {
		return g.failure(node, 'expected a mutable local map')
	}
	before := state.path
	key := g.map_key(binding.value.key_type, g.a.child(index, 1), mut state)!
	keyed := state.path
	split := g.can_change(g.a.child(index, 1))
	if split { state.path = before }
	rhs_id := g.a.child(node, 1)
	active := g.can_change(rhs_id)
	mark := g.order_mark(active, state)
	rhs := g.expression(rhs_id, mut state)!
	if split { state.path = g.path_and(keyed, state.path) }
	if active { g.check_order(g.a.child(index, 1), g.effects_since(mark, state), state)! }
	// The key and the value can write to the map before this store.
	current := state.bindings[owner.value].value
	if current.typ != .dictionary { return g.failure(node, 'expected a mutable local map') }
	updated := g.map_store(node, current, key, rhs, state.path)!
	state.bindings[owner.value] = Binding{ is_mut: true, value: updated }
}

fn (mut g Generator) merge_map(node &flat.Node, condition string, original Value, left Value, right Value) !Value {
	if left.length == right.length { return left }
	// The states can part before `original`, which is one of them where jumps join.
	mut common := 0
	for common < left.entries.len && common < right.entries.len
		&& left.entries[common] == right.entries[common] {
		common++
	}
	mut entries := left.entries[..common].clone()
	for entry in left.entries[common..] {
		entries << MapEntry{ ...entry, path: g.path_and(condition, entry.path) }
	}
	for entry in right.entries[common..] {
		entries << MapEntry{ ...entry, path: g.path_and(negate(condition), entry.path) }
	}
	if entries.len > max_map_entries {
		g.map_overflow = true
		return g.failure(node, 'map write budget exceeded')
	}
	length := g.define('(ite ${condition} ${left.length} ${right.length})', .integer)
	return Value{ ...original, entries: entries, length: length.term }
}

// Each immutable array term has a possible first occurrence for every key.
// A last occurrence also depends on the logical length of the array.
struct ArraySearch {
	element Scalar
	symbol  string
	slot    int
	length  string // empty for a forward search
}

struct ArrayCell {
	array      string
	index      string
	slot       int
	definition string
}

// A loop or defer translation can discard declarations and reuse their slots.
fn (g &Generator) live_array_search(id string) ?ArraySearch {
	search := g.array_searches[id] or { return none }
	if search.slot >= g.definitions.len
		|| !g.definitions[search.slot].starts_with('(declare-fun ${search.symbol} ') {
		return none
	}
	return search
}

// Measure from the end for last_index. With zero offsets the loop expansion
// search can try a uniform array whose matches span the whole length.
fn (search ArraySearch) position(key string, bits int) string {
	// SMT functions distinguish the signs of zero, while V compares them equal.
	arg := if search.element.is_float() {
		'(ite (fp.isZero ${key}) (_ +zero ${search.element.fp_format()}) ${key})'
	} else {
		key
	}
	offset := '(${search.symbol} ${arg})'
	if search.length == '' { return offset }
	return '(bvsub (bvsub ${search.length} (_ bv1 ${bits})) ${offset})'
}

fn (element Scalar) search_equal(left string, right string) string {
	op := if element.is_float() { 'fp.eq' } else { '=' }
	return '(${op} ${left} ${right})'
}

// An observed cell bounds the first match from above and the last from below.
// Only indices inside the current length can constrain the last match.
fn (mut g Generator) link_array_cell(search ArraySearch, array string, index string) {
	cell := '(select ${array} ${index})'
	position := search.position(cell, g.word_bits)
	if search.length != '' {
		g.definitions << '(assert (=> (bvult ${index} ${search.length}) (bvule ${index} ${position})))'
		return
	}
	// The first cell's own first occurrence can only be zero. For NaN
	// the position is unused, so choosing zero is also valid.
	if index == g.zero_term(.integer) {
		g.definitions << '(assert (= ${position} ${index}))'
		return
	}
	equal := search.element.search_equal('(select ${array} ${position})', cell)
	match_cell := '(and (bvule ${position} ${index}) ${equal})'
	// A NaN cell cannot witness a match, even for a search for itself.
	if search.element.is_float() {
		g.definitions << '(assert (=> (not (fp.isNaN ${cell})) ${match_cell}))'
	} else {
		g.definitions << '(assert ${match_cell})'
	}
}

// Missing a cell before the first search only loses precision.
const max_array_cells = 256

// Record immediately after defining the read or store. Its definition
// identifies the index as live even after speculative loop translation.
fn (mut g Generator) record_array_cell(array string, index string) {
	slot := g.definitions.len - 1
	if search := g.live_array_search(array) {
		g.link_array_cell(search, array, index)
		if last := g.live_array_search('last ${array}') {
			g.link_array_cell(last, array, index)
			return
		}
	}
	// A later last_index also needs the cells seen after a forward search.
	if g.array_cells.len < max_array_cells {
		g.array_cells << ArrayCell{
			array:      array
			index:      index
			slot:       slot
			definition: g.definitions[slot]
		}
	}
}

fn (mut g Generator) array_search_function(values Value, last bool) ArraySearch {
	id := if last { 'last ${values.term}' } else { values.term }
	length := if last { values.length } else { '' }
	if search := g.live_array_search(id) {
		if search.length == length { return search }
	}
	symbol := 'find${g.next_symbol}'
	g.next_symbol++
	search := ArraySearch{ element: values.element_type, symbol: symbol, slot: g.definitions.len, length: length }
	g.array_searches[id] = search
	g.definitions << '(declare-fun ${symbol} (${g.sort(values.element_type)}) ${g.sort(.integer)})'
	// Include the corresponding end of a nonempty uniform array.
	end := if last { '(bvsub ${length} (_ bv1 ${g.word_bits}))' } else { g.zero_term(.integer) }
	g.link_array_cell(search, values.term, end)
	for cell in g.array_cells {
		if cell.array == values.term && cell.slot < g.definitions.len
			&& g.definitions[cell.slot] == cell.definition {
			g.link_array_cell(search, values.term, cell.index)
		}
	}
	return search
}

// can_change conservatively counts even an unrelated overload (such as
// string addition). Only exempt arithmetic on known numbers, checking
// inside casts too, since their operands can have effects.
fn (g &Generator) search_key_can_change(id flat.NodeId, state State) bool {
	return g.can_change(id) && !g.builtin_search_number(id, state)
}

fn (g &Generator) builtin_search_number(id flat.NodeId, state State) bool {
	node := g.a.node(id)
	return match node.kind {
		.ident, .int_literal, .float_literal { g.is_known_number(id, state) }
		.index { g.float_search_index(node, state) }
		.selector { g.float_search_field(node, state) }
		.cast_expr {
			node.value_text() in ['f32', 'f64'] && node.children_count == 1
				&& g.builtin_search_number(g.a.child(node, 0), state)
		}
		.paren, .prefix, .infix {
			(node.kind == .paren || (node.op in [.plus, .minus, .mul, .div]
				&& !g.numbers_overload(node.op)))
				&& g.a.children_of(node).all(g.builtin_search_number(it, state))
		}
		else { false }
	}
}

// A field selected from a named struct stays inline, like a local.
fn (g &Generator) float_search_field(node &flat.Node, state State) bool {
	if node.kind != .selector || node.children_count != 1 { return false }
	owner := g.record_path(g.a.child(node, 0), state) or { return false }
	field := g.structs[owner.record_name][node.value] or { return false }
	return owner.interface_name == '' && field.typ.is_float()
}

// Limit indexed search keys to named arrays and subscripts whose lowering
// is known. Check the subscript for calls and overloaded arithmetic too.
fn (g &Generator) float_search_index(node &flat.Node, state State) bool {
	if node.kind != .index || node.children_count != 2 || node.op != .none || node.value != '' {
		return false
	}
	base := g.a.child_node(node, 0)
	if base.kind != .ident { return false }
	binding := state.bindings[base.value] or { return false }
	index := g.a.child(node, 1)
	return binding.value.typ == .array && binding.value.element_type.is_float()
		&& g.a.node(index).kind in [.ident, .int_literal, .paren, .infix]
		&& g.builtin_search_number(index, state)
}

fn (mut g Generator) float_search_key(node &flat.Node, owner &flat.Node, id flat.NodeId, needle Value, element Scalar, state State) ?Value {
	if needle.unknown_literal { return none }
	if needle.typ.is_integer() {
		return g.integer_as_float(needle, element)
	}
	if !needle.typ.is_float() { return none }
	key := g.coerce(node, needle, element, false) or { return none }
	if needle.typ != .float64 || element != .float32 {
		return key
	}
	// A decimal literal takes the element type, including under unary minus.
	mut inner := g.a.node(id)
	wrapped := inner.kind in [.paren, .prefix]
	for inner.kind == .paren || (inner.kind == .prefix && inner.op in [.plus, .minus]) {
		inner = g.a.child_node(inner, 0)
	}
	if inner.kind == .float_literal { return key }
	if owner.kind != .ident { return none }
	// stable_membership_needle stores arithmetic, parentheses and unary
	// signs in an element-typed temporary. Round the completed expression.
	if inner.kind == .infix && inner.op in [.plus, .minus, .mul, .div] {
		return key
	}
	if g.float_search_index(inner, state) {
		// is_stable_expr_for_reuse leaves b[i] inline, but a computed
		// subscript makes V store the whole read in an f32 temporary.
		if g.a.child_node(inner, 1).kind in [.paren, .infix] {
			return key
		}
	} else if inner.kind == .cast_expr && inner.value_text() == 'f64' && inner.children_count == 1 {
		arg := g.a.child_node(inner, 0)
		if arg.kind !in [.ident, .float_literal, .int_literal] && !g.float_search_index(arg, state)
			&& !g.float_search_field(arg, state) {
			return none
		}
	} else if (inner.kind != .ident || inner.value !in state.bindings)
		&& !g.float_search_field(inner, state) {
		return none
	}
	if wrapped { return key }
	// A direct read or an explicit f64 cast stays wide.
	// An f64 outside the f32 value set cannot match any element. Use NaN
	// as the search key in that case, since IEEE equality always rejects it.
	wide := g.coerce(node, key, .float64, true) or { return none }
	exact := '(fp.eq ${needle.term} ${wide.term})'
	return g.define('(ite ${exact} ${key.term} (_ NaN 8 24))', .float32)
}

// All searches agree on presence. A successful last_index must also point
// to the key and cannot precede the first match.
fn (mut g Generator) symbolic_array_search(node &flat.Node, key string, values Value, method string) Value {
	first := g.array_search_function(values, false).position(key, g.word_bits)
	element := g.read_named_element('', values, first)
	equal := values.element_type.search_equal(element.term, key)
	found := g.define('(and (bvult ${first} ${values.length}) ${equal})', .boolean)
	mut result := found
	if method != 'contains' {
		mut index := first
		if method == 'last_index' {
			index = g.array_search_function(values, true).position(key, g.word_bits)
			last := g.read_named_element('', values, index)
			last_equal := values.element_type.search_equal(last.term, key)
			valid := '(and (bvule ${first} ${index}) (bvult ${index} ${values.length}) ${last_equal})'
			g.definitions << '(assert (=> ${found.term} ${valid}))'
		}
		result = g.define('(ite ${found.term} ${index} (bvnot (_ bv0 ${g.word_bits})))', .integer)
	}
	g.inputs << Input{ name: g.source_text(node), symbol: result.term, type_name: result.typ.name() }
	return result
}

// Expand short searches. A branch can select a shorter array, so only cells
// below the current length participate in the search.
fn (mut g Generator) array_search(node &flat.Node, owner &flat.Node, needle_id flat.NodeId, needle Value, values Value, method string, state State) ?Value {
	if needle.promoted || needle.term == '' { return none }
	if !values.element_type.is_float() && (!values.element_type.is_scalar() || !needle.typ.is_scalar()) {
		return none
	}
	bound := g.sequence_bound(values)
	if bound == 0 {
		if method == 'contains' { return Value{ typ: .boolean, term: 'false' } }
		return g.define('(bvnot (_ bv0 ${g.word_bits}))', .integer)
	}
	key := if values.element_type.is_float() {
		g.float_search_key(node, owner, needle_id, needle, values.element_type, state)?
	} else {
		g.coerce(node, needle, values.element_type, true) or { return none }
	}
	if bound < 0 || bound > max_copied_elements {
		return g.symbolic_array_search(node, key.term, values, method)
	}
	exact := constant_length(values.length) == bound
	name := g.source_text(owner)
	mut matches := []string{cap: bound}
	for i in 0 .. bound {
		index := '(_ bv${i} ${g.word_bits})'
		// Never print a possibly absent cell as a counterexample input.
		label := if exact { '${name}[${i}]' } else { '' }
		element := g.read_named_element(label, values, index)
		equal := values.element_type.search_equal(element.term, key.term)
		matches << if exact { equal } else { '(and (bvult ${index} ${values.length}) ${equal})' }
	}
	if method == 'contains' {
		return g.define('(or ${matches.join(' ')})', .boolean)
	}
	// The outermost matching branch wins.
	mut result := '(bvnot (_ bv0 ${g.word_bits}))'
	for offset in 0 .. bound {
		i := if method == 'index' { bound - 1 - offset } else { offset }
		result = '(ite ${matches[i]} (_ bv${i} ${g.word_bits}) ${result})'
	}
	return g.define(result, .integer)
}

// Only use snapshots of immutable local arrays whose storage has not escaped.
// An opaque element write can preserve the length and buffer identity.
fn (g &Generator) searchable_records(owner &flat.Node, key flat.NodeId, state State) ?[]Value {
	if g.record_arrays.len == 0 || owner.kind != .ident || owner.children_count != 0
		|| g.escaped[owner.value] {
		return none
	}
	binding := state.bindings[owner.value] or { return none }
	array := binding.value
	if binding.is_mut || array.typ != .array || array.alias_name != '' || g.escaped_terms[array.term] {
		return none
	}
	items := g.record_arrays['${owner.value} ${array.term}'] or { return none }
	if constant_length(array.length) != items.len || !g.stable_record_operand(key) { return none }
	return items
}

// Named arrays compare the element on the left. Membership visits every
// element, while index and last_index bypass comparisons after a match.
fn (mut g Generator) search_records(node &flat.Node, items []Value, key flat.NodeId, method string, mut state State) !Value {
	record := items[0].record_name
	target := '${record}.=='
	writes := g.memory_writes
	needle := g.forgotten_value(key, mut state)!
	overloaded := target in g.signatures
	mut known := writes == g.memory_writes && needle.typ == .record
		&& needle.record_name == record && needle.interface_name == ''
	fields := if overloaded {
		known = known && g.can_inline_equality(record) && g.inline_steps_left >= items.len
		[]RecordLeaf{}
	} else {
		g.comparison_fields(record, '', 0) or {
			known = false
			[]RecordLeaf{}
		}
	}
	if !known || !g.can_compare_fields(fields, items.len) {
		g.unseen_effect(node, true, mut state)!
		return g.fresh_scalar(g.source_text(node), if method == 'contains' {
			Scalar.boolean
		} else {
			Scalar.integer
		})
	}
	mut matched := 'false'
	mut result := '(bvnot (_ bv0 ${g.word_bits}))'
	for offset in 0 .. items.len {
		i := if method == 'last_index' { items.len - 1 - offset } else { offset }
		before := state.path
		if method != 'contains' { state.path = g.path_and(before, negate(matched)) }
		same := if overloaded {
			g.inline_operator(g.functions[target], .eq, items[i], needle, mut state)!
		} else {
			g.compare_fields(node, .eq, items[i], needle, fields, mut state)!
		}
		if method != 'contains' {
			state.path = g.path_or(g.path_and(before, matched), state.path)
			first := g.path_and(negate(matched), same.term)
			result = g.define('(ite ${first} (_ bv${i} ${g.word_bits}) ${result})', .integer).term
		}
		matched = g.path_or(matched, same.term)
	}
	if method == 'contains' { return Value{ typ: .boolean, term: matched } }
	return Value{ typ: .integer, term: result }
}

// Struct literals can have effectful defaults. Allow explicit construction
// here and check for unseen writes during evaluation as well.
fn (g &Generator) stable_record_operand(id flat.NodeId) bool {
	node := g.a.node(id)
	if node.kind in [.struct_init, .assoc, .field_init, .paren]
		|| (node.kind == .postfix && node.op == .not && node.children_count == 1
			&& g.a.child_node(node, 0).kind == .array_literal) {
		return g.a.children_of(node).all(g.stable_record_operand(it))
	}
	return !g.can_change(id)
}

fn (mut g Generator) record_literal_membership(node &flat.Node, needle Value, mut state State) !Value {
	entry := state.path
	mut matched := 'false'
	for id in g.a.children_of(g.a.child_node(node, 1)) {
		if !g.stable_record_operand(id) {
			return g.failure(node, 'struct membership with effectful elements is unsupported')
		}
		// Lowering can hoist struct temporaries ahead of the entire chain.
		// Check every initializer on entry, even after a guaranteed match.
		mut item := State{ bindings: state.bindings.clone(), path: entry }
		writes := g.memory_writes
		element := g.expression(id, mut item)!
		if writes != g.memory_writes || element.typ != .record || element.record_name != needle.record_name
			|| element.interface_name != '' {
			return g.failure(node, 'expected a side-effect-free element of the same struct type')
		}
		// Only the comparison is guaranteed to short-circuit. Keep facts
		// about this element conditional on reaching its comparison.
		item.path = g.path_and(item.path, g.path_and(state.path, negate(matched)))
		// A checked overload can contain a panic. Only unseen effects
		// would make it unsafe to discard the temporary bindings.
		effects := g.memory_effects
		equal := g.binary(node, .eq, needle, element, mut item)!
		if effects != g.memory_effects {
			return g.failure(node, 'struct membership requires a side-effect-free comparison')
		}
		state.path = g.path_and(state.path, g.path_or(matched, item.path))
		matched = g.path_or(matched, equal.term)
	}
	return Value{ typ: .boolean, term: matched }
}

// literal_membership translates `x in [a, b, c]` as `x == a || x == b || x == c`.
// An enum shorthand such as `.ok` takes `x`'s enum.
fn (mut g Generator) literal_membership(node &flat.Node, mut state State) !Value {
	needle_id := g.a.child(node, 0)
	active := g.can_change(needle_id)
	before := g.order_mark(active, state)
	writes := g.memory_writes
	needle := g.expression(needle_id, mut state)!
	if needle.typ == .record {
		if needle.interface_name != '' || writes != g.memory_writes || !g.stable_record_operand(needle_id) {
			return g.failure(node, 'expected a side-effect-free struct value for membership')
		}
		return g.record_literal_membership(node, needle, mut state)
	}
	if active {
		effects := g.effects_since(before, state)
		for id in g.a.children_of(g.a.child_node(node, 1)) { g.check_order(id, effects, state)! }
	}
	// `needs(n) in [10 / n]` can evaluate an element first.
	established := state.path
	if active { state.path = before.path }
	literal := g.a.child_node(node, 1)
	if needle.typ == .opaque && !g.in_contract && g.constant_stack.len == 0
		&& !g.a.children_of(literal).any(g.can_change(it)) {
		// Comparisons of an unmodeled value, which can be operator overloads.
		for id in g.a.children_of(literal) {
			mut element_state := State{ bindings: state.bindings.clone(), path: state.path }
			g.forget_value(id, mut element_state)!
		}
		if !is_plain_pointer(needle) && !g.computed_enums[needle.type_name] {
			g.unseen_effect(node, true, mut state)!
		}
		if active { state.path = g.path_and(established, state.path) }
		return g.fresh_scalar(g.source_text(node), .boolean)
	}
	if !needle.typ.is_scalar() && !needle.typ.is_float() && needle.typ !in [.text, .opaque] {
		return g.failure(node, 'membership in an array literal requires a scalar value')
	}
	if !g.in_contract && g.constant_stack.len == 0
		&& (needle.typ == .opaque || g.a.children_of(literal).any(g.can_change(it)
			&& !(needle.typ == .text && !g.moves_target(it)) && !g.is_c_flags(it, state))) {
		// Whether an element is evaluated, and what it equals, is not known.
		for id in g.a.children_of(literal) {
			reached := g.fresh_scalar(g.source_text(g.a.node(id)), .boolean).term
			mut yes := State{
				bindings: state.bindings.clone()
				path:     g.path_and(state.path, reached)
			}
			no := State{
				bindings: state.bindings.clone()
				path:     g.path_and(state.path, negate(reached))
			}
			g.forget_value(id, mut yes)!
			g.merge_states(node, reached, yes, no, mut state)!
		}
		if needle.typ == .opaque { g.unseen_effect(node, true, mut state)! }
		if active { state.path = g.path_and(established, state.path) }
		return g.fresh_scalar(g.source_text(node), .boolean)
	}
	mut matched := 'false'
	for id in g.a.children_of(literal) {
		// Strings are only joined by `+`, which nothing overloads for them.
		joins := needle.typ == .text && !g.moves_target(id)
		if g.can_change(id) && !joins && !g.is_c_flags(id, state) {
			return g.failure(node, 'membership in an array literal with calls is unsupported')
		}
		mut element_state := State{
			bindings: state.bindings.clone()
			path:     g.path_and(state.path, negate(matched))
		}
		element := g.expecting_enum(id, needle.enum_name, mut element_state)!
		equal := g.binary(node, .eq, needle, element, mut element_state)!
		// Facts of this element hold when it was evaluated.
		state.path = g.path_and(state.path, '(or ${matched} ${element_state.path})')
		matched = g.define('(or ${matched} ${equal.term})', .boolean).term
	}
	if active { state.path = g.path_and(established, state.path) }
	return Value{
		typ:  .boolean
		term: matched
	}
}

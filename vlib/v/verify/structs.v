module verify

import v.flat

struct StructField {
	typ    Scalar
	is_mut bool
	// Term of a literal default value; empty for the zero value.
	default_term string
	// Floating-point constants need definitions in the current function.
	float_default flat.NodeId = flat.empty_node
	// A nested struct field names its record; an array field has a fixed
	// length and scalar elements. `type_text` resolves nested structs.
	record_name  string
	element_type Scalar
	fixed_length int = -1
	type_text    string
	module_name  string
	enum_name    string
	// An opaque field with a default value is never a nested record.
	has_default bool
	// No write of its module makes the field negative: see `mark_nonnegative_fields`.
	nonnegative bool
}

// RecordLeaf names a stored component or a whole nested field compared
// by a custom equality operator. Its key includes the path, as in `inner.x`.
struct RecordLeaf {
	key   string
	field StructField
}

// Struct attributes that only affect allocation, layout, initialization syntax
// or warnings, never the values of fields.
const neutral_struct_attributes = ['heap', 'params', 'noinit', 'markused', 'deprecated',
	'deprecated_after', 'aligned', '_pack', 'minify']

// Register declarations before signatures, including types defined in later files.
// In partial mode an unavailable layout must not block unrelated functions.
fn (mut g Generator) collect_structs(strict bool, attributes map[int][]string) ! {
	mut seen := map[string]bool{}
	// Register aliases and sums before declarations that use them.
	for raw in g.a.file_node_ids {
		file := g.a.node(flat.NodeId(raw))
		for id in g.a.children_of(file) {
			node := g.a.node(id)
			if node.kind != .type_decl { continue }
			key := qualified_function(g.modules[file.value], node.value)
			if attributes[int(id)].any(attribute_name(it) == 'callconv') {
				// The checker indexes declarations under both names. Looking
				// up a main-module alias can see an imported attribute too.
				g.callconv_aliases[key] = true
				g.callconv_aliases[node.value] = true
			}
			if node.children_count == 0 && node.typ_text() != '' {
				g.aliases[key] = node.typ_text()
				g.alias_nodes[key] = id
				g.alias_short_names[node.value] = true
			} else if node.children_count > 0 {
				g.boxed_types[key] = if key in g.boxed_types { flat.empty_node } else { id }
			}
		}
	}
	// Enums come before structs too, so a field can have an enum type that is
	// declared later in the module.
	for raw in g.a.file_node_ids {
		file := g.a.node(flat.NodeId(raw))
		for id in g.a.children_of(file) {
			node := g.a.node(id)
			if node.kind == .enum_decl {
				g.collect_enum(node, qualified_function(g.modules[file.value], node.value))
			}
		}
	}
	for raw in g.a.file_node_ids {
		file := g.a.node(flat.NodeId(raw))
		for id in g.a.children_of(file) {
			node := g.a.node(id)
			if node.kind == .comptime_if { g.collect_nested_structs(id, g.modules[file.value]) }
			if node.kind !in [.struct_decl, .interface_decl] { continue }
			name := qualified_function(g.modules[file.value], node.value)
			for field_id in g.a.children_of(node) {
				field := g.a.node(field_id)
				if field.value in ['len', 'cap'] && field.typ_text() !in builtin_type_names {
					g.redefines_length = true
				}
			}
			// Union fields reinterpret each other's bytes and are never read.
			if node.kind == .struct_decl {
				if node.typ_text().split(',').contains('union') {
					if name in seen {
						g.union_nodes.delete(name)
						g.ambiguous_structs[name] = true
					} else {
						g.union_nodes[name] = id
					}
				} else if name in seen {
					g.struct_nodes.delete(name)
					g.ambiguous_structs[name] = true
				} else {
					g.struct_nodes[name] = id
				}
			}
			if name in seen || attributes[int(id)].any(attribute_name(it) !in neutral_struct_attributes) {
				if strict { return g.failure(node, 'duplicate or attributed struct') }
				seen[name] = true
				g.structs.delete(name)
				g.interfaces.delete(name)
				if name in g.boxed_types { g.boxed_types[name] = flat.empty_node }
				continue
			}
			seen[name] = true
			if node.kind == .interface_decl {
				// An empty interface can hold an array. This does not give it
				// a modeled record layout or make its payload available.
				if node.children_count == 0 && node.generic_params().len == 0 && node.typ_text() == '' {
					g.boxed_types[name] = if name in g.boxed_types { flat.empty_node } else { id }
				}
				g.collect_interface(node, name) or { if strict { return err } }
				continue
			}
			mut fields := g.struct_fields(node) or {
				if strict { return err }
				continue
			}
			for key, field in fields {
				if field.typ == .opaque {
					fields[key] = StructField{
						...field
						module_name: g.modules[file.value]
					}
				}
			}
			g.structs[name] = fields
		}
	}
	// Fields of struct types declared anywhere in the program are nested records.
	for name, fields in g.structs {
		if name in g.interfaces { continue }
		mut resolved := fields.clone()
		for key, field in fields {
			if field.typ != .opaque || field.type_text == '' || field.has_default { continue }
			record := g.record_type(g.a.node(g.struct_nodes[name]), field.type_text)
			if record in g.structs && record !in g.interfaces && record != name {
				resolved[key] = StructField{
					...field
					typ:         .record
					record_name: record
				}
			}
		}
		g.structs[name] = resolved
	}
}

// collect_nested_structs records types in a top-level `$if` without choosing a branch.
fn (mut g Generator) collect_nested_structs(id flat.NodeId, module_name string) {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return }
	node := g.a.node(id)
	if node.kind in [.type_decl, .interface_decl] {
		// An inactive branch can change whether the element holds an array.
		if node.kind == .type_decl && node.children_count == 0 {
			g.alias_short_names[node.value] = true
		}
		g.boxed_types[qualified_function(module_name, node.value)] = flat.empty_node
		return
	}
	if node.kind == .struct_decl {
		name := qualified_function(module_name, node.value)
		g.nested_structs[name] = true
		if g.a.children_of(node).any(g.a.node(it).kind != .field_decl) {
			// An invariant, which a literal would have to establish.
			g.ambiguous_structs[name] = true
		}
		return
	}
	for child in g.a.children_of(node) { g.collect_nested_structs(child, module_name) }
}

// record_leaves lists the stored components of a record in a fixed order.
// Opaque fields and nested structs that cannot be resolved have no leaves.
fn (g &Generator) record_leaves(record string, prefix string, depth int) []RecordLeaf {
	mut leaves := []RecordLeaf{}
	if depth > 8 { return leaves }
	if record !in g.structs { return leaves }
	layout := g.structs[record]
	mut keys := layout.keys()
	keys.sort()
	for key in keys {
		field := layout[key]
		match field.typ {
			.opaque {}
			.record {
				leaves << g.record_leaves(field.record_name, '${prefix}${key}.', depth + 1)
			}
			else {
				leaves << RecordLeaf{
					key:   '${prefix}${key}'
					field: field
				}
			}
		}
	}
	return leaves
}

// Built-in equality compares fields in declaration order, unlike the sorted
// storage leaves. A nested == compares its whole field and can short-circuit
// later calls. The compiler resolves aliases to their layout for this lookup.
fn (g &Generator) comparison_fields(record string, prefix string, depth int) ?[]RecordLeaf {
	if depth > 8 || record !in g.structs || record in g.interfaces
		|| record in g.ambiguous_structs || record in g.nested_structs {
		return none
	}
	// Strict generation collects functions without the project signature table.
	if '${record}.==' in g.functions || '${record}.==' in g.signatures { return none }
	mut fields := []RecordLeaf{}
	for name, field in g.structs[record] {
		key := prefix + name
		match field.typ {
			.opaque { return none }
			.record {
				if '${field.record_name}.==' !in g.signatures {
					fields << g.comparison_fields(field.record_name, '${key}.', depth + 1)?
					continue
				}
				// The full receiver must fit in the enclosing record's storage.
				if g.record_carries_pointers(field.record_name, depth + 1) { return none }
			}
			.array {
				if field.fixed_length < 0 || field.fixed_length > max_zero_elements { return none }
			}
			else {
				if field.enum_name != '' && '${field.enum_name}.==' in g.signatures { return none }
			}
		}
		fields << RecordLeaf{ key: key, field: field }
	}
	return fields
}

fn (g &Generator) can_inline_equality(record string) bool {
	name := '${record}.=='
	signature := g.signatures[name] or { return false }
	receiver := Value{ typ: .record, record_name: record }
	return !signature.ambiguous && !signature.has_requires && !g.takes_checked_type(signature)
		&& g.can_inline_operator(name, .eq, receiver)
}

// Check every implicit call before expanding any of them. If a body is
// unavailable or can affect shared memory the entire comparison stays abstract.
fn (g &Generator) can_compare_fields(fields []RecordLeaf, count int) bool {
	mut remaining := g.inline_steps_left
	for leaf in fields {
		if leaf.field.typ != .record { continue }
		if remaining < count || !g.can_inline_equality(leaf.field.record_name) { return false }
		remaining -= count
	}
	return true
}

// Compare only stored fields and in-bounds elements. Even a copy can compare
// unequal to the original when a floating-point component is NaN.
fn (mut g Generator) compare_fields(node &flat.Node, op flat.Op, left Value, right Value, fields []RecordLeaf, mut state State) !Value {
	mut equal := 'true'
	for leaf in fields {
		match leaf.field.typ {
			.record {
				// A mismatch bypasses the call, even if it would panic.
				skipped := g.path_and(state.path, negate(equal))
				state.path = g.path_and(state.path, equal)
				x := g.sub_record(left, leaf.key, leaf.field.record_name)
				y := g.sub_record(right, leaf.key, leaf.field.record_name)
				function := g.functions['${leaf.field.record_name}.==']
				same := g.inline_operator(function, .eq, x, y, mut state)!
				state.path = g.path_or(skipped, state.path)
				equal = g.path_and(equal, same.term)
			}
			.text {
				x := g.string_field(left, leaf.key)
				y := g.string_field(right, leaf.key)
				same := g.string_equality(node, .eq, x, y, -1, leaf.key)
				equal = g.path_and(equal, same.term)
			}
			.array {
				a := left.fields[leaf.key]
				b := right.fields[leaf.key]
				for i in 0 .. leaf.field.fixed_length {
					index := '(_ bv${i} ${g.word_bits})'
					same := leaf.field.element_type.search_equal('(select ${a} ${index})', '(select ${b} ${index})')
					equal = g.path_and(equal, same)
				}
			}
			else {
				same := leaf.field.typ.search_equal(left.fields[leaf.key], right.fields[leaf.key])
				equal = g.path_and(equal, same)
			}
		}
	}
	return g.define(if op == .eq { equal } else { negate(equal) }, .boolean)
}

fn (g &Generator) string_field(owner Value, key string) Value {
	return Value{
		typ:          .text
		element_type: .unsigned8
		fixed_length: -1
		term:         owner.fields[key]
		text_parts:   g.text_function_parts[owner.fields[key]]
		length:       owner.fields['${key}#len']
	}
}

// sub_record extracts the value of a nested struct field from a flat record.
fn (g &Generator) sub_record(owner Value, key string, record string) Value {
	mut fields := map[string]string{}
	for leaf in g.record_leaves(record, '', 0) {
		fields[leaf.key] = owner.fields['${key}.${leaf.key}']
		if leaf.field.typ == .text {
			fields['${leaf.key}#len'] = owner.fields['${key}.${leaf.key}#len']
		}
	}
	return Value{ typ: .record, record_name: record, fields: fields }
}

// A by-value record copy keeps the current array headers. For a nested
// source such as book.left, only copy lengths below that field.
fn (mut g Generator) copy_record_array_lengths(id flat.NodeId, prefix string, mut state State, mut lengths []ArrayFieldLength) {
	source := g.unwrap_value(id)
	node := g.a.node(source)
	if node.is_mut || node.kind !in [.ident, .selector] { return }
	root := g.cache_root(source) or { return }
	mut binding := state.bindings[root] or { return }
	if binding.value.typ != .record { return }
	mut path := ''
	if node.kind == .selector {
		key := g.field_key(source) or { return }
		path = key + '.'
	}
	if !g.has_current_array_lengths(root, binding) {
		// A parameter has no literal initializer. Bind the source lengths
		// on its first copy so a subsequent guard sees the same headers.
		if root !in g.entry_bindings || g.read_scope != '' || g.in_contract || g.constant_stack.len > 0 {
			return
		}
		mut fields := []ArrayFieldLength{}
		g.parameter_array_lengths(node, binding.value.record_name, root, '', 0, mut fields)
		if fields.len == 0 { return }
		g.snapshot_root(root, state)
		binding = Binding{ ...binding, array_lengths: fields, array_epoch: g.memory_epoch }
		state.bindings[root] = binding
	}
	for field in binding.array_lengths {
		if path != '' && !field.name.starts_with(path) { continue }
		lengths << ArrayFieldLength{ name: prefix + field.name[path.len..], length: field.length }
	}
}

// A guard before the copy may already have read a field. Reuse its
// length without carrying the source's element values to the copy.
fn (mut g Generator) parameter_array_lengths(node &flat.Node, record string, root string, prefix string, depth int, mut lengths []ArrayFieldLength) {
	if depth > 8 || record in g.interfaces || record !in g.structs { return }
	layout := g.structs[record]
	mut names := layout.keys()
	names.sort()
	for name in names {
		field := layout[name]
		if field.typ == .record {
			g.parameter_array_lengths(node, field.record_name, root, prefix + name + '.', depth + 1,
				mut lengths)
			continue
		}
		if field.typ != .opaque || !field.type_text.starts_with('[]') { continue }
		path := root + '.' + prefix + name
		type_name := g.type_name_in(field.module_name, field.type_text)
		key := g.path_read_key(node, type_name, path)
		length := if array := g.snapshots[key] {
			array.length
		} else {
			g.fresh_length(path + '.len')
		}
		lengths << ArrayFieldLength{ name: prefix + name, length: length }
	}
}

// store_zero_leaf stores the zero value, or the literal default, of a leaf.
fn (mut g Generator) store_zero_leaf(mut fields map[string]string, leaf RecordLeaf) {
	if leaf.field.typ == .text {
		g.uses_arrays = true
		fields[leaf.key] = g.fresh_array(.unsigned8)
		fields['${leaf.key}#len'] = '(_ bv0 ${g.word_bits})'
		return
	}
	fields[leaf.key] = g.zero_leaf(leaf.field)
}

// store_fresh_leaf stores an unknown value of a leaf. String lengths are
// nonnegative for every value, so that fact is stated with the declaration.
fn (mut g Generator) store_fresh_leaf(mut fields map[string]string, leaf RecordLeaf, label string) {
	match leaf.field.typ {
		.array {
			g.uses_arrays = true
			fields[leaf.key] = g.fresh_array(leaf.field.element_type)
		}
		.text {
			g.uses_arrays = true
			fields[leaf.key] = g.fresh_array(.unsigned8)
			length := g.fresh_scalar('${label}.len', .integer).term
			g.definitions << '(assert (bvsge ${length} (_ bv0 ${g.word_bits})))'
			fields['${leaf.key}#len'] = length
		}
		else {
			term := g.fresh_scalar(label, leaf.field.typ).term
			if leaf.field.nonnegative {
				g.definitions << '(assert (bvsge ${term} ${g.zero_term(leaf.field.typ)}))'
			}
			fields[leaf.key] = term
		}
	}
}

fn (mut g Generator) zero_leaf(field StructField) string {
	if field.typ == .array {
		g.uses_arrays = true
		mut term := g.fresh_array(field.element_type)
		// Longer arrays keep unknown contents, which only adds behaviors.
		if field.fixed_length <= max_zero_elements {
			zero := g.zero_term(field.element_type)
			for index in 0 .. field.fixed_length {
				term = '(store ${term} (_ bv${index} ${g.word_bits}) ${zero})'
			}
			if field.fixed_length > 0 { term = g.array_term(field.element_type, term) }
		}
		return term
	}
	if field.typ.is_float() { g.uses_floats = true }
	if field.default_term != '' { return field.default_term }
	return g.zero_term(field.typ)
}

// Evaluate only omitted defaults, on the path that constructs the struct.
// This keeps division checks out of literals that override the field.
fn (mut g Generator) float_field_default(field StructField, mut state State) !string {
	value := g.expression(field.float_default, mut state)!
	return g.coerce(g.a.node(field.float_default), value, field.typ, false)!.term
}

// Recognize closed numeric expressions without calls, overloads or integer-only arithmetic.
fn (g &Generator) numeric_literal_type(id flat.NodeId) Scalar {
	node := g.a.node(id)
	match node.kind {
		.int_literal { return .integer }
		.float_literal { return .float64 }
		.paren, .prefix {
			if node.children_count == 1 && (node.kind == .paren || node.op in [.plus, .minus]) {
				return g.numeric_literal_type(g.a.child(node, 0))
			}
		}
		.cast_expr {
			if node.children_count == 1 && node.value_text() in ['f32', 'f64']
				&& g.numeric_literal_type(g.a.child(node, 0)) != .opaque {
				return if node.value_text() == 'f32' { Scalar.float32 } else { Scalar.float64 }
			}
		}
		.infix {
			if node.children_count == 2 && node.op in [.plus, .minus, .mul, .div] {
				left := g.numeric_literal_type(g.a.child(node, 0))
				right := g.numeric_literal_type(g.a.child(node, 1))
				if left.is_float() && right.is_float() && left != right {
					wide := g.a.child(node, if left == .float64 { 0 } else { 1 })
					return if g.untyped_float_operand(wide, 0) {
						Scalar.float32
					} else {
						Scalar.float64
					}
				}
				if left.is_float() && (left == right || right == .integer) { return left }
				if left == .integer && right.is_float() { return right }
			}
		}
		else {}
	}
	return .opaque
}

// The C backend rounds an untyped operand as a whole when paired with f32.
// Within a recognized numeric expression, a cast makes the operand typed.
// Match the depth limit of untyped_numeric_literal_info_in in the C backend.
fn (g &Generator) untyped_float_operand(id flat.NodeId, depth int) bool {
	if depth > 16 { return false }
	node := g.a.node(id)
	if node.kind == .cast_expr { return false }
	return g.a.children_of(node).all(g.untyped_float_operand(it, depth + 1))
}

fn (g &Generator) struct_fields(node &flat.Node) !map[string]StructField {
	// The declaration's type text lists markers such as `params`, `aligned=8`
	// and `implements=...`, which leave the field values unchanged.
	neutral := node.typ_text() == '' || node.typ_text().split(',').all(it == 'params'
		|| it.starts_with('aligned') || it.starts_with('implements='))
	if !neutral || node.generic_params().len != 0 || node.value.contains('.') {
		return g.failure(node, 'only plain local structs are supported')
	}
	mut fields := map[string]StructField{}
	for id in g.a.children_of(node) {
		field := g.a.node(id)
		meta := field.generic_params()
		if field.kind == .fn_contract && field.value == 'invariant' { continue }
		flags := meta[0] or { '' }
		// Field attributes such as `@[required]` or `@[json: '-']` only affect
		// compile-time checks and generated serializers, not field values.
		if field.kind != .field_decl || field.value in fields || flags.contains('e')
			|| flags.contains('v') {
			return g.failure(field, 'unsupported struct field declaration')
		}
		// Fields of other types are opaque: literals leave them at their
		// defaults, and reads or writes reject the enclosing function.
		typ := g.scalar(field, field.typ_text()) or { Scalar.opaque }
		if field.typ_text().starts_with('[') && field.children_count == 0 {
			if element, fixed := g.array_shape(field, field.typ_text()) {
				if fixed >= 0 && element != .opaque {
					fields[field.value] = StructField{
						typ:          .array
						is_mut:       flags.contains('m')
						element_type: element
						fixed_length: fixed
					}
					continue
				}
			}
		}
		if typ == .text && field.children_count == 0 {
			// A string field is stored as its bytes and its length (`key#len`).
			fields[field.value] = StructField{
				typ:          .text
				is_mut:       flags.contains('m')
				element_type: .unsigned8
			}
			continue
		}
		if typ.is_float() && (field.children_count == 0
			|| (field.children_count == 1 && g.numeric_literal_type(g.a.child(field, 0)) != .opaque)) {
			fields[field.value] = StructField{
				typ:           typ
				is_mut:        flags.contains('m')
				float_default: if field.children_count == 0 {
					flat.empty_node
				} else {
					g.a.child(field, 0)
				}
			}
			continue
		}
		if !typ.is_integer() && typ != .boolean {
			fields[field.value] = StructField{
				typ:         .opaque
				is_mut:      flags.contains('m')
				type_text:   field.typ_text()
				has_default: field.children_count != 0
			}
			continue
		}
		mut default_term := ''
		if field.children_count != 0 {
			default_term = g.literal_default(field, typ)!
		}
		fields[field.value] = StructField{
			typ:          typ
			is_mut:       flags.contains('m')
			enum_name:    g.enum_key(field, field.typ_text())
			default_term: default_term
		}
	}
	return fields
}

fn (g &Generator) record_type(node &flat.Node, name string) string {
	// `builtin` declares `string` as a struct; it is still the string type.
	if name == 'string' { return '' }
	key := g.type_key_at(node, name)
	if key in g.structs { return key }
	// A struct alias keeps its layout even when it overloads an operator.
	// The scalar alias resolver must still reject such aliases.
	if key in g.aliases {
		layout := g.receiver_owner(key, '')
		if layout.all_after_last('.') != 'string' && layout in g.structs && layout !in g.interfaces {
			return layout
		}
	}
	return ''
}

// qualified_alias gives the qualified type that the alias `key` names in its declaration.
fn (g &Generator) qualified_alias(key string) string {
	target := g.aliases[key] or { return '' }
	id := g.alias_nodes[key] or { return target }
	declaration := g.a.node(id)
	return g.type_key_at(declaration, target)
}

// type_key_at qualifies a type name spelled at `node`: `Foo` in module `m` is
// `m.Foo`, and `alias.Foo` uses the module the file imports as `alias`.
fn (g &Generator) type_key_at(node &flat.Node, name string) string {
	if g.current_generics.len > 0 && type_names(name).any(it in g.current_generics) {
		return unresolved_type
	}
	file, _ := g.node_source(node)
	base := name.all_before('[')
	if base.contains('.') {
		prefix := base.all_before_last('.')
		if module_name := g.file_imports[file][prefix] {
			return qualified_function(module_name, name[prefix.len + 1..])
		}
		if g.module_type_imports[g.modules[file]][prefix] == unresolved_type {
			return unresolved_type
		}
		if prefix == 'main' && g.modules[file] in ['', 'main'] { return name['main.'.len..] }
		return name
	}
	module_name := g.modules[file]
	if base in g.selective_imports[module_name] {
		resolved := g.selective_type_names(module_name, file, base)
		if resolved == unresolved_type { return unresolved_type }
		if resolved != base { return resolved + name[base.len..] }
	}
	return qualified_function(module_name, name)
}

fn (mut g Generator) fresh_scalar(name string, typ Scalar) Value {
	symbol := 'v${g.next_symbol}'
	g.next_symbol++
	if typ.is_float() {
		g.uses_floats = true
		g.definitions << '(declare-fun ${symbol} () (_ BitVec ${g.width(typ)}))'
		g.inputs << Input{ name: name, symbol: symbol, type_name: typ.name() }
		return g.define('((_ to_fp ${typ.fp_format()}) ${symbol})', typ)
	}
	g.definitions << '(declare-fun ${symbol} () ${g.sort(typ)})'
	g.inputs << Input{ name: name, symbol: symbol, type_name: typ.name() }
	return Value{ term: symbol, typ: typ }
}

fn (mut g Generator) symbolic_record(record_name string, name string) Value {
	mut fields := map[string]string{}
	for leaf in g.record_leaves(record_name, '', 0) {
		g.store_fresh_leaf(mut fields, leaf, '${name}.${leaf.key}')
	}
	return Value{ typ: .record, record_name: record_name, fields: fields }
}

fn (mut g Generator) convert_value(node &flat.Node, value Value, target Scalar, record_name string) !Value {
	// An unmodeled destination forgets the value, which is always sound.
	if target == .opaque { return Value{ typ: .opaque } }
	if target == .record && record_name in g.interfaces {
		g.check_interface(node, value, record_name)!
		return Value{ ...value, record_name: record_name, interface_name: record_name }
	}
	if value.interface_name != '' || (target == .record && value.record_name != record_name) {
		return g.failure(node, 'expected struct `${record_name}`')
	}
	return g.stored_value(g.coerce(node, value, target, false)!)
}

// adopt_shape gives an unmodeled value the shape of its destination, which V's
// checker accepted: any string, array or struct of that type. An empty array
// literal `[]` takes the element type of the destination.
fn (mut g Generator) adopt_shape(node &flat.Node, value Value, target Scalar, record_name string, element Scalar, fixed_length int, type_name string, state State) !Value {
	if g.in_contract || g.constant_stack.len > 0 { return value }
	if value.typ == .array && value.is_literal && value.type_name == '' && target == .array
		&& fixed_length < 0 && element != .opaque {
		return Value{
			...value
			is_literal:   false
			element_type: element
			term:         g.fresh_array(element)
		}
	}
	if value.typ == .array && target == .array && value.element_type != element
		&& value.fixed_length == fixed_length && value.element_bounds == ''
		&& !g.declares_checked_types() {
		// V accepted the type, so only one side knows what the elements are.
		if fixed_length < 0 { g.escape_value(value, state) }
		result := Value{
			...value
			is_literal:   false
			element_type: element
			type_name:    type_name
			term:         g.fresh_array(element)
		}
		if fixed_length < 0 { g.share_result(node, result, state)! }
		return result
	}
	if value.typ == .array && target == .array && value.fixed_length < 0 && fixed_length >= 0
		&& value.element_bounds == '' {
		length := '(_ bv${fixed_length} ${g.word_bits})'
		if value.length != length { g.escape_value(value, state) }
		// V stores the elements of `[a, b]` in a `[2]T`, whose length is part of its type.
		return Value{
			...value
			is_literal:   false
			element_type: element
			type_name:    type_name
			term:         if value.element_type == element && value.length == length {
				value.term
			} else {
				g.fresh_array(element)
			}
			length:       length
			fixed_length: fixed_length
		}
	}
	// `array{ data: p, len: n }` as a `[]T`, or no value after a `noreturn` call.
	is_array_header := value.typ == .record && value.record_name == 'array' && target == .array
	if value.typ !in [.opaque, .void] && !is_array_header { return value }
	label := g.source_text(node)
	match target {
		.text {
			result := g.fresh_text(label)
			g.share_result(node, result, state)!
			return result
		}
		.array {
			g.uses_arrays = true
			result := Value{
				typ:          .array
				element_type: element
				type_name:    type_name
				term:         g.fresh_array(element)
				length:       if fixed_length >= 0 {
					'(_ bv${fixed_length} ${g.word_bits})'
				} else {
					g.fresh_length('${label}.len')
				}
				fixed_length: fixed_length
			}
			if fixed_length < 0 { g.share_result(node, result, state)! }
			return result
		}
		.record {
			if record_name == '' || record_name in g.interfaces { return value }
			return g.symbolic_record(record_name, label)
		}
		else {
			return value
		}
	}
}

enum FieldSnapshot {
	none
	possible
	required
}

// Match transform_struct_fields. A later value branch forces preceding fields
// into temporaries. A nested call only does so when it saves an earlier
// operand before a write. Keep uncertain index and call spills conservative.
fn (g &Generator) field_snapshot(id flat.NodeId, state &State) FieldSnapshot {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return .none }
	node := g.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr, .spawn_expr] { return .none }
	if node.kind in [.if_expr, .match_stmt, .or_expr] { return .required }
	mut result := FieldSnapshot.none
	if node.kind == .index && ((node.value == 'range' && node.children_count < 3)
		|| g.snapshots_earlier_arguments(id)) {
		result = .possible
	}
	if node.kind == .call && node.children_count > 2 {
		mut earlier := FieldSnapshot.none
		for i in 1 .. node.children_count {
			if earlier != .none && g.snapshots_earlier_arguments(g.a.child(node, i)) {
				if earlier == .required { return .required }
				result = .possible
			}
			arg := g.a.child_node(node, i)
			if arg.kind == .ident && arg.value in state.bindings {
				earlier = .required
				continue
			}
			match arg.kind {
				.index, .selector, .call { earlier = .required }
				.int_literal, .float_literal, .char_literal, .bool_literal, .string_literal,
				.nil_literal, .none_expr, .enum_val, .sizeof_expr, .typeof_expr, .field_init {
				}
				else {
					if earlier == .none { earlier = .possible }
				}
			}
		}
	}
	for child in g.a.children_of(node) {
		match g.field_snapshot(child, state) {
			.required { return .required }
			.possible { result = .possible }
			.none {}
		}
	}
	return result
}

fn (mut g Generator) field_initializer(id flat.NodeId, field StructField, snapshot FieldSnapshot, mut state State) !Value {
	if field.typ == .float32 || (field.typ == .float64 && snapshot != .possible) {
		return g.float_initializer(id, field.typ, snapshot == .required, mut state)
	}
	return g.expecting_enum(id, field.enum_name, mut state)
}

fn (mut g Generator) struct_literal(node &flat.Node, mut state State) !Value {
	mut ignored := []ArrayFieldLength{}
	return g.struct_literal_with_lengths(node, '', false, mut state, mut ignored)
}

fn (mut g Generator) struct_literal_with_lengths(node &flat.Node, prefix string, uncertain bool, mut state State, mut array_lengths []ArrayFieldLength) !Value {
	name := g.record_type(node, node.value_text())
	if name == '' && node.op == .none {
		return g.unmodeled_struct_literal(node, mut state)
	}
	if name == '' || name in g.interfaces || node.op != .none {
		return g.failure(node, 'unsupported struct literal')
	}
	layout := g.structs[name]
	mut fields := map[string]string{}
	mut explicit := map[string]bool{}
	children := g.a.children_of(node)
	names := g.initialized_fields(name, children)
	for field_name in names { explicit[field_name] = true }
	for leaf in g.record_leaves(name, '', 0) {
		if leaf.field.float_default == flat.empty_node {
			g.store_zero_leaf(mut fields, leaf)
		} else if leaf.key.all_before('.') !in explicit {
			fields[leaf.key] = g.float_field_default(leaf.field, mut state) or {
				g.fresh_scalar('field default', leaf.field.typ).term
			}
		}
	}
	// Other omitted defaults can run unseen code before or after the
	// explicit initializers, including inside nested structs.
	runs_code := g.collect_field_defaults(name, explicit, prefix, 0, mut array_lengths)
	if runs_code { g.unseen_effect(node, true, mut state)! }
	mut initialized := map[string]bool{}
	mut snapshots := []FieldSnapshot{}
	if children.len > 1 && names.any(layout[it].typ == .float64) {
		snapshots = []FieldSnapshot{len: children.len}
		mut snapshot := FieldSnapshot.none
		for i := children.len - 1; i > 0; i-- {
			if snapshot != .required {
				next := g.field_snapshot(children[i], state)
				if next != .none { snapshot = next }
			}
			snapshots[i - 1] = snapshot
		}
	}
	start := g.order_mark(children.any(g.can_change(it)) || runs_code, state)
	active := children.len > 1 && children.any(g.can_change(it))
		&& !g.writes_fields_in_order(name, names, children)
	// Keep checking each operand independently. The copied lengths can
	// survive unordered evaluation if no initializer can change their inputs.
	uncertain_lengths := uncertain || (active && !children.all(g.stable_field_initializer(it, state)))
	mut marks := [g.order_mark(active, state)]
	mut values := []Value{}
	for index, id in children {
		if active && index > 0 {
			marks << g.order_mark(true, state)
			restart_operand(marks, mut state)
		}
		init := g.a.node(id)
		field_name := names[index]
		if init.kind != .field_init || init.children_count != 1 || field_name in initialized {
			return g.failure(init, 'expected unique named scalar field initializers')
		}
		field := layout[field_name] or { return g.failure(init, 'unknown struct field `${field_name}`') }
		if field.typ == .opaque {
			// The field copies the array header. Its elements can still be
			// written through either name, so keep the normal escape handling.
			source_id := g.unwrap_value(g.a.child(init, 0))
			operand := g.a.node(source_id)
			stable_source := field.type_text.starts_with('[]') && !operand.is_mut && !uncertain_lengths
				&& !runs_code && !g.in_contract && g.constant_stack.len == 0
			mut parts := []string{}
			array := if stable_source && operand.kind == .array_literal
				&& g.a.children_of(operand).any(g.is_spread(it)) && !g.declares_checked_types()
				&& g.a.children_of(operand).all(g.stable_field_spread(it, state)) {
				// Capture checked slice lengths while evaluating the list. If a
				// sibling can change the bounds, keep only the literal minimum.
				if !g.local_spread_lengths(operand, 0, mut parts, mut state)! { parts.clear() }
				Value{ typ: .opaque }
			} else {
				g.forgotten_value(g.a.child(init, 0), mut state)!
			}
			if field.type_text.starts_with('[]') && array.typ == .array
				&& array.fixed_length < 0 && array.length != '' {
				source := g.a.child_node(init, 0)
				// An unordered sibling can even take the address of an immutable
				// source. A plain list has a fixed slot count, and an array
				// initializer without a length stays empty regardless of capacity.
				fixed_count := (source.kind == .array_literal
					&& !g.a.children_of(source).any(g.is_spread(it)))
					|| (source.kind == .array_init
						&& !g.a.children_of(source).any(g.a.node(it).value == 'len'))
				if fixed_count || (!uncertain_lengths && (!runs_code
					|| (source.kind == .ident && source.value in state.bindings
						&& !state.bindings[source.value].is_mut && !g.escaped_header(source.value))
					|| (source.kind in [.array_literal, .array_init] && constant_length(array.length) >= 0))) {
					array_lengths << ArrayFieldLength{ name: prefix + field_name, length: array.length }
				}
			} else if stable_source && array.typ == .opaque && operand.kind == .selector
				&& !g.declares_checked_types() {
				// A direct field copy shares the buffer. Only the length at the
				// time of the copy belongs to the new header.
				if snapshot := g.snapshot(source_id, state) {
					array_lengths << ArrayFieldLength{ name: prefix + field_name, length: snapshot.length }
				}
			} else if field.type_text.starts_with('[]') && array.typ == .opaque && operand.kind == .array_literal {
				if length := g.literal_array_length_term(operand, '', parts) {
					array_lengths << ArrayFieldLength{ name: prefix + field_name, length: length }
				}
			}
			initialized[field_name] = true
			values << Value{ typ: .opaque }
			continue
		}
		value_id := g.a.child(init, 0)
		snapshot := if snapshots.len > 0 { snapshots[index] } else { FieldSnapshot.none }
		source := g.a.node(value_id)
		mut value := if field.typ == .record && source.kind == .struct_init && !source.is_mut {
			// Collect the copied headers while evaluating the nested literal once.
			g.struct_literal_with_lengths(source, prefix + field_name + '.', uncertain_lengths
				|| runs_code, mut state, mut array_lengths)!
		} else {
			g.field_initializer(value_id, field, snapshot, mut state)!
		}
		if value.promoted && g.contains_value_branch(id) {
			return g.failure(init, 'promoted narrow initializers beside value branches require explicit typed variables')
		}
		value = g.adopt_shape(init, value, field.typ, field.record_name, field.element_type,
			field.fixed_length, '', state)!
		g.set_field(init, mut fields, field_name, field, value)!
		if field.typ == .record && source.kind != .struct_init && !uncertain_lengths && !runs_code {
			g.copy_record_array_lengths(value_id, prefix + field_name + '.', mut state, mut array_lengths)
		}
		initialized[field_name] = true
		values << value
	}
	if active {
		marks << g.order_mark(true, state)
		g.join_operands(children, marks, mut state)
		settled := g.settle_operands(children.map(g.a.child(g.a.node(it), 0)), values, marks,
			state)!
		for index, value in settled {
			if value.typ == .opaque || same_term(value, values[index]) { continue }
			g.set_field(g.a.node(children[index]), mut fields, names[index], layout[names[index]], value)!
		}
	}
	if runs_code { g.unseen_effect(node, true, mut state)! }
	result := g.reread_buffers(Value{ typ: .record, record_name: name, fields: fields }, start, state)
	g.record_invariant(node, result, mut state, false)!
	return result
}

// initialized_fields names the field that each initializer of a literal sets.
// A positional initializer, as in `Size{w, h}`, sets the field declared at
// its position; one without such a field keeps an empty name.
fn (g &Generator) initialized_fields(record string, inits []flat.NodeId) []string {
	mut declared := []string{}
	if decl_id := g.struct_nodes[record] {
		for field_id in g.a.children_of(g.a.node(decl_id)) {
			field := g.a.node(field_id)
			if field.kind == .field_decl { declared << field.value }
		}
	}
	mut names := []string{cap: inits.len}
	for index, id in inits {
		name := g.a.node(id).value
		names << if name == '' && index < declared.len { declared[index] } else { name }
	}
	return names
}

// struct_update translates `T{ ...base, field: value }`: a copy of `base`,
// taken before the field values are evaluated, with those fields replaced.
fn (mut g Generator) struct_update(node &flat.Node, mut state State) !Value {
	if node.children_count == 0 { return g.failure(node, 'unsupported struct update') }
	children := g.a.children_of(node)
	start := g.order_mark(children.any(g.can_change(it)), state)
	file, _ := g.node_source(node)
	type_name := g.type_name_in(g.modules[file], node.value_text())
	// V copies the base first and then sets the fields in source order.
	mut base := if opaque := g.opaque_operand(children[0], state) {
		opaque
	} else {
		g.expression(children[0], mut state)!
	}
	if base.typ == .reference { base = g.dereference(node, base, state)! }
	mut name := g.record_type(node, node.value_text())
	if name in g.interfaces { return g.failure(node, 'unsupported struct update') }
	alias := g.type_key_at(node, node.value_text())
	if name == '' && base.typ == .record && g.qualified_alias(alias) == base.record_name {
		// `type T = m.T` names the struct of the base.
		name = base.record_name
	}
	if base.typ == .opaque {
		// A base of the same type supplies every other field, so no default runs.
		if type_name == '' || (base.type_name.trim_left('&') !in ['', type_name]
			&& g.aliases[base.type_name.trim_left('&')] or { '' } != type_name
			&& g.aliases[type_name] or { '' } != base.type_name.trim_left('&')) {
			if g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types() {
				return g.failure(node, 'a struct update requires a base of the same type, not ${base.typ} ${base.record_name} ${base.interface_name}')
			}
			// The names differ here, as for a generic type or a type of another module.
			g.unseen_effect(node, true, mut state)!
		}
	} else if base.typ != .record || base.record_name != name || base.interface_name != '' {
		return g.failure(node, 'a struct update requires a base of the same type, not ${base.typ} ${base.record_name} ${base.interface_name}')
	}
	mut result := if base.typ == .record {
		base
	} else if name != '' {
		g.symbolic_record(name, g.source_text(g.a.node(children[0])))
	} else {
		Value{
			typ:       .opaque
			type_name: type_name
		}
	}
	mut fields := result.fields.clone()
	mut initialized := map[string]bool{}
	for id in children[1..] {
		init := g.a.node(id)
		if init.kind != .field_init || init.children_count != 1 || init.value == ''
			|| init.value in initialized {
			return g.failure(init, 'expected unique named scalar field initializers')
		}
		initialized[init.value] = true
		value_id := g.a.child(init, 0)
		field := g.structs[name][init.value] or { StructField{ typ: .opaque } }
		if name != '' && init.value !in g.structs[name] {
			return g.failure(init, 'unknown struct field `${init.value}`')
		}
		if field.typ == .opaque {
			g.forget_value(value_id, mut state)!
			continue
		}
		// A struct update assigns directly to each field of the copy.
		value := g.field_initializer(value_id, field, .none, mut state)!
		g.set_field(init, mut fields, init.value, field, g.adopt_field(init, value, field, state)!)!
	}
	result = Value{
		...result
		fields: fields
	}
	if children[1..].any(g.contains_value_branch(it) && g.can_change(it)) {
		// V can run the statements of a branch before it copies the base.
		effects := g.effects_since(start, state)
		if effects.changed.len > 0 || effects.memory {
			g.order_goal(node, state)!
		}
	}
	result = g.reread_buffers(result, start, state)
	if result.typ == .record { g.record_invariant(node, result, mut state, false)! }
	return result
}

// collect_field_defaults records known lengths of omitted array fields and
// reports whether any default can run code. A known length does not imply
// that evaluating the elements is free of side effects.
fn (mut g Generator) collect_field_defaults(record string, initialized map[string]bool, prefix string, depth int, mut lengths []ArrayFieldLength) bool {
	if depth > 8 { return true }
	layout := g.structs[record]
	decl_id := g.struct_nodes[record] or { return true }
	decl := g.a.node(decl_id)
	file, _ := g.node_source(decl)
	module_name := g.modules[file]
	mut runs_code := false
	for field_id in g.a.children_of(decl) {
		field := g.a.node(field_id)
		if field.kind != .field_decl || initialized[field.value] { continue }
		nested := layout[field.value]
		if nested.typ == .record {
			// An omitted record with no initializer uses its own field defaults.
			// Visit every sibling even after finding a default that runs code.
			if g.collect_field_defaults(nested.record_name, map[string]bool{}, prefix + field.value + '.',
				depth + 1, mut lengths) {
				runs_code = true
			}
			continue
		}
		if field.typ_text().starts_with('[]') {
			if length := g.default_array_length(field, module_name) {
				lengths << ArrayFieldLength{ name: prefix + field.value, length: length }
			}
		}
		if !runs_code {
			runs_code = (g.a.children_of(field).any(!g.is_plain_default(it))
				&& !g.plain_struct_array_default(field, module_name))
				|| g.type_runs_code(module_name, field.typ_text(), depth + 1)
		}
	}
	return runs_code
}

// A list of struct literals can be as simple as a list of integers.
// Check the element type too, since even Item{} can run a field default.
fn (g &Generator) plain_struct_array_default(field &flat.Node, module_name string) bool {
	if field.children_count != 1 || !field.typ_text().starts_with('[]') { return false }
	list := g.a.child_node(field, 0)
	if list.kind != .array_literal { return false }
	element := field.typ_text()[2..]
	record := g.record_type(field, element)
	if record == '' || g.record_holds_invariant(record, 0)
		|| g.type_runs_code(module_name, element, 0) {
		return false
	}
	for id in g.a.children_of(list) {
		item := g.a.node(id)
		if item.kind != .struct_init || item.op != .none || item.value_text() != element {
			return false
		}
		for child in g.a.children_of(item) {
			init := g.a.node(child)
			if init.kind != .field_init || init.children_count != 1
				|| g.a.child_node(init, 0).kind !in [.int_literal, .float_literal, .bool_literal,
					.char_literal, .string_literal] {
				return false
			}
		}
	}
	return true
}

fn (mut g Generator) default_array_length(field &flat.Node, module_name string) ?string {
	if field.children_count == 0 { return g.zero_term(.integer) }
	if field.children_count != 1 { return none }
	return g.literal_array_length_term(g.a.child_node(field, 0), module_name, [])
}

const max_field_spread_depth = 16

// Both length passes must see the same list nesting. Parentheses do not
// contribute elements or consume a level of the spread budget.
fn (g &Generator) field_spread_operand(id flat.NodeId) flat.NodeId {
	return g.unparenthesized(g.a.child(g.a.node(id), 0))
}

fn (g &Generator) unparenthesized(id flat.NodeId) flat.NodeId {
	mut operand := id
	mut node := g.a.node(operand)
	for node.kind == .paren && node.value == '' && node.children_count == 1 && !node.is_mut {
		operand = g.a.child(node, 0)
		node = g.a.node(operand)
	}
	return operand
}

// Allocating an array or building a nested struct counts as a possible
// call in can_change. Check their defaults and explicit operands separately.
fn (g &Generator) stable_field_initializer(id flat.NodeId, state State) bool {
	init := g.a.node(id)
	if init.kind != .field_init || init.children_count != 1 { return false }
	operand := g.a.child(init, 0)
	part := g.a.node(operand)
	if part.is_mut { return false }
	if part.kind in [.array_literal, .array_init] {
		return g.stable_field_array(part, state)
	}
	if part.kind != .struct_init { return g.is_stable_operand(operand, state) }
	return g.stable_field_struct(part, state)
}

fn (g &Generator) stable_field_struct(part &flat.Node, state State) bool {
	name := g.record_type(part, part.value_text())
	if part.op != .none || name == '' || name in g.interfaces || g.record_holds_invariant(name, 0) {
		return false
	}
	file, _ := g.node_source(part)
	return !g.type_runs_code(g.modules[file], part.value_text(), 0)
		&& g.a.children_of(part).all(g.stable_field_initializer(it, state))
}

// A struct element occupies one slot, but its fields and defaults can
// change the length of a neighboring spread before the array is copied.
fn (g &Generator) stable_field_element(id flat.NodeId, state State) bool {
	part := g.a.node(id)
	if part.is_mut { return false }
	if part.kind == .paren && part.value == '' && part.children_count == 1 {
		return g.stable_field_element(g.a.child(part, 0), state)
	}
	if part.kind == .struct_init { return g.stable_field_struct(part, state) }
	return !g.can_change(id)
}

fn (g &Generator) stable_field_spread(id flat.NodeId, state State) bool {
	if !g.is_spread(id) { return g.stable_field_element(id, state) }
	operand := g.field_spread_operand(id)
	part := g.a.node(operand)
	if part.is_mut { return false }
	if g.is_fixed_literal(part) {
		// The postfix ! fixes the array length and has no effect of its own.
		literal := g.a.child_node(part, 0)
		return !g.a.children_of(literal).any(g.is_spread(it)) && g.stable_field_array(literal, state)
	}
	if part.kind in [.array_literal, .array_init] {
		return g.stable_field_array(part, state)
	}
	return !g.can_change(operand)
}

fn (g &Generator) stable_field_array(part &flat.Node, state State) bool {
	if part.kind == .array_literal {
		return g.a.children_of(part).all(g.stable_field_spread(it, state))
	}
	if !part.typ_text().starts_with('[]') { return false }
	for child in g.a.children_of(part) {
		field := g.a.node(child)
		if field.value in ['len', 'cap'] && field.children_count == 1 {
			if !g.is_stable_operand(g.a.child(field, 0), state) { return false }
		} else if field.value == 'init' && field.children_count == 1 {
			if !g.stable_field_element(g.a.child(field, 0), state) { return false }
		} else if g.can_change(child) {
			return false
		}
	}
	file, _ := g.node_source(part)
	return !g.type_runs_code(g.modules[file], part.value_text(), 0)
}

// Evaluate a field spread once, keeping the normal escape and bounds checks.
// Even after losing the exact length, check every remaining operand.
fn (mut g Generator) local_spread_lengths(value &flat.Node, depth int, mut parts []string, mut state State) !bool {
	// Each spread operand is counted at depth + 1. If the literal pass
	// stops there, a partial sum could omit an entire sublist.
	mut known := depth < max_field_spread_depth
	for id in g.a.children_of(value) {
		spread := g.is_spread(id)
		part_id := if spread { g.field_spread_operand(id) } else { id }
		part := g.a.node(part_id)
		if !known || !spread || part.is_mut {
			g.hand_over(part_id, mut state)!
			if spread { known = false }
			continue
		}
		if part.kind == .array_literal || g.is_fixed_literal(part) {
			// Ordinary sublists are already counted by literal_array_length.
			if g.a.children_of(part).any(g.is_spread(it)) {
				known = g.local_spread_lengths(part, depth + 1, mut parts, mut state)!
			} else {
				g.hand_over(part_id, mut state)!
			}
			continue
		}
		value_part := g.forgotten_value(part_id, mut state)!
		if part.kind == .selector {
			// Use the same snapshot as a guard on the source field.
			if array := g.snapshot(part_id, state) {
				parts << array.length
				continue
			}
		} else if value_part.typ == .array && value_part.length != ''
			&& ((part.kind == .ident && part.value in state.bindings) || is_plain_slice(part)
				|| part.kind == .array_init) {
			// Literal lengths and capacity-only initializers already contribute
			// to the minimum. Only add the evaluated length for a variable size.
			if part.kind == .array_init {
				if _, _ := g.literal_array_length(part, '', depth + 1) { continue }
			}
			parts << value_part.length
			continue
		}
		known = false
	}
	return known
}

fn (mut g Generator) literal_array_length_term(value &flat.Node, module_name string, parts []string) ?string {
	minimum, exact := g.literal_array_length(value, module_name, 0)?
	bound := '(_ bv${minimum} ${g.word_bits})'
	if exact { return bound }
	if minimum == 0 && parts.len == 1 { return parts[0] }
	// Report the bounded length even when the minimum is zero.
	symbol := 'v${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(declare-fun ${symbol} () ${g.sort(.integer)})'
	mut length := g.define('(ite (bvslt ${symbol} ${bound}) ${bound} ${symbol})', .integer).term
	if parts.len > 0 {
		// The first overflowing sum of nonnegative lengths is negative.
		// Check every step since another addition could wrap it back.
		mut sum := bound
		mut fits := []string{cap: parts.len}
		for part in parts {
			sum = g.define('(bvadd ${sum} ${part})', .integer).term
			fits << '(bvsge ${sum} ${g.zero_term(.integer)})'
		}
		length = g.define('(ite (and ${fits.join(' ')}) ${sum} ${length})', .integer).term
	}
	g.inputs << Input{ name: '${g.source_text(value)}.len', symbol: length, type_name: 'int' }
	return length
}

// literal_array_length returns a lower bound and whether it is exact.
// Only a spread contributes its operand's length. An ordinary element,
// including one that is itself an array, always occupies one slot.
// An empty module name disables constant lookup for local expressions.
fn (g &Generator) literal_array_length(value &flat.Node, module_name string, depth int) ?(int, bool) {
	if depth > max_field_spread_depth { return none }
	if value.kind == .paren && value.children_count == 1 {
		return g.literal_array_length(g.a.child_node(value, 0), module_name, depth + 1)
	}
	if value.kind == .ident {
		// Only resolve named fixed literals, whose size is part of the type.
		id := g.module_constants[module_name][value.value] or { return none }
		if int(id) < 0 || int(id) >= g.a.nodes.len { return none }
		fixed := g.a.node(id)
		if !g.is_fixed_literal(fixed) { return none }
		return g.a.child_node(fixed, 0).children_count, true
	}
	if g.is_fixed_literal(value) { return g.a.child_node(value, 0).children_count, true }
	if value.kind == .array_literal {
		mut length := 0
		mut exact := true
		for id in g.a.children_of(value) {
			mut count := 1
			if g.is_spread(id) {
				part := g.a.node(g.field_spread_operand(id))
				part_length, known := g.literal_array_length(part, module_name, depth + 1) or {
					// A nested list within the depth limit failed to fit in an int.
					// Dropping just that list would leave a partial sum.
					if part.kind == .array_literal && depth < max_field_spread_depth { return none }
					exact = false
					continue
				}
				count = part_length
				exact = exact && known
			}
			if count > max_i32 - length { return none }
			length += count
		}
		return length, exact
	}
	if value.kind != .array_init || !value.typ_text().starts_with('[]') { return none }
	for id in g.a.children_of(value) {
		init := g.a.node(id)
		if init.kind != .field_init || init.children_count != 1 { return none }
		if init.value == 'len' {
			return int(g.static_integer(g.a.child(init, 0), module_name, 0)?), true
		}
	}
	// A capacity on its own reserves storage for an empty array.
	return 0, true
}

fn (g &Generator) field_value(node &flat.Node, owner Value) !Value {
	layout := if owner.interface_name != '' { owner.interface_name } else { owner.record_name }
	field := g.structs[layout][node.value] or {
		return g.failure(node, 'unknown struct field `${node.value}`')
	}
	if field.typ == .opaque {
		if !g.in_contract && g.constant_stack.len == 0 {
			// What a local stored there was forgotten then.
			return Value{
				typ:       .opaque
				type_name: if field.type_text == '' {
					''
				} else {
					g.type_name_in(field.module_name, field.type_text)
				}
				pointer:   is_pointer_type(field.type_text)
				pointee:   scalar_pointee(field.type_text)
			}
		}
		return g.failure(node, 'field `${node.value}` has a type outside the verification model')
	}
	if field.typ == .record {
		return g.sub_record(owner, node.value, field.record_name)
	}
	if field.typ == .text {
		return g.string_field(owner, node.value)
	}
	if field.typ == .array {
		return Value{
			typ:          .array
			element_type: field.element_type
			fixed_length: field.fixed_length
			term:         owner.fields[node.value]
			length:       '(_ bv${field.fixed_length} ${g.word_bits})'
		}
	}
	return Value{
		typ:        field.typ
		term:       owner.fields[node.value]
		enum_name:  field.enum_name
		alias_name: g.field_alias(layout, node.value)
	}
}

// field_owner returns the binding name of the mutable local struct that owns
// the field selected by `lhs`, following a local reference.
fn (g &Generator) field_owner(node &flat.Node, lhs &flat.Node, state State) !string {
	owner := g.a.child_node(lhs, 0)
	if owner.kind != .ident || !state.bindings[owner.value].is_mut {
		return g.failure(lhs, 'field assignment requires a mutable local struct')
	}
	binding := state.bindings[owner.value]
	mut name := owner.value
	if binding.value.typ == .reference {
		g.check_local_effect(node)!
		name = binding.value.target
		if !state.bindings[name].is_mut {
			return g.failure(lhs, 'reference target is immutable')
		}
	}
	return name
}

// mutable_field returns the current struct value and the old field value for
// a write to `lhs`.
fn (g &Generator) mutable_field(lhs &flat.Node, name string, state State) !(Value, Value) {
	value := state.bindings[name].value
	if value.typ != .record {
		return g.failure(lhs, 'expected a struct field of a value of type ${value.typ}')
	}
	old := g.field_value(lhs, value)!
	if !g.structs[value.record_name][lhs.value].is_mut {
		return g.failure(lhs, 'cannot assign to immutable field `${lhs.value}`')
	}
	return value, old
}

fn (mut g Generator) store_field(name string, value Value, field string, term string, mut state State) {
	// Keep copies, earlier return snapshots and sibling branches independent.
	mut fields := value.fields.clone()
	fields[field] = term
	state.bindings[name] = Binding{ is_mut: true, value: Value{ ...value, fields: fields } }
}

// nested_field returns the local struct and the key of `out.min.x`, a field of
// a struct field.
fn (g &Generator) nested_field(node &flat.Node, state State) !(string, string, StructField) {
	lhs := g.a.node(g.a.child(node, 0))
	owner_id := g.a.child(lhs, 0)
	message := 'field assignment requires a mutable local struct'
	mut root := g.address_root(owner_id) or { return g.failure(lhs, message) }
	mut binding := state.bindings[root] or { return g.failure(lhs, message) }
	if !binding.is_mut { return g.failure(lhs, message) }
	owner := g.record_path(owner_id, state) or { return g.failure(lhs, message) }
	key := g.field_key(g.a.child(node, 0)) or { return g.failure(lhs, message) }
	if binding.value.typ == .reference {
		g.check_local_effect(node)!
		root = binding.value.target
		binding = state.bindings[root] or { return g.failure(lhs, message) }
		if !binding.is_mut { return g.failure(lhs, 'reference target is immutable') }
	}
	if binding.value.typ != .record || binding.value.interface_name != ''
		|| owner.interface_name != '' || g.has_invariant(owner.record_name) {
		return g.failure(lhs, message)
	}
	field := g.structs[owner.record_name][lhs.value] or {
		return g.failure(lhs, 'unknown struct field `${lhs.value}`')
	}
	return root, key, field
}

// assign_nested_field translates `out.min.x = v`, `out.min.x += v` and
// `out.min.x++` of a mutable local struct.
fn (mut g Generator) assign_nested_field(node &flat.Node, mut state State) ! {
	lhs_id := g.a.child(node, 0)
	lhs := g.a.node(lhs_id)
	name, key, field := g.nested_field(node, state)!
	step := node.kind == .postfix
	rhs_id := if step { flat.empty_node } else { g.a.child(node, 1) }
	active := !step && node.op != .assign && g.can_change(rhs_id)
	mark := g.order_mark(active, state)
	rhs := if step {
		Value{}
	} else if node.op == .assign && field.typ.is_float() {
		g.expression_for_storage(rhs_id, field.typ, mut state)!
	} else {
		g.expression(rhs_id, mut state)!
	}
	mut old := g.field_value(lhs, g.record_path(g.a.child(lhs, 0), state) or {
		return g.failure(lhs, 'field assignment requires a mutable local struct')
	})!
	if active {
		old = g.settle_value(lhs_id, old, g.can_panic(lhs_id), g.effects_since(mark, state), state)!
	}
	value := state.bindings[name].value
	mut fields := value.fields.clone()
	if old.typ in [.record, .array, .text] {
		if step || (node.op != .assign && (node.op != .plus_assign || old.typ != .text)) {
			return g.failure(node, 'compound assignment to a struct or array field')
		}
		mut stored := g.adopt_field(node, rhs, field, state)!
		if node.op == .plus_assign {
			stored = g.string_operation(node, .plus, old, stored, mut state)!
		}
		g.set_field(node, mut fields, key, field, stored)!
	} else if step {
		if !old.typ.is_integer() {
			return g.failure(lhs, 'increment requires a mutable integer field')
		}
		one := Value{
			term: '(_ bv1 ${g.width(old.typ)})'
			typ:  old.typ
		}
		result := g.binary(node, if node.op == .inc { flat.Op.plus } else { flat.Op.minus }, old,
			one, mut state)!
		fields[key] = g.stored_value(Value{ ...result, typ: old.typ }).term
	} else {
		fields[key] = g.assignment_result(node, old, rhs, mut state)!.term
	}
	state.bindings[name] = Binding{ is_mut: true, value: Value{ ...value, fields: fields } }
}

// writes_through_reference reports whether a field assignment writes an object that
// the function only has an immutable reference to, as `unsafe` code can, or a field
// at some depth of a value of an unknown type.
fn (g &Generator) writes_through_reference(id flat.NodeId, state State) bool {
	mut node := g.a.node(id)
	if node.kind != .selector { return false }
	for node.kind in [.selector, .paren] && node.children_count == 1 {
		node = g.a.child_node(node, 0)
	}
	if node.kind != .ident || node.children_count != 0 { return false }
	binding := state.bindings[node.value] or { return false }
	if binding.value.typ == .opaque { return true }
	if binding.value.typ != .reference { return false }
	target := state.bindings[binding.value.target] or { return false }
	return (!binding.is_mut || !target.is_mut) && !(target.value.typ == .record
		&& g.has_invariant(target.value.record_name))
}

// is_inside_unmodeled reports whether the owner of a field is itself inside a field of a
// mutable local struct that is not modeled.
fn (g &Generator) is_inside_unmodeled(lhs &flat.Node, state State) bool {
	root := g.address_root(g.a.child(lhs, 0)) or { return false }
	if !state.bindings[root].is_mut { return false }
	mut owner := g.a.child(lhs, 0)
	for g.a.node(owner).kind == .selector && g.a.node(owner).children_count == 1 {
		if _ := g.forwarded_opaque(owner, state) { return true }
		owner = g.a.child(g.a.node(owner), 0)
	}
	return false
}

fn (mut g Generator) assign_field(node &flat.Node, lhs &flat.Node, mut state State) ! {
	if g.writes_through_reference(g.a.child(node, 0), state) {
		// Every reference target gets a fresh value, like after unseen code.
		if node.op == .assign && node.kind != .postfix {
			g.unmodeled_write(node, mut state)!
		} else {
			g.unmodeled_update(node, mut state)!
		}
		return
	}
	if g.a.child_node(lhs, 0).kind == .selector {
		if g.is_inside_unmodeled(lhs, state) {
			// `s.options.name = x` of a field `options` that is not modeled.
			if node.op == .assign {
				g.unmodeled_write(node, mut state)!
			} else {
				g.unmodeled_update(node, mut state)!
			}
			return
		}
		if node.op == .assign && lhs.value in ['str', 'data'] && !g.in_contract {
			owner_id := g.a.child(lhs, 0)
			if owner := g.record_path(g.a.child(g.a.node(owner_id), 0), state) {
				field := g.structs[owner.record_name][g.a.node(owner_id).value] or { StructField{} }
				if field.typ in [.array, .text] {
					// `s.name.str = p`: the buffer is any memory now.
					g.expose_place(lhs, owner_id, state)!
					g.write_place(node, mut state)!
					return
				}
			}
		}
		g.assign_nested_field(node, mut state)!
		return
	}
	name := g.field_owner(node, lhs, state)!
	if state.bindings[name].value.typ == .opaque {
		// A field of the object behind a local reference.
		if node.op == .assign {
			g.unmodeled_write(node, mut state)!
		} else {
			g.unmodeled_update(node, mut state)!
		}
		return
	}
	if state.bindings[name].value.typ in [.array, .text] {
		g.assign_header(node, lhs, name, mut state)!
		return
	}
	rhs_id := g.a.child(node, 1)
	active := node.op != .assign && g.can_change(rhs_id)
	mark := g.order_mark(active, state)
	typ := g.structs[state.bindings[name].value.record_name][lhs.value].typ
	rhs := if node.op == .assign && typ.is_float() {
		g.expression_for_storage(rhs_id, typ, mut state)!
	} else {
		g.expression(rhs_id, mut state)!
	}
	value, mut old := g.mutable_field(lhs, name, state)!
	if active {
		// `s.x += f(mut s)` can read `s.x` on either side of the call.
		old = g.settle_value(g.a.child(node, 0), old, false, g.effects_since(mark, state), state)!
	}
	if old.typ in [.record, .array, .text] {
		if node.op != .assign && (node.op != .plus_assign || old.typ != .text) {
			return g.failure(node, 'compound assignment to a struct or array field')
		}
		mut fields := value.fields.clone()
		layout := g.structs[value.record_name][lhs.value]
		mut stored := g.adopt_field(node, rhs, layout, state)!
		if node.op == .plus_assign {
			stored = g.string_operation(node, .plus, old, stored, mut state)!
		}
		g.set_field(node, mut fields, lhs.value, layout, stored)!
		state.bindings[name] = Binding{ is_mut: true, value: Value{ ...value, fields: fields } }
		return
	}
	result := g.assignment_result(node, old, rhs, mut state)!
	g.store_field(name, value, lhs.value, result.term, mut state)
}

// assign_header translates `buf.len = n`, `buf.flags |= f` and `buf.data = p` of a
// local array or string, as `unsafe` code writes them.
fn (mut g Generator) assign_header(node &flat.Node, lhs &flat.Node, name string, mut state State) ! {
	if g.in_contract || g.constant_stack.len > 0
		|| state.bindings[name].value.fixed_length >= 0 {
		return g.failure(lhs, 'expected a struct field')
	}
	rhs_id := g.a.child(node, 1)
	if g.can_change(rhs_id) && node.op != .assign {
		g.order_goal(node, state)!
	}
	if lhs.value == 'len' {
		rhs := g.expression(rhs_id, mut state)!
		value := state.bindings[name].value
		result := g.assignment_result(node, Value{ typ: .integer, term: value.length }, rhs, mut
			state)!
		g.set_length(node, name, result, mut state)
		return
	}
	if lhs.value !in ['flags', 'cap', 'offset', 'element_size', 'is_lit', 'data', 'str'] {
		return g.failure(lhs, 'expected a struct field')
	}
	g.forget_value(rhs_id, mut state)!
	if lhs.value == 'cap' {
		g.array_spare.delete(state.bindings[name].value.term)
	}
	if lhs.value in ['flags', 'offset'] {
		// The runtime uses both to locate the managed buffer's slice marker.
		g.forget_array_buffer(state.bindings[name].value.term)
	}
	if lhs.value in ['data', 'str', 'element_size'] {
		// Changing the base address or stride invalidates the element mapping.
		value := state.bindings[name].value
		g.shares_locals = true
		g.aliases_memory = true
		term := g.fresh_array(value.element_type)
		g.escaped_terms[term] = true
		state.bindings[name] = Binding{
			is_mut: true
			value:  Value{
				...value
				term:          term
				nil_data_when: if lhs.value == 'data' { 'true' } else { value.nil_data_when }
			}
		}
		g.escape_local(name, state)
		g.unseen_effect(node, true, mut state)!
	}
}

// set_length gives a local array or string the length `result`.
fn (mut g Generator) set_length(node &flat.Node, name string, result Value, mut state State) {
	value := state.bindings[name].value
	nonnegative := '(bvsge ${result.term} (_ bv0 ${g.word_bits}))'
	g.safety(node, 'length is not negative', nonnegative, mut state)
	state.path = g.path_and(state.path, nonnegative)
	// Increasing the length of an empty array does not allocate a buffer.
	zero := g.zero_term(.integer)
	mut nil_data_when := value.nil_data_when
	if value.typ == .array && result.term != zero && result.term != value.length
		&& g.array_spare[value.term] <= 0 {
		if value.length == zero {
			nil_data_when = 'true'
		} else if !value.length.starts_with('(_ bv') {
			nil_data_when = g.path_or(nil_data_when, '(= ${value.length} ${zero})')
		}
	}
	// Elements behind the old length are any memory.
	term := g.fresh_array(value.element_type)
	if g.escaped_terms[value.term] || g.escaped[name] { g.escaped_terms[term] = true }
	state.bindings[name] = Binding{
		is_mut: true
		value:  Value{
			...value
			term:          term
			length:        result.term
			nil_data_when: nil_data_when
		}
	}
}

// increment_field translates `s.field++` and `s.field--` on a mutable local
// struct, including the overflow obligation.
fn (mut g Generator) increment_field(node &flat.Node, lhs &flat.Node, mut state State) ! {
	if g.writes_through_reference(g.a.child(node, 0), state) {
		g.unmodeled_update(node, mut state)!
		return
	}
	if lhs.children_count != 1 { return g.failure(node, 'increment requires a local variable') }
	if g.a.child_node(lhs, 0).kind == .selector {
		g.assign_nested_field(node, mut state)!
		return
	}
	name := g.field_owner(node, lhs, state)!
	if state.bindings[name].value.typ == .opaque {
		g.unmodeled_update(node, mut state)!
		return
	}
	if state.bindings[name].value.typ in [.array, .text] && lhs.value == 'len' && !g.in_contract
		&& g.constant_stack.len == 0 && state.bindings[name].value.fixed_length < 0 {
		// `buf.len--` in `unsafe` code.
		length := Value{ typ: .integer, term: state.bindings[name].value.length }
		one := Value{ typ: .integer, term: '(_ bv1 ${g.word_bits})' }
		op := if node.op == .inc { flat.Op.plus } else { flat.Op.minus }
		result := g.binary(node, op, length, one, mut state)!
		g.set_length(node, name, g.stored_value(Value{ ...result, typ: .integer }), mut state)
		return
	}
	value, old := g.mutable_field(lhs, name, state)!
	if !old.typ.is_integer() {
		return g.failure(lhs, 'increment requires a mutable integer field')
	}
	one := Value{
		term: '(_ bv1 ${g.width(old.typ)})'
		typ:  old.typ
	}
	op := if node.op == .inc { flat.Op.plus } else { flat.Op.minus }
	result := g.binary(node, op, old, one, mut state)!
	g.store_field(name, value, lhs.value, g.stored_value(Value{ ...result, typ: old.typ }).term, mut
		state)
}

fn (mut g Generator) merge_record(condition string, left Value, right Value) Value {
	mut fields := left.fields.clone()
	for leaf in g.record_leaves(left.record_name, '', 0) {
		term := left.fields[leaf.key]
		other := right.fields[leaf.key]
		if other == term && (leaf.field.typ != .text
			|| left.fields['${leaf.key}#len'] == right.fields['${leaf.key}#len']) {
			continue
		}
		if leaf.field.typ == .text {
			length := left.fields['${leaf.key}#len']
			other_length := right.fields['${leaf.key}#len']
			if length != other_length {
				fields['${leaf.key}#len'] = g.define('(ite ${condition} ${length} ${other_length})',
					.integer).term
			}
			// A concatenation or slice is a function. Select its byte at
			// the requested index instead of merging it as an SMT array.
			if term in g.text_function_parts || other in g.text_function_parts {
				a := g.string_field(left, leaf.key)
				b := g.string_field(right, leaf.key)
				parts := a.text_parts + b.text_parts + 1
				fields[leaf.key] = if parts > max_text_parts {
					g.fresh_array(.unsigned8)
				} else {
					g.text_function('(ite ${condition} ${a.element_at('i')} ${b.element_at('i')})', parts)
				}
				continue
			}
		}
		fields[leaf.key] = if leaf.field.typ in [.array, .text] {
			g.array_term(leaf.field.element_type, '(ite ${condition} ${term} ${other})')
		} else {
			g.define('(ite ${condition} ${term} ${other})', leaf.field.typ).term
		}
	}
	return Value{ ...left, fields: fields }
}

// literal_default returns the term of a literal scalar field default, such as
// `limit int = 10` or `enabled bool = true`. Other defaults are unsupported.
fn (g &Generator) literal_default(field &flat.Node, typ Scalar) !string {
	value_node := g.a.child_node(field, 0)
	if typ == .boolean && value_node.kind == .bool_literal && value_node.value in [
		'true',
		'false',
	] {
		return value_node.value
	}
	literal := if value_node.kind == .int_literal {
		g.integer_literal(value_node, false)!
	} else if value_node.kind == .prefix && value_node.op == .minus
		&& value_node.children_count == 1 && g.a.child_node(value_node, 0).kind == .int_literal {
		g.integer_literal(g.a.child_node(value_node, 0), true)!
	} else {
		return g.failure(field, 'only literal scalar struct field defaults are supported')
	}
	return g.stored_value(g.coerce(field, literal, typ, false)!).term
}

// set_field stores `value` into the field `key` of a flat record map, checking
// that nested structs and arrays have the field's type and shape.
// adopt_field gives an unmodeled value the shape of the field that stores it.
fn (mut g Generator) adopt_field(node &flat.Node, value Value, field StructField, state State) !Value {
	if value.typ == .opaque && value.pointer && field.typ == .record && !g.in_contract
		&& value.type_name.trim_left('&') == field.record_name
		&& !g.record_holds_invariant(field.record_name, 0) {
		// V copies the target of a pointer to the struct.
		return g.symbolic_record(field.record_name, field.record_name)
	}
	if value.typ != .opaque || value.pointer
		|| (field.record_name != '' && g.record_holds_invariant(field.record_name, 0)) {
		return value
	}
	return g.adopt_shape(node, value, field.typ, field.record_name, field.element_type, field.fixed_length,
		'', state)
}

fn (g &Generator) set_field(node &flat.Node, mut fields map[string]string, key string, field StructField, value Value) ! {
	match field.typ {
		.record {
			if value.typ != .record || value.record_name != field.record_name
				|| value.interface_name != '' {
				return g.failure(node, 'expected struct `${field.record_name}`')
			}
			for leaf in g.record_leaves(field.record_name, '', 0) {
				fields['${key}.${leaf.key}'] = value.fields[leaf.key]
				if leaf.field.typ == .text {
					fields['${key}.${leaf.key}#len'] = value.fields['${leaf.key}#len']
				}
			}
		}
		.text {
			if value.typ != .text { return g.failure(node, 'expected a string for `${key}`') }
			fields[key] = value.term
			fields['${key}#len'] = value.length
		}
		.array {
			if value.typ == .array && value.element_type != field.element_type
				&& value.fixed_length >= 0 && value.fixed_length == field.fixed_length
				&& !g.in_contract && !g.declares_checked_types() {
				// Elements that are not modeled as numbers, or of a wider type.
				fields[key] = g.fresh_array(field.element_type)
				return
			}
			if value.typ != .array || value.element_type != field.element_type
				|| value.fixed_length != field.fixed_length {
				return g.failure(node, 'array value does not match the field `${key}`')
			}
			fields[key] = value.term
		}
		else {
			fields[key] = g.stored_value(g.coerce(node, value, field.typ, false)!).term
		}
	}
}

// Evaluate the predicate with only the record's own scalar fields in scope.
fn (mut g Generator) record_invariant(site &flat.Node, value Value, mut state State, assume bool) ! {
	decl_id := g.struct_nodes[value.record_name] or { return }
	decl := g.a.node(decl_id)
	if decl.children_count == 0 { return }
	clause := g.a.child_node(decl, decl.children_count - 1)
	if clause.kind != .fn_contract || clause.value != 'invariant' { return }
	mut local := State{ path: state.path }
	for name, field in g.structs[value.record_name] {
		if !field.typ.is_scalar() || name !in value.fields {
			return g.failure(clause, 'invariants require scalar fields')
		}
		local.bindings[name] = Binding{ value: Value{ typ: field.typ, term: value.fields[name] } }
	}
	condition := g.expression(g.a.child(clause, 0), mut local)!
	if condition.typ != .boolean { return g.failure(clause, 'expected boolean invariant') }
	if assume {
		state.path = g.path_and(state.path, condition.term)
	} else {
		g.safety(site, 'invariant of ${value.record_name}', condition.term, mut state)
	}
}

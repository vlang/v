module verify

import v.flat

struct StructField {
	typ    Scalar
	is_mut bool
}

// Register declarations before signatures, including types defined in later files.
// In partial mode an unavailable layout must not block unrelated functions.
fn (mut g Generator) collect_structs(strict bool, attributes map[int][]string) ! {
	mut seen := map[string]bool{}
	for raw in g.a.file_node_ids {
		file := g.a.node(flat.NodeId(raw))
		for id in g.a.children_of(file) {
			node := g.a.node(id)
			if node.kind !in [.struct_decl, .interface_decl] { continue }
			name := qualified_function(g.modules[file.value], node.value)
			if name in seen || attributes[int(id)].len != 0 {
				if strict { return g.failure(node, 'duplicate or attributed struct') }
				seen[name] = true
				g.structs.delete(name)
				g.interfaces.delete(name)
				continue
			}
			seen[name] = true
			if node.kind == .interface_decl {
				g.collect_interface(node, name) or { if strict { return err } }
				continue
			}
			fields := g.struct_fields(node) or {
				if strict { return err }
				continue
			}
			g.structs[name] = fields
		}
	}
}

fn (g &Generator) struct_fields(node &flat.Node) !map[string]StructField {
	if node.typ_text() != '' || node.generic_params().len != 0 || node.value.contains('.') {
		return g.failure(node, 'only plain local structs are supported')
	}
	mut fields := map[string]StructField{}
	for id in g.a.children_of(node) {
		field := g.a.node(id)
		meta := field.generic_params()
		flags := meta[0] or { '' }
		if field.kind != .field_decl || field.value in fields || meta.len > 1
			|| flags.contains('e') || flags.contains('v') {
			return g.failure(field, 'unsupported struct field declaration')
		}
		// Fields of other types are opaque: literals leave them at their
		// defaults, and reads or writes reject the enclosing function.
		typ := g.scalar(field, field.typ_text()) or { Scalar.opaque }
		if !typ.is_integer() && typ != .boolean {
			fields[field.value] = StructField{ typ: .opaque, is_mut: flags.contains('m') }
			continue
		}
		if field.children_count != 0 {
			return g.failure(field, 'scalar struct field defaults are unsupported')
		}
		fields[field.value] = StructField{ typ: typ, is_mut: flags.contains('m') }
	}
	return fields
}

fn (g &Generator) record_type(node &flat.Node, name string) string {
	file, _ := g.node_source(node)
	key := qualified_function(g.modules[file], name)
	return if key in g.structs { key } else { '' }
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
	for key, field in g.structs[record_name] {
		if field.typ == .opaque { continue }
		fields[key] = g.fresh_scalar('${name}.${key}', field.typ).term
	}
	return Value{ typ: .record, record_name: record_name, fields: fields }
}

fn (g &Generator) convert_value(node &flat.Node, value Value, target Scalar, record_name string) !Value {
	if target == .record && record_name in g.interfaces {
		g.check_interface(node, value, record_name)!
		return Value{ ...value, record_name: record_name, interface_name: record_name }
	}
	if value.interface_name != '' || (target == .record && value.record_name != record_name) {
		return g.failure(node, 'expected struct `${record_name}`')
	}
	return g.stored_value(g.coerce(node, value, target, false)!)
}

fn (mut g Generator) struct_literal(node &flat.Node, mut state State) !Value {
	name := g.record_type(node, node.value_text())
	if name == '' || name in g.interfaces || node.op != .none {
		return g.failure(node, 'unsupported struct literal')
	}
	layout := g.structs[name]
	mut fields := map[string]string{}
	for key, field in layout {
		if field.typ == .opaque { continue }
		fields[key] = if field.typ == .boolean { 'false' } else { '(_ bv0 ${g.width(field.typ)})' }
	}
	mut initialized := map[string]bool{}
	for id in g.a.children_of(node) {
		init := g.a.node(id)
		if init.kind != .field_init || init.children_count != 1 || init.value in initialized
			|| g.contains_value_branch(id) {
			return g.failure(init, 'expected unique named scalar field initializers')
		}
		field := layout[init.value] or { return g.failure(init, 'unknown struct field `${init.value}`') }
		if field.typ == .opaque {
			return g.failure(init, 'field `${init.value}` has a type outside the verification model')
		}
		value := g.expression(g.a.child(init, 0), mut state)!
		fields[init.value] = g.stored_value(g.coerce(init, value, field.typ, false)!).term
		initialized[init.value] = true
	}
	return Value{ typ: .record, record_name: name, fields: fields }
}

fn (g &Generator) field_value(node &flat.Node, owner Value) !Value {
	layout := if owner.interface_name != '' { owner.interface_name } else { owner.record_name }
	field := g.structs[layout][node.value] or {
		return g.failure(node, 'unknown struct field `${node.value}`')
	}
	if field.typ == .opaque {
		return g.failure(node, 'field `${node.value}` has a type outside the verification model')
	}
	return Value{ typ: field.typ, term: owner.fields[node.value] }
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
	if value.typ != .record { return g.failure(lhs, 'expected a struct field') }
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

fn (mut g Generator) assign_field(node &flat.Node, lhs &flat.Node, mut state State) ! {
	name := g.field_owner(node, lhs, state)!
	rhs := g.expression(g.a.child(node, 1), mut state)!
	value, old := g.mutable_field(lhs, name, state)!
	result := g.assignment_result(node, old, rhs, mut state)!
	g.store_field(name, value, lhs.value, result.term, mut state)
}

// increment_field translates `s.field++` and `s.field--` on a mutable local
// struct, including the overflow obligation.
fn (mut g Generator) increment_field(node &flat.Node, lhs &flat.Node, mut state State) ! {
	if lhs.children_count != 1 { return g.failure(node, 'increment requires a local variable') }
	name := g.field_owner(node, lhs, state)!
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
	for key, term in left.fields {
		other := right.fields[key]
		if other != term {
			fields[key] = g.define('(ite ${condition} ${term} ${other})', g.structs[left.record_name][key].typ).term
		}
	}
	return Value{ ...left, fields: fields }
}

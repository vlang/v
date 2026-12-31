module verify

import v.flat

fn (typ Scalar) is_integer() bool {
	return typ in [.integer, .unsigned, .signed8, .signed16, .signed32, .signed64, .unsigned8,
		.unsigned16, .unsigned64, .native_unsigned, .size_integer]
}

fn (typ Scalar) is_scalar() bool {
	return typ == .boolean || typ.is_integer()
}

fn (typ Scalar) is_unsigned() bool {
	return typ in [.unsigned, .unsigned8, .unsigned16, .unsigned64, .native_unsigned]
}

fn (typ Scalar) name() string {
	return match typ {
		.boolean { 'bool' }
		.float32 { 'f32' }
		.float64 { 'f64' }
		.type_parameter { 'type parameter' }
		.integer { 'int' }
		.unsigned { 'u32' }
		.signed8 { 'i8' }
		.signed16 { 'i16' }
		.signed32 { 'i32' }
		.signed64 { 'i64' }
		.unsigned8 { 'u8' }
		.unsigned16 { 'u16' }
		.unsigned64 { 'u64' }
		.native_unsigned { 'uint' }
		.size_integer { 'isize' }
		.array { 'array' }
		.text { 'string' }
		.record { 'struct' }
		.reference { 'reference' }
		.channel { 'channel' }
		.worker { 'thread' }
		.dictionary { 'map' }
		.opaque { 'unmodeled value' }
		.void { 'void' }
	}
}

fn scalar_cast_name(name string) bool {
	return name in ['int', 'uint', 'isize', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64']
}

fn (g &Generator) maximum(typ Scalar) u64 {
	width := g.width(typ)
	if typ.is_unsigned() {
		return if width == 64 { ~u64(0) } else { (u64(1) << u32(width)) - 1 }
	}
	return (u64(1) << u32(width - 1)) - 1
}

fn (g &Generator) actual_type(value Value) Scalar {
	return if value.promoted { Scalar.signed32 } else { value.typ }
}

fn (value Value) is_integer_constant() bool {
	return value.is_literal || value.typed_integer_constant
}

fn (g &Generator) resize(term string, source Scalar, target Scalar) string {
	source_width := g.width(source)
	target_width := g.width(target)
	if source_width == target_width { return term }
	if source_width > target_width { return '((_ extract ${target_width - 1} 0) ${term})' }
	extension := if source.is_unsigned() { 'zero_extend' } else { 'sign_extend' }
	return '((_ ${extension} ${target_width - source_width}) ${term})'
}

fn (g &Generator) stored_value(value Value) Value {
	return Value{
		...value
		term:                   g.resize(value.term, g.actual_type(value), value.typ)
		is_literal:             false
		typed_integer_constant: false
		literal_atom:           false
		promoted:               false
	}
}

fn (g &Generator) promoted_term(value Value) string {
	return g.resize(value.term, g.actual_type(value), .signed32)
}

fn (g &Generator) widen_operand(value Value, target Scalar) Value {
	if value.promoted && g.width(target) < 32 {
		return Value{ ...value, typ: target }
	}
	return Value{ term: g.resize(value.term, g.actual_type(value), target), typ: target }
}

fn (mut g Generator) define_promoted(term string, typ Scalar) Value {
	value := g.define(term, .signed32)
	return Value{ ...value, typ: typ, promoted: true }
}

// range_condition uses signed comparisons at the target int width.
fn (g &Generator) range_condition(site &flat.Node, name string, value Value) ?string {
	_, decl := g.alias_resolution(site, name) or { return none }
	bounds := g.a.node(decl).integer_range()
	if bounds == '' || value.typ != .integer { return none }
	return g.integer_bounds_condition(bounds, value.term)
}

fn (g &Generator) integer_bounds_condition(bounds string, term string) string {
	width := g.width(.integer)
	mut limits := []string{}
	for part in bounds.split('..') {
		number := part.i64()
		limits << if number < 0 {
			'(bvneg (_ bv${-number} ${width}))'
		} else {
			'(_ bv${number} ${width})'
		}
	}
	return '(and (bvsle ${limits[0]} ${term}) (bvsle ${term} ${limits[1]}))'
}

fn (g &Generator) array_range(site &flat.Node) string {
	typ := site.typ_text().trim_left('&')
	if !typ.starts_with('[]') { return '' }
	decl := g.alias_nodes[g.alias_key(site, typ[2..])] or { return '' }
	return g.a.node(decl).integer_range()
}

fn (mut g Generator) register_array_range(site &flat.Node, value Value) {
	bounds := g.array_range(site)
	if bounds != '' && value.element_type == .integer {
		g.array_ranges[value.term] = ArrayRange{ bounds: bounds, length: value.length }
	}
}

// A counterexample can choose any in-bounds index, including one beyond
// the first element. Empty arrays satisfy the implication vacuously.
fn (mut g Generator) check_array_range(node &flat.Node, site &flat.Node, value Value, kind string, mut state State) {
	if value.typ != .array || value.element_type != .integer { return }
	g.check_range_elements(node, g.array_range(site), value, kind, site.typ_text(), mut state)
}

fn (mut g Generator) check_range_elements(node &flat.Node, bounds string, value Value, kind string, name string, mut state State) {
	if bounds == '' { return }
	index := g.fresh_scalar('${kind} element index', .integer)
	element := g.read_element(node, value, index.term)
	condition := g.integer_bounds_condition(bounds, element.term)
	g.safety(node, '${kind} elements in ${name} range', '(=> (bvult ${index.term} ${value.length}) ${condition})', mut state)
}

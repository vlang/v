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
		term:         g.resize(value.term, g.actual_type(value), value.typ)
		is_literal:   false
		literal_atom: false
		promoted:     false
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
	return '(and (bvsle ${limits[0]} ${value.term}) (bvsle ${value.term} ${limits[1]}))'
}

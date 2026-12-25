module types

import v.flat

// bitfield_base_bits reports the storage width and signedness of an integer/bool type
// permitted as the base of a C-compatible bitfield. 0 means the type is not permitted.
fn bitfield_base_bits(typ &Type) (int, bool) {
	clean := unalias_type(*typ)
	if clean is Primitive {
		if clean.props.has(.boolean) {
			return 1, true
		}
		if clean.props.has(.integer) {
			bits := if clean.size == 0 { platform_int_bits() } else { int(clean.size) }
			if bits in [8, 16, 32, 64] {
				return bits, clean.props.has(.unsigned)
			}
		}
		return 0, false
	}
	if clean is Rune {
		return 32, true
	}
	return 0, false
}

// check_bitfield_field validates a `: width` struct field and its optional default value.
fn (mut tc TypeChecker) check_bitfield_field(field_id flat.NodeId, field flat.Node, field_type Type) {
	width := int(field.bit_width())
	if width == 0 {
		return
	}
	pos := tc.struct_field_declaration_pos(field)
	base_bits, unsigned := bitfield_base_bits(&field_type)
	if base_bits == 0 {
		tc.record_error_at(.assignment_mismatch, 'bitfield `${field.value}` requires an integer or bool base type', field_id, pos)
		return
	}
	if base_bits == 1 {
		if width != 1 {
			tc.record_error_at(.assignment_mismatch, 'bool bitfield `${field.value}` must have width 1', field_id, pos)
		}
	} else if width > base_bits {
		tc.record_error_at(.assignment_mismatch, 'bitfield `${field.value}` width ${width} exceeds ${base_bits} bits of its base type', field_id, pos)
		return
	}
	if field.children_count == 0 {
		return
	}
	default_id := tc.a.child(field, 0)
	default_node := tc.a.node(default_id)
	if base_bits == 1 {
		if default_node.kind != .bool_literal {
			tc.record_error_at(.assignment_mismatch, 'bitfield `${field.value}` default must be `true` or `false`', default_id, default_node.pos)
		}
		return
	}
	mut budget := ConstIntBudget{
		left:  const_int_max_work
		names: const_int_max_names
	}
	const_val := tc.const_int_sure(default_id, true, tc.cur_file, true, mut budget) or { return }
	val := const_val.value
	if width < 64 {
		limit := i64(1) << width
		if unsigned {
			if val < 0 || val >= limit {
				tc.record_error_at(.assignment_mismatch, 'default value `${val}` does not fit in unsigned bitfield `${field.value}` of width ${width}', default_id, default_node.pos)
			}
		} else {
			half := i64(1) << (width - 1)
			if val < -half || val >= half {
				tc.record_error_at(.assignment_mismatch, 'default value `${val}` does not fit in signed bitfield `${field.value}` of width ${width}', default_id, default_node.pos)
			}
		}
	}
}

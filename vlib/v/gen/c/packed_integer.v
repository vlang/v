module c

import v.flat
import v.types

// Byte buffers have alignment one and never require a misaligned pointer cast.
// Values crossing an arithmetic boundary use the normal integer carriers.
fn (mut g FlatGen) emit_packed_integer(bits int) {
	size := (bits + 7) / 8
	ct := '__v_packed_u${bits}'
	g.writeln('typedef struct { u8 bytes[${size}]; } ${ct};')
	g.writeln('typedef ${ct} __v_packed_i${bits};')
	for prefix in ['u', 'i'] {
		name := '${prefix}${bits}'
		raw := '__v_${name}'
		g.writeln('static inline ${raw} vbi_read_${name}(const u8 *p, u64 i) {')
		if bits < 64 {
			if bits == 24 {
				g.writeln('u64 x = vbi_load24(p + i * 3);')
			} else {
				g.writeln('u64 x = 0; vbi_load_bits(&x,p,i*${bits},${bits});')
			}
			g.writeln('return ${width_scalar('x', bits, prefix == 'i')}; }')
		} else {
			g.writeln('${raw} x = {{0}}; vbi_load_bits(x.d,p,i*${bits},${bits}); return x; }')
		}
		g.writeln('static inline void vbi_write_${name}(u8 *p, u64 i, ${raw} x) {')
		if bits == 24 {
			g.writeln('vbi_store24(p + i * 3, (u32)x); }')
		} else if bits < 64 {
			g.writeln('u64 w = (u64)x; vbi_store_bits(p,i*${bits},${bits},&w); }')
		} else {
			g.writeln('vbi_store_bits(p,i*${bits},${bits},x.d); }')
		}
		g.writeln('static inline ${raw} vbi_unpack_${name}(${ct} x) { return vbi_read_${name}(x.bytes,0); }')
		g.writeln('static inline ${ct} vbi_pack_${name}(${raw} x) { ${ct} a = {{0}}; vbi_write_${name}(a.bytes,0,x); return a; }')
	}
}

fn width_unpack(expr string, typ &types.Type) string {
	if !types.is_packed_integer(typ) { return expr }
	return 'vbi_unpack_${raw_integer_name(typ)}(${expr})'
}

fn width_pack(expr string, typ &types.Type) string {
	if !types.is_packed_integer(typ) { return expr }
	return 'vbi_pack_${raw_integer_name(typ)}(${expr})'
}

fn raw_integer_name(typ &types.Type) string {
	bits, signed := types.integer_precision(typ) or { return '' }
	return if signed { 'i${bits}' } else { 'u${bits}' }
}

fn (mut g FlatGen) gen_packed_index(node flat.Node, fixed types.ArrayFixed, ptr bool) {
	elem := fixed.elem_type
	name := raw_integer_name(elem)
	if types.is_packed_integer(elem) { g.write('vbi_pack_${name}(') }
	g.write('vbi_read_${name}(')
	if ptr { g.write('*') }
	g.gen_expr(g.a.child(&node, 0))
	g.write(', ')
	g.gen_fixed_array_index(g.a.child(&node, 1), fixed.len.str())
	g.write(')')
	if types.is_packed_integer(elem) { g.write(')') }
}

fn (mut g FlatGen) gen_packed_index_update(index flat.Node, op flat.Op, rhs flat.NodeId) bool {
	if index.kind != .index || index.children_count < 2 { return false }
	base := g.a.child(&index, 0)
	ok, ptr, fixed := fixed_array_index_info(g.usable_expr_type(base))
	if !ok || !fixed.is_packed { return false }
	elem := fixed.elem_type
	name := raw_integer_name(elem)
	data := g.tmp_name()
	pos := g.tmp_name()
	g.write('({ u8 *${data} = ')
	if ptr { g.write('*') }
	g.gen_expr(base)
	g.write('; u64 ${pos} = ')
	g.gen_fixed_array_index(g.a.child(&index, 1), fixed.len.str())
	g.write('; vbi_write_${name}(${data}, ${pos}, ')
	if op == .assign {
		g.write(g.width_operand(rhs, g.usable_expr_type(rhs), elem, false))
	} else {
		inc := op in [.inc, .dec]
		binary := if inc {
			if op == .inc { flat.Op.plus } else { flat.Op.minus }
		} else {
			int128_assign_base_op(op) or { panic('unsupported packed array update') }
		}
		second := if inc {
			width_literal('1', int(flat.integer_width(name)), false) or { '1' }
		} else if binary in int128_shift_ops {
			g.width_count(rhs, g.usable_expr_type(rhs))
		} else {
			g.width_operand(rhs, g.usable_expr_type(rhs), elem, false)
		}
		first := 'vbi_read_${name}(${data}, ${pos})'
		g.write(g.width_arithmetic(binary, elem, first, second))
	}
	g.write('); })')
	return true
}

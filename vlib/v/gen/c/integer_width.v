module c

import v.flat
import v.types
import v.util

// A cast used only as a subexpression can bypass the semantic type interner.
// Combine the spellings from the metadata pass with the declared types.
fn (mut g FlatGen) collect_integer_widths() {
	declared := g.tc.custom_integer_widths()
	if g.integer_widths.len == 0 {
		g.integer_widths = declared
		return
	}
	mut seen := map[int]bool{}
	for width in declared { seen[width] = true }
	for width in g.integer_widths { seen[width] = true }
	g.integer_widths = seen.keys()
	g.integer_widths.sort()
}

// Use private C names. User variables named i1 or u2 remain valid C identifiers.
fn (mut g FlatGen) emit_integer_width_types() {
	widths := g.integer_widths
	if widths.len == 0 { return }
	helpers := $embed_file('integer_width.h').to_string()
	g.writeln(helpers)
	for bits in widths {
		if bits <= 64 {
			carrier := if bits < 8 {
				8
			} else if bits < 16 {
				16
			} else if bits < 32 {
				32
			} else {
				64
			}
			g.writeln('typedef u${carrier} __v_u${bits};')
			g.writeln('typedef i${carrier} __v_i${bits};')
		} else {
			g.writeln('typedef struct { u64 d[${(bits + 63) / 64}]; } __v_u${bits};')
			g.writeln('typedef __v_u${bits} __v_i${bits};')
		}
		g.emit_packed_integer(bits)
	}
}

// Emit wrappers after the V runtime declarations. The shared arithmetic works on
// private copies, and the C compiler sees a constant width at each call site.
fn (mut g FlatGen) emit_integer_width_helpers() {
	for bits in g.integer_widths {
		n := (bits + 63) / 64
		ct := if bits < 64 { 'u64' } else { '__v_u${bits}' }
		div_error := if g.has_builtins {
			'v_panic(_S("division by zero"));'
		} else {
			'__builtin_trap();'
		}
		overflow := if g.has_builtins {
			'v_panic(_S("integer overflow"));'
		} else {
			'__builtin_trap();'
		}
		g.writeln('static inline ${ct} vbi_op_${bits}(${ct} a, ${ct} b, u64 count, int sign, int op, int check) {')
		if bits < 64 {
			g.writeln('a &= vbi_mask(${bits}); b &= vbi_mask(${bits});')
			g.writeln('if ((op == VBI_DIV || op == VBI_MOD) && !b) { ${div_error} }')
			g.writeln('if (!check) return vbi_word(a, op >= VBI_SHL ? count : b, ${bits}, sign, op);')
			g.writeln('u64 out = 0, rem = 0;')
			g.writeln('int bad = vbi_calc(&out, &rem, &a, &b, count, ${bits}, sign, op);')
		} else {
			g.writeln('if ((op == VBI_DIV || op == VBI_MOD) && !vbi_nonzero(b.d, ${n})) { ${div_error} }')
			g.writeln('${ct} out = {{0}}, rem = {{0}};')
			g.writeln('int bad = vbi_calc(out.d, rem.d, a.d, b.d, count, ${bits}, sign, op);')
		}
		g.writeln('if (check && bad) { ${overflow} } return out; }')
		if bits > 64 {
			g.writeln('static inline int vbi_cmp_${bits}(${ct} a, ${ct} b, int sign) { return vbi_cmp(a.d, b.d, ${bits}, sign); }')
			g.writeln('static inline u64 vbi_count_${bits}(${ct} a) { return vbi_count(a.d, ${n}); }')
		}
		if !g.has_builtins { continue }
		// A map's key buffer need not be aligned like the original value.
		key := 'vbi_key_${bits}'
		size := ((bits + 7) / 8).str()
		g.writeln('static inline u64 ${key}_hash(void* p) { u64 h = 14695981039346656037ULL; for (unsigned i = 0; i < ${size}; ++i) h = (h ^ ((u8*)p)[i]) * 1099511628211ULL; return h; }')
		g.writeln('static inline bool ${key}_eq(void* a, void* b) { return !memcmp(a,b,${size}); }')
		g.writeln('static inline void ${key}_clone(void* d, void* s) { memcpy(d,s,${size}); }')
		for prefix in ['i', 'u'] {
			name := '${prefix}${bits}'
			typ := types.builtin_type_value(name)
			storage := g.value_c_type(typ)
			g.writeln('static inline string ${name}__str_base(${storage} value, int base) {')
			g.writeln('__v_${name} a = ${width_unpack('value', typ)};')
			g.writeln('if (base < 2 || base > 36) v_panic(_S("invalid integer base"));')
			if bits < 64 { g.writeln('u64 word = (u64)a & vbi_mask(${bits});') }
			ptr := if bits < 64 { '&word' } else { 'a.d' }
			g.writeln('u8 *p = malloc_noscan(${bits + 2});')
			g.writeln('int len = vbi_format(p, ${ptr}, ${bits}, ${int(prefix == 'i')} && base == 10, base);')
			g.writeln('return (string){.str=p, .len=len, .is_lit=0}; }')
			for method, base in {
				'str': 10
				'hex': 16
				'bin': 2
			} {
				g.writeln('static inline string ${name}__${method}(${storage} a) { return ${name}__str_base(a, ${base}); }')
			}
		}
	}
}

fn width_op(op flat.Op) string {
	return match op {
		.plus { 'VBI_ADD' }
		.minus { 'VBI_SUB' }
		.mul { 'VBI_MUL' }
		.div { 'VBI_DIV' }
		.mod { 'VBI_MOD' }
		.amp { 'VBI_AND' }
		.pipe { 'VBI_OR' }
		.xor { 'VBI_XOR' }
		.left_shift { 'VBI_SHL' }
		.right_shift { 'VBI_SHR' }
		.right_shift_unsigned { 'VBI_USHR' }
		else { '' }
	}
}

fn width_scalar(expr string, bits int, signed bool) string {
	if signed { return '((__v_i${bits})vbi_signed((u64)(${expr}), ${bits}))' }
	return '((__v_u${bits})((u64)(${expr}) & vbi_mask(${bits})))'
}

fn width_literal(text string, bits int, signed bool) ?string {
	limbs := util.integer_bits(text, bits, signed)?
	if bits < 64 {
		if signed && limbs[0] & (u64(1) << (bits - 1)) != 0 {
			return '((__v_i${bits})(-${(u64(1) << bits) - limbs[0]}LL))'
		}
		return '((__v_${if signed { 'i' } else { 'u' }}${bits})${limbs[0]}ULL)'
	}
	mut used := limbs.len
	for used > 1 && limbs[used - 1] == 0 { used-- }
	words := limbs[..used].map(it.str() + 'ULL').join(', ')
	return '((__v_u${bits}){{${words}}})'
}

fn (g &FlatGen) width_literal_text(id flat.NodeId) ?string {
	node := g.a.nodes[int(id)]
	if node.kind == .int_literal { return node.value }
	if node.kind == .paren { return g.width_literal_text(g.a.child(&node, 0)) }
	if node.kind == .prefix && node.op in [.minus, .plus] {
		text := g.width_literal_text(g.a.child(&node, 0))?
		return if node.op == .minus { '-' + text } else { text }
	}
	return none
}

// Convert through unsigned limbs, evaluating the input exactly once. Native
// and portable 128-bit values cross this boundary through their existing ABI.
fn (mut g FlatGen) width_conversion(expr string, src types.Type, dst types.Type, checked bool) string {
	from, from_signed := types.integer_precision(src) or { return expr }
	bits, signed := types.integer_precision(dst) or { return expr }
	if bits == from && signed == from_signed { return expr }
	if !checked && bits < 64 && from <= 64 && types.is_custom_integer(dst) {
		return width_scalar(expr, bits, signed)
	}
	if !checked && bits <= 64 && from < 64 && !types.is_custom_integer(dst) {
		return '((${g.value_c_type(dst)})(${expr}))'
	}
	tmp := g.tmp_name()
	ct := if types.is_custom_integer(dst) {
		'__v_' + raw_integer_name(dst)
	} else {
		g.value_c_type(dst)
	}
	mut code := '({ '
	mut arg := '${tmp}_in'
	if from <= 64 {
		code += 'u64 ${arg} = (u64)(${expr}) & vbi_mask(${from}); '
		arg = '&' + arg
	} else if from == 128 {
		x := if from_signed { '__v_u128_from_i128(${expr})' } else { expr }
		code += 'u128 ${tmp}_v = ${x}; u64 ${arg}[2] = {__v_u128_to_u64(${tmp}_v), __v_u128_to_u64(__v_u128_shr(${tmp}_v, 64))}; '
	} else {
		code += '__v_u${from} ${arg} = ${expr}; '
		arg += '.d'
	}
	mut out := '${tmp}_out'
	if bits <= 64 {
		code += 'u64 ${out}; '
		out = '&' + out
	} else if bits == 128 {
		code += 'u64 ${out}[2]; '
	} else {
		code += '${ct} ${out}; '
		out += '.d'
	}
	conversion := 'vbi_convert(${out}, ${bits}, ${int(signed)}, ${arg}, ${from}, ${int(from_signed)})'
	if checked {
		code += 'if (${conversion}) v_panic(_S("integer cast overflow")); '
	} else {
		code += conversion + '; '
	}
	if bits <= 64 {
		value := if signed { 'vbi_signed(${tmp}_out, ${bits})' } else { '${tmp}_out' }
		code += '(${ct})(${value}); })'
	} else if bits == 128 {
		value := '__v_u128_make(${out}[1], ${out}[0])'
		code += if signed { '__v_i128_from_u128(${value}); })' } else { '${value}; })' }
	} else {
		code += '${tmp}_out; })'
	}
	return code
}

fn (mut g FlatGen) width_operand(id flat.NodeId, src types.Type, dst types.Type, checked bool) string {
	if text := g.width_literal_text(id) {
		bits, signed := types.integer_precision(dst) or { return g.expr_to_string(id) }
		if types.is_custom_integer(dst) {
			if result := width_literal(text, bits, signed) { return result }
		}
	}
	return g.width_conversion(width_unpack(g.expr_to_string(id), src), src, dst, checked)
}

fn (mut g FlatGen) gen_width_cast(target types.Type, id flat.NodeId, source types.Type, explicit bool) bool {
	if !types.is_custom_integer(target) && !types.is_custom_integer(source) { return false }
	if !types.unalias_type(target).is_integer() || !types.unalias_type(source).is_integer() {
		return false
	}
	if !explicit && target == source && g.a.nodes[int(id)].kind != .int_literal { return false }
	g.write(width_pack(g.width_operand(id, source, target, explicit && g.cast_checks_active()), target))
	return true
}

fn (mut g FlatGen) width_count(id flat.NodeId, typ types.Type) string {
	expr := width_unpack(g.expr_to_string(id), typ)
	bits, signed := types.integer_precision(typ) or { return expr }
	if bits <= 64 { return '(u64)(${expr})' }
	if bits == 128 {
		x := if signed { '__v_u128_from_i128(${expr})' } else { expr }
		tmp := g.tmp_name()
		return '({ u128 ${tmp} = ${x}; __v_u128_to_u64(__v_u128_shr(${tmp}, 64)) ? ~(u64)0 : __v_u128_to_u64(${tmp}); })'
	}
	return 'vbi_count_${bits}(${expr})'
}

fn (g &FlatGen) width_arithmetic(op flat.Op, typ types.Type, lhs string, rhs string) string {
	bits, signed := types.integer_precision(typ) or { return lhs }
	shift := op in int128_shift_ops
	check := if shift { g.user_overflow_checks_active() } else { g.overflow_checks_active() }
	if bits == 24 && !check && op in [.plus, .minus] {
		operator := if op == .plus { '+' } else { '-' }
		value := '(((u32)(${lhs}) ${operator} (u32)(${rhs})) & 0xffffffu)'
		return if signed { width_scalar(value, bits, true) } else { value }
	}
	zero := if bits < 64 { '0' } else { '((__v_u${bits}){{0}})' }
	second := if shift { zero } else { rhs }
	count := if shift { rhs } else { '0' }
	value := 'vbi_op_${bits}(${lhs}, ${second}, ${count}, ${int(signed)}, ${width_op(op)}, ${int(check)})'
	if bits > 64 { return value }
	return width_scalar(value, bits, signed && op != .right_shift_unsigned)
}

fn (mut g FlatGen) gen_width_infix(id flat.NodeId, node flat.Node, left flat.NodeId, right flat.NodeId, lt types.Type, rt types.Type) bool {
	if !types.is_custom_integer(lt) && !types.is_custom_integer(rt) { return false }
	op := node.op
	if op !in int128_arith_ops && op !in int128_comparison_ops && op !in int128_shift_ops {
		return false
	}
	if !types.unalias_type(lt).is_integer() || !types.unalias_type(rt).is_integer() { return false }
	mut typ := *g.usable_expr_type(id)
	if op in int128_shift_ops {
		typ = lt
	} else if op in int128_comparison_ops {
		if g.width_literal_text(right) != none {
			typ = lt
		} else if g.width_literal_text(left) != none {
			typ = rt
		} else {
			typ = types.infix_integer_promotion_type(lt, rt) or { lt }
		}
	}
	if !types.is_custom_integer(typ) {
		if (types.is_packed_integer(lt) || types.is_packed_integer(rt)) && int128_signedness(typ) == none {
			lhs := width_unpack(g.expr_to_string(left), lt)
			rhs := width_unpack(g.expr_to_string(right), rt)
			g.write('((${lhs}) ${g.op_str(op)} (${rhs}))')
			return true
		}
		return false
	}
	lhs := g.width_operand(left, lt, typ, false)
	rhs := if op in int128_shift_ops {
		g.width_count(right, rt)
	} else {
		g.width_operand(right, rt, typ, false)
	}
	if op in int128_comparison_ops {
		bits, signed := types.integer_precision(typ) or { return false }
		if bits > 64 {
			g.write('(vbi_cmp_${bits}(${lhs}, ${rhs}, ${int(signed)}) ${g.op_str(op)} 0)')
		} else {
			g.write('((${lhs}) ${g.op_str(op)} (${rhs}))')
		}
	} else {
		g.write(width_pack(g.width_arithmetic(op, typ, lhs, rhs), typ))
	}
	return true
}

fn (mut g FlatGen) gen_width_prefix(op flat.Op, id flat.NodeId) bool {
	if op !in [.minus, .bit_not] { return false }
	typ := g.usable_expr_type(id)
	if !types.is_custom_integer(typ) { return false }
	bits, _ := types.integer_precision(typ) or { return false }
	value := width_unpack(g.expr_to_string(id), typ)
	if op == .bit_not {
		all := width_literal('-1', bits, false) or { return false }
		g.write(width_pack(g.width_arithmetic(.xor, typ, value, all), typ))
	} else {
		zero := width_literal('0', bits, false) or { return false }
		g.write(width_pack(g.width_arithmetic(.minus, typ, zero, value), typ))
	}
	return true
}

fn (mut g FlatGen) gen_width_update(op flat.Op, id flat.NodeId, rhs flat.NodeId, typ types.Type, rt types.Type) bool {
	if !types.is_custom_integer(typ) { return false }
	if g.a.nodes[int(id)].kind == .index && g.gen_packed_index_update(g.a.nodes[int(id)], op, rhs) {
		if op !in [.inc, .dec] { g.write('; ') }
		return true
	}
	inc := op in [.inc, .dec]
	base := if inc {
		if op == .inc { flat.Op.plus } else { flat.Op.minus }
	} else {
		int128_assign_base_op(op) or { return false }
	}
	bits, _ := types.integer_precision(typ) or { return false }
	second := if inc {
		width_literal('1', bits, false) or { return false }
	} else if base in int128_shift_ops {
		g.width_count(rhs, rt)
	} else {
		g.width_operand(rhs, rt, typ, false)
	}
	tmp := g.tmp_name()
	target := g.expr_to_string(id)
	address := if g.a.nodes[int(id)].kind == .ident && g.current_param_is_mut(g.a.nodes[int(id)].value) {
		target
	} else {
		'&(${target})'
	}
	first := width_unpack('*' + tmp, typ)
	result := width_pack(g.width_arithmetic(base, typ, first, second), typ)
	g.write('({ ${g.value_c_type(typ)}* ${tmp} = ${address}; *${tmp} = ${result}; })')
	if !inc { g.write('; ') }
	return true
}

fn (mut g FlatGen) width_compound_value(op flat.Op, typ types.Type, lhs string, rhs flat.NodeId) string {
	rt := g.usable_expr_type(rhs)
	second := if op in int128_shift_ops {
		g.width_count(rhs, rt)
	} else {
		g.width_operand(rhs, rt, typ, false)
	}
	return width_pack(g.width_arithmetic(op, typ, width_unpack(lhs, typ), second), typ)
}

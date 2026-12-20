module fastc

import v.flat
import v.scanner
import v.token
import v.util
import v.pref

// Avoid enabling the packed expression path for identifiers such as
// `packed_values` or declarations like `packed := 1`.
fn fastc_has_packed_attribute(source string) bool {
	mut offset := 0
	for {
		pos := source.index_after('packed', offset) or { return false }
		offset = pos + 'packed'.len
		for offset < source.len && source[offset].is_space() { offset++ }
		if offset < source.len && source[offset] == `:`
			&& (offset + 1 == source.len || source[offset + 1] != `=`) {
			return true
		}
	}
	return false
}

fn fastc_packed_name(info flat.PackedArray) string {
	return 'VfpArray_${info.len}_${flat.source_type_name(info.elem)}'
}

fn fastc_packed_info(typ u32) ?flat.PackedArray {
	name := flat.source_type_name(fastc_trim_pointer_type(typ))
	if !name.starts_with('VfpArray_') { return none }
	count := name[9..].all_before('_')
	elem := name.all_after_last('_')
	return flat.packed_array(flat.source_type_id(flat.packed_array_name(count, elem)))
}

// The opening bracket has already been consumed. Commit the lookahead
// only after recognizing a complete packed initializer or type annotation.
fn fastc_scan_packed_type(mut scan scanner.Scanner) ?flat.PackedArray {
	mut probe := scan
	mut tok := probe.scan()
	mut size := ''
	if tok == .number {
		size = probe.lit
		tok = probe.scan()
	}
	if tok != .rsbr || probe.scan() != .name { return none }
	elem := probe.lit
	if probe.scan() != .lcbr || probe.scan() != .name { return none }
	count := probe.packed_array_length(size)?
	info := flat.packed_array(flat.source_type_id(flat.packed_array_name(count, elem)))?
	if count != info.len.str() { return none }
	scan = probe
	return info
}

// FastC works directly from tokens. Share the portable arithmetic primitives
// with C, sizing the temporary words for the largest width in these sources.
fn fastc_packed_runtime(sources []FastcSourceFile, prefs &pref.Preferences) string {
	mut width := 0
	mut declarations := map[string]string{}
	for file in sources {
		if !fastc_has_packed_attribute(file.source) { continue }
		mut scan := scanner.new_scanner(prefs, .normal)
		scan.init(token.File.unindexed(file.path, file.source.len), file.source)
		for {
			tok := scan.scan()
			if tok == .eof { break }
			if tok == .name && flat.is_custom_integer_name(scan.lit) {
				bits := int(flat.integer_width(scan.lit))
				if bits > width { width = bits }
			}
			if tok != .lsbr { continue }
			info := fastc_scan_packed_type(mut scan) or { continue }
			if info.bits > width { width = info.bits }
			name := fastc_packed_name(info)
			declarations[name] = 'typedef struct { u8 data[${info.bytes}]; } ${name};'
		}
	}
	if declarations.len == 0 { return '' }
	return '\n' + $embed_file('../c/integer_width.h').to_string() +
		'\n#define VFP_WORDS ${(width + 63) / 64}\n' + $embed_file('packed_integer.h').to_string() +
		'\n' + declarations.values().join('\n') + '\n'
}

fn (mut g Parser) packed_declaration(name string, is_mut bool, info flat.PackedArray) {
	g.next()
	g.consume_statement_end()
	typ := fastc_packed_name(info)
	g.set_scoped_local(name, FastcLocal{ typ: flat.source_type_id(typ), is_mut: is_mut })
	g.write_line('${typ} ${fastc_c_value_identifier(name)} = {0};')
}

fn (g &Parser) packed_local(name string) ?flat.PackedArray {
	local := g.locals[name] or { return none }
	return fastc_packed_info(local.typ)
}

fn (g &Parser) packed_field(name string, field string) ?flat.PackedArray {
	local := g.locals[name] or { return none }
	fields := g.struct_fields[flat.source_type_name(fastc_trim_pointer_type(local.typ))] or { return none }
	return fastc_packed_info(fields.type_id(field)?)
}

// A bare array is a normal C aggregate. Intercept only reads of its
// elements and the logical length, including on an inline struct field.
fn (g &Parser) packed_access_follows() bool {
	if g.tok != .name || g.lit !in g.locals { return false }
	mut look := g.s
	next := look.scan()
	if next !in [.dot, .lsbr] { return false }
	if g.packed_local(g.lit) != none { return true }
	if next != .dot || look.scan() != .name || g.packed_field(g.lit, look.lit) == none {
		return false
	}
	return look.scan() in [.dot, .lsbr]
}

fn (g &Parser) packed_base(name string) string {
	c_name := fastc_c_value_identifier(name)
	return if g.locals[name].is_reference { '(*${c_name})' } else { c_name }
}

// Counts and indices are bounded before narrowing. A nonzero upper limb
// must never turn a large count or an invalid index into zero.
fn (mut g Parser) packed_count(stops []token.Token) !string {
	mut scan := g.s
	mut tok := g.tok
	mut name := g.lit
	// Inspect the whole expression before consuming any operand. In particular,
	// 1 + wide and wide + 1 must take the same multiword path. Nested indices
	// and explicit scalar casts are separate conversion boundaries.
	mut depth := 0
	mut nested := 0
	mut previous := token.Token.unknown
	for tok != .eof {
		if depth == 0 && tok in stops { break }
		if tok in [.lsbr, .lpar] {
			depth++
			if nested == 0 && (tok == .lsbr || previous == .name) { nested = depth }
		} else if tok in [.rsbr, .rpar] {
			if depth == 0 { break }
			if depth == nested { nested = 0 }
			depth--
		} else if nested == 0 && tok == .name && previous != .dot {
			if info := g.packed_wide_operand(name, scan) {
				raw := g.packed_wide_expr(info, .lowest)!
				return 'vfp_count(${raw}, ${info.bits})'
			}
		}
		previous = tok
		end := scan.pos
		tok = scan.scan()
		if depth == 0 && !previous.is_infix() && fastc_source_range_has_newline(scan.src, end, scan.pos) {
			break
		}
		name = scan.lit
	}
	return g.read_expression(stops)
}

fn (mut g Parser) packed_index(info flat.PackedArray) !string {
	g.expect(.lsbr)!
	index := g.packed_count([token.Token.rsbr])!
	g.expect(.rsbr)!
	return '((u64)builtin__v_fixed_index((i64)(${index}), ${info.len}) * ${info.bits})'
}

fn fastc_packed_word(code string, info flat.PackedArray) string {
	if flat.source_type_name(info.elem)[0] == `i` {
		return 'vbi_signed((u64)(${code}), ${info.bits})'
	}
	return '((u64)(${code}) & vbi_mask(${info.bits}))'
}

fn fastc_packed_opcode(op token.Token) ?string {
	return match op {
		.plus, .plus_assign, .inc { 'VBI_ADD' }
		.minus, .minus_assign, .dec { 'VBI_SUB' }
		.mul, .mul_assign { 'VBI_MUL' }
		.div, .div_assign { 'VBI_DIV' }
		.mod, .mod_assign { 'VBI_MOD' }
		.amp, .and_assign { 'VBI_AND' }
		.pipe, .or_assign { 'VBI_OR' }
		.xor, .xor_assign { 'VBI_XOR' }
		.left_shift, .left_shift_assign { 'VBI_SHL' }
		.right_shift, .right_shift_assign { 'VBI_SHR' }
		.right_shift_unsigned, .right_shift_unsigned_assign { 'VBI_USHR' }
		else { none }
	}
}

// Identify a wide scalar before ordinary FastC expression inference can
// narrow it to a machine word. Bare packed arrays remain aggregate values.
fn (g &Parser) packed_wide_operand(name string, scan scanner.Scanner) ?flat.PackedArray {
	mut look := scan
	if local := g.locals[name] {
		if info := g.packed_local(name) {
			if info.bits > 64 && look.scan() == .lsbr { return info }
			return none
		}
		raw := flat.source_type_name(local.typ)
		if flat.is_custom_integer_name(raw) && flat.integer_width(raw) > 64 {
			return flat.PackedArray{ elem: local.typ, bits: int(flat.integer_width(raw)) }
		}
		if look.scan() == .dot && look.scan() == .name {
			info := g.packed_field(name, look.lit)?
			if info.bits > 64 && look.scan() == .lsbr { return info }
		}
	} else if flat.is_custom_integer_name(name) && flat.integer_width(name) > 64 && look.scan() == .lpar {
		return flat.PackedArray{ elem: flat.source_type_id(name), bits: int(flat.integer_width(name)) }
	}
	return none
}

fn (mut g Parser) packed_wide_value(info flat.PackedArray) !(string, bool) {
	raw := g.packed_wide_expr(info, .lowest)!
	if g.tok !in [.eq, .ne, .lt, .gt, .le, .ge] { return raw, false }
	op := g.tok.str()
	g.next()
	other := g.packed_wide_expr(info, .sum)!
	signed := flat.source_type_name(info.elem)[0] == `i`
	return '(vfp_compare(${raw}, ${other}, ${info.bits}, ${int(signed)}) ${op} 0)', true
}

// A wide expression uses the existing token binding powers, keeping all
// limbs until an explicit cast or a store. No C extended integer is needed.
fn (mut g Parser) packed_wide_expr(info flat.PackedArray, min_bp token.BindingPower) !string {
	signed := flat.source_type_name(info.elem)[0] == `i`
	mut code := ''
	if g.tok == .lpar {
		g.next()
		code = g.packed_wide_expr(info, .lowest)!
		g.expect(.rpar)!
	} else if g.tok == .number {
		words := util.integer_bits(g.lit, info.bits, signed) or { return g.unsupported('out-of-range packed literal') }
		code = '((VfpValue){{${words.map(it.str() + 'ULL').join(',')}}})'
		g.next()
	} else if g.tok == .minus || g.tok == .bit_not {
		op := g.tok
		g.next()
		child := g.packed_wide_expr(info, .power)!
		first := if op == .minus { '0' } else { '-1' }
		operator := if op == .minus { 'VBI_SUB' } else { 'VBI_XOR' }
		code = 'vfp_op(vfp_int(${first}, ${info.bits}), ${child}, ${info.bits}, ${int(signed)}, ${operator})'
	} else if g.tok == .name {
		name := g.lit
		g.next()
		if source := g.packed_local(name) {
			if source.elem != info.elem { return g.unsupported('mixed-width packed operands') }
			index := g.packed_index(source)!
			code = 'vfp_read(${g.packed_base(name)}.data, ${index}, ${info.bits})'
		} else if g.tok == .dot {
			g.next()
			field := g.lit
			source := g.packed_field(name, field) or { return g.unsupported('packed field') }
			if source.elem != info.elem { return g.unsupported('mixed-width packed operands') }
			g.next()
			index := g.packed_index(source)!
			code = 'vfp_read(${g.packed_base(name)}.${fastc_c_value_identifier(field)}.data, ${index}, ${info.bits})'
		} else if name == flat.source_type_name(info.elem) {
			g.expect(.lpar)!
			code = g.packed_wide_expr(info, .lowest)!
			g.expect(.rpar)!
		} else if local := g.locals[name] {
			variable := fastc_c_value_identifier(name)
			code = if local.typ == info.elem {
				variable
			} else if fastc_is_unsigned_integer_type(g.underlying_alias_type(local.typ)) {
				'vfp_uint(${variable}, ${info.bits})'
			} else {
				'vfp_int(${variable}, ${info.bits})'
			}
		} else {
			return g.unsupported('packed integer operand `${name}`')
		}
	} else {
		return g.unsupported('wide integer operand')
	}
	return g.packed_wide_tail(code, info, min_bp)
}

fn (mut g Parser) packed_wide_tail(lhs string, info flat.PackedArray, min_bp token.BindingPower) !string {
	signed := flat.source_type_name(info.elem)[0] == `i`
	mut code := lhs
	for g.tok.is_infix() && int(g.tok.left_binding_power()) >= int(min_bp) {
		op := g.tok
		operator := fastc_packed_opcode(op) or { break }
		g.next()
		rhs := g.packed_wide_expr(info, op.right_binding_power())!
		code = 'vfp_op(${code}, ${rhs}, ${info.bits}, ${int(signed)}, ${operator})'
	}
	return code
}

fn (mut g Parser) packed_update(name string, base string, info flat.PackedArray) ! {
	if !g.locals[name].is_mut { return g.unsupported('assignment to an immutable packed array') }
	addr := base + '.data'
	index := g.packed_index(info)!
	op := g.tok
	if !op.is_assignment() && op !in [.inc, .dec] { return g.unsupported('packed assignment') }
	g.next()
	temporary := g.temporary_name('packed_offset')
	g.write_line('{ u64 ${temporary} = ${index};')
	old := g.temporary_name('packed_old')
	if op != .assign {
		g.write_line('VfpValue ${old} = vfp_read(${addr}, ${temporary}, ${info.bits});')
	}
	rhs := g.packed_update_value(info, op, old)!
	g.write_line('vfp_write(${addr}, ${temporary}, ${info.bits}, ${rhs}); }')
	g.consume_statement_end()
}

fn (mut g Parser) packed_scalar_update(target string, local FastcLocal) ! {
	if !local.is_mut { return g.unsupported('assignment to an immutable local') }
	elem := local.packed_elem
	bits := int(flat.integer_width(flat.source_type_name(elem)))
	info := flat.PackedArray{ elem: elem, bits: bits }
	op := g.tok
	g.next()
	old := 'vfp_int((i64)(${target}), ${bits})'
	rhs := g.packed_update_value(info, op, old)!
	result := fastc_packed_word('(${rhs}).d[0]', info)
	g.write_line('${target} = ${result};')
	g.consume_statement_end()
}

fn (mut g Parser) packed_update_value(info flat.PackedArray, op token.Token, old string) !string {
	mut rhs := if op in [.inc, .dec] {
		'vfp_int(1, ${info.bits})'
	} else if info.bits > 64 {
		g.packed_wide_expr(info, .lowest)!
	} else {
		stops := [token.Token.semicolon, token.Token.rcbr]
		shift := op in [.left_shift_assign, .right_shift_assign, .right_shift_unsigned_assign]
		value := if shift { g.packed_count(stops)! } else { g.read_expression(stops)! }
		bits := if shift { 64 } else { info.bits }
		'vfp_int((i64)(${value}), ${bits})'
	}
	if op != .assign {
		operator := fastc_packed_opcode(op) or { return g.unsupported('packed update operator') }
		signed := flat.source_type_name(info.elem)[0] == `i`
		rhs = 'vfp_op(${old}, ${rhs}, ${info.bits}, ${int(signed)}, ${operator})'
	}
	return rhs
}

fn (mut g Parser) packed_atom() !FastcExpressionToken {
	mut code := ''
	mut typ := flat.source_type_i64
	if g.tok == .key_sizeof {
		g.next()
		g.expect(.lpar)!
		if g.tok == .lsbr {
			if info := fastc_scan_packed_type(mut g.s) {
				g.next()
				code = info.bytes.str()
			}
		}
		if code == '' {
			name := g.lit
			if name in g.locals {
				code = 'sizeof(${g.packed_base(name)})'
				g.next()
			} else {
				operand := g.parse_type()!
				code = 'sizeof(${fastc_output_c_type(flat.source_type_name(operand))})'
			}
		}
		g.expect(.rpar)!
	} else if info := g.packed_wide_operand(g.lit, g.s) {
		raw, comparison := g.packed_wide_value(info)!
		if comparison {
			code = raw
			typ = flat.source_type_bool
		} else {
			code = '((i64)(${raw}).d[0])'
		}
	} else if g.packed_access_follows() {
		root := g.lit
		mut name := g.packed_base(root)
		info := g.packed_local(root) or {
			g.next()
			g.expect(.dot)!
			name += '.' + fastc_c_value_identifier(g.lit)
			g.packed_field(root, g.lit) or { return g.unsupported('packed field') }
		}
		mut look := g.s
		if look.scan() == .dot {
			g.next()
			g.next()
			if g.lit != 'len' { return g.unsupported('packed field `${g.lit}`') }
			code = info.len.str()
			g.next()
		} else {
			g.next()
			index := g.packed_index(info)!
			read := 'vfp_read(${name}.data, ${index}, ${info.bits})'
			code = fastc_packed_word(read + '.d[0]', info)
			typ = info.elem
		}
	} else {
		name := g.lit
		bits := int(flat.integer_width(name))
		if bits == 0 || bits > 64 { return g.unsupported('packed cast `${name}`') }
		g.next()
		g.expect(.lpar)!
		value := g.read_expression([token.Token.rpar])!
		g.expect(.rpar)!
		code = fastc_packed_word(value, flat.PackedArray{ elem: flat.source_type_id(name), bits: bits })
		typ = flat.source_type_id(name)
	}
	return FastcExpressionToken{ tok: .name, lit: code, source: unsafe { fastc_token_source(code) }, typ: typ }
}

// Keep the element type on an indexed read until arithmetic has been lowered.
// Reduce the innermost operations first so that each intermediate wraps before
// a surrounding cast, comparison or operation of a different width.
fn (g &Parser) lower_packed_scalars(mut tokens []FastcExpressionToken) bool {
	// Scalar locals use ordinary C carriers. Restore their declared precision
	// while processing operations on values copied out of a packed array.
	for i, item in tokens {
		if item.tok != .name || item.has_source() || (i > 0 && tokens[i - 1].tok == .dot) {
			continue
		}
		local := g.locals[item.lit] or { continue }
		if local.packed_elem == 0 { continue }
		code := fastc_c_value_identifier(item.lit)
		tokens[i] = FastcExpressionToken{
			tok:    .name
			lit:    code
			source: unsafe { fastc_token_source(code) }
			typ:    local.packed_elem
		}
	}
	mut changed := false
	for {
		mut reduced := false
		for i, item in tokens {
			if item.tok == .bit_not || (item.tok == .minus && fastc_token_is_prefix_operator(tokens, i)) {
				end := fastc_power_right_operand_end(tokens, i)
				if end <= i + 1 { continue }
				operand := fastc_strip_paren_tokens(tokens[i + 1..end])
				typ := fastc_packed_scalar_type(operand)
				if typ == 0 { continue }
				bits := int(flat.integer_width(flat.source_type_name(typ)))
				arg := g.render_raw_expression_tokens(operand) or { continue }
				op := if item.tok == .bit_not { '~' } else { '-' }
				code := fastc_packed_word('${op}((u64)(${arg}))', flat.PackedArray{ elem: typ, bits: bits })
				tokens[i] = FastcExpressionToken{
					tok:    .name
					lit:    code
					source: unsafe { fastc_token_source(code) }
					typ:    typ
				}
				tokens.delete_many(i + 1, end - i - 1)
				reduced = true
				changed = true
				break
			}
			if i == 0 || i + 1 >= tokens.len || !item.tok.is_infix()
				|| fastc_token_is_prefix_operator(tokens, i) {
				continue
			}
			op := fastc_packed_opcode(item.tok) or { continue }
			start := fastc_power_left_operand_start(tokens, i)
			end := fastc_power_right_operand_end(tokens, i)
			if start < 0 || end <= i + 1 { continue }
			// A stronger adjacent operator owns one of these operands. At
			// equal precedence the operator on the left takes priority.
			if start > 0 && tokens[start - 1].tok.is_infix()
				&& !fastc_token_is_prefix_operator(tokens, start - 1)
				&& int(tokens[start - 1].tok.left_binding_power()) >= int(item.tok.left_binding_power()) {
				continue
			}
			if end < tokens.len && tokens[end].tok.is_infix()
				&& int(tokens[end].tok.left_binding_power()) > int(item.tok.left_binding_power()) {
				continue
			}
			left := fastc_strip_paren_tokens(tokens[start..i])
			right := fastc_strip_paren_tokens(tokens[i + 1..end])
			lt := fastc_packed_scalar_type(left)
			rt := fastc_packed_scalar_type(right)
			shift := item.tok in [.left_shift, .right_shift, .right_shift_unsigned]
			if lt == 0 && (shift || rt == 0) { continue }
			mut typ := lt
			if !shift {
				if lt == 0 && fastc_integer_literal_operand(left) == none { continue }
				if rt == 0 && fastc_integer_literal_operand(right) == none { continue }
				if lt == 0 || (rt != 0 && flat.integer_width(flat.source_type_name(rt)) >
					flat.integer_width(flat.source_type_name(lt))) {
					typ = rt
				}
			}
			name := flat.source_type_name(typ)
			bits := int(flat.integer_width(name))
			signed := name[0] == `i`
			lhs := g.render_raw_expression_tokens(left) or { continue }
			rhs := g.render_raw_expression_tokens(right) or { continue }
			count_bits := if shift { 64 } else { bits }
			raw := 'vfp_op(vfp_int((i64)(${lhs}), ${bits}), vfp_int((i64)(${rhs}), ${count_bits}), ${bits}, ${int(signed)}, ${op}).d[0]'
			if item.tok == .right_shift_unsigned { typ = flat.source_type_id('u${bits}') }
			code := fastc_packed_word(raw, flat.PackedArray{ elem: typ, bits: bits })
			tokens[start] = FastcExpressionToken{
				tok:    .name
				lit:    code
				source: unsafe { fastc_token_source(code) }
				typ:    typ
			}
			tokens.delete_many(start + 1, end - start - 1)
			reduced = true
			changed = true
			break
		}
		if !reduced { break }
	}
	// The ordinary FastC renderer expects scalar C carrier types.
	for mut item in tokens {
		if item.typ == 0 || !item.has_source() { continue }
		name := flat.source_type_name(item.typ)
		if flat.is_custom_integer_name(name) && flat.integer_width(name) < 64 {
			item.packed_elem = item.typ
			item.typ = if name[0] == `u` { flat.source_type_u64 } else { flat.source_type_i64 }
		}
	}
	return changed
}

fn fastc_packed_scalar_type(tokens []FastcExpressionToken) u32 {
	if tokens.len != 1 || !tokens[0].has_source() || tokens[0].typ == 0 { return 0 }
	name := flat.source_type_name(tokens[0].typ)
	if !flat.is_custom_integer_name(name) || flat.integer_width(name) > 64 { return 0 }
	return tokens[0].typ
}

fn (mut g Parser) packed_for(info flat.PackedArray, key string, value string) ! {
	name := g.packed_base(g.lit) + '.data'
	g.next()
	g.expect(.lcbr)!
	index := if value == '' || key == '_' {
		g.temporary_name('packed_index')
	} else {
		fastc_c_value_identifier(key)
	}
	elem := if value == '' { key } else { value }
	if elem != '_' && elem in g.locals { return g.unsupported('redeclaration of `${elem}`') }
	g.write_line('for (i64 ${index} = 0; ${index} < ${info.len}; ++${index}) {')
	if value != '' && key != '_' { g.locals[key] = FastcLocal{ typ: flat.source_type_i64 } }
	g.indent++
	if elem != '_' {
		read := 'vfp_read(${name}, ${index} * ${info.bits}, ${info.bits})'
		if info.bits > 64 {
			g.write_line('VfpValue ${fastc_c_value_identifier(elem)} = ${read};')
			g.locals[elem] = FastcLocal{ typ: info.elem }
		} else {
			word := fastc_packed_word(read + '.d[0]', info)
			g.write_line('i64 ${fastc_c_value_identifier(elem)} = ${word};')
			g.locals[elem] = FastcLocal{ typ: flat.source_type_i64, packed_elem: info.elem }
		}
	}
	_ = g.parse_loop_block_body()!
	g.indent--
	if value != '' && key != '_' { g.locals.delete(key) }
	if elem != '_' { g.locals.delete(elem) }
	g.write_line('}')
}

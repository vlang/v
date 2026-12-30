module c

import v.flat
import v.types

// gen_string_interp emits string interp output for c.
fn (mut g FlatGen) gen_string_interp(node flat.Node) {
	if node.value == '__v_string_join' {
		g.gen_string_join(node)
		return
	}
	n := node.children_count
	if n == 0 {
		sid := g.intern_string('')
		g.write_string_literal_ref(sid)
		return
	}
	g.write('string_plus_many(${n}, ${g.cpp_copy_source_prefix()}(string[${n}]){')
	for i in 0 .. n {
		if i > 0 {
			g.write(', ')
		}
		child_id := g.a.child(&node, i)
		mut expr_id := child_id
		mut child := g.a.nodes[int(child_id)]
		mut format := ''
		if child.kind == .directive && child.value == 'string_interp_format'
			&& child.children_count > 0 {
			expr_id = g.a.child(&child, 0)
			format = child.typ_text()
			child = g.a.nodes[int(expr_id)]
		}
		if child.kind == .string_literal {
			sid := g.intern_string(child.value)
			g.write_string_literal_ref(sid)
		} else {
			typ := g.string_interp_child_type(expr_id, child)
			typ_name_id := types.Type(typ).source_type_id()
			if child.typ == flat.source_type_string || typ is types.String {
				if format.len > 0 {
					g.gen_formatted_string_interp_child_expr(expr_id, typ, format)
				} else {
					g.gen_string_interp_child_expr(expr_id)
				}
			} else if format.len > 0
				&& g.gen_formatted_string_interp_child_expr(expr_id, typ, format) {
				// emitted by gen_formatted_string_interp_child_expr
			} else if g.gen_map_str_expr(expr_id, typ) {
				// emitted by gen_map_str_expr
			} else if g.is_ierror_type_name(typ_name_id) {
				// IError may resolve as Interface/Alias/Struct depending on context. Dispatch
				// through msg() so boxed MessageError values do not depend on the legacy cache.
				g.gen_ierror_dynamic_method_expr(expr_id, typ, 'msg')
			} else if typ is types.Primitive {
				prim_name := types.Type(typ).name()
				g.write('${g.cname('${prim_name}.str')}(')
				g.gen_string_interp_child_expr(expr_id)
				g.write(')')
			} else if typ is types.ISize || typ is types.USize {
				g.write('${g.cname('${typ.name()}.str')}(')
				g.gen_string_interp_child_expr(expr_id)
				g.write(')')
			} else if typ is types.Enum {
				g.write('${g.enum_autostr_c_name(typ.source_type_id())}__autostr(')
				g.gen_string_interp_child_expr(expr_id)
				g.write(')')
			} else if typ is types.Interface {
				str_key := '${typ.name()}.str'
				if str_key in g.tc.fn_ret_types {
					g.write('${g.cname(str_key)}(')
					g.gen_string_interp_child_expr(child_id)
					g.write(')')
				} else {
					sid := g.intern_string('${typ.name().all_after_last('.')}{}')
					g.write_string_literal_ref(sid)
				}
			} else if typ is types.Struct {
				g.write('${g.cname(typ.name())}__str(')
				g.gen_string_interp_child_expr(expr_id)
				g.write(')')
			} else if typ is types.SumType {
				g.write('${g.cname(typ.name())}__str(')
				g.gen_string_interp_child_expr(expr_id)
				g.write(')')
			} else {
				g.write('int__str(')
				g.gen_string_interp_child_expr(expr_id)
				g.write(')')
			}
		}
	}
	g.write('}${g.cpp_copy_source_suffix()})')
}

// Lowered operands are already strings. Separate assignments preserve source
// evaluation order, including calls that mutate a value used by a later part.
fn (mut g FlatGen) gen_string_join(node flat.Node) {
	g.gen_string_join_parts(g.a.children_of(&node), true)
}

fn (mut g FlatGen) gen_string_join_parts(parts []flat.NodeId, interpolation bool) {
	name := '__j${g.tmp_count}'
	g.tmp_count++
	g.write('({ string ${name}[${parts.len}]; ')
	g.gen_interpolation_part_assignments(parts, name, interpolation)
	if !g.autofree_string_join_parts() {
		g.write('string_plus_many(${parts.len}, ${name}); })')
		return
	}
	// The join copies every part. Keep the result alive while releasing only
	// independent temporaries; named storage and borrowed call results survive.
	g.write('string ${name}_result = string_plus_many(${parts.len}, ${name}); ')
	for i, part in parts {
		if g.string_join_part_is_owned(part) || g.is_string_pad_call(part) {
			// Numeric conversions can use stack buffers marked as literals.
			g.write('if (!${name}[${i}].is_lit) v_free(${name}[${i}].str); ')
		}
	}
	g.write('${name}_result; })')
}

fn (g &FlatGen) autofree_string_join_parts() bool {
	return !isnil(g.tc) && g.tc.autofree_enabled() && !g.cur_fn_manualfree
}

fn (g &FlatGen) string_join_part_is_owned(id flat.NodeId) bool {
	mut current := id
	for int(current) >= 0 && int(current) < g.a.nodes.len {
		node := g.a.nodes[int(current)]
		if node.kind in [.paren, .cast_expr] && node.children_count == 1 {
			current = g.a.child(&node, 0)
			continue
		}
		if node.kind == .string_interp || g.is_string_plus_call(node) {
			return true
		}
		if node.kind == .ident {
			// A part hoisted to keep evaluation order is owned like its initializer.
			return g.owned_interp_part_temps[node.value]
		}
		if node.kind != .call {
			return false
		}
		if g.is_string_pad_call(current) {
			// Padding gives the string itself if it is wide enough.
			current = g.a.child(&node, 1)
			continue
		}
		// A function value can shadow a declaration with a fresh-return summary.
		// Only the resolved callee can establish ownership of the returned buffer.
		name := g.resolved_call_name(current) or { return g.interface_call_returns_new_string(node) }
		return g.tc.ownership_fn_returns_fresh_owned(name)
			|| g.tc.ownership_fn_returns_fresh_string(name)
			|| g.tc.ownership_builtin_returns_fresh_string(name)
	}
	return false
}

// interface_call_returns_new_string reports a call such as `err.msg()`, if the method of each
// implementation of the interface returns a new string.
fn (g &FlatGen) interface_call_returns_new_string(call &flat.Node) bool {
	callee := g.a.child_node(call, 0)
	if callee.kind != .selector || callee.children_count != 1 {
		return false
	}
	receiver := types.unalias_type(g.tc.resolve_type(g.a.child(callee, 0)))
	return receiver is types.Interface
		&& g.tc.ownership_interface_method_returns_new_value('${receiver.name()}.${callee.value}')
}

fn (g &FlatGen) is_string_pad_call(id flat.NodeId) bool {
	name := g.interpolation_buffer_call(id) or { return false }
	return name == 'v_string_pad' && g.a.nodes[int(id)].children_count == 4
}

// gen_joined_string_pad writes a padded part of a join that frees its parts. A new padded
// string replaces its source, which is freed here if it is a temporary. A source that is wide
// enough is the part itself, and is marked as a literal if another owner keeps it.
fn (mut g FlatGen) gen_joined_string_pad(id flat.NodeId, name string) {
	node := g.a.nodes[int(id)]
	source := g.a.child(&node, 1)
	g.write('({ string ${name}_source = ')
	g.gen_expr_as_string(source)
	g.write('; string ${name}_text = v_string_pad(${name}_source, ')
	g.gen_expr(g.a.child(&node, 2))
	g.write(', ')
	g.gen_expr(g.a.child(&node, 3))
	g.write('); ')
	if g.string_join_part_is_owned(source) {
		g.write('if (${name}_text.str != ${name}_source.str && !${name}_source.is_lit) v_free(${name}_source.str); ')
	} else {
		g.write('if (${name}_text.str == ${name}_source.str) ${name}_text.is_lit = 1; ')
	}
	g.write('${name}_text; })')
}

fn (g &FlatGen) can_use_fixed_float_buffer() bool {
	return g.target.os != 'vinix' && !isnil(g.tc)
		&& 'strconv.f64_to_decimal_exact_int' in g.tc.fn_ret_types
		&& 'strconv.f64_to_decimal' in g.tc.fn_ret_types
		&& (!g.has_used_fn_filter()
			|| (g.used_fn_contains('strconv.f64_to_decimal_exact_int')
				&& g.used_fn_contains('strconv.f64_to_decimal')))
}

fn (g &FlatGen) string_interp_child_type(child_id flat.NodeId, child flat.Node) types.Type {
	if child.kind == .ident && g.current_param_is_mut(child.value) {
		if param_type := g.current_param_type(child.value) {
			if param_type is types.Pointer {
				if map_str_clean_type(param_type.base_type) is types.Map {
					return param_type
				}
				return *param_type.base_type
			}
			return *param_type
		}
	}
	mut typ := g.tc.resolve_type(child_id)
	// For a bare ident, prefer the live cgen scope binding when present: it reflects
	// locals introduced during generation (e.g. the `err` of an or-body lowered here,
	// or for-loop vars) that resolve_type may stale-cache as `int`.
	if child.kind == .ident {
		if scope_typ := g.tc.cur_scope.lookup_id(child.name_id()) {
			if scope_typ !is types.Void {
				typ = scope_typ
			}
		}
	}
	return typ
}

struct StringInterpFormat {
mut:
	width         int
	precision     int
	has_precision bool
	verb          u8
	left          bool
	zero          bool
}

fn parse_string_interp_format(format string) StringInterpFormat {
	mut f := StringInterpFormat{}
	mut i := 0
	if i < format.len && format[i] == `-` {
		f.left = true
		i++
	}
	if i < format.len && format[i] == `0` {
		f.zero = true
		i++
	}
	for i < format.len && format[i] >= `0` && format[i] <= `9` {
		f.width = f.width * 10 + int(format[i] - `0`)
		i++
	}
	if i < format.len && format[i] == `.` {
		i++
		f.has_precision = true
		for i < format.len && format[i] >= `0` && format[i] <= `9` {
			f.precision = f.precision * 10 + int(format[i] - `0`)
			i++
		}
	}
	if i < format.len {
		f.verb = format[i]
	}
	return f
}

fn string_interp_type_name(typ &types.Type) u32 {
	name_id := typ.source_type_id()
	if flat.source_type_syntax(name_id).builtin_prefix() {
		return flat.source_type_syntax(name_id).unqualified()
	}
	return name_id
}

fn is_string_interp_float_type(name u32) bool {
	return name in [flat.source_type_f32, flat.source_type_f64, cgen_float_literal_source_type]
}

fn is_string_interp_signed_int_type(name u32) bool {
	return name in [flat.source_type_int, flat.source_type_i8, flat.source_type_i16,
		flat.source_type_i32, flat.source_type_i64, flat.source_type_isize,
		cgen_int_literal_source_type]
}

fn is_string_interp_unsigned_int_type(name u32) bool {
	return name in [flat.source_type_u8, flat.source_type_u16, flat.source_type_u32,
		flat.source_type_u64, flat.source_type_uint]
}

fn is_string_interp_char_code_type(name u32) bool {
	return is_string_interp_signed_int_type(name) || is_string_interp_unsigned_int_type(name)
		|| name == flat.source_type_rune
}

fn (mut g FlatGen) gen_formatted_string_interp_child_expr(child_id flat.NodeId, typ types.Type, format string) bool {
	f := parse_string_interp_format(format)
	type_name := string_interp_type_name(g.value_unalias_type(typ))
	left := if f.left { 1 } else { 0 }
	// An unsigned-backed enum must format as unsigned so values >= 1<<63 are not
	// rendered as negative; consult the enum backing type like the transformer does.
	enum_unsigned := if typ is types.Enum {
		enum_storage_c_type_is_unsigned(g.enum_storage_c_type(typ))
	} else {
		false
	}
	if is_string_interp_char_code_type(type_name) && f.verb == `c` {
		if f.width > 1 {
			g.write('v_string_pad(')
		}
		g.write('rune__str((u32)(')
		g.gen_string_interp_child_expr(child_id)
		g.write('))')
		if f.width > 1 {
			g.write(', ${f.width}, ${left})')
		}
		return true
	}
	if (is_string_interp_signed_int_type(type_name) || is_string_interp_unsigned_int_type(type_name)
		|| typ is types.Enum) && f.verb in [`b`, `o`, `x`, `X`] {
		base := match f.verb {
			`b` { 2 }
			`o` { 8 }
			else { 16 }
		}

		zero_pad := f.zero && f.width > 0
		space_pad := !zero_pad && f.width > 0
		if zero_pad {
			g.write('v_string_zpad(')
		} else if space_pad {
			g.write('v_string_pad(')
		}
		if f.verb == `X` {
			g.write('v_string_upper_ascii(')
		}
		if is_string_interp_unsigned_int_type(type_name) || enum_unsigned {
			g.write('strconv__format_uint((u64)(')
		} else {
			g.write('strconv__format_int((i64)(')
		}
		g.gen_string_interp_child_expr(child_id)
		g.write('), ${base})')
		if f.verb == `X` {
			g.write(')')
		}
		if zero_pad {
			g.write(', ${f.width})')
		} else if space_pad {
			g.write(', ${f.width}, ${left})')
		}
		return true
	}
	if typ is types.Enum && f.verb == 0 {
		if f.zero && f.width > 0 {
			g.write('v_string_zpad(')
		} else if f.width > 0 {
			g.write('v_string_pad(')
		}
		g.write('${g.enum_autostr_c_name(typ.source_type_id())}__autostr(')
		g.gen_string_interp_child_expr(child_id)
		g.write(')')
		if f.zero && f.width > 0 {
			g.write(', ${f.width})')
		} else if f.width > 0 {
			g.write(', ${f.width}, ${left})')
		}
		return true
	}
	if typ is types.Enum && f.verb == `d` {
		zpad_fn := if enum_unsigned { 'v_u64_zpad' } else { 'v_i64_zpad' }
		cast := if enum_unsigned { 'u64' } else { 'i64' }
		str_fn := if enum_unsigned { 'u64__str' } else { 'i64__str' }
		if f.zero && f.width > 0 {
			g.write('${zpad_fn}((${cast})(')
			g.gen_string_interp_child_expr(child_id)
			g.write('), ${f.width})')
			return true
		}
		if f.width > 0 {
			g.write('v_string_pad(${str_fn}((${cast})(')
			g.gen_string_interp_child_expr(child_id)
			g.write(')), ${f.width}, ${left})')
			return true
		}
		if enum_unsigned {
			g.write('strconv__format_uint((u64)(')
		} else {
			g.write('strconv__format_int((i64)(')
		}
		g.gen_string_interp_child_expr(child_id)
		g.write('), 10)')
		return true
	}
	if is_string_interp_float_type(type_name) && (f.verb == `f` || f.verb == 0) && f.has_precision {
		fixed_fn := if f.verb == `f` { 'v_f64_fixed' } else { 'v_f64_trimmed' }
		g.write('v_string_pad(${fixed_fn}((double)(')
		g.gen_string_interp_child_expr(child_id)
		g.write('), ${f.precision}), ${f.width}, ${left})')
		return true
	}
	if typ is types.String || type_name == flat.source_type_string {
		if f.width > 0 && (f.verb == `s` || f.verb == 0) {
			g.write('v_string_pad(')
			g.gen_string_interp_child_expr(child_id)
			g.write(', ${f.width}, ${left})')
			return true
		}
		g.gen_string_interp_child_expr(child_id)
		return true
	}
	if is_string_interp_signed_int_type(type_name) && (f.verb == `d` || f.verb == 0) {
		if f.zero && f.width > 0 {
			g.write('v_i64_zpad((i64)(')
			g.gen_string_interp_child_expr(child_id)
			g.write('), ${f.width})')
			return true
		}
		if f.width > 0 {
			g.write('v_string_pad(i64__str((i64)(')
			g.gen_string_interp_child_expr(child_id)
			g.write(')), ${f.width}, ${left})')
			return true
		}
	}
	if is_string_interp_unsigned_int_type(type_name) && (f.verb == `d` || f.verb == 0) {
		if f.zero && f.width > 0 {
			g.write('v_u64_zpad((u64)(')
			g.gen_string_interp_child_expr(child_id)
			g.write('), ${f.width})')
			return true
		}
		if f.width > 0 {
			g.write('v_string_pad(u64__str((u64)(')
			g.gen_string_interp_child_expr(child_id)
			g.write(')), ${f.width}, ${left})')
			return true
		}
	}
	if signed := int128_signedness(typ) {
		// The arms above reach for `i64`/`u64`, which would cut a 128-bit value back
		// to its low half and, on the portable representation, cast a struct to an
		// integer. These keep the value whole and pad the printed text instead.
		if f.verb in [`b`, `o`, `x`, `X`] {
			base := match f.verb {
				`b` { 2 }
				`o` { 8 }
				else { 16 }
			}
			zero_pad := f.zero && f.width > 0
			space_pad := !zero_pad && f.width > 0
			if zero_pad {
				g.write('v_string_zpad(')
			} else if space_pad {
				g.write('v_string_pad(')
			}
			if f.verb == `X` {
				g.write('v_string_upper_ascii(')
			}
			// Both signednesses format from the bit pattern, which is what a signed
			// 64-bit value prints as in this position too.
			g.write('u128__str_base((u128)(')
			g.gen_string_interp_child_expr(child_id)
			g.write('), ${base})')
			if f.verb == `X` {
				g.write(')')
			}
			if zero_pad {
				g.write(', ${f.width})')
			} else if space_pad {
				g.write(', ${f.width}, ${left})')
			}
			return true
		}
		if f.verb == `c` {
			if f.width > 1 {
				g.write('v_string_pad(')
			}
			g.write('rune__str((u32)(')
			g.gen_string_interp_child_expr(child_id)
			g.write('))')
			if f.width > 1 {
				g.write(', ${f.width}, ${left})')
			}
			return true
		}
		if f.verb == 0 || f.verb == `d` || f.verb == `u` {
			str_fn := if signed { 'i128__str' } else { 'u128__str' }
			if f.zero && f.width > 0 {
				g.write('v_string_zpad(${str_fn}(')
				g.gen_string_interp_child_expr(child_id)
				g.write('), ${f.width})')
				return true
			}
			if f.width > 0 {
				g.write('v_string_pad(${str_fn}(')
				g.gen_string_interp_child_expr(child_id)
				g.write('), ${f.width}, ${left})')
				return true
			}
		}
	}
	return false
}

fn (mut g FlatGen) gen_string_interp_child_expr(child_id flat.NodeId) {
	child := g.a.nodes[int(child_id)]
	if child.kind == .ident && g.current_param_is_mut(child.value) {
		if param_type := g.current_param_type(child.value) {
			if param_type is types.Pointer {
				g.write('(*')
				g.gen_expr(child_id)
				g.write(')')
				return
			}
		}
	}
	g.gen_expr(child_id)
}

// is_string_node reports whether is string node applies in c.
fn (g &FlatGen) is_string_node(id flat.NodeId) bool {
	return g.tc.resolve_type(id) is types.String
}

// string_literals supports string literals handling for FlatGen.
fn (mut g FlatGen) string_literals() {
	g.string_literals_from(0)
}

// string_literals_from emits the interned literal table starting at index
// `start`. The postamble fork emits [0, snapshot) during the parallel region;
// anything interned later (worker novelties, the synthetic main) is emitted
// as a supplement after the joins — per-id definitions are order-independent.
fn (mut g FlatGen) string_literals_from(start int) {
	use_declaration_macro := g.str_lits.len > start && !g.cache_stable_symbols
	if use_declaration_macro {
		// Keep the helper out of C headers, extern declarations, and function bodies,
		// and give back a `_SL` macro that an included C header defined.
		g.writeln('#pragma push_macro("_SL")')
		g.writeln('#undef _SL')
		g.writeln('#define _SL(id, s, n) static const string id = {(u8*)s, n, 1}')
	}
	if g.cache_split {
		mut literals := g.str_lits[start..].clone()
		literals.sort()
		for s in literals {
			id := g.str_lit_ids[s]
			if g.string_literal_used(id) {
				g.write_string_literal_def(id, s)
			}
		}
	} else {
		mut first := start
		if start == 0 && g.parallel_string_literal_count > 0 {
			// The declaration task escaped this prefix before body demand was known.
			// Keep its stable IDs, but publish only entries used by emitted code.
			mut i := 0
			for i < g.parallel_string_literal_count {
				if !g.string_literal_used(i) {
					i++
					continue
				}
				begin := g.parallel_str_lit_offsets[i]
				i++
				for i < g.parallel_string_literal_count && g.string_literal_used(i) {
					i++
				}
				end := g.parallel_str_lit_offsets[i]
				// The builder copies each used run before the source is freed.
				g.sb.write_string(unsafe { g.parallel_string_literal_defs.substr_unsafe(begin, end) })
			}
			unsafe { g.parallel_string_literal_defs.free() }
			g.parallel_string_literal_defs = ''
			first = g.parallel_string_literal_count
			g.parallel_str_lit_offsets = []int{}
		}
		for i := first; i < g.str_lits.len; i++ {
			if g.string_literal_used(i) {
				g.write_string_literal_def(i, g.str_lits[i])
			}
		}
	}
	if use_declaration_macro {
		g.writeln('#undef _SL')
		g.writeln('#pragma pop_macro("_SL")')
	}
	if g.str_lits.len > start {
		g.writeln('')
	}
}

// strip_batch_file_suffixes removes from `s` the marks of the names that the driver gives
// declarations of the files of a test batch: the suffixes `__batch_file_N` of test
// functions and `VbatchN` of types, and the prefix `vbatchN_` of functions and globals.
fn strip_batch_file_suffixes(s string) string {
	if !s.contains('__batch_file_') && !s.contains('Vbatch') && !s.contains('vbatch') {
		return s
	}
	mut out := []u8{cap: s.len}
	mut i := 0
	for i < s.len {
		marker := if s[i] == `_` && s[i..].starts_with('__batch_file_') {
			'__batch_file_'
		} else if s[i] == `V` && i > 0 && s[i..].starts_with('Vbatch') {
			'Vbatch'
		} else if s[i] == `v` && (i == 0 || !is_batch_name_byte(s[i - 1]))
			&& s[i..].starts_with('vbatch') {
			'vbatch'
		} else {
			''
		}
		if marker.len > 0 {
			mut end := i + marker.len
			for end < s.len && s[end].is_digit() {
				end++
			}
			if end > i + marker.len && (marker != 'vbatch' || (end < s.len && s[end] == `_`)) {
				i = if marker == 'vbatch' { end + 1 } else { end }
				continue
			}
		}
		out << s[i]
		i++
	}
	return out.bytestr()
}

fn is_batch_name_byte(c u8) bool {
	return c.is_letter() || c.is_digit() || c == `_`
}

// write_string_literal_def emits one literal table entry straight into the
// output builder: escaping into a temporary and interpolating the line would
// leave two copies of every literal behind in the cgen arena.
fn (mut g FlatGen) write_string_literal_def(id int, s string) {
	// Cached modules rewrite and share literal storage through their declaration prefix.
	// The declaration macro keeps the original initializer and V's byte length.
	if !g.cache_stable_symbols {
		g.write('_SL(_s')
		g.sb.write_decimal(i64(id))
		g.sb.write_string(', "')
		c_literal_escape_into(mut g.sb, s)
		g.sb.write_string('", ')
		g.sb.write_decimal(i64(s.len))
		g.writeln(');')
		return
	}
	g.write('static const string _s')
	g.sb.write_decimal(i64(id))
	g.sb.write_string(' = {(u8*)"')
	c_literal_escape_into(mut g.sb, s)
	g.sb.write_string('", ')
	g.sb.write_decimal(i64(s.len))
	g.writeln(', 1};')
}

// Write the stable ID directly without allocating an interpolated string.
fn (mut g FlatGen) write_string_literal_ref(id int) {
	g.write('_s')
	g.sb.write_decimal(i64(id))
}

// intern_string reserves a stable ID and marks the literal as needed by emitted C.
fn (mut g FlatGen) intern_string(value string) int {
	id := g.reserve_string(value)
	g.mark_string_literal_used(id)
	return id
}

// reserve_string numbers a literal without making unused source bodies emit data.
fn (mut g FlatGen) reserve_string(value string) int {
	s := if g.strip_batch_file_suffixes { strip_batch_file_suffixes(value) } else { value }
	if id := g.str_lit_ids[s] {
		return id
	}
	if g.str_lits_shared {
		g.str_lits = g.str_lits.clone()
		g.str_lit_ids = g.str_lit_ids.clone()
		g.str_lits_shared = false
	}
	id := g.str_lits.len
	g.str_lits << s
	g.str_lit_ids[s] = id
	return id
}

@[direct_array_access; inline]
fn (mut g FlatGen) mark_string_literal_used(id int) {
	word := id >> 6
	for g.str_lit_used.len <= word {
		g.str_lit_used << u64(0)
	}
	g.str_lit_used[word] |= u64(1) << (id & 63)
}

@[direct_array_access; inline]
fn (g &FlatGen) string_literal_used(id int) bool {
	word := id >> 6
	return word < g.str_lit_used.len && g.str_lit_used[word] & (u64(1) << (id & 63)) != 0
}

// merge_string_literal_usage unions private worker demand after its IDs are reconciled.
fn (mut g FlatGen) merge_string_literal_usage(w &FlatGen, common_len int, remap map[int]int) {
	common_words := int_min(common_len >> 6, w.str_lit_used.len)
	for g.str_lit_used.len < common_words {
		g.str_lit_used << u64(0)
	}
	for i in 0 .. common_words {
		g.str_lit_used[i] |= w.str_lit_used[i]
	}
	used_end := int_min(w.str_lits.len, w.str_lit_used.len * 64)
	for id in common_words * 64 .. used_end {
		if w.string_literal_used(id) {
			g.mark_string_literal_used(remap[id] or { id })
		}
	}
}

// fixed_float_buffer_helper keeps the shortest digits when they fit the requested precision.
// The caller reserves precision + 312 bytes. When rounding is needed, the shortest digits
// are on the same side of the halfway point as the exact value, unless they are exactly
// halfway. Inspect the exact decimal digits in that case, rounding true ties away from zero.
fn (mut g FlatGen) fixed_float_buffer_helper() {
	if !g.can_use_fixed_float_buffer() {
		return
	}
	g.writeln('multi_return_strconv__Dec64_bool strconv__f64_to_decimal_exact_int(u64 mant, u64 exp);')
	g.writeln('strconv__Dec64 strconv__f64_to_decimal(u64 mant, u64 exp);')
	g.writeln('static inline string v_f64_fixed_buf(double x, int precision, u8* out) {')
	g.writeln(' if (!isfinite(x)) return f64__str(x);')
	g.writeln(' union { double f; u64 u; } bits; bits.f = fabs(x);')
	g.writeln(' u64 mant = bits.u & 0x000fffffffffffffull; u64 exp = (bits.u >> 52) & 0x7ff;')
	g.writeln(' multi_return_strconv__Dec64_bool exact = strconv__f64_to_decimal_exact_int(mant, exp);')
	g.writeln(' strconv__Dec64 d = exact.arg1 ? exact.arg0 : strconv__f64_to_decimal(mant, exp);')
	g.writeln(' while (d.e < 0 && d.m % 10 == 0) { d.m /= 10; d.e++; }')
	g.writeln(' if (-d.e > precision) {')
	g.writeln('  int drop = -d.e - precision; u64 p = 1, r = d.m;')
	g.writeln('  if (drop <= 18) { for (int i = 0; i < drop; ++i) p *= 10; r = d.m % p; }')
	g.writeln('  if (drop > 18) { d.m = 0; d.e = -precision; }')
	g.writeln('  else if (r != p - r) { d.m = d.m / p + (r > p - r ? 1 : 0); d.e = -precision; }')
	g.writeln('  else {')
	g.writeln('   char digits[800]; int exponent = 0;')
	g.writeln('   int n = v_f64_exact_digits(x, digits, &exponent);')
	g.writeln('   int i = exponent + precision + 1;')
	g.writeln("   d.m = d.m / p + (i >= 0 && i < n && digits[i] >= '5' ? 1 : 0); d.e = -precision;")
	g.writeln('  }')
	g.writeln(' }')
	g.writeln(' u8 digits[32]; int count = 0; u64 m = d.m;')
	g.writeln(" do { digits[count++] = (u8)('0' + m % 10); m /= 10; } while (m != 0);")
	g.writeln(' int decimal_pos = count + d.e; int whole = decimal_pos > 0 ? decimal_pos : 1;')
	g.writeln(' int pos = 0;')
	g.writeln(" if (signbit(x)) out[pos++] = '-';")
	g.writeln(' for (int i = 0; i < whole + precision; ++i) {')
	g.writeln("  if (i == whole) out[pos++] = '.';")
	g.writeln('  int digit = decimal_pos <= 0 ? i + decimal_pos - 1 : i;')
	g.writeln("  out[pos++] = digit >= 0 && digit < count ? digits[count - digit - 1] : '0';")
	g.writeln(' }')
	g.writeln(' out[pos] = 0; return (string){.str = out, .len = pos, .is_lit = 1};')
	g.writeln('}')
}

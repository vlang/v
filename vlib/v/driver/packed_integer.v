module driver

import v.flat

// Keep the logical length separate from the byte length of the typed array.
const js_packed_runtime = r'
function vOffset(a, i, n, w) {
    if (i < 0n || i >= BigInt(n)) throw new RangeError("fixed array index out of bounds");
    return Number(i) * w;
}
function vRead(a, i, n, w, signed) {
    const bit = vOffset(a, i, n, w);
    let value = 0n;
    for (let j = Math.floor((bit + w - 1) / 8); j >= Math.floor(bit / 8); --j)
        value = (value << 8n) | BigInt(a[j]);
    value >>= BigInt(bit & 7);
    return signed ? BigInt.asIntN(w, value) : BigInt.asUintN(w, value);
}
function vWrite(a, i, n, w, signed, update) {
    let pos = vOffset(a, i, n, w);
    let x = BigInt.asUintN(w, update(vRead(a, i, n, w, signed)));
    for (let left = w; left > 0;) {
        const shift = pos & 7, count = Math.min(8 - shift, left);
        const mask = ((1 << count) - 1) << shift;
        const j = Math.floor(pos / 8);
        a[j] = (a[j] & ~mask) | ((Number(x & 255n) << shift) & mask);
        x >>= BigInt(count);
        pos += count;
        left -= count;
    }
}
'

struct JsPackedField {
	offset int
	size   int
	typ    JsInteger
}

struct JsPackedRecord {
	size   int
	fields map[string]JsPackedField
}

struct JsPackedGen {
	a &flat.FlatAst
mut:
	locals    map[string]JsInteger
	records   map[string]JsPackedRecord
	functions map[string]JsInteger
	next      int
}

fn (g &JsPackedGen) value_type(id u32) ?JsInteger {
	if info := flat.packed_array(id) {
		return JsInteger{ width: info.bits, signed: flat.source_type_name(info.elem)[0] == `i`, len: info.len }
	}
	name := flat.source_type_name(id)
	if name in g.records { return JsInteger{ record: name } }
	bits := if name in ['int', 'uint'] { 64 } else { int(flat.integer_width(name)) }
	if bits == 0 { return none }
	return JsInteger{ width: bits, signed: name[0] == `i` }
}

// Lay out integer fields in a single buffer. A packed field is a view,
// so writes through an indexed selector update the containing record.
fn (mut g JsPackedGen) record(n &flat.Node) ?JsPackedRecord {
	mut fields := map[string]JsPackedField{}
	mut size := 0
	mut max_align := 1
	for child in g.a.children_of(n) {
		f := g.a.node(child)
		if f.kind != .field_decl { continue }
		if f.children_count != 0 { return none }
		t := g.value_type(f.typ)?
		if t.record != '' { return none }
		bytes := (t.width * (if t.len == 0 { 1 } else { t.len }) + 7) / 8
		align := if t.len != 0 {
			1
		} else if bytes in [1, 2, 4] {
			bytes
		} else if bytes % 8 == 0 {
			8
		} else {
			1
		}
		if align > max_align { max_align = align }
		size = (size + align - 1) / align * align
		fields[f.value] = JsPackedField{size, bytes, t}
		size += bytes
	}
	return JsPackedRecord{(size + max_align - 1) / max_align * max_align, fields}
}

fn (g &JsPackedGen) field(n &flat.Node) ?JsInteger {
	base := g.expr(g.a.child_node(n, 0))?
	layout := g.records[base.record] or { return none }
	field := layout.fields[n.value] or { return none }
	view := '${base.code}.subarray(${field.offset}, ${field.offset + field.size})'
	return JsInteger{ ...field.typ, code: view }
}

fn (mut g JsPackedGen) functions_for_file(file &flat.Node) string {
	mut output := []string{}
	for id in g.a.children_of(file) {
		n := g.a.node(id)
		if n.kind == .struct_decl {
			if record := g.record(n) { g.records[n.value] = record }
		}
	}
	for id in g.a.children_of(file) {
		n := g.a.node(id)
		if n.kind != .fn_decl || n.value == 'main' { continue }
		typ := g.value_type(n.typ) or { continue }
		g.next++
		g.functions[n.value] = JsInteger{ ...typ, code: 'vFn${g.next}' }
		if body := g.function_body(n) {
			output << body
		} else {
			g.functions.delete(n.value)
		}
	}
	return output.join('\n')
}

fn (mut g JsPackedGen) function_body(n &flat.Node) ?string {
	defer { g.locals.clear() }
	mut params := []string{}
	mut body := []string{}
	for child in g.a.children_of(n) {
		node := g.a.node(child)
		if node.kind == .param {
			params << g.bind(node.value, g.value_type(node.typ)?)
		} else {
			body << g.statement(node)?
		}
	}
	return 'function ${g.functions[n.value].code}(${params.join(', ')}) {\n${body.join('\n')}\n}'
}

fn (mut g JsPackedGen) bind(name string, value JsInteger) string {
	g.next++
	code := 'vLocal${g.next}'
	g.locals[name] = JsInteger{ ...value, code: code, untyped: false }
	return code
}

fn js_packed_args(array JsInteger, index string) string {
	return '${array.code}, ${index}, ${array.len}, ${array.width}, ${array.signed}'
}

fn js_packed_read(array JsInteger, index string) JsInteger {
	return JsInteger{
		code:   'vRead(${js_packed_args(array, index)})'
		width:  array.width
		signed: array.signed
	}
}

fn js_packed_op(op flat.Op) ?string {
	return match op {
		.plus, .plus_assign, .inc { '+' }
		.minus, .minus_assign, .dec { '-' }
		.mul, .mul_assign { '*' }
		.div, .div_assign { '/' }
		.mod, .mod_assign { '%' }
		.amp, .amp_assign { '&' }
		.pipe, .pipe_assign { '|' }
		.xor, .xor_assign { '^' }
		.left_shift, .left_shift_assign { '<<' }
		.right_shift, .right_shift_assign, .right_shift_unsigned, .right_shift_unsigned_assign {
			'>>'
		}
		.eq { '===' }
		.ne { '!==' }
		.lt { '<' }
		.gt { '>' }
		.le { '<=' }
		.ge { '>=' }
		else { none }
	}
}

fn js_packed_binary(left JsInteger, right JsInteger, op flat.Op) ?JsInteger {
	operator := js_packed_op(op)?
	if left.len > 0 || right.len > 0 { return none }
	logical := op in [.right_shift_unsigned, .right_shift_unsigned_assign]
	lhs := if logical { js_integer_wrap(left.code, left.width, false).code } else { left.code }
	shift := operator in ['<<', '>>']
	rhs := if shift {
		'((x) => x < 0n || x >= ${left.width}n ? ${left.width}n : x)(${right.code})'
	} else {
		right.code
	}
	value := '(${lhs} ${operator} ${rhs})'
	if op in [.lt, .gt, .eq, .ne, .ge, .le] { return JsInteger{ code: value } }
	// Ordinary binary expressions widen to the typed operand that can hold
	// both values. Literals adapt to their peer. Updates and shifts keep the LHS.
	if !shift && op in [.plus, .minus, .mul, .div, .mod, .amp, .pipe, .xor] {
		if left.untyped && right.untyped {
			return JsInteger{ code: value, width: 64, signed: true, untyped: true }
		}
		if left.untyped || (!right.untyped && right.width > left.width) {
			return js_integer_wrap(value, right.width, right.signed)
		}
	}
	return js_integer_wrap(value, left.width, left.signed && !logical)
}

fn (g &JsPackedGen) expr(n &flat.Node) ?JsInteger {
	match n.kind {
		.ident { return g.locals[n.value] or { none } }
		.paren { return g.expr(g.a.child_node(n, 0)) }
		.int_literal {
			literal := js_integer_literal(n.value, 64, true)?
			return JsInteger{ ...literal, untyped: true }
		}
		.struct_init {
			if n.children_count > 0 { return none }
			name := n.value_text()
			layout := g.records[name] or { return none }
			return JsInteger{ code: 'new Uint8Array(${layout.size})', record: name }
		}
		.array_init {
			info := flat.packed_array(n.source_value_id())?
			return JsInteger{
				code:   'new Uint8Array(${info.bytes})'
				width:  info.bits
				signed: flat.source_type_name(info.elem)[0] == `i`
				len:    info.len
			}
		}
		.sizeof_expr {
			if layout := g.records[n.value_text()] {
				return js_integer_literal(layout.size.str(), 64, true)
			}
			if info := flat.packed_array(n.source_value_id()) {
				return js_integer_literal(info.bytes.str(), 64, true)
			}
			array := if n.children_count > 0 {
				g.expr(g.a.child_node(n, 0))?
			} else {
				g.locals[n.value_text()] or { return none }
			}
			if layout := g.records[array.record] {
				return js_integer_literal(layout.size.str(), 64, true)
			}
			if array.len == 0 { return none }
			return js_integer_literal(((array.len * array.width + 7) / 8).str(), 64, true)
		}
		.selector {
			if n.value != 'len' {
				field := g.field(n)?
				if field.len > 0 { return field }
				return js_packed_read(JsInteger{ ...field, len: 1 }, '0n')
			}
			array := g.expr(g.a.child_node(n, 0))?
			if array.len == 0 { return none }
			return js_integer_literal(array.len.str(), 64, true)
		}
		.index {
			array := g.expr(g.a.child_node(n, 0))?
			if array.len == 0 || n.value == 'range' { return none }
			index := g.expr(g.a.child_node(n, 1))?
			return js_packed_read(array, index.code)
		}
		.cast_expr, .call {
			call := n.kind == .call
			if call {
				callee := g.a.child_node(n, 0)
				if callee.kind == .selector && callee.value == 'str' && n.children_count == 1 {
					array := g.expr(g.a.child_node(callee, 0))?
					if array.len == 0 { return none }
					read := js_packed_read(array, 'BigInt(i)')
					return JsInteger{ code: '("[" + Array.from({length: ${array.len}}, (_,i) => ${read.code}).join(", ") + "]")' }
				}
				if function := g.functions[g.a.child_node(n, 0).value] {
					mut args := []string{}
					for i in 1 .. n.children_count {
						arg := g.expr(g.a.child_node(n, i))?
						args << arg.code
					}
					return JsInteger{ ...function, code: '${function.code}(${args.join(', ')})' }
				}
			}
			if n.children_count != (if call { 2 } else { 1 }) { return none }
			name := if call { g.a.child_node(n, 0).value } else { n.value_text() }
			bits := if name in ['int', 'uint'] { 64 } else { int(flat.integer_width(name)) }
			if bits == 0 { return none }
			arg := g.a.child_node(n, n.children_count - 1)
			if arg.kind == .int_literal {
				return js_integer_literal(arg.value, bits, name[0] == `i`)
			}
			value := g.expr(arg)?
			return js_integer_wrap(value.code, bits, name[0] == `i`)
		}
		.prefix {
			arg := g.expr(g.a.child_node(n, 0))?
			if n.op !in [.minus, .bit_not] { return none }
			op := if n.op == .minus { '-' } else { '~' }
			result := js_integer_wrap(op + arg.code, arg.width, arg.signed)
			return JsInteger{ ...result, untyped: arg.untyped }
		}
		.infix {
			left := g.expr(g.a.child_node(n, 0))?
			right := g.expr(g.a.child_node(n, 1))?
			return js_packed_binary(left, right, n.op)
		}
		else { return none }
	}
}

fn (mut g JsPackedGen) statement(n &flat.Node) ?string {
	if n.kind == .expr_stmt && n.children_count == 1 { return g.statement(g.a.child_node(n, 0)) }
	if n.kind == .decl_assign && n.children_count == 2 {
		rhs := g.a.child_node(n, 1)
		value := g.expr(rhs)?
		name := g.bind(g.a.child_node(n, 0).value, value)
		copy_suffix := if (value.len > 0 || value.record != '') && rhs.kind !in [
			.array_init,
			.struct_init,
		] {
			'.slice()'
		} else {
			''
		}
		return 'let ${name} = ${value.code}${copy_suffix};'
	}
	if n.kind == .return_stmt && n.children_count == 1 {
		value := g.expr(g.a.child_node(n, 0))?
		return 'return ${value.code};'
	}
	if n.kind in [.index_assign, .postfix, .assign, .selector_assign] {
		lhs := g.a.child_node(n, 0)
		rhs := if n.kind == .postfix {
			JsInteger{ code: '1n', width: 64 }
		} else {
			g.expr(g.a.child_node(n, 1))?
		}
		if lhs.kind == .ident {
			dest := g.expr(lhs)?
			if dest.len > 0 || dest.record != '' {
				if n.op != .assign || dest.len != rhs.len || dest.width != rhs.width
					|| dest.record != rhs.record {
					return none
				}
				return '${dest.code}.set(${rhs.code});'
			}
			value := if n.op == .assign { rhs } else { js_packed_binary(dest, rhs, n.op)? }
			return '${dest.code} = ${value.code};'
		}
		if lhs.kind !in [.index, .selector] { return none }
		array := if lhs.kind == .selector {
			field := g.field(lhs)?
			if field.len > 0 { return none }
			JsInteger{ ...field, len: 1 }
		} else {
			g.expr(g.a.child_node(lhs, 0))?
		}
		if array.len == 0 { return none }
		index := if lhs.kind == .selector {
			JsInteger{ code: '0n' }
		} else {
			g.expr(g.a.child_node(lhs, 1))?
		}
		old := JsInteger{ code: 'old', width: array.width, signed: array.signed }
		value := if n.op == .assign { rhs } else { js_packed_binary(old, rhs, n.op)? }
		return 'vWrite(${js_packed_args(array, index.code)}, old => ${value.code});'
	}
	if n.kind == .assert_stmt {
		value := g.expr(g.a.child_node(n, 0))?
		return 'if (!(${value.code})) throw new Error("assertion failed");'
	}
	if n.kind == .call && n.children_count == 2 && g.a.child_node(n, 0).value == 'println' {
		arg := g.expr(g.a.child_node(n, 1))?
		if arg.len > 0 {
			read := js_packed_read(arg, 'BigInt(i)')
			return 'console.log("[" + Array.from({length: ${arg.len}}, (_,i) => ${read.code}).join(", ") + "]");'
		}
		return 'console.log((${arg.code}).toString());'
	}
	if n.kind == .for_in_stmt && n.children_count >= 3 {
		old := g.locals.clone()
		defer { g.locals = old.clone() }
		children := g.a.children_of(n)
		target := g.a.node(children[2])
		range_loop := n.value == '4' || target.kind == .range
		start := if n.value == '4' { 4 } else { 3 }
		key := g.a.node(children[0]).value
		value := g.a.node(children[1]).value
		first := if target.kind == .range { g.a.child_node(target, 0) } else { target }
		container := g.expr(first)?
		lo := if range_loop { container.code } else { '0n' }
		hi := if range_loop {
			last := if target.kind == .range {
				g.a.child_node(target, 1)
			} else {
				g.a.node(children[3])
			}
			end := g.expr(last)?
			end.code
		} else {
			if container.len == 0 { return none }
			'${container.len}n'
		}
		index := g.bind(key, JsInteger{ width: 64, signed: true })
		mut lines := ['for (let ${index} = ${lo}, end = ${hi}; ${index} < end; ++${index}) {']
		if !range_loop {
			elem := js_packed_read(container, index)
			name := g.bind(if value == '' { key } else { value }, elem)
			lines << 'const ${name} = ${elem.code};'
		}
		for child in children[start..] { lines << g.statement(g.a.node(child))? }
		lines << '}'
		return lines.join('\n')
	}
	return none
}

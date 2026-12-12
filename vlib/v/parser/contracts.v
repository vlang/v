module parser

import v.flat
import v.scanner
import v.token

fn (mut p Parser) is_fn_contract_keyword() bool {
	// These contextual words can also qualify a return type, such as ensures.Time.
	return p.tok == .name && p.lit in ['requires', 'ensures'] && p.peek() != .dot
}

fn fn_contract_scalar_type(name string) bool {
	return name in ['bool', 'int', 'i8', 'i16', 'i32', 'i64', 'i128', 'u8', 'u16', 'u32', 'u64',
		'u128', 'isize', 'usize', 'uint', 'f32', 'f64', 'rune', 'char']
}

fn fn_contract_value_type_syntax(name string) bool {
	return name.len > 0 && name !in ['voidptr', 'charptr', 'byteptr', 'void']
		&& !name.starts_with('?') && !name.starts_with('!') && !name.starts_with('&')
		&& !name.starts_with('(') && !name.starts_with('fn ') && !name.starts_with('fn(')
		&& !name.starts_with('chan ') && !name.starts_with('thread ') && name != 'thread'
		&& !name.starts_with('shared ') && !name.starts_with('atomic ')
		&& !name.starts_with('volatile ') && !name.starts_with('...')
		&& !name.starts_with('C.')
}

// A separate scan rejects source forms which the expression parser can evaluate
// or erase. It runs only for a function that actually has contract clauses.
fn (mut p Parser) fn_contract_source_is_supported(param_ids []flat.NodeId, end_token token.Token) bool {
	start := p.tok_pos
	source := p.s.src[start..]
	mut files := token.FileSet.new()
	file := files.add_file(p.cur_file, source.len)
	// Scan interpolation tokens too: an embedded compile-time expression must
	// not be hidden inside a string and evaluated before the purity check.
	mut look := scanner.new_scanner(p.prefs, .normal)
	look.init(file, source)
	mut names := {
		'result':   true
		'requires': true
		'ensures':  true
	}
	for id in param_ids {
		names[p.a.nodes[int(id)].value] = true
	}
	mut expect_cast_paren := false
	mut after_dot := false
	for {
		tok := look.scan()
		if expect_cast_paren && tok != .lpar {
			p.record_diagnostic('a contract type name must be followed by a scalar cast', start + look.pos)
			return false
		}
		expect_cast_paren = false
		if tok == end_token || tok == .eof {
			return true
		}
		if tok == .name && look.lit.starts_with('@') {
			p.record_diagnostic('compile-time expressions are unsupported in function contracts', start + look.pos)
			return false
		}
		if after_dot && (tok == .name || tok.is_keyword()) {
			after_dot = false
			continue
		}
		after_dot = tok == .dot
		if tok == .name {
			if look.lit !in names {
				if fn_contract_scalar_type(look.lit) {
					expect_cast_paren = true
				} else {
					p.record_diagnostic('unsupported name `${look.lit}` in function contract; only parameters and `result` are available', start + look.pos)
					return false
				}
			}
			continue
		}
		if tok !in [.number, .string, .char, .key_true, .key_false, .lpar, .rpar, .lsbr, .rsbr,
			.dot, .dotdot, .key_in, .not_in, .semicolon, .comma, .plus, .minus, .mul, .div, .mod,
			.amp, .pipe, .xor, .left_shift, .right_shift, .right_shift_unsigned, .eq, .ne, .lt,
			.le, .gt, .ge, .not, .bit_not, .and, .logical_or] {
			p.record_diagnostic('unsupported `${tok.str()}` in function contract; use pure builtin value expressions', start + look.pos)
			return false
		}
	}
	return true
}

fn (mut p Parser) parse_fn_contracts(param_ids []flat.NodeId, ret_type string, end_token token.Token) []flat.NodeId {
	mut result := []flat.NodeId{}
	if !p.fn_contract_source_is_supported(param_ids, end_token) {
		// Do not evaluate an unsupported compile-time expression while recovering.
		for p.tok != end_token && p.tok != .eof {
			p.next()
		}
		return result
	}
	p.begin_local_binding_scope()
	defer {
		p.end_local_binding_scope()
	}
	mut names := map[string]bool{}
	for id in param_ids {
		name := p.a.nodes[int(id)].value
		names[name] = true
		p.declare_local_binding(name)
	}
	p.declare_local_binding('result')
	mut mode := ''
	mut seen_ensures := false
	for p.tok != end_token && p.tok != .eof {
		mut start := p.tok_pos
		if p.is_fn_contract_keyword() {
			mode = p.lit
			if mode == 'requires' && seen_ensures {
				p.record_diagnostic('`requires` clauses must precede `ensures` clauses', start)
			}
			seen_ensures = seen_ensures || mode == 'ensures'
			p.next()
			for p.tok == .semicolon {
				p.next()
			}
			if (p.tok in [.comma, .eof] || p.tok == end_token) || p.is_fn_contract_keyword() {
				p.record_diagnostic('`${mode}` requires a boolean expression', start)
				continue
			}
		}
		if mode.len == 0 {
			p.record_diagnostic('expected `requires` or `ensures`', p.tok_pos)
			break
		}
		if p.tok in [.semicolon, .comma] {
			p.next()
			continue
		}
		expr := p.expr(.lowest)
		p.validate_fn_contract_expr(expr, names, mode == 'ensures', ret_type)
		result << p.add_node(flat.Node{
			kind:           .fn_contract
			value:          mode
			children_start: p.add_child(expr)
			children_count: 1
			pos:            p.span_to(start)
		})
		if p.tok !in [.semicolon, .comma, .eof] && p.tok != end_token && !p.is_fn_contract_keyword() {
			p.record_diagnostic('expected a newline or comma between function contract clauses', p.tok_pos)
			for p.tok !in [.semicolon, .comma, .eof] && p.tok != end_token && !p.is_fn_contract_keyword() {
				p.next()
			}
		}
		for p.tok in [.semicolon, .comma] {
			p.next()
		}
	}
	return result
}

fn (mut p Parser) validate_fn_contract_signature(param_ids []flat.NodeId, ret_type string, is_method bool, is_c_decl bool, is_generic bool, disabled bool, pos int) {
	unsupported_attributes := p.pending_decl_has_non_plain_attrs
		|| p.pending_decl_attrs.any(it != 'inline') || p.pending_decl_attr_kinds.any(it != 0)
	if is_method || is_c_decl || is_generic || disabled || unsupported_attributes {
		p.record_diagnostic('function contracts are unsupported on methods, generic, foreign, disabled, or attributed functions except `@[inline]`', pos)
	}
	if ret_type != 'void' && !fn_contract_value_type_syntax(ret_type) {
		p.record_diagnostic('function contracts require an ordinary value or void return type; pointers, options, results, and multiple returns are unsupported', pos)
	}
	if !p.prefs.is_fmt && !p.prefs.preserve_fn_contracts && p.prefs.backend != 'c' {
		p.record_diagnostic('function contracts are currently supported only by the C backend', pos)
	}
	for id in param_ids {
		node := p.a.nodes[int(id)]
		if node.kind != .param || node.is_mut || node.op != .none || node.children_count > 0
			|| !fn_contract_value_type_syntax(node.typ_text()) || node.value.len == 0 || node.value == '_' {
			p.record_diagnostic('function contracts require named immutable value parameters without defaults; pointers, options, results, and shared parameters are unsupported', node.pos.offset)
		}
		if node.value in ['result', 'requires', 'ensures'] {
			p.record_diagnostic('`${node.value}` is reserved in a function with contracts', node.pos.offset)
		}
	}
}

fn (mut p Parser) validate_fn_contract_expr(id flat.NodeId, names map[string]bool, is_ensures bool, ret_type string) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	mut supported := !node.is_mut
	match node.kind {
		.ident {
			if node.value == 'result' {
				if !is_ensures || ret_type == 'void' {
					p.record_diagnostic('`result` is available only in `ensures` of a function returning a value', node.pos.offset)
				}
			} else if node.value !in names {
				p.record_diagnostic('function contracts can refer only to parameters and `result`', node.pos.offset)
			}
			supported = supported && node.children_count == 0
		}
		.int_literal, .float_literal, .bool_literal, .string_literal, .char_literal, .enum_val,
		.empty {
			supported = supported && node.children_count == 0
		}
		.selector {
			supported = supported && node.children_count == 1 && node.value != '$'
		}
		.index {
			supported = supported && node.op == .none
				&& ((node.value == '' && node.children_count == 2)
					|| (node.value == 'range' && node.children_count in [2, 3]))
		}
		.array_literal {
			supported = supported && node.op == .none
		}
		.in_expr {
			supported = supported && node.children_count == 2
		}
		.paren {
			supported = supported && node.children_count == 1
		}
		.prefix {
			supported = supported && node.children_count == 1
				&& node.op in [.plus, .minus, .not, .bit_not]
		}
		.infix {
			supported = supported && node.children_count == 2
				&& node.op in [.plus, .minus, .mul, .div, .mod, .amp, .pipe, .xor, .left_shift,
					.right_shift, .right_shift_unsigned, .eq, .ne, .lt, .le, .gt, .ge, .logical_and,
					.logical_or]
		}
		.cast_expr {
			supported = supported && node.children_count == 1
				&& fn_contract_scalar_type(flat.source_type_name(node.source_value))
		}
		else { supported = false }
	}
	if !supported {
		p.record_diagnostic('unsupported expression in function contract; use pure builtin value expressions; calls require an established purity guarantee', node.pos.offset)
		return
	}
	for child in p.a.children_of(&node) {
		p.validate_fn_contract_expr(child, names, is_ensures, ret_type)
	}
}

fn (mut p Parser) lower_fn_contract_expr(id flat.NodeId) flat.NodeId {
	mut node := p.a.nodes[int(id)]
	if node.kind == .ident && node.value == 'result' {
		node.kind = .defer_result
		node.value = ''
		node.typ = 0
		return p.add_node(node)
	}
	mut children := []flat.NodeId{cap: int(node.children_count)}
	for child in p.a.children_of(&node) {
		children << p.lower_fn_contract_expr(child)
	}
	node.children_start = p.add_children(children)
	return p.add_node(node)
}

fn (mut p Parser) lower_fn_contracts(contracts []flat.NodeId) []flat.NodeId {
	mut requirements := []flat.NodeId{}
	mut postconditions := []flat.NodeId{}
	for id in contracts {
		clause := p.a.nodes[int(id)]
		expr := p.lower_fn_contract_expr(p.a.child(&clause, 0))
		message := p.add_node(flat.Node{
			kind:  .string_literal
			value: '${clause.value} contract failed'
			pos:   clause.pos
		})
		assertion := p.add_node(flat.Node{
			kind:           .assert_stmt
			value:          flat.fn_contract_runtime_marker
			children_start: p.add_children2(expr, message)
			children_count: 2
			pos:            clause.pos
		})
		if clause.value == 'requires' {
			requirements << assertion
		} else {
			postconditions << assertion
		}
	}
	mut statements := []flat.NodeId{}
	// Registered first, this normal-return-only defer runs after all user defers.
	if postconditions.len > 0 {
		pos := p.a.nodes[int(postconditions[0])].pos
		body := p.add_node(flat.Node{
			kind:           .block
			value:          flat.fn_contract_runtime_marker
			children_start: p.add_children(postconditions)
			children_count: flat.child_count(postconditions.len)
			pos:            pos
		})
		statements << p.add_node(flat.Node{
			kind:           .defer_stmt
			value:          flat.fn_contract_runtime_marker
			children_start: p.add_child(body)
			children_count: 1
			pos:            pos
		})
	}
	statements << requirements
	return statements
}

// Named contracts are file-local templates. Their clauses are cloned into
// each function before runtime lowering or static verification.
struct NamedFnContract {
	params   []flat.NodeId
	ret_type string
	clauses  []flat.NodeId
}

fn (mut p Parser) is_named_fn_contract_reference() bool {
	return p.tok == .name && p.lit == 'satisfies' && p.peek() == .name
}

fn (mut p Parser) parse_named_fn_contract_decl() flat.NodeId {
	start := p.tok_pos
	p.next() // contextual 'contract'
	name := p.expect_name()
	if name.starts_with('@') || name == '' {
		p.record_diagnostic('expected a named contract identifier', start)
	}
	if p.tok != .lpar {
		p.record_diagnostic('expected a parameter list in named contract', p.tok_pos)
		return flat.empty_node
	}
	p.next()
	saved_default := p.seen_default_param_value
	p.seen_default_param_value = false
	defer {
		p.seen_default_param_value = saved_default
	}
	mut params := []flat.NodeId{}
	for p.tok !in [.rpar, .eof, .lcbr, .rcbr] {
		offset := p.tok_pos
		params << p.parse_param_group(false)
		if p.tok_pos == offset && p.tok !in [.rpar, .eof] {
			p.next()
		}
	}
	param_list_end := p.tok_pos
	if p.tok != .rpar {
		p.record_diagnostic('expected closing parenthesis in named contract', p.tok_pos)
		return flat.empty_node
	}
	p.next()
	if p.tok == .semicolon && p.peek() == .lcbr {
		p.next()
	}
	if p.tok != .lcbr {
		p.record_diagnostic('expected a named contract body', p.tok_pos)
		return flat.empty_node
	}
	p.next()
	for p.tok == .semicolon {
		p.next()
	}
	mut inputs := []flat.NodeId{}
	mut ret_type := 'void'
	mut names := map[string]bool{}
	for i, id in params {
		param := p.a.node(id)
		if param.value in names {
			p.record_diagnostic('duplicate named contract parameter', param.pos.offset)
		}
		names[param.value] = true
		if param.value == 'result' {
			if i != params.len - 1 || param.is_mut || param.op != .none
				|| param.children_count != 0 || !fn_contract_value_type_syntax(param.typ_text()) {
				p.record_diagnostic('named contract result must be the final immutable value parameter', param.pos.offset)
			}
			ret_type = param.typ_text()
		} else {
			inputs << id
		}
	}
	p.validate_fn_contract_signature(inputs, ret_type, false, false, false, false, start)
	clauses := p.parse_fn_contracts(inputs, ret_type, .rcbr)
	if clauses.len == 0 {
		p.record_diagnostic('named contracts require at least one clause', start)
	}
	if p.tok != .rcbr {
		p.record_diagnostic('expected closing brace in named contract', p.tok_pos)
		return flat.empty_node
	}
	p.next()
	if name in p.named_fn_contracts {
		p.record_diagnostic('duplicate named contract `${name}`', start)
	} else {
		p.named_fn_contracts[name] = NamedFnContract{
			params:   inputs
			ret_type: ret_type
			clauses:  clauses
		}
	}
	// The declaration is not executable and is not a function to verify.
	// Only the formatter needs it in the file's declaration list.
	if !p.prefs.is_fmt || p.prefs.preserve_fn_contracts {
		return flat.empty_node
	}
	mut children := params.clone()
	children << clauses
	id := p.add_node(flat.Node{
		kind:           .named_contract_decl
		value:          name
		children_start: p.add_children(children)
		children_count: flat.child_count(children.len)
		pos:            p.span_to(start)
	})
	p.record_formatter_param_list_end(id, param_list_end)
	return id
}

fn (mut p Parser) clone_named_fn_contract(id flat.NodeId, bindings map[string]string) flat.NodeId {
	mut node := p.a.nodes[int(id)]
	if node.kind == .ident && node.value in bindings {
		node.value = bindings[node.value]
	}
	mut children := []flat.NodeId{cap: int(node.children_count)}
	for child in p.a.children_of(&node) {
		children << p.clone_named_fn_contract(child, bindings)
	}
	node.children_start = p.add_children(children)
	return p.add_node(node)
}

fn (mut p Parser) parse_named_fn_contract_reference(param_ids []flat.NodeId, ret_type string) []flat.NodeId {
	start := p.tok_pos
	p.next() // contextual 'satisfies'
	name := p.expect_name()
	span := p.span_to(start)
	for p.tok == .semicolon {
		p.next()
	}
	if p.tok != .lcbr {
		p.record_diagnostic('expected function body after named contract; use one named contract per function', p.tok_pos)
	}
	if name !in p.named_fn_contracts {
		p.record_diagnostic('unknown named contract `${name}`; declare it earlier in this file', start)
		return []flat.NodeId{}
	}
	template := p.named_fn_contracts[name]
	if template.ret_type != ret_type || template.params.len != param_ids.len {
		p.record_diagnostic('named contract `${name}` does not match function signature', start)
		return []flat.NodeId{}
	}
	mut bindings := map[string]string{}
	for i, id in param_ids {
		formal := p.a.node(template.params[i])
		actual := p.a.node(id)
		if formal.typ_text() != actual.typ_text() {
			p.record_diagnostic('named contract `${name}` parameter type does not match function signature', start)
			return []flat.NodeId{}
		}
		bindings[formal.value] = actual.value
	}
	if p.prefs.is_fmt && !p.prefs.preserve_fn_contracts {
		return [p.add_node(flat.Node{
			kind:  .fn_contract
			value: 'satisfies ${name}'
			pos:   span
		})]
	}
	mut result := []flat.NodeId{cap: template.clauses.len}
	for id in template.clauses {
		result << p.clone_named_fn_contract(id, bindings)
	}
	return result
}

module parser

import v.flat
import v.scanner
import v.token

fn (mut p Parser) is_fn_contract_keyword() bool {
	// These contextual words can also qualify a return type, such as ensures.Time.
	return p.tok == .name && p.lit in ['requires', 'ensures', 'decreases', 'modifies'] && p.peek() != .dot
}

fn fn_contract_scalar_type(name string) bool {
	return name in ['bool', 'int', 'i8', 'i16', 'i32', 'i64', 'i128', 'u8', 'u16', 'u32', 'u64',
		'u128', 'isize', 'usize', 'uint', 'f32', 'f64', 'rune', 'char']
}

// Initially restrict named slots to the verifier's scalar machine types.
fn fn_contract_named_scalar_type(name string) bool {
	return name in ['bool', 'int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64', 'isize',
		'usize', 'uint']
}

fn (mut p Parser) is_named_contract_return_list() bool {
	if p.tok != .lpar || p.peek() != .name || p.peek_lit in ['chan', 'thread', 'map'] {
		return false
	}
	// A name followed by a type name is not an ordinary multi-return type.
	// Scan independently, leaving the normal parser's lookahead untouched.
	mut look := scanner.new_scanner(p.prefs, .normal)
	look.init(p.s.current_file(), p.s.src)
	look.offset = p.tok_pos
	look.pos = p.tok_pos
	return look.scan() == .lpar && look.scan() == .name && look.scan() == .name
}

fn (mut p Parser) parse_named_contract_returns() (string, []flat.NodeId) {
	start := p.tok_pos
	p.next()
	mut types := []string{}
	mut bindings := []flat.NodeId{}
	mut seen := map[string]bool{}
	for p.tok !in [.rpar, .eof, .lcbr, .semicolon] {
		pos := p.tok_pos
		if p.tok != .name {
			p.record_diagnostic('expected a named return binding', pos)
			break
		}
		name := p.lit
		if name in seen || name in ['_', 'result', 'requires', 'ensures', 'chan', 'thread', 'map']
			|| fn_contract_scalar_type(name) {
			p.record_diagnostic('invalid or duplicate named return binding `${name}`', pos)
		}
		seen[name] = true
		p.next()
		if p.tok != .name {
			p.record_diagnostic('named return bindings require an explicit scalar type', p.tok_pos)
			break
		}
		typ := p.lit
		if !fn_contract_named_scalar_type(typ) {
			p.record_diagnostic('unsupported named return type `${typ}`; use a bool or machine integer', p.tok_pos)
		}
		p.next()
		types << typ
		bindings << p.add_node(flat.Node{
			kind:  .ident
			value: name
			typ:   flat.source_type_id(typ)
			pos:   p.span_to(pos)
		})
		if p.tok != .comma {
			break
		}
		p.next()
	}
	if p.tok != .rpar {
		p.record_diagnostic('expected `)` after named return bindings', p.tok_pos)
		for p.tok !in [.rpar, .lcbr, .eof, .semicolon] {
			p.next()
		}
	}
	p.check(.rpar)
	if bindings.len < 2 {
		p.record_diagnostic('named return bindings require at least two return values', start)
	}
	return '(' + types.join(', ') + ')', bindings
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
fn (mut p Parser) fn_contract_source_is_supported(param_ids []flat.NodeId, named_returns []flat.NodeId, end_token token.Token) bool {
	start := p.tok_pos
	source := p.s.src[start..]
	mut files := token.FileSet.new()
	file := files.add_file(p.cur_file, source.len)
	// Scan interpolation tokens too: an embedded compile-time expression must
	// not be hidden inside a string and evaluated before the purity check.
	mut look := scanner.new_scanner(p.prefs, .normal)
	look.init(file, source)
	mut names := {
		'result':    true
		'requires':  true
		'ensures':   true
		'decreases': true
		'modifies':  true
	}
	for id in param_ids {
		names[p.a.nodes[int(id)].value] = true
	}
	for id in named_returns {
		names[p.a.nodes[int(id)].value] = true
	}
	mut expect_cast_paren := false
	mut after_dot := false
	mut frame_target := false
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
			// A global frame target may be declared in another file.
			if frame_target { names[look.lit] = true }
			frame_target = look.lit == 'modifies'
			if look.lit !in names {
				if look.lit == 'old' || fn_contract_scalar_type(look.lit) || look.lit in p.spec_predicates {
					expect_cast_paren = true
				} else {
					p.record_diagnostic('unsupported name `${look.lit}` in function contract; only parameters and return bindings are available', start + look.pos)
					return false
				}
			}
			continue
		}
		if tok !in [.number, .string, .char, .key_true, .key_false, .lpar, .rpar, .lsbr, .rsbr,
			.dot, .dotdot, .colon, .key_in, .not_in, .semicolon, .comma, .plus, .minus, .mul, .div,
			.mod, .amp, .pipe, .xor, .left_shift, .right_shift, .right_shift_unsigned, .eq, .ne,
			.lt, .le, .gt, .ge, .not, .bit_not, .and, .logical_or] {
			p.record_diagnostic('unsupported `${tok.str()}` in function contract; use pure builtin value expressions', start + look.pos)
			return false
		}
	}
	return true
}

fn (mut p Parser) at_fn_contract_message_end(end_token token.Token) bool {
	return p.tok in [.semicolon, .comma, .eof, .lcbr, .rcbr]
		|| p.tok == end_token || p.is_fn_contract_keyword()
}

// parse_fn_contract_message parses the optional `: 'message'` diagnostic suffix
// after a contract condition and folds it into a constant string literal node.
fn (mut p Parser) parse_fn_contract_message(end_token token.Token) flat.NodeId {
	if p.tok != .colon {
		return flat.empty_node
	}
	colon_pos := p.tok_pos
	p.next()
	if p.at_fn_contract_message_end(end_token) {
		p.record_diagnostic('function contract message must follow `:` as a constant string', colon_pos)
		return flat.empty_node
	}
	expr := p.expr(.lowest)
	if int(expr) < 0 || int(expr) >= p.a.nodes.len {
		p.record_diagnostic('function contract message must be a constant string expression', colon_pos)
		for !p.at_fn_contract_message_end(end_token) {
			p.next()
		}
		return flat.empty_node
	}
	expr_node := p.a.nodes[int(expr)]
	if expr_node.kind == .string_literal && expr_node.children_count == 0 {
		return p.add_node(flat.Node{
			kind:  .string_literal
			value: expr_node.value
			typ:   expr_node.typ
			flags: expr_node.flags
			pos:   p.span_to(colon_pos)
		})
	}
	if resolved := p.comptime_node_value(expr) {
		if comptime_value_is_string(resolved) {
			return p.add_node(flat.Node{
				kind:  .string_literal
				value: comptime_cond_value(resolved)
				pos:   p.span_to(colon_pos)
			})
		}
	}
	p.record_diagnostic('function contract message must be a constant string expression', expr_node.pos.offset)
	for !p.at_fn_contract_message_end(end_token) {
		p.next()
	}
	return flat.empty_node
}

fn (mut p Parser) parse_fn_contracts(param_ids []flat.NodeId, named_returns []flat.NodeId, ret_type string, end_token token.Token) []flat.NodeId {
	mut result := []flat.NodeId{}
	if !p.fn_contract_source_is_supported(param_ids, named_returns, end_token) {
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
	mut return_names := map[string]bool{}
	for id in named_returns {
		binding := p.a.node(id)
		if binding.value in names {
			p.record_diagnostic('named return binding `${binding.value}` conflicts with a parameter', binding.pos.offset)
		}
		return_names[binding.value] = true
		p.declare_local_binding(binding.value)
	}
	p.declare_local_binding('result')
	mut mode := ''
	mut seen_ensures := false
	for p.tok != end_token && p.tok != .eof {
		mut start := p.tok_pos
		if p.is_fn_contract_keyword() {
			mode = p.lit
			if mode == 'modifies' && seen_ensures {
				p.record_diagnostic('modifies must precede ensures', start)
			}
			if mode == 'requires' && seen_ensures {
				p.record_diagnostic('`requires` clauses must precede `ensures` clauses', start)
			}
			seen_ensures = seen_ensures || mode == 'ensures'
			p.next()
			for p.tok == .semicolon {
				p.next()
			}
			if p.tok in [.comma, .eof] || p.tok == end_token || p.is_fn_contract_keyword() {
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
		original := p.expr(.lowest)
		operand := if mode == 'ensures' && !result.any(p.a.node(it).value == 'modifies') {
			p.entry_value_expr(original, names)
		} else {
			original
		}
		expanded := p.expand_spec_predicates(operand, contract_binding_types(p.a, param_ids, if mode == 'ensures' {
			ret_type
		} else {
			'void'
		}))
		if mode == 'modifies' {
			frame_root := p.frame_path(p.a.node(expanded)).all_before('.')
			if frame_root != '' { names[frame_root] = true }
		}
		if mode == 'ensures' && result.any(p.a.node(it).value == 'modifies') {
			mut scratch := []flat.NodeId{}
			checked := p.frame_snapshot(expanded, mut scratch, true)
			p.validate_fn_contract_expr(checked, names, return_names, true, ret_type)
		} else {
			p.validate_fn_contract_expr(expanded, names, return_names, mode == 'ensures', ret_type)
		}
		if mode == 'decreases' {
			measure := p.a.node(expanded)
			if measure.kind != .ident || !param_ids.any(p.a.node(it).value == measure.value && p.a.node(it).typ_text() in [
				'int',
				'i8',
				'i16',
				'i32',
				'i64',
				'u8',
				'u16',
				'u32',
				'u64',
				'isize',
				'usize',
			]) || result.any(p.a.node(it).value == 'decreases') {
				p.record_diagnostic('decreases requires one integer parameter', start)
			}
		}

		expr := if p.prefs.is_fmt && !p.prefs.preserve_fn_contracts { original } else { expanded }
		message := p.parse_fn_contract_message(end_token)
		mut children := [expr]
		if int(message) >= 0 {
			children << message
		}
		result << p.add_node(flat.Node{
			kind:           .fn_contract
			value:          mode
			children_start: p.add_children(children)
			children_count: flat.child_count(children.len)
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

fn (mut p Parser) validate_fn_contract_signature(param_ids []flat.NodeId, named_returns []flat.NodeId, ret_type string, is_method bool, is_c_decl bool, is_generic bool, disabled bool, pos int) {
	unsupported_attributes := p.pending_decl_has_non_plain_attrs
		|| p.pending_decl_attrs.any(it !in ['inline', 'never_panics', 'total', 'no_io', 'no_nan']) || p.pending_decl_attr_kinds.any(it != 0)
	if is_method || is_c_decl || is_generic || disabled || unsupported_attributes {
		p.record_diagnostic('function contracts are unsupported on methods, generic, foreign, disabled, or attributed functions except bare `inline`, `never_panics`, `total`, `no_io` and `no_nan`', pos)
	}
	if named_returns.len == 0 && ret_type != 'void' && !fn_contract_value_type_syntax(ret_type) {
		p.record_diagnostic('function contracts require an ordinary value or void return type; pointers, options, results, and unnamed multiple returns are unsupported', pos)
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

fn (mut p Parser) validate_fn_contract_expr(id flat.NodeId, names map[string]bool, return_names map[string]bool, is_ensures bool, ret_type string) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	mut supported := !node.is_mut
	match node.kind {
		.ident {
			if node.value == 'result' {
				if !is_ensures || ret_type == 'void' || return_names.len > 0 {
					p.record_diagnostic('`result` is available only in `ensures` of a function returning a value', node.pos.offset)
				}
			} else if node.value in return_names {
				if !is_ensures {
					p.record_diagnostic('named return bindings are available only in `ensures`', node.pos.offset)
				}
			} else if node.value !in names {
				p.record_diagnostic('function contracts can refer only to parameters and return bindings', node.pos.offset)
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
		p.validate_fn_contract_expr(child, names, return_names, is_ensures, ret_type)
	}
}

fn (mut p Parser) lower_fn_contract_expr(id flat.NodeId, return_slots map[string]string) flat.NodeId {
	mut node := p.a.nodes[int(id)]
	if node.kind == .ident && node.value in return_slots {
		node.kind = .defer_result
		node.value = return_slots[node.value]
		node.typ = 0
		return p.add_node(node)
	}
	mut children := []flat.NodeId{cap: int(node.children_count)}
	for child in p.a.children_of(&node) {
		children << p.lower_fn_contract_expr(child, return_slots)
	}
	node.children_start = p.add_children(children)
	return p.add_node(node)
}

fn (mut p Parser) lower_fn_contracts(contracts []flat.NodeId, named_returns []flat.NodeId) []flat.NodeId {
	mut return_slots := map[string]string{}
	if named_returns.len == 0 {
		return_slots['result'] = ''
	} else {
		for i, id in named_returns {
			return_slots[p.a.node(id).value] = i.str()
		}
	}
	mut requirements := []flat.NodeId{}
	mut postconditions := []flat.NodeId{}
	for id in contracts {
		clause := p.a.nodes[int(id)]
		if clause.value in ['decreases', 'modifies'] { continue }
		expr := p.lower_fn_contract_expr(p.a.child(&clause, 0), return_slots)
		message := if clause.children_count == 2 {
			p.a.child(&clause, 1)
		} else {
			p.add_node(flat.Node{
				kind:  .string_literal
				value: '${clause.value} contract failed'
				pos:   clause.pos
			})
		}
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

// Spec functions are pure Boolean expression templates, not executable functions.
struct SpecPredicate {
	params []flat.NodeId
	body   flat.NodeId
}

struct SpecInterfaceMethod {
	name     string
	params   []flat.NodeId
	ret_type string
	clauses  []flat.NodeId
}

fn contract_binding_types(a &flat.FlatAst, ids []flat.NodeId, ret_type string) map[string]string {
	mut bindings := map[string]string{}
	for id in ids {
		param := a.node(id)
		bindings[param.value] = param.typ_text()
	}
	if ret_type != 'void' {
		bindings['result'] = ret_type
	}
	return bindings
}

fn (mut p Parser) clone_contract_binding_expr(id flat.NodeId, bindings map[string]string, pos token.Pos) flat.NodeId {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return id
	}
	mut node := p.a.nodes[int(id)]
	if node.kind == .ident && node.value in bindings {
		node.value = bindings[node.value]
	}
	node.pos = pos
	ids := p.a.children_of(&node).clone()
	mut children := []flat.NodeId{cap: ids.len}
	for child in ids {
		children << p.clone_contract_binding_expr(child, bindings, pos)
	}
	node.children_start = p.add_children(children)
	cloned := p.add_node(node)
	if node.kind == .selector && p.prefs.is_fmt {
		p.a.formatter_local_sels[int(cloned)] = true
	}
	return cloned
}

fn (mut p Parser) expand_spec_predicates(id flat.NodeId, bindings map[string]string) flat.NodeId {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return id
	}
	mut node := p.a.nodes[int(id)]
	ids := p.a.children_of(&node).clone()
	if node.kind == .call && ids.len > 0 && int(ids[0]) >= 0 {
		callee := p.a.nodes[int(ids[0])]
		if callee.kind == .ident && callee.value in p.spec_predicates && callee.value !in bindings {
			spec := p.spec_predicates[callee.value]
			if node.is_mut || node.value_text() != '' || ids.len != spec.params.len + 1 {
				p.record_diagnostic('invalid specification function call', node.pos.offset)
				return id
			}
			mut substitutions := map[string]string{}
			for i, formal_id in spec.params {
				formal := p.a.nodes[int(formal_id)]
				arg_id := ids[i + 1]
				if int(arg_id) < 0 {
					p.record_diagnostic('invalid specification argument', node.pos.offset)
					return id
				}
				arg := p.a.nodes[int(arg_id)]
				if arg.kind != .ident || arg.is_mut || arg.children_count != 0
					|| arg.value !in bindings || bindings[arg.value] != formal.typ_text() {
					p.record_diagnostic('specification arguments must be immutable contract parameters or result of the declared type', node.pos.offset)
					return id
				}
				substitutions[formal.value] = arg.value
			}
			return p.clone_contract_binding_expr(spec.body, substitutions, node.pos)
		}
	}
	mut children := []flat.NodeId{cap: ids.len}
	mut modified := false
	for child in ids {
		expanded := p.expand_spec_predicates(child, bindings)
		modified = modified || expanded != child
		children << expanded
	}
	if !modified {
		return id
	}
	node.children_start = p.add_children(children)
	cloned := p.add_node(node)
	if node.kind == .selector && p.prefs.is_fmt {
		p.a.formatter_local_sels[int(cloned)] = true
	}
	return cloned
}

fn (mut p Parser) parse_spec_predicate() flat.NodeId {
	start := p.tok_pos
	p.next() // spec
	p.next() // fn
	if p.tok != .name {
		p.record_diagnostic('expected a specification function name', p.tok_pos)
		return flat.empty_node
	}
	name := p.expect_name()
	if name in ['result', 'requires', 'ensures'] || fn_contract_scalar_type(name)
		|| name.starts_with('@') || name in p.spec_predicates {
		p.record_diagnostic('reserved or duplicate specification function name', start)
	}
	if p.tok != .lpar {
		p.record_diagnostic('expected specification function parameters', p.tok_pos)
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
		before := p.tok_pos
		params << p.parse_param_group(false)
		if p.tok_pos == before && p.tok !in [.rpar, .eof] {
			p.next()
		}
	}
	param_end := p.tok_pos
	if p.tok != .rpar {
		p.record_diagnostic('expected closing parenthesis in specification function', p.tok_pos)
		return flat.empty_node
	}
	p.next()
	if p.tok != .name || p.lit != 'bool' {
		p.record_diagnostic('specification functions must return bool', p.tok_pos)
		return flat.empty_node
	}
	p.next()
	if p.tok == .semicolon && p.peek() == .lcbr {
		p.next()
	}
	if p.tok != .lcbr {
		p.record_diagnostic('expected specification function body', p.tok_pos)
		return flat.empty_node
	}
	p.validate_fn_contract_signature(params, [], 'bool', false, false, false, false, start)
	bindings := contract_binding_types(p.a, params, 'void')
	if bindings.len != params.len {
		p.record_diagnostic('duplicate specification parameter', start)
	}
	p.next()
	for p.tok == .semicolon {
		p.next()
	}
	if p.tok != .key_return {
		p.record_diagnostic('a specification function must contain a single return expression', p.tok_pos)
		for p.tok !in [.rcbr, .eof] { p.next() }
		if p.tok == .rcbr { p.next() }
		return flat.empty_node
	}
	return_start := p.tok_pos
	p.next()
	if p.tok in [.semicolon, .rcbr, .eof] || !p.fn_contract_source_is_supported(params, [], .rcbr) {
		p.record_diagnostic('expected a pure specification return expression', p.tok_pos)
		for p.tok !in [.rcbr, .eof] { p.next() }
		if p.tok == .rcbr { p.next() }
		return flat.empty_node
	}
	p.begin_local_binding_scope()
	mut names := map[string]bool{}
	for key in bindings.keys() {
		names[key] = true
		p.declare_local_binding(key)
	}
	original := p.expr(.lowest)
	p.end_local_binding_scope()
	expanded := p.expand_spec_predicates(original, bindings)
	p.validate_fn_contract_expr(expanded, names, map[string]bool{}, false, 'void')
	if int(expanded) < 0 || int(expanded) >= p.a.nodes.len {
		return flat.empty_node
	}
	// Require the declared Boolean result even when used as a subexpression.
	pos := p.a.nodes[int(expanded)].pos
	negated := p.add_node(flat.Node{
		kind:           .prefix
		op:             .not
		children_start: p.add_child(expanded)
		children_count: 1
		pos:            pos
	})
	body := p.add_node(flat.Node{
		kind:           .prefix
		op:             .not
		children_start: p.add_child(negated)
		children_count: 1
		pos:            pos
	})
	for p.tok == .semicolon { p.next() }
	if p.tok != .rcbr {
		p.record_diagnostic('a specification function must contain a single return expression', p.tok_pos)
		return flat.empty_node
	}
	p.next()
	p.spec_predicates[name] = SpecPredicate{ params: params, body: body }
	if !p.prefs.is_fmt || p.prefs.preserve_fn_contracts {
		return flat.empty_node
	}
	ret := p.add_node(flat.Node{
		kind:           .return_stmt
		children_start: p.add_child(original)
		children_count: 1
		pos:            token.new_span(p.cur_file_id, return_start, p.a.nodes[int(original)].pos.end)
	})
	mut children := params.clone()
	children << ret
	id := p.add_node(flat.Node{
		kind:           .spec_fn_decl
		value:          name
		typ:            flat.source_type_id('bool')
		children_start: p.add_children(children)
		children_count: flat.child_count(children.len)
		pos:            p.span_to(start)
	})
	p.record_formatter_param_list_end(id, param_end)
	p.a.formatter_node_ends[int(id)] = p.prev_tok_end
	return id
}

fn (mut p Parser) remember_spec_struct(id flat.NodeId) {
	node := p.a.nodes[int(id)]
	if node.kind != .struct_decl || p.spec_interface_methods.len == 0 {
		return
	}
	mut inherited := []string{}
	for attr in node.typ_text().split(',') {
		if !attr.starts_with('implements=') { continue }
		for iface in attr.all_after('=').split('|') {
			if iface in p.spec_interface_methods {
				inherited << iface
			}
		}
	}
	if inherited.len == 0 { return }
	if node.generic_params().len > 0 || 'union' in node.typ_text().split(',') {
		p.record_diagnostic('specification interfaces require non-generic structs', node.pos.offset)
	}
	p.spec_struct_interfaces[node.value] = inherited
	p.spec_struct_nodes[node.value] = id
}

fn (mut p Parser) inherited_spec_contract(name string, param_ids []flat.NodeId, ret_type string, is_c_decl bool, is_generic bool, disabled bool, pos int) []flat.NodeId {
	if param_ids.len == 0 { return []flat.NodeId{} }
	receiver := p.a.nodes[int(param_ids[0])]
	if receiver.op != .dot { return []flat.NodeId{} }
	owner := name.all_before_last('.')
	if owner !in p.spec_struct_interfaces { return []flat.NodeId{} }
	method := name.all_after_last('.')
	mut result := []flat.NodeId{}
	for iface in p.spec_struct_interfaces[owner] {
		for template in p.spec_interface_methods[iface] {
			if template.name != method { continue }
			if result.len > 0 {
				p.record_diagnostic('multiple inherited contracts on one method are unsupported', pos)
				return result
			}
			if is_c_decl || is_generic || disabled || receiver.is_mut
				|| receiver.typ_text() != owner || p.tok != .lcbr {
				p.record_diagnostic('specification interface methods require a direct immutable value receiver and body', pos)
			}
			if template.params.len != param_ids.len - 1 || template.ret_type != ret_type {
				p.record_diagnostic('inherited contract signature does not match interface method', pos)
				continue
			}
			p.validate_fn_contract_signature(param_ids[1..], [], ret_type, false, is_c_decl,
				is_generic, disabled, pos)
			if receiver.value in ['result', 'requires', 'ensures'] {
				p.record_diagnostic('reserved receiver name in inherited contract', pos)
			}
			mut bindings := map[string]string{}
			for i, formal_id in template.params {
				formal := p.a.nodes[int(formal_id)]
				actual := p.a.nodes[int(param_ids[i + 1])]
				if formal.typ_text() != actual.typ_text() {
					p.record_diagnostic('inherited contract parameter type does not match interface method', pos)
				}
				bindings[formal.value] = actual.value
			}
			p.spec_inherited_methods['${owner}|${iface}|${method}'] = true
			for cid in template.clauses {
				clause := p.a.nodes[int(cid)]
				result << p.clone_contract_binding_expr(cid, bindings, clause.pos)
			}
		}
	}
	return result
}

fn (mut p Parser) finish_spec_interface_implementations() {
	for owner, interfaces in p.spec_struct_interfaces {
		id := p.spec_struct_nodes[owner]
		mut complete := true
		for iface in interfaces {
			for method in p.spec_interface_methods[iface] {
				if '${owner}|${iface}|${method.name}' !in p.spec_inherited_methods {
					p.record_diagnostic('specification interface method `${method.name}` must be implemented directly after the struct in the same file', p.a.nodes[int(id)].pos.offset)
					complete = false
				}
			}
		}
		if complete {
			p.a.nodes[int(id)].flags |= flat.node_flag_spec_contract_struct
		}
	}
}

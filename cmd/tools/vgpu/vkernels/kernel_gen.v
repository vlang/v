module main

import v.flat
import v.parser
import v.pref

// Translate the compiler's own device functions once at bootstrap. User input
// never passes through the host parser. Device buffers have no V array header.
fn kernel_source(name string, source string) !string {
	mut p := parser.Parser.new(pref.new_preferences())
	tree := p.parse_text(name, source)
	if p.diagnostics.len != 0 {
		return error('${name}: ${p.diagnostics}')
	}
	root := flat.NodeId(tree.nodes.len - 1)
	// Keep large device helpers shared between the Metal entry points.
	mut no_inline := map[int]bool{}
	for n in tree.nodes {
		if n.kind != .directive { continue }
		if !n.value.starts_with('@attributes:') || n.generic_params() != ['noinline'] {
			return error('unsupported device directive at byte ${n.pos.offset}')
		}
		no_inline[n.value['@attributes:'.len..].int()] = true
	}
	return kernel_node(tree, root, no_inline)
}

fn kernel_type(typ string) !string {
	return match typ {
		'u8' { 'uchar' }
		'u32' { 'uint' }
		'u64' { 'ulong' }
		'bool' { 'bool' }
		'void', '' { 'void' }
		else {
			if typ.len == 0 || !typ[0].is_capital() || !typ.bytes().all(it.is_alnum() || it == `_`) {
				return error('unsupported device type ${typ}')
			}
			typ
		}
	}
}

// Keep the token names used by the other device passes.
fn kernel_member(field string) string {
	return field.trim_string_left('logical_').split('_').map(it.capitalize()).join('')
}

fn kernel_op(op flat.Op) !string {
	return match op {
		.plus { '+' }
		.minus { '-' }
		.mul { '*' }
		.div { '/' }
		.mod { '%' }
		.eq { '==' }
		.ne { '!=' }
		.lt { '<' }
		.gt { '>' }
		.le { '<=' }
		.ge { '>=' }
		.amp { '&' }
		.pipe { '|' }
		.xor { '^' }
		.left_shift { '<<' }
		.right_shift { '>>' }
		.logical_and { '&&' }
		.logical_or { '||' }
		.not { '!' }
		.bit_not { '~' }
		.assign { '=' }
		.pipe_assign { '|=' }
		.plus_assign { '+=' }
		.minus_assign { '-=' }
		.inc { '++' }
		.dec { '--' }
		else { return error('unsupported device operator ${op}') }
	}
}

fn kernel_char(value string) !string {
	if value.len == 1 && value[0] <= 127 {
		return value[0].str()
	}
	return match value {
		r'\n' { '10' }
		r'\r' { '13' }
		r'\t' { '9' }
		r'\\' { '92' }
		else { return error('unsupported device character ${value}') }
	}
}

// Infix expressions already have parentheses. Doubling them around equality
// tests generates Metal warnings that can obscure an actual shader error.
fn kernel_condition(tree &flat.FlatAst, id flat.NodeId, expr string) string {
	if tree.node(id).kind in [.infix, .prefix, .paren] {
		return expr
	}
	return '(${expr})'
}

// Lower the restricted V syntax used by device kernels. Parenthesize each
// operator explicitly since Metal and V have different precedence rules.
fn kernel_node(tree &flat.FlatAst, id flat.NodeId, no_inline map[int]bool) !string {
	n := tree.node(id)
	ids := tree.children_of(n)
	mut parts := []string{cap: ids.len}
	for child in ids {
		parts << kernel_node(tree, child, no_inline)!
	}
	match n.kind {
		.file { return parts.join('\n') + '\n' }
		.module_decl, .directive, .empty { return '' }
		.const_decl { return parts.join('\n') }
		.const_field { return 'enum : uint { ${n.value} = ${parts[0]} };' }
		.struct_decl { return 'struct ${n.value} {\n' + parts.join('\n') + '\n};' }
		.field_decl {
			if n.typ_text().starts_with('[]') && parts.len == 0 {
				return 'GLOBAL ${kernel_type(n.typ_text()[2..])!} *${n.value};'
			}
			if parts.len == 0 {
				return '${kernel_type(n.typ_text())!} ${n.value};'
			}
		}
		.enum_decl {
			backing := flat.source_type_name(n.enum_backing_type_id())
			return 'enum ${n.value} : ${kernel_type(backing)!} {' + parts.join(', ') + '};'
		}
		.enum_field {
			member := kernel_member(n.value)
			return if parts.len == 0 { member } else { '${member} = ${parts[0]}' }
		}
		.fn_decl {
			mut i := 0
			for i < ids.len && tree.node(ids[i]).kind == .param {
				i++
			}
			args := parts[..i].join(', ')
			prefix := if no_inline[int(id)] { 'GPU_NOINLINE' } else { 'GPU' }
			return '${prefix} ${kernel_type(n.typ_text())!} ${n.value}(${args}) {\n' +
				parts[i..].join('\n') + '\n}'
		}
		.param {
			typ := n.typ_text()
			if typ == 'string' { return 'KernelText ${n.value}' }
			if typ.starts_with('[]') || typ.starts_with('&[]') {
				access := if n.is_mut { '' } else { 'const ' }
				elem := kernel_type(typ.trim_string_left('&').trim_string_left('[]'))!
				return 'GLOBAL ${access}${elem} *${n.value}'
			}
			if n.is_mut && typ.starts_with('&') {
				return 'LOCAL ${kernel_type(typ[1..])!} &${n.value}'
			}
			return '${kernel_type(typ)!} ${n.value}'
		}
		.block { return '{\n' + parts.join('\n') + '\n}' }
		.for_stmt {
			if parts.len >= 3 && parts[0] == '' && parts[1] != '' && parts[2] == '' {
				return 'while ${kernel_condition(tree, ids[1], parts[1])} {\n' + parts[3..].join('\n') + '\n}'
			}
		}
		.if_expr {
			alternate := if parts.len == 3 { ' else ' + parts[2] } else { '' }
			return 'if ${kernel_condition(tree, ids[0], parts[0])} ${parts[1]}${alternate}'
		}
		.continue_stmt { return 'continue;' }
		.break_stmt { return 'break;' }
		.return_stmt {
			if parts.len == 0 { return 'return;' }
			if parts.len == 1 { return 'return ${parts[0]};' }
		}
		.expr_stmt { return parts[0] + ';' }
		.decl_assign, .assign, .selector_assign, .index_assign {
			if parts.len == 2 {
				decl := if n.kind == .decl_assign { 'auto ' } else { '' }
				return '${decl}${parts[0]} ${kernel_op(n.op)!} ${parts[1]};'
			}
		}
		.char_literal { return kernel_char(n.value) }
		.string_literal {
			if n.value.bytes().all(it.is_alnum() || it == `_`) {
				return 'KernelText{"${n.value}", ${n.value.len}}'
			}
		}
		.ident, .bool_literal { return n.value }
		.int_literal { return n.value.replace('_', '') }
		.infix { return '(${parts[0]} ${kernel_op(n.op)!} ${parts[1]})' }
		.prefix { return '(${kernel_op(n.op)!}${parts[0]})' }
		.postfix { return parts[0] + kernel_op(n.op)! }
		.paren { return '(${parts[0]})' }
		.call { return parts[0] + '(' + parts[1..].join(', ') + ')' }
		.cast_expr { return kernel_type(n.value_text())! + '(' + parts[0] + ')' }
		.index { return '${parts[0]}[${parts[1]}]' }
		.selector {
			if parts[0] == 'Kind' { return kernel_member(n.value) }
			return '${parts[0]}.${n.value}'
		}
		.struct_init { return kernel_type(n.value_text())! + '{' + parts.join(', ') + '}' }
		.field_init {
			if n.value == '' { return parts[0] }
		}
		else {}
	}
	return error('unsupported device syntax ${n.kind} at byte ${n.pos.offset}')
}

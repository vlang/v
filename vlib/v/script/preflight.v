module script

import v.flat
import v.pref
import v.scanner
import v.token
import v.types

// supported_os_fns lists the vlib/os functions admitted by preflight; v.eval runs them through vlib/os.
pub const supported_os_fns = ('abs_path base chdir chmod cp cp_all dir environ exec exec_opt exec_or_exit exec_or_panic ' +
	'executable execute execute_opt execute_or_exit execute_or_panic exists exists_in_system_path ' +
	'expand_tilde_to_home file_ext file_last_mod_unix file_name file_size find_abs_path_of_executable ' +
	'flush get_line get_lines get_lines_joined get_raw_line get_raw_lines_joined getenv getenv_opt ' +
	'getpid getppid getwd glob home_dir input is_abs_path is_dir is_executable is_file is_link ' +
	'is_readable is_writable join_path join_path_single ls lstat mkdir mkdir_all mv norm_path ' +
	'quoted_path raw_execute read_bytes read_file read_lines readlink real_path rm rmdir rmdir_all ' +
	'setenv stat symlink temp_dir unsetenv user_os vtmp_dir walk walk_ext write_file write_lines').fields()
// supported_os_consts, supported_os_structs, and the builtin/method allowlists list what preflight admits.
pub const supported_os_consts = ['args', 'path_separator', 'path_delimiter']
pub const supported_os_structs = ['os.Result', 'os.Stat', 'os.MvParams', 'os.CopyParams',
	'os.MkdirParams', 'os.WalkParams']
pub const supported_builtin_fns = 'print println eprint eprintln int_str i64_str u64_str str exit panic'.fields()
pub const supported_string_methods = 'i64 str contains starts_with ends_with all_after_last all_before_last trim_space'.fields()
pub const supported_array_methods = 'clone first last contains index join'.fields()
pub const supported_map_methods = 'keys values clone'.fields()
pub const supported_ierror_methods = 'msg str code'.fields()

struct PreflightCtx {
	a            &flat.FlatAst
	tc           &types.TypeChecker
	is_vsh       bool
	user_methods map[string]bool
	user_types   map[string]bool
	user_fns     map[string]bool
	top_consts   map[string]bool
mut:
	cur_file   string
	os_aliases map[string]bool
	scopes     []map[string]bool
	reasons    []FallbackReason
}

fn (mut c PreflightCtx) ref(cond bool, kind string, line int, msg string) {
	if cond {
		c.reasons << FallbackReason{kind, c.cur_file, line, msg}
	}
}

fn (c &PreflightCtx) is_bound_value(name string) bool {
	return name in c.top_consts || c.scopes.any(name in it)
}

fn (c &PreflightCtx) is_user_type(n string) bool {
	return (!n.contains('.') || n.starts_with('main.')) && n.all_after_last('.') in c.user_types
}

fn assign_split_children(node &flat.Node) ([]int, []int) {
	total := int(node.children_count)
	if total == 0 {
		return []int{}, []int{}
	}
	lhs_count := if total <= 2 {
		1
	} else if node.value.int() > 0 && node.value.int() <= total {
		node.value.int()
	} else {
		total / 2
	}
	rhs_count := total - lhs_count
	mut lhs_idx, mut rhs_idx := []int{cap: lhs_count}, []int{cap: rhs_count}
	for i in 0 .. lhs_count {
		idx := if i < rhs_count { i * 2 } else { rhs_count + i }
		if idx < total {
			lhs_idx << idx
		}
	}
	for i in 0 .. rhs_count {
		idx := i * 2 + 1
		if idx < total {
			rhs_idx << idx
		}
	}
	return lhs_idx, rhs_idx
}

fn (c &PreflightCtx) lvalue_has_index(id flat.NodeId) bool {
	mut cur := id
	for {
		n := c.a.node(cur)
		if n.kind == .index {
			return true
		}
		if n.kind in [.selector, .paren] && n.children_count > 0 {
			cur = c.a.child(n, 0)
			continue
		}
		return false
	}
}

// source_check_restricted_syntax refuses comptime `$`, `@[...]` attributes, non-shebang `#` directives, and legacy `[if ...]` attributes in O(N) time.
pub fn source_check_restricted_syntax(prefs &pref.Preferences, src string, file string) ?FallbackReason {
	mut fs := token.FileSet.new()
	mut s := scanner.new_scanner(prefs, .normal)
	s.init(fs.add_file(file, src.len), src)
	mut lsbr_depth, mut lsbr_pos, mut lsbr_saw_if := 0, 0, false
	for tok := s.scan(); tok != .eof; tok = s.scan() {
		if tok == .dollar {
			return FallbackReason{'comptime', file, src[..s.pos].count('\n') + 1, 'comptime `$`'}
		}
		if tok == .attribute {
			return FallbackReason{'attribute', file, src[..s.pos].count('\n') + 1, 'attribute `@[...]`'}
		}
		if tok == .hash && !(s.pos == 0 && src.starts_with('#!')) {
			return FallbackReason{'c_directive', file, src[..s.pos].count('\n') + 1, 'directive `#`'}
		}
		if lsbr_depth > 0 {
			if tok == .lcbr {
				lsbr_depth, lsbr_saw_if = 0, false
			} else if tok == .lsbr {
				lsbr_depth++
			} else if tok == .rsbr {
				lsbr_depth--
				if lsbr_depth == 0 && lsbr_saw_if {
					return FallbackReason{'comptime_branch', file, src[..lsbr_pos].count('\n') + 1, 'legacy `[if ...]` attribute'}
				}
			} else if lsbr_depth == 1 && tok == .key_if {
				lsbr_saw_if = true
			}
		} else if tok == .lsbr {
			lsbr_depth, lsbr_pos, lsbr_saw_if = 1, s.pos, false
		}
	}
	return none
}

// preflight_check validates user_file_set against a strict AST/type/stdlib allowlist.
pub fn preflight_check(a &flat.FlatAst, tc &types.TypeChecker, user_file_set map[string]bool, is_vsh bool) []FallbackReason {
	mut methods, mut utypes := map[string]bool{}, map[string]bool{}
	mut ufns, mut consts := map[string]bool{}, map[string]bool{}
	mut early_reasons := []FallbackReason{}
	mut scan_file := ''
	for node in a.nodes[a.user_code_start..] {
		if node.kind == .file {
			scan_file = node.value
		} else if node.kind == .directive && node.value.starts_with('@attributes:') {
			if scan_file == '' || scan_file in user_file_set {
				line := if sp := a.source_position(node.pos) { sp.line } else { 0 }
				early_reasons << FallbackReason{'attribute', scan_file, line, 'declaration attribute'}
			}
		} else if node.kind == .fn_decl && (node.is_static_type_method() || node.value.contains('.')) {
			methods[node.value] = true
			if node.value.contains('.') {
				methods['${node.value.all_before_last('.').all_after_last('.')}.${node.value.all_after_last('.')}'] = true
			}
		} else if node.kind == .fn_decl && node.value.len > 0 {
			ufns[node.value] = true
		} else if node.kind == .const_field && node.value.len > 0 {
			consts[node.value] = true
		} else if node.kind in [.struct_decl, .enum_decl] {
			utypes[node.value] = true
			for ci in 0 .. int(node.children_count) {
				ch := a.child_node(&node, ci)
				if ch.kind == .field_decl && ch.value.len > 0 {
					methods['${node.value}.${ch.value}'] = true
				}
			}
		}
	}
	mut c := PreflightCtx{a, tc, is_vsh, methods, utypes, ufns, consts, '', map[string]bool{}, [
		map[string]bool{},
	], early_reasons}
	mut has_entry := false
	for node in a.nodes[a.user_code_start..] {
		if node.kind != .file || node.value !in user_file_set {
			continue
		}
		c.cur_file, c.os_aliases = node.value, map[string]bool{}
		if is_vsh {
			c.os_aliases['os'] = true
		}
		if node.children_count > 0 && file_has_entry(a, &node) {
			has_entry = true
		}
		for ci in 0 .. int(node.children_count) {
			c.walk(a.child(&node, ci), false)
		}
	}
	c.ref(!has_entry, 'empty_script', 1, 'no `main` or top-level statements')
	return c.reasons
}

fn (mut c PreflightCtx) walk(id flat.NodeId, is_callee bool) {
	a, node := c.a, c.a.node(id)
	line := if sp := a.source_position(node.pos) { sp.line } else { 0 }
	if node.typ != 0 && node.kind !in [.import_decl, .struct_decl, .enum_decl, .directive] {
		c.check_type_id(node.typ, line)
	}
	if typ := c.tc.expr_type(id) {
		c.check_type(typ, line)
		c.ref(node.kind == .selector && !is_callee && typ is types.FnType, 'unadapted_method',
			line, 'method value')
	}
	c.check_node(node, is_callee, line)
	scoped := node.kind in [.block, .fn_decl, .fn_literal, .for_stmt, .for_in_stmt, .if_expr,
		.match_branch]
	if scoped {
		c.scopes << map[string]bool{}
	}
	defer {
		if scoped {
			c.scopes.pop()
		}
	}
	top := c.scopes.len - 1
	if node.kind == .param && node.value.len > 0 {
		c.scopes[top][node.value] = true
	}
	if node.kind == .decl_assign {
		lhs_idx, rhs_idx := assign_split_children(node)
		for ci in rhs_idx {
			c.walk(a.child(node, ci), false)
		}
		for ci in lhs_idx {
			lhs := a.child_node(node, ci)
			if lhs.kind == .ident && lhs.value.len > 0 {
				c.scopes[top][lhs.value] = true
			}
			c.walk(a.child(node, ci), false)
		}
		return
	}
	if node.kind == .for_in_stmt {
		hdr := if node.value == '4' { 4 } else { 3 }
		for ci in 2 .. hdr {
			if ci < int(node.children_count) {
				c.walk(a.child(node, ci), false)
			}
		}
		for ci in 0 .. 2 {
			if ci < int(node.children_count) && a.child_node(node, ci).kind == .ident {
				c.scopes[top][a.child_node(node, ci).value] = true
			}
		}
		for ci in hdr .. int(node.children_count) {
			c.walk(a.child(node, ci), false)
		}
		return
	}
	if node.kind == .array_init {
		for ci in 0 .. int(node.children_count) {
			cid := a.child(node, ci)
			ch := a.node(cid)
			if ch.kind == .field_init && ch.value == 'init' {
				c.scopes << {
					'index': true
				}
				c.walk(cid, false)
				c.scopes.pop()
			} else {
				c.walk(cid, false)
			}
		}
		return
	}
	for ci in 0 .. int(node.children_count) {
		c.walk(a.child(node, ci), node.kind == .call && ci == 0)
	}
}

fn (mut c PreflightCtx) check_node(node &flat.Node, is_callee bool, line int) {
	a := c.a
	match node.kind {
		.empty, .int_literal, .float_literal, .bool_literal, .string_interp, .paren, .field_init,
		.array_literal, .array_init, .map_init, .fn_literal, .or_expr, .enum_val, .range,
		.none_expr, .is_expr, .in_expr, .decl_assign, .return_stmt, .for_stmt, .break_stmt,
		.continue_stmt, .match_stmt, .match_branch, .defer_stmt, .assert_stmt, .field_decl,
		.const_decl, .const_field, .enum_field, .module_decl, .param, .file {
		}
		.if_expr {
			if node.children_count > 0 {
				cond := a.child_node(node, 0)
				if cond.kind == .decl_assign {
					lhs_idx, _ := assign_split_children(cond)
					c.ref(lhs_idx.len > 1, 'unsupported_construct', line, 'multi-binding if guard')
				}
			}
		}
		.assign, .selector_assign {
			lhs_idx, _ := assign_split_children(node)
			for ci in lhs_idx {
				c.ref(c.lvalue_has_index(a.child(node, ci)), 'unsupported_construct', line,
					'indexed write')
			}
		}
		.expr_stmt {
			if node.children_count > 0 {
				expr := a.child_node(node, 0)
				if expr.kind == .infix && expr.op == .left_shift && expr.children_count > 0 {
					c.ref(c.lvalue_has_index(a.child(expr, 0)), 'unsupported_construct', line,
						'indexed append')
				}
			}
		}
		.for_in_stmt {
			c.ref(node.op == .amp, 'unsupported_construct', line, 'mutable for-in')
		}
		.string_literal {
			c.ref(node.is_embed_payload(), 'embed_file', line, '`$embed_file`')
		}
		.cast_expr {
			c.check_type_id(node.source_value_id(), line)
		}
		.index {
			c.ref(node.op == .gated_index, 'unsupported_construct', line, 'gated index')
		}
		.prefix {
			c.ref(node.op !in [.minus, .not, .bit_not], 'unsupported_construct', line, 'prefix')
		}
		.postfix {
			c.ref(node.op !in [.inc, .dec], 'unsupported_construct', line, 'postfix')
			c.ref(node.children_count > 0 && c.lvalue_has_index(a.child(node, 0)),
				'unsupported_construct', line, 'indexed postfix write')
		}
		.block {
			c.ref(node.value != '', 'unsafe_block', line, 'block `${node.value}`')
		}
		.enum_decl {
			c.ref(node.typ_text() != '' || node.generic_params().len > 0, 'unsupported_construct',
				line, 'enum attr')
			c.check_type_id(node.enum_backing_type_id(), line)
		}
		.ident {
			if !is_callee && !c.is_bound_value(node.value) && node.value !in c.os_aliases
				&& node.value !in c.user_types && node.value !in ['err', '_'] {
				kind := if node.value in ['C', 'JS'] { 'c_interop' } else { 'unadapted_builtin' }
				c.ref(true, kind, line, 'unbound `${node.value}`')
			}
		}
		.infix {
			ok := node.op in [.plus, .minus, .mul, .div, .mod, .eq, .ne, .lt, .gt, .le, .ge, .amp,
				.pipe, .xor, .left_shift, .right_shift, .right_shift_unsigned, .logical_and,
				.logical_or]
			c.ref(!ok, if node.op == .arrow { 'concurrency' } else { 'unsupported_construct' },
				line, 'infix')
		}
		.directive {
			c.ref(!node.value.starts_with('!'), 'c_directive', line, 'directive')
		}
		.import_decl {
			c.ref(node.value !in ['builtin', 'os'], 'unadapted_module', line, 'module `${node.value}`')
			if node.value == 'os' {
				al := node.typ_text()
				c.os_aliases[if al != '' { al } else { 'os' }] = true
				c.ref(node.children_count > 0, 'unadapted_stdlib_call', line, 'selective `import os`')
			}
		}
		.struct_decl {
			c.ref(node.typ_text() != '' || node.generic_params().len > 0 || node.value.contains('['),
				'unsupported_construct', line, 'struct')
			for ci in 0 .. int(node.children_count) {
				ch := a.child_node(node, ci)
				gp := ch.generic_params()
				if ch.kind == .field_decl && gp.len > 0 {
					c.ref(gp.len > 1 || gp[0].bytes().any(it !in [`m`, `p`]), 'unsupported_construct',
						line, 'field attr/embed')
				}
			}
		}
		.fn_decl {
			c.ref(node.generic_params().len > 0 || node.value.contains('['), 'unsupported_construct',
				line, 'generic fn')
			c.ref(node.value.starts_with('C.') || node.value.starts_with('JS.'), 'c_interop', line,
				'interop fn')
		}
		.struct_init {
			s := node.value_text()
			c.ref(s == 'embed_file.EmbedFileData' || s.ends_with('.EmbedFileData'), 'embed_file',
				line, '`$embed_file`')
			c.ref(!c.is_user_type(s), 'unsupported_type', line, 'struct init `${s}`')
			c.check_type_id(node.source_value_id(), line)
		}
		.call {
			c.check_call(node, line)
		}
		.selector {
			if node.children_count == 0 {
				return
			}
			recv_id := a.child(node, 0)
			recv := a.node(recv_id)
			mut inner_id := recv_id
			for a.node(inner_id).kind == .paren && a.node(inner_id).children_count > 0 {
				inner_id = a.child(a.node(inner_id), 0)
			}
			inner := a.node(inner_id)
			c.ref(inner.kind == .index && inner.value == 'range', 'unsupported_construct', line,
				'slice selector')
			if is_callee || (recv.kind == .ident && recv.value in c.user_types) {
				return
			}
			if recv.kind == .ident && recv.value in c.os_aliases {
				c.ref(node.value !in supported_os_consts, 'unadapted_stdlib_const', line,
					'`os.${node.value}`')
				return
			}
			rt := c.tc.expr_type(recv_id) or { types.Type(types.Void{}) }
			ok := match rt {
				types.String, types.Map, types.Array, types.ArrayFixed { node.value == 'len' }
				types.Struct { true }
				else { false }
			}
			c.ref(!ok, 'unadapted_selector', line, 'selector `.${node.value}`')
		}
		else {
			c.ref(true, 'unsupported_construct', line, 'AST `${node.kind}`')
		}
	}
}

fn (mut c PreflightCtx) check_call(node &flat.Node, line int) {
	c.ref(node.call_type_args().len > 0, 'unsupported_construct', line, 'generic call')
	if node.children_count == 0 {
		return
	}
	a, callee := c.a, c.a.child_node(node, 0)
	if callee.kind == .ident {
		c.ref(callee.value.starts_with('$'), 'comptime_call', line, 'comptime')
		kind := if c.is_vsh { 'vsh_unqualified_os' } else { 'unadapted_builtin_call' }
		c.ref(!c.is_bound_value(callee.value) && callee.value !in c.user_fns
			&& callee.value !in supported_builtin_fns, kind, line, 'call `${callee.value}`')
		return
	}
	if callee.kind != .selector || callee.children_count == 0 {
		return
	}
	recv_id, m := a.child(callee, 0), callee.value
	recv := a.node(recv_id)
	if recv.kind == .ident && recv.value in c.os_aliases {
		c.ref(m !in supported_os_fns, 'unadapted_stdlib_call', line, '`os.${m}`')
		c.ref(m == 'walk' && node.children_count > 2 && a.child_node(node, 2).kind != .fn_literal,
			'unsupported_construct', line, 'named `os.walk` cb')
		return
	}
	if recv.kind == .ident && recv.value in c.user_types {
		c.ref(flat.encode_static_type_method_name(recv.value, m) !in c.user_methods
			&& '${recv.value}.${m}' !in c.user_methods, 'unadapted_method', line, 'method `${m}`')
		return
	}
	typ := c.tc.expr_type(recv_id) or {
		c.ref(true, 'unadapted_method', line, 'method `.${m}`')
		return
	}
	is_str0 := m == 'str' && node.children_count == 1
	ok := match typ {
		types.String {
			m in supported_string_methods
		}
		types.Array, types.ArrayFixed {
			m in supported_array_methods
		}
		types.Map {
			m in supported_map_methods
		}
		types.Interface {
			typ.name() in ['IError', 'builtin.IError'] && m in supported_ierror_methods
		}
		types.Primitive, types.Enum {
			is_str0
		}
		types.Struct {
			n := typ.name()
			c.is_user_type(n) && ('${n.all_after_last('.')}.${m}' in c.user_methods || is_str0)
		}
		else {
			false
		}
	}
	c.ref(!ok, 'unadapted_method', line, 'method `.${m}`')
}

fn (mut c PreflightCtx) check_type_id(tid u32, line int) {
	if tid == 0 {
		return
	}
	if flat.source_type_name(tid).contains('&') {
		c.ref(true, 'pointer_type', line, 'pointer')
	}
	c.check_type(c.tc.parse_canonical_type(tid), line)
}

fn (mut c PreflightCtx) check_type(typ types.Type, line int) {
	match typ {
		types.Void, types.String, types.None {}
		types.Primitive {
			int_is_64 := typ.size == 64 || (typ.size == 0 && pref.host_target().pointer_bits == 64)
			ok := !typ.props.has(.unsigned)
				&& ((!typ.props.has(.integer) && !typ.props.has(.float))
					|| (typ.props.has(.integer) && int_is_64)
					|| (typ.props.has(.float) && typ.size == 64))
			c.ref(!ok, 'narrow_numeric_type', line, 'numeric')
		}
		types.Struct {
			n := typ.name()
			ok := n in supported_os_structs || c.is_user_type(n)
			c.ref(!ok, 'unsupported_type', line, 'type `${n}`')
		}
		types.Enum {
			n := typ.name()
			c.ref(!c.is_user_type(n), 'unsupported_type', line, 'enum `${n}`')
		}
		types.Interface {
			n := typ.name()
			c.ref(n !in ['IError', 'builtin.IError'], 'unsupported_type', line, 'interface `${n}`')
		}
		types.Array, types.ArrayFixed {
			c.check_type(*typ.elem_type, line)
		}
		types.Map {
			c.check_type(*typ.key_type, line)
			c.check_type(*typ.value_type, line)
		}
		types.OptionType, types.ResultType {
			c.check_type(*typ.base_type, line)
		}
		types.MultiReturn {
			for mt in typ.types {
				c.check_type(mt, line)
			}
		}
		types.FnType {
			for p in typ.params {
				c.check_type(*p.typ, line)
			}
			c.check_type(*typ.return_type, line)
		}
		else {
			c.ref(true, 'unsupported_type', line, 'unsupported type')
		}
	}
}

fn file_has_entry(a &flat.FlatAst, parent &flat.Node) bool {
	for ci in 0 .. int(parent.children_count) {
		ch := a.child_node(parent, ci)
		if (ch.kind == .block && file_has_entry(a, ch))
			|| (ch.kind !in [.block, .module_decl, .import_decl, .directive, .struct_decl, .enum_decl,
				.const_decl, .global_decl, .type_decl, .interface_decl, .c_fn_decl]
				&& (ch.kind != .fn_decl || ch.value == 'main')) {
			return true
		}
	}
	return false
}

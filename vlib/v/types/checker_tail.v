module types

import os
import strings
import time
import v.flat
import v.token
import v.util
import v.vmod
import v.workers

const checker_option_void_source_type = flat.source_type_id('?void')
const checker_tail_source_any = flat.source_type_id('any')
const checker_tail_source_int_literal = flat.source_type_id('int_literal')
const checker_tail_source_float_literal = flat.source_type_id('float_literal')
const checker_tail_source_main = flat.source_type_id('main')
const checker_tail_source_diagnostic_int_literal = flat.source_type_id('int literal')
const checker_tail_source_diagnostic_float_literal = flat.source_type_id('float literal')

// last_index_between returns the last occurrence of needle that starts at or
// after lo and ends at or before end, scanning by index: a substr copy of the
// file prefix here costs megabytes per call on large sources.
fn last_index_between(source string, needle string, lo int, end int) int {
	stop := int_min(end, source.len)
	low := int_max(lo, 0)
	if needle == '' || stop - low < needle.len {
		return -1
	}
	for i := stop - needle.len; i >= low; i-- {
		mut j := 0
		for j < needle.len && unsafe { source.str[i + j] == needle.str[j] } {
			j++
		}
		if j == needle.len {
			return i
		}
	}
	return -1
}

fn (tc &TypeChecker) pointer_diagnostic_binding_type_id(id flat.NodeId, typ &Type) u32 {
	type_name_id := tc.type_name(typ)
	// Only pointer-flavored bindings can resolve to `nil`/`voidptr`; skip the
	// source scan for every other type (this runs for each compound assign).
	if unalias_type(typ) !is Pointer && type_name_id !in [flat.source_type_voidptr,
		flat.source_type_nil] {
		return type_name_id
	}
	if !tc.valid_node_id(id) {
		return type_name_id
	}
	node := tc.a.node(id)
	if node.kind != .ident || node.value.len == 0 || !node.pos.is_valid() {
		return type_name_id
	}
	file := tc.a.source_files[node.pos.id] or { return type_name_id }
	source := tc.source_texts_by_file[file.name] or { return type_name_id }
	end := int_min(int_max(node.pos.offset, 0), source.len)
	// A local `x := ...` declaration can only appear inside the enclosing
	// function; bounding the backward scan there keeps misses (params, struct
	// fields) from walking to the top of the file.
	mut scan_lo := 0
	if tc.fn_context.node_id >= 0 && tc.fn_context.node_id < tc.a.nodes.len {
		fn_node := tc.a.nodes[tc.fn_context.node_id]
		if fn_node.pos.id == node.pos.id && fn_node.pos.offset >= 0 && fn_node.pos.offset < end {
			scan_lo = fn_node.pos.offset
		}
	}
	decl_needle := '${node.value} :='
	decl_start := last_index_between(source, decl_needle, scan_lo, end)
	if decl_start >= 0 {
		decl_end := source.index_after('\n', decl_start) or { end }
		decl_source := source[decl_start..int_min(decl_end, end)]
		rhs := decl_source.all_after(':=').all_before('//').trim_space()
		compact_rhs := rhs.replace(' ', '').replace('\t', '')
		// Match the established checker: only a binding initialized directly
		// from nil is known to be nil. A typed pointer cast such as
		// `&Node(unsafe { nil })` remains a pointer and may be assigned before
		// it is dereferenced.
		if compact_rhs in ['nil', 'unsafe{nil}'] {
			return flat.source_type_nil
		}
		if compact_rhs.starts_with('voidptr(') {
			return flat.source_type_voidptr
		}
	}
	return type_name_id
}

fn (tc &TypeChecker) pointer_diagnostic_binding_type_name(id flat.NodeId, typ &Type) string {
	return flat.source_type_name(tc.pointer_diagnostic_binding_type_id(id, typ))
}

fn (tc &TypeChecker) compound_assignment_source_operator(lhs_id flat.NodeId, rhs_id flat.NodeId, op flat.Op) string {
	fallback := assignment_operator_text(op)
	if op !in [.amp_assign, .pipe_assign] || !tc.valid_node_id(lhs_id) || !tc.valid_node_id(rhs_id) {
		return fallback
	}
	lhs := tc.a.node(lhs_id)
	rhs := tc.a.node(rhs_id)
	file := tc.a.source_files[lhs.pos.id] or { return fallback }
	source := tc.source_texts_by_file[file.name] or { return fallback }
	start := int_max(0, lhs.pos.end)
	end := int_min(rhs.pos.offset, source.len)
	if start < end {
		between := source[start..end]
		if between.contains('&&=') {
			return '&&='
		}
		if between.contains('||=') {
			return '||='
		}
	}
	return fallback
}

fn (tc &TypeChecker) compound_assignment_operator_pos(lhs_id flat.NodeId, rhs_id flat.NodeId, op string) token.Pos {
	if !tc.valid_node_id(lhs_id) || !tc.valid_node_id(rhs_id) {
		return token.Pos{}
	}
	lhs := tc.a.nodes[int(lhs_id)]
	rhs := tc.a.nodes[int(rhs_id)]
	file := tc.a.source_files[lhs.pos.id] or { return lhs.pos }
	source := tc.source_texts_by_file[file.name] or { return lhs.pos }
	start := int_max(0, lhs.pos.end)
	end := int_min(rhs.pos.offset, source.len)
	if start < end {
		if relative := source[start..end].index(op) {
			op_start := start + relative
			return token.new_span(lhs.pos.id, op_start, op_start + op.len)
		}
	}
	return lhs.pos
}

fn (tc &TypeChecker) diagnostic_expr_type_id(id flat.NodeId, typ &Type) u32 {
	clean := unalias_type(typ)
	if clean is FnType {
		if display_id := tc.expr_diagnostic_fn_type(id) {
			return display_id
		}
		return diagnostic_fn_spacing_type_id(tc.type_name(clean))
	}
	match tc.a.node(id).kind {
		.int_literal { return checker_tail_source_diagnostic_int_literal }
		.float_literal { return checker_tail_source_diagnostic_float_literal }
		else {}
	}
	type_name_id := tc.type_name(typ)
	if !flat.source_type_shape(type_name_id).has(.dotted) {
		return diagnostic_fn_spacing_type_id(type_name_id)
	}
	return flat.source_type_id(tc.diagnostic_type_name(typ).replace_once('fn(', 'fn ('))
}

fn diagnostic_fn_spacing_type_id(type_name_id u32) u32 {
	if scalar_builtin_type_name_id(type_name_id) {
		return type_name_id
	}
	name := flat.source_type_name(type_name_id)
	if !name.contains('fn(') {
		return type_name_id
	}
	return flat.source_type_id(name.replace_once('fn(', 'fn ('))
}

fn (tc &TypeChecker) diagnostic_expr_type_name(id flat.NodeId, typ &Type) string {
	return flat.source_type_name(tc.diagnostic_expr_type_id(id, typ))
}

fn (tc &TypeChecker) diagnostic_type_name(typ &Type) string {
	raw := typ.name()
	if !raw.contains('.') {
		return raw
	}
	if display := tc.diagnostic_qualified_name(raw) {
		return display
	}
	prefix := raw.all_before('.')
	info := tc.current_file_import_info()
	if isnil(info) {
		return raw
	}
	for _, module_path in info.imports {
		if module_path.contains('.') && module_path.all_after_last('.') == prefix {
			return module_path + raw[prefix.len..]
		}
	}
	if module_path := tc.file_import_suffix_paths['${tc.cur_file}\x00${prefix}'] {
		return module_path + raw[prefix.len..]
	}
	return raw
}

fn (tc &TypeChecker) diagnostic_qualified_name(name string) ?string {
	if !name.contains('.') {
		return none
	}
	base_name := name.all_before('[')
	module_name := base_name.all_before_last('.')
	if module_name in ['', 'main', 'builtin', 'C', 'JS'] {
		return none
	}
	module_suffix := module_name.all_after_last('.')
	if module_path := tc.file_import_suffix_paths['${tc.cur_file}\x00${module_suffix}'] {
		if module_path != module_name && module_path.ends_with('.${module_name}') {
			return module_path + name[module_name.len..]
		}
	}
	info := tc.current_file_import_info()
	if !isnil(info) {
		for _, module_path in info.imports {
			if module_path != module_name && module_path.ends_with('.${module_name}') {
				return module_path + name[module_name.len..]
			}
		}
	}
	if tc.module_diagnostic_root == '' {
		return none
	}
	// A spelling that was never interned names no collected struct.
	mut declaration_file := if base_id := flat.source_type_existing_id(base_name) {
		tc.struct_files[base_id] or { tc.fn_type_files[base_name] or { '' } }
	} else {
		tc.fn_type_files[base_name] or { '' }
	}
	if declaration_file == '' {
		for file, declared_module in tc.file_modules {
			if declared_module == module_name
				|| declared_module.all_after_last('.') == module_name.all_after_last('.') {
				declaration_file = file
				break
			}
		}
	}
	if declaration_file == '' {
		return none
	}
	display_module := tc.diagnostic_module_name(module_name, declaration_file)
	if display_module == module_name {
		return none
	}
	return display_module + name[module_name.len..]
}

fn (tc &TypeChecker) diagnostic_module_name(module_name string, declaration_file string) string {
	// The directories of the parsed sources are in the table of resolved paths.
	root := tc.a.real_source_path(tc.module_diagnostic_root).replace('\\', '/').trim_right('/')
	directory := tc.a.real_source_path(os.dir(declaration_file)).replace('\\', '/').trim_right('/')
	if root == '' || directory == '' || directory == root || !directory.starts_with(root + '/') {
		return module_name
	}
	relative := directory[root.len + 1..].replace('/', '.')
	root_name := root.all_after_last('/')
	if root_name == '' || relative == '' {
		return module_name
	}
	return '${root_name}.${relative}'
}

fn assignment_operator_text(op flat.Op) string {
	return match op {
		.assign { '=' }
		.plus_assign { '+=' }
		.minus_assign { '-=' }
		.mul_assign { '*=' }
		.div_assign { '/=' }
		.mod_assign { '%=' }
		.amp_assign { '&=' }
		.pipe_assign { '|=' }
		.xor_assign { '^=' }
		.left_shift_assign { '<<=' }
		.right_shift_assign { '>>=' }
		.right_shift_unsigned_assign { '>>>=' }
		.power_assign { '**=' }
		else { '' }
	}
}

fn compound_assignment_infix_op(op flat.Op) ?flat.Op {
	return match op {
		.plus_assign { flat.Op.plus }
		.minus_assign { flat.Op.minus }
		.mul_assign { flat.Op.mul }
		.div_assign { flat.Op.div }
		.mod_assign { flat.Op.mod }
		.amp_assign { flat.Op.amp }
		.pipe_assign { flat.Op.pipe }
		.xor_assign { flat.Op.xor }
		.left_shift_assign { flat.Op.left_shift }
		.right_shift_assign { flat.Op.right_shift }
		.right_shift_unsigned_assign { flat.Op.right_shift_unsigned }
		.power_assign { flat.Op.power }
		else { none }
	}
}

@[direct_array_access]
fn (tc &TypeChecker) source_text_for_node(id flat.NodeId) string {
	if !tc.valid_node_id(id) {
		return ''
	}
	node := tc.a.nodes[int(id)]
	source := tc.source_texts_by_id[node.pos.id] or {
		file := tc.a.source_files[node.pos.id] or { return node.value }
		tc.source_texts_by_file[file.name] or { return node.value }
	}
	mut start := int_max(0, int_min(node.pos.offset, source.len))
	mut end := int_max(start, int_min(node.pos.end, source.len))
	if end <= start {
		return node.value
	}
	for start < end && (source[start] == ` ` || (source[start] >= `\t` && source[start] <= `\r`)) {
		start++
	}
	for end > start && (source[end - 1] == ` `
		|| (source[end - 1] >= `\t` && source[end - 1] <= `\r`)) {
		end--
	}
	// Source text stays owned by the checker. The clamped, trimmed span only
	// borrows those bytes, like the node.value fallback above.
	return unsafe { source.substr_unsafe(start, end) }
}

fn (tc &TypeChecker) checker_fixture_template_ident_pos(id flat.NodeId, pos token.Pos) token.Pos {
	if !tc.checker_fixture_mode || !tc.valid_node_id(id) || pos.id !in tc.a.template_actions
		|| tc.a.node(id).kind != .ident || pos.offset + 1 >= pos.end {
		return pos
	}
	shifted := token.new_span(pos.id, pos.offset + 1, pos.end)
	reported_column := tc.a.node(id).pos.reported_column()
	return if reported_column > 0 {
		shifted.with_reported_column(reported_column)
	} else {
		shifted
	}
}

fn (tc &TypeChecker) node_is_c_source(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return tc.cur_file.ends_with('.c.v')
	}
	node := tc.a.node(id)
	file := tc.a.source_files[node.pos.id] or { return tc.cur_file.ends_with('.c.v') }
	return file.name.ends_with('.c.v')
}

// node_source_starts_with reports whether the node's source span, after
// skipping leading whitespace, starts with prefix — the in-place equivalent of
// source_text_for_node(id).starts_with(prefix), without the span substr copy
// (this runs for every `&x` prefix expression and unsafe-argument check).
fn (tc &TypeChecker) node_source_starts_with(id flat.NodeId, prefix string) bool {
	if !tc.valid_node_id(id) {
		return ''.starts_with(prefix)
	}
	node := tc.a.nodes[int(id)]
	file := tc.a.source_files[node.pos.id] or { return node.value.starts_with(prefix) }
	source := tc.source_texts_by_file[file.name] or { return node.value.starts_with(prefix) }
	start := int_max(0, int_min(node.pos.offset, source.len))
	end := int_max(start, int_min(node.pos.end, source.len))
	if end <= start {
		return node.value.starts_with(prefix)
	}
	mut i := start
	for i < end && source[i] in [` `, `\t`, `\n`, `\r`] {
		i++
	}
	if end - i < prefix.len {
		return false
	}
	for j in 0 .. prefix.len {
		if unsafe { source.str[i + j] != prefix.str[j] } {
			return false
		}
	}
	return true
}

// node_source_contains reports whether the node's source span contains needle,
// scanning the file text in place: substr-copying a large span (a match
// statement can cover thousands of lines) per query multiplies into megabytes.
// The span is not trimmed; a needle match in leading/trailing whitespace is
// impossible for identifier-like needles.
fn (tc &TypeChecker) node_source_contains(id flat.NodeId, needle string) bool {
	if needle == '' || !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	file := tc.a.source_files[node.pos.id] or { return node.value.contains(needle) }
	source := tc.source_texts_by_file[file.name] or { return node.value.contains(needle) }
	start := int_max(0, int_min(node.pos.offset, source.len))
	end := int_max(start, int_min(node.pos.end, source.len))
	if end - start < needle.len {
		return false
	}
	for i := start; i <= end - needle.len; i++ {
		mut j := 0
		for j < needle.len && unsafe { source.str[i + j] == needle.str[j] } {
			j++
		}
		if j == needle.len {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) check_import_symbol_conflict(id flat.NodeId, name string) {
	if name == '' || name == '_' || !tc.has_explicit_import(name) {
		return
	}
	tc.check_import_symbol_conflict_at(id, name, tc.node_value_diagnostic_pos(id))
}

fn (mut tc TypeChecker) check_import_symbol_conflict_at(id flat.NodeId, name string, pos token.Pos) {
	// A cached header combines imports from different source files. Its names
	// were already checked in their original file scopes before being cached.
	if is_module_cache_header(tc.cur_file) {
		return
	}
	if name == '' || name == '_' || !tc.has_explicit_import(name) {
		return
	}
	tc.record_error_at(.duplicate_decl, 'duplicate of an import symbol `${name}`', id, pos)
}

fn (mut tc TypeChecker) check_module_name_conflict(id flat.NodeId, name string) {
	if name == '' || name == '_' {
		return
	}
	if tc.should_check_source_name(id) && name == tc.cur_module
		&& !tc.current_file_uses_nested_module_path() {
		tc.record_error_at(.duplicate_decl, 'duplicate of a module name `${name}`', id, tc.node_value_diagnostic_pos(id))
	}
	tc.check_imported_module_prefix(id, name, '')
}

fn (tc &TypeChecker) current_file_module_source_path() string {
	if !isnil(tc.a) {
		if source := tc.a.cached_header_sources[tc.cur_file] {
			return source
		}
	}
	return tc.cur_file
}

// CheckerFsMemo holds file system answers while a pass asks them for every file.
// They do not change during a compilation.
@[heap]
struct CheckerFsMemo {
mut:
	real_paths   map[string]string
	vmod_roots   map[string]string // by source directory
	source_roots map[string]string // by v.mod root, '' without a manifest
}

// memo_real_path is os.real_path, remembered while tc.fs_memo is set.
fn (tc &TypeChecker) memo_real_path(path string) string {
	if isnil(tc.fs_memo) {
		return os.real_path(path)
	}
	mut memo := unsafe { tc.fs_memo }
	if real := memo.real_paths[path] {
		return real
	}
	real := os.real_path(path)
	memo.real_paths[path] = real
	return real
}

// memo_vmod_root_for_file is checker_vmod_root_for_file, remembered per directory
// while tc.fs_memo is set.
fn (tc &TypeChecker) memo_vmod_root_for_file(file string) string {
	if isnil(tc.fs_memo) || file == '' {
		return checker_vmod_root_for_file(file)
	}
	mut memo := unsafe { tc.fs_memo }
	dir := os.dir(file)
	if root := memo.vmod_roots[dir] {
		return root
	}
	root := checker_vmod_root_for_file(file)
	memo.vmod_roots[dir] = root
	return root
}

// manifest_source_root returns the real source root that the v.mod in
// `vmod_root` declares, or '' without one.
fn (tc &TypeChecker) manifest_source_root(vmod_root string) string {
	if !isnil(tc.fs_memo) {
		if root := tc.fs_memo.source_roots[vmod_root] {
			return root
		}
	}
	mut source_root := ''
	if manifest := vmod.from_file(os.join_path(vmod_root, 'v.mod')) {
		source_root = os.real_path(manifest.source_root(vmod_root)).replace('\\', '/').trim_right('/')
	}
	if !isnil(tc.fs_memo) {
		mut memo := unsafe { tc.fs_memo }
		memo.source_roots[vmod_root] = source_root
	}
	return source_root
}

fn (tc &TypeChecker) current_file_uses_nested_module_path() bool {
	normalized := tc.current_file_module_source_path().replace('\\', '/')
	dir := normalized.all_before_last('/')
	if dir == '' || (tc.cur_module != dir.all_after_last('/')
		&& tc.cur_module.all_after_last('.') != dir.all_after_last('/')) {
		return false
	}
	project_dir := os.real_path(dir).replace('\\', '/').trim_right('/')
	if source_root := tc.current_file_module_source_root() {
		if project_dir.starts_with(source_root + '/') {
			return project_dir[source_root.len + 1..].contains('/')
		}
	}
	root := tc.module_diagnostic_root.replace('\\', '/').trim_right('/')
	if root != '' {
		if dir.starts_with(root + '/') {
			return dir[root.len + 1..].contains('/')
		}
		resolved_dir := os.real_path(dir).replace('\\', '/').trim_right('/')
		resolved_root := os.real_path(root).replace('\\', '/').trim_right('/')
		if resolved_root != '' && resolved_dir.starts_with(resolved_root + '/') {
			return resolved_dir[resolved_root.len + 1..].contains('/')
		}
	}
	mut relative := normalized
	if marker := normalized.last_index('/vlib/') {
		relative = normalized[marker + '/vlib/'.len..]
	} else if normalized.starts_with('vlib/') {
		relative = normalized['vlib/'.len..]
	} else {
		// A matching directory name alone cannot establish a top-level module.
		// An entry directory can be a sibling of imported project submodules.
		return os.is_dir(dir)
	}
	return relative.all_before_last('/').contains('/')
}

fn (tc &TypeChecker) current_file_module_path_identity() ?string {
	directory := tc.memo_real_path(os.dir(tc.current_file_module_source_path())).replace('\\', '/').trim_right('/')
	source_root := tc.current_file_module_source_root() or { return none }
	if source_root == '' || !directory.starts_with(source_root + '/') {
		return none
	}
	relative := directory[source_root.len + 1..]
	identity := relative.replace('/', '.')
	if relative.all_after_last('/') != tc.cur_module && identity != tc.cur_module {
		return none
	}
	return identity
}

fn (tc &TypeChecker) current_file_module_source_root() ?string {
	source_file := tc.current_file_module_source_path()
	directory := tc.memo_real_path(os.dir(source_file)).replace('\\', '/').trim_right('/')
	vmod_root := tc.memo_vmod_root_for_file(source_file)
	source_root := tc.manifest_source_root(vmod_root)
	for root in tc.module_search_paths {
		search_root := tc.memo_real_path(root).replace('\\', '/').trim_right('/')
		if search_root.len > 0 && directory.starts_with(search_root + '/') {
			if source_root.starts_with(search_root + '/') && directory.starts_with(source_root + '/') {
				return source_root
			}
			return search_root
		}
	}
	if tc.compiler_vroot.len > 0 {
		vlib_root := tc.memo_real_path(os.join_path(tc.compiler_vroot, 'vlib')).replace('\\', '/').trim_right('/')
		if directory.starts_with(vlib_root + '/') {
			if source_root.starts_with(vlib_root + '/') && directory.starts_with(source_root + '/') {
				return source_root
			}
			return vlib_root
		}
	}
	if source_root != '' && directory.starts_with(source_root + '/') {
		return source_root
	}
	// Without a manifest or -path, the resolver can still find an import in an
	// ancestor directory. Only a resolved import of this directory establishes
	// that identity; a same-named dependency in a global root takes precedence.
	if info := tc.file_imports_by_file[tc.cur_file] {
		for _, module_path in info.imports {
			resolved_dir := tc.a.resolved_module_dirs[module_path] or { continue }
			if resolved_dir.replace('\\', '/').trim_right('/') != directory {
				continue
			}
			if module_path.all_after_last('.') != tc.cur_module || !module_path.contains('.') {
				continue
			}
			suffix := '/' + module_path.replace('.', '/')
			if directory.ends_with(suffix) && directory.len > suffix.len {
				return directory[..directory.len - suffix.len]
			}
		}
	}
	return none
}

fn (tc &TypeChecker) imported_module_prefix(id flat.NodeId, name string) ?string {
	if !tc.valid_node_id(id) || !name.contains('__') {
		return none
	}
	node := tc.a.node(id)
	if !node.pos.is_valid() {
		return none
	}
	file := tc.a.source_files[node.pos.id] or { return none }
	if tc.diagnostic_files.len > 0 && file.name !in tc.diagnostic_files {
		return none
	}
	prefix := name.all_before('__')
	if prefix == 'builtin' {
		return prefix
	}
	info := tc.file_imports_by_file[file.name] or { return none }
	for alias, module_name in info.imports {
		if prefix == alias || prefix == module_name.all_after_last('.') {
			return prefix
		}
	}
	return none
}

fn (mut tc TypeChecker) check_imported_module_prefix(id flat.NodeId, name string, keyword string) {
	prefix := tc.imported_module_prefix(id, name) or { return }
	pos := if keyword != '' {
		tc.fn_declaration_diagnostic_pos(tc.a.node(id))
	} else {
		tc.node_value_diagnostic_pos(id)
	}
	tc.record_error_at(.duplicate_decl, 'identifier cannot use prefix `${prefix}__` of imported module `${prefix}`', id, pos)
}

fn (tc &TypeChecker) source_module_declares_fn(name string) bool {
	mut module_name := ''
	for index in tc.top_level_idx {
		node := tc.a.nodes[index]
		if node.kind == .file {
			module_name = ''
		} else if node.kind == .module_decl {
			module_name = node.value
		} else if node.kind == .fn_decl
			&& (module_name == tc.cur_module || (module_name == '' && tc.cur_module == 'main'))
			&& node.value == name && !local_fn_decl_is_transform_created(node.value) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) fn_receiver_param_diagnostic_pos(node flat.Node, name string) token.Pos {
	header_pos := tc.fn_declaration_diagnostic_pos(node)
	file := tc.a.source_files[header_pos.id] or { return header_pos }
	source := tc.source_texts_by_file[file.name] or { return header_pos }
	if header_pos.offset < 0 || header_pos.end > source.len || header_pos.end <= header_pos.offset {
		return header_pos
	}
	header := source[header_pos.offset..header_pos.end]
	open := header.index_u8(`(`)
	close := header.index_u8(`)`)
	if open < 0 || close <= open {
		return header_pos
	}
	receiver := header[open + 1..close]
	relative := receiver.index(name) or { return header_pos }
	start := header_pos.offset + open + 1 + relative
	return token.new_span(header_pos.id, start, start + name.len)
}

fn (tc &TypeChecker) fn_option_receiver_diagnostic_pos(node flat.Node, name string) token.Pos {
	name_pos := tc.fn_receiver_param_diagnostic_pos(node, name)
	file := tc.a.source_files[name_pos.id] or { return name_pos }
	source := tc.source_texts_by_file[file.name] or { return name_pos }
	end := int_min(source.len, name_pos.end + 2)
	if name_pos.end < end && source[name_pos.end..end].contains('?') {
		return token.new_span(name_pos.id, name_pos.offset, end)
	}
	return name_pos
}

fn (mut tc TypeChecker) check_compound_index_assignment_getter(assign_id flat.NodeId, lhs_id flat.NodeId, op flat.Op) {
	if !assignment_op_reads_lhs(op) || int(lhs_id) < 0 {
		return
	}
	lhs := tc.a.nodes[int(lhs_id)]
	if lhs.kind != .index || lhs.children_count == 0 {
		return
	}
	base_id := tc.a.child(&lhs, 0)
	base_type_raw := tc.resolve_type(base_id)
	if setter := tc.index_overload_call_info(base_type_raw, true) {
		if getter := tc.index_overload_call_info(base_type_raw, false) {
			err_count := tc.errors.len
			tc.check_index_overload_args(lhs_id, lhs, getter)
			if tc.errors.len != err_count {
				return
			}
			if !tc.compound_index_overload_index_params_match(setter, getter) {
				if tc.should_diagnose(lhs_id) {
					tc.record_error(.assignment_mismatch, 'compound overloaded index assignment requires matching `[]` and `[]=` index parameter types', assign_id)
				}
				return
			}
			if !tc.compound_index_overload_value_params_match(setter, getter) {
				if tc.should_diagnose(lhs_id) {
					tc.record_error(.assignment_mismatch, 'compound overloaded index assignment requires `[]` return type compatible with `[]=` value parameter type', assign_id)
				}
				return
			}
			return
		}
		if tc.should_diagnose(lhs_id) {
			tc.record_error(.assignment_mismatch, 'compound overloaded index assignment requires a matching `[]` getter', assign_id)
		}
	}
}

fn (tc &TypeChecker) compound_index_overload_index_params_match(setter CallInfo, getter CallInfo) bool {
	if setter.params.len < 2 || getter.params.len < 2 {
		return true
	}
	return tc.c_type(setter.params[1]) == tc.c_type(getter.params[1])
}

fn (tc &TypeChecker) compound_index_overload_value_params_match(setter CallInfo, getter CallInfo) bool {
	if setter.params.len < 3 {
		return true
	}
	return tc.type_compatible(getter.return_type, setter.params[2])
}

fn assignment_op_reads_lhs(op flat.Op) bool {
	return match op {
		.plus_assign, .minus_assign, .mul_assign, .power_assign, .div_assign, .mod_assign,
		.amp_assign, .pipe_assign, .xor_assign, .left_shift_assign, .right_shift_assign,
		.right_shift_unsigned_assign {
			true
		}
		else {
			false
		}
	}
}

fn (tc &TypeChecker) assignment_types_compatible(rhs_id flat.NodeId, rhs_type &Type, expected_type &Type, op flat.Op) bool {
	if tc.translated_numeric_expr_compatible(rhs_id, rhs_type, expected_type)
		|| (tc.node_is_in_translated_file(rhs_id) && op in [.plus_assign, .minus_assign]
			&& unalias_type(expected_type) is Pointer && translated_integer_type(rhs_type)) {
		return true
	}
	if op == .assign && tc.fn_storage_voidptr_mismatch(rhs_id, rhs_type, expected_type) {
		return false
	}
	if op == .assign
		&& tc.translated_fixed_array_pointer_compatible(rhs_id, rhs_type,
			expected_type) {
		return true
	}
	if op == .assign
		&& tc.fixed_array_address_to_byte_pointer_compatible(rhs_id, rhs_type, expected_type) {
		return true
	}
	if unalias_type(expected_type).is_integer() && tc.c_scalar_byte_literal_arg(rhs_id) {
		return true
	}
	if tc.expr_tail_is_nil(rhs_id) {
		if _ := fn_type_from_type(expected_type) {
			return true
		}
	}
	if base := tc.mut_param_expr_base(rhs_id, rhs_type) {
		if tc.type_compatible(base, expected_type)
			|| tc.pointer_value_compatible(base, expected_type) {
			return true
		}
	}
	clean_rhs := unalias_type(rhs_type)
	clean_expected := unalias_type(expected_type)
	if op == .assign && clean_expected is OptionType && clean_expected.base_type is Pointer
		&& tc.type_compatible(clean_rhs, clean_expected.base_type.base_type) {
		return true
	}
	if op == .assign && clean_rhs.source_type_id() == flat.source_type_int && clean_expected.source_type_id() == flat.source_type_f64 {
		return true
	}
	if op == .assign && clean_expected.is_float()
		&& (tc.assignment_integer_constant_operand(rhs_id) != none
			|| tc.is_untyped_integer_constant_expr(rhs_id)) {
		if _ := tc.implicit_integer_constant_value(rhs_id, rhs_type) {
			return true
		}
	}
	if op == .assign && clean_rhs.is_integer() && clean_expected.is_float() {
		literal_id := tc.assignment_integer_literal_operand(rhs_id) or { return false }
		return tc.expr_compatible(literal_id, rhs_type, expected_type)
	}
	if op == .assign && clean_expected is FnType
		&& tc.fn_types_match_ignoring_module_qualification(clean_expected, clean_rhs) {
		return true
	}
	if clean_expected is SumType {
		return tc.direct_sum_assignment_variant_matches(rhs_type, clean_expected)
	}
	return tc.expr_compatible(rhs_id, rhs_type, expected_type)
		|| tc.pointer_value_compatible(rhs_type, expected_type)
		|| tc.pointer_arithmetic_assign_compatible(op, rhs_type, expected_type)
}

// Signs and parentheses preserve named integer constant assignment compatibility.
fn (tc &TypeChecker) assignment_integer_constant_operand(id flat.NodeId) ?flat.NodeId {
	mut current := id
	for tc.valid_node_id(current) {
		if tc.expr_root_constant_name(current) != none {
			return current
		}
		node := tc.a.node(current)
		if node.children_count != 1 {
			return none
		}
		if node.kind != .paren && (node.kind != .prefix || node.op !in [.plus, .minus]) {
			return none
		}
		current = tc.a.child(node, 0)
	}
	return none
}

// Arithmetic on integer literals and on the constants declared by them is still
// untyped, like the literal it folds to: `x = 6 * tile_size` assigns to a float.
// Casts, typed constants and variables give the expression a type of its own.
fn (tc &TypeChecker) is_untyped_integer_constant_expr(id flat.NodeId) bool {
	mut states := map[flat.NodeId]u8{}
	known, has_float := tc.untyped_numeric_literal_expr_info(id, mut states)
	return known && !has_float && !tc.expr_names_visible_local(id)
}

// expr_names_visible_local reports whether an identifier in `id` is a local or a
// parameter, which hides a constant of the same name.
fn (tc &TypeChecker) expr_names_visible_local(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .ident {
		return tc.visible_local_scope_owns_name(node.value)
	}
	for i in 0 .. node.children_count {
		if tc.expr_names_visible_local(tc.a.child(node, i)) {
			return true
		}
	}
	return false
}

// Signs and parentheses preserve literal assignment compatibility.
// Casts and other typed expressions are not literal operands.
fn (tc &TypeChecker) assignment_integer_literal_operand(id flat.NodeId) ?flat.NodeId {
	mut current := id
	for tc.valid_node_id(current) {
		node := tc.a.node(current)
		if node.kind == .int_literal {
			return current
		}
		if node.children_count != 1 {
			return none
		}
		if node.kind != .paren && (node.kind != .prefix || node.op !in [.plus, .minus]) {
			return none
		}
		current = tc.a.child(node, 0)
	}
	return none
}

fn (tc &TypeChecker) fn_storage_voidptr_mismatch(expr_id flat.NodeId, actual &Type, expected &Type) bool {
	return is_fn_pointer_type(expected) && fn_param_is_voidptr_type(actual) && tc.unsafe_depth == 0
		&& !tc.current_fn_declared_unsafe() && !tc.expr_is_unsafe_nil(expr_id)
		&& !tc.branch_values_are_unsafe_nil_or_typed(expr_id)
		&& !tc.node_is_in_translated_file(expr_id)
}

// branch_values_are_unsafe_nil_or_typed reports whether every value of an
// `if`/`match` expression is `unsafe { nil }` or has a non-voidptr type, as in
// `if raw { unsafe { nil } } else { callback }`. The branch types are checked
// against the storage type separately.
fn (tc &TypeChecker) branch_values_are_unsafe_nil_or_typed(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.paren, .expr_stmt] && node.children_count == 1 {
		return tc.branch_values_are_unsafe_nil_or_typed(tc.a.child(&node, 0))
	}
	mut branch_ids := []flat.NodeId{}
	if node.kind == .if_expr {
		if node.children_count <= 2 {
			return false
		}
		branch_ids << tc.a.child(&node, 1)
		else_id := tc.a.child(&node, 2)
		if tc.a.nodes[int(else_id)].kind == .if_expr {
			if !tc.branch_values_are_unsafe_nil_or_typed(else_id) {
				return false
			}
		} else {
			branch_ids << else_id
		}
	} else if node.kind == .match_stmt {
		for i in 1 .. node.children_count {
			branch_ids << tc.a.child(&node, i)
		}
	} else {
		return false
	}
	for branch_id in branch_ids {
		if tc.branch_tail_never_returns(branch_id) {
			continue
		}
		tail_id := tc.branch_tail_expr_id(branch_id)
		if !tc.valid_node_id(tail_id) {
			return false
		}
		if tc.branch_tail_is_nil(tail_id) || tc.branch_values_are_unsafe_nil_or_typed(tail_id) {
			continue
		}
		// Branch locals are out of scope here; use the type recorded while checking
		// the tail instead of resolving its identifier in the enclosing scope.
		tail_type := tc.expr_type(tail_id) or { tc.resolve_type(tail_id) }
		if type_contains_unknown(tail_type) || fn_param_is_voidptr_type(tail_type) {
			return false
		}
	}
	return true
}

// branch_tail_is_nil reports whether a branch value is `nil`; the branch tail of
// `unsafe { nil }` is the literal itself.
fn (tc &TypeChecker) branch_tail_is_nil(tail_id flat.NodeId) bool {
	return tc.expr_is_unsafe_nil(tail_id)
		|| (tc.valid_node_id(tail_id) && tc.a.nodes[int(tail_id)].kind == .nil_literal)
}

fn (tc &TypeChecker) direct_sum_assignment_variant_matches(actual &Type, expected SumType) bool {
	clean_actual := unalias_type(actual)
	if tc.generic_type_name_matches(actual.source_type_id(), expected.source_type_id())
		|| tc.generic_type_name_matches(clean_actual.source_type_id(), expected.source_type_id()) {
		return true
	}
	base := tc.sum_base_name(expected.source_type_id())
	variants := tc.sum_types.type_ids(base) or { return false }
	for variant_id in variants {
		concrete_source_id := tc.concrete_sum_variant_name(expected.source_type_id(), variant_id)

		if tc.generic_type_name_matches(actual.source_type_id(), concrete_source_id)
			|| tc.generic_type_name_matches(clean_actual.source_type_id(), concrete_source_id) {
			return true
		}
		if tc.nested_sum_variant_assignment_matches(actual, tc.parse_type(concrete_source_id), false) {
			return true
		}
	}
	// Preserve a pointer alias's nominal identity long enough to match a sum
	// variant declared with that alias. A direct `&T` can still use the existing
	// pointer-to-value fallback after nominal variants have been considered.
	if clean_actual is Pointer && actual.source_type_id() !in [
		flat.source_type_voidptr,
		flat.source_type_charptr,
		flat.source_type_byteptr,
	] {
		return tc.direct_sum_assignment_variant_matches(clean_actual.base_type, expected)
	}
	return false
}

fn (tc &TypeChecker) nested_sum_variant_assignment_matches(actual &Type, expected &Type, in_aggregate bool) bool {
	clean_actual := unalias_type(actual)
	clean_expected := unalias_type(expected)
	if clean_expected is SumType {
		return (in_aggregate || clean_actual is SumType)
			&& tc.direct_sum_assignment_variant_matches(actual, clean_expected)
	}
	if clean_actual is Array && clean_expected is Array {
		return tc.nested_sum_variant_assignment_matches(clean_actual.elem_type, clean_expected.elem_type,
			true)
	}
	if clean_actual is ArrayFixed && clean_expected is ArrayFixed {
		return clean_actual.len == clean_expected.len
			&& tc.nested_sum_variant_assignment_matches(clean_actual.elem_type, clean_expected.elem_type,
				true)
	}
	if clean_actual is Map && clean_expected is Map {
		return tc.type_compatible(clean_actual.key_type, clean_expected.key_type)
			&& tc.nested_sum_variant_assignment_matches(clean_actual.value_type, clean_expected.value_type,
				true)
	}
	return tc.type_compatible(actual, expected)
}

fn type_is_unsigned_integer(typ &Type) bool {
	clean := unalias_type(typ)
	if clean is Primitive {
		return clean.props.has(.integer) && clean.props.has(.unsigned)
	}
	return clean is USize
}

fn (tc &TypeChecker) expr_is_negative_integer_literal(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .int_literal {
		return node.value.starts_with('-')
	}
	return node.kind == .prefix && node.op == .minus && node.children_count == 1
		&& tc.a.child_node(node, 0).kind == .int_literal
}

fn (tc &TypeChecker) fixed_array_address_to_byte_pointer_compatible(expr_id flat.NodeId, actual &Type, expected &Type) bool {
	actual_ptr := if actual is Pointer {
		actual
	} else {
		return false
	}
	expected_ptr := if expected is Pointer {
		expected
	} else {
		return false
	}
	actual_base := if actual_ptr.base_type is Alias {
		*actual_ptr.base_type.base_type
	} else {
		*actual_ptr.base_type
	}
	expected_base := if expected_ptr.base_type is Alias {
		*expected_ptr.base_type.base_type
	} else {
		*expected_ptr.base_type
	}
	if actual_base !is ArrayFixed || expected_base.source_type_id() != flat.source_type_u8 || !tc.valid_node_id(expr_id) {
		return false
	}
	actual_fixed := actual_base as ArrayFixed
	if unalias_type(actual_fixed.elem_type).source_type_id() != flat.source_type_u8 {
		return false
	}
	node := tc.a.nodes[int(expr_id)]
	return node.kind == .prefix && node.op == .amp && node.children_count > 0
}

fn (tc &TypeChecker) translated_fixed_array_pointer_compatible(expr_id flat.NodeId, actual &Type, expected &Type) bool {
	if !tc.node_is_in_translated_file(expr_id) {
		return false
	}
	clean_actual := unalias_type(actual)
	if clean_actual !is ArrayFixed {
		return false
	}
	clean_expected := unalias_type(expected)
	if clean_expected !is Pointer {
		return false
	}
	pointee := unalias_type(clean_expected.base_type)
	return pointee is Void || tc.translated_array_element_types_match(clean_actual.elem_type,
		pointee)
}

fn (tc &TypeChecker) translated_array_element_types_match(actual &Type, expected &Type) bool {
	element := unalias_type(actual)
	pointee := unalias_type(expected)
	if element is ArrayFixed && pointee is ArrayFixed {
		return tc.fixed_array_lengths_compatible(element, pointee)
			&& tc.translated_array_element_types_match(element.elem_type, pointee.elem_type)
	}
	if element is Pointer && pointee is Pointer {
		return tc.translated_array_element_types_match(element.base_type, pointee.base_type)
	}
	return semantic_types_equal(element, pointee)
		|| (element.source_type_id() in [flat.source_type_char, flat.source_type_i8,
			flat.source_type_u8] && pointee.source_type_id() in [
			flat.source_type_char,
			flat.source_type_i8,
			flat.source_type_u8,
		])
}

// assignment_preserves_smartcast reports whether assigning `rhs_id` to `lhs_id`
// with operator `op` leaves the active narrowing of `lhs_id` in force. A compound
// assignment (`x += 1`) stores a value of the variant it operated on (see
// compound_assignment_lvalue_type).
fn (tc &TypeChecker) assignment_preserves_smartcast(op flat.Op, lhs_id flat.NodeId, rhs_id flat.NodeId, rhs_type &Type) bool {
	if tc.smartcasts.len == 0 {
		return false
	}
	key := tc.expr_key(lhs_id)
	if key.len == 0 {
		return false
	}
	smartcast := tc.smartcasts[key] or { return false }
	if compound_assignment_infix_op(op) != none
		|| tc.assigned_value_keeps_narrowing(rhs_id, rhs_type, smartcast) {
		return true
	}
	return tc.assignment_rhs_mutates_same_smartcast_lhs(lhs_id, rhs_id, rhs_type, smartcast)
}

// assigned_value_keeps_narrowing reports whether storing `rhs_id` of type `rhs_type`
// in a value narrowed to `narrowed` leaves it narrowed: the value has the narrowed
// type (`x = 5` in `if mut x is int`), as in V 0.5.2. Any other value may select
// another variant, so the narrowing ends.
fn (tc &TypeChecker) assigned_value_keeps_narrowing(rhs_id flat.NodeId, rhs_type &Type, narrowed &Type) bool {
	// An untyped zero selects a numeric variant rather than a null pointer.
	if (narrowed is Pointer || (narrowed is Alias && narrowed.base_type is Pointer))
		&& tc.zero_literal_can_be_pointer(rhs_id, narrowed) {
		return false
	}
	return tc.expr_compatible(rhs_id, rhs_type, narrowed)
		|| tc.pointer_value_compatible(rhs_type, narrowed)
}

// narrowed_sum_assignment_expected_type is the type the value of `lhs_id = rhs_id`
// is checked as. A sum type value narrowed to a variant that is assigned a value of
// that variant stays narrowed (see assignment_preserves_smartcast), so the value is
// checked, and stored, as the variant: `x = 2` in `if mut x is f64` stores an `f64`.
// The type recorded for the value then tells the later phases that the narrowing
// survived the assignment (see assignment_keeps_narrowing).
fn (tc &TypeChecker) narrowed_sum_assignment_expected_type(op flat.Op, lhs_id flat.NodeId, rhs_id flat.NodeId, rhs_type &Type, expected Type) Type {
	if op != .assign || tc.smartcasts.len == 0
		|| unalias_and_unwrap_pointer_type(expected) !is SumType {
		return expected
	}
	key := tc.expr_key(lhs_id)
	if key.len == 0 {
		return expected
	}
	narrowed := tc.smartcasts[key] or { return expected }
	if tc.assigned_value_keeps_narrowing(rhs_id, rhs_type, narrowed) {
		return narrowed
	}
	return expected
}

// assignment_keeps_narrowing reports whether the checked assignment `lhs_id = rhs_id`
// (operator `op`) leaves `lhs_id`, narrowed to `narrowed`, narrowed, as checking
// decided without its dynamic smartcast state. A sum type value keeps the narrowing
// when it is assigned a value of the narrowed variant: that value is recorded with
// the variant's type (see narrowed_sum_assignment_expected_type). The lexical
// smartcast queries and the transform use this to end a narrowing exactly where
// checking ended it.
pub fn (tc &TypeChecker) assignment_keeps_narrowing(op flat.Op, lhs_id flat.NodeId, rhs_id flat.NodeId, narrowed Type) bool {
	if compound_assignment_infix_op(op) != none {
		return true
	}
	if op != .assign {
		return false
	}
	lhs_type := tc.expr_type(lhs_id) or { return false }
	if unalias_and_unwrap_pointer_type(lhs_type) !is SumType {
		return false
	}
	// A literal of a primitive type has no recorded type; its own type is static.
	rhs_type := tc.expr_type(rhs_id) or { tc.resolve_type(rhs_id) }
	return tc.assigned_value_keeps_narrowing(rhs_id, rhs_type, &narrowed)
}

fn (tc &TypeChecker) option_assignment_smartcast_type(lhs_id flat.NodeId, lhs_type Type, rhs_type Type, op flat.Op) ?Type {
	if op != .assign {
		return none
	}
	option_type := unalias_type(lhs_type)
	if option_type !is OptionType || unalias_type(rhs_type) is OptionType {
		return none
	}
	option := option_type as OptionType
	key := tc.expr_key(lhs_id)
	if key.len == 0 || !tc.expr_is_in_option_none_branch(lhs_id, key)
		|| !tc.type_compatible(rhs_type, option.base_type) {
		return none
	}
	return *option.base_type
}

fn (tc &TypeChecker) expr_is_in_option_none_branch(id flat.NodeId, key string) bool {
	mut current := id
	for _ in 0 .. 128 {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.kind in [.fn_decl, .fn_literal, .lambda_expr, .spawn_expr] {
			return false
		}
		if parent.kind == .if_expr && parent.children_count >= 2 {
			mut cond := tc.a.child_node(parent, 0)
			for cond.kind == .paren && cond.children_count > 0 {
				cond = tc.a.child_node(cond, 0)
			}
			if cond.kind == .infix && cond.children_count >= 2 {
				if binding := tc.option_none_cmp_binding(*cond) {
					in_then := current == tc.a.child(parent, 1) && cond.op == .eq
					in_else := parent.children_count > 2
						&& current == tc.a.child(parent, 2) && cond.op == .ne
					if binding.name == key && (in_then || in_else) {
						return true
					}
				}
			}
		}
		current = parent_id
	}
	return false
}

fn (tc &TypeChecker) assignment_rhs_mutates_same_smartcast_lhs(lhs_id flat.NodeId, rhs_id flat.NodeId, rhs_type &Type, smartcast &Type) bool {
	if tc.sum_variant_type_for_pattern(rhs_type.source_type_id(), smartcast.source_type_id()) == none {
		return false
	}
	if !tc.valid_node_id(rhs_id) {
		return false
	}
	rhs := tc.a.nodes[int(rhs_id)]
	if rhs.kind != .call {
		return false
	}
	lhs_key := tc.expr_key(lhs_id)
	if lhs_key.len == 0 {
		return false
	}
	for i := 1; i < rhs.children_count; i++ {
		arg_id := tc.call_arg_value(tc.a.child(&rhs, i))
		if tc.expr_is_mut_arg_for_key(arg_id, lhs_key) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) expr_is_mut_arg_for_key(id flat.NodeId, key string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return (node.is_mut && tc.expr_key_matches(id, key))
			|| tc.expr_is_mut_arg_for_key(tc.a.child(&node, 0), key)
	}
	return node.is_mut && tc.expr_key_matches(id, key)
}

// expr_mut_arg_key returns the resolved expression key of a `mut` argument
// (unwrapping paren/expr_stmt wrappers), or none if the argument is not `mut` or
// has no key. Unlike expr_is_mut_arg_for_key it does not require an exact match, so
// callers can apply the ancestor-aware write_key_invalidates_key relationship.
fn (tc &TypeChecker) expr_mut_arg_key(id flat.NodeId) ?string {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.nodes[int(id)]
	if node.is_mut {
		k := tc.expr_key(id)
		if k.len > 0 {
			return k
		}
	}
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return tc.expr_mut_arg_key(tc.a.child(&node, 0))
	}
	return none
}

fn assignment_marker_value_is_error(value string) bool {
	return value.starts_with('for init assignment mismatch:')
		|| value.starts_with('for post assignment mismatch:')
}

fn (mut tc TypeChecker) check_assignment_marker(id flat.NodeId, node flat.Node) bool {
	if assignment_marker_value_is_error(node.value) {
		tc.record_error(.assignment_mismatch, node.value, id)
		return true
	}
	return false
}

// index_assign_lhs_is_map supports index assign lhs is map handling for TypeChecker.
fn (tc &TypeChecker) index_assign_lhs_is_map(node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	lhs_id := tc.a.child(&node, 0)
	if int(lhs_id) < 0 {
		return false
	}
	lhs := tc.a.nodes[int(lhs_id)]
	if lhs.kind != .index || lhs.children_count < 2 {
		return false
	}
	base_type := unwrap_pointer(tc.resolve_type(tc.a.child(&lhs, 0)))
	return base_type is Map
}

// check_multi_return_assign validates check multi return assign state for types.
fn (mut tc TypeChecker) check_multi_return_assign(id flat.NodeId, node flat.Node) bool {
	if node.children_count < 3 {
		return false
	}
	rhs_id := tc.a.child(&node, 1)
	rhs := tc.a.nodes[int(rhs_id)]
	lhs_ids := tc.multi_assign_lhs_ids(node)
	if tc.multi_assign_rhs_count(node) != 1 {
		return false
	}
	for lhs_id in lhs_ids {
		tc.check_lvalue_mutability(lhs_id)
		tc.remember_expr_type(lhs_id, tc.resolve_lvalue_type(lhs_id))
	}
	if rhs.kind == .match_stmt {
		tc.check_node(rhs_id)
		if !tc.match_has_else_or_exhaustive_coverage(rhs) {
			if tc.should_diagnose(id) {
				tc.record_error(.assignment_mismatch, 'match expression must be exhaustive for multi-return assignment', id)
			}
			return true
		}
		if rhs_types := tc.match_multi_return_types(rhs_id, lhs_ids.len) {
			tc.register_synth_type(rhs_id, MultiReturn{
				types: rhs_types
			})
			for i, lhs_id in lhs_ids {
				lhs_type := tc.resolve_lvalue_type(lhs_id)
				if !tc.type_compatible(rhs_types[i], lhs_type) {
					tc.type_mismatch(.assignment_mismatch, 'cannot assign `${rhs_types[i].name()}` to `${lhs_type.name()}`', id)
				}
			}
			$if ownership ? {
				tc.ownership_after_multi_return_assign(lhs_ids, rhs_id, MultiReturn{
					types: rhs_types
				}, id)
			}
			return true
		}
		if tc.match_has_incompatible_multi_return_branches(rhs_id, lhs_ids.len) {
			if tc.should_diagnose(id) {
				tc.record_error(.assignment_mismatch, 'multi-return assignment mismatch: expression branches must all produce ${lhs_ids.len} compatible values', id)
			}
			return true
		}
		if rhs_types := tc.multi_expr_tail_types(rhs_id, lhs_ids.len) {
			tc.register_synth_type(rhs_id, MultiReturn{
				types: rhs_types
			})
			for i, lhs_id in lhs_ids {
				lhs_type := tc.resolve_lvalue_type(lhs_id)
				if !tc.type_compatible(rhs_types[i], lhs_type) {
					tc.type_mismatch(.assignment_mismatch, 'cannot assign `${rhs_types[i].name()}` to `${lhs_type.name()}`', id)
				}
			}
			$if ownership ? {
				tc.ownership_after_multi_return_assign(lhs_ids, rhs_id, MultiReturn{
					types: rhs_types
				}, id)
			}
			return true
		}
		if rhs_types := tc.multi_expr_tail_assign_types(id, rhs_id, lhs_ids) {
			tc.register_synth_type(rhs_id, MultiReturn{
				types: rhs_types
			})
			$if ownership ? {
				tc.ownership_after_multi_return_assign(lhs_ids, rhs_id, MultiReturn{
					types: rhs_types
				}, id)
			}
			return true
		}
		if tc.should_diagnose(id) {
			if tc.match_has_tuple_tail_values(rhs_id, lhs_ids.len) {
				tc.record_error(.assignment_mismatch, 'match expression branches cannot produce multiple assignment values', id)
			} else {
				tc.record_error(.assignment_mismatch, 'multi-return assignment mismatch: expression branches must all produce ${lhs_ids.len} compatible values', id)
			}
		}
		return true
	}
	if rhs.kind == .if_expr {
		tc.check_node(rhs_id)
		if rhs_types := tc.multi_expr_tail_assign_types(id, rhs_id, lhs_ids) {
			tc.register_synth_type(rhs_id, MultiReturn{
				types: rhs_types
			})
			$if ownership ? {
				tc.ownership_after_multi_return_assign(lhs_ids, rhs_id, MultiReturn{
					types: rhs_types
				}, id)
			}
			return true
		}
		rhs_type := tc.resolve_type(rhs_id)
		if rhs_type !is MultiReturn || tc.expr_has_tuple_tail_values(rhs_id, lhs_ids.len) {
			if tc.should_diagnose(id) {
				tc.record_error(.assignment_mismatch, 'multi-return assignment mismatch: expression branches must all produce ${lhs_ids.len} compatible values', id)
			}
			return true
		}
	}
	if rhs.kind == .lock_expr {
		tc.check_node(rhs_id)
		if rhs_types := tc.multi_expr_tail_assign_types(id, rhs_id, lhs_ids) {
			tc.register_synth_type(rhs_id, MultiReturn{
				types: rhs_types
			})
			$if ownership ? {
				tc.ownership_after_multi_return_assign(lhs_ids, rhs_id, MultiReturn{
					types: rhs_types
				}, id)
			}
			return true
		}
	}
	mut rhs_type := tc.resolve_type(rhs_id)
	mut rhs_checked := false
	mut rhs_multi := MultiReturn{}
	mut found_multi := false
	mut unhandled_multi := false
	for _ in 0 .. 2 {
		if multi := tc.multi_return_assignment_type(rhs_id, rhs_type) {
			rhs_multi = multi
			found_multi = true
			break
		}
		if _ := tc.unhandled_wrapped_multi_return_type(rhs_id, rhs_type) {
			unhandled_multi = true
			break
		}
		if rhs_checked {
			break
		}
		tc.check_node(rhs_id)
		rhs_checked = true
		rhs_type = tc.resolve_type(rhs_id)
	}
	rhs_type_name := rhs_type.name()
	if unhandled_multi {
		if !rhs_checked {
			tc.check_node(rhs_id)
		}
		if tc.should_diagnose(id) {
			tc.record_error(.assignment_mismatch, 'multi-return assignment from `${rhs_type_name}` requires `or {}`, `!`, or `?` handling', id)
		}
		return true
	}
	if found_multi {
		if !rhs_checked {
			tc.check_node(rhs_id)
		}
		if lhs_ids.len != rhs_multi.types.len {
			if tc.should_diagnose(id) {
				tc.record_error(.assignment_mismatch, 'multi-return assignment mismatch: ${lhs_ids.len} variables but `${rhs_type_name}` has ${rhs_multi.types.len} values', id)
			}
			return true
		}
		for i, lhs_id in lhs_ids {
			lhs_type := tc.resolve_lvalue_type(lhs_id)
			expected_type := tc.assignment_expected_type(lhs_id, lhs_type)
			if !tc.type_compatible(rhs_multi.types[i], expected_type) {
				lhs_name := tc.source_text_for_node(lhs_id)
				expected_name := expected_type.name().replace_once('fn(', 'fn (')
				actual_name := rhs_multi.types[i].name().replace_once('fn(', 'fn (')
				tc.record_error_at(.assignment_mismatch, 'cannot assign to `${lhs_name}`: expected `${expected_name}`, not `${actual_name}`', rhs_id, rhs.pos)
			}
		}
		$if ownership ? {
			tc.ownership_after_multi_return_assign(lhs_ids, rhs_id, rhs_multi, id)
		}
		return true
	}
	if lhs_ids.len > 1 {
		if !rhs_checked {
			tc.check_node(rhs_id)
		}
		if tc.should_diagnose(id) {
			tc.record_error(.assignment_mismatch, 'multi-return assignment mismatch: ${lhs_ids.len} variables but `${rhs_type_name}` has 1 values', id)
		}
		return true
	}
	return false
}

// check_postfix validates check postfix state for types.
fn (mut tc TypeChecker) check_postfix(id flat.NodeId, node flat.Node) {
	if node.children_count == 0 {
		return
	}
	child_id := tc.a.child(&node, 0)
	child := tc.a.nodes[int(child_id)]
	tc.check_node(child_id)
	if node.op in [.inc, .dec] && child.kind == .ident && child.value.len > 0
		&& child.value != '_' {
		// A postfix update rebinds its operand: `stores[idx]` names a
		// different mutex after `idx++`.
		tc.invalidate_guarded_locks_for_rebinding(child.value)
	}
	if node.op in [.inc, .dec] {
		postfix_is_translated := tc.node_is_from_translated_file(node)
		op := if node.op == .inc { '++' } else { '--' }
		action := if node.op == .inc { 'increment' } else { 'decrement' }
		rewrite_op := if node.op == .inc { '+' } else { '-' }
		if child.kind == .index && child.children_count >= 2 {
			base_type := tc.resolve_type(tc.a.child(&child, 0))
			if _ := tc.index_overload_call_info(base_type, false) {
				tc.record_error(.assignment_mismatch, 'postfix mutation is not supported for overloaded index expressions', id)
				return
			}
			if _ := tc.index_overload_call_info(base_type, true) {
				tc.record_error(.assignment_mismatch, 'postfix mutation is not supported for overloaded index expressions', id)
				return
			}
		}
		is_map_index := child.kind == .index && child.children_count > 0
			&& unalias_type(unwrap_pointer(tc.resolve_type(tc.a.child(&child, 0)))) is Map
		// A map value has no address to take, but it is still assignable:
		// `m[k].field++` updates the entry, as `m[k].field += 1` does.
		is_map_path := tc.address_path_contains_map_index(child_id)
		if !tc.expr_can_take_address(child_id) && !is_map_index && !is_map_path {
			source := tc.source_text_for_node(child_id)
			tc.record_error_with_details_at(.assignment_mismatch, 'cannot ${action} `${source}` because it is non lvalue expression', child_id, tc.a.node(child_id).pos, [
				'try rewrite this as `${source} ${rewrite_op} 1`',
			])
			return
		}
		child_type := unalias_type(tc.resolve_type(child_id))
		if is_unresolved_name_type(child_type) {
			return
		}
		child_type_ref := child_type
		if child_type is Pointer {
			if tc.pointer_diagnostic_binding_type_id(child_id, child_type_ref) in [
				flat.source_type_voidptr,
				flat.source_type_nil,
			] {
				tc.record_error_at(.assignment_mismatch, 'invalid operation: ${op} (non-numeric type `voidptr`)', id, tc.prefix_operator_pos(id, op))
				return
			}
			is_implicitly_dereferenced_mut_param := child.kind == .ident
				&& child.value in tc.fn_context.mut_param_base_types
			if tc.unsafe_depth == 0 && !postfix_is_translated
				&& !is_implicitly_dereferenced_mut_param {
				tc.record_warning_at(.assignment_mismatch, 'pointer arithmetic is only allowed in `unsafe` blocks', id, tc.prefix_operator_pos(id, op))
			}
			tc.check_lvalue_mutability_with_translated_rules(child_id, postfix_is_translated)
			return
		}
		if !infix_power_type_is_numeric(child_type)
			&& !(tc.node_is_in_translated_file(child_id) && translated_numeric_type(child_type)) {
			type_name := if child_type is Nil { 'voidptr' } else { child_type.name() }
			tc.record_error_at(.assignment_mismatch, 'invalid operation: ${op} (non-numeric type `${type_name}`)', id, tc.prefix_operator_pos(id, op))
			return
		}
		tc.check_lvalue_mutability_with_translated_rules(child_id, postfix_is_translated)
	}
	if node.op == .not && child.kind == .array_literal {
		fixed_type := if child.typ != 0 {
			parsed := tc.parse_type(child.typ)
			if parsed is ArrayFixed {
				Type(parsed)
			} else if child.children_count > 0 {
				Type(ArrayFixed{
					elem_type: tc.intern_type_reference(tc.resolve_type(tc.a.child(&child, 0)))
					len:       child.children_count
				})
			} else {
				Type(ArrayFixed{
					elem_type: tc.intern_type_reference(Type(int_))
					len:       child.children_count
				})
			}
		} else if child.children_count > 0 {
			Type(ArrayFixed{
				elem_type: tc.intern_type_reference(tc.resolve_type(tc.a.child(&child, 0)))
				len:       child.children_count
			})
		} else {
			Type(ArrayFixed{
				elem_type: tc.intern_type_reference(Type(int_))
				len:       child.children_count
			})
		}
		tc.register_synth_type(id, fixed_type)
	}
	if node.op == .not && node.value == 'ragged_inferred_fixed_array' && tc.should_diagnose(id) {
		tc.record_error(.assignment_mismatch, 'inferred fixed-array literal rows must have the same size', id)
	}
	if child.kind == .index && child.children_count >= 2 {
		base_type_raw := tc.resolve_type(tc.a.child(&child, 0))
		base_type := unwrap_pointer(base_type_raw)
		if base_type is Map && node.op in [.inc, .dec] && tc.reject_unlowered_map_mutation
			&& tc.should_diagnose(id) {
			tc.record_error(.assignment_mismatch, 'internal compiler error: unlowered map index postfix mutation reached post-transform checker', id)
		}
		if node.op in [.inc, .dec] && tc.should_diagnose(id) {
			if _ := tc.index_overload_call_info(base_type_raw, false) {
				tc.record_error(.assignment_mismatch, 'postfix mutation is not supported for overloaded index expressions', id)
			} else if _ := tc.index_overload_call_info(base_type_raw, true) {
				tc.record_error(.assignment_mismatch, 'postfix mutation is not supported for overloaded index expressions', id)
			}
		}
	}
}

fn (mut tc TypeChecker) check_lvalue_mutability_with_translated_rules(id flat.NodeId, translated bool) {
	if translated {
		// Translated code permits ordinary writes; shared storage still requires a lock.
		tc.unsafe_depth++
	}
	tc.check_lvalue_mutability(id)
	if translated {
		tc.unsafe_depth--
	}
}

fn (mut tc TypeChecker) check_locked_shared_base_lvalue_mutation(id flat.NodeId) bool {
	if tc.fn_context.locked_shared_base_names.len == 0 {
		return false
	}
	if !tc.valid_node_id(id) {
		return false
	}
	key := tc.expr_key(id)
	if lock_name := tc.fn_context.locked_shared_base_names[key] {
		tc.record_error_at(.assignment_mismatch, 'cannot reassign `${key}` while it is used to locate locked shared value `${lock_name}`', id, tc.a.node(id).pos)
		return true
	}
	node := tc.a.node(tc.unwrap_paren_expr_id(id))
	if node.kind == .prefix && node.op == .mul {
		if target_keys := tc.indirect_pointer_lvalue_storage_keys(id) {
			for target_key in target_keys {
				if lock_name := tc.fn_context.locked_shared_base_names[locked_shared_storage_key(target_key)] {
					source := tc.source_text_for_node(id)
					tc.record_error_at(.assignment_mismatch, 'cannot reassign `${source}`: it may alias locked shared value `${lock_name}`', id, tc.a.node(id).pos)
					return true
				}
			}
		} else if tc.indirect_lvalue_stores_pointer(id)
			&& tc.fn_context.locked_shared_base_names.len > 0 {
			mut lock_names := []string{cap: tc.fn_context.locked_shared_base_names.len}
			for _, lock_name in tc.fn_context.locked_shared_base_names {
				lock_names << lock_name
			}
			lock_names.sort()
			source := tc.source_text_for_node(id)
			tc.record_error_at(.assignment_mismatch, 'cannot reassign `${source}`: it may alias locked shared value `${lock_names[0]}`', id, tc.a.node(id).pos)
			return true
		}
	}
	// Rebinding an unrelated local pointer does not mutate the storage used to
	// locate a locked shared value. Exact lock-base identifiers were handled by
	// `locked_shared_base_names` above; alias checks here are for writes through
	// selectors, indexes, and dereferences.
	if node.kind == .ident {
		return false
	}
	mut alias_keys := [tc.locked_shared_base_alias_key(id)]
	alias_keys << tc.locked_shared_base_owner_alias_keys(id)
	for alias_key in alias_keys {
		if alias_key.len == 0 {
			continue
		}
		for locked_key, lock_name in tc.fn_context.locked_shared_base_names {
			if locked_key != key && locked_shared_base_keys_may_alias(locked_key, alias_key) {
				source := tc.source_text_for_node(id)
				tc.record_error_at(.assignment_mismatch, 'cannot reassign `${source}`: it may alias locked shared value `${lock_name}`', id, tc.a.node(id).pos)
				return true
			}
		}
	}
	return false
}

fn (mut tc TypeChecker) check_locked_shared_mut_receiver_mutation(id flat.NodeId) bool {
	if tc.fn_context.locked_shared_base_names.len == 0 {
		return false
	}
	if tc.mut_receiver_keeps_locked_direct_field_stable(id) {
		return false
	}
	return tc.check_locked_shared_base_lvalue_mutation(id)
}

fn (tc &TypeChecker) mut_receiver_keeps_locked_direct_field_stable(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	key := tc.expr_key(id)
	lock_name := tc.fn_context.locked_shared_base_names[key] or { return false }
	prefix := '${key}.'
	if key.len == 0 || !lock_name.starts_with(prefix) {
		return false
	}
	field_name := lock_name[prefix.len..]
	if field_name.len == 0 || field_name.contains('.') || field_name.contains('[') {
		return false
	}
	receiver_type := unalias_and_unwrap_pointer_type(tc.cached_expr_type(id) or {
		tc.resolve_type(id)
	})
	if receiver_type !is Struct {
		return false
	}
	receiver_struct := receiver_type as Struct
	if !tc.struct_field_is_shared(receiver_struct.source_type_id(), field_name) {
		return false
	}
	for field in tc.structs[receiver_struct.source_type_id()] or { []StructField{} } {
		if field.name == field_name {
			// A mut receiver can change fields, but it cannot rebind the receiver
			// expression itself. An inline direct shared field therefore keeps the
			// same lock address; nested and promoted paths still use the conservative
			// base-mutation check.
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) indirect_lvalue_stores_pointer(id flat.NodeId) bool {
	lhs := tc.a.node(tc.unwrap_paren_expr_id(id))
	if lhs.kind != .prefix || lhs.op != .mul || lhs.children_count == 0 {
		return false
	}
	inner_type := unalias_type(tc.resolve_type(tc.a.child(lhs, 0)))
	return inner_type is Pointer && unalias_type(inner_type.base_type) is Pointer
}

fn (tc &TypeChecker) lvalue_has_write_locked_shared_path(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .ident && tc.current_binding_is_shared(node.value)
		&& tc.current_shared_lock_mode(node.value) == `w` {
		return true
	}
	if node.kind == .selector && tc.selector_is_shared_arg(node)
		&& tc.current_shared_expr_lock_mode(id) == `w` {
		return true
	}
	if node.kind in [.selector, .index, .paren] && node.children_count > 0 {
		return tc.lvalue_has_write_locked_shared_path(tc.a.child(node, 0))
	}
	return false
}

fn (mut tc TypeChecker) check_lvalue_mutability(id flat.NodeId) {
	if tc.check_locked_shared_base_lvalue_mutation(id) {
		return
	}
	if tc.shared_array_autolock_lvalue(id) {
		return
	}
	if tc.lvalue_has_write_locked_shared_path(id) {
		return
	}
	if element_id := tc.shared_array_element_index(id) {
		tc.record_error_at(.assignment_mismatch, 'you have to create a handle and `lock` it to modify `shared` array element', element_id, tc.a.node(element_id).pos)
		return
	}
	tc.check_lvalue_field_mutability(id)
	root_id := tc.lvalue_root_ident(id) or {
		tc.check_conditional_lvalue_mutability(id)
		return
	}
	root := tc.a.nodes[int(root_id)]
	if root.value.len == 0 || root.value == '_' {
		return
	}
	if tc.current_binding_is_shared(root.value) {
		lock_mode := tc.current_shared_lock_mode(root.value)
		if lock_mode == `w` {
			return
		}
		if lock_mode == `r` {
			tc.record_error_at(.assignment_mismatch, '${root.value} has an `rlock` but needs a `lock`', root_id, tc.node_value_diagnostic_pos(root_id))
		}
		tc.record_error_at(.assignment_mismatch, '`${root.value}` is `shared` and needs explicit lock for `v.ast.SelectorExpr`', root_id, tc.node_value_diagnostic_pos(root_id))
		return
	}
	if tc.ident_is_mutable_lvalue(root.value) {
		return
	}
	// A local shadows a function of the same name (C translated by c2v declares a
	// local `exp` next to `fn C.exp(f64) f64`).
	names_fn := !tc.ident_resolves_to_value(root.value) && tc.fn_value_type(root.value) != none
	if (tc.unsafe_depth > 0 || tc.current_fn_declared_unsafe()
		|| tc.translated_files[tc.cur_file] || tc.node_is_in_translated_file(id))
		&& tc.const_key_for_name(root.value) == none && !names_fn {
		return
	}
	if _ := tc.malformed_const_keyword_pos(root_id) {
		return
	}
	if _ := tc.const_key_for_name(root.value) {
		tc.record_error_at(.assignment_mismatch, 'cannot modify constant `${root.value}`', root_id, tc.node_value_diagnostic_pos(root_id))
		return
	}
	if names_fn {
		tc.record_error_at(.assignment_mismatch, 'cannot assign to function `${root.value}`', root_id, tc.node_value_diagnostic_pos(root_id))
		return
	}
	owner := tc.cur_scope.lookup_owner_id(root.name_id()) or { return }
	if owner.belongs_to_scope(tc.file_scope) {
		return
	}
	if closure_owner := tc.fn_context.closure_copy_owners[root.value] {
		if owner.storage_key() == closure_owner.storage_key() {
			tc.record_error_at(.assignment_mismatch, 'the closure copy of `${root.value}` is immutable, declare it with `mut` to make it mutable', root_id, tc.node_value_diagnostic_pos(root_id))
			return
		}
	}
	tc.record_error_at(.assignment_mismatch, '`${root.value}` is immutable, declare it with `mut` to make it mutable', root_id, tc.node_value_diagnostic_pos(root_id))
}

fn (tc &TypeChecker) enum_initializer_calls_helper(fn_name string, module_name string) bool {
	if fn_name == '' || fn_name.contains('.') {
		return false
	}
	target_module := if module_name in ['', 'main'] { '' } else { module_name }
	mut indexes := tc.top_level_idx.clone()
	if indexes.len == 0 {
		indexes = []i32{len: tc.a.nodes.len, init: i32(index)}
	}
	mut cur_module := ''
	for idx in indexes {
		node := tc.a.nodes[idx]
		if node.kind == .file {
			cur_module = ''
			continue
		}
		if node.kind == .module_decl {
			cur_module = if node.value in ['', 'main'] { '' } else { node.value }
			continue
		}
		if node.kind != .enum_decl || cur_module != target_module {
			continue
		}
		for i in 0 .. node.children_count {
			field := tc.a.child_node(node, i)
			if field.kind != .enum_field || field.children_count == 0 {
				continue
			}
			mut stack := [tc.a.child(field, 0)]
			for stack.len > 0 {
				current_id := stack.pop()
				current := tc.a.node(current_id)
				if current.kind == .call && current.children_count > 0 {
					callee := tc.a.child_node(current, 0)
					if callee.kind == .ident && callee.value == fn_name {
						return true
					}
				}
				for child_idx in 0 .. current.children_count {
					stack << tc.a.child(current, child_idx)
				}
			}
		}
	}
	return false
}

fn (mut tc TypeChecker) check_conditional_lvalue_mutability(id flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind in [.index, .paren] && node.children_count > 0 {
		tc.check_conditional_lvalue_mutability(tc.a.child(node, 0))
		return
	}
	if node.kind == .if_expr || node.kind == .match_stmt {
		for i in 1 .. node.children_count {
			tail_id := tc.branch_tail_expr_id(tc.a.child(node, i))
			if tc.valid_node_id(tail_id) {
				tc.check_lvalue_mutability(tail_id)
			}
		}
	}
}

fn (mut tc TypeChecker) check_lvalue_field_mutability(id flat.NodeId) {
	node := tc.a.nodes[int(id)]
	if node.kind == .index && node.children_count > 0 {
		tc.check_lvalue_field_mutability(tc.a.child(&node, 0))
		return
	}
	if node.kind != .selector || node.children_count == 0 {
		return
	}
	base_id := tc.a.child(&node, 0)
	tc.check_lvalue_field_mutability(base_id)
	if tc.selector_is_shared_arg(node) {
		lock_name := tc.shared_lock_key(id)
		lock_mode := tc.current_shared_lock_mode(lock_name)
		if lock_mode == `w` {
			return
		}
		if lock_mode == `r` {
			tc.record_error_at(.assignment_mismatch, '${lock_name} has an `rlock` but needs a `lock`', id, tc.selector_field_diagnostic_pos(id, node.value))
			return
		}
		tc.record_error_at(.assignment_mismatch, '`${tc.source_text_for_node(id)}` is `shared` and needs explicit lock for `v.ast.SelectorExpr`', id, tc.selector_field_diagnostic_pos(id, node.value))
		return
	}
	if tc.unsafe_depth > 0 || tc.current_fn_declared_unsafe() || tc.node_is_in_translated_file(id) {
		return
	}
	raw_base_type := unalias_type(tc.resolve_type(base_id))
	base_type := unalias_and_unwrap_pointer_type(raw_base_type)
	if base_type is Interface {
		for field in tc.interface_field_list(base_type.source_type_id()) {
			if field.name == node.value && !field.is_mut {
				tc.record_error_at(.assignment_mismatch, 'field `${node.value}` of interface `${raw_base_type.name()}` is immutable', id, tc.node_value_diagnostic_pos(id))
				return
			}
		}
		return
	}
	if base_type !is Struct {
		return
	}
	struct_type := base_type as Struct
	if flat.source_type_query(struct_type.source_type_id()).has(.c_prefix) {
		// C struct fields follow C mutability rules; a `mut` C-struct parameter
		// can update them even though imported field metadata has no V `mut:`
		// section.
		return
	}
	for field in tc.struct_fields_for_init(struct_type.source_type_id()) {
		if field.name != node.value {
			continue
		}
		if !field.is_mut && !field.is_embed {
			tc.record_error_at(.assignment_mismatch, 'field `${node.value}` of struct `${raw_base_type.name()}` is immutable', id, tc.selector_field_diagnostic_pos(id, node.value))
		}
		return
	}
}

fn (tc &TypeChecker) selector_field_diagnostic_pos(id flat.NodeId, field string) token.Pos {
	node := tc.a.node(id)
	if node.children_count == 0 {
		return tc.node_value_diagnostic_pos(id)
	}
	base := tc.a.child_node(node, 0)
	file := tc.a.source_files[node.pos.id] or { return tc.node_value_diagnostic_pos(id) }
	source := tc.source_texts_by_file[file.name] or { return tc.node_value_diagnostic_pos(id) }
	start := int_max(0, int_min(base.pos.offset, source.len))
	end := int_max(start, int_min(node.pos.end, source.len))
	if relative := source[start..end].last_index('.${field}') {
		field_start := start + relative + 1
		return token.new_span(node.pos.id, field_start, field_start + field.len)
	}
	return tc.node_value_diagnostic_pos(id)
}

fn (tc &TypeChecker) lvalue_root_ident(id flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .ident {
		return id
	}
	if node.kind in [.index, .selector, .paren] && node.children_count > 0 {
		return tc.lvalue_root_ident(tc.a.child(&node, 0))
	}
	return none
}

// compound_assignment_lvalue_type is the type a compound assignment (`x += 1`)
// operates on. A sum type value narrowed by `is` or `match` reads and writes its
// variant there, as `x++` and `x = x + 1` do, so the operator is checked on the
// variant. A plain `=` keeps the declared type: it may store another variant.
fn (tc &TypeChecker) compound_assignment_lvalue_type(lhs_id flat.NodeId, op flat.Op, lhs_type Type) Type {
	if op == .assign || unalias_and_unwrap_pointer_type(lhs_type) !is SumType {
		return lhs_type
	}
	return tc.smartcast_type(lhs_id) or { lhs_type }
}

fn (tc &TypeChecker) assignment_expected_type(lhs_id flat.NodeId, lhs_type Type) Type {
	if int(lhs_id) < 0 {
		return lhs_type
	}
	lhs := tc.a.nodes[int(lhs_id)]
	if lhs.kind == .ident {
		if lhs.value == '_' {
			return Type(Unknown{})
		}
		if base := tc.mut_param_base_for_current_ident(lhs.value, lhs_type) {
			return base
		}
	}
	return lhs_type
}

fn (tc &TypeChecker) lvalue_matches_mut_param(lhs_type &Type, base_type &Type) bool {
	if lhs_type is Pointer {
		return tc.type_compatible(lhs_type.base_type, base_type)
			&& tc.type_compatible(base_type, lhs_type.base_type)
	}
	// Some expression-type entries have already stripped the ABI pointer used
	// for a `mut` parameter. Keep recognizing the binding as the same parameter
	// so option smartcasts operate on its semantic type.
	return tc.type_compatible(lhs_type, base_type) && tc.type_compatible(base_type, lhs_type)
}

fn (tc &TypeChecker) lvalue_ident_is_known(name string) bool {
	name_id := flat.source_type_existing_id(name) or { return false }
	if _ := tc.cur_scope.lookup_id(name_id) {
		return true
	}
	if _ := tc.file_scope.lookup_id(flat.source_type_id(name)) {
		return true
	}
	qname := tc.qualify_name(name)
	if qname != name {
		if _ := tc.file_scope.lookup_id(flat.source_type_id(qname)) {
			return true
		}
	}
	return tc.const_type_for_name(name) != none || tc.fn_value_type(name) != none
}

fn (tc &TypeChecker) mut_param_binding_matches_lvalue(name string) bool {
	if tc.cur_scope == unsafe { nil } {
		return false
	}
	// Most functions declare no `mut` parameter or local: nothing to look up.
	if tc.fn_context.mut_param_owners.len == 0 && tc.fn_context.mut_local_owners.len == 0 {
		return false
	}
	if param_owner := tc.fn_context.mut_param_owners[name] {
		if owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) {
			return voidptr(owner.scope) == voidptr(param_owner.scope)
				&& owner.index == param_owner.index && owner.generation == param_owner.generation
		}
	}
	if local_owner := tc.fn_context.mut_local_owners[name] {
		if owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) {
			return voidptr(owner.scope) == voidptr(local_owner.scope)
				&& owner.index == local_owner.index && owner.generation == local_owner.generation
		}
	}
	return false
}

fn (tc &TypeChecker) mut_value_param_binding_matches_lvalue(name string) bool {
	if tc.cur_scope == unsafe { nil } {
		return false
	}
	param_owner := tc.fn_context.mut_param_owners[name] or { return false }
	owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) or { return false }
	if voidptr(owner.scope) != voidptr(param_owner.scope) || owner.index != param_owner.index
		|| owner.generation != param_owner.generation {
		return false
	}
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if !tc.valid_node_id(fn_id) {
		return false
	}
	fn_node := tc.a.node(fn_id)
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(fn_node, i)
		if param.kind == .param && param.value == name {
			return param.op != .dot
		}
	}
	return false
}

// resolve_lvalue_type resolves resolve lvalue type information for types.
fn (mut tc TypeChecker) resolve_lvalue_type(lhs_id flat.NodeId) Type {
	if int(lhs_id) < 0 {
		return builtin_void_type
	}
	lhs := tc.a.nodes[int(lhs_id)]
	if lhs.kind == .ident {
		if typ := tc.cur_scope.lookup_id(lhs.name_id()) {
			return typ
		}
		if typ := tc.file_scope.lookup_id(lhs.name_id()) {
			return typ
		}
		qname := tc.qualify_name(lhs.value)
		if qname != lhs.value {
			if typ := tc.file_scope.lookup_id(flat.source_type_id(qname)) {
				return typ
			}
		}
		if typ := tc.const_type_for_name(lhs.value) {
			return typ
		}
		if typ := tc.fn_value_type(lhs.value) {
			return typ
		}
		if tc.should_diagnose(lhs_id) && lhs.value != '_' {
			if _ := tc.malformed_const_keyword_pos(lhs_id) {
				// The malformed statement gets one source-level diagnostic.
			} else {
				tc.record_error(.unknown_ident, 'unknown identifier `${lhs.value}`', lhs_id)
			}
		}
		return unknown_type_quoting('unknown identifier', lhs.value)
	}
	if lhs.kind == .selector {
		tc.check_selector(lhs_id, lhs)
		if typ := tc.selector_type(lhs_id, lhs) {
			return typ
		}
		return tc.resolve_type(lhs_id)
	}
	if lhs.kind == .index {
		return tc.resolve_index_lvalue_type(lhs_id, .assign)
	}
	if lhs.kind == .prefix && lhs.op == .mul && lhs.children_count > 0 {
		inner_id := tc.a.child(&lhs, 0)
		inner_node := tc.a.nodes[int(inner_id)]
		inner := unalias_type(if inner_node.kind == .prefix && inner_node.op == .mul {
			tc.resolve_lvalue_type(inner_id)
		} else {
			tc.resolve_type(inner_id)
		})
		if inner is Pointer {
			return *inner.base_type
		}
		return *inner
	}
	return tc.resolve_type(lhs_id)
}

fn (mut tc TypeChecker) resolve_index_lvalue_type(lhs_id flat.NodeId, op flat.Op) Type {
	if int(lhs_id) < 0 {
		return builtin_void_type
	}
	lhs := tc.a.nodes[int(lhs_id)]
	if lhs.kind != .index || lhs.children_count < 2 {
		tc.check_index(lhs_id, lhs)
		return tc.resolve_type(lhs_id)
	}
	base_id := tc.a.child(&lhs, 0)
	base_type := tc.resolve_type(base_id)
	tc.remember_expr_type(base_id, base_type)
	if setter := tc.index_operator_call_info(base_type, '[]=') {
		tc.remember_resolved_call(lhs_id, setter.name)
		if setter.params.len < 3 {
			tc.register_synth_type(lhs_id, unknown_type('invalid overloaded index setter'))
			return unknown_type('invalid overloaded index setter')
		}
		if !tc.check_index_overload_args_ok(lhs_id, lhs, setter) {
			invalid_type := unknown_type('invalid overloaded index setter')
			tc.register_synth_type(lhs_id, invalid_type)
			return invalid_type
		}
		if op != .assign {
			if getter := tc.index_operator_call_info(base_type, '[]') {
				if !tc.check_index_overload_args_ok(lhs_id, lhs, getter) {
					invalid_type := unknown_type('invalid overloaded index getter')
					tc.register_synth_type(lhs_id, invalid_type)
					return invalid_type
				}
				if !tc.index_overload_key_types_match(setter.params[1], getter.params[1]) {
					if tc.should_diagnose(lhs_id) {
						tc.record_error(.assignment_mismatch, 'compound index assignment requires matching `[]` and `[]=` index parameter types (`[]` uses `${getter.params[1].name()}`, `[]=` uses `${setter.params[1].name()}`)', lhs_id)
					}
					invalid_type := unknown_type('mismatched overloaded index key types')
					tc.register_synth_type(lhs_id, invalid_type)
					return invalid_type
				}
				value_type := setter.params[2]
				if !tc.type_compatible(getter.return_type, value_type) {
					if tc.should_diagnose(lhs_id) {
						tc.record_error(.assignment_mismatch, 'compound index assignment getter returns `${getter.return_type.name()}`, which cannot be used as setter value `${value_type.name()}`', lhs_id)
					}
					invalid_type := unknown_type('mismatched overloaded index value types')
					tc.register_synth_type(lhs_id, invalid_type)
					return invalid_type
				}
			} else {
				if tc.should_diagnose(lhs_id) {
					tc.record_error(.assignment_mismatch, 'compound index assignment requires a `[]` overload on `${base_type.name()}`', lhs_id)
				}
				invalid_type := unknown_type('missing overloaded index getter')
				tc.register_synth_type(lhs_id, invalid_type)
				return invalid_type
			}
		}
		value_type := setter.params[2]
		tc.register_synth_type(lhs_id, value_type)
		return value_type
	}
	if getter := tc.index_operator_call_info(base_type, '[]') {
		if tc.should_diagnose(lhs_id) {
			tc.record_error_at(.assignment_mismatch, 'index assignment requires a `[]=` overload on type `${base_type.name()}`', lhs_id, tc.index_brackets_pos(lhs))
		}
		if getter.params.len >= 2 {
			tc.check_index_overload_arg(lhs_id, lhs, getter, '[]')
		}
		invalid_type := unknown_type('missing overloaded index setter')
		tc.register_synth_type(lhs_id, invalid_type)
		return invalid_type
	}
	tc.check_index(lhs_id, lhs)
	return tc.resolve_type(lhs_id)
}

fn (tc &TypeChecker) index_overload_key_types_match(left &Type, right &Type) bool {
	return tc.type_compatible(left, right) && tc.type_compatible(right, left)
}

fn (tc &TypeChecker) option_marker_payload_pos(node flat.Node) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	if node.pos.offset >= 0 && node.pos.offset < source.len && source[node.pos.offset] == `?` {
		return token.new_span(node.pos.id, node.pos.offset + 1, node.pos.end)
	}
	value := node.value_text()
	if value.starts_with('?') {
		target := value[1..].all_after_last('.')
		search_end := int_min(source.len, int_max(node.pos.end, node.pos.offset + 1))
		search_start := int_max(0, search_end - value.len - 8)
		if relative := source[search_start..search_end].last_index('${target}(') {
			return token.new_span(node.pos.id, search_start + relative, search_end)
		}
	}
	return node.pos
}

fn (tc &TypeChecker) current_fn_can_return_borrowed_mut_receiver(name string) bool {
	$if ownership ? {
		// The receiver borrows caller-owned storage; ownership return-alias analysis
		// keeps that relationship when the method returns its implicit reference.
		if !tc.current_fn_param_is_mut_receiver(name) {
			return false
		}
		owner := tc.fn_context.mut_param_owners[name] or { return false }
		return tc.cur_scope.nearest_binding_owned_by_id(flat.source_type_id(name), owner)
	} $else {
		return false
	}
}

fn (mut tc TypeChecker) returned_receiver_local_storage_name(name string) ?string {
	$if ownership ? {
		mut source_name := name
		mut visited := map[string]bool{}
		for {
			if source_name in visited {
				// An unresolved alias cycle cannot establish that its storage may escape.
				return source_name
			}
			visited[source_name] = true
			if source := tc.ownership_borrowed_alias_source(source_name, false) {
				if source != source_name {
					source_name = source
					continue
				}
			}
			break
		}
		root := source_name.all_before('.').all_before('[')
		owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(root)) or { return none }
		if !isnil(tc.ownership) && tc.ownership.sum_promoted_local_bindings[owner.storage_key()] {
			return none
		}
		if tc.binding_owner_is_global(owner) {
			return none
		}
		if param_owner := tc.fn_context.mut_param_owners[root] {
			if tc.cur_scope.nearest_binding_owned_by_id(flat.source_type_id(root), param_owner) {
				return none
			}
		}
		typ := unalias_type(owner.scope.types[owner.index])
		if typ is Struct || typ is Array || typ is ArrayFixed || typ is Map || typ is String {
			return root
		}
	}
	return none
}

// A pointer returned through a receiver call or addressed array/string range still borrows
// its source storage. Local value storage cannot escape its ownership scope.
fn (mut tc TypeChecker) returned_receiver_local_storage(id flat.NodeId, visited []flat.NodeId, through_call bool, local_sources map[string]flat.NodeId) ?string {
	return tc.returned_receiver_local_storage_with_entry_guard(id, visited, through_call, local_sources, false)
}

fn (mut tc TypeChecker) returned_receiver_local_storage_with_entry_guard(id flat.NodeId, visited []flat.NodeId, through_call bool, local_sources map[string]flat.NodeId, guarded_at_entry bool) ?string {
	$if ownership ? {
		if !guarded_at_entry { tc.storage_query_probe_note_unguarded_reference() }
		if !tc.storage_query_probe_can_observe() { return none }
		if !tc.valid_node_id(id) {
			return none
		}
		if id in visited {
			tc.record_error_at(.return_mismatch, 'cannot prove that returned reference outlives local storage: cyclic return alias', id, tc.a.node(id).pos)
			return none
		}
		mut ancestors := visited.clone()
		ancestors << id
		node := tc.a.node(id)
		if node.kind in [.paren, .cast_expr, .as_expr, .expr_stmt] && node.children_count > 0 {
			return tc.returned_receiver_local_storage(tc.a.child(node, 0), ancestors,
				through_call, local_sources)
		}
		if node.kind == .postfix && node.op == .not && node.children_count == 1
			&& tc.a.child_node(node, 0).kind == .array_literal {
			return tc.returned_receiver_local_storage_in_value(tc.a.child(node, 0), ancestors, local_sources)
		}
		if node.kind in [.block, .match_branch] {
			mut branch_sources := local_sources.clone()
			body_start := if node.kind == .match_branch && node.value != 'else' {
				node.value.int()
			} else {
				0
			}
			if int(node.children_count) <= body_start {
				return none
			}
			for i in body_start .. int(node.children_count) - 1 {
				statement := tc.a.child_node(node, i)
				if statement.kind in [.decl_assign, .assign] && statement.children_count == 2 {
					lhs := tc.a.child_node(statement, 0)
					if lhs.kind == .ident && (statement.kind == .decl_assign
						|| lhs.value in branch_sources) {
						branch_sources[lhs.value] = tc.a.child(statement, 1)
					}
				}
			}
			return tc.returned_receiver_local_storage(tc.a.child(node, node.children_count - 1), ancestors,
				through_call, branch_sources)
		}
		if node.kind in [.if_expr, .match_stmt] {
			for i in 1 .. node.children_count {
				if local := tc.returned_receiver_local_storage(tc.a.child(node, i), ancestors,
					through_call, local_sources) {
					return local
				}
			}
			return none
		}
		if node.kind == .prefix && node.op == .amp && node.children_count == 1 {
			mut child_id := tc.a.child(node, 0)
			mut child := tc.a.node(child_id)
			for child.kind == .paren && child.children_count == 1 {
				child_id = tc.a.child(child, 0)
				child = tc.a.node(child_id)
			}
			if child.kind in [.struct_init, .assoc, .array_literal, .array_init, .map_init] {
				if local := tc.returned_receiver_local_storage_in_value(child_id, ancestors, local_sources) {
					return local
				}
			}
			if child.kind == .index {
				is_range := child.value == 'range' || (child.children_count > 1
					&& tc.a.child_node(child, 1).kind == .range)
				child_type := unwrap_all_pointers(tc.resolve_type(child_id))
				if is_range && (child_type is Array || (child_type is String && child.op != .gated_index)) {
					return tc.returned_receiver_local_storage(child_id, ancestors, true, local_sources)
				}
			}
		}
		if node.kind == .or_expr {
			for i in 0 .. node.children_count {
				if local := tc.returned_receiver_local_storage(tc.a.child(node, i), ancestors, through_call, local_sources) {
					return local
				}
			}
			return none
		}
		if node.kind in [.call, .selector, .index] {
			mut sources := tc.ownership_call_result_sources(id)
			if projection := tc.ownership_call_projection(id) {
				if projection.suffix.len > 0 {
					sources = tc.ownership_call_result_projection_sources(projection.call_id, projection.suffix)
				}
			}
			for source in sources {
				if tc.returned_receiver_call_source_materializes_storage(id, source.arg_id) {
					if local := tc.returned_receiver_local_storage_in_value(source.arg_id, ancestors, local_sources) {
						return local
					}
					continue
				}
				projected_type := tc.returned_receiver_projection_type(tc.resolve_type(id), source.target_suffix) or {
					if tc.returned_receiver_call_source_borrows_storage(id, source.arg_id) {
						if local := tc.returned_receiver_local_storage_source(source.arg_id, source.source_suffix, ancestors, local_sources) {
							return local
						}
					} else if local := tc.returned_receiver_local_storage_in_value(source.arg_id, ancestors, local_sources) {
						return local
					}
					continue
				}
				if projected_type is Pointer {
					if local := tc.returned_receiver_local_storage_source(source.arg_id, source.source_suffix, ancestors, local_sources) {
						return local
					}
				}
			}
			if node.kind == .call {
				if owner_id := tc.returned_reference_drop_owner_arg(id, node) {
					return tc.returned_receiver_local_storage(owner_id, ancestors, true, local_sources)
				}
				return none
			}
		}
		if node.kind == .ident {
			if !through_call || unalias_type(tc.resolve_type(id)) is Pointer {
				for source in tc.visible_fn_local_binding_rhs_before(VisibleMutationFnDecl{ idx: tc.fn_context.node_id, mod: tc.cur_module }, node.value, id) {
					if local := tc.returned_receiver_local_storage(source, ancestors, through_call, local_sources) {
						return local
					}
				}
			}
			if source := local_sources[node.value] {
				typ := unalias_type(tc.resolve_type(source))
				if through_call && (typ is Struct || typ is Array || typ is ArrayFixed
					|| typ is Map || typ is String) {
					return node.value
				}
				return tc.returned_receiver_local_storage(source, ancestors, through_call,
					local_sources)
			}
			if !through_call && tc.ownership_borrowed_alias_source(node.value, false) == none {
				return none
			}
			return tc.returned_receiver_local_storage_name(node.value)
		}
		if through_call && node.kind in [.selector, .index] && node.children_count > 0 {
			if unalias_type(tc.resolve_type(id)) is Pointer {
				return none
			}
			return tc.returned_receiver_local_storage(tc.a.child(node, 0), ancestors,
				through_call, local_sources)
		}
		if through_call && node.kind == .prefix && node.op in [.amp, .mul]
			&& node.children_count > 0 {
			return tc.returned_receiver_local_storage(tc.a.child(node, 0), ancestors,
				through_call, local_sources)
		}
	}
	return none
}

// A return alias may reference a field of an aggregate argument rather than its header.
fn (mut tc TypeChecker) returned_receiver_local_storage_source(id flat.NodeId, suffix string, visited []flat.NodeId, local_sources map[string]flat.NodeId) ?string {
	$if ownership ? {
		if !tc.storage_query_probe_can_observe() { return none }
		if suffix.len == 0 {
			return tc.returned_receiver_local_storage(id, visited, true, local_sources)
		}
		if !tc.valid_node_id(id) {
			return none
		}
		if id in visited {
			tc.storage_query_probe_note_pruned_ancestors([int(id)])
			return none
		}
		if projected := tc.ownership_aggregate_projection_expr(id, suffix) {
			return tc.returned_receiver_local_storage(projected, visited, true, local_sources)
		}
		mut ancestors := visited.clone()
		ancestors << id
		node := tc.a.node(id)
		if node.kind == .call {
			for source in tc.ownership_call_result_projection_sources(id, suffix) {
				if source.target_suffix.len == 0 {
					if local := tc.returned_receiver_local_storage_source(source.arg_id, source.source_suffix, ancestors, local_sources) {
						return local
					}
				}
			}
			return none
		}
		if node.kind == .ident {
			if source := local_sources[node.value] {
				return tc.returned_receiver_local_storage_source(source, suffix, ancestors, local_sources)
			}
			for source in tc.visible_fn_local_binding_rhs_before(VisibleMutationFnDecl{ idx: tc.fn_context.node_id, mod: tc.cur_module }, node.value, id) {
				if local := tc.returned_receiver_local_storage_source(source, suffix, ancestors, local_sources) {
					return local
				}
			}
		}
		source_name := tc.ownership_expr_ident_name(id)
		if source_name.len == 0 {
			return none
		}
		name := source_name + suffix
		if tc.ownership_borrowed_alias_source(name, false) != none {
			return tc.returned_receiver_local_storage_name(name)
		}
		projected_type := tc.returned_receiver_projection_type(tc.resolve_type(id), suffix) or {
			return tc.returned_receiver_local_storage_name(name)
		}
		if projected_type is Pointer {
			return none
		}
		return tc.returned_receiver_local_storage_name(name)
	}
	return none
}

// Fixed-array values passed as dynamic-array references acquire separate heap storage.
// References inside the copied elements still need to outlive the return.
fn (mut tc TypeChecker) returned_receiver_call_source_materializes_storage(id flat.NodeId, arg_id flat.NodeId) bool {
	$if ownership ? {
		if unalias_type(tc.resolve_type(arg_id)) !is ArrayFixed {
			return false
		}
		node := tc.a.node(id)
		info := tc.resolve_call_info(id, node) or { return false }
		for i, param in info.params {
			if source_id := tc.ownership_call_arg_for_return_param_info(node, info, i) {
				if source_id == arg_id {
					clean := unalias_type(param)
					return clean is Pointer && unalias_type(clean.base_type) is Array
				}
			}
		}
	}
	return false
}

// Owning parameters transfer payloads; borrowed parameters may retain the argument's storage.
fn (mut tc TypeChecker) returned_receiver_call_source_borrows_storage(id flat.NodeId, arg_id flat.NodeId) bool {
	$if ownership ? {
		node := tc.a.node(id)
		info := tc.resolve_call_info(id, node) or { return true }
		for i, param in info.params {
			if source_id := tc.ownership_call_arg_for_return_param_info(node, info, i) {
				if source_id == arg_id {
					return tc.ownership_call_param_is_mut(info.name, i)
						|| unalias_type(param) is Pointer
				}
			}
		}
	}
	return true
}

// A reference returned by a call borrows the receiver, or the only reference parameter of a
// function. When that argument's type has a `drop()`, it can release what the reference points
// to, even through pointer fields (`arc.Arc.get`), so the reference cannot outlive the argument.
// Lifetime annotations are erased before checking; this is the elision rule they would spell.
// A `drop()` of a field or element releases only what that value reaches: see
// ownership_drop_can_release.
fn (mut tc TypeChecker) returned_reference_drop_owner_arg(id flat.NodeId, node flat.Node) ?flat.NodeId {
	$if ownership ? {
		mut result_type := unalias_type(tc.resolve_type(id))
		for result_type is OptionType || result_type is ResultType {
			result_type = if result_type is OptionType {
				unalias_type(result_type.base_type)
			} else {
				unalias_type((result_type as ResultType).base_type)
			}
		}
		if result_type !is Pointer {
			return none
		}
		info := tc.resolve_call_info(id, node) or { return none }
		mut owner_idx := -1
		if info.has_receiver {
			if info.params.len == 0 || !tc.returned_reference_param_borrows(info, 0) {
				return none
			}
			owner_idx = 0
		} else {
			for i in 0 .. info.params.len {
				if tc.returned_reference_param_borrows(info, i) {
					if owner_idx >= 0 {
						return none
					}
					owner_idx = i
				}
			}
			if owner_idx < 0 {
				return none
			}
		}
		arg_id := tc.ownership_call_arg_for_return_param_info(node, info, owner_idx) or {
			return none
		}
		owner_type := unwrap_all_pointers(tc.resolve_type(arg_id))
		if !tc.ownership_drop_can_release(owner_type, (result_type as Pointer).base_type) {
			return none
		}
		return arg_id
	}
	return none
}

fn (mut tc TypeChecker) returned_reference_param_borrows(info CallInfo, idx int) bool {
	$if ownership ? {
		return unalias_type(info.params[idx]) is Pointer
			|| tc.ownership_call_param_is_mut(info.name, idx)
	}
	return false
}

// Returned wrappers and aggregates can contain the same borrowed pointers as a direct return.
fn (mut tc TypeChecker) returned_receiver_local_storage_in_projection(id flat.NodeId, suffix string, visited []flat.NodeId, local_sources map[string]flat.NodeId) ?string {
	$if ownership ? {
		if !tc.storage_query_probe_can_observe() { return none }
		if suffix.len == 0 {
			return tc.returned_receiver_local_storage_in_value(id, visited, local_sources)
		}
		if !tc.valid_node_id(id) {
			return none
		}
		if id in visited {
			tc.storage_query_probe_note_pruned_ancestors([int(id)])
			return none
		}
		if projected := tc.ownership_aggregate_projection_expr(id, suffix) {
			return tc.returned_receiver_local_storage_in_value(projected, visited, local_sources)
		}
		mut ancestors := visited.clone()
		ancestors << id
		node := tc.a.node(id)
		if node.kind == .ident {
			if source := local_sources[node.value] {
				return tc.returned_receiver_local_storage_in_projection(source, suffix, ancestors, local_sources)
			}
			for source in tc.visible_fn_local_binding_rhs_before(VisibleMutationFnDecl{ idx: tc.fn_context.node_id, mod: tc.cur_module }, node.value, id) {
				if local := tc.returned_receiver_local_storage_in_projection(source, suffix, ancestors, local_sources) {
					return local
				}
			}
		}
		if node.kind == .call {
			for source in tc.ownership_call_result_projection_sources(id, suffix) {
				if tc.returned_receiver_call_source_materializes_storage(id, source.arg_id) {
					if local := tc.returned_receiver_local_storage_in_value(source.arg_id, ancestors, local_sources) {
						return local
					}
					continue
				}
				projected_type := tc.returned_receiver_projection_type(tc.resolve_type(id), suffix + source.target_suffix) or {
					if tc.returned_receiver_call_source_borrows_storage(id, source.arg_id) {
						if local := tc.returned_receiver_local_storage_source(source.arg_id, source.source_suffix, ancestors, local_sources) {
							return local
						}
					} else if local := tc.returned_receiver_local_storage_in_value(source.arg_id, ancestors, local_sources) {
						return local
					}
					continue
				}
				if projected_type is Pointer {
					if local := tc.returned_receiver_local_storage_source(source.arg_id, source.source_suffix, ancestors, local_sources) {
						return local
					}
				} else if source.target_suffix.len == 0 {
					if local := tc.returned_receiver_local_storage_in_projection(source.arg_id, source.source_suffix, ancestors, local_sources) {
						return local
					}
				} else if local := tc.returned_receiver_local_storage_in_value(source.arg_id, ancestors, local_sources) {
					return local
				}
			}
		}
		if projected_type := tc.returned_receiver_projection_type(tc.resolve_type(id), suffix) {
			if projected_type is Pointer {
				return tc.returned_receiver_local_storage_source(id, suffix, visited, local_sources)
			}
		}
	}
	return none
}

// Scalar copies cannot retain their source storage. Keep wrappers conservative:
// a Result with a scalar success type can still contain a borrowed error.
fn returned_value_is_scalar_copy(typ Type) bool {
	value_type := unalias_type(typ)
	return value_type is Primitive || value_type is Char || value_type is Rune
		|| value_type is ISize || value_type is USize || value_type is Enum
}

// Returned wrappers and aggregates can contain the same borrowed pointers as a direct return.
fn (mut tc TypeChecker) returned_receiver_local_storage_in_value(id flat.NodeId, visited []flat.NodeId, local_sources map[string]flat.NodeId) ?string {
	$if ownership ? {
		if !tc.storage_query_probe_can_observe() { return none }
		if !tc.valid_node_id(id) {
			return none
		}
		if id in visited {
			tc.storage_query_probe_note_pruned_ancestors([int(id)])
			return none
		}
		mut typ := unalias_type(tc.resolve_type(id))
		if returned_value_is_scalar_copy(typ) {
			return none
		}
		for typ is OptionType || typ is ResultType {
			typ = if typ is OptionType {
				unalias_type(typ.base_type)
			} else {
				unalias_type((typ as ResultType).base_type)
			}
		}
		node := tc.a.node(id)
		// An expected reference type can annotate an implicitly boxed literal.
		// Its storage is new, but references within its elements still borrow.
		if typ is Pointer && node.kind !in [.struct_init, .assoc, .array_literal, .array_init,
			.map_init] {
			// The value observer already pruned this exact id if it was an ancestor.
			return tc.returned_receiver_local_storage_with_entry_guard(id, visited, false, local_sources, true)
		}
		mut ancestors := visited.clone()
		ancestors << id
		if node.kind in [.paren, .cast_expr, .as_expr, .expr_stmt, .field_init] && node.children_count > 0 {
			return tc.returned_receiver_local_storage_in_value(tc.a.child(node, 0), ancestors, local_sources)
		}
		if node.kind in [.selector, .index] && node.children_count > 0 {
			return tc.returned_receiver_local_storage_in_value(tc.a.child(node, 0), ancestors, local_sources)
		}
		if node.kind == .postfix && node.op == .not && typ is ArrayFixed
			&& node.children_count == 1 {
			return tc.returned_receiver_local_storage_in_value(tc.a.child(node, 0), ancestors, local_sources)
		}
		if node.kind in [.block, .match_branch] {
			mut branch_sources := local_sources.clone()
			body_start := if node.kind == .match_branch && node.value != 'else' {
				node.value.int()
			} else {
				0
			}
			if int(node.children_count) <= body_start {
				return none
			}
			for i in body_start .. int(node.children_count) - 1 {
				statement := tc.a.child_node(node, i)
				if statement.kind in [.decl_assign, .assign] && statement.children_count == 2 {
					lhs := tc.a.child_node(statement, 0)
					if lhs.kind == .ident && (statement.kind == .decl_assign || lhs.value in branch_sources) {
						branch_sources[lhs.value] = tc.a.child(statement, 1)
					}
				}
			}
			return tc.returned_receiver_local_storage_in_value(tc.a.child(node, node.children_count - 1), ancestors, branch_sources)
		}
		if node.kind == .assoc && typ is Struct && node.children_count > 0 {
			for field in tc.struct_fields_for_type(typ.source_type_id()) {
				if field_id := tc.ownership_aggregate_field_expr(id, field.name) {
					if local := tc.returned_receiver_local_storage_in_value(field_id, ancestors, local_sources) {
						return local
					}
				} else if local := tc.returned_receiver_local_storage_in_projection(tc.a.child(node, 0), '.' + field.name, ancestors, local_sources) {
					return local
				}
			}
			return none
		}
		if node.kind in [.if_expr, .match_stmt, .struct_init, .assoc, .array_literal, .array_init,
			.map_init, .or_expr] {
			start := if node.kind in [.if_expr, .match_stmt] { 1 } else { 0 }
			for i in start .. int(node.children_count) {
				if local := tc.returned_receiver_local_storage_in_value(tc.a.child(node, i), ancestors, local_sources) {
					return local
				}
			}
		}
		if node.kind == .call {
			for source in tc.ownership_call_result_sources(id) {
				if tc.returned_receiver_call_source_materializes_storage(id, source.arg_id) {
					if local := tc.returned_receiver_local_storage_in_value(source.arg_id, ancestors, local_sources) {
						return local
					}
					continue
				}
				projected_type := tc.returned_receiver_projection_type(typ, source.target_suffix) or {
					// A boxed interface or sum may hide the concrete payload field. Its recorded
					// return alias still needs to outlive the caller's local storage.
					if tc.returned_receiver_call_source_borrows_storage(id, source.arg_id) {
						if local := tc.returned_receiver_local_storage_source(source.arg_id, source.source_suffix, ancestors, local_sources) {
							return local
						}
					} else {
						// Owning value arguments transfer their payload rather than borrowing
						// the argument's stack slot. Inspect only references within that value.
						if local := tc.returned_receiver_local_storage_in_value(source.arg_id, ancestors, local_sources) {
							return local
						}
					}
					continue
				}
				if projected_type is Pointer {
					if local := tc.returned_receiver_local_storage_source(source.arg_id, source.source_suffix, ancestors, local_sources) {
						return local
					}
				} else if source.source_suffix.len == 0 {
					if local := tc.returned_receiver_local_storage_in_value(source.arg_id, ancestors, local_sources) {
						return local
					}
				} else if projected := tc.ownership_aggregate_projection_expr(source.arg_id, source.source_suffix) {
					if local := tc.returned_receiver_local_storage_in_value(projected, ancestors, local_sources) {
						return local
					}
				}
			}
		}
		if node.kind == .ident {
			if source := local_sources[node.value] {
				return tc.returned_receiver_local_storage_in_value(source, ancestors, local_sources)
			}
			if !tc.returned_binding_history_cannot_borrow_local_storage(id, ancestors, local_sources) {
				if !isnil(tc.storage_query_probe) {
					tc.storage_query_probe.uncertain = true
					return none
				}
				for source in tc.visible_fn_local_binding_rhs_before(VisibleMutationFnDecl{ idx: tc.fn_context.node_id, mod: tc.cur_module }, node.value, id) {
					if local := tc.returned_receiver_local_storage_in_value(source, ancestors, local_sources) {
						return local
					}
				}
			}
			for name, borrows in tc.ownership_state().borrowed_vars {
				for borrow in borrows {
					if borrow.borrower == node.value || ownership_storage_key_is_descendant(borrow.borrower, node.value) {
						projected_type := tc.returned_receiver_projection_type(typ, borrow.borrower[node.value.len..]) or {
							if local := tc.returned_receiver_local_storage_name(name) {
								return local
							}
							continue
						}
						if projected_type is Pointer {
							if local := tc.returned_receiver_local_storage_name(name) {
								return local
							}
						}
					}
				}
			}
		}
	}
	return none
}

// The exact history only selects sources from this superset. Prove all of them harmless
// before querying callee write graphs, retaining the exact path whenever a borrow is possible.
fn (tc &TypeChecker) returned_binding_history_cannot_borrow_local_storage(id flat.NodeId, visited []flat.NodeId, local_sources map[string]flat.NodeId) bool {
	$if ownership ? {
		fn_id := flat.NodeId(tc.fn_context.node_id)
		if !tc.valid_node_id(id) || !tc.valid_node_id(fn_id) { return false }
		node := tc.a.node(id)
		if node.kind != .ident || tc.a.node(fn_id).kind !in [.fn_decl, .fn_literal, .lambda_expr] {
			return false
		}
		$if prealloc {
			scope := unsafe { prealloc_scope_begin() }
			defer { unsafe { prealloc_scope_end(scope) } }
			return tc.returned_binding_history_has_no_local_sources_scoped(id, visited, local_sources, scope)
		} $else {
			return tc.returned_binding_history_has_no_local_sources(id, visited, local_sources)
		}
	}
	return false
}

fn (tc &TypeChecker) returned_binding_history_has_no_local_sources(id flat.NodeId, visited []flat.NodeId, local_sources map[string]flat.NodeId) bool {
	return tc.returned_binding_history_has_no_local_sources_scoped(id, visited, local_sources, unsafe { nil })
}

fn (tc &TypeChecker) returned_binding_history_has_no_local_sources_scoped(id flat.NodeId, visited []flat.NodeId, local_sources map[string]flat.NodeId, scope voidptr) bool {
	mut probe := tc.fork_storage_observation_view()
	if scope != unsafe { nil } {
		probe.storage_query_probe_scopes = tc.storage_query_probe_scopes.clone()
		probe.storage_query_probe_scopes << scope
	}
	error_count := probe.errors.len
	references_before := probe.storage_query_probe.unguarded_reference_observations
	prunes_before := probe.storage_query_probe.prune_observations
	if probe.storage_query_probe_cached_history(id, visited, local_sources) { return true }
	decl := VisibleMutationFnDecl{ idx: tc.fn_context.node_id, mod: tc.cur_module }
	sources := probe.visible_fn_local_binding_sources_before(decl, tc.a.node(id).value, id, true)
	for source in sources {
		if probe.errors.len != error_count || probe.storage_query_probe.recheck_requested
			|| probe.storage_query_probe.uncertain {
			return false
		}
		if !probe.valid_node_id(source) {
			return false
		}
		if probe.returned_receiver_local_storage_in_value(source, visited, local_sources) != none {
			return false
		}
		if probe.errors.len != error_count || probe.storage_query_probe.recheck_requested
			|| probe.storage_query_probe.uncertain {
			return false
		}
	}
	complete := probe.errors.len == error_count && !probe.storage_query_probe.recheck_requested
		&& !probe.storage_query_probe.uncertain
	if complete {
		probe.storage_query_probe_remember_history(id, visited, local_sources, probe.storage_query_probe.unguarded_reference_observations != references_before, prunes_before)
	}
	return complete
}

fn (tc &TypeChecker) returned_receiver_projection_type(typ Type, suffix string) ?Type {
	$if ownership ? {
		mut clean := unalias_type(typ)
		for clean is OptionType || clean is ResultType {
			clean = if clean is OptionType {
				unalias_type(clean.base_type)
			} else {
				unalias_type((clean as ResultType).base_type)
			}
		}
		if suffix.len == 0 {
			return clean
		}
		if suffix.starts_with('.') {
			field, rest := ownership_split_first_field_suffix(suffix)
			base := unwrap_all_pointers(clean)
			if base is Struct {
				field_type := tc.struct_field_type(base.source_type_id(), field) or { return none }
				return tc.returned_receiver_projection_type(field_type, rest)
			}
			if base is Interface {
				field_type := tc.interface_field_type(base.source_type_id(), field) or { return none }
				return tc.returned_receiver_projection_type(field_type, rest)
			}
			if base is SumType {
				field_type := tc.sum_shared_field_type(base, field) or {
					tc.sum_unique_variant_field_type(base, field) or { return none }
				}
				return tc.returned_receiver_projection_type(field_type, rest)
			}
			return none
		}
		index, rest := ownership_split_first_index_suffix(suffix)
		if index.len == 0 {
			return none
		}
		if clean is Array || clean is ArrayFixed {
			elem := if clean is Array { clean.elem_type } else { (clean as ArrayFixed).elem_type }
			return tc.returned_receiver_projection_type(elem, rest)
		}
		if clean is Map {
			return tc.returned_receiver_projection_type(clean.value_type, rest)
		}
		if clean is MultiReturn {
			slot := ownership_index_segment_int(index) or { return none }
			if slot >= 0 && slot < clean.types.len {
				return tc.returned_receiver_projection_type(clean.types[slot], rest)
			}
		}
	}
	return none
}

// record_null_constant_return_errors applies the null constant rule to every value of a
// `return`, against the matching slot of the function's return type. It reports whether
// the only returned value was rejected, so that it is not diagnosed a second time.
fn (mut tc TypeChecker) record_null_constant_return_errors(node flat.Node, expected Type) bool {
	if multi := multi_return_payload_type(expected) {
		if node.children_count == multi.types.len {
			for i in 0 .. node.children_count {
				tc.record_null_constant_reference_error(.return_mismatch, tc.a.child(&node, i),
					multi.types[i])
			}
		}
		return false
	}
	if node.children_count != 1 {
		return false
	}
	payload := if expected is ResultType { *expected.base_type } else { expected }
	return tc.record_null_constant_reference_error(.return_mismatch, tc.a.child(&node, 0),
		payload)
}

// check_return validates check return state for types.
@[direct_array_access]
fn (mut tc TypeChecker) check_return(id flat.NodeId, node flat.Node) {
	// A returned method value escapes the function. Per-instance closure contexts make
	// value receivers safe, but mutable methods borrowing addressable stack receivers
	// remain invalid and are rejected below.
	// Returned fn literals with ordinary captures need a real closure environment too.
	// V3 only supports the narrow returned case of an explicit `mut` capture of a
	// pointer/reference value, where the lifted fn can keep using the pointee.
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		tc.reject_stored_method_value(child_id)
		tc.reject_returned_capturing_fn_literal(child_id)
	}
	expected := tc.fn_context.return_type
	if tc.current_fn_has_invalid_option_void_return_type() {
		return
	}
	if tc.current_fn_has_invalid_literal_return_type() {
		for i in 0 .. node.children_count {
			tc.check_node(tc.a.child(&node, i))
		}
		return
	}
	if tc.record_null_constant_return_errors(node, expected) {
		return
	}
	saved_expected_expr_id := tc.expected_expr_id
	saved_expected_expr_type := tc.expected_expr_type
	if node.children_count == 1 {
		tc.expected_expr_id = int(tc.a.child(&node, 0))
		tc.expected_expr_type = expected
	}
	defer {
		tc.expected_expr_id = saved_expected_expr_id
		tc.expected_expr_type = saved_expected_expr_type
	}
	if node.children_count == 1 {
		child_id := tc.a.child(&node, 0)
		child := tc.a.node(child_id)
		if unsafe_none_id := tc.unsafe_block_none_expr_id(child_id) {
			tc.check_node(child_id)
			none_node := tc.a.node(unsafe_none_id)
			tc.record_error_at(.return_mismatch, 'cannot return `none` in unsafe block', unsafe_none_id, none_node.pos)
			return
		}
		if child.kind == .ident {
			if invalid_type := tc.non_file_scope_type(child.value) {
				if invalid_type is Unknown && invalid_type.reason == 'invalid variable' {
					tc.check_node(child_id)
					tc.record_error_at(.return_mismatch, '`${child.value}` used as value', id, tc.noreturn_statement_diagnostic_pos(id))
					return
				}
			}
		}
	}
	if expected is Void {
		if node.children_count > 0 && tc.should_diagnose(id) {
			child_id := tc.a.child(&node, 0)
			tc.record_error_at(.return_mismatch, 'unexpected argument, current function does not return anything', child_id, tc.a.node(child_id).pos)
		}
		for i in 0 .. node.children_count {
			child_id := tc.a.child(&node, i)
			$if ownership ? {
				tc.ownership_check_node_with_deferred_aggregate_consumption(child_id)
			} $else {
				tc.check_node(child_id)
			}
		}
		$if ownership ? {
			tc.ownership_after_return(id, node)
		}
		return
	}
	if node.children_count == 0 {
		if type_allows_implicit_return(expected) {
			$if ownership ? {
				tc.ownership_after_return(id, node)
			}
			return
		}
		if tc.should_diagnose(id) {
			noun := if multi_return_payload_type(expected) != none {
				'arguments'
			} else {
				'argument'
			}
			tc.record_error_at(.return_mismatch, 'expected `${expected.name()}` ${noun}', id, tc.noreturn_statement_diagnostic_pos(id))
		}
		return
	}
	if expected is ResultType && expected.base_type is Void {
		child_id := tc.a.child(&node, 0)
		child := tc.a.node(child_id)
		if node.children_count > 1 {
			tc.record_error_at(.return_mismatch, 'functions with Result-only return types can only return an error', child_id, child.pos)
			return
		}
		tc.check_node(child_id)
		if void_tail := tc.return_value_void_tail(child_id) {
			tail := tc.a.node(void_tail)
			diagnostic_pos := if tail.kind == .or_expr && tail.value == '!'
				&& tail.pos.end > tail.pos.offset {
				token.new_span(tail.pos.id, tail.pos.offset, tail.pos.end - 1)
			} else {
				tail.pos
			}
			tc.record_error_at(.return_mismatch, '`${tc.source_text_for_node(void_tail)}` used as value', void_tail, diagnostic_pos)
			return
		}
		actual := tc.resolve_type(child_id)
		if child.kind == .none_expr {
			tc.record_error_at(.return_mismatch, 'Option and Result types have been split, use `?` to return none', id, tc.noreturn_statement_diagnostic_pos(id))
			tc.record_error_at(.return_mismatch, 'cannot use `none` as Result type in return argument', child_id, child.pos)
			return
		}
		if is_ierror_type(actual) || tc.type_compatible_with_ierror_payload(actual) {
			$if ownership ? {
				tc.ownership_after_return(id, node)
			}
			return
		}
		if actual is ResultType && actual.base_type is Void {
			$if ownership ? {
				tc.ownership_after_return(id, node)
			}
			return
		}
		tc.record_error_at(.return_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(child_id, actual)}` as Result type in return argument', child_id, child.pos)
		return
	}
	if expected is OptionType && expected.base_type is Void {
		child_id := tc.a.child(&node, 0)
		child := tc.a.node(child_id)
		if node.children_count > 1 {
			tc.record_error_at(.return_mismatch, 'can only return `none` from an Option-only return function', child_id, child.pos)
			return
		}
		tc.check_node(child_id)
		if child.kind == .none_expr {
			$if ownership ? {
				tc.ownership_after_return(id, node)
			}
			return
		}
		actual := tc.resolve_type(child_id)
		if actual is Void {
			tc.record_error_at(.return_mismatch, '`${tc.source_text_for_node(child_id)}` used as value', id, tc.noreturn_statement_diagnostic_pos(id))
			return
		}
		// Like V1, `return f()` passes on the outcome of another `?` function.
		if actual is OptionType && actual.base_type is Void {
			$if ownership ? {
				tc.ownership_after_return(id, node)
			}
			return
		}
		tc.record_error_at(.return_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(child_id, actual)}` as Option type in return argument', child_id, child.pos)
		return
	}
	if expected is ResultType && node.children_count == 1 {
		payload := *expected.base_type
		child_id := tc.a.child(&node, 0)
		if payload is Alias && unalias_type(payload.base_type) is OptionType
			&& tc.a.node(child_id).kind == .none_expr {
			tc.check_node(child_id)
			tc.record_error_at(.return_mismatch, 'cannot use `none` as type `${payload.base_type.name()}` in return argument', id, tc.noreturn_statement_diagnostic_pos(id))
			return
		}
	}
	if node.children_count == 1 {
		child_id := tc.a.child(&node, 0)
		tc.annotate_expected_expr(child_id, expected)
		if expected is Unknown && tc.a.node(child_id).kind == .none_expr {
			return
		}
		if tc.return_is_direct_option_ident_propagation(child_id) && expected !is OptionType {
			tc.check_node(child_id)
			propagation := tc.a.node(child_id)
			source_id := tc.a.child(propagation, 0)
			operator_pos := tc.propagation_operator_pos(source_id, child_id, '?')
			return_line := tc.previous_source_line_matching(node.pos, 'return')
			tc.record_error_at(.return_mismatch, 'should not unwrap option var on return, it could be none', id, token.new_span(return_line.id, return_line.offset, operator_pos.offset))
			return
		}
		if tc.stmt_definitely_returns(child_id) || tc.expr_never_returns_resolving(child_id) {
			$if ownership ? {
				tc.ownership_check_node_with_deferred_aggregate_consumption(child_id)
			} $else {
				tc.check_node(child_id)
			}
			$if ownership ? {
				tc.ownership_after_return(id, node)
			}
			return
		}
		child := tc.a.node(child_id)
		if child.kind == .prefix && child.op == .amp && child.children_count > 0
			&& tc.unsafe_depth == 0 {
			value_id := tc.a.child(child, 0)
			value := tc.a.node(value_id)
			if value.kind == .ident && value.value.len > 0
				&& tc.cur_scope.lookup_owner_id(value.name_id()) != none
				&& !tc.ident_is_mutable_lvalue(value.value)
				&& tc.current_fn_has_for_in_binding(value.value) {
				tc.check_node(child_id)
				tc.record_error_at(.return_mismatch, '`${value.value}` cannot be returned outside `unsafe` blocks as it might refer to an object stored on stack. Consider declaring `${value.value}` mutable.', value_id, value.pos)
				return
			}
		}
		if child.kind == .ident && tc.unsafe_depth == 0 && unalias_type(expected) is Pointer
			&& child.value in tc.fn_context.mut_param_base_types
			&& !tc.current_fn_param_is_explicit_mut_pointer(child.value)
			&& !tc.current_fn_can_return_borrowed_mut_receiver(child.value) {
			base_type := tc.fn_context.mut_param_base_types[child.value] or { builtin_void_type }
			clean_base := unalias_type(unwrap_pointer(base_type))
			if clean_base is Struct && !tc.type_has_declaration_attribute(clean_base, 'heap') {
				tc.check_node(child_id)
				tc.record_error_at(.return_mismatch, '`${child.value}` cannot be referenced outside `unsafe` blocks as it might be stored on stack. Consider declaring `${clean_base.name().all_after_last('.')}` as `@[heap]`.', child_id, child.pos)
				return
			}
		}
		raw_child_type := tc.resolve_type(child_id)
		if raw_child_type is Void {
			tc.check_node(child_id)
			if tc.should_diagnose(id) {
				tc.record_error_at(.return_mismatch, '`${tc.source_text_for_node(child_id)}` used as value', id, tc.noreturn_statement_diagnostic_pos(id))
			}
			return
		}
		if raw_child_type is OptionType && expected !is OptionType && !is_ierror_type(expected) {
			tc.check_node(child_id)
			tc.record_error_at(.return_mismatch, 'cannot use `?${raw_child_type.base_type.name()}` as type `${expected.name()}` in return argument', child_id, tc.option_marker_payload_pos(child))
			return
		}
	}
	if expected is ResultType && expected.base_type !is MultiReturn && node.children_count == 1
		&& !tc.result_return_uses_multi_tail(tc.a.child(&node, 0), expected) {
		child_id := tc.a.child(&node, 0)
		$if ownership ? {
			tc.ownership_check_node_with_deferred_aggregate_consumption(child_id)
		} $else {
			tc.check_node(child_id)
		}
		if bad_type := tc.invalid_ierror_return_expr_type_name(child_id, expected) {
			expected_name := '!${expected.base_type.name()}'
			if tc.should_diagnose(id) {
				actual := tc.resolve_type(child_id)
				actual_name := tc.diagnostic_expr_type_name(child_id, actual)
				tc.record_error_at(.return_mismatch, 'cannot use `${actual_name}` as type `${expected_name}` in return argument', child_id, tc.a.node(child_id).pos)
			} else {
				tc.record_invalid_ierror_return_error(id, 'cannot return `${bad_type}` as `${expected_name}`')
			}
			return
		}
		// The expression's own type, before resolve_expr records the one it is
		// converted to, as for any other return below.
		own_type := if tc.warn_about_allocs { tc.resolve_type(child_id) } else { builtin_void_type }
		actual := tc.resolve_expr(child_id, expected)
		if tc.return_type_compatible(child_id, actual, expected) {
			if tc.warn_about_allocs {
				tc.warn_implicit_interface_conversion(child_id, own_type, contextual_payload_type(expected) or {
					expected
				})
			}
			$if ownership ? {
				tc.ownership_after_return(id, node)
			}
			return
		}
	}
	if multi := multi_return_payload_type(expected) {
		if node.children_count > 1 {
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				if multi_return_payload_type(tc.resolve_type(child_id)) != none {
					tc.record_error_at(.return_mismatch, 'cannot use multi-return with other return types', child_id, tc.a.node(child_id).pos)
					return
				}
			}
		}
		if node.children_count == 1 {
			child_id := tc.a.child(&node, 0)
			$if ownership ? {
				tc.ownership_check_node_with_deferred_aggregate_consumption(child_id)
			} $else {
				tc.check_node(child_id)
			}
			if msg := tc.tuple_tail_return_error(child_id, multi.types) {
				if tc.should_diagnose(id) {
					tc.record_error(.return_mismatch, msg, id)
				}
				return
			}
			actual := tc.resolve_expr(child_id, expected)
			if tc.return_type_compatible(child_id, actual, expected) {
				$if ownership ? {
					tc.ownership_after_return(id, node)
				}
				return
			}
			if actual_multi := multi_return_payload_type(actual) {
				if actual_multi.types.len == multi.types.len {
					mut slots_compatible := true
					for i, actual_type in actual_multi.types {
						slot_expected := multi.types[i]
						numeric_name_mismatch := infix_power_type_is_numeric(actual_type)
							&& infix_power_type_is_numeric(slot_expected)
							&& actual_type.source_type_id() != slot_expected.source_type_id()
						if numeric_name_mismatch
							|| !tc.return_type_compatible(child_id, actual_type, slot_expected) {
							slots_compatible = false
							if tc.should_diagnose(id) {
								tc.record_error_at(.return_mismatch, 'cannot use `${actual_type.name()}` as type `${slot_expected.name()}` in return argument', child_id, tc.a.node(child_id).pos)
							}
							return
						}
					}
					if slots_compatible {
						$if ownership ? {
							tc.ownership_after_return(id, node)
						}
					}
					return
				}
			}
			if ok := tc.multi_expr_tail_return_compatible(id, child_id, multi.types, expected) {
				if ok {
					$if ownership ? {
						tc.ownership_after_return(id, node)
					}
				}
				return
			}
			if item_types := tc.multi_expr_tail_types(child_id, multi.types.len) {
				if item_types.len == multi.types.len {
					mut ok := true
					for i, item_type in item_types {
						if !tc.type_compatible(item_type, multi.types[i]) {
							ok = false
							if tc.should_diagnose(id) {
								tc.type_mismatch(.return_mismatch, 'cannot return `${item_type.name()}` as `${multi.types[i].name()}`', id)
							}
						}
					}
					if ok {
						$if ownership ? {
							tc.ownership_after_return(id, node)
						}
					}
					return
				}
			}
		}
		if node.children_count != multi.types.len {
			if tc.should_diagnose(id) {
				pos_id := tc.a.child(&node, int_min(multi.types.len, node.children_count - 1))
				tc.record_error_at(.return_mismatch, 'expected ${multi.types.len} arguments, but got ${node.children_count}', pos_id, tc.a.node(pos_id).pos)
			}
			return
		}
		for i in 0 .. node.children_count {
			child_id := tc.a.child(&node, i)
			$if ownership ? {
				tc.ownership_check_node_with_deferred_aggregate_consumption(child_id)
			} $else {
				tc.check_node(child_id)
			}
			// The slot's own type, before resolve_expr records the one it is
			// converted to.
			source_type := if tc.warn_about_allocs {
				tc.resolve_type(child_id)
			} else {
				builtin_void_type
			}
			actual := tc.resolve_expr(child_id, multi.types[i])
			if !tc.return_type_compatible(child_id, actual, multi.types[i]) {
				tc.type_mismatch(.return_mismatch, 'cannot return `${actual.name()}` as `${multi.types[i].name()}`', id)
			} else if tc.warn_about_allocs {
				tc.warn_implicit_interface_conversion(child_id, source_type, multi.types[i])
			}
		}
		$if ownership ? {
			tc.ownership_after_return(id, node)
		}
		return
	}
	if node.children_count != 1 {
		if tc.should_diagnose(id) {
			pos_id := tc.a.child(&node, int_min(1, node.children_count - 1))
			tc.record_error_at(.return_mismatch, 'expected 1 argument, but got ${node.children_count}', pos_id, tc.a.node(pos_id).pos)
		}
		return
	}
	child_id := tc.a.child(&node, 0)
	$if ownership ? {
		tc.ownership_check_node_with_deferred_aggregate_consumption(child_id)
	} $else {
		tc.check_node(child_id)
	}
	child_value := tc.a.node(child_id)
	if tc.return_call_has_undefined_receiver(child_id) {
		tc.record_error_at(.return_mismatch, '`${tc.source_text_for_node(child_id)}` used as value', id, tc.noreturn_statement_diagnostic_pos(id))
		return
	}
	if child_value.kind == .ident {
		if invalid_type := tc.non_file_scope_type(child_value.value) {
			if invalid_type is Unknown && invalid_type.reason == 'invalid variable' {
				tc.record_error_at(.return_mismatch, '`${child_value.value}` used as value', id, tc.noreturn_statement_diagnostic_pos(id))
				return
			}
		}
	}
	if child_value.kind == .match_stmt
		&& tc.record_return_match_sumtype_branch_mismatch(child_id, expected) {
		return
	}
	if child_value.kind == .match_stmt && tc.expr_has_match_branch_type_error(child_id) {
		return
	}
	if child_value.kind == .ident && tc.ident_uses_forbidden_closure_capture(child_value.value) {
		tc.record_error_at(.return_mismatch, '`${child_value.value}` used as value', id, tc.noreturn_statement_diagnostic_pos(id))
		return
	}
	if expected is OptionType && is_ierror_type(tc.resolve_type(child_id))
		&& !tc.type_compatible(tc.resolve_type(child_id), Type(expected)) {
		if tc.valid_node_id(flat.NodeId(tc.fn_context.node_id))
			&& tc.a.node(flat.NodeId(tc.fn_context.node_id)).typ == checker_option_void_source_type {
			return
		}
		tc.record_error_at(.return_mismatch, 'Option and Result types have been split, use `!Foo` to return errors', id, tc.noreturn_statement_diagnostic_pos(id))
		return
	}
	if expected is ResultType {
		if bad_type := tc.invalid_ierror_return_expr_type_name(child_id, expected) {
			tc.record_invalid_ierror_return_error(id, 'cannot return `${bad_type}` as `${Type(expected).name()}`')
			return
		}
	}
	if type_is_unsigned_integer(expected) && !tc.node_is_in_translated_file(child_id) {
		if literal := tc.integer_literal_source(child_id) {
			if literal.starts_with('-') {
				tc.record_notice_at(.return_mismatch, 'cannot use a negative value as value of type `${expected.name()}` in return argument', child_id, tc.a.node(child_id).pos)
				return
			}
		}
	}
	source_actual := tc.resolve_type(child_id)
	actual := tc.resolve_expr(child_id, expected)
	if tc.warn_about_allocs && tc.return_type_compatible(child_id, actual, expected) {
		tc.warn_implicit_interface_conversion(child_id, source_actual, contextual_payload_type(expected) or {
			expected
		})
	}
	numeric_kind_mismatch := infix_power_type_is_numeric(actual)
		&& infix_power_type_is_numeric(expected)
		&& unalias_type(actual).is_integer() != unalias_type(expected).is_integer()
		&& tc.integer_literal_source(child_id) == none && tc.a.node(child_id).kind != .float_literal
		&& !implicit_integer_to_float_compatible(actual, expected)
		&& !tc.translated_numeric_expr_compatible(child_id, actual, expected)
	clean_expected_for_reference := unalias_type(expected)
	expected_accepts_pointer_value := clean_expected_for_reference is Interface
		|| (clean_expected_for_reference is OptionType
			&& unalias_type(clean_expected_for_reference.base_type) is Interface)
		|| (clean_expected_for_reference is ResultType
			&& unalias_type(clean_expected_for_reference.base_type) is Interface)
	reference_mismatch := source_actual is Pointer && expected !is Pointer
		&& !expected_accepts_pointer_value
		&& tc.type_compatible(source_actual.base_type, expected)
		&& !tc.type_compatible(source_actual, expected)
		&& !tc.expr_has_interface_smartcast_reference(child_id) && !(tc.a.node(child_id).kind == .ident
		&& tc.mut_param_binding_matches_lvalue(tc.a.node(child_id).value))
	if numeric_kind_mismatch || reference_mismatch
		|| !tc.return_type_compatible(child_id, actual, expected) {
		clean_expected := unalias_type(expected)
		if clean_expected is OptionType && unalias_type(clean_expected.base_type) is Interface
			&& tc.a.node(child_id).kind == .if_expr {
			tc.record_error_at(.return_mismatch, 'mismatched types `${expected.name()}` and `${actual.name()}`', id, tc.return_if_keyword_pos(node))
			return
		}
		diagnostic_actual := if reference_mismatch {
			source_actual
		} else {
			tc.mut_param_expr_base(child_id, actual) or { actual }
		}
		if child_value.kind == .prefix && child_value.op == .amp && diagnostic_actual is Void
			&& tc.expr_subtree_has_error(child_id)
			&& tc.valid_node_id(flat.NodeId(tc.fn_context.node_id)) {
			pos := tc.prefix_operator_pos(child_id, '&')
			tc.record_error_at(.return_mismatch, 'cannot use `void` as type `${call_argument_type_name(expected)}` in return argument', child_id, pos)
			fn_name := tc.a.node(flat.NodeId(tc.fn_context.node_id)).value
			tc.record_error_with_details_at(.return_mismatch, 'fn `${fn_name}` expects you to return a non reference type `${expected.name()}`, but you are returning `void` instead', child_id, pos, [
				'use `return *pointer` instead of `return pointer`, and just `return value` instead of `return &value`',
			])
			return
		}
		if diagnostic_actual is Pointer && expected !is Pointer
			&& tc.type_compatible(diagnostic_actual.base_type, expected)
			&& tc.valid_node_id(flat.NodeId(tc.fn_context.node_id)) {
			fn_name := tc.a.node(flat.NodeId(tc.fn_context.node_id)).value
			pos := if tc.a.node(child_id).kind == .prefix {
				tc.prefix_operator_pos(child_id, '&')
			} else {
				tc.a.node(child_id).pos
			}
			diagnostic_actual_name := if reference_mismatch && source_actual is Pointer {
				'&${source_actual.base_type.name()}'
			} else {
				Type(diagnostic_actual).name()
			}
			tc.record_error_with_details_at(.return_mismatch, 'fn `${fn_name}` expects you to return a non reference type `${expected.name()}`, but you are returning `${diagnostic_actual_name}` instead', child_id, pos, [
				'use `return *pointer` instead of `return pointer`, and just `return value` instead of `return &value`',
			])
			return
		}
		if expected is Pointer && diagnostic_actual !is Pointer
			&& tc.valid_node_id(flat.NodeId(tc.fn_context.node_id)) {
			fn_name := tc.a.node(flat.NodeId(tc.fn_context.node_id)).value
			child_node := tc.a.node(child_id)
			mut actual_name := tc.diagnostic_expr_type_name(child_id, diagnostic_actual)
			if child_node.kind == .struct_init {
				if inferred := tc.infer_generic_struct_init_type(child_node) {
					actual_name = inferred.name()
				}
			}
			tc.record_error_at(.return_mismatch, 'fn `${fn_name}` expects you to return a reference type `${call_argument_type_name(expected)}`, but you are returning `${actual_name}` instead', child_id, tc.a.node(child_id).pos)
			return
		}
		child_node := tc.a.node(child_id)
		mut actual_name := tc.diagnostic_expr_type_name(child_id, diagnostic_actual)
		if child_node.kind == .struct_init {
			if inferred := tc.infer_generic_struct_init_type(child_node) {
				actual_name = inferred.name()
			}
		}
		expected_name := call_argument_type_name(expected)
		tc.record_error_at(.return_mismatch, 'cannot use `${actual_name}` as type `${expected_name}` in return argument', child_id, tc.a.node(child_id).pos)
		return
	}
	$if ownership ? {
		tc.ownership_after_return(id, node)
	}
}

fn (mut tc TypeChecker) record_return_match_sumtype_branch_mismatch(id flat.NodeId, expected Type) bool {
	clean_expected := unalias_type(expected)
	if clean_expected !is SumType || !tc.valid_node_id(id) {
		return false
	}
	expected_sum := clean_expected as SumType
	node := tc.a.node(id)
	for i in 1 .. node.children_count {
		branch_id := tc.a.child(node, i)
		tail_id := tc.branch_tail_expr_id(branch_id)
		if !tc.valid_node_id(tail_id) {
			continue
		}
		// `else { panic('...') }` produces no value to check.
		if tc.branch_tail_never_returns(branch_id) {
			continue
		}
		actual := tc.raw_return_match_tail_type(tail_id)
		if tc.type_is_same_sum_type(actual, expected_sum)
			|| tc.type_name_is_direct_sum_variant(actual, expected_sum) {
			continue
		}
		if !tc.expr_has_match_branch_type_error(id) {
			tc.record_match_branch_return_type_mismatch(tail_id, expected, actual)
		}
		return true
	}
	return false
}

fn (tc &TypeChecker) raw_return_match_tail_type(id flat.NodeId) Type {
	node := tc.a.node(id)
	if node.kind == .char_literal {
		return builtin_rune_type
	}
	source := tc.source_text_for_node(id).trim_space()
	if open := source.index('(') {
		candidate := source[..open].trim_space()
		if candidate.len > 0 {
			candidate_id := flat.source_type_id(candidate)
			if tc.type_name_known(candidate_id) {
				return *tc.parse_type(candidate_id)
			}
		}
	}
	return tc.resolve_type(id)
}

fn (tc &TypeChecker) current_fn_has_for_in_binding(name string) bool {
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if !tc.valid_node_id(fn_id) {
		return false
	}
	mut stack := []flat.NodeId{}
	stack << fn_id
	for stack.len > 0 {
		id := stack.pop()
		node := tc.a.node(id)
		if node.kind == .for_in_stmt {
			for i in 0 .. int_min(2, node.children_count) {
				binding := tc.a.child_node(node, i)
				if binding.kind == .ident && binding.value == name {
					return true
				}
			}
		}
		for i in 0 .. node.children_count {
			stack << tc.a.child(node, i)
		}
	}
	return false
}

fn (tc &TypeChecker) return_value_void_tail(id flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .match_stmt {
		for i in 1 .. node.children_count {
			branch_id := tc.a.child(node, i)
			branch := tc.a.node(branch_id)
			if branch.kind != .match_branch {
				continue
			}
			tail_id := tc.branch_tail_expr_id(branch_id)
			if tc.valid_node_id(tail_id) && tc.resolve_type(tail_id) is Void {
				return tail_id
			}
		}
	} else if node.kind == .if_expr {
		for i in 1 .. node.children_count {
			branch_id := tc.a.child(node, i)
			if void_tail := tc.return_value_void_tail(branch_id) {
				return void_tail
			}
			tail_id := tc.branch_tail_expr_id(branch_id)
			if tc.valid_node_id(tail_id) && tc.resolve_type(tail_id) is Void {
				return tail_id
			}
		}
	}
	return none
}

fn (tc &TypeChecker) return_if_keyword_pos(node flat.Node) token.Pos {
	line := tc.previous_source_line_matching(node.pos, 'return')
	file := tc.a.source_files[line.id] or { return line }
	source := tc.source_texts_by_file[file.name] or { return line }
	start := int_min(int_max(line.offset, 0), source.len)
	end := int_min(int_max(line.end, start), source.len)
	if start < end {
		if relative := source[start..end].index('if') {
			pos := start + relative
			return token.new_span(line.id, pos, pos + 2)
		}
	}
	return line
}

fn (tc &TypeChecker) return_call_has_undefined_receiver(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	call := tc.a.node(id)
	if call.kind != .call || call.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(call, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	base_id := tc.a.child(callee, 0)
	base := tc.a.node(base_id)
	return base.kind == .ident && tc.errors.any(it.node == base_id && it.kind == .unknown_ident
		&& (it.msg.starts_with('undefined ident')
			|| it.msg.starts_with('undefined variable')))
}

fn (tc &TypeChecker) return_is_direct_option_ident_propagation(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .or_expr || node.value != '?' || node.children_count == 0 {
		return false
	}
	source_id := tc.a.child(node, 0)
	source := tc.a.node(source_id)
	return source.kind == .ident && tc.resolve_type(source_id) is OptionType
}

fn (tc &TypeChecker) current_fn_has_invalid_literal_return_type() bool {
	node_id := tc.fn_context.node_id
	if node_id < 0 || node_id >= tc.a.nodes.len {
		return false
	}
	mut type_id := trimmed_source_type_id(tc.a.nodes[node_id].typ)
	for flat.source_type_shape(type_id).has(.optional) {
		type_id = trimmed_source_type_id(flat.source_type_syntax(type_id).raw_base())
	}
	return type_id in [checker_tail_source_any, checker_tail_source_int_literal,
		checker_tail_source_float_literal]
}

fn (tc &TypeChecker) current_fn_has_invalid_option_void_return_type() bool {
	node_id := tc.fn_context.node_id
	return node_id >= 0 && node_id < tc.a.nodes.len
		&& trimmed_source_type_id(tc.a.nodes[node_id].typ) == checker_option_void_source_type
}

fn (tc &TypeChecker) expr_calls_invalid_option_void_fn(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.paren, .expr_stmt, .or_expr] && node.children_count > 0 {
		return tc.expr_calls_invalid_option_void_fn(tc.a.child(node, 0))
	}
	if node.kind != .call {
		return false
	}
	name := tc.resolved_call_name(id) or { tc.assignment_rhs_call_name(id) or { return false } }
	return trimmed_source_type_id(tc.fn_ret_type_texts.type_id(name) or { u32(0) }) == checker_option_void_source_type
}

fn (mut tc TypeChecker) multi_expr_tail_return_compatible(return_id flat.NodeId, expr_id flat.NodeId, expected []Type, wrapper Type) ?bool {
	if !tc.multi_expr_tail_return_compat_supported(expr_id) {
		return none
	}
	groups := if wrapper is OptionType || wrapper is ResultType {
		tc.wrapped_multi_return_value_groups(expr_id, expected.len, false, wrapper) or {
			return none
		}
	} else {
		tc.multi_expr_tail_value_groups(expr_id, expected.len, false) or { return none }
	}
	if groups.len == 0 {
		if wrapper is OptionType || wrapper is ResultType {
			return true
		}
		return none
	}
	if tc.record_multi_expr_wrapped_return_mismatch(expr_id, expected, groups) {
		return false
	}
	mut ok := true
	for group in groups {
		if group.len != expected.len {
			return none
		}
		for i, value_id in group {
			expected_type := expected[i]
			actual := tc.resolve_expr(value_id, expected_type)
			if !type_has_runtime_value(actual) {
				if unalias_type(actual) is Void {
					value := tc.a.node(value_id)
					tc.record_error_at(.return_mismatch, 'type `void` cannot be used in multi-return', value_id, value.pos)
					expr := tc.a.node(expr_id)
					if expr.kind in [.if_expr, .match_stmt] && value.kind == .call
						&& value.children_count > 0 {
						callee_id := tc.a.child(value, 0)
						tc.record_error_at(.if_branch_mismatch, 'the final expression in `if` or `match`, must have a value of a non-void type', callee_id, tc.a.node(callee_id).pos)
					}
					return false
				}
				return none
			}
			if !tc.return_type_compatible(value_id, actual, expected_type) {
				ok = false
				if expected_type is Pointer && actual !is Pointer
					&& tc.valid_node_id(flat.NodeId(tc.fn_context.node_id)) {
					fn_name := tc.a.node(flat.NodeId(tc.fn_context.node_id)).value
					expr := tc.a.node(expr_id)
					pos := if expr.kind == .if_expr {
						token.new_span(expr.pos.id, expr.pos.offset, expr.pos.offset + 2)
					} else {
						expr.pos
					}
					tc.record_error_at(.return_mismatch, 'fn `${fn_name}` expects you to return a reference type `${call_argument_type_name(expected_type)}`, but you are returning `${tc.diagnostic_expr_type_name(value_id, actual)}` instead', expr_id, pos)
				} else {
					tc.type_mismatch(.return_mismatch, 'cannot return `${actual.name()}` as `${expected_type.name()}`', return_id)
				}
			}
		}
	}
	return ok
}

fn (mut tc TypeChecker) record_multi_expr_wrapped_return_mismatch(expr_id flat.NodeId, expected []Type, groups [][]flat.NodeId) bool {
	if !tc.valid_node_id(expr_id) {
		return false
	}
	expr := tc.a.node(expr_id)
	if expr.kind !in [.if_expr, .match_stmt] {
		return false
	}
	for group in groups {
		if group.len != expected.len {
			continue
		}
		mut actual_types := []Type{cap: group.len}
		mut bad_index := -1
		for i, value_id in group {
			actual := tc.resolve_type(value_id)
			actual_types << actual
			if bad_index < 0 && !tc.return_type_compatible(value_id, actual, expected[i])
				&& (actual is OptionType || actual is ResultType) {
				bad_index = i
			}
		}
		if bad_index < 0 {
			continue
		}
		actual := actual_types[bad_index]
		if actual is ResultType {
			mut actual_names := []string{cap: group.len}
			for i, value_id in group {
				actual_names << tc.diagnostic_expr_type_name(value_id, actual_types[i])
			}
			mut bad_pos := tc.a.node(group[bad_index]).pos
			bad_node := tc.a.node(group[bad_index])
			if bad_node.kind == .call && bad_node.children_count > 0 {
				bad_pos = tc.a.child_node(bad_node, 0).pos
			}
			tc.record_error_at(.return_mismatch, 'return type mismatch, it should be `${Type(MultiReturn{
				types: expected
			}).name()}`, but it is instead `(${actual_names.join(', ')})`', group[bad_index], bad_pos)
		}
		pos := if expr.kind == .match_stmt {
			tc.match_header_pos(expr)
		} else {
			token.new_span(expr.pos.id, expr.pos.offset, expr.pos.offset + 2)
		}
		tc.record_error_at(.return_mismatch, 'cannot use `${actual.name()}` as type `${expected[bad_index].name()}` in return argument', expr_id, pos)
		return true
	}
	return false
}

fn (tc &TypeChecker) multi_expr_tail_return_compat_supported(expr_id flat.NodeId) bool {
	if !tc.valid_node_id(expr_id) {
		return false
	}
	node := tc.a.nodes[int(expr_id)]
	// Raw tuple-tail return lowering is currently implemented for if- and match-expressions.
	if node.kind in [.if_expr, .match_stmt] {
		return true
	}
	if node.kind == .expr_stmt && node.children_count > 0 {
		return tc.multi_expr_tail_return_compat_supported(tc.a.child(&node, 0))
	}
	return false
}

fn (tc &TypeChecker) result_return_uses_multi_tail(expr_id flat.NodeId, expected &Type) bool {
	multi := multi_return_payload_type(expected) or { return false }
	return tc.expr_has_tuple_tail_values(expr_id, multi.types.len)
}

fn tuple_tail_return_lowering_allowed(expected []Type) bool {
	for typ in expected {
		if tuple_tail_return_type_allows_lowering(typ) {
			return true
		}
	}
	return false
}

fn tuple_tail_return_type_allows_lowering(typ &Type) bool {
	if typ is ArrayFixed || typ is Struct {
		return true
	}
	if typ is Alias {
		return tuple_tail_return_type_allows_lowering(typ.base_type)
	}
	return false
}

fn (tc &TypeChecker) tuple_tail_return_error(expr_id flat.NodeId, expected []Type) ?string {
	if tuple_tail_return_lowering_allowed(expected) || !tc.valid_node_id(expr_id) {
		return none
	}
	count := expected.len
	node := tc.a.nodes[int(expr_id)]
	match node.kind {
		.expr_stmt, .paren {
			if node.children_count > 0 {
				return tc.tuple_tail_return_error(tc.a.child(&node, 0), expected)
			}
		}
		.if_expr {
			if tc.expr_has_noncomma_tuple_tail_values(expr_id, count) {
				return 'if expression branches cannot produce multiple return values'
			}
		}
		.match_stmt {
			if tc.expr_has_noncomma_tuple_tail_values(expr_id, count) {
				return 'match expression branches cannot produce multiple return values'
			}
		}
		else {}
	}
	return none
}

fn (tc &TypeChecker) expr_has_interface_smartcast_reference(id flat.NodeId) bool {
	if declared := tc.declared_smartcast_receiver_type(id) {
		if unalias_and_unwrap_pointer_type(declared) is Interface {
			return tc.interface_smartcast_uses_value_pattern(id)
		}
	}
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return tc.expr_has_interface_smartcast_reference(tc.a.child(node, 0))
	}
	if node.kind !in [.if_expr, .match_stmt] {
		return false
	}
	mut has_reference := false
	for i in 1 .. node.children_count {
		branch_id := tc.a.child(node, i)
		if tc.branch_tail_never_returns(branch_id) {
			continue
		}
		tail_id := tc.branch_tail_expr_id(branch_id)
		if tc.expr_has_interface_smartcast_reference(tail_id) {
			has_reference = true
		} else if unalias_type(tc.resolve_type(tail_id)) is Pointer {
			return false
		}
	}
	return has_reference
}

fn (tc &TypeChecker) expr_has_explicit_interface_smartcast_reference(id flat.NodeId) bool {
	if declared := tc.declared_smartcast_receiver_type(id) {
		if unalias_and_unwrap_pointer_type(declared) is Interface {
			return !tc.interface_smartcast_uses_value_pattern(id)
		}
	}
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return tc.expr_has_explicit_interface_smartcast_reference(tc.a.child(node, 0))
	}
	if node.kind in [.if_expr, .match_stmt] {
		for i in 1 .. node.children_count {
			branch_id := tc.a.child(node, i)
			if !tc.branch_tail_never_returns(branch_id)
				&& tc.expr_has_explicit_interface_smartcast_reference(tc.branch_tail_expr_id(branch_id)) {
				return true
			}
		}
	}
	return false
}

// Only an implicit reference introduced by a value pattern may be copied without `*`.
// The narrowed type alone cannot distinguish `item is Record` from `item is &Record`.
fn (tc &TypeChecker) interface_smartcast_uses_value_pattern(id flat.NodeId) bool {
	return tc.interface_smartcast_uses_value_pattern_for_key(id, tc.expr_key(id))
}

fn (tc &TypeChecker) interface_smartcast_uses_value_pattern_for_key(id flat.NodeId, key string) bool {
	mut current := id
	mut parent_id := tc.direct_parent_id(current)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind in [.block, .match_branch, .select_branch, .for_stmt, .for_in_stmt, .fn_decl,
			.fn_literal, .lambda_expr] {
			mut preceding := -1
			for i in 0 .. parent.children_count {
				if tc.a.child(parent, i) == current {
					preceding = i - 1
					break
				}
			}
			for i := preceding; i >= 0; i-- {
				stmt := tc.a.child_node(parent, i)
				if stmt.kind == .assert_stmt && stmt.children_count > 0 {
					if implicit := tc.condition_uses_value_smartcast_pattern(tc.a.child(stmt, 0), key, true) {
						return implicit
					}
				} else if stmt.kind == .if_expr && stmt.children_count >= 2 {
					cond_id := tc.a.child(stmt, 0)
					if tc.stmt_definitely_returns(tc.a.child(stmt, 1)) {
						if implicit := tc.condition_uses_value_smartcast_pattern(cond_id, key, false) {
							return implicit
						}
					}
					if stmt.children_count >= 3 && tc.stmt_definitely_returns(tc.a.child(stmt, 2)) {
						if implicit := tc.condition_uses_value_smartcast_pattern(cond_id, key, true) {
							return implicit
						}
					}
				}
			}
		}
		if parent.kind == .if_expr && parent.children_count >= 2 {
			for i in 1 .. parent.children_count {
				if tc.a.child(parent, i) == current {
					if implicit := tc.condition_uses_value_smartcast_pattern(tc.a.child(parent, 0), key, i == 1) {
						return implicit
					}
				}
			}
		} else if parent.kind == .for_stmt && parent.children_count > 3 {
			for i in 3 .. parent.children_count {
				if tc.a.child(parent, i) == current {
					if implicit := tc.condition_uses_value_smartcast_pattern(tc.a.child(parent, 1), key, true) {
						return implicit
					}
				}
			}
		} else if parent.kind == .match_stmt && parent.children_count > 0
			&& tc.expr_key_matches(tc.a.child(parent, 0), key) {
			branch := tc.a.node(current)
			if branch.kind == .match_branch && branch.value == '1' && branch.children_count > 0 {
				if pattern_source_id := tc.match_type_pattern(tc.a.child_node(branch, 0)) {
					pattern_source_id_2 := pattern_source_id

					return unalias_type(tc.parse_type(pattern_source_id_2)) !is Pointer
				}
			}
		}
		if parent.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			return tc.fn_context.captured_interface_value_patterns[key]
		}
		current = parent_id
		parent_id = tc.direct_parent_id(current)
	}
	return false
}

fn (tc &TypeChecker) condition_uses_value_smartcast_pattern(id flat.NodeId, key string, when_true bool) ?bool {
	bindings := if when_true {
		tc.extract_smartcasts(id)
	} else {
		tc.extract_else_branch_smartcasts(id)
	}
	if !bindings.any(it.name == key) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .is_expr && node.children_count > 0 && tc.expr_key_matches(tc.a.child(node, 0), key) {
		return unalias_type(tc.parse_type(node.source_value_id())) !is Pointer
	}
	if node.kind == .ident {
		if storage_key := tc.visible_binding_storage_key(node.value) {
			if source_id := tc.fn_context.bool_condition_exprs[storage_key] {
				if source_id != id {
					return tc.condition_uses_value_smartcast_pattern(source_id, key, when_true)
				}
			}
		}
	}
	if node.kind in [.paren, .prefix] && node.children_count > 0 {
		return tc.condition_uses_value_smartcast_pattern(tc.a.child(node, 0), key,
			if node.kind == .prefix && node.op == .not { !when_true } else { when_true })
	}
	if node.kind == .infix && node.op in [.logical_and, .logical_or] {
		for i := int(node.children_count) - 1; i >= 0; i-- {
			if implicit := tc.condition_uses_value_smartcast_pattern(tc.a.child(node, i), key, when_true) {
				return implicit
			}
		}
	}
	return none
}

fn (mut tc TypeChecker) return_type_compatible(expr_id flat.NodeId, actual Type, expected Type) bool {
	return_type := unalias_type(expected)
	expected_value := match return_type {
		OptionType { unalias_type(return_type.base_type) }
		ResultType { unalias_type(return_type.base_type) }
		else { return_type }
	}
	// Option/Result conversions must not copy an explicit pointer smartcast either.
	if expected_value is Struct && tc.expr_has_explicit_interface_smartcast_reference(expr_id) {
		return false
	}
	if expected is Pointer && actual !is Pointer {
		clean_expected := unalias_type(expected.base_type)
		if clean_expected is Interface || clean_expected is SumType {
			return false
		}
	}
	if tc.expr_compatible(expr_id, actual, expected) {
		return true
	}
	if implicit_integer_to_float_compatible(actual, expected) {
		return true
	}
	if return_numeric_alias_compatible(actual, expected) {
		return true
	}
	if tc.pointer_value_compatible(actual, expected) {
		return true
	}
	if expected is Pointer
		&& tc.bare_value_pointer_return_compatible(expr_id, actual, expected.base_type) {
		return true
	}
	if expected is OptionType {
		if tc.type_compatible(actual, expected.base_type) {
			return true
		}
		if expected.base_type is Pointer {
			if smart_type := tc.smartcast_type(expr_id) {
				if tc.type_compatible(smart_type, expected.base_type.base_type) {
					return true
				}
			}
		}
		if tc.pointer_value_compatible(actual, expected.base_type) {
			return true
		}
		if expected.base_type is Pointer
			&& tc.bare_value_pointer_return_compatible(expr_id, actual, expected.base_type.base_type) {
			return true
		}
	}
	if tc.expr_generic_expected_match(expr_id, actual, expected) {
		return true
	}
	if expected is ResultType {
		if tc.type_compatible(actual, expected.base_type) {
			return true
		}
		if tc.zero_literal_can_be_pointer(expr_id, expected.base_type) {
			return true
		}
		if tc.pointer_value_compatible(actual, expected.base_type) {
			return true
		}
		if expected.base_type is Pointer
			&& tc.bare_value_pointer_return_compatible(expr_id, actual, expected.base_type.base_type) {
			return true
		}
		if is_ierror_type(actual) || tc.type_embeds_error(actual) {
			return true
		}
		if tc.type_compatible_with_ierror_payload(actual) {
			return true
		}
	}
	if base := tc.mut_param_expr_base(expr_id, actual) {
		if tc.type_compatible(base, expected) || tc.generic_receiver_base_match(base, expected) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) bare_value_pointer_return_compatible(expr_id flat.NodeId, actual &Type, expected_base &Type) bool {
	if !tc.expr_can_take_address(expr_id) && tc.mut_param_expr_base(expr_id, actual) == none {
		return false
	}
	clean_actual := unalias_type(actual)
	clean_expected := unalias_type(expected_base)
	if clean_actual is Pointer || clean_expected is Interface || clean_expected is SumType {
		return false
	}
	return fn_return_canonical_type_name(clean_actual) == fn_return_canonical_type_name(clean_expected)
		|| tc.c_type(clean_actual) == tc.c_type(clean_expected)
}

fn (tc &TypeChecker) generic_expected_type_match(actual &Type, expected &Type) bool {
	if tc.generic_receiver_base_match(actual, expected) {
		return true
	}
	if expected is OptionType {
		if actual is OptionType {
			return tc.generic_expected_type_match(actual.base_type, expected.base_type)
		}
		return tc.generic_expected_type_match(actual, expected.base_type)
	}
	if expected is ResultType {
		if actual is ResultType {
			return tc.generic_expected_type_match(actual.base_type, expected.base_type)
		}
		return tc.generic_expected_type_match(actual, expected.base_type)
	}
	if actual is Array && expected is Array {
		return tc.generic_expected_type_match(actual.elem_type, expected.elem_type)
	}
	if actual is ArrayFixed && expected is ArrayFixed {
		return tc.fixed_array_lengths_compatible(actual, expected)
			&& tc.generic_expected_type_match(actual.elem_type, expected.elem_type)
	}
	if actual is Map && expected is Map {
		return tc.generic_expected_type_match(actual.key_type, expected.key_type)
			&& tc.generic_expected_type_match(actual.value_type, expected.value_type)
	}
	return false
}

fn (tc &TypeChecker) pointer_value_compatible(actual &Type, expected &Type) bool {
	if actual is Pointer {
		if !pointer_value_base_can_match(actual.base_type) {
			return false
		}
		// Every surviving pointer spells '&' followed by its base spelling.
		return tc.pointer_base_value_compatible(actual.base_type, expected)
			|| actual.base_type.source_type_id() == expected.source_type_id()
	}
	// Only nominal names can begin with '&' outside the structured Pointer case.
	match actual {
		Struct, Alias, Enum, Interface, SumType {
			if !flat.source_type_shape(actual.name_id).has(.pointer) {
				return false
			}
			return flat.source_type_syntax(actual.name_id).raw_base() == expected.source_type_id()
		}
		else { return false }
	}
}

fn (tc &TypeChecker) pointer_base_value_compatible(actual_base &Type, expected &Type) bool {
	clean_actual := unalias_type(actual_base)
	clean_expected := unalias_type(expected)
	if clean_actual is Primitive && clean_expected is Primitive
		&& clean_actual.source_type_id() != clean_expected.source_type_id() {
		return false
	}
	return tc.type_compatible(actual_base, expected)
}

fn c_pointer_to_voidptr_arg_compatible(actual &Type, expected &Type) bool {
	clean_actual := unalias_type(actual)
	clean_expected := unalias_type(expected)
	if clean_actual !is Pointer {
		return false
	}
	if clean_expected is Pointer {
		return fn_param_is_voidptr_type(clean_expected.base_type)
	}
	return false
}

fn pointer_value_base_can_match(typ &Type) bool {
	clean := if typ is Alias { *typ.base_type } else { *typ }
	return clean !is Void && clean !is Unknown && clean !is None
}

fn return_numeric_alias_compatible(actual &Type, expected &Type) bool {
	if expected is Alias {
		clean_actual := if actual is Alias { *actual.base_type } else { *actual }
		clean_expected := *expected.base_type
		if clean_expected.is_float() {
			return implicit_integer_to_float_compatible(clean_actual, clean_expected)
				|| clean_actual.is_float()
		}
		if clean_expected.is_integer() {
			return clean_actual.is_integer()
		}
	}
	return false
}

// expr_compatible checks value-slot compatibility, including source-specific
// rules such as numeric conversions in translated C files.
pub fn (tc &TypeChecker) expr_compatible(expr_id flat.NodeId, actual &Type, expected &Type) bool {
	return tc.type_compatible(actual, expected) || tc.zero_literal_can_be_pointer(expr_id, expected)
		|| tc.translated_numeric_expr_compatible(expr_id, actual, expected)
		|| tc.translated_char_pointer_expr_compatible(expr_id, actual, expected)
		|| tc.int_literal_can_be_char(expr_id, expected)
		|| tc.interface_expr_compatible(actual, expected)
		|| tc.fn_voidptr_expr_compatible(actual, expected)
		|| tc.optional_pointer_value_compatible(actual, expected)
		|| tc.mut_param_pointer_expr_compatible(expr_id, actual, expected)
		|| tc.optional_pointer_expr_compatible(expr_id, actual, expected)
		|| tc.failure_literal_expr_compatible(expr_id, actual, expected)
		|| tc.fn_literal_omitted_params_compatible(expr_id, actual, expected)
		|| tc.fn_decl_value_mut_ref_slot_compatible(expr_id, actual, expected)
}

fn translated_numeric_type(typ &Type) bool {
	clean := unalias_type(typ)
	return clean.is_integer() || clean.is_float() || clean is Char || clean is Enum
		|| *clean == Type(bool_)
}

fn translated_integer_type(typ &Type) bool {
	clean := unalias_type(typ)
	return clean.is_integer() || clean is Char || clean is Enum || *clean == Type(bool_)
}

fn (tc &TypeChecker) translated_numeric_expr_compatible(id flat.NodeId, actual &Type, expected &Type) bool {
	return tc.node_is_in_translated_file(id) && translated_numeric_type(actual)
		&& translated_numeric_type(expected)
}

fn (tc &TypeChecker) translated_char_pointer_expr_compatible(id flat.NodeId, actual &Type, expected &Type) bool {
	return tc.node_is_in_translated_file(id) && c_char_pointer_types_compatible(actual, expected)
}

fn (tc &TypeChecker) translated_condition_compatible(id flat.NodeId, typ &Type) bool {
	return tc.node_is_in_translated_file(id)
		&& (translated_numeric_type(typ) || unalias_type(typ) is Pointer
			|| fn_type_from_type(typ) != none)
}

fn (tc &TypeChecker) interface_expr_compatible(actual &Type, expected &Type) bool {
	expected_interface := cast_target_interface(expected) or { return false }
	return tc.type_implements_interface(unalias_type(unwrap_pointer(actual)), expected_interface)
}

fn (tc &TypeChecker) fn_voidptr_expr_compatible(actual &Type, expected &Type) bool {
	if (is_fn_pointer_type(expected) && fn_param_is_voidptr_type(actual))
		|| (is_fn_pointer_type(actual) && fn_param_is_voidptr_type(expected)) {
		return true
	}
	actual_fn := fn_type_from_type(actual) or { return false }
	expected_fn := fn_type_from_type(expected) or { return false }
	return actual_fn.params.len == 0 && expected_fn.params.len == 1
		&& fn_param_is_voidptr_type(expected_fn.params[0].typ)
		&& tc.fn_return_compatible(actual_fn.return_type, expected_fn.return_type)
}

fn (tc &TypeChecker) optional_pointer_value_compatible(actual &Type, expected &Type) bool {
	if actual !is OptionType {
		return false
	}
	if expected !is OptionType {
		return false
	}
	actual_opt := actual as OptionType
	expected_opt := expected as OptionType
	actual_base := *actual_opt.base_type
	if actual_base !is Pointer {
		return false
	}
	actual_ptr := actual_base as Pointer
	return tc.type_compatible(actual_ptr.base_type, expected_opt.base_type)
}

fn (tc &TypeChecker) mut_param_pointer_expr_compatible(expr_id flat.NodeId, actual &Type, expected &Type) bool {
	if expected !is Pointer {
		return false
	}
	expected_ptr := expected as Pointer
	base := tc.mut_param_expr_base(expr_id, actual) or { return false }
	if unalias_type(expected_ptr.base_type) is Void {
		return true
	}
	return tc.type_compatible(base, expected_ptr.base_type)
}

fn (tc &TypeChecker) fn_literal_omitted_params_compatible(expr_id flat.NodeId, actual &Type, expected &Type) bool {
	mut id := expr_id
	mut node := tc.a.node(id)
	for node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		id = tc.a.child(node, 0)
		node = tc.a.node(id)
	}
	if node.kind !in [.fn_literal, .lambda_expr] {
		return false
	}
	actual_fn := fn_type_from_type(actual) or { return false }
	expected_fn := fn_type_from_type(expected) or { return false }
	if actual_fn.params.len > expected_fn.params.len {
		return false
	}
	for i in 0 .. actual_fn.params.len {
		actual_param := fn_compatible_param_type(actual_fn, i)
		if actual_param is Unknown {
			if expected_fn.params[i].is_mut && !actual_fn.params[i].is_mut {
				return false
			}
			continue
		}
		if !fn_param_modes_compatible(actual_fn, expected_fn, i)
			|| !tc.fn_param_compatible(actual_param, fn_compatible_param_type(expected_fn, i)) {
			return false
		}
	}
	if actual_fn.return_type is Unknown
		|| tc.fn_return_compatible(actual_fn.return_type, expected_fn.return_type) {
		return true
	}
	expected_return := match expected_fn.return_type {
		OptionType { *expected_fn.return_type.base_type }
		ResultType { *expected_fn.return_type.base_type }
		else {
			return false
		}
	}
	return tc.type_compatible(actual_fn.return_type, expected_return)
}

fn (tc &TypeChecker) failure_literal_expr_compatible(expr_id flat.NodeId, actual &Type, expected &Type) bool {
	tail_id := tc.branch_tail_expr_id(expr_id)
	if !tc.valid_node_id(tail_id) {
		return false
	}
	return tc.if_branch_type_compatible_with_context(actual, tail_id, expected)
}

fn (tc &TypeChecker) optional_pointer_expr_compatible(expr_id flat.NodeId, actual &Type, expected &Type) bool {
	if (actual is ResultType && expected is OptionType)
		|| (actual is OptionType && expected is ResultType) {
		return false
	}
	expected_base := match expected {
		OptionType { *expected.base_type }
		ResultType { *expected.base_type }
		else {
			return false
		}
	}
	if expected_base !is Pointer {
		return false
	}
	expected_ptr := expected_base as Pointer
	if tc.zero_literal_can_be_pointer(expr_id, expected_base) {
		return true
	}
	mut actual_base := match actual {
		OptionType { *actual.base_type }
		ResultType { *actual.base_type }
		else { *actual }
	}
	if (actual is OptionType || actual is ResultType) && actual_base !is Pointer {
		// A `mut a ?T` parameter refers to the caller's payload, which it passes on where
		// a `?&T` is expected, as in V 0.5.2, where the parameter is `?&T`.
		if actual is OptionType && tc.mut_param_expr_base(expr_id, actual) != none {
			return tc.type_compatible(actual_base, expected_ptr.base_type)
		}
		return false
	}
	if mut_base := tc.mut_param_expr_base(expr_id, actual) {
		actual_base = match mut_base {
			OptionType { *mut_base.base_type }
			ResultType { *mut_base.base_type }
			else { mut_base }
		}
	}
	if expected_interface := cast_target_interface(expected_ptr.base_type) {
		interface_actual := if actual_base is Pointer {
			*actual_base.base_type
		} else {
			actual_base
		}
		if tc.type_implements_interface(interface_actual, expected_interface) || tc.type_implements_interface(Type(Pointer{
			base_type: tc.intern_type_reference(interface_actual)
		}), expected_interface) {
			return true
		}
	}
	if actual_base is Pointer {
		return tc.type_compatible(actual_base, expected_base)
	}
	if !tc.expr_can_take_address(expr_id) {
		return false
	}
	return tc.type_compatible(actual_base, expected_ptr.base_type)
}

fn (tc &TypeChecker) int_literal_can_be_char(expr_id flat.NodeId, expected &Type) bool {
	if expected !is Char || int(expr_id) < 0 {
		return false
	}
	node := tc.a.nodes[int(expr_id)]
	return node.kind == .int_literal
}

fn (tc &TypeChecker) pointer_arithmetic_assign_compatible(op flat.Op, actual &Type, expected &Type) bool {
	if op !in [.plus_assign, .minus_assign] {
		return false
	}
	clean_expected := if expected is Alias { *expected.base_type } else { *expected }
	if clean_expected !is Pointer {
		return false
	}
	clean_actual := if actual is Alias { *actual.base_type } else { *actual }
	return clean_actual.is_integer()
}

fn (tc &TypeChecker) zero_literal_can_be_pointer(expr_id flat.NodeId, expected &Type) bool {
	if !tc.is_zero_literal(expr_id) && !tc.expr_is_unsafe_zero_literal(expr_id) {
		return false
	}
	clean := if expected is Alias { *expected.base_type } else { *expected }
	return clean is Pointer
}

fn (tc &TypeChecker) expr_is_unsafe_zero_literal(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind != .block {
		return false
	}
	return tc.expr_tail_is_zero_literal(id)
}

fn (tc &TypeChecker) expr_tail_is_zero_literal(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.int_literal {
			return node.value == '0'
		}
		.expr_stmt, .paren {
			if node.children_count == 0 {
				return false
			}
			return tc.expr_tail_is_zero_literal(tc.a.child(&node, 0))
		}
		.block {
			if node.children_count == 0 {
				return false
			}
			return tc.expr_tail_is_zero_literal(tc.a.child(&node, node.children_count - 1))
		}
		else {
			return false
		}
	}
}

// unwrap_value_expr_id follows transparent wrappers without crossing casts or branches.
fn (tc &TypeChecker) unwrap_value_expr_id(expr_id flat.NodeId) flat.NodeId {
	mut current_id := expr_id
	for tc.valid_node_id(current_id) {
		node := tc.a.node(current_id)
		if node.kind !in [.block, .expr_stmt, .paren] || node.children_count == 0 {
			break
		}
		child_idx := if node.kind == .block { node.children_count - 1 } else { 0 }
		current_id = tc.a.child(node, child_idx)
	}
	return current_id
}

fn (tc &TypeChecker) mut_param_expr_base(expr_id flat.NodeId, typ Type) ?Type {
	if tc.fn_context.mut_param_base_types.len == 0 {
		return none
	}
	value_id := tc.unwrap_value_expr_id(expr_id)
	if !tc.valid_node_id(value_id) {
		return none
	}
	node := tc.a.nodes[int(value_id)]
	if node.kind == .ident && node.value.len > 0 {
		return tc.mut_param_base_for_current_ident(node.value, typ)
	}
	if node.kind == .prefix && node.op == .amp && node.children_count > 0 {
		child := tc.a.nodes[int(tc.a.child(&node, 0))]
		if child.kind == .ident && child.value.len > 0 {
			base := tc.fn_context.mut_param_base_types[child.value] or { return none }
			if !tc.mut_param_binding_matches_lvalue(child.value) {
				return none
			}
			return Type(Pointer{
				base_type: tc.intern_type_reference(base)
			})
		}
	}
	return none
}

fn (tc &TypeChecker) current_checked_fn_qname() ?string {
	if tc.fn_context.node_id < 0 || tc.fn_context.node_id >= tc.a.nodes.len {
		return none
	}
	fn_node := tc.a.nodes[tc.fn_context.node_id]
	if fn_node.kind != .fn_decl || fn_node.value.len == 0 {
		return none
	}
	if !isnil(tc.type_cache) {
		mut cache := unsafe { tc.type_cache }
		if cache.checked_fn_name_node == tc.fn_context.node_id
			&& cache.checked_fn_name_source == fn_node.value
			&& cache.checked_fn_name_module == tc.cur_module {
			return cache.checked_fn_name_value
		}
		name := checker_qualified_fn_name(tc.cur_module, fn_node.value)
		cache.checked_fn_name_node = tc.fn_context.node_id
		cache.checked_fn_name_source = fn_node.value
		cache.checked_fn_name_module = tc.cur_module
		cache.checked_fn_name_value = name
		return name
	}
	return checker_qualified_fn_name(tc.cur_module, fn_node.value)
}

// record_invalid_ierror_return_error records an invalid-ierror-return error,
// gating non-diagnostic-file sites on the called-fns closure. While that
// closure is still being computed on the collector thread (parallel check),
// the candidate is parked in pending_ierror_errors and filtered after join.
fn (mut tc TypeChecker) record_invalid_ierror_return_error(id flat.NodeId, msg string) {
	if tc.should_diagnose(id) {
		tc.record_error_unfiltered(.return_mismatch, msg, id)
		return
	}
	qname := tc.current_checked_fn_qname() or { return }
	if tc.defer_ierror_gating {
		tc.pending_ierror_errors << PendingIerrorError{
			err:      tc.make_type_error(.return_mismatch, msg, id)
			fn_qname: qname
		}
		return
	}
	if qname in tc.selected_file_called_fns {
		tc.record_error_unfiltered(.return_mismatch, msg, id)
	}
}

fn contextual_payload_type(typ Type) ?Type {
	if typ is OptionType {
		if typ.base_type is Void {
			return none
		}
		return *typ.base_type
	}
	if typ is ResultType {
		if typ.base_type is Void {
			return none
		}
		return *typ.base_type
	}
	return none
}

fn (mut tc TypeChecker) invalid_ierror_return_expr_type_name(id flat.NodeId, expected ResultType) ?string {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.nodes[int(id)]
	// An explicit return in a match/if branch is checked against the enclosing
	// function independently; it is not a value tail of the outer result expr.
	if node.kind == .return_stmt {
		return none
	}
	raw_type := tc.resolve_type(id)
	if tc.type_compatible(raw_type, Type(expected)) {
		return none
	}
	if tc.type_compatible(raw_type, expected.base_type) {
		return none
	}
	if tc.zero_literal_can_be_pointer(id, expected.base_type) {
		return none
	}
	if tc.pointer_value_compatible(raw_type, expected.base_type) {
		return none
	}
	if expected.base_type is Pointer
		&& tc.bare_value_pointer_return_compatible(id, raw_type, expected.base_type.base_type) {
		return none
	}
	payload_type := tc.resolve_expr(id, expected.base_type)
	if tc.type_compatible(payload_type, expected.base_type) {
		return none
	}
	if tc.pointer_value_compatible(payload_type, expected.base_type) {
		return none
	}
	if expected.base_type is Pointer
		&& tc.bare_value_pointer_return_compatible(id, payload_type, expected.base_type.base_type) {
		return none
	}
	match node.kind {
		.expr_stmt, .paren {
			if node.children_count > 0 {
				return tc.invalid_ierror_return_expr_type_name(tc.a.child(&node, 0), expected)
			}
		}
		.prefix {
			if node.op == .amp && node.children_count > 0 {
				return tc.invalid_ierror_return_expr_type_name(tc.a.child(&node, 0), expected)
			}
		}
		.struct_init {
			// The builtin error resolution returns the spelling itself.
			value_text := node.value_text()
			concrete_id := if _ := tc.resolve_unqualified_builtin_error_struct_name(value_text) {
				node.source_value_id()
			} else if selected_id := tc.resolve_selective_import_type_symbol_text_id(value_text) {
				selected_id
			} else {
				tc.qualify_type_name(node.source_value_id())
			}
			if !tc.named_type_compatible_with_ierror(concrete_id) {
				return flat.source_type_name(concrete_id)
			}
		}
		.match_stmt {
			subject_id := tc.a.child(&node, 0)
			subject_key := tc.expr_key(subject_id)
			subject_type := unalias_type(unwrap_pointer(tc.resolve_type(subject_id)))
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				if !tc.valid_node_id(branch_id) {
					continue
				}
				branch := tc.a.nodes[int(branch_id)]
				if branch.kind != .match_branch {
					continue
				}
				tail := tc.branch_tail_expr_id(branch_id)
				if subject_key.len > 0 && tc.expr_key_matches(tail, subject_key) && branch.value != 'else'
					&& branch.value.int() == 1 && subject_type is SumType {
					cond := tc.a.node(tc.a.child(&branch, 0))
					if pattern_source_id := tc.match_type_pattern(cond) {
						pattern_source_id_3 := pattern_source_id

						variant_source_id_9 := tc.sum_variant_type_for_pattern(subject_type.source_type_id(), pattern_source_id_3) or {
							pattern_source_id_3
						}

						if tc.type_compatible(tc.parse_type(variant_source_id_9), expected.base_type) {
							continue
						}
					}
				}
				if bad_type := tc.invalid_ierror_return_expr_type_name(tail, expected) {
					return bad_type
				}
			}
		}
		.if_expr {
			if node.children_count > 1 {
				then_tail := tc.branch_tail_expr_id(tc.a.child(&node, 1))
				if bad_type := tc.invalid_ierror_return_expr_type_name(then_tail, expected) {
					return bad_type
				}
			}
			if node.children_count > 2 {
				else_id := tc.a.child(&node, 2)
				else_tail := if tc.valid_node_id(else_id)
					&& tc.a.nodes[int(else_id)].kind == .if_expr {
					else_id
				} else {
					tc.branch_tail_expr_id(else_id)
				}
				if bad_type := tc.invalid_ierror_return_expr_type_name(else_tail, expected) {
					return bad_type
				}
			}
		}
		else {
			if is_ierror_type(raw_type) || tc.type_compatible_with_ierror_payload(raw_type) {
				return none
			}
			if raw_type is Unknown || raw_type is Void {
				return none
			}
			return raw_type.name()
		}
	}

	return none
}

// c_fn_decl_is_explicit_c reports whether a declaration explicitly names the C namespace.
pub fn (tc &TypeChecker) c_fn_decl_is_explicit_c(node flat.Node) bool {
	if node.value.starts_with('C.') {
		return true
	}
	file := tc.a.source_files[node.pos.id] or { return false }
	source := tc.source_texts_by_file[file.name] or { return false }
	mut cursor := int_min(node.pos.offset, source.len)
	for cursor > 0 && source[cursor - 1] in [` `, `\t`] {
		cursor--
	}
	if cursor == 0 || source[cursor - 1] != `.` {
		return false
	}
	cursor--
	for cursor > 0 && source[cursor - 1] in [` `, `\t`] {
		cursor--
	}
	c_index := cursor - 1
	return c_index >= 0 && source[c_index] == `C`
		&& (c_index == 0 || !is_import_ident_byte(source[c_index - 1]))
}

fn (tc &TypeChecker) source_declares_bodyless_function(name string) bool {
	return name in tc.source_no_body_fn_suffixes
		|| short_name_view(name) in tc.source_no_body_fn_suffixes
}

fn multi_return_payload_type(typ Type) ?MultiReturn {
	if typ is MultiReturn {
		return typ
	}
	if typ is OptionType {
		base := *typ.base_type
		if base is MultiReturn {
			return base
		}
	}
	if typ is ResultType {
		base := *typ.base_type
		if base is MultiReturn {
			return base
		}
	}
	return none
}

fn (tc &TypeChecker) multi_return_assignment_type(rhs_id flat.NodeId, rhs_type Type) ?MultiReturn {
	if rhs_type is MultiReturn {
		return rhs_type
	}
	if !tc.expr_has_option_result_handler(rhs_id) {
		return none
	}
	return multi_return_payload_type(rhs_type)
}

fn (tc &TypeChecker) unhandled_wrapped_multi_return_type(rhs_id flat.NodeId, rhs_type Type) ?MultiReturn {
	if rhs_type is MultiReturn || tc.expr_has_option_result_handler(rhs_id) {
		return none
	}
	return multi_return_payload_type(rhs_type)
}

fn (tc &TypeChecker) expr_has_option_result_handler(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .or_expr {
		return true
	}
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return tc.expr_has_option_result_handler(tc.a.child(&node, 0))
	}
	return false
}

fn (mut tc TypeChecker) check_valid_call_preamble(id flat.NodeId, node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	if tc.check_c_va_macro_call(id, node) {
		return true
	}
	callee_id := tc.a.child(&node, 0)
	callee := tc.a.node(callee_id)
	callee_expr_id := tc.unwrap_paren_expr_id(callee_id)
	callee_expr := tc.a.node(callee_expr_id)
	if callee_expr.kind in [.call, .fn_literal, .lambda_expr] {
		tc.check_node(callee_expr_id)
	}
	if callee.kind == .selector && callee.value.starts_with('$') && callee.value.len > 1 {
		tc.check_dynamic_comptime_method_call(id, node, callee)
		return true
	}
	if callee.kind == .selector && callee.value == '$' {
		for i in 1 .. node.children_count {
			tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
		}
		return true
	}
	if callee.kind == .selector && callee.children_count > 0 && callee.value == 'sort' {
		receiver_id := tc.a.child(callee, 0)
		receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(receiver_id))
		if receiver_type is Array || receiver_type is ArrayFixed {
			tc.check_array_sort_call(id, node, callee)
			return true
		}
	}
	if callee.kind == .selector && callee.children_count > 0 {
		base := tc.a.child_node(callee, 0)
		if base.kind == .none_expr && callee.value == 'str' {
			tc.remember_resolved_call(id, 'none.str')
			tc.register_synth_type(id, builtin_string_type)
			return true
		}
	}
	return false
}

// call_callee_indexes_container reports whether a call's `x[i]` callee indexes an
// array, map, or raw pointer value. Such a call invokes the function stored at `i`, so the
// brackets are an index and not explicit generic type arguments.
fn (mut tc TypeChecker) call_callee_indexes_container(callee &flat.Node) bool {
	if callee.children_count == 0 || callee.value == 'range' {
		return false
	}
	base_id := tc.a.child(callee, 0)
	base := tc.a.node(base_id)
	if base.kind == .ident && !tc.ident_resolves_to_value(base.value) {
		// A bare generic function name such as `apply` in `apply[int](v)`.
		return false
	}
	base_type := unalias_type(tc.resolve_type(base_id))
	return (base_type is Pointer && unalias_type(base_type.base_type) !is Void)
		|| base_type is Array || base_type is ArrayFixed || base_type is Map
}

// check_call validates check call state for types.
@[direct_array_access]
fn (mut tc TypeChecker) check_call(id flat.NodeId, node flat.Node) {
	// The callee's declared value type is asked for up to three times while
	// this call is resolved (see selector_declared_value_type_at).
	previous_callee := tc.sel_decl_memo_callee
	tc.sel_decl_memo_callee = int(tc.a.child(&node, 0))
	tc.sel_decl_memo_id = -1
	defer {
		tc.sel_decl_memo_callee = previous_callee
		tc.sel_decl_memo_id = -1
	}
	if type_name_id := tc.translated_named_cast_call_name_id(id, node) {
		tc.check_cast_expr(id, flat.Node{
			...node
			kind:           .cast_expr
			value:          ''
			source_value:   type_name_id
			children_start: node.children_start + 1
			children_count: 1
		})
		// The resolved call records the cast target at the symbol-name boundary.
		tc.remember_resolved_call(id, flat.source_type_name(type_name_id))
		tc.remember_expr_type(id, tc.parse_type(type_name_id))
		return
	}
	if tc.valid_resolution_fast {
		if tc.check_valid_call_preamble(id, node) {
			return
		}
	} else if node.children_count > 0 {
		if tc.check_c_va_macro_call(id, node) {
			return
		}
		if tc.check_js_call_on_non_js_backend(id, node) {
			return
		}
		callee_id := tc.a.child(&node, 0)
		callee := tc.a.child_node(&node, 0)
		if callee.kind == .ident && !tc.vsh_script_file()
			&& tc.source_file_declares_bare_fn(callee.value, node.pos.id) {
			if _ := tc.selective_import_text_candidates(callee.value) {
				for i in 1 .. node.children_count {
					tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
				}
				return
			}
		}
		if tc.check_c_alias_cast_call(id, node, callee) {
			return
		}
		if callee.kind == .selector && callee.children_count > 0 {
			receiver_id := tc.a.child(callee, 0)
			receiver := tc.a.node(receiver_id)
			if receiver.kind == .ident
				&& ((!tc.has_active_import(receiver.value) && tc.non_file_scope_type(receiver.value) == none
					&& tc.future_local_decl_id(receiver.value, receiver_id) != none)
					|| tc.ident_is_rhs_of_own_declaration(receiver_id, receiver.value)) {
				tc.record_error_at(.unknown_ident, 'undefined variable: `${receiver.value}`', receiver_id,
					receiver.pos)
				tc.register_synth_type(id, unknown_type_quoting('undefined variable', receiver.value))
				return
			}
		}
		if callee.kind == .ident && callee.value in ['print', 'println', 'eprint', 'eprintln'] {
			for i in 1 .. node.children_count {
				arg_id := tc.call_arg_value(tc.a.child(&node, i))
				if element_id := tc.shared_array_element_index(arg_id) {
					tc.record_error_at(.call_arg_mismatch, 'you have to create a handle and `rlock` it to use a `shared` element as non-mut argument to print', element_id, tc.a.node(element_id).pos)
					continue
				}
				if access := tc.unlocked_shared_read_access(arg_id) {
					tc.record_error_at(.call_arg_mismatch, '`${access.name}` is `shared` and must be `rlock`ed or `lock`ed to be used as non-mut argument to print', arg_id, access.pos)
				}
			}
		}
		if indexed_kind := tc.non_function_index_call_kind(node) {
			tc.check_node(callee_id)
			pos := tc.call_closing_paren_pos(node)
			tc.record_error_at(.unknown_fn, 'cannot call the ${indexed_kind} of the ${tc.non_function_index_container_name(callee)}, it is not a function', id, pos)
			tc.record_error_at(.unknown_fn, 'unknown function:', id, pos)
			for i in 1 .. node.children_count {
				tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
			}
			tc.register_synth_type(id, Type(MultiReturn{
				types: []Type{}
			}))
			return
		}
		if callee.kind == .ident && callee.value !in tc.a.disabled_fns
			&& tc.source_declares_bodyless_function(callee.value)
			&& !tc.name_has_local_binding(callee.value) {
			tc.record_error_at(.unknown_fn, 'cannot call a function that does not have a body', id, node.pos)
			return
		}
		if callee.kind == .selector && callee.children_count > 0 {
			receiver_id := tc.a.child(callee, 0)
			receiver := tc.a.node(receiver_id)
			if callee.value == 'from_string' && receiver.kind == .ident
				&& !tc.ident_resolves_to_value(receiver.value)
				&& !tc.has_active_import(receiver.value)
				&& tc.static_assoc_fn_key_for_base(receiver.source_value_id(), callee.value) == none
				&& tc.resolve_enum_name(receiver.source_value_id()) == none {
				resolved_receiver_id := tc.resolve_selective_import_type_symbol_text_id(receiver.value) or {
					flat.source_type_id(receiver.value)
				}
				qname_id := tc.qualify_type_name(resolved_receiver_id)
				if qname_id in tc.structs || resolved_receiver_id in tc.structs {
					semantic_name := flat.source_type_name(if qname_id in tc.structs {
						qname_id
					} else {
						resolved_receiver_id
					})
					display_name := tc.diagnostic_qualified_name(semantic_name) or {
						semantic_name
					}
					tc.record_error_at(.unknown_type, 'expected enum, but `${display_name}` is struct', id,
						node.pos)
					tc.register_synth_type(id, Type(MultiReturn{
						types: []Type{}
					}))
					return
				}
				tc.record_error_at(.unknown_type, 'unknown enum `${receiver.value}`', id, node.pos)
				for i in 1 .. node.children_count {
					tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
				}
				return
			}
			if callee.value == 'from_string' && receiver.kind == .ident
				&& !tc.ident_resolves_to_value(receiver.value)
				&& !tc.has_active_import(receiver.value) {
				if enum_name_source_id := tc.resolve_enum_name(receiver.source_value_id()) {
					enum_name := flat.source_type_name(enum_name_source_id)

					if _ := tc.private_type_declaration(enum_name_source_id) {
						display_name := tc.diagnostic_qualified_name(enum_name) or { enum_name }
						module_name := display_name.all_before_last('.')
						tc.record_error_at(.unknown_type, 'module `${module_name}` type `${display_name}` is private',
							id, node.pos)
						tc.register_synth_type(id, Type(MultiReturn{
							types: []Type{}
						}))
						return
					}
					arg_count := node.children_count - 1
					if arg_count != 1 {
						tc.record_error_at(.call_arg_mismatch, 'expected 1 argument, but got ${arg_count}', id, node.pos)
						tc.register_synth_type(id, Type(OptionType{
							base_type: tc.intern_type_reference(Type(Enum{
								name_id: enum_name_source_id
								is_flag: enum_name_source_id in tc.flag_enums
							}))
						}))
						return
					}
					arg_id := tc.call_arg_value(tc.a.child(&node, 1))
					tc.check_node(arg_id)
					actual := tc.resolve_type(arg_id)
					if unalias_type(actual) !is String {
						tc.record_error_at(.call_arg_mismatch, 'expected `string` argument, but got `${tc.diagnostic_expr_type_name(arg_id, actual)}`', id, node.pos)
						tc.register_synth_type(id, Type(OptionType{
							base_type: tc.intern_type_reference(Type(Enum{
								name_id: enum_name_source_id
								is_flag: enum_name_source_id in tc.flag_enums
							}))
						}))
						return
					}
				}
			}
			// Without a bodyless declaration of this method name there is no such
			// method to find, so skip resolving the receiver and building its key.
			if tc.source_no_body_fns.len > 0 && callee.value in tc.source_no_body_method_names
				&& !(receiver.kind == .ident && receiver.value == 'C') {
				receiver_name := resolve_type_name_for_method(unwrap_pointer(tc.resolve_type(receiver_id)))
				method_name := '${flat.source_type_name(receiver_name)}.${callee.value}'
				if method_name in tc.source_no_body_fns && !tc.v_source_fn_has_body(method_name) {
					name_pos := tc.method_call_name_pos(node, callee)
					tc.record_error_at(.unknown_fn, 'cannot call a method that does not have a body', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
					return
				}
			}
		}
		if callee.kind == .ident && callee.value == 'main' && !tc.cur_file.ends_with('_test.v')
			&& !tc.no_main {
			// Under `-d no_main` the entry `main` is an ordinary function (emitted as
			// `main__main`), so calling it is allowed just like in test builds.
			tc.record_error_at(.call_arg_mismatch, 'the `main` function cannot be called in the program', id, node.pos)
		}
		if callee.kind == .ident && (tc.fn_has_generic_params(callee.value)
			|| tc.fn_has_generic_params(tc.qualify_fn_name(callee.value))) {
			for i in 1 .. node.children_count {
				arg_id := tc.call_arg_value(tc.a.child(&node, i))
				arg := tc.a.node(arg_id)
				if arg.kind == .none_expr {
					tc.record_error_at(.call_arg_mismatch, 'cannot use `none` as generic argument', arg_id, arg.pos)
					return
				}
			}
		}
		if callee.kind == .call {
			tc.check_node(callee_id)
		}
		if callee.kind == .index && callee.children_count > 1
			&& !tc.call_callee_indexes_container(callee) {
			mut has_unbound_generic_type_arg := false
			for i in 1 .. callee.children_count {
				type_arg_id := tc.a.child(callee, i)
				type_arg := tc.a.node(type_arg_id)
				if type_arg.kind == .ident {
					type_arg_source_id := type_arg.source_value_id()
					type_arg_shape := flat.source_type_shape(type_arg_source_id)
					if type_arg_shape.has(.option_type) || type_arg_shape.has(.result_type) {
						base_id := trimmed_source_type_id(flat.source_type_syntax(type_arg_source_id).raw_base())
						if !flat.source_type_syntax(base_id).fn_prefix() {
							tc.record_error_at(.call_arg_mismatch, 'cannot use Option type name as concrete type', type_arg_id, token.new_span(type_arg.pos.id, type_arg.pos.offset, type_arg.pos.offset + 1))
							return
						}
					}
				}
				type_name_id := tc.generic_call_type_arg_name(type_arg_id)
				type_name_syntax := flat.source_type_syntax(type_name_id)
				type_name := flat.source_type_name(type_name_id)
				if type_name_syntax.trimmed() == type_name_id && type_name_syntax.bare_generic()
					&& !tc.type_name_known(type_name_id)
					&& !tc.active_generic_param_id(type_name_id)
					&& !tc.node_has_enclosing_generic_param(type_arg_id, type_name)
					&& !tc.source_enclosing_fn_has_generic_param(type_arg_id, type_name) {
					has_unbound_generic_type_arg = true
				}
				if type_name.len > 1 && !tc.type_text_has_generic_placeholder(type_name_id) {
					if type_name_syntax.named_type() && !tc.type_name_known(type_name_id) {
						tc.record_error_at(.unknown_type, tc.unknown_type_message(type_name, type_arg_id), type_arg_id, tc.generic_type_arg_diagnostic_pos(type_arg_id))
						tc.register_synth_type(id, unknown_type('invalid generic type argument'))
						continue
					}
					before := tc.errors.len
					tc.check_type_string_for_unsupported_generics(type_name_id, type_arg_id, generic_param_id_set(tc.fn_context.generic_params))
					if tc.errors.len > before {
						tc.register_synth_type(id, unknown_type('invalid generic type argument'))
					}
				}
			}
			if has_unbound_generic_type_arg {
				generic_base := tc.a.child_node(callee, 0)
				if generic_base.kind == .ident && generic_base.value !in tc.fn_generic_params
					&& tc.qualify_fn_name(generic_base.value) !in tc.fn_generic_params
					&& generic_base.source_value_id() !in tc.type_alias_generic_params
					&& tc.qualify_type_name(generic_base.source_value_id()) !in tc.type_alias_generic_params {
					display := tc.source_text_for_node(callee_id).trim_space()
					tc.record_error_at(.unknown_fn, 'unknown function: ${display}', id, tc.method_call_name_pos(node, callee))
					tc.register_synth_type(id, unknown_type_quoting('unknown function', display))
					return
				}
				tc.record_error_at(.unsupported_generic, 'generic fn using generic types cannot be called outside of generic fn', id, node.pos)
				tc.register_synth_type(id, unknown_type('generic call with unbound type argument'))
				return
			}
		}
		if callee.kind == .ident && tc.ident_resolves_to_value(callee.value) {
			callee_type := unalias_type(tc.resolve_type(callee_id))
			if callee_type is OptionType && fn_type_from_type(callee_type.base_type) != none {
				tc.record_error_at(.call_arg_mismatch, 'type `${tc.resolve_type(callee_id).name()}` is an Option, it must be unwrapped first', id, node.pos)
				return
			}
			if callee_type is Pointer && fn_type_from_type(callee_type.base_type) != none {
				tc.record_error_at(.call_arg_mismatch, 'function pointer must be undereferenced first', id, node.pos)
				return
			}
		}
		if callee.kind == .selector {
			if callee.children_count > 0 {
				base := tc.a.child_node(callee, 0)
				if base.kind == .ident && !tc.has_active_import(base.value)
					&& !tc.ident_resolves_to_value(base.value)
					&& tc.static_assoc_fn_key_for_base(base.source_value_id(), callee.value) == none {
					base_value_id := flat.source_type_id(base.value)
					for type_name_id in [base_value_id, tc.qualify_type_name(base_value_id)] {
						key := '${flat.source_type_name(type_name_id)}.${callee.value}'
						if tc.fn_signature_known(key) && !tc.fn_key_is_static_associated(key)
							&& tc.static_assoc_type_known(type_name_id) {
							tc.record_error(.unknown_fn, 'unknown function: ${base.value}.${callee.value}', id)
							tc.register_synth_type(id, Type(MultiReturn{
								types: []Type{}
							}))
							tc.record_enclosing_print_void(id)
							return
						}
					}
				}
				if base.kind == .ident && base.value == 'C' {
					c_name := 'C.${callee.value}'
					c_name_known := if c_name in tc.fn_ret_types {
						true
					} else if c_type_id := flat.source_type_existing_id(c_name) {
						c_type_id in tc.structs
					} else {
						false
					}
					if !c_name_known {
						tc.record_error_at(.unknown_fn, 'unknown C function: `${c_name}`. `C.` calls are external C calls; declare the function with `fn ${c_name}(...)` and include/link the C header/library that provides it.', id, tc.method_call_name_pos(node, callee))
						tc.register_synth_type(id, Type(MultiReturn{
							types: []Type{}
						}))
						return
					}
				}
				if base.kind == .none_expr && callee.value == 'str' {
					if node.children_count != 1 {
						tc.record_error_at(.call_arg_mismatch, 'expected 0 arguments, but got ${node.children_count - 1}', id, node.pos)
					}
					tc.remember_resolved_call(id, 'none.str')
					tc.register_synth_type(id, builtin_string_type)
					return
				}
			}
			if wrapped_fn := tc.selector_declared_value_type_at(callee_id, *callee) {
				if wrapped_fn is OptionType && fn_type_from_type(wrapped_fn.base_type) != none {
					smart_fn := tc.smartcast_type(tc.a.child(&node, 0)) or { builtin_void_type }
					if fn_type_from_type(smart_fn) == none {
						name_pos := tc.method_call_name_pos(node, callee)
						tc.record_error_at(.call_arg_mismatch, 'Option function field must be unwrapped first', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
						return
					}
				}
			}
			if callee.children_count > 0 {
				receiver_id := tc.a.child(callee, 0)
				receiver_type := unalias_type(tc.resolve_type(receiver_id))
				if callee.value == 'str' && receiver_type is Char {
					tc.record_error_at(.call_arg_mismatch, 'calling `.str()` on type `char` is not allowed, use its address or cast it to an integer instead', id, node.pos)
					tc.register_synth_type(id, builtin_string_type)
					return
				}
				if callee.value == 'str' && receiver_type is Interface
					&& tc.interface_method_signature_key(receiver_type.source_type_id(), 'str') == none {
					name_pos := tc.method_call_name_pos(node, callee)
					tc.record_error_at(.unknown_fn, 'interface `${receiver_type.name().all_after_last('.')}` does not have a .str() method. Use typeof() instead', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
					tc.remember_resolved_call(id, '${receiver_type.name()}.str')
					tc.register_synth_type(id, builtin_string_type)
					return
				}
				if receiver_type is OptionType {
					tc.record_error_at(.call_arg_mismatch, 'Option type `${tc.wrapped_receiver_payload_diagnostic_name(receiver_type.base_type)}` cannot be called directly, you should unwrap it first', receiver_id, tc.wrapped_operand_diagnostic_pos(receiver_id))
					return
				}
				if receiver_type is ResultType {
					tc.record_unhandled_result_call(receiver_id, receiver_type)
					tc.record_error_at(.call_arg_mismatch, 'Result type cannot be called directly', receiver_id, tc.wrapped_operand_diagnostic_pos(receiver_id))
					if tc.wrapped_receiver_has_method(receiver_type.base_type, callee.value) {
						tc.record_error_at(.call_arg_mismatch, '${callee.value}() returns `!${receiver_type.base_type.name()}`, so it should have either an `or {}` block, or `!` at the end', id, tc.method_call_name_pos(node, callee))
					}
					return
				}
			}
		}
		callee_expr_id := tc.unwrap_paren_expr_id(callee_id)
		callee_expr := tc.a.node(callee_expr_id)
		if callee_expr.kind in [.fn_literal, .lambda_expr] {
			tc.check_node(callee_expr_id)
		}
		if callee.kind == .ident && (callee.value in tc.fn_ret_types
			|| tc.qualify_fn_name(callee.value) in tc.fn_ret_types) {
			if local_type := tc.non_file_scope_type(callee.value) {
				if fn_type_from_type(local_type) != none
					|| fn_type_from_type(tc.smartcast_type(callee_id) or { builtin_void_type }) != none {
					// Callable locals and parameters shadow same-named functions.
				} else {
					tc.record_error(.call_arg_mismatch, 'ambiguous call to: `${callee.value}`, may refer to fn `${callee.value}` or variable `${callee.value}`', id)
				}
			}
		}
		if callee.kind == .ident && callee.value == '__v_compile_error' {
			current_fn_id := flat.NodeId(tc.fn_context.node_id)
			if tc.valid_node_id(current_fn_id) && tc.a.node(current_fn_id).generic_params().len > 0 {
				return
			}
			raw_message := if node.children_count > 1 {
				arg := tc.a.child_node(&node, 1)
				if arg.value.len > 0 {
					arg.value
				} else {
					'compile-time error'
				}
			} else {
				'compile-time error'
			}
			message := raw_message
			if !tc.has_type_error(.compile_error, message, id) {
				tc.record_error_unfiltered(.compile_error, message, id)
			}
			return
		}
		if callee.kind == .ident && callee.value == '__v_compile_notice' {
			current_fn_id := flat.NodeId(tc.fn_context.node_id)
			if tc.valid_node_id(current_fn_id) {
				current_fn := tc.a.node(current_fn_id)
				if current_fn.generic_params().len > 0
					|| tc.specialized_generic_fns[current_fn.value]
					|| (int(current_fn_id) < tc.a.specialized_fn_nodes.len
						&& tc.a.specialized_fn_nodes[int(current_fn_id)]) {
					return
				}
			}
			message := if node.children_count > 1 {
				arg := tc.a.child_node(&node, 1)
				if arg.value.len > 0 {
					arg.value
				} else {
					'compile-time notice'
				}
			} else {
				'compile-time notice'
			}
			if !tc.has_type_notice(.compile_error, message, id) {
				tc.record_notice_at(.compile_error, message, id, node.pos)
			}
			return
		}
		if callee.kind == .ident && callee.value == '__v_compile_warn' {
			current_fn_id := flat.NodeId(tc.fn_context.node_id)
			if tc.valid_node_id(current_fn_id) {
				current_fn := tc.a.node(current_fn_id)
				if current_fn.generic_params().len > 0
					|| tc.specialized_generic_fns[current_fn.value]
					|| (int(current_fn_id) < tc.a.specialized_fn_nodes.len
						&& tc.a.specialized_fn_nodes[int(current_fn_id)]) {
					return
				}
			}
			message := if node.children_count > 1 {
				arg := tc.a.child_node(&node, 1)
				if arg.value.len > 0 {
					arg.value
				} else {
					'compile-time warning'
				}
			} else {
				'compile-time warning'
			}
			if !tc.has_type_notice(.compile_error, message, id) {
				tc.record_warning_at(.compile_error, message, id, node.pos)
			}
			return
		}
		if callee.kind == .selector && callee.value.starts_with('$') && callee.value.len > 1 {
			tc.check_dynamic_comptime_method_call(id, node, callee)
			return
		}
		if callee.kind == .selector && callee.value == '$' {
			for i in 1 .. node.children_count {
				tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
			}
			return
		}
		if callee.kind == .selector && callee.children_count > 0 {
			receiver_id := tc.a.child(callee, 0)
			receiver := tc.a.nodes[int(receiver_id)]
			c_struct_known := if receiver.kind == .ident && receiver.value == 'C' {
				if c_type_id := flat.source_type_existing_id('C.${callee.value}') {
					c_type_id in tc.structs
				} else {
					false
				}
			} else {
				false
			}
			if c_struct_known && node.children_count == 2 {
				arg_id := tc.call_arg_value(tc.a.child(&node, 1))
				if tc.expr_tail_is_nil(arg_id) && tc.node_source_starts_with(arg_id, 'unsafe') {
					name_pos := tc.method_call_name_pos(node, callee)
					tc.record_error_at(.assignment_mismatch, 'cannot cast `voidptr` to struct', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
					return
				}
			}
			receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(receiver_id))
			if receiver_type is Struct {
				candidates := tc.embedded_method_candidates(receiver_type.source_type_id(), callee.value)
				if candidates.len > 1 {
					pos := tc.method_call_name_pos(node, callee)
					tc.record_error_at(.unknown_fn, 'ambiguous method `${callee.value}`', id, pos)
					tc.record_error_at(.unknown_fn, 'unknown method or field: `${receiver_type.name()}.${callee.value}`', id, pos)
					return
				}
			}
		}
		if callee.kind == .selector && callee.value == 'free' && callee.children_count > 0 {
			receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(callee, 0)))
			receiver_name := receiver_type.name()
			if receiver_type is ArrayFixed {
				tc.record_error_at(.call_arg_mismatch, 'unknown method or field: ${receiver_name}.free()', id, tc.method_call_name_pos(node, callee))
				return
			}
		}
		if callee.kind == .selector && callee.children_count > 0
			&& callee.value in ['clear', 'delete', 'delete_last', 'insert', 'pop', 'pop_left',
				'prepend', 'reverse_in_place', 'sort', 'sort_with_compare'] {
			receiver_id := tc.a.child(callee, 0)
			receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(receiver_id))
			if receiver_type is ArrayFixed && callee.value != 'sort' {
				tc.check_builtin_array_mutable_receiver(receiver_id)
			}
		}
		if callee.kind == .selector && callee.value == 'wait' && callee.children_count > 0 {
			// Only thread handles and arrays of them have `.wait()`. On any other
			// array the call resolves silently, so report it here like V1 does.
			receiver_id := tc.a.child(callee, 0)
			raw_receiver_type := tc.resolve_type(receiver_id)
			receiver_type := unalias_and_unwrap_pointer_type(raw_receiver_type)
			receiver_name := receiver_type.name()
			if !unresolved_generic_receiver_type(receiver_type) && receiver_type is Array
				&& !tc.alias_declares_method(raw_receiver_type, 'wait') {
				elem := unalias_type(array_elem_type(receiver_type))
				is_thread_elem := elem is Struct && tc.thread_wait_return_type(elem) != none
				if elem !is Unknown && !is_thread_elem {
					tc.record_error(.unknown_fn,
						'`${receiver_name}` has no method `wait()` (only thread handles and arrays of them have)',
						receiver_id)
					tc.register_synth_type(id, Type(MultiReturn{
						types: []Type{}
					}))
					return
				}
			}
		}
		if callee.kind == .selector && callee.value == 'sort' && callee.children_count > 0 {
			receiver_id := tc.a.child(callee, 0)
			receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(receiver_id))
			if receiver_type is Array || receiver_type is ArrayFixed {
				receiver := tc.a.nodes[int(receiver_id)]
				if receiver.kind == .call {
					tc.record_error_at(.call_arg_mismatch, 'the `sort()` method can be called only on mutable receivers, but `${tc.call_display_name(receiver)}()` is a call expression', id, tc.method_call_name_pos(node, callee))
					tc.record_error(.call_arg_mismatch, 'cannot pass expression as `mut`', receiver_id)
					return
				}
				if tc.unsafe_depth == 0 && !tc.expr_is_inside_unsafe_block(id) {
					tc.check_builtin_array_mutable_receiver(receiver_id)
				}
				tc.check_array_sort_call(id, node, callee)
				return
			}
		}
		if callee.kind == .ident && callee.value in ['print', 'println', 'eprint', 'eprintln']
			&& node.children_count > 1 {
			arg_id := tc.call_arg_value(tc.a.child(&node, 1))
			arg_node := tc.a.node(arg_id)
			if arg_node.kind == .prefix && arg_node.value == '...' {
				if arg_node.children_count > 0 {
					tc.check_node(tc.a.child(arg_node, 0))
				}
				tc.record_error_at(.call_arg_mismatch, '`${callee.value}` cannot print variadic values', id, node.pos)
				return
			}
			arg_type := if arg_node.kind == .selector {
				tc.selector_type(arg_id, arg_node) or { tc.resolve_type(arg_id) }
			} else {
				tc.resolve_type(arg_id)
			}
			if arg_type is Char {
				tc.record_error_at(.call_arg_mismatch, '`${callee.value}` cannot print type `char` directly, print its address or cast it to an integer instead', id, node.pos)
				return
			}
			arg_is_void := arg_type is Void || (arg_type is MultiReturn && arg_type.types.len == 0)
			arg_is_send := arg_node.kind == .infix && arg_node.op == .arrow
			has_wrapped_receiver := tc.call_has_wrapped_receiver(arg_id)
			invalid_pointer_infix := tc.invalid_pointer_infix_print_arg(arg_id)
			invalid_index_call := tc.invalid_non_function_index_call(arg_id)
			invalid_interface_selector := tc.invalid_interface_selector_print_arg(arg_id)
			invalid_struct_selector := tc.invalid_struct_selector_print_arg(arg_id)
			invalid_unknown_method := tc.invalid_unknown_method_print_arg(arg_id)
			invalid_import_function := tc.invalid_unknown_import_function_print_arg(arg_id)
			if arg_is_void || arg_is_send || has_wrapped_receiver || invalid_pointer_infix
				|| invalid_index_call || invalid_interface_selector || invalid_struct_selector
				|| invalid_unknown_method || invalid_import_function {
				tc.check_node(arg_id)
				if tc.resolution_type_mode {
					return
				}
				if type_has_runtime_value(tc.resolve_type(arg_id)) && !invalid_pointer_infix {
					return
				}
				if !tc.expr_subtree_has_error(arg_id) || tc.a.node(arg_id).kind == .infix
					|| arg_node.kind == .defer_result || invalid_index_call
					|| invalid_interface_selector || invalid_struct_selector
					|| invalid_unknown_method || invalid_import_function || has_wrapped_receiver {
					tc.record_error(.call_arg_mismatch, '`${callee.value}` can not print void expressions', id)
				}
				return
			}
		}
	}
	if local_fn := tc.explicit_generic_local_fn_value(node) {
		for i in 1 .. node.children_count {
			tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
		}
		tc.remember_expr_type(id, local_fn.return_type)
		return
	}
	if cast_type := tc.generic_named_type_cast_call_type(node) {
		arg_id := tc.call_arg_value(tc.a.child(&node, 1))
		tc.check_node(arg_id)
		tc.remember_expr_type(id, cast_type)
		return
	}
	if tc.call_has_explicit_generic_type_args(node) {
		callee_id := tc.a.child(&node, 0)
		callee := tc.a.node(callee_id)
		base := tc.a.child_node(callee, 0)
		if target := tc.generic_call_base_name(*base) {
			if (tc.fn_generic_params[target] or { []u32{} }).len == 0 {
				tc.record_error_at(.unsupported_generic, 'a non generic function called like a generic one', callee_id, tc.explicit_generic_args_diagnostic_pos(callee_id))
				for i in 1 .. node.children_count {
					tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
				}
				if return_type := tc.fn_ret_types[target] {
					tc.remember_expr_type(id, return_type)
				}
				return
			}
		}
	}
	if !tc.resolution_type_mode && tc.call_has_explicit_generic_type_args(node)
		&& !tc.explicit_generic_call_target_is_known(node)
		&& !tc.call_generic_args_have_placeholders(node) {
		if tc.should_diagnose(id) {
			tc.record_error(.unknown_fn, 'unknown function: ${tc.call_display_name(node)}', id)
		}
		for i in 1 .. node.children_count {
			tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
		}
		return
	}
	if arg_id := tc.builtin_isreftype_call_arg(node) {
		tc.check_isreftype_arg(arg_id)
		tc.remember_expr_type(id, builtin_bool_type)
		return
	}
	if arg_id := tc.builtin_addr_call_arg(node) {
		if tc.unsafe_depth == 0 {
			tc.record_error(.call_arg_mismatch, '`__addr` must be called from an unsafe block', id)
		}
		arg_type := tc.resolve_type(arg_id)
		tc.remember_expr_type(id, Type(Pointer{
			base_type: tc.intern_type_reference(arg_type)
		}))
		return
	}
	if sum_name_source_id := tc.sum_constructor_call_name(node) {
		tc.check_sum_constructor_call(id, node, sum_name_source_id)
		return
	}
	if info0 := tc.resolve_call_info(id, node) {
		if tc.record_empty_array_generic_call_errors(node, info0) {
			return
		}
		if !info0.has_receiver && node.children_count == 1 + info0.arg_offset
			&& !tc.call_has_explicit_generic_type_args(node)
			&& tc.call_generic_params(info0.name).len > 0 {
			tc.record_error_at(.unsupported_generic, 'no argument generic function must add concrete types, e.g. foo[int]()', id, node.pos)
			tc.register_synth_type(id, unknown_type('generic call without concrete type arguments'))
			return
		}
		info := tc.specialized_plain_generic_call_info(node, info0)
		if info.is_variadic && !info.is_c_variadic {
			tc.a.nodes[int(id)].flags |= flat.node_flag_variadic_call
			callee_id := tc.a.child(&node, 0)
			if fn_type := fn_type_from_type(tc.resolve_type(callee_id)) {
				// Local function-value scope metadata is gone before the escape pass.
				tc.remember_expr_type(callee_id, Type(fn_type))
			}
		}
		tc.record_uninferred_generic_method_type(id, node, info0)
		tc.record_uninferable_generic_function_type(id, node, info0)
		tc.record_chained_bare_generic_struct_method_inference_error(id, node, info)
		if info.name.len > 0 && !is_array_dsl_call_name(info.name) {
			tc.remember_resolved_call(id, info.name)
		}
		if info.return_type !is Void && info.return_type !is Unknown {
			tc.remember_expr_type(id, info.return_type)
			if !semantic_types_equal(info0.return_type, info.return_type) {
				tc.invalidate_body_resolved_type_chain(id)
			}
		}
		tc.remember_smartcast_call_operands(node, info)
		tc.check_instantiated_comptime_method_args(id, node, info)
		if tc.valid_resolution_fast {
			tc.check_valid_call_arg_types(id, node, info)
			return
		}
		if tc.check_call_privacy(id, node, info) {
			return
		}
		callee := tc.a.child_node(node, 0)
		// The safe array.repeat wrapper resolves to its unsafe helper for reachability.
		calls_safe_array_repeat := info.name == 'array.repeat_to_depth' && callee.kind == .selector
			&& callee.value == 'repeat'
		if tc.unsafe_depth == 0 && !tc.expr_is_inside_unsafe_block(id)
			&& !tc.current_fn_declared_unsafe()
			&& !tc.node_is_in_translated_file(id)
			&& (info.is_unsafe_interface_method || tc.is_declared_unsafe_fn(info.name)
				|| tc.is_builtin_unsafe_c_call(node, info.name))
			&& info.name !in ['map.delete', 'builtin.map.delete'] && !calls_safe_array_repeat {
			if info.has_receiver && callee.kind == .selector {
				method_name := info.name.trim_string_left('main.')
				name_pos := tc.method_call_name_pos(node, callee)
				tc.record_warning_at(.call_arg_mismatch, 'method `${method_name}` must be called from an `unsafe` block', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
			} else if callee.kind == .selector && callee.children_count > 0
				&& tc.a.child_node(callee, 0).value == 'C' {
				name_pos := tc.method_call_name_pos(node, callee)
				tc.record_warning_at(.call_arg_mismatch, 'function `${tc.call_display_name(node)}` must be called from an `unsafe` block', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
			} else {
				tc.record_warning_at(.call_arg_mismatch, 'function `${tc.call_display_name(node)}` must be called from an `unsafe` block', id, node.pos)
			}
		}
		tc.check_call_deprecation(id, node, info)
		if tc.requires_lock_fns.len > 0 {
			tc.check_call_requires_lock(id, node, info)
		}
		if tc.struct_guarded_by.len > 0 {
			tc.maybe_track_mutex_lock_unlock(node, info)
		}
		tc.check_call_arg_types(id, node, info)
		tc.check_c_callback_abi_args(id, node, info)
		tc.invalidate_smartcasts_after_call(node, info)
		tc.check_os_file_raw_io_call(id, node, info)
		tc.check_generic_call_constraints(id, node, info)
		tc.check_instantiated_generic_diagnostics(id, node, info)
		$if ownership ? {
			tc.ownership_after_call(id, node, tc.builtin_copy_ownership_call_info(id, node,
				info))
		}
		return
	}
	if tc.is_unsupported_hex_call(node) {
		if tc.should_diagnose(id) {
			tc.record_error(.unknown_fn, 'unknown function: ${tc.call_display_name(node)}', id)
		}
		return
	}
	if tc.call_has_ambiguous_selective_import(node) {
		tc.record_error(.unknown_fn, 'ambiguous selective import `${tc.call_display_name(node)}`', id)
		return
	}
	if tc.record_void_receiver_method_call(id, node) {
		return
	}
	if tc.should_diagnose_unknown_call(id) && !tc.is_known_call(node)
		&& !tc.call_generic_args_have_placeholders(node) && (!tc.call_receiver_type_is_unknown(node)
		|| tc.unknown_import_function_call_parts(node) != none) {
		if !tc.record_unknown_import_function_call(id, node) {
			if tc.record_unknown_method_call(id, node) {
				return
			}
			display := tc.call_display_name(node)
			message := if tc.comptime_static_depth > 0 {
				'unknown function: ${display}'
			} else if display.len == 0 {
				'unknown function:'
			} else {
				'unknown function: ${display}'
			}
			tc.record_error(.unknown_fn, message, id)
			tc.register_synth_type(id, Type(MultiReturn{
				types: []Type{}
			}))
		}
	}
	dsl_name := tc.unresolved_array_dsl_call_name(node)
	if dsl_name.len > 0 {
		tc.push_array_dsl_scope(node, dsl_name)
	}
	for i in 1 .. node.children_count {
		tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
	}
	if dsl_name.len > 0 {
		tc.pop_scope()
	}
}

fn (tc &TypeChecker) source_file_declares_bare_fn(name string, file_id int) bool {
	return '${file_id}\x00${name}' in tc.file_bare_fn_names
}

fn (mut tc TypeChecker) check_c_va_macro_call(id flat.NodeId, node flat.Node) bool {
	name := tc.c_va_macro_call_name(node)
	if name == '' {
		return false
	}
	expected_args := if name in ['C.va_arg', 'C.va_start', 'C.va_copy'] { 2 } else { 1 }
	if int(node.children_count) != expected_args + 1 {
		message := if name == 'C.va_arg' {
			'C.va_arg expects 2 arguments, a type and va_list (e.g `C.va_arg(int, va)`)'
		} else {
			'`${name}` expects ${expected_args} argument(s)'
		}
		tc.record_error_at(.call_arg_mismatch, message, id, tc.magic_call_diagnostic_pos(node))
		tc.register_synth_type(id, builtin_void_type)
		return true
	}
	if name == 'C.va_arg' {
		type_arg_id := tc.call_arg_value(tc.a.child(&node, 1))
		type_name_source_id := tc.generic_call_type_arg_name(type_arg_id)
		target_type := tc.parse_type(type_name_source_id)
		if type_name_source_id == 0 || target_type is Unknown || type_contains_unknown(target_type) {
			tc.record_error_at(.unknown_type, 'unknown type `${flat.source_type_name(type_name_source_id)}`', type_arg_id, tc.a.node(type_arg_id).pos)
			tc.register_synth_type(id, unknown_type('unknown C.va_arg target'))
			return true
		}
		tc.check_node(tc.call_arg_value(tc.a.child(&node, 2)))
		tc.remember_resolved_call(id, name)
		tc.register_synth_type(id, target_type)
		return true
	}
	for i in 1 .. node.children_count {
		tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
	}
	tc.remember_resolved_call(id, name)
	tc.register_synth_type(id, builtin_void_type)
	return true
}

fn (tc &TypeChecker) v_source_fn_has_body(name string) bool {
	if name in tc.v_fn_semantic_names {
		return true
	}
	suffix := '.${name}'
	for candidate, _ in tc.v_fn_semantic_names {
		if candidate.ends_with(suffix) || name.ends_with('.${candidate}') {
			return true
		}
	}
	return false
}

// Lowercase C type names are parsed as calls. Resolve them after collecting
// module declarations, so the type can live in another translated file.
// translated_named_cast_call_name_id returns the spelling id of the qualified type name.
fn (tc &TypeChecker) translated_named_cast_call_name_id(id flat.NodeId, node flat.Node) ?u32 {
	if node.children_count != 2 || !tc.node_is_in_translated_file(id) {
		return none
	}
	callee := tc.a.node(tc.a.child(&node, 0))
	if callee.kind != .ident || tc.ident_resolves_to_value(callee.value) {
		return none
	}
	qualified_id := tc.qualify_type_name(callee.source_value_id())
	// Function signatures are keyed by symbol name.
	if callee.value in tc.fn_ret_types || flat.source_type_name(qualified_id) in tc.fn_ret_types {
		return none
	}
	if tc.type_aliases.contains(qualified_id) || qualified_id in tc.structs || qualified_id in tc.enum_names {
		return qualified_id
	}
	return none
}

// C declarations name their parameter and return types even when a typedef's
// representation is supplied only by its header. Keep those names without
// reading the header, so a later C.Type(value) remains a cast.
fn (mut tc TypeChecker) register_c_fn_referenced_type(typ Type) {
	match typ {
		Struct {
			if flat.source_type_query(typ.source_type_id()).has(.c_prefix) {
				tc.c_fn_referenced_types[typ.source_type_id()] = true
			}
		}
		Pointer, Alias {
			tc.register_c_fn_referenced_type(typ.base_type)
		}
		ArrayFixed {
			tc.register_c_fn_referenced_type(typ.elem_type)
		}
		FnType {
			tc.register_c_fn_referenced_type(typ.return_type)
			for param in typ.params {
				tc.register_c_fn_referenced_type(param.typ)
			}
		}
		else {}
	}
}

// c_type_cast_name_known reports whether a C call spelling names an alias or an
// opaque type referenced by a C declaration, rather than a C function.
pub fn (tc &TypeChecker) c_type_cast_name_known(name_id u32) bool {
	if flat.source_type_name(name_id) in tc.fn_ret_types {
		return false
	}
	return tc.type_aliases.contains(name_id)
		|| (name_id in tc.c_fn_referenced_types && name_id !in tc.structs)
}

fn (mut tc TypeChecker) check_c_alias_cast_call(id flat.NodeId, node flat.Node, callee flat.Node) bool {
	if callee.kind != .selector || callee.children_count == 0 || node.children_count != 2 {
		return false
	}
	base := tc.a.child_node(&callee, 0)
	if base.kind != .ident || base.value != 'C' {
		return false
	}
	type_name_id := flat.source_type_existing_id('C.${callee.value}') or { return false }
	if !tc.c_type_cast_name_known(type_name_id) {
		return false
	}
	cast_node := flat.Node{
		kind:           .cast_expr
		source_value:   type_name_id
		typ:            node.typ
		payload:        node.payload
		children_start: node.children_start + 1
		children_count: node.children_count - 1
		pos:            node.pos
		is_mut:         node.is_mut
		op:             node.op
		flags:          flat.node_flags(node.skip_ownership_drops(), false)
	}
	tc.check_cast_expr(id, cast_node)
	return true
}

fn (mut tc TypeChecker) record_void_receiver_method_call(id flat.NodeId, node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	receiver_id := tc.a.child(callee, 0)
	receiver := tc.a.node(receiver_id)
	if receiver.kind != .call || unalias_type(tc.resolve_type(receiver_id)) !is Void {
		return false
	}
	name_pos := tc.method_call_name_pos(node, callee)
	tc.record_error_severity_at(.compile_error, 'checker bug; CallExpr.receiver_type is 0 in method_call', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end), 'cgen error:')
	tc.register_synth_type(id, Type(MultiReturn{
		types: []Type{}
	}))
	return true
}

fn os_raw_io_unsupported_type_message(path string, type_name string) string {
	if path == '' {
		return 'contains non-plain-data values of type `${type_name}`'
	}
	return 'contains field `${path}` of type `${type_name}`'
}

// is_declared_unsafe_fn reports whether the resolved declaration requires `unsafe`.
pub fn (tc &TypeChecker) is_declared_unsafe_fn(name string) bool {
	if tc.unsafe_fn_bloom.excludes(name, u64(tc.unsafe_fn_modules.len)) {
		return false
	}
	modules := tc.unsafe_fn_modules[name] or { return false }
	// Bare names are shared by signature aliases from different modules. The
	// unsafe attribute belongs to the declaration selected by call resolution.
	owner_module := tc.fn_type_modules[name] or { tc.cur_module }
	return owner_module in modules
}

fn (tc &TypeChecker) is_builtin_unsafe_c_call(node flat.Node, name string) bool {
	if !name.starts_with('C.m') && !name.starts_with('C.s') {
		return false
	}
	if node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(node, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	base := tc.a.child_node(callee, 0)
	owner_module := tc.visible_c_fn_module(name) or { tc.fn_type_modules[name] or { '' } }
	return base.kind == .ident && base.value == 'C' && owner_module == 'builtin'
		&& tc.unsafe_c_fns[c_fn_module_signature_key(owner_module, name)]
}

fn (tc &TypeChecker) os_raw_io_unsupported_type(typ &Type, path string, mut checked map[u32]bool) ?string {
	original_name := typ.name()
	mut clean := *typ
	for clean is OptionType || clean is ResultType {
		clean = match clean {
			OptionType { *clean.base_type }
			ResultType { *clean.base_type }
			else { clean }
		}
	}
	clean = unalias_type(clean)
	if clean is Pointer {
		return os_raw_io_unsupported_type_message(path, original_name)
	}
	match clean {
		String, Array, Map, Channel, FnType, Interface, SumType, MultiReturn, Nil, None {
			return os_raw_io_unsupported_type_message(path, original_name)
		}
		ArrayFixed {
			if tc.os_raw_io_unsupported_type(clean.elem_type, path, mut checked) != none {
				return os_raw_io_unsupported_type_message(path, original_name)
			}
		}
		Struct {
			if checked[clean.source_type_id()] {
				return none
			}
			checked[clean.source_type_id()] = true
			for field in tc.struct_fields_for_init(clean.source_type_id()) {
				field_path := if path == '' {
					field.name
				} else {
					'${path}.${field.name}'
				}
				if reason := tc.os_raw_io_unsupported_type(field.typ, field_path, mut checked) {
					return reason
				}
			}
		}
		else {}
	}
	return none
}

fn (tc &TypeChecker) os_raw_io_call_result_pos(node flat.Node, method string) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	position := file.position(node.pos)
	line_start := file.line_start(position.line)
	mut line_end := source.index_after('\n', line_start) or { source.len }
	for line_end > line_start && source[line_end - 1] in [`\n`, `\r`] {
		line_end--
	}
	line := source[line_start..line_end]
	method_relative := line.index('.${method}') or { return node.pos }
	start := line_start + method_relative + 1
	return token.new_span(node.pos.id, start, line_end)
}

fn (mut tc TypeChecker) check_os_file_raw_io_call(id flat.NodeId, node flat.Node, info CallInfo) {
	// Every raw io method name below ends in `t` or `w`: test that byte before
	// scanning the name of every method call for the receiver.
	if !info.has_receiver || info.name.len == 0
		|| (info.name[info.name.len - 1] != `t` && info.name[info.name.len - 1] != `w`)
		|| !info.name.contains('os.File.') {
		return
	}
	method := info.name.all_after_last('.')
	if method !in ['write_struct', 'write_struct_at', 'write_raw', 'write_raw_at', 'read_struct',
		'read_struct_at', 'read_raw', 'read_raw_at'] {
		return
	}
	mut raw_type := Type(Unknown{})
	mut diagnostic_id := flat.empty_node
	mut diagnostic_pos := node.pos
	mut explicit_type_arg_id := flat.empty_node
	callee := tc.a.child_node(&node, 0)
	if callee.kind == .index && callee.children_count > 1 {
		explicit_type_arg_id = tc.a.child(callee, callee.children_count - 1)
		type_name_source_id_2 := tc.generic_call_type_arg_name(explicit_type_arg_id)
		if type_name_source_id_2 != 0 {
			raw_type = tc.parse_type(type_name_source_id_2)
		}
	}
	if method.starts_with('read_raw') {
		if raw_type is Unknown {
			result_type := unalias_type(info.return_type)
			raw_type = match result_type {
				ResultType { *result_type.base_type }
				OptionType { *result_type.base_type }
				else { *result_type }
			}
		}
		diagnostic_id = id
		diagnostic_pos = tc.os_raw_io_call_result_pos(node, method)
	} else if node.children_count > 1 + info.arg_offset {
		diagnostic_id = tc.call_arg_value(tc.a.child(&node, 1 + info.arg_offset))
		tc.check_node(diagnostic_id)
		raw_type = tc.resolve_type(diagnostic_id)
		diagnostic_pos = tc.a.node(diagnostic_id).pos
	}
	for raw_type is Pointer {
		raw_type = raw_type.base_type
	}
	if raw_type is Unknown || raw_type is Void {
		return
	}
	clean_type := unalias_type(raw_type)
	if method.contains('struct') && clean_type !is Struct {
		struct_pos := if tc.valid_node_id(explicit_type_arg_id) {
			tc.generic_type_arg_diagnostic_pos(explicit_type_arg_id)
		} else {
			diagnostic_pos
		}
		tc.record_error_at(.call_arg_mismatch, '`os.File.${method}` expects a struct type, but got `${raw_type.name()}`', diagnostic_id, struct_pos)
	}
	mut checked := map[u32]bool{}
	if reason := tc.os_raw_io_unsupported_type(raw_type, '', mut checked) {
		tc.record_error_at(.call_arg_mismatch, '`os.File.${method}` only supports plain data types; `${raw_type.name()}` ${reason}', diagnostic_id, diagnostic_pos)
	}
}

fn (tc &TypeChecker) magic_call_diagnostic_pos(node flat.Node) token.Pos {
	if node.children_count == 0 {
		return node.pos
	}
	callee_id := tc.a.child(&node, 0)
	name_pos := tc.node_value_diagnostic_pos(callee_id)
	return token.new_span(name_pos.id, name_pos.offset, node.pos.end)
}

fn (mut tc TypeChecker) check_js_call_on_non_js_backend(id flat.NodeId, node flat.Node) bool {
	source := tc.source_text_for_node(id)
	if !source.starts_with('JS.') {
		return false
	}
	open_paren := source.index_u8(`(`)
	if open_paren < 3 {
		return false
	}
	full_name := source[..open_paren]
	short_name := full_name[3..]
	params := tc.fn_param_types[full_name] or { tc.fn_param_types[short_name] or { return false } }
	actual_count := int(node.children_count) - 1
	for i in 1 .. node.children_count {
		tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
	}
	if actual_count > params.len {
		pos := token.new_span(node.pos.id, node.pos.offset + 3, node.pos.end)
		tc.record_error_at(.call_arg_mismatch, 'too many arguments in call to `${full_name}` (non-js backend: c)', id, pos)
	}
	tc.register_synth_type(id, tc.fn_ret_types[full_name] or {
		tc.fn_ret_types[short_name] or { builtin_void_type }
	})
	return true
}

fn (mut tc TypeChecker) check_call_privacy(id flat.NodeId, node flat.Node, info CallInfo) bool {
	if info.name.len == 0 {
		return false
	}
	if info.name in ['error', 'error_with_code'] {
		return false
	}
	mut declaration_name := info.name
	// private_declaration(info.name), when the receiver checks below already asked.
	mut selected_visibility := ?DeclarationVisibility(none)
	mut selected_visibility_known := false
	if info.has_receiver {
		callee := tc.a.child_node(&node, 0)
		if callee.kind == .selector && callee.children_count > 0 {
			receiver_type := tc.resolve_type(tc.a.child(callee, 0))
			mut direct_type := receiver_type
			for direct_type is Pointer {
				direct_type = direct_type.base_type
			}
			if callee.value == 'str' && direct_type is Struct {
				if visibility := tc.private_type_declaration(direct_type.source_type_id()) {
					receiver_name_id := method_type_name(direct_type)
					receiver_name := flat.source_type_name(receiver_name_id)
					mut has_direct_str := '${receiver_name}.str' in tc.fn_ret_types
					if !has_direct_str {
						has_direct_str = tc.resolve_generic_struct_method(receiver_name_id, 'str') != none
					}
					if !has_direct_str {
						type_name := tc.diagnostic_type_name(Type(direct_type))
						name_pos := tc.method_call_name_pos(node, callee)
						tc.record_error_at(.assignment_mismatch, 'cannot stringify private type `${type_name}` outside module `${visibility.module_name}` without an explicit `str()` method', id,
							token.new_span(name_pos.id, name_pos.offset, node.pos.end))
						return true
					}
				}
			}
			receiver_name_id := method_type_name(direct_type)
			receiver_name := flat.source_type_name(receiver_name_id)
			// The call usually resolved to `receiver_name.method` itself; the key
			// is spelled again only when it did not.
			mut has_direct_method := if spells_method_name(info.name, receiver_name, callee.value) {
				info.name in tc.fn_ret_types
			} else {
				'${receiver_name}.${callee.value}' in tc.fn_ret_types
			}
			selected_visibility = tc.private_declaration(info.name)
			selected_visibility_known = true
			selected_is_private := selected_visibility != none
			if !has_direct_method && !selected_is_private {
				if direct_info := tc.resolve_generic_struct_method(receiver_name_id, callee.value) {
					has_direct_method = direct_info.name == info.name
				}
			}
			if !has_direct_method && !selected_is_private
				&& !(callee.value == 'str' && direct_type is Struct) {
				if embedded_info := tc.embedded_method_call_info(receiver_name_id, callee.value) {
					declaration_name = embedded_info.name
				}
			}
		}
	}
	declaration_visibility := if selected_visibility_known && declaration_name == info.name {
		selected_visibility
	} else {
		tc.private_declaration(declaration_name)
	}
	if _ := declaration_visibility {
		callee := tc.a.child_node(&node, 0)
		if info.has_receiver && callee.kind == .selector && callee.children_count > 0 {
			receiver_id := tc.a.child(callee, 0)
			name_pos := tc.method_call_name_pos(node, callee)
			receiver_type := tc.resolve_type(receiver_id)
			mut clean_receiver_type := receiver_type
			for clean_receiver_type is Pointer {
				clean_receiver_type = clean_receiver_type.base_type
			}
			receiver_name_id := method_type_name(unalias_type(clean_receiver_type))
			receiver_module := tc.struct_module_for_type(receiver_name_id)
			if receiver_module == tc.cur_module
				|| (receiver_module in ['', 'main'] && tc.cur_module in ['', 'main']) {
				// Promoted methods remain accessible in the embedding struct's module.
				if embedded_info := tc.embedded_method_call_info(receiver_name_id, callee.value) {
					if embedded_info.name == info.name {
						return false
					}
				}
			}
			if callee.value == 'slice' && unalias_type(receiver_type) is Array {
				tc.record_error_at(.unknown_fn, '.slice() is a private method, use `x[start..end]` instead', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
				tc.register_synth_type(id, builtin_void_type)
				tc.record_enclosing_print_void(id)
				return true
			}
			name := '${receiver_type.name()}.${callee.value}'
			tc.record_error_at(.unknown_fn, 'method `${name}` is private', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
			return true
		}
		display_name := if receiver, method := flat.decode_static_type_method_name(info.name) {
			'${receiver}.${method}'
		} else {
			tc.diagnostic_qualified_name(info.name) or { info.name }
		}
		pos := if callee.kind == .selector {
			tc.method_call_name_pos(node, callee)
		} else {
			node.pos
		}
		tc.record_error_at(.unknown_fn, 'function `${display_name}` is private', id, pos)
		return true
	}
	return false
}

// spells_method_name reports whether `name` is `${receiver}.${method}`.
@[direct_array_access]
fn spells_method_name(name string, receiver string, method string) bool {
	if name.len != receiver.len + 1 + method.len || name[receiver.len] != `.` {
		return false
	}
	return string_bytes_equal_at(name, 0, receiver)
		&& string_bytes_equal_at(name, receiver.len + 1, method)
}

fn (tc &TypeChecker) non_function_index_call_kind(call flat.Node) ?string {
	if call.kind != .call || call.children_count == 0 {
		return none
	}
	callee_id := tc.a.child(&call, 0)
	callee := tc.a.node(callee_id)
	if callee.kind != .index || callee.value == 'range' || callee.children_count == 0
		|| fn_type_from_type(unalias_type(tc.resolve_type(callee_id))) != none {
		return none
	}
	base_type := unalias_type(tc.resolve_type(tc.a.child(callee, 0)))
	if base_type is Map {
		return 'value'
	}
	if base_type is Array || base_type is ArrayFixed {
		return 'element'
	}
	return none
}

fn (tc &TypeChecker) non_function_index_container_name(index flat.Node) string {
	if index.children_count == 0 {
		return 'container'
	}
	base_type := unalias_type(tc.resolve_type(tc.a.child(&index, 0)))
	return if base_type is Map { 'map' } else { 'array' }
}

fn (tc &TypeChecker) invalid_non_function_index_call(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	return tc.non_function_index_call_kind(*tc.a.node(id)) != none
}

fn (tc &TypeChecker) call_closing_paren_pos(node flat.Node) token.Pos {
	if !node.pos.is_valid() || node.pos.end <= node.pos.offset {
		return node.pos
	}
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	end := int_min(node.pos.end, source.len)
	if end > node.pos.offset && source[end - 1] == `)` {
		return token.new_span(node.pos.id, end - 1, end)
	}
	return node.pos
}

fn (tc &TypeChecker) call_generic_params(name string) []u32 {
	qualified := tc.qualify_fn_name(name)
	if params := tc.declared_fn_generic_params(qualified) {
		return params
	}
	if qualified != name && tc.fn_signature_known(qualified) {
		return []u32{}
	}
	return tc.declared_fn_generic_params(name) or { []u32{} }
}

fn (mut tc TypeChecker) record_chained_bare_generic_struct_method_inference_error(id flat.NodeId, node flat.Node, info CallInfo) {
	if !info.has_receiver || node.children_count == 0 {
		return
	}
	mut callee := tc.a.child_node(&node, 0)
	if callee.kind == .index && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind != .selector || callee.children_count == 0 {
		return
	}
	receiver := tc.a.child_node(callee, 0)
	if receiver.kind != .struct_init || flat.source_type_syntax(receiver.source_value_id()).application_valid() {
		return
	}
	base_id := trimmed_source_type_id(receiver.source_value_id())
	qualified := tc.qualify_type_name(base_id)
	struct_params := tc.struct_generic_params[base_id] or {
		tc.struct_generic_params[qualified] or { return }
	}
	if struct_params.len == 0 {
		return
	}
	inferred := tc.infer_generic_struct_init_param_texts(*receiver, base_id, struct_params)
	mut missing := u32(0)
	for param in struct_params {
		arg_source_id_2 := inferred[param] or {
			missing = param
			break
		}

		if tc.type_text_has_generic_placeholder(arg_source_id_2) {
			missing = param
			break
		}
	}
	if missing == 0 {
		return
	}
	name_pos := tc.method_call_name_pos(node, callee)
	tc.record_error_at(.unsupported_generic, 'could not infer generic type `${flat.source_type_name(missing)}` in call to `${callee.value}`', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
}

fn (mut tc TypeChecker) check_generic_fn_chained_bare_struct_method_inference(node flat.Node) {
	mut stack := []flat.NodeId{}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.a.node(child_id).kind != .param {
			stack << child_id
		}
	}
	for stack.len > 0 {
		id := stack.pop()
		child := tc.a.node(id)
		if child.kind in [.fn_decl, .fn_literal] {
			continue
		}
		if child.kind == .call && tc.chained_bare_struct_call_uses_open_param(child) {
			tc.record_chained_bare_generic_struct_method_inference_error(id, child, CallInfo{
				has_receiver: true
			})
		}
		for i in 0 .. child.children_count {
			stack << tc.a.child(child, i)
		}
	}
}

fn (tc &TypeChecker) chained_bare_struct_call_uses_open_param(call flat.Node) bool {
	if call.children_count == 0 {
		return false
	}
	mut callee := tc.a.child_node(&call, 0)
	if callee.kind == .index && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	receiver := tc.a.child_node(callee, 0)
	if receiver.kind != .struct_init || flat.source_type_syntax(receiver.source_value_id()).application_valid() {
		return false
	}
	base_id := trimmed_source_type_id(receiver.source_value_id())
	mut known_method := false
	for method_key in tc.generic_receiver_method_index[callee.value] or { return false } {
		method_receiver := flat.source_type_syntax(flat.source_type_id(method_key)).qualifier()
		method_syntax := flat.source_type_syntax(method_receiver)
		if method_syntax.application_valid() && tc.generic_type_base_matches(method_syntax.application_base(), base_id) {
			known_method = true
			break
		}
	}
	if !known_method {
		return false
	}
	mut stack := []flat.NodeId{}
	for i in 0 .. receiver.children_count {
		stack << tc.a.child(receiver, i)
	}
	for stack.len > 0 {
		id := stack.pop()
		child := tc.a.node(id)
		if child.kind == .ident {
			if type_text_source_id := tc.current_fn_param_type_text(child.value) {
				symbols := flat.source_type_syntax(type_text_source_id).symbols()
				if tc.fn_context.generic_params.any(it in symbols) {
					return true
				}
			}
		}
		for i in 0 .. child.children_count {
			stack << tc.a.child(child, i)
		}
	}
	return false
}

// record_uninferable_generic_function_type rejects parameters with no inference
// source. Return types and constraints can bind parameters during transformation.
fn (mut tc TypeChecker) record_uninferable_generic_function_type(id flat.NodeId, node flat.Node, info CallInfo) {
	if info.has_receiver || tc.call_has_explicit_generic_args(node) || node.children_count == 0 {
		return
	}
	generic_params := tc.fn_generic_params[info.name] or { return }
	if generic_params.len == 0 {
		return
	}
	param_texts := tc.fn_param_type_texts.type_ids(info.name) or { return }
	return_text := tc.fn_ret_type_texts.type_id(info.name) or { u32(0) }
	for param in generic_params {
		if param in flat.source_type_syntax(return_text).symbols()
			|| param_texts.any(param in flat.source_type_syntax(it).symbols())
			|| (info.is_variadic && param_texts.len > 0
				&& param in flat.source_type_syntax(generic_variadic_elem_param_text(param_texts.last())).symbols()) {
			continue
		}
		decl_module := tc.fn_type_modules[info.name] or { tc.cur_module }
		if decl := tc.visible_mutation_fn_decl(info.name, decl_module) {
			constraints := tc.a.node(flat.NodeId(decl.idx)).generic_constraint_ids()
			if constraints.any(param in flat.source_type_syntax(it).symbols()) {
				continue
			}
		}
		callee := tc.a.child_node(&node, 0)
		if callee.kind !in [.ident, .selector] {
			return
		}
		name_pos := if callee.kind == .selector {
			tc.method_call_name_pos(node, callee)
		} else {
			callee.pos
		}
		tc.record_error_at(.unsupported_generic, 'could not infer generic type `${flat.source_type_name(param)}` in call to `${info.name}`', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
		return
	}
}

fn (mut tc TypeChecker) record_uninferred_generic_method_type(id flat.NodeId, node flat.Node, info CallInfo) {
	if !info.has_receiver || tc.call_has_explicit_generic_args(node) || node.children_count == 0 {
		return
	}
	generic_params := tc.fn_generic_params[info.name] or { return }
	param_texts := tc.fn_param_type_texts.type_ids(info.name) or { return }
	if generic_params.len == 0 {
		return
	}
	saved_generic_decl_file := tc.generic_decl_file
	tc.generic_decl_file = tc.fn_type_files[info.name] or { '' }
	defer {
		tc.generic_decl_file = saved_generic_decl_file
	}
	mut inferred := map[u32]u32{}
	mut inferred_types := map[u32]Type{}
	mut first_param_idx := 0
	mut receiver_unresolved := false
	mut callee := tc.a.child_node(&node, 0)
	if callee.kind == .index && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind == .selector && callee.children_count > 0 && param_texts.len > 0 {
		receiver_id := tc.a.child(callee, 0)
		mut receiver_type := tc.resolve_generic_call_arg_type(receiver_id)
		if type_contains_unknown(receiver_type) {
			// A nested receiver can be visited before its selector has recorded a
			// contextual type. Give it a chance to resolve, but do not diagnose failed
			// generic inference solely from a still-pending receiver.
			tc.check_node(receiver_id)
			receiver_type = tc.resolve_type(receiver_id)
		}
		if type_contains_unknown(receiver_type) {
			receiver_unresolved = true
		} else {
			// A method promoted from an embedded struct takes the type arguments of
			// that struct: `h.own()` on a struct that embeds `Holder[int]`.
			if owner_source_id := tc.promoted_method_owner(receiver_type, callee.value) {
				receiver_type = tc.parse_type(owner_source_id)
			}
			tc.infer_generic_type_text_from_type(param_texts[0], receiver_type, generic_params, mut inferred)
			tc.infer_generic_type_value_from_type(param_texts[0], receiver_type, generic_params, mut inferred_types)
		}
		first_param_idx = 1
	}
	for param_idx in first_param_idx .. param_texts.len {
		arg_idx := param_idx - first_param_idx + 1 + info.arg_offset
		if arg_idx >= node.children_count {
			break
		}
		raw_arg := tc.a.child_node(&node, arg_idx)
		arg_id := tc.call_arg_value(tc.a.child(&node, arg_idx))
		arg_node := tc.a.node(arg_id)
		mut actual := tc.short_struct_call_arg_type(raw_arg) or {
			tc.resolve_generic_call_arg_type(arg_id)
		}
		if arg_node.kind == .lambda_expr && param_idx < info.params.len {
			actual = tc.contextual_generic_lambda_type(arg_id, info.params[param_idx], generic_params, inferred_types) or { actual }
		}
		if raw_arg.kind == .field_init {
			param_syntax := flat.source_type_syntax(param_texts[param_idx])
			if param_syntax.application_valid() {
				if field_text_source_id := tc.field_init_struct_field_type(param_syntax.application_base(), param_texts[param_idx], raw_arg.value) {
					tc.infer_generic_type_text_from_type(field_text_source_id, actual, generic_params, mut inferred)
					tc.infer_generic_type_value_from_type(field_text_source_id, actual, generic_params, mut inferred_types)
				}
				continue
			}
		}
		tc.infer_generic_type_text_from_type(param_texts[param_idx], actual, generic_params, mut inferred)
		tc.infer_generic_type_value_from_type(param_texts[param_idx], actual, generic_params, mut inferred_types)
	}
	// A type parameter that only the constraint of another one names, `T` of
	// `[C Container[T], T Named]`, from the type bound to that one, as in a call
	// of a function (see generic_compile_error_instantiation).
	if generic_params.any(it !in inferred) {
		decl_module := tc.fn_type_modules[info.name] or { tc.cur_module }
		if decl := tc.visible_mutation_fn_decl(info.name, decl_module) {
			tc.infer_type_params_from_constraints(tc.a.node(flat.NodeId(decl.idx)), mut inferred)
		}
	}
	// The type parameters of the function being checked are bound. So are those
	// that a check of its body gives the types of their constraints (see
	// check_generic_fn_body_as): the type there may still name one of them, as
	// `Comparable[U]` names `U`, and it is `U`'s, as in a call of a function.
	mut bound := tc.fn_context.generic_params.clone()
	for name, _ in tc.type_param_texts {
		if name !in bound {
			bound << name
		}
	}
	mut missing := u32(0)
	for param in generic_params {
		arg_source_id_3 := inferred[param] or {
			if param in tc.fn_context.generic_params && param_texts.len > 0
				&& type_id_mentions_any_generic_param(param_texts[0], [param]) {
				continue
			}
			missing = param
			break
		}

		if tc.type_text_has_unbound_generic_placeholder_ids(arg_source_id_3, bound) {
			missing = param
			break
		}
	}
	if missing == 0 || callee.kind != .selector || receiver_unresolved {
		return
	}
	name_pos := tc.method_call_name_pos(node, callee)
	tc.record_error_at(.unsupported_generic, 'could not infer generic type `${flat.source_type_name(missing)}` in call to `${callee.value}`', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
}

fn (mut tc TypeChecker) record_empty_array_generic_call_errors(node flat.Node, info CallInfo) bool {
	// Most calls cannot produce this diagnostic. Avoid resolving their generic
	// declarations unless an argument is actually an untyped empty array.
	mut has_empty_array := false
	for i in 1 .. node.children_count {
		arg_id := tc.call_arg_value(tc.a.child(&node, i))
		arg := tc.a.node(arg_id)
		if arg.kind == .array_literal && arg.children_count == 0 && arg.typ == 0 {
			has_empty_array = true
			break
		}
	}
	if !has_empty_array {
		return false
	}
	if tc.call_has_explicit_generic_type_args(node) {
		return false
	}
	mut generic_params := tc.fn_generic_params[info.name] or { []u32{} }
	if generic_params.len == 0 {
		canonical := tc.canonical_symbol(info.name)
		generic_params = tc.fn_generic_params[canonical] or { []u32{} }
	}
	if generic_params.len == 0 {
		decl_module := tc.fn_type_modules[info.name] or { tc.cur_module }
		if decl := tc.visible_mutation_fn_decl(info.name, decl_module) {
			generic_params = tc.infer_decl_generic_param_ids(tc.a.node(flat.NodeId(decl.idx)))
		}
	}
	if generic_params.len == 0 {
		return false
	}
	mut found := false
	for i in 1 .. node.children_count {
		arg_id := tc.call_arg_value(tc.a.child(&node, i))
		arg := tc.a.node(arg_id)
		if arg.kind == .array_literal && arg.children_count == 0 && arg.typ == 0 {
			param_idx := i - 1 - info.arg_offset + (if info.has_receiver { 1 } else { 0 })
			if param_idx >= 0 && param_idx < info.params.len
				&& !generic_semantic_type_has_placeholder(info.params[param_idx])
				&& !type_contains_unknown(info.params[param_idx]) {
				continue
			}
			tc.record_error_at(.call_arg_mismatch, 'cannot use empty array as generic argument', arg_id, arg.pos)
			found = true
		}
	}
	return found
}

fn (mut tc TypeChecker) remember_nongeneric_call(call flat.Node, info CallInfo) {
	tc.nongeneric_call_start = call.children_start
	tc.nongeneric_call_name = info.name
	tc.nongeneric_call_module = tc.cur_module
}

struct GenericCompileErrorInstantiation {
	decl_id        flat.NodeId
	decl_file      string
	generic_params []u32
	concrete_args  flat.TypeTextList
	symbol_types   flat.TypeTextBindings
}

struct InstantiatedCompileWarning {
	message   string
	node      flat.NodeId
	pos       token.Pos
	is_notice bool
}

// Reuse the immutable binding while the walks leave diagnostics unchanged.
// An error can affect resolution of invalid expressions, so retain fresh
// instantiation queries for the remaining walks after one is reported.
fn (mut tc TypeChecker) check_instantiated_generic_diagnostics(call_id flat.NodeId, call flat.Node, info CallInfo) {
	instantiation := tc.generic_compile_error_instantiation(call, info) or { return }
	error_count := tc.errors.len
	tc.check_instantiated_generic_as_casts(info, instantiation)
	if tc.errors.len != error_count {
		tc.check_instantiated_generic_diagnostics_after_error(call_id, call, info, 1)
		return
	}
	tc.check_instantiated_generic_noinit_structs(call_id, info, instantiation)
	if tc.errors.len != error_count {
		tc.check_instantiated_generic_diagnostics_after_error(call_id, call, info, 2)
		return
	}
	tc.check_instantiated_generic_ordering_ops(call, info, instantiation)
	if tc.errors.len != error_count {
		tc.check_instantiated_generic_diagnostics_after_error(call_id, call, info, 3)
		return
	}
	tc.check_instantiated_generic_compile_errors(call_id, call, instantiation)
	if tc.errors.len != error_count {
		tc.check_instantiated_generic_diagnostics_after_error(call_id, call, info, 4)
		return
	}
	tc.check_instantiated_generic_compile_warnings(instantiation)
}

fn (mut tc TypeChecker) check_instantiated_generic_diagnostics_after_error(call_id flat.NodeId, call flat.Node, info CallInfo, first int) {
	for index in first .. 5 {
		instantiation := tc.generic_compile_error_instantiation(call, info) or { continue }
		match index {
			1 { tc.check_instantiated_generic_noinit_structs(call_id, info, instantiation) }
			2 { tc.check_instantiated_generic_ordering_ops(call, info, instantiation) }
			3 { tc.check_instantiated_generic_compile_errors(call_id, call, instantiation) }
			4 { tc.check_instantiated_generic_compile_warnings(instantiation) }
			else {}
		}
	}
}

fn (mut tc TypeChecker) check_instantiated_generic_compile_errors(call_id flat.NodeId, call flat.Node, instantiation GenericCompileErrorInstantiation) {
	mut messages := []string{}
	tc.collect_instantiated_compile_errors(instantiation.decl_id, instantiation, mut messages)
	for message in messages {
		if !tc.has_type_error(.compile_error, message, call_id) {
			tc.record_error_at(.compile_error, message, call_id, call.pos)
		}
	}
}

fn (mut tc TypeChecker) check_instantiated_generic_compile_warnings(instantiation GenericCompileErrorInstantiation) {
	mut warnings := []InstantiatedCompileWarning{}
	tc.collect_instantiated_compile_warnings(instantiation.decl_id, instantiation, mut warnings)
	for warning in warnings {
		if !tc.has_type_notice(.compile_error, warning.message, warning.node) {
			if warning.is_notice {
				tc.record_notice_at(.compile_error, warning.message, warning.node, warning.pos)
			} else {
				tc.record_warning_at(.compile_error, warning.message, warning.node, warning.pos)
			}
		}
	}
}

@[inline]
fn (mut tc TypeChecker) generic_compile_error_instantiation(call flat.Node, info CallInfo) ?GenericCompileErrorInstantiation {
	if call.children_count == 0 {
		return none
	}
	// check_call asks three times for each call; a callee that is no generic
	// function stays one for the same call, name and module.
	if tc.nongeneric_call_start == call.children_start
		&& tc.nongeneric_call_name.str == info.name.str
		&& tc.nongeneric_call_name.len == info.name.len
		&& tc.nongeneric_call_module.str == tc.cur_module.str
		&& tc.nongeneric_call_module.len == tc.cur_module.len {
		return none
	}
	return tc.resolve_generic_compile_error_instantiation(call, info)
}

fn (mut tc TypeChecker) resolve_generic_compile_error_instantiation(call flat.Node, info CallInfo) ?GenericCompileErrorInstantiation {
	decl_module := tc.fn_type_modules[info.name] or { tc.cur_module }
	decl := tc.visible_mutation_fn_decl(info.name, decl_module) or {
		tc.remember_nongeneric_call(call, info)
		return none
	}
	decl_id := flat.NodeId(decl.idx)
	fn_node := tc.a.node(decl_id)
	generic_params := tc.declared_fn_generic_params(info.name) or {
		tc.enclosing_generic_params_by_node[decl.idx] or {
			tc.infer_decl_generic_param_ids(fn_node)
		}
	}
	if generic_params.len == 0 {
		tc.remember_nongeneric_call(call, info)
		return none
	}
	saved_generic_decl_file := tc.generic_decl_file
	tc.generic_decl_file = tc.fn_type_files[info.name] or { '' }
	defer {
		tc.generic_decl_file = saved_generic_decl_file
	}
	mut concrete_args := []u32{}
	callee := tc.a.child_node(&call, 0)
	if callee.kind == .index {
		type_args := tc.generic_call_type_arg_names(callee)
		if type_args.len != generic_params.len {
			return none
		}
		for type_arg_id in type_args {
			// A forwarded explicit argument can name a type parameter of this
			// instance, including inside a container such as `[]A`.
			concrete := if tc.type_param_texts.len > 0 {
				subst_generic_text(type_arg_id, tc.type_param_texts.values(),
					tc.type_param_texts.keys())
			} else {
				type_arg_id
			}
			concrete_args << tc.explicit_generic_concrete_arg_text(concrete)
		}
	}
	mut inferred := map[u32]u32{}
	// The symbols of comptime conditions are source names: the type parameters
	// and the parameters of the function.
	mut symbol_types := map[string]u32{}
	if concrete_args.len == generic_params.len {
		for i, param in generic_params {
			inferred[param] = concrete_args[i]
			symbol_types[flat.source_type_name(param)] = concrete_args[i]
		}
	}
	mut arg_index := 1 + info.arg_offset
	mut source_param_index := 0
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(fn_node, i)
		if param.kind != .param {
			continue
		}
		if info.has_receiver && source_param_index == 0 {
			if receiver_id := tc.generic_method_call_receiver_id(call) {
				actual := tc.resolve_type(receiver_id)
				tc.infer_generic_type_text_from_type(param.typ, actual, generic_params, mut inferred)
				if param.value.len > 0 {
					symbol_types[param.value] = tc.generic_diagnostic_symbol_type(actual.source_type_id())
				}
			}
			source_param_index++
			continue
		}
		if arg_index >= call.children_count {
			break
		}
		arg_id := tc.call_arg_value(tc.a.child(&call, arg_index))
		actual := tc.resolve_type(arg_id)
		tc.infer_generic_type_text_from_type(param.typ, actual, generic_params, mut inferred)
		if param.value.len > 0 {
			symbol_types[param.value] = tc.generic_diagnostic_symbol_type(actual.source_type_id())
		}
		arg_index++
		source_param_index++
	}
	if concrete_args.len == 0 {
		// A type parameter that only the constraint of another one names, `T` of
		// `[C Container[T], T Named]`, from the type bound to that one.
		tc.infer_type_params_from_constraints(*fn_node, mut inferred)
		for param in generic_params {
			arg_source_id := inferred[param] or { return none }

			concrete_args << arg_source_id
			symbol_types[flat.source_type_name(param)] = tc.generic_diagnostic_symbol_type(arg_source_id)
		}
	}
	return GenericCompileErrorInstantiation{
		decl_id:        decl_id
		decl_file:      tc.generic_decl_file
		generic_params: generic_params
		concrete_args:  flat.TypeTextList{ ids: concrete_args.clone() }
		symbol_types:   flat.TypeTextBindings{ ids: symbol_types }
	}
}

fn (tc &TypeChecker) generic_diagnostic_symbol_type(source_id u32) u32 {
	if context_independent_type(source_id) {
		return source_id
	}
	// Inferred names are canonical, but a bare program-owned type still needs
	// `main.` before the condition is resolved in the generic declaration.
	return tc.type_parse_view_in_file('').explicit_generic_concrete_arg_text(source_id)
}

fn (tc &TypeChecker) generic_method_call_receiver_id(call flat.Node) ?flat.NodeId {
	if call.children_count == 0 {
		return none
	}
	mut callee := tc.a.child_node(&call, 0)
	if callee.kind == .index && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind != .selector || callee.children_count == 0 {
		return none
	}
	return tc.a.child(callee, 0)
}

fn (tc &TypeChecker) instantiated_compile_warning_message(id flat.NodeId, instantiation GenericCompileErrorInstantiation) string {
	node := tc.a.node(id)
	mut message := 'compile-time warning'
	source := tc.source_text_for_node(id)
	mut quote_start := source.index_u8(`'`)
	double_quote_start := source.index_u8(`"`)
	if quote_start < 0 || (double_quote_start >= 0 && double_quote_start < quote_start) {
		quote_start = double_quote_start
	}
	if quote_start >= 0 && quote_start + 1 < source.len {
		quote := source[quote_start]
		quote_end := source[quote_start + 1..].last_index_u8(quote)
		if quote_end >= 0 {
			message = source[quote_start + 1..quote_start + 1 + quote_end]
		}
	} else if node.children_count > 1 {
		arg := tc.a.child_node(node, 1)
		if arg.value.len > 0 {
			message = arg.value
		}
	}
	for i, param_id in instantiation.generic_params {
		if i >= instantiation.concrete_args.ids.len {
			break
		}
		// The message is source text that spells the type parameter.
		param := flat.source_type_name(param_id)
		concrete := instantiation.concrete_args.at(i)
		message = message.replace(r'${' + param + '.name}', concrete)
		if idx := legacy_comptime_type_index(instantiation.concrete_args.ids[i]) {
			message = message.replace(r'${' + param + '.idx}', idx.str())
		}
	}
	return message
}

const legacy_comptime_source_type_array = flat.source_type_id('array')
const legacy_comptime_source_type_map = flat.source_type_id('map')
const legacy_comptime_source_type_chan = flat.source_type_id('chan')
const legacy_comptime_source_type_any = flat.source_type_id('any')
const legacy_comptime_source_type_thread = flat.source_type_id('thread')
const legacy_comptime_source_type_error = flat.source_type_id('error')

fn legacy_comptime_type_index(type_id u32) ?int {
	mut clean := trimmed_source_type_id(type_id)
	for marker in [flat.SourceTypeShape.pointer, .option_type, .result_type] {
		for flat.source_type_shape(clean).has(marker) {
			clean = flat.source_type_syntax(clean).raw_base()
		}
	}
	return match clean {
		flat.source_type_void { 1 }
		flat.source_type_voidptr { 2 }
		flat.source_type_byteptr { 3 }
		flat.source_type_charptr { 4 }
		flat.source_type_i8 { 5 }
		flat.source_type_i16 { 6 }
		flat.source_type_i32 { 7 }
		flat.source_type_int { 8 }
		flat.source_type_i64 { 9 }
		flat.source_type_isize { 10 }
		flat.source_type_u8 { 11 }
		flat.source_type_u16 { 12 }
		flat.source_type_u32 { 13 }
		flat.source_type_u64 { 14 }
		flat.source_type_uint { 15 }
		flat.source_type_f32 { 16 }
		flat.source_type_f64 { 17 }
		flat.source_type_char { 18 }
		flat.source_type_bool { 19 }
		flat.source_type_none { 20 }
		flat.source_type_string { 21 }
		flat.source_type_rune { 22 }
		legacy_comptime_source_type_array { 23 }
		legacy_comptime_source_type_map { 24 }
		legacy_comptime_source_type_chan { 25 }
		legacy_comptime_source_type_any { 26 }
		legacy_comptime_source_type_thread { 29 }
		legacy_comptime_source_type_error { 30 }
		flat.source_type_nil { 31 }
		else { none }
	}
}

fn (mut tc TypeChecker) collect_instantiated_compile_warnings(id flat.NodeId, instantiation GenericCompileErrorInstantiation, mut warnings []InstantiatedCompileWarning) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind == .comptime_if {
		substituted := substitute_comptime_condition_symbols(node.value, instantiation.symbol_types)
		declaration := tc.type_parse_view_in_file(instantiation.decl_file)
		take_then := declaration.comptime_type_condition_value(substituted) or { return }
		branch_index := if take_then { 0 } else { 1 }
		if branch_index < node.children_count {
			tc.collect_instantiated_compile_warnings(tc.a.child(node, branch_index), instantiation, mut warnings)
		}
		return
	}
	if node.kind == .call && node.children_count > 0 {
		callee := tc.a.child_node(node, 0)
		if callee.kind == .ident && callee.value in ['__v_compile_warn', '__v_compile_notice'] {
			message := tc.instantiated_compile_warning_message(id, instantiation)
			if !warnings.any(it.node == id && it.message == message) {
				warnings << InstantiatedCompileWarning{
					message:   message
					node:      id
					pos:       node.pos
					is_notice: callee.value == '__v_compile_notice'
				}
			}
			return
		}
	}
	if node.kind in [.fn_literal, .lambda_expr] && id != instantiation.decl_id {
		return
	}
	for i in 0 .. node.children_count {
		tc.collect_instantiated_compile_warnings(tc.a.child(node, i), instantiation, mut warnings)
	}
}

fn (mut tc TypeChecker) collect_instantiated_compile_errors(id flat.NodeId, instantiation GenericCompileErrorInstantiation, mut messages []string) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind == .comptime_if {
		substituted := substitute_comptime_condition_symbols(node.value, instantiation.symbol_types)
		declaration := tc.type_parse_view_in_file(instantiation.decl_file)
		take_then := declaration.comptime_type_condition_value(substituted) or { return }
		branch_index := if take_then { 0 } else { 1 }
		if branch_index < node.children_count {
			tc.collect_instantiated_compile_errors(tc.a.child(node, branch_index), instantiation, mut messages)
		}
		return
	}
	if node.kind == .call && node.children_count > 0 {
		callee := tc.a.child_node(node, 0)
		if callee.kind == .ident && callee.value == '__v_compile_error' {
			message := if node.children_count > 1 {
				arg := tc.a.child_node(node, 1)
				if arg.value.len > 0 {
					arg.value
				} else {
					'compile-time error'
				}
			} else {
				'compile-time error'
			}
			if message !in messages {
				messages << message
			}
			return
		}
	}
	if node.kind in [.fn_literal, .lambda_expr] && id != instantiation.decl_id {
		return
	}
	for i in 0 .. node.children_count {
		tc.collect_instantiated_compile_errors(tc.a.child(node, i), instantiation, mut messages)
	}
}

fn substitute_comptime_condition_symbols(condition string, symbols flat.TypeTextBindings) string {
	if symbols.ids.len == 0 {
		return condition
	}
	mut out := strings.new_builder(condition.len + 16)
	mut i := 0
	for i < condition.len {
		if condition[i].is_alnum() || condition[i] == `_` {
			mut end := i + 1
			for end < condition.len && (condition[end].is_alnum() || condition[end] == `_`) {
				end++
			}
			token_text := condition[i..end]
			out.write_string(symbols.get(token_text) or { token_text })
			i = end
			continue
		}
		out.write_u8(condition[i])
		i++
	}
	return out.str()
}

fn (tc &TypeChecker) instantiated_generic_decl_expr_type(id flat.NodeId, decl flat.Node, info CallInfo, instantiation GenericCompileErrorInstantiation) Type {
	node := tc.a.node(id)
	if node.kind == .ident {
		for i in 0 .. decl.children_count {
			param := tc.a.child_node(&decl, i)
			if param.kind == .param && param.value == node.value {
				type_id := subst_generic_text(param.typ, instantiation.concrete_args.ids, instantiation.generic_params)
				return tc.parse_fn_signature_type(info.name, type_id)
			}
		}
	}
	return tc.substitute_generic_type(tc.resolve_type(id), instantiation.concrete_args.ids, instantiation.generic_params)
}

fn (mut tc TypeChecker) check_instantiated_generic_as_casts(info CallInfo, instantiation GenericCompileErrorInstantiation) {
	fn_node := tc.a.node(instantiation.decl_id)
	mut stack := []flat.NodeId{}
	for i in 0 .. fn_node.children_count {
		stack << tc.a.child(fn_node, i)
	}
	for stack.len > 0 {
		node_id := stack.pop()
		node := tc.a.node(node_id)
		if node.kind == .as_expr && node.children_count > 0 {
			target_text_id := subst_generic_text(node.source_value_id(), instantiation.concrete_args.ids, instantiation.generic_params)
			if target_text_id != node.source_value_id() {
				child_id := tc.a.child(node, 0)
				source := unalias_type(tc.instantiated_generic_decl_expr_type(child_id, fn_node, info, instantiation))
				target := unalias_type(tc.parse_type(target_text_id))
				if source is SumType && target !is Unknown && target.source_type_id() != source.source_type_id()
					&& tc.sum_variant_type_for_pattern(source.source_type_id(), target.source_type_id()) == none {
					message := 'cannot cast `${source.name()}` to `${target.name()}`'
					if !tc.has_type_error(.assignment_mismatch, message, node_id) {
						tc.record_error_at(.assignment_mismatch, message, node_id, tc.as_operator_pos(node_id, node, child_id))
					}
				}
			}
		}
		if node.kind in [.fn_literal, .lambda_expr] {
			continue
		}
		for i in 0 .. node.children_count {
			stack << tc.a.child(node, i)
		}
	}
}

fn (mut tc TypeChecker) check_instantiated_generic_noinit_structs(call_id flat.NodeId, info CallInfo, instantiation GenericCompileErrorInstantiation) {
	fn_node := tc.a.node(instantiation.decl_id)
	mut declaration_module := tc.fn_type_modules[info.name] or { '' }
	if declaration_module.len == 0 {
		if source_file := tc.a.source_files[fn_node.pos.id] {
			declaration_module = tc.file_modules[source_file.name] or { '' }
		}
	}
	mut stack := []flat.NodeId{}
	for i in 0 .. fn_node.children_count {
		stack << tc.a.child(fn_node, i)
	}
	for stack.len > 0 {
		node_id := stack.pop()
		node := tc.a.node(node_id)
		if node.kind in [.fn_literal, .lambda_expr] {
			continue
		}
		if node.kind == .struct_init {
			raw_type_id := node.source_value_id()
			type_text_id := subst_generic_text(raw_type_id, instantiation.concrete_args.ids, instantiation.generic_params)
			if type_text_id == raw_type_id {
				continue
			}
			typ := tc.parse_type(type_text_id)
			type_module := tc.struct_module_for_type(typ.source_type_id())
			if struct_type_from_type(typ) != none && type_module != declaration_module
				&& tc.type_has_declaration_attribute(typ, 'noinit') {
				display_name := tc.diagnostic_type_name(typ)
				message := 'struct `${display_name}` is declared with a `@[noinit]` attribute, so it cannot be initialized with `${display_name}{}`'
				if !tc.has_type_error(.assignment_mismatch, message, node_id) {
					tc.record_ordered_error_at(.assignment_mismatch, message, node_id, node.pos,
						int(call_id) + 1)
				}
			}
		}
		for i in 0 .. node.children_count {
			stack << tc.a.child(node, i)
		}
	}
}

fn (mut tc TypeChecker) check_instantiated_generic_ordering_ops(call flat.Node, info CallInfo, instantiation GenericCompileErrorInstantiation) {
	mut instantiations := [instantiation]
	// The exact-output fixture path expands every sibling method for compatibility
	// with v1. Normal compilation specializes regular methods on demand.
	if tc.checker_fixture_mode {
		if receiver_id := tc.generic_method_call_receiver_id(call) {
			receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(receiver_id))
			receiver_base := strip_generic_args_id(receiver_type.source_type_id())
			for idx in tc.top_level_idx {
				candidate_id := flat.NodeId(idx)
				if candidate_id == instantiation.decl_id {
					continue
				}
				candidate := tc.a.node(candidate_id)
				if candidate.kind != .fn_decl {
					continue
				}
				mut receiver_param_id := flat.NodeId(-1)
				for i in 0 .. candidate.children_count {
					param_id := tc.a.child(candidate, i)
					param := tc.a.node(param_id)
					if param.kind == .param {
						receiver_param_id = param_id
						break
					}
				}
				if !tc.valid_node_id(receiver_param_id) {
					continue
				}
				receiver_param := tc.a.node(receiver_param_id)
				param_type_id := flat.source_type_syntax(flat.source_type_syntax(trimmed_source_type_id(receiver_param.typ)).pointer_raw_base()).mut_chars_base()
				param_syntax := flat.source_type_syntax(param_type_id)
				if !param_syntax.application_valid() {
					continue
				}
				source_file := tc.a.source_files[receiver_param.pos.id] or { continue }
				module_name := tc.file_modules[source_file.name] or { '' }
				param_base := param_syntax.application_base()
				qualified_base := if flat.source_type_shape(param_base).has(.dotted) || module_name.len == 0
					|| module_name == 'main' {
					param_base
				} else {
					flat.source_type_composition_two(.qualified, flat.source_type_id(module_name), param_base)
				}
				if qualified_base != receiver_base {
					continue
				}
				generic_params := tc.infer_decl_generic_param_ids(candidate)
				if generic_params.len != instantiation.concrete_args.ids.len {
					continue
				}
				instantiations << GenericCompileErrorInstantiation{
					decl_id:        candidate_id
					generic_params: generic_params
					concrete_args:  instantiation.concrete_args.clone()
				}
			}
		}
	}
	for concrete in instantiations {
		decl := tc.a.node(concrete.decl_id)
		mut stack := []flat.NodeId{}
		for i := int(decl.children_count) - 1; i >= 0; i-- {
			stack << tc.a.child(decl, i)
		}
		for stack.len > 0 {
			node_id := stack.pop()
			node := tc.a.node(node_id)
			if node.kind == .infix && node.children_count >= 2 && node.op in [.lt, .gt, .le, .ge] {
				lhs_id := tc.a.child(node, 0)
				rhs_id := tc.a.child(node, 1)
				lhs_type := unalias_and_unwrap_pointer_type(tc.instantiated_generic_decl_expr_type(lhs_id, decl, info, concrete))
				rhs_type := unalias_and_unwrap_pointer_type(tc.instantiated_generic_decl_expr_type(rhs_id, decl, info, concrete))
				if lhs_type is Struct && rhs_type is Struct
					&& !tc.type_has_infix_operator_method(lhs_type, .lt) {
					op := infix_operator_name(node.op) or { '' }
					message := if node.op == .gt {
						'cannot use `>` as `<=` operator method is not defined'
					} else {
						'cannot use `${op}` as `<` operator method is not defined'
					}
					lhs := tc.a.node(lhs_id)
					diagnostic_pos := if lhs.kind == .index && lhs.children_count > 1 {
						index := tc.a.child_node(lhs, 1)
						token.new_span(node.pos.id, int_max(node.pos.offset, index.pos.offset - 1), node.pos.end)
					} else {
						node.pos
					}
					if !tc.type_error_already_reported_on_line(.condition_mismatch, message, diagnostic_pos) {
						tc.record_error_at(.condition_mismatch, message, node_id, diagnostic_pos)
					}
				}
			}
			if node.kind in [.fn_literal, .lambda_expr] {
				continue
			}
			for i := int(node.children_count) - 1; i >= 0; i-- {
				stack << tc.a.child(node, i)
			}
		}
	}
}

fn (tc &TypeChecker) ident_is_rhs_of_own_declaration(id flat.NodeId, name string) bool {
	mut parent_id := tc.direct_parent_id(id)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .decl_assign {
			for i := 0; i + 1 < parent.children_count; i += 2 {
				lhs := tc.a.child_node(parent, i)
				if lhs.kind == .ident && lhs.value == name {
					return true
				}
			}
			return false
		}
		if parent.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			return false
		}
		parent_id = tc.direct_parent_id(parent_id)
	}
	return false
}

fn (tc &TypeChecker) unknown_import_function_call_parts(node flat.Node) ?(flat.Node, string, string) {
	if node.kind != .call || node.children_count == 0 {
		return none
	}
	callee := tc.a.node(tc.a.child(&node, 0))
	if callee.kind != .selector || callee.children_count == 0 {
		return none
	}
	base := tc.a.child_node(callee, 0)
	if base.kind != .ident || tc.ident_resolves_to_value(base.value) {
		return none
	}
	module_name := tc.resolve_import_alias(base.value) or { return none }
	full_name := '${module_name}.${callee.value}'
	if full_name in tc.fn_ret_types {
		return none
	}
	return *callee, base.value, module_name
}

fn (mut tc TypeChecker) record_unknown_import_function_call(id flat.NodeId, node flat.Node) bool {
	callee, alias, module_name := tc.unknown_import_function_call_parts(node) or { return false }
	display := '${alias}.${callee.value}'
	mut candidates := []string{}
	prefix := '${module_name}.'
	for name, _ in tc.fn_ret_types {
		if name.starts_with(prefix) && !name[prefix.len..].contains('.') {
			candidates << '${alias}.${name[prefix.len..]}'
		}
	}
	message := util.new_suggestion(display, candidates).say('unknown function: ${display} ')
	tc.record_error_at(.unknown_fn, message, id, tc.method_call_name_pos(node, callee))
	tc.register_synth_type(id, Type(MultiReturn{
		types: []Type{}
	}))
	return true
}

// prepare_local_decl_rhs_index keeps the function's source range for the first
// initializer lookup. Goto-dependent alias checks still need their flag eagerly.
fn (mut tc TypeChecker) prepare_local_decl_rhs_index(fn_id flat.NodeId) {
	tc.fn_context.local_decl_rhs_by_name.clear()
	tc.fn_context.local_decl_rhs_indexed = false
	tc.fn_context.local_decl_rhs_pending = true
	tc.fn_context.local_decl_rhs_range_lo = tc.check_range_lo
	tc.fn_context.local_decl_rhs_range_hi = tc.check_range_hi
	if !tc.valid_node_id(fn_id) {
		return
	}
	if tc.node_indexes_trusted && tc.preflight_index_nodes_len == tc.a.nodes.len
		&& !tc.has_goto_nodes {
		return
	}
	if tc.check_range_lo >= 0 && tc.check_range_hi == int(fn_id) {
		for idx in tc.check_range_lo .. int(fn_id) {
			if tc.a.nodes[idx].kind == .goto_stmt {
				tc.fn_context.has_goto_nodes = true
				break
			}
		}
		return
	}
	fn_node := tc.a.node(fn_id)
	mut stack := []flat.NodeId{}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(fn_node, i)
		if tc.a.node(child_id).kind != .param {
			stack << child_id
		}
	}
	mut seen := map[int]bool{}
	for stack.len > 0 {
		current_id := stack.pop()
		if seen[int(current_id)] || !tc.valid_node_id(current_id) {
			continue
		}
		seen[int(current_id)] = true
		current := tc.a.node(current_id)
		if current.kind == .goto_stmt {
			tc.fn_context.has_goto_nodes = true
			return
		}
		if current.kind in [.fn_literal, .lambda_expr] {
			continue
		}
		for i in 0 .. current.children_count {
			stack << tc.a.child(current, i)
		}
	}
}

fn (mut tc TypeChecker) index_local_decl_rhs(fn_id flat.NodeId) {
	tc.build_local_decl_rhs_index(fn_id, tc.check_range_lo, tc.check_range_hi)
}

fn (mut tc TypeChecker) build_local_decl_rhs_index(fn_id flat.NodeId, range_lo int, range_hi int) {
	tc.fn_context.local_decl_rhs_by_name.clear()
	tc.fn_context.local_decl_rhs_indexed = true
	tc.fn_context.local_decl_rhs_pending = false
	if !tc.valid_node_id(fn_id) {
		return
	}
	// Normal semantic work items own one contiguous postfix AST range. Stream it
	// once and inspect only declarations instead of rebuilding a DFS stack and a
	// visited map for every function.
	if range_lo >= 0 && range_hi == int(fn_id) {
		for idx in range_lo .. int(fn_id) {
			current := tc.a.nodes[idx]
			if current.kind == .goto_stmt {
				tc.fn_context.has_goto_nodes = true
			}
			if current.kind == .decl_assign
				&& !tc.local_decl_is_in_nested_function(flat.NodeId(idx), fn_id) {
				tc.index_local_decl_rhs_node(current)
			}
		}
		return
	}
	fn_node := tc.a.node(fn_id)
	mut stack := []flat.NodeId{}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(fn_node, i)
		if tc.a.node(child_id).kind != .param {
			stack << child_id
		}
	}
	mut seen := map[int]bool{}
	for stack.len > 0 {
		current_id := stack.pop()
		if seen[int(current_id)] || !tc.valid_node_id(current_id) {
			continue
		}
		seen[int(current_id)] = true
		current := tc.a.node(current_id)
		if current.kind == .goto_stmt {
			tc.fn_context.has_goto_nodes = true
		}
		if current.kind == .decl_assign {
			tc.index_local_decl_rhs_node(current)
		}
		if current.kind in [.fn_literal, .lambda_expr] {
			continue
		}
		for i in 0 .. current.children_count {
			stack << tc.a.child(current, i)
		}
	}
}

fn (mut tc TypeChecker) index_local_decl_rhs_node(node &flat.Node) {
	for i := 0; i + 1 < int(node.children_count); i += 2 {
		lhs := tc.a.child_node(node, i)
		if lhs.kind == .ident && lhs.value.len > 0 {
			tc.fn_context.local_decl_rhs_by_name[lhs.value] << LocalDeclRhs{
				rhs:    tc.a.child(node, i + 1)
				file:   lhs.pos.id
				offset: lhs.pos.offset
			}
		}
	}
}

fn (tc &TypeChecker) local_decl_is_in_nested_function(id flat.NodeId, owner_fn flat.NodeId) bool {
	mut current := id
	for _ in 0 .. 128 {
		parent_id := tc.direct_parent_id(current)
		if parent_id == owner_fn {
			return false
		}
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.kind in [.fn_literal, .lambda_expr] {
			return true
		}
		current = parent_id
	}
	return false
}

fn (tc &TypeChecker) local_decl_rhs_before(name string, use_id flat.NodeId) ?flat.NodeId {
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if name == '' || !tc.valid_node_id(fn_id) || !tc.valid_node_id(use_id) {
		return none
	}
	if tc.fn_context.local_decl_rhs_pending {
		// Each checker owns its active function context; completing this private
		// memo does not mutate the shared program view or another worker.
		mut writable := unsafe { tc }
		writable.build_local_decl_rhs_index(fn_id, tc.fn_context.local_decl_rhs_range_lo,
			tc.fn_context.local_decl_rhs_range_hi)
	}
	use_pos := tc.a.node(use_id).pos
	if tc.fn_context.local_decl_rhs_indexed {
		mut best_id := flat.empty_node
		mut best_offset := -1
		for entry in tc.fn_context.local_decl_rhs_by_name[name] {
			if entry.file == use_pos.id && entry.offset < use_pos.offset
				&& entry.offset > best_offset {
				best_id = entry.rhs
				best_offset = entry.offset
			}
		}
		if best_id != flat.empty_node {
			return best_id
		}
		return none
	}
	fn_node := tc.a.node(fn_id)
	mut stack := []flat.NodeId{}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(fn_node, i)
		if tc.a.node(child_id).kind != .param {
			stack << child_id
		}
	}
	mut seen := map[int]bool{}
	mut best_id := flat.empty_node
	mut best_offset := -1
	for stack.len > 0 {
		current_id := stack.pop()
		if seen[int(current_id)] || !tc.valid_node_id(current_id) {
			continue
		}
		seen[int(current_id)] = true
		current := tc.a.node(current_id)
		if current.kind == .decl_assign {
			for i := 0; i + 1 < int(current.children_count); i += 2 {
				lhs := tc.a.child_node(current, i)
				if lhs.kind == .ident && lhs.value == name && lhs.pos.id == use_pos.id
					&& lhs.pos.offset < use_pos.offset && lhs.pos.offset > best_offset {
					best_id = tc.a.child(current, i + 1)
					best_offset = lhs.pos.offset
				}
			}
		}
		if current.kind in [.fn_literal, .lambda_expr] {
			continue
		}
		for i in 0 .. current.children_count {
			stack << tc.a.child(current, i)
		}
	}
	if best_id != flat.empty_node {
		return best_id
	}
	return none
}

fn (tc &TypeChecker) dynamic_comptime_method_var_pos(node flat.Node, name string) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, node.pos.offset)
	end := int_min(source.len, node.pos.end)
	if start >= end {
		return node.pos
	}
	needle := '\$${name}'
	relative := source[start..end].index(needle) or { return node.pos }
	name_start := start + relative + 1
	return token.new_span(node.pos.id, name_start, name_start + name.len)
}

fn (mut tc TypeChecker) check_dynamic_comptime_method_call(id flat.NodeId, node flat.Node, callee &flat.Node) {
	name := callee.value[1..]
	pos := tc.dynamic_comptime_method_var_pos(node, name)
	rhs_id := tc.local_decl_rhs_before(name, id) or {
		tc.record_error_at(.unknown_fn, 'unknown identifier `${name}`', id, pos)
		return
	}
	var_type := unalias_type(tc.resolve_type(rhs_id))
	if var_type !is String {
		tc.record_error_at(.call_arg_mismatch, 'invalid string method call: expected `string`, not `${var_type.name()}`', id, pos)
		return
	}
	rhs := tc.a.node(rhs_id)
	if rhs.kind != .string_literal {
		tc.record_error_at(.unknown_fn, 'todo: not a string literal', id, pos)
		tc.record_error_at(.unknown_fn, 'could not find method ``', id, pos)
		return
	}
	method_name := rhs.value
	if callee.children_count == 0 {
		return
	}
	receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(callee, 0)))
	method_key := tc.concrete_method_signature_key(receiver_type.source_type_id(), method_name) or {
		tc.record_error_at(.unknown_fn, 'could not find method `${method_name}`', id, pos)
		return
	}
	tc.remember_resolved_call(id, method_key)
	if return_type := tc.fn_ret_types[method_key] {
		tc.remember_expr_type(id, return_type)
	}
	for i in 1 .. node.children_count {
		tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
	}
}

fn (tc &TypeChecker) invalid_unknown_import_function_print_arg(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	return tc.unknown_import_function_call_parts(tc.a.node(id)) != none
}

fn (tc &TypeChecker) unknown_method_call_parts(node flat.Node) ?(flat.Node, Type, u32) {
	if node.kind != .call || node.children_count == 0 {
		return none
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return none
	}
	base := tc.a.child_node(callee, 0)
	if tc.is_namespace_selector(*callee, base) {
		return none
	}
	receiver := tc.resolve_type(tc.a.child(callee, 0))
	receiver_type := unwrap_pointer(receiver)
	if receiver_type !is Struct && receiver_type !is Interface && receiver_type !is Alias
		&& receiver_type !is String && receiver_type !is Primitive {
		return none
	}
	receiver_name_id := receiver_type.source_type_id()
	if tc.struct_field_type(receiver_name_id, callee.value) != none {
		return none
	}
	underlying := unalias_and_unwrap_pointer_type(receiver)
	if underlying is Struct && flat.source_type_query(underlying.source_type_id()).has(.c_prefix) {
		method_name, ambiguous := tc.lookup_c_struct_receiver_method(receiver, callee.value)
		if method_name.len > 0 && !ambiguous { return none }
		return *callee, receiver_type, receiver_name_id
	}
	if tc.concrete_method_signature_key(receiver_name_id, callee.value) != none {
		return none
	}
	method_candidates := receiver_method_name_candidates(receiver_type, callee.value, tc.cur_module)
	for candidate in method_candidates {
		if candidate in tc.fn_ret_types {
			return none
		}
	}
	if _ := tc.unique_receiver_method_suffix_match(receiver_type, method_candidates) {
		return none
	}
	if receiver_type is Struct {
		if _ := tc.resolve_generic_struct_method(receiver_name_id, callee.value) {
			return none
		}
	}
	return *callee, receiver_type, receiver_name_id
}

fn (tc &TypeChecker) unknown_method_receiver_display(receiver_id u32) string {
	syntax := flat.source_type_syntax(receiver_id)
	if !syntax.application_valid() {
		return flat.source_type_name(syntax.unqualified())
	}
	base_id := syntax.application_base()
	short_base_id := flat.source_type_syntax(base_id).unqualified()
	params := tc.struct_generic_params[base_id] or {
		tc.struct_generic_params[short_base_id] or { []u32{} }
	}
	if params.len == 0 {
		return flat.source_type_name(syntax.unqualified())
	}
	diagnostic_params := if params.len == 1 { 'F' } else { generic_param_ids_join(params, ', ') }
	return '${flat.source_type_name(short_base_id)}[${diagnostic_params}]'
}

fn (tc &TypeChecker) method_name_suggestions(receiver_id u32) []string {
	syntax := flat.source_type_syntax(receiver_id)
	base_id := if syntax.application_valid() { syntax.application_base() } else { u32(0) }
	mut prefixes := []string{}
	for candidate_id in [receiver_id, syntax.unqualified(), base_id,
		flat.source_type_syntax(base_id).unqualified()] {
		if candidate_id == 0 { continue }
		candidate := flat.source_type_name(candidate_id)
		if candidate !in prefixes {
			prefixes << candidate
		}
	}
	mut methods := []string{}
	for key, _ in tc.fn_ret_types {
		for prefix in prefixes {
			full_prefix := '${prefix}.'
			if key.starts_with(full_prefix) {
				method := key[full_prefix.len..]
				if !method.contains('.') && method !in methods {
					methods << method
				}
			}
		}
	}
	if syntax.application_valid() {
		for key, _ in tc.fn_param_types {
			for prefix in prefixes {
				full_prefix := '${prefix}.'
				if key.starts_with(full_prefix) {
					method := key[full_prefix.len..]
					if !method.contains('.') && method !in methods {
						methods << method
					}
				}
			}
		}
	}
	return methods
}

fn (mut tc TypeChecker) record_unknown_method_call(id flat.NodeId, node flat.Node) bool {
	callee, _, receiver_name_id := tc.unknown_method_call_parts(node) or { return false }
	receiver_name := flat.source_type_name(receiver_name_id)
	display := if tc.generic_receiver_has_structured_method_pattern(receiver_name_id, callee.value) {
		flat.source_type_name(flat.source_type_syntax(strip_generic_args_id(receiver_name_id)).unqualified())
	} else {
		tc.unknown_method_receiver_display(receiver_name_id)
	}
	receiver_id := tc.a.child(callee, 0)
	if tc.ident_is_multi_pattern_match_subject(receiver_id) {
		tc.record_error_at(.unknown_fn, 'unknown method: `${display}.${callee.value}`', id, tc.method_call_name_pos(node, callee))
		tc.register_synth_type(id, builtin_void_type)
		return true
	}
	message := if tc.generic_receiver_method_rejects_voidptr(receiver_name_id, callee.value) {
		'method `${receiver_name}.${callee.value}` cannot bind `voidptr` to a generic receiver pattern; cast the receiver to a concrete V type first'
	} else {
		base := 'unknown method or field: `${display}.${callee.value}`'
		util.new_suggestion(callee.value, tc.method_name_suggestions(receiver_name_id)).say(base)
	}
	tc.record_error_at(.unknown_fn, message, id, tc.method_call_name_pos(node, callee))
	tc.register_synth_type(id, Type(MultiReturn{
		types: []Type{}
	}))
	return true
}

fn (tc &TypeChecker) invalid_unknown_method_print_arg(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	if _ := tc.resolved_call_name(id) {
		return false
	}
	node := tc.a.node(id)
	return tc.unknown_method_call_parts(node) != none
}

fn (tc &TypeChecker) invalid_pointer_infix_print_arg(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .infix || node.op != .plus || node.children_count < 2 {
		return false
	}
	lhs := tc.resolve_type(tc.a.child(node, 0))
	rhs := tc.resolve_type(tc.a.child(node, 1))
	lhs_pointer := unalias_type(lhs) is Pointer && lhs.source_type_id() != flat.source_type_voidptr
	rhs_pointer := unalias_type(rhs) is Pointer && rhs.source_type_id() != flat.source_type_voidptr
	return (lhs_pointer && !rhs_pointer && !rhs.is_integer())
		|| (rhs_pointer && !lhs_pointer && !lhs.is_integer())
}

fn (tc &TypeChecker) explicit_generic_local_fn_value(node flat.Node) ?FnType {
	if node.children_count == 0 {
		return none
	}
	callee := tc.a.node(tc.a.child(&node, 0))
	if callee.kind != .index || callee.children_count < 2 {
		return none
	}
	base := tc.a.child_node(callee, 0)
	if base.kind != .ident {
		return none
	}
	typ := tc.cur_scope.lookup_id(base.name_id()) or { return none }
	return fn_type_from_type(typ)
}

fn (tc &TypeChecker) call_has_wrapped_receiver(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	call := tc.a.node(id)
	if call.kind != .call || call.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(call, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	receiver_type := unalias_type(tc.resolve_type(tc.a.child(callee, 0)))
	return receiver_type is OptionType || receiver_type is ResultType
}

fn (tc &TypeChecker) wrapped_receiver_payload_diagnostic_name(payload &Type) string {
	name_id := unwrap_all_pointers(payload).source_type_id()
	syntax := flat.source_type_syntax(name_id)
	if flat.source_type_shape(name_id).has(.dotted) {
		alias := flat.source_type_name(syntax.first_dot_prefix())
		if import_path := tc.current_file_import_path_for_alias(alias) {
			return '${import_path}.${flat.source_type_name(syntax.first_dot_suffix())}'
		}
	}
	if qualified_source_id := tc.unique_qualified_type_name(syntax.unqualified()) {
		qualified := flat.source_type_name(qualified_source_id)

		return qualified
	}
	if resolved_source_id := tc.resolve_import_alias_pattern(name_id) {
		resolved := flat.source_type_name(resolved_source_id)

		return resolved
	}
	return flat.source_type_name(name_id)
}

fn (tc &TypeChecker) current_file_import_path_for_alias(alias string) ?string {
	return tc.file_import_alias_paths['${tc.cur_file}\x00${alias}'] or { return none }
}

fn (tc &TypeChecker) wrapped_receiver_has_method(payload &Type, method string) bool {
	clean := unwrap_all_pointers(payload)
	if clean !is Struct {
		return false
	}
	for candidate in receiver_method_name_candidates(clean, method, tc.cur_module) {
		if candidate in tc.fn_ret_types {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) check_call_deprecation(id flat.NodeId, node flat.Node, info CallInfo) {
	deprecation := tc.deprecated_symbols[info.name] or {
		tc.deprecated_symbols[short_name_view(info.name)] or { return }
	}
	is_method := deprecation.name.contains('.')
	kind := if is_method { 'method' } else { 'function' }
	pos := tc.deprecated_call_diagnostic_pos(node, is_method)
	tc.record_deprecation(id, kind, deprecation, pos)
}

fn (mut tc TypeChecker) record_deprecation(id flat.NodeId, kind string, deprecation DeprecationInfo, pos token.Pos) {
	custom := if deprecation.message.len > 0 { '; ${deprecation.message}' } else { '' }
	if deprecation.after.len == 0 {
		tc.record_warning_at(.unknown_fn, '${kind} `${deprecation.name}` has been deprecated${custom}', id, pos)
		return
	}
	today := time.now().strftime('%Y-%m-%d')
	if deprecation.after <= today {
		tc.record_error_at(.unknown_fn, '${kind} `${deprecation.name}` has been deprecated since ${deprecation.after}${custom}', id, pos)
		return
	}
	error_after := time.parse_iso8601(deprecation.after) or { return }
	// Calendar fields also format deadlines beyond the Windows CRT time range.
	tc.record_notice_at(.unknown_fn, '${kind} `${deprecation.name}` will be deprecated after ${deprecation.after}, and will become an error after ${error_after.add_days(180).ymmdd()}${custom}', id, pos)
}

fn (tc &TypeChecker) deprecated_call_diagnostic_pos(node flat.Node, is_method bool) token.Pos {
	if !is_method || node.children_count == 0 {
		return node.pos
	}
	selector := tc.a.node(tc.a.child(&node, 0))
	if selector.kind != .selector {
		return node.pos
	}
	return tc.method_call_name_pos(node, selector)
}

fn (tc &TypeChecker) builtin_addr_call_arg(node flat.Node) ?flat.NodeId {
	if node.kind != .call || node.children_count != 2 {
		return none
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind == .ident && callee.value == '__addr' {
		return tc.call_arg_value(tc.a.child(&node, 1))
	}
	return none
}

fn (tc &TypeChecker) builtin_isreftype_call_arg(node flat.Node) ?flat.NodeId {
	if node.kind != .call || node.children_count != 2 {
		return none
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind == .ident && callee.value == '__v3_isreftype' {
		return tc.call_arg_value(tc.a.child(&node, 1))
	}
	return none
}

fn (mut tc TypeChecker) check_isreftype_arg(arg_id flat.NodeId) {
	if !tc.valid_node_id(arg_id) {
		return
	}
	arg := tc.a.nodes[int(arg_id)]
	if arg.kind == .sizeof_expr {
		tc.check_isreftype_type_arg(arg.source_value_id(), arg_id)
		return
	}
	if arg.kind == .ident && (is_builtin_type_name(arg.value_text()) || (arg.value_text().len > 0
		&& arg.value_text()[0] >= `A` && arg.value_text()[0] <= `Z`)) {
		tc.check_isreftype_type_arg(arg.source_value_id(), arg_id)
		return
	}
	tc.check_node(arg_id)
}

fn (mut tc TypeChecker) check_isreftype_type_arg(typ_id u32, arg_id flat.NodeId) {
	tc.check_type_string_for_unsupported_generics(typ_id, arg_id, generic_param_id_set(tc.fn_context.generic_params))
}

// cur_fn_is_generic_template reports whether the function currently being
// checked is a template that will be re-validated per instantiation: it
// declares generic parameters, or is a method on a generic receiver
// (`fn (mut so SetOf[T]) sort()`), whose own node has no generic_params.
fn (tc &TypeChecker) cur_fn_is_generic_template() bool {
	if tc.fn_context.node_id < 0 || tc.fn_context.node_id >= tc.a.nodes.len {
		return false
	}
	fn_node := tc.a.nodes[tc.fn_context.node_id]
	if fn_node.generic_params().len > 0 {
		return true
	}
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(&fn_node, i)
		if child.kind != .param {
			if tc.prefix_param_scan {
				break
			}
			continue
		}
		if child.kind == .param && child.typ != 0
			&& tc.type_text_has_generic_placeholder(child.typ) {
			return true
		}
	}
	return false
}

// call_receiver_type_is_unknown reports whether a method call's receiver has
// an unresolvable type, so the unknown-function diagnostic must not fire for
// it. Besides generic templates (whose bodies the reference compiler also
// only validates per instantiation), the checker currently fails to resolve
// several legitimate receiver shapes — fields of generic struct instances
// (`json.decode[S[T]](s)!.val.unix()`), option/or-unwrapped results, and
// specialized generic call returns — so narrowing this to "provably generic"
// chains produces false errors on valid vlib code. The receiver expression
// itself IS checked, so `missing.method()` still reports its unknown
// identifier. Remaining gap: a template instantiated with a type lacking the
// method fails only in C compilation — v3 has no instantiation-time recheck
// of cloned template bodies yet.
fn (mut tc TypeChecker) call_receiver_type_is_unknown(node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	base_id := tc.a.child(callee, 0)
	base_type := tc.resolve_type(base_id)
	if tc.cur_fn_is_generic_template() && tc.call_receiver_is_open_generic(base_id, base_type) {
		tc.check_node(base_id)
		return true
	}
	if unwrap_pointer(base_type) !is Unknown {
		return false
	}
	tc.check_node(base_id)
	return true
}

fn (tc &TypeChecker) call_receiver_is_open_generic(base_id flat.NodeId, base_type &Type) bool {
	if tc.type_contains_open_generic_placeholder(base_type) {
		return true
	}
	clean := unwrap_pointer(base_type)
	if clean is Struct {
		if tc.type_text_has_generic_placeholder(clean.source_type_id()) {
			return true
		}
		for candidate in tc.generic_struct_method_base_candidates(clean.source_type_id()) {
			if candidate in tc.struct_generic_params {
				return true
			}
		}
	}
	if int(base_id) >= 0 && int(base_id) < tc.a.nodes.len {
		node := tc.a.nodes[int(base_id)]
		if node.typ != 0 && tc.type_text_has_generic_placeholder(node.typ) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) type_contains_open_generic_placeholder(typ &Type) bool {
	if tc.type_text_has_generic_placeholder(typ.source_type_id()) {
		return true
	}
	if typ is Pointer {
		return tc.type_contains_open_generic_placeholder(typ.base_type)
	}
	if typ is Alias {
		return tc.type_contains_open_generic_placeholder(typ.base_type)
	}
	if typ is Array {
		return tc.type_contains_open_generic_placeholder(typ.elem_type)
	}
	if typ is ArrayFixed {
		return tc.type_contains_open_generic_placeholder(typ.elem_type)
	}
	if typ is Map {
		return tc.type_contains_open_generic_placeholder(typ.key_type)
			|| tc.type_contains_open_generic_placeholder(typ.value_type)
	}
	if typ is OptionType {
		return tc.type_contains_open_generic_placeholder(typ.base_type)
	}
	if typ is ResultType {
		return tc.type_contains_open_generic_placeholder(typ.base_type)
	}
	return false
}

fn (tc &TypeChecker) explicit_generic_args_diagnostic_pos(id flat.NodeId) token.Pos {
	return tc.explicit_generic_args_pos_from(tc.a.node(id).pos)
}

// explicit_generic_args_pos_from is where the first `[...]` after `pos` on its
// line is: the explicit type arguments of the call or callee at `pos`, or `pos`
// without them.
fn (tc &TypeChecker) explicit_generic_args_pos_from(pos token.Pos) token.Pos {
	file := tc.a.source_files[pos.id] or { return pos }
	source := tc.source_texts_by_file[file.name] or { return pos }
	if pos.offset < 0 || pos.offset >= source.len {
		return pos
	}
	line_end := source.index_after('\n', pos.offset) or { source.len }
	open_relative := source[pos.offset..line_end].index_u8(`[`)
	if open_relative < 0 {
		return pos
	}
	open := pos.offset + open_relative
	close_relative := source[open..line_end].index_u8(`]`)
	if close_relative < 0 {
		return pos
	}
	return token.new_span(pos.id, open, open + close_relative + 1)
}

// call_generic_args_have_placeholders reports whether the call carries explicit
// generic type args that are still uninstantiated placeholders (`p.read_element[T]()`
// inside a generic template). Such calls can only be validated after
// monomorphization, so unknown-function diagnostics must not fire for them.
// Outside a generic template a bare `missing[T]()` is real invalid code, so
// the deferral only applies within one. This deliberately includes callees
// with no known declaration: the reference compiler also accepts a template
// whose body calls a missing function as long as it is never instantiated
// (vlib code relies on this, e.g. asn1's commented-out `read_element`), and
// only reports it at instantiation time.
fn (tc &TypeChecker) call_generic_args_have_placeholders(node flat.Node) bool {
	if !tc.cur_fn_is_generic_template() {
		return false
	}
	// An explicit generic METHOD call whose type args still carry the
	// template's own placeholders (`p.read_element[T]()`) cannot be resolved
	// before instantiation - defer even when the target is not a known
	// declaration, matching v1, where an uninstantiated generic body is never
	// checked. The monomorph validator reports it if the template ever gets
	// specialized. A plain `missing[T]()` call still errors right away.
	if node.children_count > 0 {
		callee := tc.a.child_node(&node, 0)
		if callee.kind == .index && callee.children_count >= 2 && callee.value != 'range'
			&& tc.a.child_node(callee, 0).kind == .selector {
			for i in 1 .. int(callee.children_count) {
				arg := tc.a.child_node(callee, i)
				if arg.kind == .ident && arg.source_value_id() != 0
					&& tc.type_text_has_generic_placeholder(arg.source_value_id()) {
					return true
				}
			}
		}
	}
	if !tc.explicit_generic_call_target_is_known(node) {
		return false
	}
	for arg_id in node.call_type_args() {
		if tc.type_text_has_generic_placeholder(trimmed_source_type_id(arg_id)) {
			return true
		}
	}
	if node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .index || callee.children_count < 2 || callee.value == 'range' {
		return false
	}
	for i in 1 .. int(callee.children_count) {
		arg := tc.a.child_node(callee, i)
		if arg.kind == .ident && arg.source_value_id() != 0
			&& tc.type_text_has_generic_placeholder(arg.source_value_id()) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) explicit_generic_call_target_is_known(node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	if _ := tc.sum_constructor_call_name(node) {
		return true
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .index || callee.children_count == 0 || callee.value == 'range' {
		return tc.is_known_call(node)
	}
	base := tc.a.child_node(callee, 0)
	if base.kind == .ident && (base.source_value_id() in tc.type_alias_generic_params
		|| tc.qualify_type_name(base.source_value_id()) in tc.type_alias_generic_params) {
		return true
	}
	if _ := tc.generic_call_base_name(base) {
		return true
	}
	if base.kind != .selector || base.value.len == 0 {
		return false
	}
	if _ := tc.explicit_generic_static_selector_key(base) {
		return true
	}
	if base.children_count > 0 {
		receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(base, 0)))
		if receiver_type is Struct {
			if _ := tc.resolve_generic_struct_method(receiver_type.source_type_id(), base.value) {
				return true
			}
		}
	}
	// A method on an unresolved generic receiver cannot be tied to a concrete
	// receiver yet, but it still has to name a real method declaration. The
	// concrete specialization is validated after monomorphization.
	for name, _ in tc.fn_generic_params {
		if name.ends_with('.${base.value}') {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) check_sum_constructor_call(id flat.NodeId, node flat.Node, sum_name_id u32) {
	expected := Type(SumType{
		name_id: sum_name_id
	})
	tc.remember_expr_type(id, expected)
	actual_count := node.children_count - 1
	if actual_count != 1 {
		if tc.should_diagnose(id) {
			tc.record_error(.call_arg_mismatch, 'expected 1 argument, but got ${actual_count}', id)
		}
		for i in 1 .. node.children_count {
			tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
		}
		return
	}
	arg_id := tc.call_arg_value(tc.a.child(&node, 1))
	tc.check_node(arg_id)
	arg_type := tc.resolve_expr(arg_id, expected)
	if !tc.type_compatible(arg_type, expected)
		&& !tc.single_value_wrapper_compatible_with_sum(arg_type, expected) {
		tc.type_mismatch(.call_arg_mismatch, 'cannot use `${arg_type.name()}` as sum constructor payload; expected variant of `${flat.source_type_name(sum_name_id)}`', id)
	}
}

fn (tc &TypeChecker) single_value_wrapper_compatible_with_sum(actual &Type, expected &Type) bool {
	if expected !is SumType {
		return false
	}
	actual_name_id := actual.source_type_id()
	if actual_name_id == 0 {
		return false
	}
	fields := tc.struct_fields_for_init(actual_name_id)
	if fields.len != 1 || fields[0].name != 'value' {
		return false
	}
	return tc.type_compatible(fields[0].typ, expected)
}

fn (tc &TypeChecker) sum_constructor_call_name(node flat.Node) ?u32 {
	if node.children_count == 0 {
		return none
	}
	callee_id := tc.a.child(&node, 0)
	callee := tc.a.nodes[int(callee_id)]
	match callee.kind {
		.ident {
			if resolved_id := tc.resolve_selective_import_type_symbol_text_id(callee.value) {
				if !tc.name_names_no_sum_type(resolved_id) {
					if sum_name_source_id := tc.known_sum_constructor_name(resolved_id) {
						return sum_name_source_id
					}
				}
			}
			if tc.callee_names_no_sum_type(callee) {
				return none
			}
			return tc.known_sum_constructor_name(callee.source_value_id())
		}
		.selector {
			base := tc.a.child_node(callee, 0)
			if base.kind == .ident {
				// `mod.Name` has the last segment of `Name`.
				if tc.callee_names_no_sum_type(callee) {
					return none
				}
				mod_name := tc.resolve_import_alias(base.value) or { base.value }
				return tc.known_sum_constructor_name(flat.source_type_composition_two(.qualified,
					flat.source_type_id(mod_name), callee.source_value_id()))
			}
		}
		.index, .prefix, .array_init {
			type_name_id := tc.type_expr_name(callee_id)
			if type_name_id != 0 {
				return tc.known_sum_constructor_name(type_name_id)
			}
		}
		else {}
	}

	return none
}

// callee_names_no_sum_type is name_names_no_sum_type for a called name. A name
// without `.` or `[` is its own short generic base, and one that was never
// interned cannot be a sum type short name, so plain calls are not interned.
fn (tc &TypeChecker) callee_names_no_sum_type(callee flat.Node) bool {
	if callee.value.len == 0 || tc.sum_type_short_names_count != tc.sum_types.ids.len {
		return tc.name_names_no_sum_type(callee.source_value_id())
	}
	name_id := flat.source_type_existing_id(callee.value) or {
		if callee.value.index_u8(`.`) < 0 && callee.value.index_u8(`[`) < 0 {
			return true
		}
		// The raw text is not empty, so it is the source value spelling.
		callee.source_value_id()
	}
	return tc.name_names_no_sum_type(name_id)
}

fn (tc &TypeChecker) generic_named_type_cast_call_type(node flat.Node) ?Type {
	if node.children_count != 2 {
		return none
	}
	callee := tc.a.child_node(&node, 0)
	// `.bracket_suffix` is exactly a raw `]` suffix; test the text instead of
	// interning every called selector and identifier.
	if callee.kind == .selector && !callee.value.ends_with(']') {
		return none
	}
	if callee.kind == .ident && !callee.value.ends_with(']') && tc.selective_import_files.len == 0 {
		return none
	}
	target_id := tc.type_expr_name(tc.a.child(&node, 0))
	syntax := flat.source_type_syntax(target_id)
	if !syntax.application_valid() || target_id == 0 || syntax.application_base() == 0 {
		return none
	}
	// A rewritten method callee such as `Box[int].get` names a function,
	// not the receiver type that precedes its generic argument list.
	if !syntax.bracket_closed() || syntax.bracket_prefix() != target_id {
		return none
	}
	base := syntax.application_base()
	qualified_base := tc.qualify_type_name(base)
	if base !in tc.type_alias_generic_params && qualified_base !in tc.type_alias_generic_params
		&& base !in tc.struct_generic_params && qualified_base !in tc.struct_generic_params
		&& base !in tc.sum_generic_params && qualified_base !in tc.sum_generic_params {
		return none
	}
	return *tc.parse_type(target_id)
}

fn (tc &TypeChecker) known_sum_constructor_name(name_id u32) ?u32 {
	if tc.sum_types.contains(name_id) {
		return name_id
	}
	// A lowered generic method has a name such as Tree[int].insert.
	syntax := flat.source_type_syntax(name_id)
	if syntax.application_valid() && syntax.bracket_prefix() != name_id {
		return none
	}
	base_name := strip_generic_args_id(name_id)
	if tc.sum_types.contains(base_name) {
		return name_id
	}
	qname_id := tc.qualify_type_name(name_id)
	if tc.sum_types.contains(qname_id) {
		return qname_id
	}
	qbase := strip_generic_args_id(qname_id)
	if tc.sum_types.contains(qbase) {
		return qname_id
	}
	return none
}

// array_accessor_result_is_borrowed reports whether a `first()`/`last()` call result is
// consumed as a borrow — read through a chain of field selectors whose final value either
// does not own heap data (`arr.last().size`, `arr.last().name.len`) or is consumed by a
// comparison/index operation that produces a scalar (`arr.last().name == 'x'`,
// `arr.last().name[0]`) or an allocating string consumer (`'<${arr.last().name}>'`) — rather
// than escaping as an independent value. Such a read keeps the element owned by the array, so
// the accessor needs no `clone()` and the transformer can lower it to an in-place `arr[..]`
// access. Allocating/comparison consumers also require sibling expressions that cannot mutate
// the source before consumption. Two shapes are excluded so copying semantics are kept instead:
//   * a bound method value (`arr.last().method`) — closure generation shallow-copies the
//     receiver, so a borrowed element would share heap fields with the array;
//   * a chain whose final value itself owns heap data (`arr.last().name`, where `name` is a
//     string) — a borrowed alias of that field could outlive the array element's storage.
// The transformer calls this too, so the two stay in lock-step.
pub fn (tc &TypeChecker) array_accessor_result_is_borrowed(id flat.NodeId) bool {
	mut current := id
	mut final_field := flat.empty_node
	for {
		parent_id := tc.direct_parent_id(current)
		if parent_id == flat.empty_node || int(parent_id) < 0 || int(parent_id) >= tc.a.nodes.len {
			break
		}
		parent := tc.a.node(parent_id)
		// See through transparent parens: `(arr.last()).field`.
		if parent.kind == .paren {
			current = parent_id
			continue
		}
		// A field read of `current`; a bound method value is not a field read.
		if parent.kind == .selector && parent.children_count > 0 && tc.a.child(parent, 0) == current
			&& !tc.expr_is_method_value(parent_id) {
			current_type := tc.resolve_type(current)
			call_id := tc.direct_parent_id(parent_id)
			if parent.value == 'clone' && unalias_type(current_type) is String
				&& (current_type !is Alias || !tc.ownership_type_has_clone_method(current_type))
				&& call_id != flat.empty_node && int(call_id) >= 0 && int(call_id) < tc.a.nodes.len {
				call := tc.a.node(call_id)
				if call.kind == .call && call.children_count > 0 && tc.a.child(call, 0) == parent_id {
					return tc.array_accessor_consumer_siblings_are_stable(call, parent_id)
						&& tc.array_accessor_enclosing_consumers_are_stable(call_id)
				}
			}
			final_field = parent_id
			current = parent_id
			continue
		}
		break
	}
	if final_field == flat.empty_node {
		return false
	}
	raw_final_type := tc.resolve_type(final_field)
	final_type := unalias_type(raw_final_type)
	if !tc.ownership_type_requires_destruction(final_type)
		&& !tc.array_accessor_type_contains_pointer(final_type) {
		return tc.array_accessor_enclosing_consumers_are_stable(current)
	}
	// An owned or pointer field remains borrowed when a comparison or scalar index consumes it
	// immediately. Calls, assignments, and owned/pointer index results stay on the copying path
	// because they can retain storage from the array element.
	mut consumed_id := current
	mut formatted_interp := false
	mut consumer_id := tc.direct_parent_id(current)
	for consumer_id != flat.empty_node && int(consumer_id) >= 0 && int(consumer_id) < tc.a.nodes.len {
		parent := tc.a.node(consumer_id)
		if parent.kind == .paren {
			consumed_id = consumer_id
			consumer_id = tc.direct_parent_id(consumer_id)
			continue
		}
		if parent.kind == .directive && parent.value == 'string_interp_format'
			&& parent.children_count > 0 && tc.a.child(parent, 0) == consumed_id {
			formatted_interp = true
			consumed_id = consumer_id
			consumer_id = tc.direct_parent_id(consumer_id)
			continue
		}
		break
	}
	if consumer_id == flat.empty_node || int(consumer_id) < 0 || int(consumer_id) >= tc.a.nodes.len {
		return false
	}
	consumer := tc.a.node(consumer_id)
	if consumer.kind == .infix && consumer.op in [.eq, .ne, .lt, .gt, .le, .ge]
		&& !tc.array_accessor_consumer_has_overloaded_operator(consumer) {
		return tc.array_accessor_consumer_siblings_are_stable(consumer, consumed_id)
			&& tc.array_accessor_enclosing_consumers_are_stable(consumer_id)
	}
	if consumer.kind == .infix && consumer.op == .plus && final_type is String
		&& (raw_final_type !is Alias || !tc.type_has_infix_operator_method(raw_final_type, .plus)) {
		return tc.array_accessor_consumer_siblings_are_stable(consumer, consumed_id)
			&& tc.array_accessor_enclosing_consumers_are_stable(consumer_id)
	}
	if consumer.kind == .string_interp && (consumer.children_count > 1 || formatted_interp)
		&& final_type is String
		&& !tc.array_accessor_string_interp_part_can_run_user_code(consumed_id) {
		// The consumed part's own type dispatches through `wrap_string_conversion`: a string
		// alias with a custom `str()` could mutate the source array while reading the borrowed
		// shallow receiver, so reject it here just like an unstable sibling.
		return tc.array_accessor_consumer_siblings_are_stable(consumer, consumed_id)
			&& tc.array_accessor_enclosing_consumers_are_stable(consumer_id)
	}
	if consumer.kind == .in_expr && consumer.children_count > 1
		&& tc.a.child(consumer, 0) == consumed_id
		&& !tc.array_accessor_membership_has_overloaded_equality(consumer) {
		return tc.array_accessor_consumer_siblings_are_stable(consumer, consumed_id)
			&& tc.array_accessor_enclosing_consumers_are_stable(consumer_id)
	}
	if consumer.kind != .index || consumer.children_count == 0
		|| tc.a.child(consumer, 0) != consumed_id {
		return false
	}
	if _ := tc.index_overload_call_info(tc.resolve_type(tc.a.child(consumer, 0)), false) {
		return false
	}
	index_type := unalias_type(tc.resolve_type(consumer_id))
	return !tc.ownership_type_requires_destruction(index_type)
		&& !tc.array_accessor_type_contains_pointer(index_type)
		&& tc.array_accessor_consumer_siblings_are_stable(consumer, consumed_id)
		&& tc.array_accessor_enclosing_consumers_are_stable(consumer_id)
}

fn (tc &TypeChecker) array_accessor_enclosing_consumers_are_stable(id flat.NodeId) bool {
	mut current := id
	for {
		parent_id := tc.direct_parent_id(current)
		if parent_id == flat.empty_node || int(parent_id) < 0 || int(parent_id) >= tc.a.nodes.len {
			return true
		}
		parent := tc.a.node(parent_id)
		if parent.kind == .paren
			|| (parent.kind == .directive && parent.value == 'string_interp_format') {
			current = parent_id
			continue
		}
		if parent.kind == .expr_stmt && parent.children_count > 0
			&& tc.a.child(parent, 0) == current {
			current = parent_id
			continue
		}
		if parent.kind in [.block, .match_branch] && parent.children_count > 0
			&& tc.a.child(parent, parent.children_count - 1) == current {
			if parent.kind == .match_branch {
				// The branch conditions (children before the body) run before the borrowed tail,
				// so a condition like `delete_last(mut arr)` could empty the array first; reject
				// the borrow when any condition can mutate the source.
				n_conditions := if parent.value == 'else' { 0 } else { parent.value.int() }
				for i in 0 .. n_conditions {
					if !tc.array_accessor_borrow_sibling_is_stable(tc.a.child(parent, i)) {
						return false
					}
				}
			}
			current = parent_id
			continue
		}
		if parent.kind in [.if_expr, .match_stmt, .or_expr] {
			if parent.children_count > 0 {
				prerequisite_id := tc.a.child(parent, 0)
				if prerequisite_id != current
					&& !tc.array_accessor_borrow_sibling_is_stable(prerequisite_id) {
					return false
				}
			}
			current = parent_id
			continue
		}
		if parent.kind in [.field_init, .struct_init, .assoc, .array_literal, .array_init, .map_init] {
			if !tc.array_accessor_consumer_siblings_are_stable(parent, current) {
				return false
			}
			current = parent_id
			continue
		}
		if parent.kind == .call {
			if !tc.array_accessor_consumer_siblings_are_stable(parent, current) {
				return false
			}
			current = parent_id
			continue
		}
		if parent.kind == .return_stmt {
			return parent.children_count <= 1
				|| tc.array_accessor_consumer_siblings_are_stable(parent, current)
		}
		if parent.kind in [.prefix, .cast_expr, .is_expr] {
			wrapper_type := unalias_type(tc.resolve_type(parent_id))
			if tc.ownership_type_requires_destruction(wrapper_type)
				|| tc.array_accessor_type_contains_pointer(wrapper_type)
				|| !tc.array_accessor_consumer_siblings_are_stable(parent, current) {
				return false
			}
			current = parent_id
			continue
		}
		is_string_plus := parent.kind == .infix && parent.op == .plus
			&& unalias_type(tc.resolve_type(parent_id)) is String
		if parent.kind == .infix && !is_string_plus {
			wrapper_type := unalias_type(tc.resolve_type(parent_id))
			if tc.ownership_type_requires_destruction(wrapper_type)
				|| tc.array_accessor_type_contains_pointer(wrapper_type)
				|| tc.array_accessor_consumer_has_overloaded_operator(parent)
				|| !tc.array_accessor_consumer_siblings_are_stable(parent, current) {
				return false
			}
			current = parent_id
			continue
		}
		if !is_string_plus && parent.kind != .string_interp {
			return true
		}
		if !tc.array_accessor_consumer_siblings_are_stable(parent, current) {
			return false
		}
		current = parent_id
	}
	return true
}

fn (tc &TypeChecker) array_accessor_consumer_has_overloaded_operator(consumer &flat.Node) bool {
	for i in 0 .. consumer.children_count {
		mut seen := map[u32]bool{}
		if tc.array_accessor_type_has_overloaded_operator(tc.resolve_type(tc.a.child(consumer, i)), consumer.op, mut seen) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) array_accessor_membership_has_overloaded_equality(consumer &flat.Node) bool {
	if consumer.kind != .in_expr || consumer.children_count < 2 {
		return true
	}
	container_type := unalias_type(tc.resolve_type(tc.a.child(consumer, 1)))
	elem_type := match container_type {
		Array { *container_type.elem_type }
		ArrayFixed { *container_type.elem_type }
		else { unknown_type('non-array membership') }
	}
	mut seen := map[u32]bool{}
	return tc.array_accessor_type_has_overloaded_operator(elem_type, .eq, mut seen)
}

// comparison_calls_operator_method reports whether comparing values of `typ` with `op`
// calls a user defined operator method, also for their fields, elements or variants.
pub fn (tc &TypeChecker) comparison_calls_operator_method(typ &Type, op flat.Op) bool {
	mut seen := map[u32]bool{}
	return tc.array_accessor_type_has_overloaded_operator(typ, op, mut seen)
}

fn (tc &TypeChecker) array_accessor_type_has_overloaded_operator(typ &Type, op flat.Op, mut seen map[u32]bool) bool {
	raw := unwrap_pointer(typ)
	// `>`, `>=`, `<=` all lower to the type's `<` method (reversed/negated), and `!=`
	// lowers to `==`; normalize to the underlying operator so the overload is detected
	// however the comparison is spelled.
	semantic_op := match op {
		.ne { flat.Op.eq }
		.gt, .ge, .le { flat.Op.lt }
		else { op }
	}
	key := raw.source_type_id()
	// `seen` holds every type visited, not just the current path: the question is
	// whether any reachable type overloads the operator, and a type explored once
	// answers it. Forgetting types on the way back explored a type once per path,
	// exponential with empty interfaces, whose implementers are every type.
	if seen[key] {
		return false
	}
	seen[key] = true
	if (raw is Struct || raw is Alias) && tc.type_has_infix_operator_method(raw, semantic_op) {
		return true
	}
	if semantic_op != .eq {
		return false
	}
	match raw {
		Alias {
			return tc.array_accessor_type_has_overloaded_operator(raw.base_type, semantic_op, mut seen)
		}
		Array {
			return tc.array_accessor_type_has_overloaded_operator(raw.elem_type, semantic_op, mut seen)
		}
		ArrayFixed {
			return tc.array_accessor_type_has_overloaded_operator(raw.elem_type, semantic_op, mut seen)
		}
		Map {
			return tc.array_accessor_type_has_overloaded_operator(raw.key_type, semantic_op, mut seen)
				|| tc.array_accessor_type_has_overloaded_operator(raw.value_type, semantic_op, mut seen)
		}
		OptionType {
			return tc.array_accessor_type_has_overloaded_operator(raw.base_type, semantic_op, mut seen)
		}
		ResultType {
			return tc.array_accessor_type_has_overloaded_operator(raw.base_type, semantic_op, mut seen)
		}
		Struct {
			for field in tc.struct_fields_for_type(raw.source_type_id()) {
				if tc.array_accessor_type_has_overloaded_operator(field.typ, semantic_op, mut seen) {
					return true
				}
			}
		}
		Interface {
			for impl_name_source_id in tc.interface_impl_names(raw.source_type_id()) {
				if tc.array_accessor_type_has_overloaded_operator(tc.parse_type(impl_name_source_id), semantic_op, mut seen) {
					return true
				}
			}
		}
		SumType {
			base := tc.sum_base_name(raw.source_type_id())
			for variant_source_id in tc.sum_types.type_ids(base) or { []u32{} } {
				variant_source_id_5 := variant_source_id

				variant_type := tc.parse_type(tc.concrete_sum_variant_name(raw.source_type_id(), variant_source_id_5))
				if tc.array_accessor_type_has_overloaded_operator(variant_type, semantic_op, mut seen) {
					return true
				}
			}
		}
		else {}
	}
	return false
}

fn (tc &TypeChecker) array_accessor_consumer_siblings_are_stable(consumer &flat.Node, consumed_id flat.NodeId) bool {
	for i in 0 .. consumer.children_count {
		child_id := tc.a.child(consumer, i)
		if child_id != consumed_id {
			if consumer.kind == .string_interp
				&& tc.array_accessor_string_interp_part_can_run_user_code(child_id) {
				return false
			}
			if !tc.array_accessor_borrow_sibling_is_stable(child_id) {
				return false
			}
		}
	}
	return true
}

fn (tc &TypeChecker) array_accessor_string_interp_part_can_run_user_code(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return true
	}
	mut expr_id := id
	node := tc.a.node(id)
	if node.kind == .directive && node.value == 'string_interp_format' {
		if node.children_count == 0 {
			return true
		}
		expr_id = tc.a.child(node, 0)
	}
	mut seen := map[u32]bool{}
	return tc.array_accessor_stringifier_can_run_user_code(tc.resolve_type(expr_id), mut seen)
}

fn (tc &TypeChecker) array_accessor_stringifier_can_run_user_code(typ &Type, mut seen map[u32]bool) bool {
	clean := unwrap_pointer(typ)
	key := clean.source_type_id()
	if seen[key] {
		return false
	}
	seen[key] = true
	match clean {
		Alias, Array, ArrayFixed, Map, Struct, Interface, SumType, Enum {
			if tc.array_accessor_type_has_custom_str_method(clean) {
				return true
			}
		}
		else {}
	}
	match clean {
		Unknown {
			return true
		}
		Alias, OptionType {
			return tc.array_accessor_stringifier_can_run_user_code(clean.base_type, mut seen)
		}
		ResultType {
			// A result can dispatch through the concrete IError payload's str method.
			return true
		}
		Array, ArrayFixed {
			return tc.array_accessor_stringifier_can_run_user_code(clean.elem_type, mut seen)
		}
		Map {
			return tc.array_accessor_stringifier_can_run_user_code(clean.key_type, mut seen)
				|| tc.array_accessor_stringifier_can_run_user_code(clean.value_type, mut seen)
		}
		Struct {
			for field in tc.struct_fields_for_type(clean.source_type_id()) {
				if tc.array_accessor_stringifier_can_run_user_code(field.typ, mut seen) {
					return true
				}
			}
		}
		Interface {
			for impl_name_source_id_2 in tc.interface_impl_names(clean.source_type_id()) {
				if tc.array_accessor_stringifier_can_run_user_code(tc.parse_type(impl_name_source_id_2), mut seen) {
					return true
				}
			}
		}
		SumType {
			base := tc.sum_base_name(clean.source_type_id())
			for variant_source_id_2 in tc.sum_types.type_ids(base) or { return true } {
				variant_source_id_6 := variant_source_id_2

				variant_type := tc.parse_type(tc.concrete_sum_variant_name(clean.source_type_id(), variant_source_id_6))
				if tc.array_accessor_stringifier_can_run_user_code(variant_type, mut seen) {
					return true
				}
			}
		}
		MultiReturn {
			for item in clean.types {
				if tc.array_accessor_stringifier_can_run_user_code(item, mut seen) {
					return true
				}
			}
		}
		else {}
	}
	return false
}

fn (tc &TypeChecker) array_accessor_type_has_custom_str_method(typ &Type) bool {
	name := resolve_type_name_for_method(typ)
	if name == 0 {
		return false
	}
	method_name := tc.concrete_method_signature_key(name, 'str') or { return false }
	method_module := tc.fn_type_modules[method_name] or { return true }
	return method_module != 'builtin'
}

fn (tc &TypeChecker) array_accessor_borrow_sibling_is_stable(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .directive && node.value == 'string_interp_format' {
		for i in 0 .. node.children_count {
			if !tc.array_accessor_borrow_sibling_is_stable(tc.a.child(node, i)) {
				return false
			}
		}
		return true
	}
	if node.kind == .field_init {
		return node.children_count == 1
			&& tc.array_accessor_borrow_sibling_is_stable(tc.a.child(node, 0))
	}
	if node.kind == .struct_init && !tc.array_accessor_struct_init_defaults_are_stable(id, node) {
		return false
	}
	if node.kind in [.struct_init, .assoc, .array_literal, .array_init, .map_init] {
		for i in 0 .. node.children_count {
			if !tc.array_accessor_borrow_sibling_is_stable(tc.a.child(node, i)) {
				return false
			}
		}
		return true
	}
	if node.kind == .prefix && node.value == '...' && node.children_count > 0 {
		spread_type := unalias_type(tc.resolve_type(tc.a.child(node, 0)))
		mut clone_types := []Type{}
		match spread_type {
			Array {
				clone_types << spread_type.elem_type
			}
			ArrayFixed {
				clone_types << spread_type.elem_type
			}
			Map {
				clone_types << spread_type.key_type
				clone_types << spread_type.value_type
			}
			else {}
		}
		for clone_type in clone_types {
			mut seen := map[u32]bool{}
			if tc.array_accessor_clone_can_run_user_code(clone_type, mut seen) {
				return false
			}
		}
	}
	if node.kind in [.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.ident, .enum_val, .nil_literal, .none_expr, .sizeof_expr, .typeof_expr, .offsetof_expr] {
		return true
	}
	if node.kind == .selector && tc.array_accessor_method_value_clone_can_run_user_code(id) {
		return false
	}
	if node.kind !in [.paren, .selector, .index, .prefix, .cast_expr, .as_expr, .is_expr, .in_expr,
		.infix, .range] {
		return false
	}
	if node.kind == .index && node.children_count > 0 {
		if _ := tc.index_overload_call_info(tc.resolve_type(tc.a.child(node, 0)), false) {
			return false
		}
	}
	if node.kind == .in_expr && node.children_count > 1 {
		if tc.array_accessor_membership_has_overloaded_equality(node) {
			return false
		}
	}
	if node.kind == .infix && tc.array_accessor_consumer_has_overloaded_operator(node) {
		return false
	}
	for i in 0 .. node.children_count {
		if !tc.array_accessor_borrow_sibling_is_stable(tc.a.child(node, i)) {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) array_accessor_struct_init_defaults_are_stable(id flat.NodeId, node &flat.Node) bool {
	init_struct := struct_type_from_type(unalias_type(tc.resolve_type(id))) or { return true }
	init_name_id := tc.struct_init_field_lookup_name(node.source_value_id(), init_struct.source_type_id())
	fields := tc.struct_fields_for_init(init_name_id)
	mut supplied := map[string]bool{}
	for i in 0 .. node.children_count {
		field := tc.a.child_node(node, i)
		if field.kind != .field_init {
			continue
		}
		field_name := if field.value.len > 0 {
			field.value
		} else if i < fields.len {
			fields[i].name
		} else {
			''
		}
		if field_name.len > 0 {
			supplied[field_name] = true
		}
	}
	decl := tc.source_struct_decl_for_name(init_name_id) or { return true }
	for i in 0 .. decl.children_count {
		field := tc.a.child_node(decl, i)
		if field.kind != .field_decl || field.children_count == 0 || field.value in supplied {
			continue
		}
		if !tc.array_accessor_borrow_sibling_is_stable(tc.a.child(field, 0)) {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) array_accessor_method_value_clone_can_run_user_code(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .selector || node.children_count == 0 || !tc.expr_is_method_value(id) {
		return false
	}
	receiver_id := tc.a.child(node, 0)
	receiver_type := tc.resolve_type(receiver_id)
	mut receiver_is_by_value := false
	for method_name in receiver_method_name_candidates(unwrap_pointer(receiver_type), node.value, tc.cur_module) {
		if method_name !in tc.fn_param_types
			|| !tc.method_can_be_called_on_receiver(receiver_type, node.value, method_name) {
			continue
		}
		params := tc.fn_param_types[method_name]
		receiver_is_by_value = params.len > 0 && params[0] !is Pointer
		break
	}
	if !receiver_is_by_value {
		if receiver_struct := struct_type_from_type(unwrap_pointer(receiver_type)) {
			if info := tc.resolve_generic_struct_method(receiver_struct.source_type_id(), node.value) {
				receiver_is_by_value = info.params.len > 0 && info.params[0] !is Pointer
			}
		}
	}
	if !receiver_is_by_value || !tc.ownership_type_requires_destruction(receiver_type)
		|| tc.ownership_default_clone_missing_method(receiver_type) != none {
		return false
	}
	mut seen := map[u32]bool{}
	return tc.array_accessor_clone_can_run_user_code(receiver_type, mut seen)
}

fn (tc &TypeChecker) array_accessor_clone_can_run_user_code(typ &Type, mut seen map[u32]bool) bool {
	match typ {
		Alias {
			if tc.ownership_type_has_clone_method(typ) {
				return true
			}
			return tc.array_accessor_clone_can_run_user_code(typ.base_type, mut seen)
		}
		OptionType {
			return tc.array_accessor_clone_can_run_user_code(typ.base_type, mut seen)
		}
		ResultType, Interface {
			// Result error payloads and interface payloads use dynamic clone dispatch.
			return true
		}
		Array, ArrayFixed {
			return tc.array_accessor_clone_can_run_user_code(typ.elem_type, mut seen)
		}
		Map {
			return tc.array_accessor_clone_can_run_user_code(typ.key_type, mut seen)
				|| tc.array_accessor_clone_can_run_user_code(typ.value_type, mut seen)
		}
		Struct {
			if tc.ownership_type_has_clone_method(typ) {
				return true
			}
			if seen[typ.source_type_id()] {
				return false
			}
			seen[typ.source_type_id()] = true
			for field in tc.struct_fields_for_type(typ.source_type_id()) {
				if tc.array_accessor_clone_can_run_user_code(field.typ, mut seen) {
					return true
				}
			}
		}
		SumType {
			if tc.ownership_type_has_clone_method(typ) {
				return true
			}
			if seen[typ.source_type_id()] {
				return false
			}
			seen[typ.source_type_id()] = true
			base := tc.sum_base_name(typ.source_type_id())
			for variant_source_id_3 in tc.sum_types.type_ids(base) or { return true } {
				variant_source_id_7 := variant_source_id_3

				variant_type := tc.parse_type(tc.concrete_sum_variant_name(typ.source_type_id(), variant_source_id_7))
				if tc.array_accessor_clone_can_run_user_code(variant_type, mut seen) {
					return true
				}
			}
		}
		else {}
	}
	return false
}

fn (tc &TypeChecker) array_accessor_type_contains_pointer(typ &Type) bool {
	mut seen := map[u32]bool{}
	return tc.array_accessor_type_contains_pointer_inner(typ, mut seen)
}

fn (tc &TypeChecker) array_accessor_type_contains_pointer_inner(typ &Type, mut seen map[u32]bool) bool {
	match typ {
		Pointer {
			return true
		}
		Alias, OptionType, ResultType {
			return tc.array_accessor_type_contains_pointer_inner(typ.base_type, mut seen)
		}
		ArrayFixed {
			return tc.array_accessor_type_contains_pointer_inner(typ.elem_type, mut seen)
		}
		MultiReturn {
			for item in typ.types {
				if tc.array_accessor_type_contains_pointer_inner(item, mut seen) {
					return true
				}
			}
		}
		Struct {
			if seen[typ.source_type_id()] {
				return false
			}
			seen[typ.source_type_id()] = true
			for field in tc.struct_fields_for_type(typ.source_type_id()) {
				if tc.array_accessor_type_contains_pointer_inner(field.typ, mut seen) {
					return true
				}
			}
		}
		else {}
	}
	return false
}

// should_diagnose reports whether should diagnose applies in types.
fn (tc &TypeChecker) should_diagnose(id flat.NodeId) bool {
	return tc.should_diagnose_with_dependencies(id, true)
}

fn (tc &TypeChecker) should_diagnose_notice(id flat.NodeId) bool {
	return tc.should_diagnose_with_dependencies(id, false)
}

fn (tc &TypeChecker) should_diagnose_with_dependencies(id flat.NodeId, include_dependencies bool) bool {
	if tc.valid_diagnostic_fast {
		return false
	}
	// Deferred diagnostic passes may visit metadata retained for another target.
	if tc.cross_target_prefs != unsafe { nil } && tc.node_in_inactive_cross_comptime_branch(id) {
		return false
	}
	if int(id) < 0 || int(id) < tc.a.user_code_start {
		return false
	}
	if int(id) < tc.a.nodes.len && !tc.a.nodes[int(id)].pos.is_valid() && !tc.diagnose_unknown_calls {
		return false
	}
	if int(id) < tc.a.nodes.len && tc.a.nodes[int(id)].kind != .import_decl
		&& tc.node_is_on_multiple_module_import_line(id) {
		return false
	}
	if tc.fn_context.node_id >= 0 && tc.fn_context.node_id < tc.a.specialized_fn_nodes.len
		&& tc.a.specialized_fn_nodes[tc.fn_context.node_id] {
		if tc.checker_fixture_mode && tc.diagnostic_files.len > 0 {
			return tc.cur_file in tc.diagnostic_files
		}
		return true
	}
	if tc.current_fn_is_concrete_generic_receiver_specialization() {
		if tc.checker_fixture_mode && tc.diagnostic_files.len > 0 {
			return tc.cur_file in tc.diagnostic_files
		}
		return true
	}
	if tc.diagnostic_files.len == 0 {
		return true
	}
	if tc.cur_file in tc.diagnostic_files {
		return true
	}
	// Dependency code kept by a call from the selected files must not reach
	// code generation with a suppressed hard error. Keep notices and warnings
	// limited to the files the user owns, and ignore uncalled library bodies.
	if include_dependencies && !tc.checker_fixture_mode {
		qname := tc.current_checked_fn_qname() or { return false }
		return qname in tc.selected_file_called_fns
	}
	return false
}

// shadow_check_owns_file reports whether `file` is the project's own code, and
// so is a file whose author can act on this error.
//
// A global's bare name reaches into every module that gets compiled, including
// vlib and any third-party dependency, so ownership has to be decided by path.
// user_code_start cannot do it: the driver sets it right after builtin is
// parsed, before both the user's inputs and their imports, which leaves every
// dependency on the same side of the mark as the project itself.
//
// diagnostic_files alone is too narrow in the other direction -- for a project
// compiled as a directory it holds only the entry file, and a shadow inside one
// of the project's own modules is exactly the case worth reporting. So the
// project root and explicit private search roots extend it, the same way
// set_unsupported_generic_files extends diagnostics over a directory build.
fn (tc &TypeChecker) shadow_check_owns_file(file string) bool {
	if file == '' {
		return false
	}
	if is_module_cache_header(file) {
		// A warm header can embed generic bodies of a module that is not the
		// project's, and V3CACHE or VTMP may still place it under the project
		// root. Own it exactly when the sources it stands for are owned.
		source := tc.a.cached_header_sources[file] or { return false }
		return !is_module_cache_header(source) && tc.shadow_check_owns_file(source)
	}
	if file in tc.diagnostic_files {
		// Named on the command line, so the user is working on it whatever
		// directory it happens to live in.
		return true
	}
	if tc.shadow_diagnostic_root.len == 0 && tc.shadow_explicit_roots.len == 0 {
		// No root to judge by: fall back to the explicit selection, and to
		// "everything" only when no selection was made at all.
		return tc.diagnostic_files.len == 0
	}
	return shadow_roots_own_file(file, tc.shadow_diagnostic_root, tc.shadow_explicit_roots,
		tc.shadow_dependency_roots)
}

// is_module_cache_header reports whether `path` is a declaration header in the
// V3 module cache, parsed in place of a module's sources on a warm build.
pub fn is_module_cache_header(path string) bool {
	normalized := path.replace('\\', '/')
	return normalized.contains('/v3_module_cache_') && normalized.ends_with('.vh')
}

// shadow_roots_own_file reports whether `file` belongs to an explicit project
// root after nested installed-module roots have been excluded.
pub fn shadow_roots_own_file(file string, diagnostic_root string, explicit_roots []string, dependency_roots []string) bool {
	if file == '' {
		return false
	}
	// A path is matched both as written and resolved. A build tree assembled out
	// of symlinks -- Vinix compiles its kernel through one -- holds its sources
	// under the root only by their link paths, so resolving up front would place
	// the whole project outside itself; resolving is what catches a directory
	// reached through a symlink.
	return shadow_roots_own_resolved_file(os.abs_path(file), os.real_path(file), diagnostic_root,
		explicit_roots, dependency_roots)
}

// ShadowFileResolver resolves many source paths for shadow_roots_own_file with one
// working-directory lookup and one realpath per directory instead of per file.
pub struct ShadowFileResolver {
	wd string
mut:
	real_dirs map[string]string
}

// new_shadow_file_resolver returns a resolver bound to the current working directory.
pub fn new_shadow_file_resolver() ShadowFileResolver {
	return ShadowFileResolver{
		wd: os.getwd()
	}
}

// owns_file is shadow_roots_own_file with cached path resolution.
pub fn (mut r ShadowFileResolver) owns_file(file string, diagnostic_root string, explicit_roots []string, dependency_roots []string) bool {
	if file == '' {
		return false
	}
	return shadow_roots_own_resolved_file(r.abs_path(file), r.real_path(file), diagnostic_root,
		explicit_roots, dependency_roots)
}

// owns_resolved_file is owns_file for a file whose resolved path (os.real_path)
// the caller already has.
pub fn (r &ShadowFileResolver) owns_resolved_file(file string, real_file string, diagnostic_root string, explicit_roots []string, dependency_roots []string) bool {
	if file == '' {
		return false
	}
	return shadow_roots_own_resolved_file(r.abs_path(file), real_file, diagnostic_root,
		explicit_roots, dependency_roots)
}

// abs_path matches os.abs_path for the working directory captured by the resolver.
fn (r &ShadowFileResolver) abs_path(path string) string {
	npath := os.norm_path(path)
	if npath == '.' {
		return r.wd
	}
	if !os.is_abs_path(npath) {
		return os.norm_path(r.wd + os.path_separator + npath)
	}
	return npath
}

// real_path matches os.real_path for existing regular entries: resolving the
// directory once is equivalent when the final component is not a symlink.
fn (mut r ShadowFileResolver) real_path(file string) string {
	dir := os.dir(file)
	base := os.file_name(file)
	if dir.len == 0 || base in ['', '.', '..'] {
		return os.real_path(file)
	}
	st := os.lstat(file) or { return os.real_path(file) }
	if st.get_filetype() == .symbolic_link {
		return os.real_path(file)
	}
	real_dir := r.real_dirs[dir] or {
		resolved := os.real_path(dir)
		r.real_dirs[dir] = resolved
		resolved
	}
	if real_dir.len == 0 || !os.is_abs_path(real_dir) {
		return os.real_path(file)
	}
	return if real_dir.ends_with(os.path_separator) {
		real_dir + base
	} else {
		real_dir + os.path_separator + base
	}
}

fn shadow_roots_own_resolved_file(abs_file string, real_file string, diagnostic_root string, explicit_roots []string, dependency_roots []string) bool {
	if shadow_root_owns_file(abs_file, real_file, diagnostic_root, dependency_roots) {
		return true
	}
	for root in explicit_roots {
		if shadow_root_owns_file(abs_file, real_file, root, dependency_roots) {
			return true
		}
	}
	return false
}

fn shadow_root_owns_file(abs_file string, real_file string, root string, dependency_roots []string) bool {
	if !shadow_path_is_within(abs_file, real_file, root) {
		return false
	}
	// Subtract installed roots nested inside an owned root -- `$PWD/.vmodules` in
	// an isolated build does contain dependencies. An installed root that is an
	// ancestor of an owned root is different: the owned root wins, so developing
	// `~/.vmodules/my_package` still diagnoses its submodules.
	for dependency_root in dependency_roots {
		root_is_inside_dependency := shadow_path_is_within(root, root, dependency_root)
		if !root_is_inside_dependency
			&& shadow_path_is_within(abs_file, real_file, dependency_root) {
			return false
		}
	}
	return true
}

// shadow_path_is_within reports whether a file given by both its written and
// its resolved path lies in `dir`.
fn shadow_path_is_within(abs_file string, real_file string, dir string) bool {
	if dir == '' {
		return false
	}
	prefix := if dir.ends_with(os.path_separator) { dir } else { dir + os.path_separator }
	return abs_file == dir || abs_file.starts_with(prefix) || real_file == dir
		|| real_file.starts_with(prefix)
}

// record_global_shadow_error reports a local that shadows a global. The ordinary
// diagnostic filter limits errors to the files named on the command line, which
// for a project compiled as a directory is only its entry file -- so a shadow
// inside one of the project's own modules, which is where this happens, would
// never be reported. That per-file filter is widened to project-owned roots
// rather than dropped, so vlib and third-party dependencies stay out (see
// shadow_check_owns_file); the user-code bound stays too.
//
// The kind is `.duplicate_decl` rather than `.unknown_ident`: the name does
// resolve, it just resolves to the global. `.unknown_ident` errors are read
// elsewhere as "this name has no meaning, stop reporting on it", which would
// suppress later real errors on the same node.
fn (mut tc TypeChecker) record_global_shadow_error_at(id flat.NodeId, name string, pos token.Pos) {
	if int(id) < tc.a.user_code_start || int(id) >= tc.a.nodes.len {
		return
	}
	if !pos.is_valid() {
		return
	}
	file := tc.a.source_files[pos.id] or { return }
	if tc.translated_files[file.name] || !tc.shadow_check_owns_file(file.name) {
		return
	}
	if tc.global_shadow_probe {
		tc.global_shadow_probe_hit = true
		return
	}
	if tc.checker_fixture_mode && tc.global_decl_infers_type(name) {
		tc.record_notice_at(.duplicate_decl, 'the global variable named `${name}` already exists',
			id, pos)
		return
	}
	msg := 'variable `${name}` shadows a global variable'
	if tc.errors.any(it.kind == .duplicate_decl && it.msg == msg && it.pos == pos) {
		return
	}
	tc.errors << tc.make_type_error_at(.duplicate_decl, msg, id, pos)
}

fn (tc &TypeChecker) global_decl_infers_type(name string) bool {
	for index in tc.top_level_idx {
		node := tc.a.nodes[index]
		if node.kind != .global_decl {
			continue
		}
		for i in 0 .. node.children_count {
			field := tc.a.child_node(&node, i)
			if field.kind == .field_decl && field.value == name && field.typ == 0 {
				return true
			}
		}
	}
	return false
}

fn (mut tc TypeChecker) record_global_shadow_error(id flat.NodeId, name string) {
	if !tc.valid_node_id(id) {
		return
	}
	tc.record_global_shadow_error_at(id, name, tc.node_value_diagnostic_pos(id))
}

fn (tc &TypeChecker) global_receiver_id(node flat.Node) ?flat.NodeId {
	if node.kind != .fn_decl || node.children_count == 0 {
		return none
	}
	receiver_id := tc.a.child(&node, 0)
	receiver := tc.a.node(receiver_id)
	if receiver.kind != .param || receiver.op != .dot || receiver.value.len == 0 {
		return none
	}
	qname := tc.qualify_name(receiver.value)
	if receiver.value in tc.global_names || qname in tc.global_names {
		return receiver_id
	}
	return none
}

fn (tc &TypeChecker) file_has_global_receiver(file_name string) bool {
	for index in tc.top_level_idx {
		node := tc.a.nodes[index]
		if node.kind != .fn_decl {
			continue
		}
		file := tc.a.source_files[node.pos.id] or { continue }
		if file.name == file_name {
			if _ := tc.global_receiver_id(node) {
				return true
			}
		}
	}
	return false
}

// check_local_binding_global_shadowing reports a source-level local binding
// whose name is already used by a global. Compiler-supplied bindings do not
// have a source identifier and deliberately do not pass through this helper.
fn (mut tc TypeChecker) check_local_binding_global_shadowing(id flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	binding := tc.a.node(id)
	if binding.kind !in [.ident, .param] || binding.value.len == 0 || binding.value == '_' {
		return
	}
	if tc.global_names[binding.value] {
		tc.record_global_shadow_error(id, binding.value)
	}
}

// check_decl_lhs_global_shadowing reports every declared name in `node` that
// shadows a global. A multi-return or multi-value declaration is handled and
// returned on before the single-declaration checks run, so walking the left-hand
// side here is what covers `value, devices := make_pair()`.
fn (mut tc TypeChecker) check_decl_lhs_global_shadowing(node flat.Node) {
	for lhs_id in tc.multi_assign_lhs_ids(node) {
		tc.check_local_binding_global_shadowing(lhs_id)
	}
}

// check_generic_fn_body_global_shadowing inspects source bindings in an open
// generic body without type-checking expressions that need concrete types.
fn (mut tc TypeChecker) check_generic_fn_body_global_shadowing(node &flat.Node) {
	for i in 0 .. node.children_count {
		child_id := tc.a.child(node, i)
		if tc.a.node(child_id).kind != .param {
			tc.check_generic_body_node_global_shadowing(child_id)
		}
	}
}

// specializations_could_shadow_a_global reports whether a function binds a name of
// a global in some `$if` branch. A specialization binds no name that its template
// does not, and every other shadowing was reported when its function was checked,
// so without such a binding a check has no reason to specialize anything for this
// diagnostic. Zig (AstGen detectLocalShadowing) reports shadowing before any
// instantiation too.
pub fn (mut tc TypeChecker) specializations_could_shadow_a_global() bool {
	tc.global_shadow_probe = true
	tc.global_shadow_probe_hit = false
	defer {
		tc.global_shadow_probe = false
	}
	for fn_idx in tc.top_level_idx {
		node := tc.a.node(flat.NodeId(fn_idx))
		if node.kind == .fn_decl {
			tc.check_generic_fn_body_global_shadowing(node)
			if tc.global_shadow_probe_hit {
				return true
			}
		}
	}
	return false
}

// check_specialized_fn_global_shadowing inspects the concrete generic bodies
// after monomorphization has selected specialization-dependent `$if` branches.
pub fn (mut tc TypeChecker) check_specialized_fn_global_shadowing() {
	mut fn_indexes := []int{cap: tc.a.specialized_fn_nodes.len}
	for fn_idx, specialized in tc.a.specialized_fn_nodes {
		if specialized {
			fn_indexes << fn_idx
		}
	}
	fn_indexes.sort()
	old_file := tc.cur_file
	old_module := tc.cur_module
	for fn_idx in fn_indexes {
		if fn_idx >= 0 && fn_idx < tc.a.nodes.len && tc.a.nodes[fn_idx].kind == .fn_decl {
			tc.cur_file = tc.a.specialized_fn_files[fn_idx] or { old_file }
			tc.cur_module = tc.a.specialized_fn_modules[fn_idx] or { old_module }
			tc.check_generic_fn_body_global_shadowing(tc.a.node(flat.NodeId(fn_idx)))
		}
	}
	tc.cur_file = old_file
	tc.cur_module = old_module
}

fn (mut tc TypeChecker) check_generic_body_node_global_shadowing(id flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	// The shadowing scan records diagnostics without growing the AST.
	node := tc.a.node(id)
	match node.kind {
		.if_expr {
			if node.children_count > 0 {
				condition := tc.a.child_node(node, 0)
				if condition.kind == .decl_assign {
					for lhs_id in tc.if_guard_lhs_ids(condition) {
						tc.check_local_binding_global_shadowing(lhs_id)
					}
				}
			}
		}
		.decl_assign {
			tc.check_decl_lhs_global_shadowing(*node)
		}
		.for_in_stmt {
			if node.children_count >= 2 {
				tc.check_local_binding_global_shadowing(tc.a.child(node, 0))
				tc.check_local_binding_global_shadowing(tc.a.child(node, 1))
			}
		}
		.select_branch {
			if node.value == 'recv' && node.children_count > 0 {
				tc.check_local_binding_global_shadowing(tc.a.child(node, 0))
			}
		}
		.comptime_for {
			tc.check_comptime_for_global_shadowing(id, *node)
		}
		.comptime_if {
			if tc.global_shadow_probe {
				for i in 0 .. node.children_count {
					tc.check_generic_body_node_global_shadowing(tc.a.child(node, i))
				}
				return
			}
			take_then := tc.comptime_type_condition_value(node.value) or {
				// Portable output keeps all target-dependent branches for the C
				// preprocessor. A mixed type or metadata condition stays deferred
				// until the concrete clone folds its specialization-dependent part.
				if comptime_cond_has_target_flag(node.value)
					&& !comptime_cond_has_type_test(node.value)
					&& !comptime_cond_has_type_metadata(node.value) {
					for i in 0 .. node.children_count {
						tc.check_generic_body_node_global_shadowing(tc.a.child(node, i))
					}
				}
				return
			}
			branch_index := if take_then { 0 } else { 1 }
			if branch_index < node.children_count {
				tc.check_generic_body_node_global_shadowing(tc.a.child(node, branch_index))
			}
			return
		}
		.param {
			tc.check_local_binding_global_shadowing(id)
		}
		.lambda_expr {
			if node.children_count > 1 {
				for i in 0 .. node.children_count - 1 {
					tc.check_local_binding_global_shadowing(tc.a.child(node, i))
				}
			}
		}
		else {}
	}
	for i in 0 .. node.children_count {
		tc.check_generic_body_node_global_shadowing(tc.a.child(node, i))
	}
}

fn (tc &TypeChecker) current_fn_is_concrete_generic_receiver_specialization() bool {
	return tc.fn_context.concrete_generic_receiver_specialization
		&& tc.fn_context.generic_params.len == 0
}

// fn_value_is_concrete_generic_receiver_specialization derives the cached
// FunctionCheckContext flag from a declaration name without allocating: the
// receiver part (before the last dot) must be a concrete generic application
// (`Box[int].clone`).
fn fn_value_is_concrete_generic_receiver_specialization(value string) bool {
	dot := value.last_index_u8(`.`)
	if dot <= 1 || value[dot - 1] != `]` {
		return false
	}
	open := value.index_u8(`[`)
	return open >= 0 && open < dot
}

fn multiple_module_import_line_key(file_id int, line int) u64 {
	return (u64(u32(file_id)) << 32) | u64(u32(line))
}

fn source_line_has_multiple_module_imports(raw_line string) bool {
	line := raw_line.trim_left(' \t')
	if !line.starts_with('import ') {
		return false
	}
	mut cursor := 'import '.len
	for cursor < line.len && (is_import_ident_byte(line[cursor]) || line[cursor] == `.`) {
		cursor++
	}
	for cursor < line.len && line[cursor] in [` `, `\t`, `\r`] {
		cursor++
	}
	if cursor >= line.len || line[cursor] == `{` || line[cursor..].starts_with('as ') {
		return false
	}
	return line[cursor] == `,` || is_import_ident_byte(line[cursor])
}

fn (mut tc TypeChecker) index_multiple_module_import_lines(a &flat.FlatAst) {
	tc.multiple_module_import_lines = map[u64]bool{}
	tc.source_texts_by_file = map[string]string{}
	tc.source_texts_by_id = map[int]string{}
	tc.malformed_const_source_states = []u8{}
	tc.import_line_indexed_files = map[int]bool{}
	tc.index_module_import_lines_of_new_files(a)
}

// index_module_import_lines_of_new_files indexes the files the checker has
// not indexed yet.
fn (mut tc TypeChecker) index_module_import_lines_of_new_files(a &flat.FlatAst) {
	mut scans := []ImportLineScan{}
	mut dense_file_id := tc.malformed_const_source_states.len - 1
	// Parser file ids are dense. Sparse ids supplied by tools retain the fallback
	// rather than making this diagnostic filter allocate an oversized table.
	dense_limit := a.source_files.len * 2 + 64
	for file_id, file in a.source_files {
		if tc.import_line_indexed_files[file_id] {
			continue
		}
		tc.import_line_indexed_files[file_id] = true
		if file_id >= 0 && file_id <= dense_limit && file_id > dense_file_id {
			dense_file_id = file_id
		}
		// The parser may have kept the text it read (flat.FlatAst.source_texts).
		has_source := file_id in a.source_texts
		scans << ImportLineScan{
			file_id:    file_id
			name:       file.name
			has_source: has_source
			source:     if has_source { a.source_texts[file_id] } else { '' }
		}
	}
	if dense_file_id >= tc.malformed_const_source_states.len {
		tc.malformed_const_source_states << []u8{len: dense_file_id + 1 - tc.malformed_const_source_states.len}
	}
	// Reading and scanning one file does not depend on the others. The pool's
	// threads keep what they allocate, so the texts outlive the batch.
	pool := checker_worker_pool(a)
	// The index preparation batch may have scanned exactly these files already.
	prescanned := tc.import_line_prescans.len > 0
		&& import_line_scans_match(scans, tc.import_line_prescans)
	if prescanned {
		scans = tc.import_line_prescans
	}
	tc.import_line_prescans = []ImportLineScan{}
	if prescanned {
		// Nothing left to scan.
	} else if !isnil(pool) && pool.size() > 0 && scans.len > 1 {
		queue := chan int{cap: scans.len}
		for i in 0 .. scans.len {
			queue <- i
		}
		queue.close()
		n_jobs := int_min(pool.size() + 1, scans.len)
		args := ImportLineScanArgs{
			scans: unsafe { voidptr(&scans) }
			queue: queue
		}
		mut tasks := []workers.Task{cap: n_jobs}
		for job in 0 .. n_jobs {
			tasks << workers.Task{
				run:        import_line_scan_thread
				arg:        unsafe { voidptr(&args) }
				force_sync: job == 0
			}
		}
		pool.run(tasks)
	} else {
		for mut scan in scans {
			scan.run()
		}
	}
	mut duplicate_names := map[string]bool{}
	for scan in scans {
		if !scan.read {
			continue
		}
		if scan.name in tc.source_texts_by_file {
			duplicate_names[scan.name] = true
		}
		tc.source_texts_by_file[scan.name] = scan.source
		tc.source_texts_by_id[scan.file_id] = scan.source
		if scan.file_id >= 0 && scan.file_id < tc.malformed_const_source_states.len {
			tc.malformed_const_source_states[scan.file_id] = if scan.has_cosnt {
				u8(2)
			} else {
				u8(1)
			}
		}
		for line in scan.lines {
			tc.multiple_module_import_lines[multiple_module_import_line_key(scan.file_id, line)] = true
		}
	}
	if duplicate_names.len > 0 {
		// The diagnostic reads by filename. Different ids for one filename can
		// therefore see another id's text, including an earlier indexed file.
		for file_id, file in a.source_files {
			if file_id >= 0 && file_id < tc.malformed_const_source_states.len
				&& duplicate_names[file.name] {
				tc.malformed_const_source_states[file_id] = 0
			}
		}
	}
}

// ImportLineScan is the source text of one file and the lines of it that
// module_import_lines reports.
struct ImportLineScan {
	file_id int
	name    string
	// Set when `source` already holds the text of the file, so run does not read it.
	has_source bool
mut:
	read   bool
	source string
	lines  []int
	// The text holds the misspelled keyword `cosnt` somewhere (see
	// malformed_const_source_states).
	has_cosnt bool
	// run was called.
	scanned bool
}

// new_import_line_prescans lists every source file of `a` for a scan that
// runs before index_module_import_lines_of_new_files asks for it.
fn new_import_line_prescans(a &flat.FlatAst) []ImportLineScan {
	mut scans := []ImportLineScan{cap: a.source_files.len}
	for file_id, file in a.source_files {
		has_source := file_id in a.source_texts
		scans << ImportLineScan{
			file_id:    file_id
			name:       file.name
			has_source: has_source
			source:     if has_source { a.source_texts[file_id] } else { '' }
		}
	}
	return scans
}

// import_line_scans_match reports whether `prescans` holds the finished scans
// of exactly the files of `scans`, in their order.
fn import_line_scans_match(scans []ImportLineScan, prescans []ImportLineScan) bool {
	if scans.len != prescans.len {
		return false
	}
	for i, scan in scans {
		prescan := prescans[i]
		if !prescan.scanned || prescan.file_id != scan.file_id || prescan.has_source != scan.has_source
			|| prescan.name != scan.name {
			return false
		}
	}
	return true
}

fn (mut scan ImportLineScan) run() {
	scan.scanned = true
	if !scan.has_source {
		scan.source = os.read_file(scan.name) or { return }
	}
	scan.read = true
	scan.lines = module_import_lines(scan.source)
	scan.has_cosnt = source_has_cosnt(scan.source)
}

// source_has_cosnt is `source.contains('cosnt')`. It looks for the pair `sn`,
// which source code rarely has, and then at the letters around it: a search
// from the first letter stops at every `c` of the text.
@[direct_array_access]
fn source_has_cosnt(source string) bool {
	mut from := 2
	for from < source.len {
		at := source.index_after_('sn', from)
		if at < 0 {
			break
		}
		if at + 2 < source.len && source[at - 2] == `c` && source[at - 1] == `o`
			&& source[at + 2] == `t` {
			return true
		}
		from = at + 1
	}
	return false
}

struct ImportLineScanArgs {
	scans voidptr // &[]ImportLineScan
	queue chan int
}

fn import_line_scan_thread(arg voidptr) voidptr {
	args := unsafe { &ImportLineScanArgs(arg) }
	mut scans := unsafe { &[]ImportLineScan(args.scans) }
	for {
		i := <-args.queue or { break }
		unsafe { scans[i].run() }
	}
	return unsafe { nil }
}

// module_import_lines returns the numbers of the lines of `source` that
// source_line_has_multiple_module_imports holds. Only a line that starts with
// `import ` can, so it looks at the lines where that word starts, not at each
// line of the file.
@[direct_array_access]
fn module_import_lines(source string) []int {
	mut lines := []int{}
	mut line_number := 1
	mut line_start := 0
	// Every newline before `counted` is in `line_number` already.
	mut counted := 0
	// Search the rarer `p` first, then check the preceding `im` bytes.
	mut from := 2
	for {
		tail := source.index_after_('port ', from)
		if tail < 0 {
			break
		}
		from = tail + 1
		if source[tail - 2] != `i` || source[tail - 1] != `m` {
			continue
		}
		at := tail - 2
		for {
			newline := source.index_after_('\n', counted)
			if newline < 0 || newline >= at {
				break
			}
			line_number++
			line_start = newline + 1
			counted = newline + 1
		}
		counted = at
		mut indented := true
		for i in line_start .. at {
			if source[i] != ` ` && source[i] != `\t` {
				indented = false
				break
			}
		}
		if indented {
			line_end := source.index_after_('\n', at)
			if source_line_has_multiple_module_imports(source[line_start..if line_end < 0 {
				source.len
			} else {
				line_end
			}]) {
				lines << line_number
			}
		}
	}
	return lines
}

fn (tc &TypeChecker) node_is_on_multiple_module_import_line(id flat.NodeId) bool {
	if tc.multiple_module_import_lines.len == 0 {
		return false
	}
	pos := tc.a.node(id).pos
	file := tc.a.source_files[pos.id] or { return false }
	if pos.offset < 0 || pos.offset > file.size {
		return false
	}
	line := file.position(pos).line
	return multiple_module_import_line_key(pos.id, line) in tc.multiple_module_import_lines
}

fn (tc &TypeChecker) should_diagnose_unsupported_generic(id flat.NodeId) bool {
	if tc.should_diagnose(id) {
		return true
	}
	if int(id) < 0 || int(id) < tc.a.user_code_start {
		return false
	}
	if tc.diagnostic_files.len == 0 {
		return false
	}
	return tc.diagnostic_files['generic:' + tc.cur_file]
}

// should_diagnose_unknown_call reports whether should diagnose unknown call applies in types.
fn (tc &TypeChecker) should_diagnose_unknown_call(id flat.NodeId) bool {
	return tc.diagnose_unknown_calls && tc.should_diagnose(id)
}

fn (tc &TypeChecker) ident_resolves_to_value(name string) bool {
	return tc.cur_scope.contains_id(flat.source_type_id(name))
}

fn (tc &TypeChecker) sum_fn_variant_for_arg_count(typ Type, arg_count int) ?FnType {
	clean := unalias_and_unwrap_pointer_type(typ)
	if clean !is SumType {
		return none
	}
	clean_name_id := clean.source_type_id()
	base := tc.sum_base_name(clean_name_id)
	variants := tc.sum_types.type_ids(base) or { return none }
	for variant_id in variants {
		concrete_source_id_2 := tc.concrete_sum_variant_name(clean_name_id, variant_id)

		variant_type := tc.parse_type(concrete_source_id_2)
		if fn_type := fn_type_from_type(variant_type) {
			if fn_type.params.len == arg_count {
				return fn_type
			}
		}
	}
	return none
}

fn (tc &TypeChecker) imported_fn_key(module_name string, fn_name string) ?string {
	full_name := '${module_name}.${fn_name}'
	if full_name in tc.fn_ret_types {
		return full_name
	}
	module_base := module_name.all_after_last('.')
	if module_base != module_name {
		short_name := '${module_base}.${fn_name}'
		if short_name in tc.fn_ret_types {
			return short_name
		}
	}
	return none
}

// resolve_call_info resolves resolve call info information for types.
@[direct_array_access]
fn (mut tc TypeChecker) resolve_call_info(id flat.NodeId, node flat.Node) ?CallInfo {
	if node.children_count == 3 && tc.c_va_macro_call_name(node) == 'C.va_arg' {
		type_arg_id := tc.call_arg_value(tc.a.child(&node, 1))
		type_name_source_id_3 := tc.generic_call_type_arg_name(type_arg_id)
		target_type := tc.parse_type(type_name_source_id_3)
		if type_name_source_id_3 != 0 && target_type !is Unknown && !type_contains_unknown(target_type) {
			return CallInfo{
				name:         'C.va_arg'
				params:       [builtin_voidptr_type, builtin_voidptr_type]
				return_type:  target_type
				params_known: true
			}
		}
	}
	idx := int(id)
	mut memo := tc.body_resolve_memo
	// A grouped type-pattern match checks the same branch body once for each
	// smartcast variant. Receiver call resolution is therefore contextual for
	// calls on that subject and must not reuse the first variant's CallInfo.
	context_stable := !tc.call_has_smartcast_receiver(node)
	if context_stable && !isnil(tc.storage_query_probe) {
		if info := tc.storage_query_probe_checked_call_info(id) { return info }
	}
	if context_stable && tc.memo_call_info && !isnil(memo) && memo.active && idx >= memo.lo
		&& idx <= memo.hi {
		slot := idx & 2047
		if memo.call_generations[slot] == memo.call_generation && memo.call_ids[slot] == idx {
			return memo.call_infos[slot]
		}
		info := tc.resolve_call_info_uncached(id, node) or { return none }
		if info.params_known && !type_contains_unknown(info.return_type) {
			mut stable := true
			for param in info.params {
				if type_contains_unknown(param) {
					stable = false
					break
				}
			}
			if stable {
				memo.call_ids[slot] = idx
				memo.call_infos[slot] = info
				memo.call_generations[slot] = memo.call_generation
			}
		}
		return info
	}
	return tc.resolve_call_info_uncached(id, node)
}

fn (tc &TypeChecker) call_has_smartcast_receiver(node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return false
	}
	return tc.smartcast_type(tc.a.child(fn_node, 0)) != none
}

// name_has_local_binding reports whether `name` is bound in the current function's
// scope: a local variable or parameter there shadows a function of that name.
fn (tc &TypeChecker) name_has_local_binding(name string) bool {
	if tc.cur_scope == unsafe { nil } {
		return false
	}
	name_id := flat.source_type_existing_id(name) or { return false }
	if _ := tc.cur_scope.lookup_id(name_id) {
		return true
	}
	return false
}

@[direct_array_access]
fn (mut tc TypeChecker) resolve_call_info_uncached(id flat.NodeId, node flat.Node) ?CallInfo {
	if node.children_count == 0 {
		return none
	}
	fn_node := tc.a.node(tc.a.child(&node, 0))
	if fn_node.kind == .selector && '__v3_comptime_method_selector' in fn_node.generic_params()
		&& fn_node.typ != 0 {
		return CallInfo{
			name:         fn_node.value
			params:       []Type{}
			return_type:  tc.parse_type(fn_node.typ)
			has_receiver: true
			params_known: false
		}
	}
	if info := tc.resolve_generic_call_info(id, fn_node, false) {
		return info
	}
	if fn_node.kind == .selector && fn_node.children_count > 0 {
		base_id := tc.a.child(fn_node, 0)
		if base_type := tc.lexical_match_smartcast_type(base_id) {
			for method_name in receiver_method_name_candidates(base_type, fn_node.value, tc.cur_module) {
				if method_name !in tc.fn_ret_types
					|| !tc.method_can_be_called_on_receiver(base_type, fn_node.value, method_name) {
					continue
				}
				if checker_is_raw_collection_method_name(method_name, 'array.')
					|| checker_is_raw_collection_method_name(method_name, 'map.') {
					// The builtin signatures return the untyped `array`/`map` (and lack
					// `map`'s mapper result type). Let the collection paths below type them.
					continue
				}
				return tc.call_info(method_name, true)
			}
		}
	}
	if fn_node.kind == .index && fn_node.children_count > 0 {
		callee_id := tc.a.child(&node, 0)
		fn_type := tc.resolve_type(callee_id)
		if fn_typ := fn_type_from_type(fn_type) {
			return CallInfo{
				name:         ''
				params:       fn_typ.params.map(*it.typ)
				return_type:  fn_typ.return_type
				is_variadic:  tc.expr_is_variadic_fn_value(callee_id)
				params_known: true
			}
		}
		if unresolved_generic_receiver_type(fn_type) {
			return CallInfo{
				name:         ''
				params:       []Type{}
				return_type:  Type(Unknown{
					reason: 'generic callable'
				})
				params_known: false
			}
		}
	}
	if fn_node.kind == .ident {
		if fn_node.value.contains('.') {
			module_alias := fn_node.value.all_before('.')
			fn_name := fn_node.value.all_after('.')
			if resolved_mod := tc.resolve_import_alias(module_alias) {
				if imported_name := tc.imported_fn_key(resolved_mod, fn_name) {
					return tc.call_info(imported_name, false)
				}
			}
		}
		fn_id := tc.a.child(&node, 0)
		mut binding_type := builtin_void_type
		mut is_local_binding := false
		if typ := tc.cur_scope.lookup_id(fn_node.name_id()) {
			binding_type = typ
			is_local_binding = true
		} else if typ := tc.file_scope.lookup_id(fn_node.name_id()) {
			binding_type = typ
		} else if typ := tc.const_type_for_name(fn_node.value) {
			binding_type = typ
		}
		mut fn_type := builtin_void_type
		mut is_smartcasted := false
		if smart_type := tc.smartcast_type(fn_id) {
			fn_type = smart_type
			is_smartcasted = true
		} else {
			fn_type = binding_type
		}
		if fn_typ := fn_type_from_type(fn_type) {
			actual_count := node.children_count - 1
			selected := if !is_smartcasted && fn_typ.params.len != actual_count {
				tc.sum_fn_variant_for_arg_count(binding_type, actual_count) or { fn_typ }
			} else {
				fn_typ
			}
			// A local function value shadows the functions of its name: only its own
			// type says whether it is variadic, not a declaration found by the name.
			is_variadic := if is_local_binding && !is_smartcasted {
				selected.is_variadic || tc.current_binding_is_variadic_fn_value_local(fn_node.value)
			} else {
				tc.expr_is_variadic_fn_value(fn_id)
			}
			return CallInfo{
				name:         ''
				params:       selected.params.map(*it.typ)
				return_type:  selected.return_type
				is_variadic:  is_variadic
				params_known: true
			}
		}
		if fn_type is Unknown || unresolved_generic_receiver_type(fn_type) {
			return CallInfo{
				name:         ''
				params:       []Type{}
				return_type:  Type(Unknown{
					reason: 'generic callable'
				})
				params_known: false
			}
		}
	}
	if fn_node.kind !in [.ident, .selector] {
		fn_type := tc.resolve_type(tc.a.child(&node, 0))
		if fn_typ := fn_type_from_type(fn_type) {
			return CallInfo{
				name:         ''
				params:       fn_typ.params.map(*it.typ)
				return_type:  fn_typ.return_type
				is_variadic:  fn_typ.is_variadic
				params_known: true
			}
		}
	}
	if fn_node.kind == .selector {
		base_id := tc.a.child(fn_node, 0)
		base_node := tc.a.nodes[int(base_id)]
		base_is_imported_module := base_node.kind == .ident
			&& !tc.ident_resolves_to_value(base_node.value)
			&& tc.resolve_import_alias(base_node.value) != none
		// A selector on an imported module is a direct module function before it is
		// considered as a function-valued field/constant. Keeping the qualified
		// CallInfo is also required by decode calls whose result type is inferred
		// from the leading type argument.
		if base_is_imported_module {
			if resolved_mod := tc.resolve_import_alias(base_node.value) {
				if imported_name := tc.imported_fn_key(resolved_mod, fn_node.value) {
					if info := tc.decode_call_info_from_type_arg(node, imported_name, false) {
						return info
					}
					return tc.call_info(imported_name, false)
				}
			}
		}
		if base_node.kind == .call {
			// A receiver call with a known concrete type has been checked:
			// checking it again re-checks every earlier link of a method
			// chain (`a.f(x).f(y).f(z)`), at a cost that doubles with each
			// link. Its diagnostics still run where its call is visited.
			checked := if cached := tc.cached_expr_type(base_id) {
				!type_contains_unknown(cached) && !generic_semantic_type_has_placeholder(cached)
			} else {
				false
			}
			if !checked {
				tc.check_node(base_id)
			}
		}
		callee_id := tc.a.child(&node, 0)
		if tc.integer_literal_source(base_id) != none {
			literal_method := 'int_literal.${fn_node.value}'
			if literal_method in tc.fn_ret_types {
				return tc.call_info(literal_method, true)
			}
		}
		// Resolve the declared field/global/const type once for both the plain and
		// the Option/Result-wrapped function value checks.
		declared_value_type := tc.selector_declared_value_type_at(tc.a.child(&node, 0), fn_node) or {
			builtin_void_type
		}
		if fn_typ := fn_type_from_type(declared_value_type) {
			return CallInfo{
				name:         ''
				params:       fn_typ.params.map(*it.typ)
				return_type:  fn_typ.return_type
				is_variadic:  tc.expr_is_variadic_fn_value(callee_id)
				params_known: true
			}
		}
		mut use_resolved_fn_value_call := base_is_imported_module
		if _ := wrapped_fn_type_from_type(declared_value_type) {
			use_resolved_fn_value_call = true
		}
		if use_resolved_fn_value_call {
			mut callee_type := tc.resolve_type(callee_id)
			if smart_type := tc.smartcast_type(callee_id) {
				callee_type = smart_type
			}
			if fn_typ := fn_type_from_type(callee_type) {
				return CallInfo{
					name:         ''
					params:       fn_typ.params.map(*it.typ)
					return_type:  fn_typ.return_type
					is_variadic:  tc.expr_is_variadic_fn_value(callee_id)
					params_known: true
				}
			}
		}
		if base_node.kind == .ident && base_node.value == 'C' {
			c_name := 'C.${fn_node.value}'
			if c_name in tc.fn_ret_types {
				return tc.call_info(c_name, false)
			}
			return none
		}
		if base_node.kind == .ident {
			base_is_value := tc.ident_resolves_to_value(base_node.value)
			if !base_is_value {
				if resolved_mod := tc.resolve_import_alias(base_node.value) {
					if imported_name := tc.imported_fn_key(resolved_mod, fn_node.value) {
						if info := tc.decode_call_info_from_type_arg(node, imported_name, false) {
							return info
						}
						return tc.call_info(imported_name, false)
					}
				}
				if base_node.value == tc.cur_module {
					mod_name := '${tc.cur_module}.${fn_node.value}'
					if mod_name in tc.fn_ret_types {
						if info := tc.decode_call_info_from_type_arg(node, mod_name, false) {
							return info
						}
						return tc.call_info(mod_name, false)
					}
				}
				if static_name := tc.static_assoc_fn_key_for_base(base_node.source_value_id(), fn_node.value) {
					return tc.call_info(static_name, false)
				}
				qbase := tc.qualify_type_name(base_node.source_value_id())
				if fn_node.value == 'from_string' {
					if enum_name_source_id := tc.resolve_enum_name(base_node.source_value_id()) {
						return CallInfo{
							name:         ''
							params:       tarr1(builtin_string_type)
							return_type:  Type(OptionType{
								base_type: tc.intern_type_reference(Type(Enum{
									name_id: enum_name_source_id
									is_flag: enum_name_source_id in tc.flag_enums
								}))
							})
							params_known: true
						}
					}
				}
				if fn_node.value == 'zero' && qbase in tc.flag_enums {
					return CallInfo{
						name:         ''
						params:       []Type{}
						return_type:  Type(Enum{
							name_id: qbase
							is_flag: true
						})
						params_known: true
					}
				}
				if fn_node.value == 'from' && tc.active_generic_param(base_node.value) {
					return CallInfo{
						name:         ''
						params:       tarr1(Type(Unknown{
							reason: 'enum from input'
						}))
						// A generic parameter name is never empty.
						return_type:  tc.parse_type(flat.source_type_composition_one(.result,
							base_node.source_value_id()))
						params_known: true
					}
				}
				if fn_node.value == 'from' && qbase in tc.enum_names {
					return tc.enum_from_call_info(qbase)
				}
				if fn_node.value == 'from' {
					enum_name_id := tc.resolve_enum_name(base_node.source_value_id()) or { u32(0) }
					if enum_name_id != 0 {
						return tc.enum_from_call_info(enum_name_id)
					}
				}
			}
		} else if base_node.kind == .selector {
			if method_name := tc.module_const_receiver_method_name(base_node, fn_node.value) {
				// Raw collection declarations erase their element types. Let the
				// collection-specific path below specialize their receiver and result
				// from the imported constant's concrete type.
				if !checker_is_raw_collection_method_name(method_name, 'array.')
					&& !checker_is_raw_collection_method_name(method_name, 'map.') {
					return tc.call_info(method_name, true)
				}
			}
			inner := tc.a.child_node(base_node, 0)
			if inner.kind == .ident {
				mod_name := tc.resolve_import_alias(inner.value) or { inner.value }
				type_name_id := flat.source_type_composition_two(.qualified, flat.source_type_id(mod_name),
					base_node.source_value_id())
				// A type-qualified call selects the static declaration, even when an
				// instance method has the same name with different visibility or arguments.
				if static_name := tc.static_assoc_fn_key_for_base(type_name_id, fn_node.value) {
					return tc.call_info(static_name, false)
				}
				full_name := '${mod_name}.${base_node.value}.${fn_node.value}'
				if full_name in tc.fn_ret_types {
					return tc.call_info(full_name, false)
				}
				if fn_node.value == 'from_string' {
					if enum_name_source_id := tc.resolve_enum_name(type_name_id) {
						return CallInfo{
							name:         ''
							params:       tarr1(builtin_string_type)
							return_type:  Type(OptionType{
								base_type: tc.intern_type_reference(Type(Enum{
									name_id: enum_name_source_id
									is_flag: enum_name_source_id in tc.flag_enums
								}))
							})
							params_known: true
						}
					}
				}
				if fn_node.value == 'from' {
					if enum_name_source_id := tc.resolve_enum_name(type_name_id) {
						return tc.enum_from_call_info(enum_name_source_id)
					}
				}
			}
		}
		if fn_typ := tc.selector_const_fn_type(fn_node) {
			return CallInfo{
				name:         ''
				params:       fn_typ.params.map(*it.typ)
				return_type:  fn_typ.return_type
				params_known: true
			}
		}
		base_type := tc.selector_fn_base_type(base_id) or { tc.resolve_type(base_id) }
		if base_node.kind == .ident && tc.binding_is_strings_builder(base_node.value) {
			for method_name in ['strings.Builder.${fn_node.value}', 'Builder.${fn_node.value}'] {
				if method_name in tc.fn_ret_types {
					return tc.call_info(method_name, true)
				}
			}
		}
		if fn_typ := tc.selector_field_fn_type(fn_node, base_type) {
			return CallInfo{
				name:         ''
				params:       fn_typ.params.map(*it.typ)
				return_type:  fn_typ.return_type
				params_known: true
			}
		}
		clean := unwrap_all_pointers(base_type)
		if fn_node.value in ['type_name', 'type_idx'] && tc.receiver_is_sum_type(clean) {
			return CallInfo{
				name:         ''
				params:       tarr1(base_type)
				return_type:  if fn_node.value == 'type_name' {
					builtin_string_type
				} else {
					builtin_int_type
				}
				has_receiver: true
				params_known: true
			}
		}
		if clean is Interface && fn_node.value in ['type_name', 'type_idx'] {
			return CallInfo{
				name:         '${clean.name()}.${fn_node.value}'
				params:       tarr1(base_type)
				return_type:  if fn_node.value == 'type_name' {
					builtin_string_type
				} else {
					builtin_int_type
				}
				has_receiver: true
				params_known: true
			}
		}
		if fn_node.value == 'clone' && unresolved_generic_receiver_type(clean) {
			return CallInfo{
				name:         ''
				params:       tarr1(base_type)
				return_type:  base_type
				has_receiver: true
				params_known: true
			}
		}
		if fn_node.value == 'wait' {
			if ret_type := tc.thread_wait_return_type(base_type) {
				return CallInfo{
					name:         ''
					params:       tarr1(base_type)
					return_type:  ret_type
					has_receiver: true
					params_known: true
				}
			}
		}
		if info := tc.pointer_builtin_method_call_info(base_type, fn_node.value) {
			return info
		}
		if clean is Channel {
			match fn_node.value {
				'close' {
					return CallInfo{
						name:         'chan.close'
						params:       tarr2(base_type, tc.parse_type(ierror_source_interface_name))
						return_type:  builtin_void_type
						has_receiver: true
						is_variadic:  true
						params_known: true
					}
				}
				'try_push' {
					return CallInfo{
						name:         '${base_type.name()}.try_push'
						params:       tarr2(base_type, Type(Pointer{
							base_type: clean.elem_type
						}))
						return_type:  tc.parse_type(checker_source_chan_state)
						has_receiver: true
						params_known: true
					}
				}
				'try_pop' {
					return CallInfo{
						name:         '${base_type.name()}.try_pop'
						params:       tarr2(base_type, Type(Pointer{
							base_type: clean.elem_type
						}))
						return_type:  tc.parse_type(checker_source_chan_state)
						has_receiver: true
						params_known: true
					}
				}
				else {}
			}
		}
		if clean is String && fn_node.value == 'hex' && tc.is_builtin_hex_receiver(base_type) {
			return CallInfo{
				name:         'string.hex'
				params:       tarr1(base_type)
				return_type:  builtin_string_type
				has_receiver: true
				params_known: true
			}
		}
		if info := tc.builtin_receiver_method_call_info(base_type, fn_node.value) {
			return info
		}
		if info := tc.current_receiver_param_method_call_info(base_id, fn_node.value) {
			return info
		}
		if clean is Alias {
			// Methods declared on an alias take precedence over methods inherited
			// from its underlying collection. In particular, a fixed-array alias
			// can provide a clone() that preserves the alias type instead of using
			// the builtin fixed-array clone, which returns a dynamic array.
			for mname in receiver_method_name_candidates(clean, fn_node.value, tc.cur_module) {
				if checker_is_raw_collection_method_name(mname, 'array.')
					|| checker_is_raw_collection_method_name(mname, 'map.')
					|| mname !in tc.fn_ret_types {
					continue
				}
				if !tc.method_can_be_called_on_receiver(base_type, fn_node.value, mname) {
					continue
				}
				return tc.call_info(mname, true)
			}
			// Walk the whole alias chain, like V1: with `type B = A` and `type C = B`,
			// a `C` receiver also calls the methods declared on `B` and on `A`.
			mut alias_level := clean
			for _ in 0 .. 64 {
				// The semantic alias payload can be the open generic form after a
				// declaration-module parse. Reparse the recorded target text in the
				// caller so `type Vec = vec.Vec3[f64]` retains its concrete argument
				// when resolving inherited methods such as `Vec.cross()`.
				alias_target_type := if target_source_id := tc.alias_target_type_text(alias_level.source_type_id()) {
					target_source_id_2 := target_source_id

					tc.parse_type(target_source_id_2)
				} else {
					alias_level.base_type
				}
				alias_target_name := resolve_type_name_for_method(alias_target_type)
				if alias_target_name != 0 {
					if info := tc.resolve_generic_struct_method(alias_target_name, fn_node.value) {
						return info
					}
					if info := tc.embedded_method_call_info(alias_target_name, fn_node.value) {
						return info
					}
					for mname in receiver_method_name_candidates(alias_level.base_type, fn_node.value, tc.cur_module) {
						if checker_is_raw_collection_method_name(mname, 'array.')
							|| checker_is_raw_collection_method_name(mname, 'map.')
							|| mname !in tc.fn_ret_types {
							continue
						}
						if !tc.method_can_be_called_on_receiver(base_type, fn_node.value, mname) {
							continue
						}
						return tc.call_info(mname, true)
					}
				}
				if alias_level.base_type !is Alias {
					break
				}
				alias_level = alias_level.base_type as Alias
			}
			if _ := array_type_from_receiver(clean) {
				for mname in receiver_method_name_candidates(clean, fn_node.value, tc.cur_module) {
					if checker_is_raw_collection_method_name(mname, 'array.')
						|| mname !in tc.fn_ret_types {
						continue
					}
					if !tc.method_can_be_called_on_receiver(base_type, fn_node.value, mname) {
						continue
					}
					return tc.call_info(mname, true)
				}
			}
		}
		if clean_array := array_type_from_receiver(clean) {
			if fn_node.value == 'bytestr' && is_byte_type(clean_array.elem_type) {
				return CallInfo{
					name:         'array.bytestr'
					params:       tarr1(base_type)
					return_type:  builtin_string_type
					has_receiver: true
					params_known: true
				}
			}
			if fn_node.value == 'to_fixed_size' && base_node.kind == .array_literal {
				return CallInfo{
					name:         'array.to_fixed_size'
					params:       tarr1(base_type)
					return_type:  Type(ArrayFixed{
						elem_type: clean_array.elem_type
						len:       int(base_node.children_count)
						len_expr:  '${base_node.children_count}'
					})
					has_receiver: true
					params_known: true
				}
			}
			array_candidates := exact_array_receiver_method_candidates(clean_array, fn_node.value, tc.cur_module)
			for mname in array_candidates {
				if mname in tc.fn_ret_types {
					return tc.call_info(mname, true)
				}
			}
			if mname := tc.unique_receiver_method_suffix_match(Type(clean_array), array_candidates) {
				return tc.call_info(mname, true)
			}
			if fn_node.value == 'get' {
				return CallInfo{
					name:         'array.get'
					params:       tarr2(base_type, builtin_int_type)
					return_type:  if clean_array.elem_type is OptionType {
						clean_array.elem_type
					} else {
						Type(OptionType{
							base_type: clean_array.elem_type
						})
					}
					has_receiver: true
					params_known: true
				}
			}
			if fn_node.value in ['clone', 'reverse'] {
				if bad_type := tc.ownership_default_clone_missing_method(clean_array.elem_type) {
					tc.record_error(.call_arg_mismatch, 'cannot ${fn_node.value} array elements: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
				}
				return CallInfo{
					name:         'array.${fn_node.value}'
					params:       tarr1(base_type)
					return_type:  clean_array
					has_receiver: true
					params_known: true
				}
			}
		}
		if clean_map := map_type_from_receiver(clean) {
			if fn_node.value in ['clone', 'move'] && base_type is Pointer
				&& base_type.base_type is Pointer {
				// Only one reference level is dereferenced for the receiver.
				tc.record_error(.call_arg_mismatch, 'cannot ${fn_node.value} a map through `${base_type.name()}`: dereference it first', id)
			}
			for mname in receiver_method_name_candidates(clean, fn_node.value, tc.cur_module) {
				if checker_is_raw_collection_method_name(mname, 'map.') || mname !in tc.fn_ret_types {
					continue
				}
				if !tc.method_can_be_called_on_receiver(base_type, fn_node.value, mname) {
					continue
				}
				return tc.call_info(mname, true)
			}
			match fn_node.value {
				'clone' {
					if bad_type := tc.ownership_default_clone_missing_method(clean_map.key_type) {
						tc.record_error(.call_arg_mismatch, 'cannot clone map keys: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
					}
					if bad_type := tc.ownership_default_clone_missing_method(clean_map.value_type) {
						tc.record_error(.call_arg_mismatch, 'cannot clone map values: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
					}
					// The clone is a map value, also for a `&map` receiver.
					return CallInfo{
						name:         ''
						params:       tarr1(base_type)
						return_type:  clean
						has_receiver: true
						params_known: true
					}
				}
				else {}
			}
		}
		if clean_map := map_type_from_receiver(clean) {
			if fn_node.value == 'keys' {
				if bad_type := tc.ownership_default_clone_missing_method(clean_map.key_type) {
					tc.record_error(.call_arg_mismatch, 'cannot return independent map keys: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
				}
				return CallInfo{
					name:         'map.keys'
					params:       tarr1(base_type)
					return_type:  Type(Array{
						elem_type: clean_map.key_type
					})
					has_receiver: true
					params_known: true
				}
			}
			if fn_node.value == 'values' {
				if bad_type := tc.ownership_default_clone_missing_method(clean_map.value_type) {
					tc.record_error(.call_arg_mismatch, 'cannot return independent map values: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
				}
				return CallInfo{
					name:         'map.values'
					params:       tarr1(base_type)
					return_type:  Type(Array{
						elem_type: clean_map.value_type
					})
					has_receiver: true
					params_known: true
				}
			}
			map_method := 'map.${fn_node.value}'
			if map_method in tc.fn_ret_types {
				if info := tc.map_builtin_call_info(base_type, clean_map, fn_node.value, map_method) {
					return info
				}
				return tc.call_info(map_method, true)
			}
		}
		if clean_array := array_like_type_for_method(clean, fn_node.value) {
			match fn_node.value {
				'first', 'last', 'pop', 'pop_left' {
					if fn_node.value in ['first', 'last']
						&& !tc.array_accessor_result_is_borrowed(id) {
						if bad_type := tc.ownership_default_clone_missing_method(clean_array.elem_type) {
							tc.record_error(.call_arg_mismatch, 'cannot return an independent array element: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
						}
					}
					return CallInfo{
						name:         ''
						params:       tarr1(base_type)
						return_type:  clean_array.elem_type
						has_receiver: true
						params_known: true
					}
				}
				'contains' {
					elem_type := tc.array_contains_elem_type(base_node, clean_array)
					return CallInfo{
						name:         ''
						params:       tarr2(base_type, elem_type)
						return_type:  builtin_bool_type
						has_receiver: true
						params_known: true
					}
				}
				'join' {
					if array_method_takes_element('join', clean_array.elem_type) {
						return CallInfo{
							name:         'array.join'
							params:       tarr2(base_type, builtin_string_type)
							return_type:  builtin_string_type
							has_receiver: true
							params_known: true
						}
					}
				}
				'index', 'last_index' {
					return CallInfo{
						name:         ''
						params:       tarr2(base_type, clean_array.elem_type)
						return_type:  builtin_int_type
						has_receiver: true
						params_known: true
					}
				}
				'hex' {
					if tc.is_builtin_hex_receiver(base_type) {
						return CallInfo{
							name:         '[]u8.hex'
							params:       tarr1(base_type)
							return_type:  builtin_string_type
							has_receiver: true
							params_known: true
						}
					}
				}
				'repeat' {
					if bad_type := tc.ownership_default_clone_missing_method(clean_array.elem_type) {
						tc.record_error(.call_arg_mismatch, 'cannot repeat array elements: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
					}
					return CallInfo{
						name:         'array.repeat_to_depth'
						params:       tarr2(base_type, builtin_int_type)
						return_type:  base_type
						has_receiver: true
						params_known: true
					}
				}
				'repeat_to_depth' {
					return CallInfo{
						name:         'array.repeat_to_depth'
						params:       tarr3(base_type, builtin_int_type, builtin_int_type)
						return_type:  base_type
						has_receiver: true
						params_known: true
					}
				}
				'delete' {
					return CallInfo{
						name:         ''
						params:       tarr2(mutating_receiver_param_type(base_type), builtin_int_type)
						return_type:  builtin_void_type
						has_receiver: true
						params_known: true
					}
				}
				'delete_last', 'clear' {
					return CallInfo{
						name:         ''
						params:       tarr1(mutating_receiver_param_type(base_type))
						return_type:  builtin_void_type
						has_receiver: true
						params_known: true
					}
				}
				'insert', 'prepend' {
					params := if fn_node.value == 'insert' {
						tarr3(base_type, builtin_int_type, clean_array.elem_type)
					} else {
						tarr2(base_type, clean_array.elem_type)
					}
					return CallInfo{
						name:         'array.${fn_node.value}'
						params:       params
						return_type:  builtin_void_type
						has_receiver: true
						params_known: true
					}
				}
				'filter' {
					if bad_type := tc.ownership_default_clone_missing_method(clean_array.elem_type) {
						tc.record_error(.call_arg_mismatch, 'cannot filter array elements: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
					}
					// filtering a fixed array yields a dynamic array
					filter_ret := if receiver_is_fixed_array(clean) {
						Type(Array{
							elem_type: clean_array.elem_type
						})
					} else {
						Type(clean_array)
					}
					return CallInfo{
						name:         'array.filter'
						params:       tarr2(base_type, builtin_bool_type)
						return_type:  filter_ret
						has_receiver: true
						params_known: true
					}
				}
				'map' {
					elem_type := tc.array_map_return_elem_type(node)
					if tc.array_map_result_borrows_element(node) {
						if bad_type := tc.ownership_default_clone_missing_method(elem_type) {
							tc.record_error(.call_arg_mismatch, 'cannot clone borrowed array.map result: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
						}
					}
					fixed := unalias_type(clean)
					map_ret := if fixed is ArrayFixed {
						Type(ArrayFixed{ elem_type: tc.intern_type_reference(elem_type), len: fixed.len, len_expr: fixed.len_expr })
					} else {
						Type(Array{ elem_type: tc.intern_type_reference(elem_type) })
					}
					return CallInfo{
						name:         'array.map'
						params:       tarr2(base_type, elem_type)
						return_type:  map_ret
						has_receiver: true
						params_known: true
					}
				}
				'any', 'all' {
					return CallInfo{
						name:         'array.${fn_node.value}'
						params:       tarr2(base_type, builtin_bool_type)
						return_type:  builtin_bool_type
						has_receiver: true
						params_known: true
					}
				}
				'count' {
					return CallInfo{
						name:         'array.count'
						params:       tarr2(base_type, builtin_bool_type)
						return_type:  builtin_int_type
						has_receiver: true
						params_known: true
					}
				}
				'sort_with_compare' {
					return CallInfo{
						name:         'array.sort_with_compare'
						params:       [
							mutating_receiver_param_type(base_type),
							Type(tc.fn_type([
								Type(Pointer{
									base_type: clean_array.elem_type
								}),
								Type(Pointer{
									base_type: clean_array.elem_type
								}),
							], tc.intern_type_reference(Type(int_)), []bool{})),
						]
						return_type:  builtin_void_type
						has_receiver: true
						params_known: true
					}
				}
				'sorted_with_compare' {
					return CallInfo{
						name:         'array.sorted_with_compare'
						params:       [base_type, Type(tc.fn_type([
							Type(Pointer{
								base_type: clean_array.elem_type
							}),
							Type(Pointer{
								base_type: clean_array.elem_type
							}),
						], tc.intern_type_reference(Type(int_)), []bool{}))]
						return_type:  base_type
						has_receiver: true
						params_known: true
					}
				}
				'sort' {
					mut params := tarr1(mutating_receiver_param_type(base_type))
					if call_explicit_arg_count(node) > 0 {
						params << builtin_bool_type
					}
					return CallInfo{
						name:         'array.sort'
						params:       params
						return_type:  builtin_void_type
						has_receiver: true
						params_known: true
					}
				}
				'sorted' {
					mut params := tarr1(base_type)
					if call_explicit_arg_count(node) > 0 {
						params << builtin_bool_type
					}
					return CallInfo{
						name:         'array.sorted'
						params:       params
						return_type:  base_type
						has_receiver: true
						params_known: true
					}
				}
				else {}
			}
		}
		if fixed_array := tc.fixed_array_type_from_receiver(clean) {
			if fn_node.value == 'clone' {
				return CallInfo{
					name:         'array.clone'
					params:       tarr1(base_type)
					return_type:  Type(Array{
						elem_type: fixed_array.elem_type
					})
					has_receiver: true
					params_known: true
				}
			}
		}
		mut array_pointers_fallback := false
		if fn_node.value == 'pointers' {
			if _ := array_type_from_receiver(clean) {
				array_pointers_fallback = true
			}
		}
		if fixed_array := tc.fixed_array_type_from_receiver(clean) {
			if fn_node.value == 'wait' {
				if info := tc.fixed_array_thread_wait_call_info(base_type, fixed_array) {
					return info
				}
			}
			if info := tc.fixed_array_dynamic_receiver_call_info(base_type, fixed_array, fn_node.value) {
				return info
			}
			if fn_node.value == 'pointers' {
				if base_type !is Pointer && !tc.expr_can_take_address(base_id) {
					tc.record_error(.call_arg_mismatch, 'fixed array receiver for `pointers` must be addressable', id)
				}
				if info := tc.fixed_array_pointers_call_info(base_type) {
					return info
				}
			}
		}
		type_name := resolve_type_name_for_method(clean)
		if type_name != 0 {
			method_name, ambiguous := tc.lookup_c_struct_receiver_method(base_type, fn_node.value)
			if ambiguous {
				tc.record_error(.unknown_fn, 'ambiguous method `${fn_node.value}` on `${flat.source_type_name(type_name)}`', id)
				return none
			}
			if method_name.len > 0
				&& tc.method_can_be_called_on_receiver(base_type, fn_node.value, method_name) {
				return tc.call_info(method_name, true)
			}
			if fn_node.value == 'str' && (clean is Primitive || clean is Char || clean is Rune) {
				return CallInfo{
					name:         ''
					params:       tarr1(base_type)
					return_type:  builtin_string_type
					has_receiver: true
					params_known: true
				}
			}
			if info := tc.resolve_generic_struct_method(type_name, fn_node.value) {
				return info
			}
			for mname in receiver_method_name_candidates(clean, fn_node.value, tc.cur_module) {
				if mname in tc.fn_ret_types {
					if array_pointers_fallback && mname == 'array.pointers' {
						continue
					}
					if !tc.method_can_be_called_on_receiver(base_type, fn_node.value, mname) {
						continue
					}
					if clean_map := map_type_from_receiver(clean) {
						if info := tc.map_builtin_call_info(base_type, clean_map, fn_node.value, mname) {
							return info
						}
					}
					return tc.call_info(mname, true)
				}
			}
			if array_pointers_fallback {
				return CallInfo{
					name:         'array.pointers'
					params:       tarr1(base_type)
					return_type:  Type(Array{
						elem_type: tc.intern_type_reference(Type(voidptr_))
					})
					has_receiver: true
					params_known: true
				}
			}
			if fixed_array := tc.fixed_array_type_from_receiver(clean) {
				if info := tc.fixed_array_dynamic_receiver_call_info(base_type, fixed_array, fn_node.value) {
					return info
				}
				if fn_node.value == 'pointers' {
					if base_type !is Pointer && !tc.expr_can_take_address(base_id) {
						tc.record_error(.call_arg_mismatch, 'fixed array receiver for `pointers` must be addressable', id)
					}
					if info := tc.fixed_array_pointers_call_info(base_type) {
						return info
					}
				}
			}
			if clean is Interface {
				if info := tc.interface_receiver_method_call_info(clean.source_type_id(), fn_node.value) {
					return info
				}
			}
			// Every aggregate has its own implicit string representation. An embedded
			// field's custom `str()` method must not replace the outer aggregate's
			// auto-generated method when the outer type has no direct override.
			if fn_node.value == 'str' && clean is Struct {
				return CallInfo{
					name:         '${flat.source_type_name(type_name)}.str'
					params:       tarr1(base_type)
					return_type:  builtin_string_type
					has_receiver: true
					params_known: true
				}
			}
			if info := tc.embedded_method_call_info(type_name, fn_node.value) {
				return info
			}
			if fn_node.value == 'use' && clean is Struct
				&& tc.struct_has_middleware_receiver(type_name) {
				return CallInfo{
					name:         '${flat.source_type_name(type_name)}.use'
					params:       []Type{}
					return_type:  builtin_void_type
					has_receiver: true
					params_known: false
				}
			}
		}
		if clean is SumType {
			if info := tc.resolve_generic_sum_method(clean.source_type_id(), fn_node.value) {
				return info
			}
			mname := '${clean.name()}.${fn_node.value}'
			if mname in tc.fn_ret_types {
				return tc.call_info(mname, true)
			}
		}
		// An alias of a flag enum has the built-in methods of the enum, like `has`. They are on
		// the enum or one pointer to it, which the C generation reads and writes through.
		if (clean is Enum || clean is Alias)
			&& !(base_type is Pointer && base_type.base_type is Pointer) {
			if info := flag_enum_method_call_info(clean, base_type, fn_node.value) {
				return info
			}
		}
		if clean is Enum {
			if fn_node.value == 'str' {
				return CallInfo{
					name:         '${clean.name()}.str'
					params:       tarr1(base_type)
					return_type:  builtin_string_type
					has_receiver: true
					params_known: true
				}
			}
			mname := '${clean.name()}.${fn_node.value}'
			if mname in tc.fn_ret_types {
				return tc.call_info(mname, true)
			}
		}
		if declared := tc.declared_smartcast_receiver_type(base_id) {
			declared_clean := unwrap_all_pointers(declared)
			if declared_clean is SumType {
				if info := tc.resolve_generic_sum_method(declared_clean.source_type_id(), fn_node.value) {
					return info
				}
				for mname in receiver_method_name_candidates(declared_clean, fn_node.value, tc.cur_module) {
					if mname in tc.fn_ret_types {
						return tc.call_info(mname, true)
					}
				}
			}
		}
		if fn_node.value == 'clone' && tc.type_has_compiler_default_clone(clean) {
			if bad_type := tc.ownership_default_clone_missing_method(clean) {
				tc.record_error(.call_arg_mismatch, 'cannot generate default clone for `${clean.name()}`: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
			}
			// `#[derive(Clone)]` in Rust maps to `implements IClone` in the ownership
			// translation, whose `clone()` is compiler-provided. V structs are value types,
			// so `.clone()` yields a copy of the receiver: resolve it to the (unwrapped)
			// receiver type. A user-defined `clone()` method is matched earlier via
			// `receiver_method_name_candidates`, so this only supplies the default.
			return CallInfo{
				name:         ''
				params:       tarr1(base_type)
				return_type:  clean
				has_receiver: true
				params_known: true
			}
		}
		if fn_node.value == 'free' && type_has_runtime_value(clean) {
			return CallInfo{
				name:         ''
				params:       tarr1(base_type)
				return_type:  builtin_void_type
				has_receiver: true
				params_known: true
			}
		}
		if fn_node.value == 'str' {
			return CallInfo{
				name:         ''
				params:       tarr1(base_type)
				return_type:  builtin_string_type
				has_receiver: true
				params_known: true
			}
		}
		if fn_node.value == 'hex' && tc.is_builtin_hex_receiver(base_type) {
			return CallInfo{
				name:         ''
				params:       tarr1(base_type)
				return_type:  builtin_string_type
				has_receiver: true
				params_known: true
			}
		}
		return none
	}
	if fn_node.kind == .ident {
		if fn_node.value == 'error' || fn_node.value == 'error_with_code' {
			mut params := []Type{}
			if fn_node.value == 'error_with_code' {
				params = tarr2(builtin_string_type, builtin_int_type)
			} else {
				params = tarr1(builtin_string_type)
			}
			return CallInfo{
				name:         fn_node.value
				params:       params
				return_type:  tc.parse_type(ierror_source_interface_name)
				params_known: true
			}
		}
		// A module's own `malloc` is called before builtin's, as in V1.
		if fn_node.value == 'malloc' && tc.local_bare_fn_key('malloc') == none {
			return CallInfo{
				name:         'malloc'
				params:       tarr1(builtin_isize_type)
				return_type:  Type(Pointer{
					base_type: tc.intern_type_reference(Type(u8_))
				})
				params_known: true
			}
		}
		if typ := tc.cur_scope.lookup_id(fn_node.name_id()) {
			if fn_typ := fn_type_from_type(typ) {
				return CallInfo{
					name:         ''
					params:       fn_typ.params.map(*it.typ)
					return_type:  fn_typ.return_type
					is_variadic:  fn_typ.is_variadic
					params_known: true
				}
			}
		}
		if local_name := tc.local_bare_fn_key(fn_node.value) {
			return tc.call_info(local_name, false)
		}
		if imported_name := tc.resolve_selective_import_symbol(fn_node.value) {
			if info := tc.decode_call_info_from_type_arg(node, imported_name, false) {
				return info
			}
			return tc.call_info(imported_name, false)
		}
		if fn_node.value in tc.fn_ret_types {
			return tc.call_info(fn_node.value, false)
		}
		if is_builtin_void_call_name(fn_node.value) {
			return CallInfo{
				name:         fn_node.value
				params:       []Type{}
				return_type:  builtin_void_type
				params_known: false
			}
		}
	}
	return none
}

fn (tc &TypeChecker) binding_is_strings_builder(name string) bool {
	if name == '' || tc.fn_context.node_id < 0 || tc.fn_context.node_id >= tc.a.nodes.len {
		return false
	}
	return strings_builder_binding_key(tc.fn_context.node_id, name) in tc.strings_builder_bindings
}

fn (tc &TypeChecker) declared_smartcast_receiver_type(id flat.NodeId) ?Type {
	if tc.smartcast_type(id) == none || !tc.valid_node_id(id) {
		return none
	}
	return tc.declared_receiver_expr_type(id)
}

// declared_receiver_expr_type resolves the declared (non-smartcast) type of an
// identifier, a field-access chain like `holder.value`, or an index like
// `items[0].value`, using only scope, struct-field, and container-element lookups.
// It never re-enters smartcast resolution, so it is safe to call from the lexical
// loop-write scan (which smartcast resolution calls into).
fn (tc &TypeChecker) declared_receiver_expr_type(id flat.NodeId) ?Type {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .paren && node.children_count > 0 {
		return tc.declared_receiver_expr_type(tc.a.child(node, 0))
	}
	if node.kind == .as_expr && node.source_value_id() != 0 {
		return *tc.parse_type(node.source_value_id())
	}
	if node.kind == .ident {
		return tc.cur_scope.lookup_id(node.name_id())
	}
	if node.kind == .selector && node.children_count > 0 {
		base := tc.declared_receiver_base_expr_type(tc.a.child(node, 0))?
		base_struct := struct_type_from_type(unwrap_all_pointers(unalias_type(base)))?
		return tc.struct_field_type(base_struct.source_type_id(), node.value)
	}
	if node.kind == .index && node.children_count > 0 {
		base := tc.declared_receiver_base_expr_type(tc.a.child(node, 0))?
		container := unwrap_all_pointers(unalias_type(base))
		if elem := array_like_elem_type(container) {
			return elem
		}
		if container is Map {
			return map_value_type(container)
		}
		return none
	}
	return none
}

fn (tc &TypeChecker) declared_receiver_base_expr_type(id flat.NodeId) ?Type {
	key := tc.expr_key(id)
	if key.len > 0 {
		if typ := tc.smartcasts[key] {
			return typ
		}
	}
	return tc.declared_receiver_expr_type(id)
}

fn (tc &TypeChecker) expr_is_strings_new_builder_call(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.paren, .expr_stmt, .cast_expr] && node.children_count > 0 {
		return tc.expr_is_strings_new_builder_call(tc.a.child(node, 0))
	}
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(node, 0)
	if callee.kind == .ident {
		return callee.value in ['strings.new_builder', 'strings__new_builder']
	}
	if callee.kind == .selector && callee.value == 'new_builder' && callee.children_count > 0 {
		base := tc.a.child_node(callee, 0)
		return base.kind == .ident && base.value == 'strings'
	}
	return false
}

fn (tc &TypeChecker) enum_from_call_info(enum_name_id u32) CallInfo {
	return CallInfo{
		name:         ''
		// Enum.from accepts one of two type families. The marker is validated
		// after resolving the argument in check_call_arg_types.
		params:       tarr1(Type(Unknown{
			reason: 'enum from input'
		}))
		return_type:  Type(ResultType{
			base_type: tc.intern_type_reference(Type(Enum{
				name_id: enum_name_id
				is_flag: enum_name_id in tc.flag_enums
			}))
		})
		params_known: true
	}
}

fn (tc &TypeChecker) is_builtin_hex_receiver(typ &Type) bool {
	if tc.type_is_pointer_receiver(typ) {
		return false
	}
	clean := typ
	if clean is Alias {
		return tc.is_builtin_hex_receiver(clean.base_type)
	}
	if clean is Array {
		return is_byte_type(clean.elem_type)
	}
	if clean is String {
		return true
	}
	if clean is Primitive {
		return prim_c_source_type_id(clean.props, clean.size) in [flat.source_type_u8,
			flat.source_type_i8, flat.source_type_u16, flat.source_type_i16, flat.source_type_u32,
			flat.source_type_int, flat.source_type_u64, flat.source_type_i64]
	}
	return clean is Rune || clean is Char
}

fn (tc &TypeChecker) builtin_receiver_method_call_info(base_type Type, method string) ?CallInfo {
	if !tc.is_builtin_hex_receiver(base_type) || method !in ['hex', 'hex_full'] {
		return none
	}
	clean := unwrap_pointer(base_type)
	if clean is String {
		if method == 'hex' {
			return CallInfo{
				name:         'string.hex'
				params:       tarr1(base_type)
				return_type:  builtin_string_type
				has_receiver: true
				params_known: true
			}
		}
		return none
	}
	if clean is Array {
		if method == 'hex' {
			return CallInfo{
				name:         '[]u8.hex'
				params:       tarr1(base_type)
				return_type:  builtin_string_type
				has_receiver: true
				params_known: true
			}
		}
		return none
	}
	method_receiver_id := builtin_receiver_method_type_id(clean)
	if method_receiver_id == 0 {
		return none
	}
	method_receiver := flat.source_type_name(method_receiver_id)
	return CallInfo{
		name:         '${method_receiver}.${method}'
		params:       tarr1(base_type)
		return_type:  builtin_string_type
		has_receiver: true
		params_known: true
	}
}

fn (tc &TypeChecker) c_struct_receiver_method_name(receiver &Type, method string) ?string {
	name, _ := tc.lookup_c_struct_receiver_method(receiver, method)
	if name.len > 0 {
		return name
	}
	return none
}

fn (tc &TypeChecker) lookup_c_struct_receiver_method(receiver Type, method string) (string, bool) {
	return tc.lookup_c_struct_receiver_method_for_type(receiver, method, receiver)
}

fn (tc &TypeChecker) lookup_c_struct_receiver_method_for_type(receiver Type, method string, original_receiver Type) (string, bool) {
	unwrapped := unwrap_all_pointers(receiver)
	clean := unalias_and_unwrap_pointer_type(unwrapped)
	if clean !is Struct {
		return '', false
	}
	if !flat.source_type_query(clean.source_type_id()).has(.c_prefix) {
		return '', false
	}
	if unwrapped is Alias {
		for alias_method in receiver_method_name_candidates(unwrapped, method, tc.cur_module) {
			if alias_method in tc.fn_ret_types
				&& tc.method_can_be_called_on_receiver(original_receiver, method, alias_method) {
				return alias_method, false
			}
		}
		return tc.lookup_c_struct_receiver_method_for_type(unwrapped.base_type, method, original_receiver)
	}
	keys := receiver_method_name_candidates(clean, method, tc.cur_module)
	for key in keys {
		local_key := checker_qualified_fn_name(tc.cur_module, key)
		if local_key in tc.fn_ret_types
			&& tc.method_can_be_called_on_receiver(original_receiver, method, local_key) {
			return local_key, false
		}
	}
	// Escaped and plain spellings share the same visibility and ambiguity rules.
	// Within each module, retain the ordinary method candidate precedence.
	mut seen_modules := map[string]bool{}
	mut visible := []string{}
	mut private_names := []string{}
	for key in keys {
		name := tc.receiver_method_suffix(key) or { continue }
		mut candidates := []string{}
		if name == receiver_method_suffix_ambiguous {
			for candidate, _ in tc.fn_ret_types {
				if candidate.ends_with('.${key}') {
					candidates << candidate
				}
			}
		} else {
			candidates << name
		}
		for candidate in candidates {
			if candidate !in tc.fn_ret_types || !tc.c_struct_method_module_visible(candidate)
				|| !tc.method_can_be_called_on_receiver(original_receiver, method, candidate) {
				continue
			}
			module_name := candidate.all_before('.C.')
			if seen_modules[module_name] {
				continue
			}
			seen_modules[module_name] = true
			if visibility := tc.declaration_visibility[candidate] {
				if !visibility.is_pub {
					private_names << candidate
					continue
				}
			}
			visible << candidate
		}
	}
	if visible.len == 1 {
		return visible[0], false
	}
	if visible.len == 0 && private_names.len == 1 {
		return private_names[0], false
	}
	return '', visible.len > 1
}

// c_backed_alias_method_name reports whether a resolved method belongs to a V alias of a C struct.
pub fn (tc &TypeChecker) c_backed_alias_method_name(name string) bool {
	receiver_name := name.all_before_last('.')
	if receiver_name.len == 0 {
		return false
	}
	receiver := tc.parse_type(flat.source_type_id(receiver_name))
	if receiver !is Alias {
		return false
	}
	base := unalias_type(receiver)
	return base is Struct && flat.source_type_query(base.source_type_id()).has(.c_prefix)
}

fn (tc &TypeChecker) c_struct_method_module_visible(name string) bool {
	module_name := name.all_before('.C.')
	if module_name in [tc.cur_module, 'builtin'] {
		return true
	}
	info := tc.current_file_import_info()
	if isnil(info) {
		return false
	}
	for _, module_path in info.imports {
		if module_name == module_path {
			return true
		}
	}
	return false
}

// builtin_receiver_method_type_id is the receiver spelling that the methods of
// a primitive, rune or char type are registered under: its C type name.
fn builtin_receiver_method_type_id(clean &Type) u32 {
	if clean is Alias {
		return builtin_receiver_method_type_id(clean.base_type)
	}
	if clean is Primitive {
		return prim_c_source_type_id(clean.props, clean.size)
	}
	if clean is Rune {
		return flat.source_type_rune
	}
	if clean is Char {
		return flat.source_type_char
	}
	return 0
}

fn (tc &TypeChecker) current_receiver_param_method_call_info(base_id flat.NodeId, method string) ?CallInfo {
	if tc.fn_context.node_id < 0 || int(base_id) < 0 || int(base_id) >= tc.a.nodes.len {
		return none
	}
	base := tc.a.nodes[int(base_id)]
	// Only the receiver parameter can use the enclosing method's receiver type.
	// Other parameters may be distinct aliases of the same underlying type.
	if base.kind != .ident || !tc.current_fn_param_is_receiver(base.value) {
		return none
	}
	// A smartcast receiver (`if recv is Variant { recv.method() }`) calls the
	// variant's method, not the enclosing receiver type's.
	if _ := tc.smartcast_type(base_id) {
		return none
	}
	fn_node := tc.a.nodes[tc.fn_context.node_id]
	if fn_node.kind != .fn_decl || !fn_node.value.contains('.') {
		return none
	}
	receiver_name := owner_name_view(fn_node.value)
	if receiver_name.len == 0 {
		return none
	}
	if !tc.receiver_param_has_receiver_type(fn_node, base.value, receiver_name) {
		return none
	}
	method_name := '${receiver_name}.${method}'
	qualified_method_name := checker_qualified_fn_name(tc.cur_module, method_name)
	if qualified_method_name != method_name && qualified_method_name in tc.fn_ret_types {
		return tc.call_info(qualified_method_name, true)
	}
	if method_name in tc.fn_ret_types {
		return tc.call_info(method_name, true)
	}
	return none
}

// receiver_param_has_receiver_type reports whether the parameter `param_name`
// of the current method `fn_node` (its receiver) has the type of the receiver
// `receiver_name` that the method name declares. It is the same for every call
// in one body, so the semantic check remembers the answer per function.
fn (tc &TypeChecker) receiver_param_has_receiver_type(fn_node flat.Node, param_name string, receiver_name string) bool {
	fn_id := tc.fn_context.node_id
	memo_usable := !tc.trust_checked_expr_types
	if memo_usable && tc.receiver_memo_fn == fn_id
		&& tc.receiver_memo_file.str == tc.cur_file.str
		&& tc.receiver_memo_file.len == tc.cur_file.len
		&& tc.receiver_memo_module.str == tc.cur_module.str
		&& tc.receiver_memo_module.len == tc.cur_module.len {
		return tc.receiver_memo_ok
	}
	mut param_type := builtin_void_type
	mut found_param := false
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(&fn_node, i)
		if param.kind == .param && param.value == param_name {
			param_type = tc.parse_type(param.typ)
			found_param = true
			break
		}
	}
	ok := found_param
		&& tc.receiver_compatible(param_type, tc.parse_type(flat.source_type_id(receiver_name)))
	if memo_usable {
		mut w := unsafe { tc }
		w.receiver_memo_fn = fn_id
		w.receiver_memo_file = tc.cur_file
		w.receiver_memo_module = tc.cur_module
		w.receiver_memo_ok = ok
	}
	return ok
}

fn (tc &TypeChecker) type_is_pointer_receiver(typ &Type) bool {
	if typ is Pointer {
		return true
	}
	if typ is Alias {
		return tc.type_is_pointer_receiver(typ.base_type)
	}
	return false
}

fn (tc &TypeChecker) method_can_be_called_on_receiver(receiver &Type, method string, method_name string) bool {
	if tc.fn_key_is_static_associated(method_name) {
		return false
	}
	if method != 'hex' || !tc.type_is_pointer_receiver(receiver) {
		return true
	}
	params := tc.fn_param_types[method_name] or { return false }
	if params.len == 0 {
		return false
	}
	return tc.type_is_pointer_receiver(params[0])
}

fn (tc &TypeChecker) receiver_expr_is_pointer(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .ident {
		if typ := tc.cur_scope.lookup_id(node.name_id()) {
			return tc.type_is_pointer_receiver(typ)
		}
	}
	if flat.source_type_shape(node.typ).has(.pointer) {
		return true
	}
	return tc.type_is_pointer_receiver(tc.resolve_type(id))
}

fn is_byte_type(typ &Type) bool {
	if typ is Alias {
		return is_byte_type(typ.base_type)
	}
	return typ is Primitive && typ.props.has(.integer) && typ.props.has(.unsigned) && typ.size == 8
}

fn (mut tc TypeChecker) resolve_generic_call_info(id flat.NodeId, fn_node flat.Node, method_value bool) ?CallInfo {
	if fn_node.kind != .index || fn_node.children_count < 2 || fn_node.value == 'range' {
		return none
	}
	// `name[i]()` indexes a local array or map of functions when `name` is one, even
	// if a generic function of the same name is in scope: the local shadows it, as
	// it does for a plain `name()` call.
	if tc.call_callee_index_is_value(fn_node, method_value) {
		return none
	}
	base_id := tc.a.child(&fn_node, 0)
	// `callback[T]()` calls a local closure with explicit type arguments; the local
	// shadows a function `callback` of the module, as it does for `callback()`.
	local_base := tc.a.nodes[int(base_id)]
	if local_base.kind == .ident && !local_base.value.contains('.') {
		if local_type := tc.cur_scope.lookup_id(local_base.name_id()) {
			if _ := fn_type_from_type(local_type) {
				return none
			}
		}
	}
	type_args_source_ids := tc.generic_call_type_arg_names(fn_node).clone()
	if type_args_source_ids.len == 0 {
		return none
	}
	tc.check_missing_concrete_generic_call_type_args(fn_node)
	base_node := tc.a.nodes[int(base_id)]
	if base_node.kind == .selector && base_node.children_count > 0 {
		recv_id := tc.a.child(&base_node, 0)
		if tc.a.node(recv_id).kind == .call {
			// Resolve the inner call before using its return type as the receiver of a
			// chained explicit-generic method call (`value.map[int](...).map[string](...)`).
			tc.check_node(recv_id)
		}
		base_type := tc.resolve_type(recv_id)
		clean := unwrap_pointer(base_type)
		type_name := resolve_type_name_for_method(clean)
		if type_name != 0 {
			method_name, ambiguous := tc.lookup_c_struct_receiver_method(base_type, base_node.value)
			if ambiguous {
				tc.record_error(.unknown_fn, 'ambiguous method `${base_node.value}` on `${flat.source_type_name(type_name)}`', id)
				return none
			}
			if method_name.len > 0 {
				if tc.explicit_generic_arg_count_mismatch(method_name, type_args_source_ids, id) {
					return tc.call_info(method_name, true)
				}
				if info := tc.explicit_generic_call_info(method_name, true, type_args_source_ids) {
					return info
				}
				return tc.call_info(method_name, true)
			}
			// Imported lookup also filters local C methods; do not undo that filter
			// through the generic method fallback below.
			if base_node.value == 'hex' && tc.type_is_pointer_receiver(base_type) {
				underlying := unalias_and_unwrap_pointer_type(base_type)
				if underlying is Struct && flat.source_type_query(underlying.source_type_id()).has(.c_prefix) {
					return none
				}
			}
			call_name := '${flat.source_type_name(type_name)}.${base_node.value}'
			if call_name in tc.fn_ret_types
				&& tc.method_can_be_called_on_receiver(base_type, base_node.value, call_name) {
				if tc.explicit_generic_arg_count_mismatch(call_name, type_args_source_ids, id) {
					return tc.call_info(call_name, true)
				}
				if info := tc.explicit_generic_call_info(call_name, true, type_args_source_ids) {
					return info
				}
				return tc.call_info(call_name, true)
			}
			if receiver_info := tc.resolve_generic_struct_method(type_name, base_node.value) {
				method_type_args_source_ids := tc.explicit_generic_receiver_method_args(type_name, receiver_info.name, type_args_source_ids).clone()

				if tc.explicit_generic_arg_count_mismatch(receiver_info.name, method_type_args_source_ids, id) {
					return receiver_info
				}
				return tc.specialize_explicit_generic_receiver_call(receiver_info, tc.explicit_receiver_type_args(receiver_info,
					base_type, method_type_args_source_ids, id))
			}
			// Generic methods promoted from an embedded non-generic receiver keep
			// the declaring receiver in the function table. Resolve that promoted
			// method before rejecting `outer.method[T](...)`.
			if embedded_info := tc.embedded_method_call_info(type_name, base_node.value) {
				if tc.explicit_generic_arg_count_mismatch(embedded_info.name, type_args_source_ids, id) {
					return embedded_info
				}
				// The embedded receiver fixes the type parameters the method repeats
				// from it.
				checked_args_source_ids := tc.explicit_receiver_type_args(embedded_info, base_type, type_args_source_ids, id).clone()

				if info := tc.explicit_generic_call_info(embedded_info.name, true, checked_args_source_ids) {
					return info
				}
				return embedded_info
			}
		}
		if static_name := tc.explicit_generic_static_selector_key(base_node) {
			if tc.explicit_generic_arg_count_mismatch(static_name, type_args_source_ids, id) {
				return tc.call_info(static_name, false)
			}
			if info := tc.explicit_generic_call_info(static_name, false, type_args_source_ids) {
				return info
			}
			return tc.call_info(static_name, false)
		}
	}
	call_name := tc.generic_call_base_name(base_node) or {
		if type_name_id := tc.generic_call_base_type_name(base_node) {
			mut parts := [type_name_id]
			parts << type_args_source_ids
			return CallInfo{
				name:         ''
				params:       []Type{}
				return_type:  tc.parse_type(flat.source_type_composition(.generic, parts))
				params_known: false
			}
		}
		return none
	}
	if call_name !in tc.fn_ret_types {
		return none
	}
	if is_decode_call_name(call_name) {
		if type_args_source_ids.len != 1 {
			if tc.should_diagnose(id) {
				tc.record_error(.call_arg_mismatch, 'expected 1 generic parameter, got ${type_args_source_ids.len}', id)
			}
			return tc.failed_explicit_generic_call_info(call_name)
		}
		return CallInfo{
			name:          call_name
			params:        tc.fn_param_types[call_name] or { []Type{} }
			shared_params: tc.fn_shared_params[call_name] or { []bool{} }
			return_type:   Type(ResultType{
				base_type: tc.parse_type(type_args_source_ids[0])
			})
			has_receiver:  false
			is_variadic:   tc.fn_variadic[call_name] or { false }
			is_c_variadic: tc.c_variadic_fns[call_name] or { false }
			params_known:  call_name in tc.fn_param_types
		}
	}
	if tc.explicit_generic_arg_count_mismatch(call_name, type_args_source_ids, id) {
		return tc.call_info(call_name, false)
	}
	if info := tc.explicit_generic_call_info(call_name, false, type_args_source_ids) {
		return info
	}
	return tc.call_info(call_name, false)
}

fn (mut tc TypeChecker) check_missing_concrete_generic_call_type_args(index_node flat.Node) {
	for i in 1 .. index_node.children_count {
		arg_id := tc.a.child(&index_node, i)
		arg := tc.a.node(arg_id)
		if arg.kind == .index {
			continue
		}
		name_id := tc.generic_call_type_arg_name(arg_id)
		if name_id == 0 || name_id in tc.fn_context.generic_params {
			continue
		}
		qualified := tc.qualify_type_name(name_id)
		if name_id !in tc.struct_generic_params && qualified !in tc.struct_generic_params
			&& name_id !in tc.sum_generic_params && qualified !in tc.sum_generic_params
			&& name_id !in tc.type_alias_generic_params && qualified !in tc.type_alias_generic_params {
			continue
		}
		// Generic structs are also indexed by their short name, so another module's
		// `Node[T]` makes a plain `Node` of this module look generic here.
		if tc.current_module_declares_plain_struct(flat.source_type_name(name_id)) {
			continue
		}
		tc.record_error_at(.unknown_type, 'missing concrete type on generic type', arg_id, arg.pos)
	}
}

// current_module_declares_plain_struct reports whether the module being checked
// declares a non-generic struct named `name`.
fn (tc &TypeChecker) current_module_declares_plain_struct(name string) bool {
	return tc.module_declares_plain_struct(tc.cur_module, name)
}

// module_declares_plain_struct reports whether `module_name` declares a non-generic
// struct named `name`. Generic structs are also indexed by their short name, so a
// same-named generic struct of another module can make such a struct look generic.
// It scans the declarations and is only meant for those rare collision paths.
fn (tc &TypeChecker) module_declares_plain_struct(module_name string, name string) bool {
	// The main module is spelled both `main` and ``.
	wanted_module := if module_name == 'main' { '' } else { module_name }
	mut decl_module := ''
	for idx in tc.top_level_idx {
		node := tc.a.nodes[idx]
		match node.kind {
			.file {
				decl_module = ''
			}
			.module_decl {
				decl_module = if node.value == 'main' { '' } else { node.value }
			}
			.struct_decl {
				if node.value == name && decl_module == wanted_module
					&& node.generic_params().len == 0 {
					return true
				}
			}
			else {}
		}
	}
	return false
}

fn (mut tc TypeChecker) specialize_explicit_generic_receiver_call(info CallInfo, type_args_ids []u32) CallInfo {
	generic_params := tc.fn_generic_params[info.name] or { return info }
	if generic_params.len == 0 || generic_params.len != type_args_ids.len {
		return info
	}
	mut concrete_types := []Type{cap: type_args_ids.len}
	for arg_source_id in type_args_ids {
		concrete_types << tc.parse_type(tc.qualify_resolution_type_text(arg_source_id))
	}
	param_texts := tc.fn_param_type_texts.type_ids(info.name) or { []u32{} }
	mut params := []Type{cap: info.params.len}
	for i in 0 .. info.params.len {
		param_source_id := if param_texts.len == info.params.len {
			param_texts[i]
		} else {
			u32(0)
		}
		params << tc.substitute_generic_param_type(info.params[i], param_source_id, concrete_types,
			generic_params)
	}
	return CallInfo{
		...info
		params:      params
		return_type: tc.substitute_generic_type_values(info.return_type, concrete_types, generic_params)
	}
}

// substitute_generic_param_type substitutes `generic_params` with `concrete_types` in the
// open parameter type `open` of a generic fn, declared with source spelling `param_source_id`.
// A `mut a ?T` parameter (text `&?T`) is stored as its semantic type `&?&T` (see
// mut_param_semantic_type), which substitutes T=&X to `&?&&X`. Such a parameter is
// re-derived from its declared `&?T` instead, so that T=&X gives `&?&X`, the type of a
// `mut a ?&X` parameter, as the instance itself declares it.
fn (tc &TypeChecker) substitute_generic_param_type(open Type, param_source_id u32, concrete_types []Type, generic_params []u32) Type {
	if open is Pointer && flat.source_type_shape(param_source_id).has(.pointer_option)
		&& !flat.source_type_query(param_source_id).has(.pointer_option_ref) {
		base := *open.base_type
		if base is OptionType && base.base_type is Pointer {
			payload_ref := base.base_type as Pointer
			declared := Type(Pointer{
				base_type: new_type_reference(Type(OptionType{
					base_type: payload_ref.base_type
				}))
			})
			return mut_param_semantic_type(tc.substitute_generic_type_values(declared,
				concrete_types, generic_params))
		}
	}
	return tc.substitute_generic_type_values(open, concrete_types, generic_params)
}

// explicit_receiver_type_args returns the explicit type arguments `type_args` of
// a call of the method `info`, with each type parameter that the method repeats
// from its receiver (`own[T]` of `fn (b Box[T]) own[T]() T`) set to the type its
// receiver fixes, and records an error where the call gave another:
// `b.own[string]()` for a `Box[int]`. `info` is the method as its receiver
// specializes it, and `receiver` the type the call calls it on, which embeds
// that receiver when the method is promoted.
fn (mut tc TypeChecker) explicit_receiver_type_args(info CallInfo, receiver Type, type_args_ids []u32, id flat.NodeId) []u32 {
	method_params := tc.fn_generic_params[info.name] or { return type_args_ids.clone() }
	if method_params.len != type_args_ids.len || !info.has_receiver || info.params.len == 0 {
		return type_args_ids.clone()
	}
	// The receiver as the call spells it (an alias like `IntBox` included), and
	// the generic struct it is.
	method_receiver := unwrap_pointer(info.params[0])
	receiver_struct := unalias_type(method_receiver)
	receiver_syntax := flat.source_type_syntax(receiver_struct.source_type_id())
	receiver_args := receiver_syntax.application_args()
	if !receiver_syntax.application_valid() {
		return type_args_ids.clone()
	}
	method := info.name.all_after_last('.')
	mut pattern := info.name.all_before_last('.')
	if !flat.source_type_syntax(flat.source_type_id(pattern)).application_valid() {
		texts := tc.fn_param_type_texts.type_ids(info.name) or { return type_args_ids.clone() }
		if texts.len == 0 {
			return type_args_ids.clone()
		}
		pattern = flat.source_type_name(trimmed_source_type_id(flat.source_type_syntax(comptime_static_unwrap_type_id(texts[0])).pointer_raw_base()))
	}
	receiver_params, concrete_args := tc.generic_method_receiver_pattern_args('${pattern}.${method}',
		receiver_args) or { return type_args_ids.clone() }
	mut checked := type_args_ids.clone()
	for i, param in method_params {
		at := receiver_params.index(param)
		if at < 0 {
			continue
		}
		expected := tc.parse_type(tc.explicit_generic_concrete_arg_text(concrete_args[at]))
		given := tc.parse_type(tc.explicit_generic_concrete_arg_text(type_args_ids[i]))
		checked[i] = concrete_args[at]
		if expected.source_type_id() == given.source_type_id() || !tc.should_diagnose(id) {
			continue
		}
		call_receiver := unalias_type(unwrap_pointer(receiver))
		receiver_text := if call_receiver.source_type_id() != receiver_struct.source_type_id() {
			'${method_receiver.name()}` (embedded in `${call_receiver.name()}`)'
		} else {
			'${method_receiver.name()}`'
		}
		tc.record_error_at(.call_arg_mismatch, receiver_type_arg_mismatch_message(method, flat.source_type_name(param), receiver_text,
			expected.name(), given.name()), id, tc.explicit_generic_args_call_pos(id))
	}
	return checked
}

// receiver_type_arg_mismatch_message says that the method `method` takes the type
// parameter `param` from its receiver, `receiver_text` (its closing backquote
// and what follows it), which makes it `expected`, and not `given`.
fn receiver_type_arg_mismatch_message(method string, param string, receiver_text string, expected string, given string) string {
	return '`${method}` takes `${param}` from its receiver `${receiver_text}: `${param}` is `${expected}`, not `${given}`'
}

// explicit_generic_args_call_pos is where the explicit type arguments of the
// call `id` are: `[string]` of `b.own[string]()`.
fn (tc &TypeChecker) explicit_generic_args_call_pos(id flat.NodeId) token.Pos {
	call := tc.a.node(id)
	callee_id := if call.children_count > 0 { tc.a.child(call, 0) } else { id }
	return tc.explicit_generic_args_diagnostic_pos(callee_id)
}

// report_receiver_type_arg_mismatch records that the call at `call_pos` of the
// file `file`, of the method `method` on a receiver `receiver`, gives its type
// parameter `param`, which the method repeats from its receiver, the type
// `given` where the receiver makes it `expected` (see
// explicit_receiver_type_args): the monomorphization finds it in the concrete
// instances of a generic function. Only in a file that the check diagnoses, and
// once for a place, as each instance and each pass over it finds it again.
pub fn (mut tc TypeChecker) report_receiver_type_arg_mismatch(file string, call_pos token.Pos, method string, param string, receiver string, expected string, given string) {
	if file !in tc.diagnostic_files {
		return
	}
	pos := tc.explicit_generic_args_pos_from(call_pos)
	msg := receiver_type_arg_mismatch_message(method, param, '${receiver}`', expected, given)
	if tc.errors.any(it.pos == pos && it.msg == msg) {
		return
	}
	saved_file := tc.cur_file
	tc.cur_file = file
	tc.errors << tc.make_type_error_at(.call_arg_mismatch, msg, flat.NodeId(-1), pos)
	tc.cur_file = saved_file
}

// explicit_generic_receiver_method_args accepts both `value.method[U]()` and
// the legacy full spelling `value.method[T, U]()`, where `T` repeats the
// receiver application's already-known concrete type arguments.
fn (tc &TypeChecker) explicit_generic_receiver_method_args(receiver_type_id u32, method_name string, type_args_ids []u32) []u32 {
	method_params := tc.fn_generic_params[method_name] or { return type_args_ids.clone() }
	receiver_syntax := flat.source_type_syntax(receiver_type_id)
	receiver_args := receiver_syntax.application_args()
	if !receiver_syntax.application_valid() || receiver_args.len == 0
		|| type_args_ids.len != receiver_args.len + method_params.len {
		return type_args_ids.clone()
	}
	for i, receiver_arg in receiver_args {
		expected := tc.parse_type(tc.explicit_generic_concrete_arg_text(receiver_arg))
		actual := tc.parse_type(tc.explicit_generic_concrete_arg_text(type_args_ids[i]))
		if expected.source_type_id() != actual.source_type_id() {
			return type_args_ids.clone()
		}
	}
	return type_args_ids[receiver_args.len..].clone()
}

fn (tc &TypeChecker) explicit_generic_static_selector_key(selector flat.Node) ?string {
	if selector.kind != .selector || selector.children_count == 0 {
		return none
	}
	receiver := tc.a.child_node(&selector, 0)
	if receiver.kind == .ident {
		if tc.ident_resolves_to_value(receiver.value) {
			return none
		}
		return tc.static_assoc_fn_key_for_base(receiver.source_value_id(), selector.value)
	}
	if receiver.kind == .selector && receiver.children_count > 0 {
		module_node := tc.a.child_node(receiver, 0)
		if module_node.kind == .ident {
			module_name := tc.resolve_import_alias(module_node.value) or { module_node.value }
			return tc.static_assoc_fn_key_for_base(flat.source_type_composition_two(.qualified,
				flat.source_type_id(module_name), receiver.source_value_id()), selector.value)
		}
	}
	return none
}

fn (mut tc TypeChecker) explicit_generic_arg_count_mismatch(name string, type_args_ids []u32, id flat.NodeId) bool {
	generic_params := tc.fn_generic_params[name] or { return false }
	if type_args_ids.len == generic_params.len {
		return false
	}
	if tc.should_diagnose(id) {
		plural := if generic_params.len == 1 { '' } else { 's' }
		call := tc.a.node(id)
		callee_id := if call.children_count > 0 { tc.a.child(call, 0) } else { id }
		tc.record_error_at(.call_arg_mismatch, 'expected ${generic_params.len} generic parameter${plural}, got ${type_args_ids.len}',
			id, tc.explicit_generic_args_diagnostic_pos(callee_id))
	}
	return true
}

fn (tc &TypeChecker) failed_explicit_generic_call_info(name string) CallInfo {
	return CallInfo{
		name:         name
		params:       []Type{}
		return_type:  unknown_type_quoting('invalid explicit generic call', name)
		params_known: false
	}
}

// explicit_generic_concrete_arg_text qualifies an explicit generic type argument
// spelled at a call site so it survives being re-parsed in the callee module.
fn (tc &TypeChecker) explicit_generic_concrete_arg_text(type_arg_id u32) u32 {
	clean_id := trimmed_source_type_id(type_arg_id)
	shape := flat.source_type_shape(clean_id)
	syntax := flat.source_type_syntax(clean_id)
	if shape.has(.pointer) || shape.has(.option_type) || shape.has(.result_type)
		|| shape.has(.variadic) || shape.has(.array_type) || shape.has(.mutable_type)
		|| shape.has(.shared_type) || shape.has(.atomic_type) || shape.has(.channel_type)
		|| shape.has(.thread_type) {
		kind := if shape.has(.pointer) {
			flat.SourceTypeComposition.pointer
		} else if shape.has(.option_type) {
			flat.SourceTypeComposition.option
		} else if shape.has(.result_type) {
			flat.SourceTypeComposition.result
		} else if shape.has(.variadic) {
			flat.SourceTypeComposition.variadic_parameter
		} else if shape.has(.mutable_type) {
			flat.SourceTypeComposition.mutable_parameter
		} else if shape.has(.shared_type) {
			flat.SourceTypeComposition.shared_type
		} else if shape.has(.atomic_type) {
			flat.SourceTypeComposition.atomic_type
		} else if shape.has(.channel_type) {
			flat.SourceTypeComposition.channel
		} else if shape.has(.thread_type) {
			flat.SourceTypeComposition.thread
		} else {
			flat.SourceTypeComposition.array
		}
		return flat.source_type_composition_one(kind, tc.explicit_generic_concrete_arg_text(syntax.raw_base()))
	}
	if (shape.has(.function_compact) || shape.has(.function_spaced)) && syntax.function_closed() {
		mut qualified_params := []u32{}
		for param in syntax.checker_function_params() {
			qualified_params << tc.explicit_generic_concrete_arg_text(flat.source_type_syntax(param).parameter_mut_type())
		}
		if syntax.function_result() != 0 {
			qualified_params << tc.explicit_generic_concrete_arg_text(syntax.function_result())
			return flat.source_type_composition(.function_type_spaced, qualified_params)
		}
		return flat.source_type_composition(.void_function_type_spaced, qualified_params)
	}
	if syntax.tuple_like() {
		mut qualified_parts := []u32{}
		for part in syntax.checker_tuple_components() {
			qualified_parts << tc.explicit_generic_concrete_arg_text(part)
		}
		return flat.source_type_composition(.multi_return, qualified_parts)
	}
	if shape.has(.map_type) && syntax.bracket_closed() && syntax.bracket_base() != 0 {
		key := tc.explicit_generic_concrete_arg_text(syntax.bracket_inner())
		value := tc.explicit_generic_concrete_arg_text(syntax.bracket_base())
		return flat.source_type_composition_two(.map, key, value)
	}
	if shape.has(.leading_bracket) && syntax.bracket_closed() && syntax.bracket_base() != 0 {
		return flat.source_type_composition_two(.concat, syntax.bracket_prefix(),
			tc.explicit_generic_concrete_arg_text(syntax.bracket_base()))
	}
	if syntax.application_valid() {
		mut qualified_parts := [tc.explicit_generic_concrete_arg_text(syntax.application_base())]
		for arg in syntax.application_args() {
			qualified_parts << tc.explicit_generic_concrete_arg_text(arg)
		}
		return flat.source_type_composition(.generic, qualified_parts)
	}
	if !shape.has(.dotted) {
		if tc.source_declares_type_in_scope(clean_id, tc.cur_file, tc.cur_module) {
			module_id := if tc.cur_module !in ['', 'main'] {
				flat.source_type_id(tc.cur_module)
			} else {
				checker_tail_source_main
			}
			return flat.source_type_composition_two(.qualified, module_id, clean_id)
		}
		if clean_id in tc.structs || clean_id in tc.enum_names || clean_id in tc.flag_enums
			|| tc.sum_types.contains(clean_id) || clean_id in tc.interface_names || tc.type_aliases.contains(clean_id) {
			return if is_builtin_type_name_id(clean_id) {
				clean_id
			} else {
				flat.source_type_composition_two(.qualified, checker_tail_source_main, clean_id)
			}
		}
	}
	qualified_id := tc.qualify_resolution_type_text(clean_id)
	if !flat.source_type_shape(qualified_id).has(.dotted) && !is_builtin_type_name_id(qualified_id)
		&& qualified_id !in tc.fn_context.generic_params {
		if qualified_id in tc.structs || qualified_id in tc.enum_names || qualified_id in tc.flag_enums
			|| tc.sum_types.contains(qualified_id) || qualified_id in tc.interface_names || tc.type_aliases.contains(qualified_id) {
			return flat.source_type_composition_two(.qualified, checker_tail_source_main, qualified_id)
		}
	}
	return qualified_id
}

fn (tc &TypeChecker) explicit_generic_call_info(name string, has_receiver bool, type_args_ids []u32) ?CallInfo {
	generic_params := tc.fn_generic_params[name] or { return none }
	param_texts := tc.fn_param_type_texts.type_ids(name) or { return none }
	if generic_params.len == 0 || type_args_ids.len != generic_params.len {
		return none
	}
	mut concrete_args := []u32{cap: generic_params.len}
	for i in 0 .. generic_params.len {
		concrete_args << tc.explicit_generic_concrete_arg_text(type_args_ids[i])
	}
	mut sub_params := []Type{}
	for param_text in param_texts {
		sub_params << tc.parse_fn_signature_type(name, subst_generic_signature_param_type(param_text, concrete_args, generic_params))
	}
	ret_text_source_id := tc.fn_ret_type_texts.type_id(name) or { u32(0) }
	sub_ret := if ret_text_source_id != 0 {
		tc.parse_fn_signature_type(name, subst_generic_text(ret_text_source_id, concrete_args, generic_params))
	} else {
		tc.fn_ret_types[name] or { builtin_void_type }
	}
	return CallInfo{
		name:                 name
		params:               sub_params
		shared_params:        tc.fn_shared_params[name] or { []bool{} }
		return_type:          sub_ret
		has_receiver:         has_receiver
		is_variadic:          tc.fn_variadic[name] or { false }
		is_c_variadic:        tc.c_variadic_fns[name] or { false }
		params_known:         true
		has_implicit_veb_ctx: tc.fn_implicit_veb_ctx[name] or { false }
	}
}

fn (tc &TypeChecker) generic_call_base_type_name(base_node flat.Node) ?u32 {
	if base_node.kind == .ident {
		qname := tc.qualify_type_name(base_node.source_value_id())
		if tc.type_symbol_known(qname) {
			return qname
		}
		if tc.type_symbol_known(base_node.source_value_id()) {
			return base_node.source_value_id()
		}
		if resolved_id := tc.resolve_selective_import_type_symbol_text_id(base_node.value) {
			return resolved_id
		}
	}
	if base_node.kind == .selector && base_node.children_count > 0 {
		inner := tc.a.child_node(&base_node, 0)
		if inner.kind == .ident {
			if static_name := tc.static_assoc_fn_key_for_base(inner.source_value_id(), base_node.value) {
				// The static function key is spelled as the base type.
				return flat.source_type_id(static_name)
			}
			mod_name := tc.resolve_import_alias(inner.value) or { inner.value }
			full_name_id := flat.source_type_composition_two(.qualified, flat.source_type_id(mod_name),
				base_node.source_value_id())
			if tc.type_symbol_known(full_name_id) {
				return full_name_id
			}
		}
	}
	return none
}

fn is_decode_call_name(name string) bool {
	return name in ['json2.decode', 'x.json2.decode']
}

fn (tc &TypeChecker) decode_call_info_from_type_arg(node flat.Node, name string, has_receiver bool) ?CallInfo {
	if !is_decode_call_name(name) || node.children_count < 2 {
		return none
	}
	type_arg_id := tc.a.child(&node, 1)
	type_arg_source_id := tc.generic_call_type_arg_name(type_arg_id)
	if type_arg_source_id == 0 {
		return none
	}
	info := tc.call_info(name, has_receiver)
	params := if info.params.len > 0 { info.params[1..].clone() } else { []Type{} }
	return CallInfo{
		name:                 info.name
		params:               params
		return_type:          Type(ResultType{
			base_type: tc.parse_type(type_arg_source_id)
		})
		has_receiver:         info.has_receiver
		is_variadic:          info.is_variadic
		is_c_variadic:        info.is_c_variadic
		params_known:         info.params_known
		has_implicit_veb_ctx: info.has_implicit_veb_ctx
		arg_offset:           1
	}
}

fn (tc &TypeChecker) generic_call_base_name(base_node flat.Node) ?string {
	if base_node.kind == .ident {
		if local_name := tc.local_bare_fn_key(base_node.value) {
			return local_name
		}
		if imported_name := tc.resolve_selective_import_symbol(base_node.value) {
			return imported_name
		}
		if base_node.value in tc.fn_ret_types {
			return base_node.value
		}
		return none
	}
	if base_node.kind == .selector && base_node.children_count > 0 {
		inner := tc.a.child_node(&base_node, 0)
		if inner.kind == .ident {
			if static_name := tc.static_assoc_fn_key_for_base(inner.source_value_id(), base_node.value) {
				return static_name
			}
			mod_name := tc.resolve_import_alias(inner.value) or { inner.value }
			full_name := '${mod_name}.${base_node.value}'
			if full_name in tc.fn_ret_types {
				return full_name
			}
		}
	}
	return none
}

fn (tc &TypeChecker) generic_call_type_arg_names(index_node flat.Node) []u32 {
	if index_node.kind != .index || index_node.children_count < 2 || index_node.value == 'range' {
		return []u32{}
	}
	mut args := []u32{}
	for i in 1 .. index_node.children_count {
		arg := tc.generic_call_type_arg_name(tc.a.child(&index_node, i))
		if arg == 0 { return []u32{} }
		args << arg
	}
	return args
}

fn (tc &TypeChecker) generic_call_type_arg_name(id flat.NodeId) u32 {
	if int(id) < 0 {
		return u32(0)
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			return node.source_value_id()
		}
		.selector {
			if node.children_count == 0 {
				return node.source_value_id()
			}
			base_source_id := tc.generic_call_type_arg_name(tc.a.child(&node, 0))
			if base_source_id == 0 {
				return node.source_value_id()
			}
			return flat.source_type_composition_two(.qualified, base_source_id, node.source_value_id())
		}
		.index {
			if node.children_count < 2 || node.value == 'range' {
				return u32(0)
			}
			base_source_id_2 := tc.generic_call_type_arg_name(tc.a.child(&node, 0))
			if base_source_id_2 == 0 {
				return u32(0)
			}
			mut args := [base_source_id_2]
			for i in 1 .. node.children_count {
				arg := tc.generic_call_type_arg_name(tc.a.child(&node, i))
				if arg == 0 {
					return u32(0)
				}
				args << arg
			}
			return flat.source_type_composition(.generic, args)
		}
		.array_init {
			if node.typ != 0 {
				return node.typ
			}
			if node.source_value_id() != 0 {
				if flat.source_type_shape(node.source_value_id()).has(.leading_bracket) {
					return node.source_value_id()
				}
				return flat.source_type_composition_one(.array, node.source_value_id())
			}
			return u32(0)
		}
		.map_init {
			return node.source_value_id()
		}
		.struct_init {
			return node.source_value_id()
		}
		.struct_decl {
			return node.source_value_id()
		}
		.prefix {
			if node.children_count == 0 {
				return u32(0)
			}
			child_source_id := tc.generic_call_type_arg_name(tc.a.child(&node, 0))
			if child_source_id == 0 {
				return u32(0)
			}
			if node.op == .amp {
				return flat.source_type_composition_one(.pointer, child_source_id)
			}
			return child_source_id
		}
		else {
			return u32(0)
		}
	}
}

fn c_fn_module_signature_key(module_name string, fn_name string) string {
	return '${module_name}\x01${fn_name}'
}

// visible_c_fn_module finds the declaration used for a C call in the current file.
pub fn (tc &TypeChecker) visible_c_fn_module(name string) ?string {
	if c_fn_module_signature_key(tc.cur_module, name) in tc.c_fn_module_ret_types {
		return tc.cur_module
	}
	info := tc.current_file_import_info()
	if !isnil(info) {
		for _, module_path in info.imports {
			for module_name in [module_path, module_path.all_after_last('.')] {
				if c_fn_module_signature_key(module_name, name) in tc.c_fn_module_ret_types {
					return module_name
				}
			}
		}
	}
	if c_fn_module_signature_key('builtin', name) in tc.c_fn_module_ret_types {
		return 'builtin'
	}
	return none
}

// call_info updates call info state for TypeChecker.
fn (tc &TypeChecker) call_info(name string, has_receiver bool) CallInfo {
	if name.starts_with('C.') {
		if module_name := tc.visible_c_fn_module(name) {
			module_key := c_fn_module_signature_key(module_name, name)
			return_type := tc.c_fn_module_ret_types[module_key] or {
				unknown_type_quoting('unknown return type for', name)
			}
			is_variadic := tc.c_fn_module_variadic[module_key] or { false }
			params := tc.c_fn_module_param_types[module_key] or { []Type{} }
			return CallInfo{
				name:          name
				params:        params
				return_type:   return_type
				has_receiver:  has_receiver
				is_variadic:   is_variadic
				is_c_variadic: is_variadic
				params_known:  true
			}
		}
	}
	return_type := tc.alias_return_type_from_text(name) or {
		tc.fn_ret_types[name] or { unknown_type_quoting('unknown return type for', name) }
	}
	// Most functions are in none of the sparse flag tables.
	info := if tc.call_flag_bloom.excludes(name, tc.call_flag_tables_count()) {
		CallInfo{
			name:         name
			return_type:  return_type
			has_receiver: has_receiver
		}
	} else {
		CallInfo{
			name:                 name
			shared_params:        tc.fn_shared_params[name] or { []bool{} }
			return_type:          return_type
			has_receiver:         has_receiver
			is_variadic:          tc.fn_variadic[name] or { false }
			is_c_variadic:        tc.c_variadic_fns[name] or { false }
			has_implicit_veb_ctx: tc.fn_implicit_veb_ctx[name] or { false }
		}
	}
	if params := tc.fn_param_types[name] {
		return CallInfo{
			...info
			params:       if params.len == 1
				&& (is_print_style_fn_name(name) || is_builtin_panic_fn_name(name))
				&& print_style_param_accepts_string(params[0]) {
				[unknown_type('print argument')]
			} else {
				params
			}
			params_known: true
		}
	}
	return info
}

fn (tc &TypeChecker) alias_return_type_from_text(fn_name string) ?Type {
	// An absent binding and an explicitly empty return spelling both lack an alias.
	ret_id := tc.fn_ret_type_texts.value_id(fn_name)
	if ret_id == 0 {
		return none
	}
	clean_id := trimmed_source_type_id(ret_id)
	if clean_id == 0 {
		return none
	}
	// Both aliases below, `clean` and `mod.clean`, end in the last segment of clean.
	if tc.alias_short_names_count == tc.type_aliases.ids.len
		&& scope_unqualified_type_name(clean_id) !in tc.alias_short_names {
		return none
	}
	mod := tc.fn_type_modules[fn_name] or { '' }
	if mod.len == 0 || mod in ['main', 'builtin'] || flat.source_type_shape(clean_id).has(.dotted) {
		if tc.type_aliases.contains(clean_id) {
			return tc.parse_canonical_type(clean_id)
		}
		return none
	}
	// A bare spelling in a module's function names that module's type first: the
	// program's `type Parser = int` is not the `Parser` struct of `toml.parser`.
	qname_id := flat.source_type_composition_two(.qualified, flat.source_type_id(mod), clean_id)
	if tc.type_aliases.contains(qname_id) {
		return tc.parse_canonical_type(qname_id)
	}
	if tc.type_aliases.contains(clean_id) && !tc.type_symbol_known(qname_id) {
		return tc.parse_canonical_type(clean_id)
	}
	return none
}

fn array_type_from_receiver(t Type) ?Array {
	if t is Array {
		return t
	}
	if t is Pointer {
		return array_type_from_receiver(t.base_type)
	}
	if t is Alias {
		return array_type_from_receiver(t.base_type)
	}
	if t is Pointer {
		return array_type_from_receiver(t.base_type)
	}
	return none
}

fn (tc &TypeChecker) thread_wait_return_type(t Type) ?Type {
	clean := unwrap_pointer(t)
	if clean is Struct {
		thread_id := trimmed_source_type_id(clean.source_type_id())
		if thread_id == checker_source_thread || flat.source_type_query(thread_id).has(.thread_suffix) {
			return builtin_void_type
		}
		if flat.source_type_shape(thread_id).has(.thread_type) {
			return *tc.parse_type(trimmed_source_type_id(flat.source_type_syntax(thread_id).raw_base()))
		}
	}
	return none
}

// fixed_array_lowered_methods lists the builtin array methods the transform
// actually lowers for fixed-array receivers (it copies the fixed array into a
// dynamic temp and re-dispatches). Methods outside this list stay rejected:
// in-place mutators like `sort` would silently modify the temp copy, and
// `first`/`last`/`pop` are not fixed-array methods in V.
const fixed_array_lowered_methods = ['contains', 'index', 'last_index', 'any', 'all', 'count',
	'map', 'filter', 'str', 'wait']!

fn receiver_is_fixed_array(t &Type) bool {
	if t is ArrayFixed {
		return true
	}
	if t is Alias {
		return receiver_is_fixed_array(t.base_type)
	}
	return false
}

fn mutating_receiver_param_type(base_type Type) Type {
	if base_type is Pointer {
		return base_type
	}
	return Type(Pointer{
		base_type: new_type_reference(Type(base_type))
	})
}

// array_like_type_for_method returns the receiver's array type for a builtin
// array method call. Fixed-array receivers are widened to a dynamic array type,
// but only for the methods the transform can lower for them.
fn array_like_type_for_method(t Type, method string) ?Array {
	if t is Array {
		return t
	}
	if t is ArrayFixed {
		if method in fixed_array_lowered_methods {
			return Array{
				elem_type: t.elem_type
			}
		}
		return none
	}
	if t is Alias {
		return array_like_type_for_method(t.base_type, method)
	}
	return none
}

fn map_type_from_receiver(t Type) ?Map {
	if t is Map {
		return t
	}
	if t is Alias {
		return map_type_from_receiver(t.base_type)
	}
	return none
}

fn (tc &TypeChecker) map_type_from_alias_target(t Type) ?Map {
	if map_type := map_type_from_receiver(t) {
		return map_type
	}
	source_id := t.source_type_id()
	if source_id == 0 {
		return none
	}
	target_source_id := tc.alias_target_type_text(source_id) or { return none }

	return map_type_from_receiver(tc.parse_type(target_source_id))
}

fn (tc &TypeChecker) receiver_is_sum_type(t &Type) bool {
	if t is SumType {
		return true
	}
	if t is Alias {
		return tc.receiver_is_sum_type(t.base_type)
	}
	name_id := t.source_type_id()
	if name_id == 0 {
		return false
	}
	if tc.sum_types.contains(name_id) {
		return true
	}
	if !flat.source_type_shape(name_id).has(.dotted) {
		qname := tc.qualify_type_name(name_id)
		if tc.sum_types.contains(qname) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) fixed_array_type_from_receiver(t Type) ?ArrayFixed {
	if t is ArrayFixed {
		return t
	}
	if t is Alias {
		return tc.fixed_array_type_from_receiver(t.base_type)
	}
	name_id := t.source_type_id()
	shape := flat.source_type_shape(name_id)
	if shape.has(.function_compact) || shape.has(.function_spaced) {
		return none
	}
	if shape.has(.bracketed) && !shape.has(.leading_bracket) {
		syntax := flat.source_type_syntax(name_id)
		if syntax.last_bracket_span_valid() {
			len_id := syntax.last_bracket_span_inner()
			len_syntax := flat.source_type_syntax(len_id)
			len_text := if len_syntax.decimal() { '' } else { flat.source_type_name(len_id) }
			if !len_syntax.fixed_length()
				&& tc.const_int_value_in_module(len_text, tc.cur_module, []string{}) == none {
				return none
			}
			return ArrayFixed{
				elem_type: tc.parse_type(syntax.last_bracket_prefix())
				len:       len_syntax.decimal_value()
				len_expr:  if len_syntax.decimal() { '' } else { len_text }
			}
		}
	}
	return none
}

fn (tc &TypeChecker) fixed_array_thread_wait_call_info(base_type Type, arr ArrayFixed) ?CallInfo {
	elem := *arr.elem_type
	if elem is Struct {
		name_id := trimmed_source_type_id(elem.source_type_id())
		if name_id == checker_source_thread {
			return CallInfo{
				name:         ''
				params:       tarr1(base_type)
				return_type:  builtin_void_type
				has_receiver: true
				params_known: true
			}
		}
		if flat.source_type_shape(name_id).has(.thread_type) {
			return CallInfo{
				name:         ''
				params:       tarr1(base_type)
				return_type:  tc.thread_array_wait_return_type(flat.source_type_syntax(name_id).raw_base())
				has_receiver: true
				params_known: true
			}
		}
	}
	return none
}

fn (tc &TypeChecker) thread_array_wait_return_type(payload_id u32) Type {
	ret_id := trimmed_source_type_id(payload_id)
	if ret_id == checker_source_option_marker {
		return Type(OptionType{})
	}
	if ret_id == checker_source_result_marker {
		return Type(ResultType{})
	}
	ret_type := tc.parse_type(ret_id)
	if ret_type is OptionType {
		if ret_type.base_type is Void {
			return ret_type
		}
		return Type(OptionType{
			base_type: tc.intern_type_reference(Type(Array{
				elem_type: ret_type.base_type
			}))
		})
	}
	if ret_type is ResultType {
		if ret_type.base_type is Void {
			return ret_type
		}
		return Type(ResultType{
			base_type: tc.intern_type_reference(Type(Array{
				elem_type: ret_type.base_type
			}))
		})
	}
	return Type(Array{
		elem_type: tc.intern_type_reference(ret_type)
	})
}

fn (tc &TypeChecker) fixed_array_dynamic_receiver_call_info(base_type Type, arr ArrayFixed, method string) ?CallInfo {
	array_type := Array{
		elem_type: arr.elem_type
	}
	mut candidates := []string{}
	push_receiver_method_candidate(mut candidates, '${flat.source_type_name(resolve_type_name_for_method(Type(array_type)))}.${method}')
	append_array_receiver_method_candidates(mut candidates, array_type, method, tc.cur_module)
	for mname in candidates {
		if mname !in tc.fn_ret_types {
			continue
		}
		info := tc.call_info(mname, true)
		mut params := info.params.clone()
		if params.len > 0 {
			params[0] = base_type
		}
		return CallInfo{
			name:                 info.name
			params:               params
			return_type:          info.return_type
			has_receiver:         info.has_receiver
			is_variadic:          info.is_variadic
			is_c_variadic:        info.is_c_variadic
			params_known:         info.params_known
			has_implicit_veb_ctx: info.has_implicit_veb_ctx
		}
	}
	return none
}

fn (tc &TypeChecker) fixed_array_pointers_call_info(base_type Type) ?CallInfo {
	mname := 'array.pointers'
	return_type := tc.fn_ret_types[mname] or { return none }
	return CallInfo{
		name:         mname
		params:       tarr1(base_type)
		return_type:  return_type
		has_receiver: true
		params_known: true
	}
}

fn (tc &TypeChecker) expr_can_take_address(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.block, .expr_stmt {
			return node.children_count > 0
				&& tc.expr_can_take_address(tc.a.child(&node, node.children_count - 1))
		}
		.array_literal, .array_init {
			return true
		}
		.ident {
			return true
		}
		.index {
			if node.value == 'range' {
				return false
			}
			if node.children_count > 0 {
				base_id := tc.a.child(&node, 0)
				base_type0 := unwrap_pointer(tc.resolve_type(base_id))
				mut base_type := base_type0
				if base_type0 is Alias {
					base_type = base_type0.base_type
				}
				if base_type is Map {
					return false
				}
				if unalias_type(tc.resolve_type(base_id)) is Pointer {
					return true
				}
			}
			return node.children_count > 0 && tc.expr_can_take_address(tc.a.child(&node, 0))
		}
		.selector {
			if node.children_count == 0 {
				return false
			}
			if tc.enum_selector_type(&node) != none {
				return false
			}
			if unalias_type(tc.resolve_type(tc.a.child(&node, 0))) is Pointer {
				return true
			}
			return tc.expr_can_take_address(tc.a.child(&node, 0))
		}
		.prefix {
			return node.op == .mul
		}
		.postfix {
			if node.op != .none || node.children_count == 0
				|| !tc.source_text_for_node(id).trim_space().ends_with('?') {
				return false
			}
			source_id := tc.a.child(&node, 0)
			source := tc.a.node(source_id)
			if source.kind != .selector {
				return false
			}
			declared := tc.selector_declared_value_type(*source) or { return false }
			return unalias_type(declared) is OptionType && tc.expr_can_take_address(source_id)
		}
		.paren {
			if node.children_count == 0 {
				return false
			}
			return tc.expr_can_take_address(tc.a.child(&node, 0))
		}
		.or_expr {
			// Optional/result propagation retains the source lvalue's storage.
			// In particular, `&holder.field?` addresses the unwrapped payload.
			if node.value !in ['?', '!'] || node.children_count == 0 {
				return false
			}
			return tc.expr_can_take_address(tc.a.child(&node, 0))
		}
		else {
			return false
		}
	}
}

fn (tc &TypeChecker) flag_enum_mutating_receiver_method(fn_node flat.Node, recv_type &Type, info CallInfo) ?string {
	if !info.has_receiver || fn_node.kind != .selector
		|| fn_node.value !in ['set', 'clear', 'toggle', 'set_all', 'clear_all'] {
		return none
	}
	// An alias of a flag enum has the same mutators, so it needs a mutable receiver too.
	clean := unalias_type(unwrap_pointer(recv_type))
	if clean is Enum && (clean.is_flag || clean.source_type_id() in tc.flag_enums) {
		return fn_node.value
	}
	return none
}

fn (tc &TypeChecker) flag_enum_receiver_is_mutable_lvalue(recv_id flat.NodeId) bool {
	if !tc.expr_can_take_address(recv_id) {
		return false
	}
	if tc.expr_root_is_mutable_lvalue(recv_id) {
		return true
	}
	if tc.unsafe_depth == 0 && !tc.expr_is_inside_unsafe_block(recv_id) {
		return false
	}
	// Follow the same storage-preserving wrappers as expr_can_take_address.
	mut current := recv_id
	for tc.valid_node_id(current) {
		node := tc.a.node(current)
		if node.kind == .ident {
			return tc.expr_root_constant_name(current) == none
		}
		if node.children_count == 0 {
			break
		}
		base := tc.a.child_node(node, 0)
		if node.kind == .selector && base.kind == .ident
			&& !tc.ident_resolves_to_value(base.value) && tc.const_type_for_selector(*node) != none {
			return false
		}
		if node.kind in [.block, .expr_stmt] {
			current = tc.a.child(node, node.children_count - 1)
		} else if node.kind in [.index, .selector, .paren, .or_expr, .postfix] {
			current = tc.a.child(node, 0)
		} else {
			break
		}
	}
	return true
}

fn (tc &TypeChecker) mut_receiver_expr_is_mutable_lvalue(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			// A pointer-valued binding can mutate its pointee without mutating the
			// binding itself, just like a pointer-valued selector or call result.
			if tc.type_is_pointer_receiver(tc.cached_expr_type(id) or { tc.resolve_type(id) }) {
				return true
			}
			return tc.ident_is_mutable_lvalue(node.value)
		}
		.index, .selector {
			if tc.current_shared_expr_lock_mode(id) == `w` {
				return true
			}
			// Mutating the pointee of a pointer-valued field or element does not
			// mutate the binding that stores the pointer. This is common for
			// application state such as `app.window.refresh()`.
			if tc.type_is_pointer_receiver(tc.cached_expr_type(id) or { tc.resolve_type(id) }) {
				return true
			}
			return node.children_count > 0
				&& tc.mut_receiver_expr_is_mutable_lvalue(tc.a.child(&node, 0))
		}
		.paren {
			return node.children_count > 0
				&& tc.mut_receiver_expr_is_mutable_lvalue(tc.a.child(&node, 0))
		}
		.or_expr {
			// Both postfix propagation (`value?.method()` / `value!.method()`) and
			// an explicit `value or { ... }` borrow the payload stored in the
			// original lvalue.
			return node.children_count > 0
				&& tc.mut_receiver_expr_is_mutable_lvalue(tc.a.child(&node, 0))
		}
		.call {
			// A call that returns a pointer yields mutable pointee storage even though
			// the pointer expression itself is not an lvalue. This permits fluent
			// mutable methods that return `&Receiver`.
			return tc.type_is_pointer_receiver(tc.cached_expr_type(id) or { tc.resolve_type(id) })
		}
		.prefix {
			if node.op in [.amp, .mul] {
				return node.children_count > 0
					&& tc.mut_receiver_expr_is_mutable_lvalue(tc.a.child(&node, 0))
			}
			return false
		}
		else {
			return false
		}
	}
}

fn (tc &TypeChecker) expr_root_is_mutable_lvalue(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			return tc.ident_is_mutable_lvalue(node.value)
		}
		.index, .selector, .paren {
			return node.children_count > 0 && tc.expr_root_is_mutable_lvalue(tc.a.child(&node, 0))
		}
		.prefix {
			return node.op == .mul
		}
		else {
			return false
		}
	}
}

fn (tc &TypeChecker) expr_root_constant_name(id flat.NodeId) ?string {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return none
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			qname := tc.qualify_name(node.value)
			if qname in tc.const_types || node.value in tc.const_types {
				return node.value
			}
		}
		.index, .selector, .paren {
			if node.children_count > 0 {
				return tc.expr_root_constant_name(tc.a.child(&node, 0))
			}
		}
		else {}
	}
	return none
}

fn (tc &TypeChecker) ident_is_mutable_lvalue(name string) bool {
	if name == '' {
		return false
	}
	if tc.current_binding_is_shared(name) && tc.current_shared_lock_mode(name) == `w` {
		return true
	}
	if tc.mut_param_binding_matches_lvalue(name) {
		return true
	}
	if tc.cur_scope == unsafe { nil } {
		return false
	}
	if tc.disable_explicit_mutability {
		if owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) {
			return !owner.belongs_to_scope(tc.file_scope)
		}
	}
	if owner := tc.fn_context.mut_local_owners[name] {
		if tc.cur_scope.nearest_binding_owned_by_id(flat.source_type_id(name), owner) {
			return true
		}
	}
	// Globals are mutable storage. Respect a nearer local binding first so an
	// immutable local that shadows a global is still rejected.
	if owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) {
		return name in tc.global_names && tc.binding_owner_is_global(owner)
	}
	qname := tc.qualify_name(name)
	if qname != name {
		if owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(qname)) {
			return qname in tc.global_names && tc.binding_owner_is_global(owner)
		}
	}
	return false
}

fn (tc &TypeChecker) ident_is_explicitly_mutable_lvalue(name string) bool {
	if name == '' {
		return false
	}
	if tc.current_binding_is_shared(name) && tc.current_shared_lock_mode(name) == `w` {
		return true
	}
	return tc.mut_param_binding_matches_lvalue(name)
}

fn (tc &TypeChecker) current_shared_lock_mode(name string) u8 {
	modes := tc.fn_context.locked_shared_modes[name] or { return 0 }
	return if modes.len > 0 { modes.last() } else { u8(0) }
}

fn (tc &TypeChecker) current_shared_expr_lock_mode(id flat.NodeId) u8 {
	key := tc.expr_key(id)
	if key.len == 0 || !valid_string_data(key) {
		return 0
	}
	return tc.current_shared_lock_mode(key)
}

fn (tc &TypeChecker) binding_owner_is_global(owner ScopeBindingOwner) bool {
	// A parallel checker adds its private file scope in front of the collected
	// program scope, so globals can live in any ancestor of `file_scope`.
	mut scope := unsafe { &Scope(tc.file_scope) }
	for scope != unsafe { nil } {
		if owner.belongs_to_scope(scope) {
			return true
		}
		scope = scope.parent
	}
	return false
}

fn (tc &TypeChecker) ident_is_global_binding(name string) bool {
	if name == '' || tc.cur_scope == unsafe { nil } || tc.file_scope == unsafe { nil } {
		return false
	}
	if owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) {
		return name in tc.global_names && tc.binding_owner_is_file_scope(owner)
	}
	qname := tc.qualify_name(name)
	if qname != name {
		if owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(qname)) {
			return qname in tc.global_names && tc.binding_owner_is_file_scope(owner)
		}
	}
	return false
}

fn (tc &TypeChecker) expr_root_is_global_binding(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			return tc.ident_is_global_binding(node.value)
		}
		.index, .selector, .paren {
			return node.children_count > 0 && tc.expr_root_is_global_binding(tc.a.child(&node, 0))
		}
		else {
			return false
		}
	}
}

fn (tc &TypeChecker) binding_owner_is_file_scope(owner ScopeBindingOwner) bool {
	// Parallel checker views put a private file scope in front of the collected
	// program scope, so globals can belong to either that scope or an ancestor.
	mut scope := unsafe { &Scope(tc.file_scope) }
	for scope != unsafe { nil } {
		if owner.belongs_to_scope(scope) {
			return true
		}
		scope = scope.parent
	}
	return false
}

enum ReceiverMutationVisibility {
	none
	direct
	private_path
	public_path
}

struct VisibleMutationFnDecl {
	idx int
	mod string
}

fn receiver_mutation_is_visible(vis ReceiverMutationVisibility) bool {
	return vis in [.direct, .public_path]
}

fn visible_mutation_receiver_type_name(type_id u32) u32 {
	shape := flat.source_type_shape(type_id)
	if !shape.has(.pointer) && !shape.has(.mutable_type) && !shape.has(.shared_type)
		&& !shape.has(.padded) && !shape.has(.bracketed) {
		return type_id
	}
	mut clean_id := if shape.has(.padded) {
		flat.source_type_syntax(type_id).trimmed()
	} else {
		type_id
	}
	for flat.source_type_shape(clean_id).has(.pointer) {
		clean_id = trimmed_source_type_id(flat.source_type_syntax(clean_id).raw_base())
	}
	for modifier in [flat.SourceTypeShape.mutable_type, .shared_type] {
		if flat.source_type_shape(clean_id).has(modifier) {
			clean_id = trimmed_source_type_id(flat.source_type_syntax(clean_id).raw_base())
		}
	}
	return strip_generic_args_id(clean_id)
}

fn visible_mutation_fn_names_match(actual string, declared string) bool {
	if actual == declared {
		return true
	}
	if short_name_view(actual) != short_name_view(declared) {
		return false
	}
	actual_receiver := flat.source_type_syntax(flat.source_type_id(actual)).qualifier()
	declared_receiver := flat.source_type_syntax(flat.source_type_id(declared)).qualifier()
	return strip_generic_args_id(actual_receiver) == strip_generic_args_id(declared_receiver)
}

fn visible_mutation_fn_lookup_name(name string) string {
	open := name.index_u8(`[`)
	if open <= 0 {
		return name
	}
	// Only a generic receiver (`Box[int].m`) changes the lookup name; skip the
	// receiver substring allocation for the plain-method common case.
	dot := name.last_index_u8(`.`)
	if dot <= 0 || open >= dot {
		return name
	}
	receiver_id := flat.source_type_syntax(flat.source_type_id(name)).qualifier()
	clean_receiver := strip_generic_args_id(receiver_id)
	if clean_receiver == receiver_id {
		return name
	}
	return flat.source_type_name(clean_receiver) + name[dot..]
}

// visible_mutation_key_is_global reports whether a visible-mutation cache key has
// no module part (`\x01name`); their names live in VisibleMutationCache.global_decls.
@[inline]
fn visible_mutation_key_is_global(key string) bool {
	return key.len > 0 && key[0] == 0x01
}

fn (mut tc TypeChecker) register_visible_mutation_fn_decl(idx int, module_name string, qname string, source_name string) {
	c_qname := tc.cached_c_name(qname)
	c_source_name := tc.cached_c_name(source_name)
	tc.register_visible_mutation_fn_decl_with_lowered(idx, module_name, qname, source_name, c_qname, c_source_name)
}

fn (mut tc TypeChecker) register_visible_mutation_fn_decl_with_lowered(idx int, module_name string, qname string, source_name string, c_qname string, c_source_name string) {
	if tc.defer_fn_ancillary {
		tc.visible_mutation_registrations << VisibleMutationRegistration{
			idx:           idx
			module_name:   module_name
			qname:         qname
			source_name:   source_name
			c_qname:       c_qname
			c_source_name: c_source_name
		}
		return
	}
	tc.register_visible_mutation_fn_decl_keys(idx, module_name, qname, source_name, c_qname,
		c_source_name)
}

// register_visible_mutation_fn_decl_keys records one declaration under its
// names. The first declaration of a name owns its module-less key; a later one
// of another module is kept under its module-qualified key.
fn (mut tc TypeChecker) register_visible_mutation_fn_decl_keys(idx int, module_name string, qname string, source_name string, c_qname string, c_source_name string) {
	if isnil(tc.visible_mutation_cache) {
		return
	}
	mut cache := tc.visible_mutation_cache
	cache.register_fn_decl_keys(idx, module_name, qname, source_name, c_qname, c_source_name)
}

// register_fn_decl_keys is register_visible_mutation_fn_decl_keys for the
// index `cache`.
fn (mut cache VisibleMutationCache) register_fn_decl_keys(idx int, module_name string, qname string, source_name string, c_qname string, c_source_name string) {
	decl_module := if module_name == '' { 'main' } else { module_name }
	decl := VisibleMutationFnDecl{
		idx: idx
		mod: decl_module
	}
	normalized_qname := visible_mutation_fn_lookup_name(qname)
	normalized_source_name := visible_mutation_fn_lookup_name(source_name)
	mut candidates := [normalized_qname, normalized_source_name]
	// C declarations are referenced semantically through their `C.` name. Their
	// raw linker symbol can collide with an ordinary V function (for example
	// `C.accept` and a user `fn accept(mut listener ...)`).
	if !qname.starts_with('C.') {
		candidates << c_qname
		candidates << c_source_name
	}
	// An insert copies its key, so a short key is spelled in a stack buffer.
	mut key_buf := [192]u8{}
	for i, candidate in candidates {
		// A repeated spelling (a plain name is its own C name) only meets the
		// entry the earlier one inserted, so skip building its keys again.
		if candidate in candidates[..i] {
			continue
		}
		// The module-less key `\x01${candidate}` keeps `candidate` in global_decls.
		if first := cache.global_decls[candidate] {
			if first.mod == decl_module {
				// The module's first declaration of the name is that one.
				continue
			}
		} else {
			cache.global_decls[candidate] = decl
			continue
		}
		key_len := decl_module.len + 1 + candidate.len
		key := if key_len <= key_buf.len {
			unsafe {
				key_start := &u8(&key_buf[0])
				vmemcpy(key_start, decl_module.str, decl_module.len)
				key_start[decl_module.len] = 0x01
				vmemcpy(key_start + decl_module.len + 1, candidate.str, candidate.len)
				tos(key_start, key_len)
			}
		} else {
			'${decl_module}\x01${candidate}'
		}
		if key !in cache.decls {
			cache.decls[key] = decl
		}
	}
}

fn (tc &TypeChecker) visible_mutation_fn_decl(name string, fallback_mod string) ?VisibleMutationFnDecl {
	lookup_name := visible_mutation_fn_lookup_name(name)
	if !isnil(tc.visible_mutation_cache) && tc.visible_mutation_cache.decl_index_ready {
		// The complete global index keeps the first declaration for each name.
		// When its module matches, it is also the module index's first match.
		if decl := tc.visible_mutation_cache.global_decls[lookup_name] {
			if fallback_mod == '' || fallback_mod == decl.mod {
				return decl
			}
		} else if fallback_mod == '' {
			return none
		}
	}
	// The key is only probed and inserted below, and an insert copies it, so a
	// short key is spelled in a stack buffer instead of a new string.
	mut key_buf := [192]u8{}
	key_len := fallback_mod.len + 1 + lookup_name.len
	cache_key := if key_len <= key_buf.len {
		unsafe {
			key_start := &u8(&key_buf[0])
			vmemcpy(key_start, fallback_mod.str, fallback_mod.len)
			key_start[fallback_mod.len] = 0x01
			vmemcpy(key_start + fallback_mod.len + 1, lookup_name.str, lookup_name.len)
			tos(key_start, key_len)
		}
	} else {
		'${fallback_mod}\x01${lookup_name}'
	}
	if !isnil(tc.visible_mutation_cache) {
		mut cache := tc.visible_mutation_cache
		for !isnil(cache) {
			if visible_mutation_key_is_global(cache_key) {
				if decl := cache.global_decls[lookup_name] {
					return decl
				}
			} else if decl := cache.decls[cache_key] {
				return decl
			} else if decl := cache.global_decls[lookup_name] {
				// A module's first declaration of a name has no module-qualified
				// key when it is the first one of the program.
				if decl.mod == fallback_mod {
					return decl
				}
			}
			if cache.decl_misses[cache_key] {
				return none
			}
			if cache.decl_index_ready {
				return none
			}
			cache = cache.base
		}
	}
	mut cur_mod := ''
	for i in tc.top_level_idx {
		node := tc.a.node(flat.NodeId(i))
		match node.kind {
			.file {
				cur_mod = tc.file_modules[node.value] or { '' }
			}
			.module_decl {
				cur_mod = node.value
			}
			.fn_decl {
				if fallback_mod != '' && cur_mod != fallback_mod && !(cur_mod in [
					'',
					'main',
				]
					&& fallback_mod in ['', 'main']) {
					continue
				}
				qname := checker_qualified_fn_name(cur_mod, node.value)
				if visible_mutation_fn_names_match(name, qname)
					|| visible_mutation_fn_names_match(name, node.value)
					|| tc.cached_c_name(qname) == name || tc.cached_c_name(node.value) == name {
					decl := VisibleMutationFnDecl{
						idx: i
						mod: cur_mod
					}
					if !isnil(tc.visible_mutation_cache) {
						mut cache := tc.visible_mutation_cache
						if visible_mutation_key_is_global(cache_key) {
							cache.global_decls[lookup_name] = decl
						} else {
							cache.decls[cache_key] = decl
						}
					}
					return decl
				}
			}
			else {}
		}
	}
	if !isnil(tc.visible_mutation_cache) {
		mut cache := tc.visible_mutation_cache
		cache.decl_misses[cache_key] = true
	}
	return none
}

fn (tc &TypeChecker) visible_mutation_fn_param(decl VisibleMutationFnDecl, param_idx int) ?flat.Node {
	if decl.idx < 0 || decl.idx >= tc.a.nodes.len || param_idx < 0 {
		return none
	}
	fn_node := tc.a.node(flat.NodeId(decl.idx))
	mut idx := 0
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(fn_node, i)
		if child.kind != .param {
			break
		}
		if idx == param_idx {
			return *child
		}
		idx++
	}
	return none
}

// visible_mutation_fn_param_is_mut reports whether parameter `param_idx` of `decl` is `mut`.
fn (tc &TypeChecker) visible_mutation_fn_param_is_mut(decl VisibleMutationFnDecl, param_idx int) bool {
	param := tc.visible_mutation_fn_param(decl, param_idx) or { return false }
	return param.is_mut
}

fn storage_param_sources_clone(source map[string][]int) map[string][]int {
	mut cloned := map[string][]int{}
	for name, params in source {
		cloned[name] = params.clone()
	}
	return cloned
}

fn storage_param_sources_merge(mut target map[string][]int, source map[string][]int) {
	for name, params in source {
		if name !in target {
			continue
		}
		mut merged := target[name].clone()
		for param_idx in params {
			if param_idx !in merged {
				merged << param_idx
			}
		}
		target[name] = merged
	}
}

fn storage_param_sources_equal(left map[string][]int, right map[string][]int) bool {
	if left.len != right.len {
		return false
	}
	for name, params in left {
		if name !in right || params.len != right[name].len {
			return false
		}
		for param_idx in params {
			if param_idx !in right[name] {
				return false
			}
		}
	}
	return true
}

fn storage_param_sources_join(mut target map[string][]int, source map[string][]int) bool {
	mut changed := false
	for name, params in source {
		mut merged := target[name].clone()
		for param_idx in params {
			if param_idx !in merged {
				merged << param_idx
				changed = true
			}
		}
		if name !in target {
			changed = true
		}
		target[name] = merged
	}
	return changed
}

struct StorageParamLoopExit {
	aliases     map[string][]int
	writes      map[string][]int
	label       string
	is_continue bool
	is_goto     bool
}

fn storage_param_writes_merge(mut target map[string][]int, source map[string][]int) {
	for path, params in source {
		mut merged := target[path].clone()
		for param_idx in params {
			if param_idx !in merged {
				merged << param_idx
			}
		}
		target[path] = merged
	}
}

fn storage_param_loop_exit_writes_merge(mut target map[string][]int, exits []StorageParamLoopExit) {
	for exit in exits {
		storage_param_writes_merge(mut target, exit.writes)
	}
}

fn (tc &TypeChecker) storage_node_ends_control_flow(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.return_stmt, .break_stmt, .continue_stmt, .goto_stmt] {
		return true
	}
	if node.kind in [.block, .expr_stmt] && node.children_count > 0 {
		return tc.storage_node_ends_control_flow(tc.a.child(node, int(node.children_count) - 1))
	}
	return false
}

fn storage_param_loop_iteration_child_indices(node flat.Node) []int {
	if node.kind != .for_stmt || node.children_count < 3 {
		mut indices := []int{cap: int(node.children_count)}
		for i in 0 .. node.children_count {
			indices << int(i)
		}
		return indices
	}
	mut indices := []int{cap: int(node.children_count) - 1}
	indices << 1
	for i in 3 .. node.children_count {
		indices << int(i)
	}
	indices << 2
	return indices
}

fn (tc &TypeChecker) storage_lvalue_path_from_param(id flat.NodeId, name string, aliases map[string][]int, target_param_idx int) ?string {
	if !tc.valid_node_id(id) || name == '' {
		return none
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .ident {
		return if node.value == name || target_param_idx in aliases[node.value] { '' } else { none }
	}
	if (node.kind in [.paren, .cast_expr, .as_expr] || (node.kind == .prefix && node.op == .mul))
		&& node.children_count > 0 {
		return tc.storage_lvalue_path_from_param(tc.a.child(&node, 0), name, aliases, target_param_idx)
	}
	if node.kind == .selector && node.children_count > 0 {
		base := tc.storage_lvalue_path_from_param(tc.a.child(&node, 0), name, aliases, target_param_idx) or { return none }
		return '${base}.${node.value}'
	}
	if node.kind == .index && node.children_count > 1 {
		base := tc.storage_lvalue_path_from_param(tc.a.child(&node, 0), name, aliases, target_param_idx) or { return none }
		index := tc.a.child_node(&node, 1)
		if index.kind in [.ident, .int_literal, .string_literal, .char_literal, .bool_literal] {
			return '${base}[${index.kind}:${index.value}]'
		}
		return '${base}[*]'
	}
	return none
}

fn (tc &TypeChecker) storage_lvalue_is_rooted_at_param_alias(id flat.NodeId, name string, aliases map[string][]int, target_param_idx int) bool {
	_ := tc.storage_lvalue_path_from_param(id, name, aliases, target_param_idx) or { return false }
	return true
}

fn (tc &TypeChecker) storage_local_pointer_alias_name(id flat.NodeId) ?string {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .ident {
		return if unalias_type(tc.resolve_type(id)) is Pointer { node.value } else { none }
	}
	if node.kind in [.paren, .cast_expr, .as_expr] && node.children_count > 0 {
		return tc.storage_local_pointer_alias_name(tc.a.child(&node, 0))
	}
	return none
}

fn (tc &TypeChecker) collect_storage_source_params(id flat.NodeId, aliases map[string][]int, target_param_idx int, mut sources []int) {
	tc.collect_storage_source_params_in_expr(id, aliases, target_param_idx, false, mut sources)
}

fn (tc &TypeChecker) collect_storage_source_params_in_expr(id flat.NodeId, aliases map[string][]int, target_param_idx int, in_closure bool, mut sources []int) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	// Joining multiple parts copies them into independent storage. A single string part
	// can pass through unchanged, and a stored closure still retains its captured inputs.
	if node.kind == .string_interp && node.children_count >= 2 && !in_closure {
		return
	}
	if node.kind == .ident {
		for param_idx in aliases[node.value] {
			if param_idx !in sources {
				sources << param_idx
			}
		}
	}
	closure_body := in_closure || node.kind in [.fn_decl, .fn_literal, .lambda_expr]
	for i in 0 .. node.children_count {
		tc.collect_storage_source_params_in_expr(tc.a.child(&node, i), aliases, target_param_idx, closure_body, mut sources)
	}
}

fn (tc &TypeChecker) storage_expr_contains_target_pointer(id flat.NodeId, aliases map[string][]int, target_param_idx int) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	if unalias_type(tc.resolve_type(id)) is Pointer {
		mut sources := []int{}
		tc.collect_storage_source_params(id, aliases, target_param_idx, mut sources)
		return target_param_idx in sources
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.fn_decl, .fn_literal, .lambda_expr] {
		return false
	}
	for i in 0 .. node.children_count {
		if tc.storage_expr_contains_target_pointer(tc.a.child(&node, i), aliases, target_param_idx) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) storage_node_contains_return(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .return_stmt {
		return true
	}
	if node.kind in [.fn_decl, .fn_literal, .lambda_expr] {
		return false
	}
	for i in 0 .. node.children_count {
		if tc.storage_node_contains_return(tc.a.child(&node, i)) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) storage_write_can_be_bypassed_by_goto(pos token.Pos, gotos []flat.NodeId, labels map[string][]flat.NodeId) bool {
	for goto_id in gotos {
		jump := tc.a.node(goto_id)
		if jump.pos.id != pos.id || jump.pos.offset >= pos.offset {
			continue
		}
		for label_id in labels[jump.value] {
			label := tc.a.node(label_id)
			if label.pos.id == pos.id && label.pos.offset > pos.offset {
				return true
			}
		}
	}
	return false
}

// Direct writes reached before any possible return replace the caller's prior source for the
// same exact path. Conditional and delegated writes remain conservative unions.
fn (tc &TypeChecker) param_storage_direct_definite_write_paths_for_decl(decl VisibleMutationFnDecl, target_param_idx int) []string {
	target_param := tc.visible_mutation_fn_param(decl, target_param_idx) or { return []string{} }
	if !target_param.is_mut {
		return []string{}
	}
	fn_node := tc.a.nodes[decl.idx]
	mut param_names := []string{}
	mut body_start := 0
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(&fn_node, i)
		if child.kind != .param {
			body_start = i
			break
		}
		param_names << child.value
		body_start = i + 1
	}
	if target_param_idx >= param_names.len {
		return []string{}
	}
	mut gotos := []flat.NodeId{}
	mut labels := map[string][]flat.NodeId{}
	for i in body_start .. fn_node.children_count {
		tc.collect_visible_binding_gotos_and_labels(tc.a.child(&fn_node, i), mut gotos, mut labels)
	}
	mut aliases := map[string][]int{}
	for i, name in param_names {
		aliases[name] = [i]
	}
	mut paths := []string{}
	for i in body_start .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		child := tc.a.nodes[int(child_id)]
		if child.kind in [.decl_assign, .assign, .selector_assign, .index_assign] {
			for j := 0; j + 1 < int(child.children_count); j += 2 {
				rhs_id := tc.a.child(&child, j + 1)
				if tc.storage_node_contains_return(rhs_id) {
					return paths
				}
				lhs_id := tc.a.child(&child, j)
				if !tc.storage_write_can_be_bypassed_by_goto(tc.a.node(lhs_id).pos, gotos, labels) {
					if path := tc.storage_lvalue_path_from_param(lhs_id, target_param.value, aliases, target_param_idx) {
						if path !in paths {
							paths << path
						}
					}
				}
			}
		}
		if tc.storage_node_contains_return(child_id) {
			break
		}
	}
	return paths
}

fn (tc &TypeChecker) collect_param_storage_sources(id flat.NodeId, target_name string, target_type_id u32, target_param_idx int, decl_mod string, mut aliases map[string][]int, mut visiting map[u64]bool, mut writes map[string][]int, mut exited_writes map[string][]int, mut loop_exits []StorageParamLoopExit, mut exited_aliases []map[string][]int, active_defer_count int, mut exited_defer_counts []int) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.fn_decl, .fn_literal, .lambda_expr] {
		return
	}
	if node.kind == .defer_stmt {
		// A defer nested in conditional control flow may or may not be registered.
		// Preserve its possible exit writes without applying them to the ordinary
		// fallthrough state. Guaranteed function-level defers are handled precisely
		// by param_storage_writes_for_decl after all ordinary exits are collected.
		mut deferred_aliases := storage_param_sources_clone(aliases)
		mut deferred_writes := storage_param_sources_clone(writes)
		mut deferred_exited_writes := map[string][]int{}
		mut deferred_loop_exits := []StorageParamLoopExit{}
		mut deferred_exited_aliases := []map[string][]int{}
		mut deferred_exited_defer_counts := []int{}
		for i in 0 .. node.children_count {
			tc.collect_param_storage_sources(tc.a.child(&node, i), target_name, target_type_id, target_param_idx, decl_mod, mut deferred_aliases, mut visiting, mut deferred_writes, mut deferred_exited_writes, mut deferred_loop_exits, mut deferred_exited_aliases, 0, mut deferred_exited_defer_counts)
		}
		storage_param_writes_merge(mut deferred_writes, deferred_exited_writes)
		storage_param_loop_exit_writes_merge(mut deferred_writes, deferred_loop_exits)
		storage_param_writes_merge(mut exited_writes, deferred_writes)
		return
	}
	if node.kind == .return_stmt {
		for i in 0 .. node.children_count {
			tc.collect_param_storage_sources(tc.a.child(&node, i), target_name, target_type_id, target_param_idx, decl_mod, mut aliases, mut visiting, mut writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
		}
		storage_param_writes_merge(mut exited_writes, writes)
		exited_aliases << storage_param_sources_clone(aliases)
		exited_defer_counts << active_defer_count
		return
	}
	if node.kind in [.break_stmt, .continue_stmt] {
		loop_exits << StorageParamLoopExit{
			aliases:     storage_param_sources_clone(aliases)
			writes:      storage_param_sources_clone(writes)
			label:       node.value
			is_continue: node.kind == .continue_stmt
		}
		return
	}
	if node.kind == .goto_stmt {
		loop_exits << StorageParamLoopExit{
			aliases: storage_param_sources_clone(aliases)
			writes:  storage_param_sources_clone(writes)
			label:   node.value
			is_goto: true
		}
		return
	}
	if node.kind == .block {
		before := storage_param_sources_clone(aliases)
		mut declared := map[string]bool{}
		mut deferred_stmts := []flat.NodeId{}
		mut labels := map[string]bool{}
		for i in 0 .. node.children_count {
			child := tc.a.child_node(&node, i)
			if child.kind == .decl_assign {
				for j := 0; j + 1 < int(child.children_count); j += 2 {
					lhs := tc.a.child_node(child, j)
					if lhs.kind == .ident {
						declared[lhs.value] = true
					}
				}
			}
			if child.kind == .defer_stmt {
				deferred_stmts << tc.a.child(&node, i)
			}
			if child.kind == .label_stmt && child.value.len > 0 {
				labels[child.value] = true
			}
		}
		mut incoming_aliases := map[string]map[string][]int{}
		mut incoming_writes := map[string]map[string][]int{}
		mut scoped := storage_param_sources_clone(aliases)
		mut scoped_writes := storage_param_sources_clone(writes)
		mut stable_exits := []StorageParamLoopExit{}
		for {
			scoped = storage_param_sources_clone(aliases)
			scoped_writes = storage_param_sources_clone(writes)
			mut pass_exits := []StorageParamLoopExit{}
			mut continues := true
			mut changed := false
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				child := tc.a.node(child_id)
				if child.kind == .label_stmt {
					if label_aliases := incoming_aliases[child.value] {
						if continues {
							storage_param_sources_join(mut scoped, label_aliases)
							storage_param_writes_merge(mut scoped_writes, incoming_writes[child.value])
						} else {
							scoped = storage_param_sources_clone(label_aliases)
							scoped_writes =
								storage_param_sources_clone(incoming_writes[child.value])
						}
						continues = true
					}
				}
				if !continues {
					continue
				}
				exit_start := pass_exits.len
				tc.collect_param_storage_sources(child_id, target_name, target_type_id, target_param_idx, decl_mod, mut scoped, mut visiting, mut scoped_writes, mut exited_writes, mut pass_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
				for exit in pass_exits[exit_start..] {
					if !exit.is_goto || exit.label !in labels {
						continue
					}
					mut label_aliases := incoming_aliases[exit.label].clone()
					mut label_writes := incoming_writes[exit.label].clone()
					changed = storage_param_sources_join(mut label_aliases, exit.aliases) || changed
					before_label_writes := storage_param_sources_clone(label_writes)
					storage_param_writes_merge(mut label_writes, exit.writes)
					changed = changed
						|| !storage_param_sources_equal(before_label_writes, label_writes)
					incoming_aliases[exit.label] = label_aliases.clone()
					incoming_writes[exit.label] = label_writes.clone()
				}
				if tc.storage_node_ends_control_flow(child_id) {
					continues = false
				}
			}
			stable_exits = pass_exits.clone()
			if !changed {
				break
			}
		}
		writes = scoped_writes.move()
		for exit in stable_exits {
			if !exit.is_goto || exit.label !in labels {
				loop_exits << exit
			}
		}
		if deferred_stmts.len > 0 {
			// A nested defer can be registered conditionally, so preserve its possible
			// registration-time writes above and also analyze it with scope-exit aliases.
			mut deferred_aliases := storage_param_sources_clone(scoped)
			mut deferred_writes := storage_param_sources_clone(writes)
			for i := deferred_stmts.len; i > 0; i-- {
				defer_node := tc.a.nodes[int(deferred_stmts[i - 1])]
				mut deferred_exited_writes := map[string][]int{}
				mut deferred_loop_exits := []StorageParamLoopExit{}
				mut deferred_exited_aliases := []map[string][]int{}
				mut deferred_exited_defer_counts := []int{}
				for j in 0 .. defer_node.children_count {
					tc.collect_param_storage_sources(tc.a.child(&defer_node, j), target_name, target_type_id, target_param_idx, decl_mod, mut deferred_aliases, mut visiting, mut deferred_writes, mut deferred_exited_writes, mut deferred_loop_exits, mut deferred_exited_aliases, 0, mut deferred_exited_defer_counts)
				}
				storage_param_writes_merge(mut deferred_writes, deferred_exited_writes)
				storage_param_loop_exit_writes_merge(mut deferred_writes, deferred_loop_exits)
			}
			storage_param_writes_merge(mut exited_writes, deferred_writes)
		}
		for name, _ in before {
			if !declared[name] {
				aliases[name] = scoped[name].clone()
			}
		}
		return
	}
	if node.kind == .or_expr {
		if node.children_count == 0 {
			return
		}
		// The wrapped expression runs on both paths. The fallback runs only on failure, so
		// retain storage sources written either by the success state or by the fallback.
		tc.collect_param_storage_sources(tc.a.child(&node, 0), target_name, target_type_id, target_param_idx, decl_mod, mut aliases, mut visiting, mut writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
		before := storage_param_sources_clone(aliases)
		mut merged := storage_param_sources_clone(aliases)
		before_writes := storage_param_sources_clone(writes)
		mut merged_writes := storage_param_sources_clone(writes)
		for i in 1 .. node.children_count {
			mut fallback_aliases := storage_param_sources_clone(before)
			mut fallback_writes := storage_param_sources_clone(before_writes)
			tc.collect_param_storage_sources(tc.a.child(&node, i), target_name, target_type_id, target_param_idx, decl_mod, mut fallback_aliases, mut visiting, mut fallback_writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
			storage_param_sources_merge(mut merged, fallback_aliases)
			storage_param_writes_merge(mut merged_writes, fallback_writes)
		}
		aliases = merged.move()
		writes = merged_writes.move()
		return
	}
	if node.kind == .if_expr {
		if node.children_count > 0 {
			tc.collect_param_storage_sources(tc.a.child(&node, 0), target_name, target_type_id, target_param_idx, decl_mod, mut aliases, mut visiting, mut writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
		}
		before := storage_param_sources_clone(aliases)
		mut merged := storage_param_sources_clone(aliases)
		before_writes := storage_param_sources_clone(writes)
		mut merged_writes := if node.children_count > 2 {
			map[string][]int{}
		} else {
			storage_param_sources_clone(writes)
		}
		if node.children_count > 1 {
			mut then_aliases := storage_param_sources_clone(before)
			mut then_writes := storage_param_sources_clone(before_writes)
			tc.collect_param_storage_sources(tc.a.child(&node, 1), target_name, target_type_id, target_param_idx, decl_mod, mut then_aliases, mut visiting, mut then_writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
			storage_param_sources_merge(mut merged, then_aliases)
			storage_param_writes_merge(mut merged_writes, then_writes)
		}
		if node.children_count > 2 {
			mut else_aliases := storage_param_sources_clone(before)
			mut else_writes := storage_param_sources_clone(before_writes)
			tc.collect_param_storage_sources(tc.a.child(&node, 2), target_name, target_type_id, target_param_idx, decl_mod, mut else_aliases, mut visiting, mut else_writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
			storage_param_sources_merge(mut merged, else_aliases)
			storage_param_writes_merge(mut merged_writes, else_writes)
		}
		aliases = merged.move()
		writes = merged_writes.move()
		return
	}
	if node.kind == .comptime_if {
		if take_then := tc.comptime_type_condition_value(node.value) {
			branch_idx := if take_then { 0 } else { 1 }
			if branch_idx < node.children_count {
				tc.collect_param_storage_sources(tc.a.child(&node, branch_idx), target_name, target_type_id, target_param_idx, decl_mod, mut aliases, mut visiting, mut writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
			}
			return
		}
		before := storage_param_sources_clone(aliases)
		mut merged := storage_param_sources_clone(aliases)
		before_writes := storage_param_sources_clone(writes)
		mut merged_writes := storage_param_sources_clone(writes)
		for i in 0 .. node.children_count {
			mut branch_aliases := storage_param_sources_clone(before)
			mut branch_writes := storage_param_sources_clone(before_writes)
			tc.collect_param_storage_sources(tc.a.child(&node, i), target_name, target_type_id, target_param_idx, decl_mod, mut branch_aliases, mut visiting, mut branch_writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
			storage_param_sources_merge(mut merged, branch_aliases)
			storage_param_writes_merge(mut merged_writes, branch_writes)
		}
		aliases = merged.move()
		writes = merged_writes.move()
		return
	}
	if node.kind == .match_stmt {
		if node.children_count > 0 {
			tc.collect_param_storage_sources(tc.a.child(&node, 0), target_name, target_type_id, target_param_idx, decl_mod, mut aliases, mut visiting, mut writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
		}
		before := storage_param_sources_clone(aliases)
		mut merged := storage_param_sources_clone(aliases)
		before_writes := storage_param_sources_clone(writes)
		mut merged_writes := map[string][]int{}
		for i in 1 .. node.children_count {
			mut branch_aliases := storage_param_sources_clone(before)
			mut branch_writes := storage_param_sources_clone(before_writes)
			tc.collect_param_storage_sources(tc.a.child(&node, i), target_name, target_type_id, target_param_idx, decl_mod, mut branch_aliases, mut visiting, mut branch_writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
			storage_param_sources_merge(mut merged, branch_aliases)
			storage_param_writes_merge(mut merged_writes, branch_writes)
		}
		aliases = merged.move()
		writes = merged_writes.move()
		return
	}
	if node.kind == .select_stmt {
		before := storage_param_sources_clone(aliases)
		mut merged := storage_param_sources_clone(aliases)
		before_writes := storage_param_sources_clone(writes)
		mut merged_writes := map[string][]int{}
		for i in 0 .. node.children_count {
			mut branch_aliases := storage_param_sources_clone(before)
			mut branch_writes := storage_param_sources_clone(before_writes)
			tc.collect_param_storage_sources(tc.a.child(&node, i), target_name, target_type_id, target_param_idx, decl_mod, mut branch_aliases, mut visiting, mut branch_writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
			storage_param_sources_merge(mut merged, branch_aliases)
			storage_param_writes_merge(mut merged_writes, branch_writes)
		}
		aliases = merged.move()
		writes = merged_writes.move()
		return
	}
	if node.kind in [.for_stmt, .for_in_stmt] {
		before := storage_param_sources_clone(aliases)
		mut loop_aliases := storage_param_sources_clone(aliases)
		mut loop_writes := storage_param_sources_clone(writes)
		if node.kind == .for_stmt && node.children_count > 0 {
			tc.collect_param_storage_sources(tc.a.child(&node, 0), target_name, target_type_id, target_param_idx, decl_mod, mut loop_aliases, mut visiting, mut loop_writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
		}
		mut break_aliases := map[string][]int{}
		for {
			mut pass_aliases := storage_param_sources_clone(loop_aliases)
			mut pass_writes := storage_param_sources_clone(loop_writes)
			mut pass_loop_exits := []StorageParamLoopExit{}
			for i in storage_param_loop_iteration_child_indices(node) {
				tc.collect_param_storage_sources(tc.a.child(&node, i), target_name, target_type_id, target_param_idx, decl_mod, mut pass_aliases, mut visiting, mut pass_writes, mut exited_writes, mut pass_loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
			}
			mut next_aliases := storage_param_sources_clone(loop_aliases)
			storage_param_sources_merge(mut next_aliases, pass_aliases)
			for exit in pass_loop_exits {
				storage_param_writes_merge(mut pass_writes, exit.writes)
				continues_current_loop := exit.is_continue
					&& (exit.label.len == 0 || tc.loop_has_label(id, exit.label))
				if continues_current_loop {
					storage_param_sources_merge(mut next_aliases, exit.aliases)
				} else if !exit.is_continue && !exit.is_goto
					&& (exit.label.len == 0 || tc.loop_has_label(id, exit.label)) {
					// `break_aliases` starts empty; merge would keep none of its names.
					storage_param_sources_join(mut break_aliases, exit.aliases)
				} else if exit.label.len > 0 && !tc.loop_has_label(id, exit.label) {
					loop_exits << exit
				}
			}
			mut next_writes := storage_param_sources_clone(loop_writes)
			storage_param_writes_merge(mut next_writes, pass_writes)
			if storage_param_sources_equal(loop_aliases, next_aliases)
				&& storage_param_sources_equal(loop_writes, next_writes) {
				break
			}
			loop_aliases = next_aliases.move()
			loop_writes = next_writes.move()
		}
		storage_param_sources_merge(mut aliases, before)
		storage_param_sources_merge(mut aliases, loop_aliases)
		storage_param_sources_merge(mut aliases, break_aliases)
		storage_param_writes_merge(mut writes, loop_writes)
		return
	}
	if node.kind in [.decl_assign, .assign, .selector_assign, .index_assign] {
		mut lhs_ids := []flat.NodeId{cap: int(node.children_count) / 2}
		mut rhs_sources := [][]int{cap: int(node.children_count) / 2}
		mut rhs_alias_sources := [][]int{cap: int(node.children_count) / 2}
		for i := 0; i + 1 < int(node.children_count); i += 2 {
			lhs_id := tc.a.child(&node, i)
			rhs_id := tc.a.child(&node, i + 1)
			lhs := tc.a.nodes[int(lhs_id)]
			tc.collect_param_storage_sources(rhs_id, target_name, target_type_id, target_param_idx, decl_mod, mut aliases, mut visiting, mut writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
			mut assigned_sources := []int{}
			tc.collect_storage_source_params(rhs_id, aliases, target_param_idx, mut assigned_sources)
			mut alias_sources := assigned_sources.clone()
			if lhs.kind == .ident && lhs.value != target_name
				&& unalias_type(tc.resolve_type(rhs_id)) !is Pointer
				&& !tc.storage_expr_contains_target_pointer(rhs_id, aliases, target_param_idx) {
				// Aggregate temporaries can retain non-target parameter sources in their
				// fields, but copying the mutable target by value must not make the copy
				// another lvalue rooted at that target.
				alias_sources = alias_sources.filter(it != target_param_idx)
			}
			lhs_ids << lhs_id
			rhs_sources << assigned_sources
			rhs_alias_sources << alias_sources
		}
		lhs_aliases := storage_param_sources_clone(aliases)
		for pair_idx, lhs_id in lhs_ids {
			lhs := tc.a.nodes[int(lhs_id)]
			if lhs.kind != .ident || lhs.value == target_name {
				if target_path := tc.storage_lvalue_path_from_param(lhs_id, target_name, lhs_aliases, target_param_idx) {
					if target_path.len == 0 {
						writes.clear()
					}
					writes[target_path] = rhs_sources[pair_idx]
				}
			}
			if lhs.kind == .ident && lhs.value != target_name {
				aliases[lhs.value] = rhs_alias_sources[pair_idx]
			}
		}
		return
	}
	if node.kind == .call && node.children_count > 0 {
		call_name := tc.resolved_call_name(id) or {
			tc.visible_mutation_call_name(id, node, target_type_id, decl_mod)
		}
		if call_name.len > 0 {
			called_mod := tc.fn_type_modules[call_name] or { decl_mod }
			if decl := tc.visible_mutation_fn_decl(call_name, called_mod) {
				mut is_method := false
				mut receiver_is_mut := false
				if receiver := tc.visible_mutation_fn_param(decl, 0) {
					is_method = receiver.op == .dot
					receiver_is_mut = receiver.is_mut
				}
				param_offset := if is_method { 1 } else { 0 }
				mut nested_target_idxs := []int{}
				mut nested_target_ids := []flat.NodeId{}
				mut rebound_alias_names := []string{}
				mut rebound_target_idxs := []int{}
				callee := tc.a.child_node(&node, 0)
				if is_method && receiver_is_mut && callee.kind == .selector
					&& callee.children_count > 0
					&& tc.storage_lvalue_is_rooted_at_param_alias(tc.a.child(callee, 0), target_name, aliases, target_param_idx) {
					nested_target_idxs << 0
					nested_target_ids << tc.a.child(callee, 0)
				}
				for i in 1 .. node.children_count {
					arg_id := tc.a.child(&node, i)
					arg := tc.a.nodes[int(arg_id)]
					nested_target_idx := i - 1 + param_offset
					// Transform lowers `mut x` arguments in place, dropping the marker, and a
					// later storage query can read that lowered body. The callee's `mut`
					// parameter is what lets it write through the argument.
					if !arg.is_mut && !tc.visible_mutation_fn_param_is_mut(decl, nested_target_idx) {
						continue
					}
					if tc.storage_lvalue_is_rooted_at_param_alias(arg_id, target_name, aliases, target_param_idx) {
						if nested_target_idx !in nested_target_idxs {
							nested_target_idxs << nested_target_idx
							nested_target_ids << arg_id
						}
					} else if alias_name := tc.storage_local_pointer_alias_name(tc.call_arg_value(arg_id)) {
						if alias_name != target_name && alias_name !in rebound_alias_names {
							rebound_alias_names << alias_name
							rebound_target_idxs << nested_target_idx
						}
					}
				}
				for alias_i, nested_target_idx in rebound_target_idxs {
					nested_writes := tc.param_storage_writes_for_decl(decl, nested_target_idx, mut visiting)
					source_param_idxs := nested_writes[''] or { continue }
					definite_paths := tc.param_storage_direct_definite_write_paths_for_decl(decl, nested_target_idx)
					alias_name := rebound_alias_names[alias_i]
					mut call_sources := if '' in definite_paths
						&& nested_target_idx !in source_param_idxs {
						[]int{}
					} else {
						aliases[alias_name].clone()
					}
					for source_param_idx in source_param_idxs {
						mut source_id := flat.empty_node
						if is_method && source_param_idx == 0 && callee.kind == .selector
							&& callee.children_count > 0 {
							source_id = tc.a.child(callee, 0)
						} else {
							child_idx := source_param_idx - param_offset + 1
							if child_idx >= 1 && child_idx < node.children_count {
								source_id = tc.a.child(&node, child_idx)
							}
						}
						if tc.valid_node_id(source_id) {
							tc.collect_storage_source_params(source_id, aliases, target_param_idx, mut call_sources)
						}
					}
					aliases[alias_name] = call_sources
				}
				for nested_target_i, nested_target_idx in nested_target_idxs {
					target_path := tc.storage_lvalue_path_from_param(nested_target_ids[nested_target_i], target_name, aliases, target_param_idx) or { continue }
					nested_writes := tc.param_storage_writes_for_decl(decl, nested_target_idx, mut visiting)
					definite_paths := tc.param_storage_direct_definite_write_paths_for_decl(decl, nested_target_idx)
					for nested_path, source_param_idxs in nested_writes {
						write_path := if nested_path == '*' {
							'*'
						} else {
							target_path + nested_path
						}
						mut call_sources := if nested_path in definite_paths
							&& nested_target_idx !in source_param_idxs {
							[]int{}
						} else {
							writes[write_path].clone()
						}
						for source_param_idx in source_param_idxs {
							mut source_id := flat.empty_node
							if is_method && source_param_idx == 0 && callee.kind == .selector
								&& callee.children_count > 0 {
								source_id = tc.a.child(callee, 0)
							} else {
								child_idx := source_param_idx - param_offset + 1
								if child_idx >= 1 && child_idx < node.children_count {
									source_id = tc.a.child(&node, child_idx)
								}
							}
							if tc.valid_node_id(source_id) {
								tc.collect_storage_source_params(source_id, aliases, target_param_idx, mut call_sources)
							}
						}
						writes[write_path] = call_sources
					}
				}
			}
		}
	}
	for i in 0 .. node.children_count {
		tc.collect_param_storage_sources(tc.a.child(&node, i), target_name, target_type_id, target_param_idx, decl_mod, mut aliases, mut visiting, mut writes, mut exited_writes, mut loop_exits, mut exited_aliases, active_defer_count, mut exited_defer_counts)
	}
}

fn (tc &TypeChecker) param_storage_writes_for_decl_unscoped(decl VisibleMutationFnDecl, target_param_idx int, mut visiting map[u64]bool) map[string][]int {
	target_param := tc.visible_mutation_fn_param(decl, target_param_idx) or {
		return map[string][]int{}
	}
	if !target_param.is_mut {
		return map[string][]int{}
	}
	cache_id := visible_mutation_cache_id(decl, target_param_idx)
	if cache_id in visiting {
		return map[string][]int{}
	}
	fn_node := tc.a.nodes[decl.idx]
	mut param_names := []string{}
	mut body_start := 0
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(&fn_node, i)
		if child.kind != .param {
			body_start = i
			break
		}
		param_names << child.value
		body_start = i + 1
	}
	if target_param_idx >= param_names.len {
		return map[string][]int{}
	}
	mut aliases := map[string][]int{}
	for i, name in param_names {
		aliases[name] = [i]
	}
	visiting[cache_id] = true
	mut writes := map[string][]int{}
	mut exited_writes := map[string][]int{}
	mut loop_exits := []StorageParamLoopExit{}
	mut exited_aliases := []map[string][]int{}
	mut exited_defer_counts := []int{}
	mut deferred_stmts := []flat.NodeId{}
	// A block resolves jumps to its own labels; the function body is not a block, so a
	// forward `goto` to a body-level label is joined here. Statements it skips do not run.
	mut body_labels := map[string]bool{}
	for i in body_start .. fn_node.children_count {
		child := tc.a.child_node(&fn_node, i)
		if child.kind == .label_stmt && child.value.len > 0 {
			body_labels[child.value] = true
		}
	}
	mut label_aliases := map[string]map[string][]int{}
	mut label_writes := map[string]map[string][]int{}
	mut continues := true
	for i in body_start .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		child := tc.a.nodes[int(child_id)]
		if child.kind == .defer_stmt {
			if continues {
				deferred_stmts << child_id
			}
			continue
		}
		if child.kind == .label_stmt {
			if incoming := label_aliases[child.value] {
				if continues {
					storage_param_sources_join(mut aliases, incoming)
					storage_param_writes_merge(mut writes, label_writes[child.value])
				} else {
					aliases = storage_param_sources_clone(incoming)
					writes = storage_param_sources_clone(label_writes[child.value])
				}
				continues = true
			}
		}
		if !continues {
			continue
		}
		exit_start := loop_exits.len
		tc.collect_param_storage_sources(child_id, target_param.value, target_param.typ, target_param_idx, decl.mod, mut aliases, mut visiting, mut writes, mut exited_writes, mut loop_exits, mut exited_aliases, deferred_stmts.len, mut exited_defer_counts)
		for exit in loop_exits[exit_start..] {
			if !exit.is_goto || exit.label !in body_labels {
				continue
			}
			mut joined_aliases := storage_param_sources_clone(label_aliases[exit.label])
			storage_param_sources_join(mut joined_aliases, exit.aliases)
			label_aliases[exit.label] = joined_aliases.move()
			mut joined_writes := storage_param_sources_clone(label_writes[exit.label])
			storage_param_writes_merge(mut joined_writes, exit.writes)
			label_writes[exit.label] = joined_writes.move()
		}
		if child.kind == .return_stmt {
			break
		}
		if tc.storage_node_ends_control_flow(child_id) {
			continues = false
		}
	}
	storage_param_writes_merge(mut exited_writes, writes)
	exited_aliases << storage_param_sources_clone(aliases)
	exited_defer_counts << deferred_stmts.len
	mut deferred_results := map[string][]int{}
	for exit_idx, exit_state in exited_aliases {
		mut deferred_aliases := storage_param_sources_clone(exit_state)
		mut deferred_writes := storage_param_sources_clone(exited_writes)
		for i := exited_defer_counts[exit_idx]; i > 0; i-- {
			defer_node := tc.a.nodes[int(deferred_stmts[i - 1])]
			mut deferred_exited_writes := map[string][]int{}
			mut deferred_loop_exits := []StorageParamLoopExit{}
			mut deferred_exited_aliases := []map[string][]int{}
			mut deferred_exited_defer_counts := []int{}
			for j in 0 .. defer_node.children_count {
				tc.collect_param_storage_sources(tc.a.child(&defer_node, j), target_param.value, target_param.typ, target_param_idx, decl.mod, mut deferred_aliases, mut visiting, mut deferred_writes, mut deferred_exited_writes, mut deferred_loop_exits, mut deferred_exited_aliases, 0, mut deferred_exited_defer_counts)
			}
			storage_param_writes_merge(mut deferred_writes, deferred_exited_writes)
			storage_param_loop_exit_writes_merge(mut deferred_writes, deferred_loop_exits)
		}
		storage_param_writes_merge(mut deferred_results, deferred_writes)
	}
	if deferred_stmts.len > 0 {
		exited_writes = deferred_results.move()
	}
	visiting.delete(cache_id)
	return exited_writes
}

fn (tc &TypeChecker) param_storage_source_params_for_decl(decl VisibleMutationFnDecl, target_param_idx int, mut visiting map[u64]bool) []int {
	if target_param_idx == 0 && tc.visible_mutation_fn_param(decl, 1) == none {
		// This result excludes the target itself, so no other source can remain.
		return []int{}
	}
	writes := tc.param_storage_writes_for_decl(decl, target_param_idx, mut visiting)
	mut sources := []int{}
	for _, params in writes {
		for param_idx in params {
			if param_idx != target_param_idx && param_idx !in sources {
				sources << param_idx
			}
		}
	}
	sources.sort()
	return sources
}

fn (tc &TypeChecker) indirect_call_param_storage_source_params(call flat.Node, target_param_idx int) []int {
	if call.children_count == 0 {
		return []int{}
	}
	fn_type := fn_type_from_type(tc.resolve_type(tc.a.child(&call, 0))) or { return []int{} }
	if target_param_idx >= fn_type.params.len
		|| !fn_type.params[target_param_idx].is_mut {
		return []int{}
	}
	mut sources := []int{cap: fn_type.params.len - 1}
	for param_idx in 0 .. fn_type.params.len {
		if param_idx != target_param_idx {
			sources << param_idx
		}
	}
	return sources
}

fn (tc &TypeChecker) visible_mutation_call_module(call flat.Node, call_name string) string {
	if module_name := tc.fn_type_modules[call_name] {
		if module_name.len > 0 {
			return module_name
		}
	}
	if source_file := tc.a.source_files[call.pos.id] {
		module_name := tc.file_modules[source_file.name] or { 'main' }
		return if module_name.len > 0 { module_name } else { 'main' }
	}
	return ''
}

// call_param_storage_source_params returns parameters whose values a source function
// may assign into the mutable target parameter or one of its descendants.
pub fn (tc &TypeChecker) call_param_storage_source_params(id flat.NodeId, target_param_idx int) []int {
	if !tc.valid_node_id(id) || target_param_idx < 0 {
		return []int{}
	}
	call := tc.a.nodes[int(id)]
	if call.kind != .call {
		return []int{}
	}
	call_name := tc.resolved_call_name(id) or {
		return tc.indirect_call_param_storage_source_params(call, target_param_idx)
	}
	decl_module := tc.visible_mutation_call_module(call, call_name)
	decl := tc.visible_mutation_fn_decl(call_name, decl_module) or {
		return tc.indirect_call_param_storage_source_params(call, target_param_idx)
	}
	if !isnil(tc.callback_param_flows) {
		if targets := tc.callback_param_flows.storage_sources[decl.idx] {
			if sources := targets[target_param_idx] {
				return sources
			}
		}
	}
	mut visiting := map[u64]bool{}
	return tc.param_storage_source_params_for_decl(decl, target_param_idx, mut visiting)
}

// call_param_flows_to_callback reports whether a resolved function passes one source
// parameter to an invocation of one of its function-valued parameters, including through
// resolved wrappers.
pub fn (tc &TypeChecker) call_param_flows_to_callback(id flat.NodeId, callback_param_idx int, source_param_idx int) bool {
	if !tc.valid_node_id(id) || callback_param_idx < 0 || source_param_idx < 0 {
		return false
	}
	call := tc.a.nodes[int(id)]
	call_name := tc.resolved_call_name(id) or { return false }
	decl_module := tc.visible_mutation_call_module(call, call_name)
	decl := tc.visible_mutation_fn_decl(call_name, decl_module) or { return false }
	if !isnil(tc.callback_param_flows) {
		if pairs := tc.callback_param_flows.flows[decl.idx] {
			if flows := pairs[callback_param_flow_key(callback_param_idx, source_param_idx)] {
				return flows
			}
		}
	}
	mut visiting := map[u64]bool{}
	return tc.visible_fn_param_flows_to_callback(decl, callback_param_idx, source_param_idx, mut visiting)
}

// CallbackParamFlows holds call_param_flows_to_callback and
// call_param_storage_source_params results computed while the function bodies were
// still as checked.
@[heap]
struct CallbackParamFlows {
mut:
	// fn_decl node index -> callback_param_flow_key -> whether the source parameter
	// reaches an invocation of the callback parameter. A missing pair was not computed.
	flows map[int]map[u32]bool
	// fn_decl node index -> mutable target parameter index -> the parameters whose
	// values the function may store into that target. A missing target was not computed.
	storage_sources map[int]map[int][]int
}

fn callback_param_flow_key(callback_param_idx int, source_param_idx int) u32 {
	return (u32(callback_param_idx) << 16) | u32(source_param_idx & 0xffff)
}

// prepare_callback_param_flows computes call_param_flows_to_callback for each
// function-valued parameter of every source function, and the `mut` parameter storage
// sources of the callees of functions that call `.map()`, before transform runs.
// Transform lowers bodies in place, in parallel workers, so a later query can read
// a callee that is already lowered or being lowered: `chosen := match c { true {
// callback } else { other } }` then reads `chosen := __match_val_1`, and the flow
// from `callback` to `chosen(value)` is lost. Likewise a lowered helper that stores a
// parameter through a rebound `mut` alias no longer shows that store, and lowering a
// `.map()` then frees a source whose element address the helper kept. Only functions in
// `used_fns` are summarized when it is not empty: the queries come from calls in
// reachable bodies.
// Queries for other pairs and functions, such as generic specializations created
// later, still walk the body.
pub fn (mut tc TypeChecker) prepare_callback_param_flows(used_fns map[string]bool) {
	mut summary := &CallbackParamFlows{}
	old_file := tc.cur_file
	old_module := tc.cur_module
	mut cur_mod := ''
	for i in tc.top_level_idx {
		node := tc.a.nodes[i]
		match node.kind {
			.file {
				tc.cur_file = node.value
				cur_mod = tc.file_modules[node.value] or { '' }
			}
			.module_decl {
				cur_mod = node.value
			}
			.fn_decl {
				if used_fns.len > 0 {
					qname := checker_qualified_fn_name(cur_mod, node.value)
					if !used_fns[qname] && !used_fns[tc.cached_c_name(qname)] {
						continue
					}
				}
				tc.cur_module = if cur_mod.len > 0 { cur_mod } else { 'main' }
				tc.prepare_array_map_callee_storage_sources(flat.NodeId(i), mut summary)
				mut params := []flat.Node{}
				for j in 0 .. node.children_count {
					child := tc.a.child_node(&node, j)
					if child.kind != .param {
						break
					}
					params << *child
				}
				if params.len < 2 {
					continue
				}
				decl := VisibleMutationFnDecl{
					idx: i
					mod: cur_mod
				}
				mut pairs := map[u32]bool{}
				for callback_idx, param in params {
					if flat.source_type_shape(param.typ).has(.variadic)
						|| fn_type_from_type(unalias_type(tc.parse_type(param.typ))) == none {
						continue
					}
					for source_idx in 0 .. params.len {
						if source_idx == callback_idx {
							continue
						}
						mut visiting := map[u64]bool{}
						pairs[callback_param_flow_key(callback_idx, source_idx)] = tc.visible_fn_param_flows_to_callback(decl,
							callback_idx, source_idx, mut visiting)
					}
				}
				if pairs.len > 0 {
					summary.flows[i] = pairs.move()
				}
			}
			else {}
		}
	}
	tc.cur_file = old_file
	tc.cur_module = old_module
	tc.callback_param_flows = summary
}

// prepare_array_map_callee_storage_sources records call_param_storage_source_params for
// the callees of a function that calls `.map()`. Transform asks about them only while it
// lowers such a call, to learn whether a callee keeps the address of a mapped element.
fn (mut tc TypeChecker) prepare_array_map_callee_storage_sources(fn_id flat.NodeId, mut summary CallbackParamFlows) {
	mut stack := [fn_id]
	mut calls := []flat.NodeId{}
	mut maps_array := false
	for stack.len > 0 {
		id := stack.pop()
		if !tc.valid_node_id(id) {
			continue
		}
		node := tc.a.nodes[int(id)]
		if node.kind == .call && node.children_count > 0 {
			calls << id
			callee := tc.a.child_node(&node, 0)
			if callee.kind == .selector && callee.value == 'map' {
				maps_array = true
			}
		}
		for i in 0 .. node.children_count {
			stack << tc.a.child(&node, i)
		}
	}
	if !maps_array {
		return
	}
	for id in calls {
		call := tc.a.nodes[int(id)]
		call_name := tc.resolved_call_name(id) or { continue }
		decl := tc.visible_mutation_fn_decl(call_name, tc.visible_mutation_call_module(call,
			call_name)) or { continue }
		if decl.idx in summary.storage_sources {
			continue
		}
		mut storage := map[int][]int{}
		mut target_idx := 0
		for {
			param := tc.visible_mutation_fn_param(decl, target_idx) or { break }
			if param.is_mut {
				mut visiting := map[u64]bool{}
				storage[target_idx] = tc.param_storage_source_params_for_decl(decl, target_idx, mut
					visiting)
			}
			target_idx++
		}
		summary.storage_sources[decl.idx] = storage.move()
	}
}

fn (tc &TypeChecker) visible_fn_param_flows_to_callback(decl VisibleMutationFnDecl, callback_param_idx int, source_param_idx int, mut visiting map[u64]bool) bool {
	key := (u64(decl.idx + 1) << 32) | (u64(callback_param_idx + 1) << 16) | u64(source_param_idx + 1)
	if visiting[key] {
		return false
	}
	visiting[key] = true
	callback_param := tc.visible_mutation_fn_param(decl, callback_param_idx) or { return false }
	source_param := tc.visible_mutation_fn_param(decl, source_param_idx) or { return false }
	fn_node := tc.a.nodes[decl.idx]
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		if tc.node_invokes_callback_with_param(child_id, callback_param.value, source_param.value, decl, mut visiting) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) node_invokes_callback_with_param(id flat.NodeId, callback_name string, source_name string, owner_decl VisibleMutationFnDecl, mut visiting map[u64]bool) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.fn_decl, .fn_literal, .lambda_expr] {
		return false
	}
	if node.kind == .call && node.children_count > 1 {
		callee_id := tc.a.child(&node, 0)
		callee := tc.a.node(callee_id)
		if tc.callback_arg_is_rooted_at_ident(callee_id, callback_name, owner_decl) {
			for i in 1 .. node.children_count {
				if tc.callback_arg_is_rooted_at_ident(tc.call_arg_value(tc.a.child(&node, i)), source_name, owner_decl) {
					return true
				}
			}
		}
		if called_name := tc.resolved_call_name(id) {
			decl_module := tc.fn_type_modules[called_name] or { owner_decl.mod }
			if decl := tc.visible_mutation_fn_decl(called_name, decl_module) {
				first_param := tc.visible_mutation_fn_param(decl, 0) or { flat.Node{} }
				param_offset := if first_param.kind == .param && first_param.op == .dot {
					1
				} else {
					0
				}
				mut callback_idx := -1
				mut source_idx := -1
				if param_offset == 1 && callee.kind == .selector && callee.children_count > 0 {
					receiver_id := tc.a.child(callee, 0)
					if tc.callback_arg_is_rooted_at_ident(receiver_id, callback_name, owner_decl) {
						callback_idx = 0
					}
					if tc.callback_arg_is_rooted_at_ident(receiver_id, source_name, owner_decl) {
						source_idx = 0
					}
				}
				for i in 1 .. node.children_count {
					arg_id := tc.call_arg_value(tc.a.child(&node, i))
					param_idx := i - 1 + param_offset
					if tc.callback_arg_is_rooted_at_ident(arg_id, callback_name, owner_decl) {
						callback_idx = param_idx
					}
					if tc.callback_arg_is_rooted_at_ident(arg_id, source_name, owner_decl) {
						source_idx = param_idx
					}
				}
				if callback_idx >= 0 && source_idx >= 0
					&& tc.visible_fn_param_flows_to_callback(decl, callback_idx, source_idx, mut visiting) {
					return true
				}
			}
		}
	}
	for i in 0 .. node.children_count {
		if tc.node_invokes_callback_with_param(tc.a.child(&node, i), callback_name, source_name, owner_decl, mut visiting) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) callback_arg_is_rooted_at_ident(id flat.NodeId, name string, owner_decl VisibleMutationFnDecl) bool {
	mut pending := [id]
	mut seen := map[int]bool{}
	for pending.len > 0 && seen.len < 64 {
		current := pending.pop()
		if !tc.valid_node_id(current) {
			continue
		}
		if seen[int(current)] {
			continue
		}
		seen[int(current)] = true
		node := tc.a.node(current)
		if node.kind == .ident {
			if node.value == name {
				return true
			}
			pending << tc.visible_fn_local_binding_rhs_before(owner_decl, node.value, current)
			continue
		}
		if node.kind in [.paren, .prefix, .selector, .index, .cast_expr, .as_expr, .expr_stmt]
			&& node.children_count > 0 {
			pending << tc.a.child(node, 0)
			continue
		}
		if node.kind in [.if_expr, .match_stmt] {
			for i in 1 .. node.children_count {
				pending << tc.a.child(node, i)
			}
			continue
		}
		if node.kind == .or_expr {
			for i in 0 .. node.children_count {
				pending << tc.a.child(node, i)
			}
			continue
		}
		if node.kind in [.block, .match_branch] && node.children_count > 0 {
			pending << tc.a.child(node, node.children_count - 1)
			continue
		}
		if node.kind in [.array_literal, .array_init, .map_init, .struct_init, .assoc, .field_init] {
			for i in 0 .. node.children_count {
				pending << tc.a.child(node, i)
			}
			continue
		}
	}
	return false
}

fn (tc &TypeChecker) callback_binding_arg_is_ident(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .ident {
		return node.value == name
	}
	if node.kind in [.paren, .prefix, .cast_expr, .as_expr, .expr_stmt] && node.children_count > 0 {
		return tc.callback_binding_arg_is_ident(tc.a.child(node, 0), name)
	}
	return false
}

fn (tc &TypeChecker) callback_binding_call_sources(id flat.NodeId, name string, potential bool) []flat.NodeId {
	if !tc.valid_node_id(id) || name == '' {
		return []
	}
	call := tc.a.node(id)
	if call.kind != .call || call.children_count == 0 {
		return []
	}
	call_name := tc.resolved_call_name(id) or { return [] }
	decl_module := tc.visible_mutation_call_module(call, call_name)
	decl := tc.visible_mutation_fn_decl(call_name, decl_module) or { return [] }
	first_param := tc.visible_mutation_fn_param(decl, 0) or { flat.Node{} }
	is_method := first_param.kind == .param && first_param.op == .dot
	param_offset := if is_method { 1 } else { 0 }
	callee := tc.a.child_node(call, 0)
	mut target_param_idxs := []int{}
	if is_method && callee.kind == .selector && callee.children_count > 0
		&& tc.callback_binding_arg_is_ident(tc.a.child(callee, 0), name) {
		target_param_idxs << 0
	}
	for i in 1 .. call.children_count {
		arg_id := tc.call_arg_value(tc.a.child(call, i))
		if tc.callback_binding_arg_is_ident(arg_id, name) {
			target_param_idxs << i - 1 + param_offset
		}
	}
	mut result := []flat.NodeId{}
	mut probe := tc.storage_query_probe
	for target_param_idx in target_param_idxs {
		if potential || !isnil(probe) {
			target_param := tc.visible_mutation_fn_param(decl, target_param_idx) or {
				if !isnil(probe) { probe.uncertain = true }
				return [flat.empty_node]
			}
			if !target_param.is_mut { continue }
			if !potential {
				probe.uncertain = true
				return []
			}
		}
		mut source_param_idxs := []int{}
		if potential {
			for child_idx in 0 .. call.children_count {
				if child_idx == 0 && !is_method { continue }
				param_idx := child_idx - 1 + param_offset
				if param_idx != target_param_idx { source_param_idxs << param_idx }
			}
		} else {
			source_param_idxs = tc.call_param_storage_source_params(id, target_param_idx)
		}
		for source_param_idx in source_param_idxs {
			mut source_id := flat.empty_node
			if is_method && source_param_idx == 0 && callee.kind == .selector
				&& callee.children_count > 0 {
				source_id = tc.a.child(callee, 0)
			} else {
				child_idx := source_param_idx - param_offset + 1
				if child_idx >= 1 && child_idx < call.children_count {
					source_id = tc.call_arg_value(tc.a.child(call, child_idx))
				}
			}
			if tc.valid_node_id(source_id) && source_id !in result {
				if potential {
					params := tc.fn_param_types[call_name]
					if source_param_idx >= params.len { return [flat.empty_node] }
					formal_type := unalias_type(params[source_param_idx])
					source_type := unalias_type(tc.resolve_type(source_id))
					// Exact and potential histories feed the observer the same raw argument.
					// Leave unresolved types to the exact analysis.
					if formal_type is Unknown || source_type is Unknown {
						return [flat.empty_node]
					}
				}
				result << source_id
			}
		}
	}
	return result
}

fn (tc &TypeChecker) collect_visible_binding_scopes(id flat.NodeId, target_id flat.NodeId, name string, parent_scope int, mut scope_parents map[int]int, mut decl_offsets map[int]int, mut use_scope []int) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	mut current_scope := parent_scope
	if node.kind == .block {
		current_scope = int(id)
		if current_scope !in scope_parents {
			scope_parents[current_scope] = parent_scope
		}
	}
	if id == target_id {
		use_scope[0] = current_scope
	}
	if node.kind == .decl_assign {
		for i := 0; i + 1 < int(node.children_count); i += 2 {
			lhs := tc.a.child_node(node, i)
			if lhs.kind == .ident && lhs.value == name {
				if current_scope !in decl_offsets || lhs.pos.offset < decl_offsets[current_scope] {
					decl_offsets[current_scope] = lhs.pos.offset
				}
			}
		}
	}
	if node.kind in [.fn_literal, .lambda_expr] {
		return
	}
	for i in 0 .. node.children_count {
		tc.collect_visible_binding_scopes(tc.a.child(node, i), target_id, name, current_scope, mut scope_parents, mut decl_offsets, mut use_scope)
	}
}

fn visible_binding_scope_at_offset(scope int, offset int, root_scope int, scope_parents map[int]int, decl_offsets map[int]int) int {
	mut current := scope
	for current >= 0 {
		if decl_offset := decl_offsets[current] {
			if decl_offset < offset {
				return current
			}
		}
		if current == root_scope {
			break
		}
		current = scope_parents[current] or { root_scope }
	}
	return root_scope
}

fn (tc &TypeChecker) collect_visible_binding_gotos_and_labels(id flat.NodeId, mut gotos []flat.NodeId, mut labels map[string][]flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] {
		return
	}
	if node.kind == .goto_stmt {
		gotos << id
	} else if node.kind == .label_stmt && node.value.len > 0 {
		labels[node.value] << id
	}
	for i in 0 .. node.children_count {
		tc.collect_visible_binding_gotos_and_labels(tc.a.child(node, i), mut gotos, mut labels)
	}
}

fn (tc &TypeChecker) visible_binding_can_be_bypassed_by_goto(binding_pos token.Pos, use_pos token.Pos, gotos []flat.NodeId, labels map[string][]flat.NodeId) bool {
	for goto_id in gotos {
		jump := tc.a.node(goto_id)
		if jump.pos.id != binding_pos.id || jump.pos.offset >= binding_pos.offset {
			continue
		}
		for label_id in labels[jump.value] {
			label := tc.a.node(label_id)
			if label.pos.id == binding_pos.id && label.pos.offset > binding_pos.offset
				&& label.pos.offset <= use_pos.offset {
				return true
			}
		}
	}
	return false
}

fn (tc &TypeChecker) visible_fn_local_binding_rhs_before(decl VisibleMutationFnDecl, name string, use_id flat.NodeId) []flat.NodeId {
	return tc.visible_fn_local_binding_sources_before(decl, name, use_id, false)
}

fn (tc &TypeChecker) visible_fn_local_binding_sources_before(decl VisibleMutationFnDecl, name string, use_id flat.NodeId, potential bool) []flat.NodeId {
	if name == '' || !tc.valid_node_id(use_id) || decl.idx < 0 || decl.idx >= tc.a.nodes.len {
		return []
	}
	use_pos := tc.a.node(use_id).pos
	fn_node := tc.a.nodes[decl.idx]
	root_scope := decl.idx
	mut scope_parents := map[int]int{}
	scope_parents[root_scope] = -1
	mut decl_offsets := map[int]int{}
	mut use_scope := [root_scope]
	for i in 0 .. fn_node.children_count {
		tc.collect_visible_binding_scopes(tc.a.child(&fn_node, i), use_id, name, root_scope, mut scope_parents, mut decl_offsets, mut use_scope)
	}
	mut gotos := []flat.NodeId{}
	mut labels := map[string][]flat.NodeId{}
	if !potential {
		for i in 0 .. fn_node.children_count {
			tc.collect_visible_binding_gotos_and_labels(tc.a.child(&fn_node, i), mut gotos, mut labels)
		}
	}
	target_scope := visible_binding_scope_at_offset(use_scope[0], use_pos.offset, root_scope, scope_parents, decl_offsets)
	mut stack := []flat.NodeId{}
	mut stack_conditional := []bool{}
	mut stack_scopes := []int{}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		if tc.a.node(child_id).kind != .param {
			stack << child_id
			stack_conditional << false
			stack_scopes << root_scope
		}
	}
	mut seen := map[int]bool{}
	mut latest_definite_ids := []flat.NodeId{}
	mut latest_definite_offset := -1
	mut conditional_ids := []flat.NodeId{}
	mut conditional_offsets := []int{}
	mut potential_ids := []flat.NodeId{}
	for stack.len > 0 {
		current_id := stack.pop()
		current_conditional := stack_conditional.pop()
		parent_scope := stack_scopes.pop()
		if seen[int(current_id)] || !tc.valid_node_id(current_id) {
			continue
		}
		seen[int(current_id)] = true
		current_node := tc.a.node(current_id)
		current_scope := if current_node.kind == .block { int(current_id) } else { parent_scope }
		if current_node.kind in [.decl_assign, .assign] {
			for i := 0; i + 1 < int(current_node.children_count); i += 2 {
				lhs := tc.a.child_node(current_node, i)
				if lhs.kind != .ident || lhs.value != name || lhs.pos.id != use_pos.id
					|| lhs.pos.offset >= use_pos.offset {
					continue
				}
				binding_scope := if current_node.kind == .decl_assign {
					current_scope
				} else {
					visible_binding_scope_at_offset(current_scope, lhs.pos.offset, root_scope, scope_parents, decl_offsets)
				}
				if binding_scope == target_scope {
					rhs_id := tc.a.child(current_node, i + 1)
					if potential {
						if rhs_id !in potential_ids { potential_ids << rhs_id }
					} else if current_conditional
						|| tc.visible_binding_can_be_bypassed_by_goto(lhs.pos, use_pos, gotos, labels) {
						conditional_ids << rhs_id
						conditional_offsets << lhs.pos.offset
					} else if lhs.pos.offset > latest_definite_offset {
						latest_definite_ids = [rhs_id]
						latest_definite_offset = lhs.pos.offset
					}
				}
			}
		}
		if current_node.kind == .call && current_node.pos.id == use_pos.id
			&& current_node.pos.offset < use_pos.offset
			&& visible_binding_scope_at_offset(current_scope, current_node.pos.offset, root_scope,
				scope_parents, decl_offsets) == target_scope {
			call_sources := tc.callback_binding_call_sources(current_id, name, potential)
			if call_sources.len > 0 {
				if potential {
					for source_id in call_sources {
						if source_id !in potential_ids { potential_ids << source_id }
					}
				} else if current_conditional
					|| tc.visible_binding_can_be_bypassed_by_goto(current_node.pos, use_pos, gotos, labels) {
					for source_id in call_sources {
						conditional_ids << source_id
						conditional_offsets << current_node.pos.offset
					}
				} else if current_node.pos.offset > latest_definite_offset {
					latest_definite_ids = call_sources.clone()
					latest_definite_offset = current_node.pos.offset
				}
			}
		}
		if current_node.kind in [.fn_literal, .lambda_expr] {
			continue
		}
		child_conditional := current_conditional
			|| current_node.kind in [.if_expr, .match_stmt, .match_branch, .or_expr, .for_stmt,
				.for_in_stmt, .select_stmt, .select_branch, .comptime_if, .comptime_for]
		for i in 0 .. current_node.children_count {
			stack << tc.a.child(current_node, i)
			stack_conditional << child_conditional
			stack_scopes << current_scope
		}
	}
	if potential { return potential_ids }
	mut result := []flat.NodeId{}
	result << latest_definite_ids
	for i, conditional_id in conditional_ids {
		if conditional_offsets[i] > latest_definite_offset {
			result << conditional_id
		}
	}
	return result
}

// CallParamHint memoizes, across the arguments of one call, what
// visible_call_param and explicit_generic_source_param_is_mut derive from the
// call alone: its visible declaration and its explicit generic source name.
// Every argument of the call would otherwise repeat the same lookups.
struct CallParamHint {
mut:
	decl_known        bool
	decl_found        bool
	decl              VisibleMutationFnDecl
	source_name_known bool
	source_name       string
}

fn (tc &TypeChecker) visible_call_param(info CallInfo, param_idx int) ?flat.Node {
	mut hint := CallParamHint{}
	return tc.visible_call_param_hinted(info, param_idx, mut hint)
}

// visible_call_param_hinted is visible_call_param with the call's declaration
// memoized in `hint`.
fn (tc &TypeChecker) visible_call_param_hinted(info CallInfo, param_idx int, mut hint CallParamHint) ?flat.Node {
	if !hint.decl_known {
		hint.decl_known = true
		decl_module := if info.name.starts_with('C.') {
			tc.cur_module
		} else {
			tc.fn_type_modules[info.name] or { '' }
		}
		if found := tc.visible_mutation_fn_decl(info.name, decl_module) {
			hint.decl = found
			hint.decl_found = true
		}
	}
	if !hint.decl_found {
		return none
	}
	decl := hint.decl
	mut source_param_idx := param_idx
	if info.has_implicit_veb_ctx {
		fn_node := tc.a.nodes[decl.idx]
		ctx_idx := tc.fn_implicit_veb_ctx_insert_index(fn_node)
		if source_param_idx == ctx_idx {
			return none
		}
		if source_param_idx > ctx_idx {
			source_param_idx--
		}
	}
	return tc.visible_mutation_fn_param(decl, source_param_idx)
}

fn (tc &TypeChecker) call_param_requires_mut_pointer_slot(info CallInfo, param_idx int) bool {
	param := tc.visible_call_param(info, param_idx) or { return false }
	return param.is_mut && param.op == .amp && flat.source_type_shape(param.typ).has(.pointer)
}

// A nominal pointer alias already carries its pointer in the declared type. Its
// mutable signature adds a caller slot, just like an explicit `mut value &T`.
// Use canonical metadata here so imported aliases retain their declaration context.
fn mut_pointer_alias_slot_type(typ &Type) bool {
	if typ !is Pointer {
		return false
	}
	return typ.base_type is Alias && unalias_type(typ.base_type) is Pointer
}

// explicit_generic_source_name is the name of the generic source declaration
// of `call`: the base of an explicit `name[T](...)` callee, or the name before
// the `_T_` of an instantiated call name; '' when the call has neither.
fn (tc &TypeChecker) explicit_generic_source_name(call flat.Node, info CallInfo, mut hint CallParamHint) string {
	if hint.source_name_known {
		return hint.source_name
	}
	mut name := ''
	if call.children_count > 0 {
		callee := tc.a.child_node(&call, 0)
		if callee.kind == .index && callee.children_count > 0 {
			base := tc.a.child_node(callee, 0)
			name = tc.generic_call_base_name(*base) or { '' }
		}
	}
	if name.len == 0 && info.name.index_after_('_T_', 0) >= 0 {
		name = info.name.all_before('_T_')
	}
	hint.source_name_known = true
	hint.source_name = name
	return name
}

fn (tc &TypeChecker) explicit_generic_source_param_is_mut(call flat.Node, info CallInfo, param_idx int) bool {
	mut hint := CallParamHint{}
	return tc.explicit_generic_source_param_is_mut_hinted(call, info, param_idx, mut hint)
}

// explicit_generic_source_param_is_mut_hinted is explicit_generic_source_param_is_mut
// with the call's generic source name memoized in `hint`.
fn (tc &TypeChecker) explicit_generic_source_param_is_mut_hinted(call flat.Node, info CallInfo, param_idx int, mut hint CallParamHint) bool {
	name := tc.explicit_generic_source_name(call, info, mut hint)
	if name.len == 0 {
		return false
	}
	decl_module := tc.fn_type_modules[name] or { tc.cur_module }
	decl := tc.visible_mutation_fn_decl(name, decl_module) or { return false }
	param := tc.visible_mutation_fn_param(decl, param_idx) or { return false }
	return param.is_mut
}

fn (tc &TypeChecker) call_param_has_open_generic_source(call flat.Node, info CallInfo, param_idx int) bool {
	mut hint := CallParamHint{}
	return tc.call_param_has_open_generic_source_hinted(call, info, param_idx, mut hint)
}

// call_param_has_open_generic_source_hinted is call_param_has_open_generic_source
// with the call's declaration and generic source name memoized in `hint`.
fn (tc &TypeChecker) call_param_has_open_generic_source_hinted(call flat.Node, info CallInfo, param_idx int, mut hint CallParamHint) bool {
	name := tc.explicit_generic_source_name(call, info, mut hint)
	param := if name.len > 0 {
		decl_module := tc.fn_type_modules[name] or { tc.cur_module }
		decl := tc.visible_mutation_fn_decl(name, decl_module) or { return false }
		tc.visible_mutation_fn_param(decl, param_idx) or { return false }
	} else {
		tc.visible_call_param_hinted(info, param_idx, mut hint) or { return false }
	}
	return tc.type_text_has_generic_placeholder(param.typ)
}

enum ChannelBuiltinCallMethod {
	other
	try_push
	try_pop
}

// channel_builtin_call_method classifies the final call-name spelling once before
// argument checking. This accepts the same raw/malformed spellings as the legacy
// channel-name predicate, without parsing or interning arbitrary function names.
@[direct_array_access]
fn channel_builtin_call_method(name string) ChannelBuiltinCallMethod {
	mut start := 0
	mut end := name.len
	for start < end && is_trim_space_byte(name[start]) {
		start++
	}
	for end > start && is_trim_space_byte(name[end - 1]) {
		end--
	}
	for start < end && name[start] == `&` {
		start++
		for start < end && is_trim_space_byte(name[start]) {
			start++
		}
	}
	if end - start < 5 || name[start] != `c` || name[start + 1] != `h`
		|| name[start + 2] != `a` || name[start + 3] != `n` || name[start + 4] != ` ` {
		return .other
	}
	if end - start >= 9 && name[end - 9..end] == '.try_push' {
		return .try_push
	}
	if end - start >= 8 && name[end - 8..end] == '.try_pop' {
		return .try_pop
	}
	return .other
}

// is_channel_builtin_method_call_name reports whether `name`, behind any `&`
// prefixes, spells the builtin `chan` method `method`. Keep the arbitrary-method
// spelling boundary for callers that do not have a classified call name.
@[direct_array_access]
fn is_channel_builtin_method_call_name(name string, method string) bool {
	mut start := 0
	mut end := name.len
	for start < end && is_trim_space_byte(name[start]) {
		start++
	}
	for end > start && is_trim_space_byte(name[end - 1]) {
		end--
	}
	for start < end && name[start] == `&` {
		start++
		for start < end && is_trim_space_byte(name[start]) {
			start++
		}
	}
	suffix_start := end - method.len
	if end - start < 5 || suffix_start - 1 < start || name[suffix_start - 1] != `.` {
		return false
	}
	if name[start] != `c` || name[start + 1] != `h` || name[start + 2] != `a`
		|| name[start + 3] != `n` || name[start + 4] != ` ` {
		return false
	}
	for i in 0 .. method.len {
		if name[suffix_start + i] != method[i] {
			return false
		}
	}
	return true
}

// is_trim_space_byte reports whether `trim_space` strips the byte `c`.
@[inline]
fn is_trim_space_byte(c u8) bool {
	return c == ` ` || c == `\n` || c == `\t` || c == `\v` || c == `\f` || c == `\r`
}

fn (tc &TypeChecker) call_param_is_mut(info CallInfo, param_idx int) bool {
	mut hint := CallParamHint{}
	return tc.call_param_is_mut_hinted(info, param_idx, mut hint)
}

// call_param_is_mut_hinted is call_param_is_mut with the call's declaration
// memoized in `hint`.
fn (tc &TypeChecker) call_param_is_mut_hinted(info CallInfo, param_idx int, mut hint CallParamHint) bool {
	if info.has_implicit_veb_ctx {
		decl_module := tc.fn_type_modules[info.name] or { '' }
		if decl := tc.visible_mutation_fn_decl(info.name, decl_module) {
			fn_node := tc.a.nodes[decl.idx]
			if param_idx == tc.fn_implicit_veb_ctx_insert_index(fn_node) {
				return true
			}
		}
	}
	if param := tc.visible_call_param_hinted(info, param_idx, mut hint) {
		return param.is_mut
	}
	if info.has_receiver {
		owner := info.name.all_before_last('.')
		method := info.name.all_after_last('.')
		if signature := tc.interface_method_signature_key(flat.source_type_id(owner), method) {
			if params := tc.declaration_param_mutability[signature] {
				return param_idx >= 0 && param_idx < params.len && params[param_idx]
			}
		}
	}
	mut name := info.name
	for name.len > 0 {
		if params := tc.declaration_param_mutability[name] {
			return param_idx >= 0 && param_idx < params.len && params[param_idx]
		}
		if name.starts_with('C.') {
			break
		}
		dot := name.index_u8(`.`)
		if dot < 0 {
			break
		}
		name = name[dot + 1..]
	}
	return false
}

fn (tc &TypeChecker) call_literal_param_is_mut(call flat.Node, param_idx int) bool {
	if call.children_count == 0 || param_idx < 0 {
		return false
	}
	mut callee := tc.a.child_node(&call, 0)
	for callee.kind in [.paren, .expr_stmt] && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind !in [.fn_literal, .lambda_expr] {
		return false
	}
	mut index := 0
	for i in 0 .. callee.children_count {
		param := tc.a.child_node(callee, i)
		if param.kind != .param {
			continue
		}
		if index == param_idx {
			return param.is_mut
		}
		index++
	}
	return false
}

fn (tc &TypeChecker) call_local_fn_value_param_is_mut(call flat.Node, param_idx int, call_id flat.NodeId) bool {
	if call.children_count == 0 || param_idx < 0 {
		return false
	}
	mut callee := tc.a.child_node(&call, 0)
	for callee.kind in [.paren, .expr_stmt] && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind == .index && callee.children_count > 0 && callee.value != 'range' {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind != .ident {
		return false
	}
	rhs_id := tc.local_decl_rhs_before(callee.value, call_id) or { return false }
	mut rhs := tc.a.node(rhs_id)
	for rhs.kind in [.paren, .expr_stmt] && rhs.children_count > 0 {
		rhs = tc.a.child_node(rhs, 0)
	}
	if rhs.kind !in [.fn_literal, .lambda_expr] {
		if rhs.kind == .selector {
			return tc.selector_fn_value_param_is_mut(rhs, param_idx)
		}
		if tc.container_selector_fn_value_param_is_mut(rhs_id, param_idx) {
			return true
		}
		return tc.container_fn_literal_param_is_mut(rhs_id, param_idx) or { false }
	}
	mut index := 0
	for i in 0 .. rhs.children_count {
		param := tc.a.child_node(rhs, i)
		if param.kind != .param {
			continue
		}
		if index == param_idx {
			return param.is_mut
		}
		index++
	}
	return false
}

fn (tc &TypeChecker) container_selector_fn_value_param_is_mut(id flat.NodeId, param_idx int) bool {
	if !tc.valid_node_id(id) || param_idx < 0 {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .selector && tc.selector_fn_value_param_is_mut(node, param_idx) {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.container_selector_fn_value_param_is_mut(tc.a.child(node, i), param_idx) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) container_fn_literal_param_is_mut(id flat.NodeId, param_idx int) ?bool {
	if !tc.valid_node_id(id) || param_idx < 0 {
		return none
	}
	node := tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] {
		mut index := 0
		for i in 0 .. node.children_count {
			param := tc.a.child_node(node, i)
			if param.kind != .param {
				continue
			}
			if index == param_idx {
				return param.is_mut
			}
			index++
		}
		return none
	}
	for i in 0 .. node.children_count {
		if result := tc.container_fn_literal_param_is_mut(tc.a.child(node, i), param_idx) {
			return result
		}
	}
	return none
}

fn (tc &TypeChecker) call_fn_typed_param_is_mut(call flat.Node, param_idx int) bool {
	if call.children_count == 0 || param_idx < 0
		|| !tc.valid_node_id(flat.NodeId(tc.fn_context.node_id)) {
		return false
	}
	mut callee := tc.a.child_node(&call, 0)
	for callee.kind in [.paren, .expr_stmt] && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind != .ident {
		return false
	}
	fn_node := tc.a.node(flat.NodeId(tc.fn_context.node_id))
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(fn_node, i)
		if param.kind != .param || param.value != callee.value {
			continue
		}
		raw_type_id := tc.source_fn_alias_type_text_id(param.typ) or { param.typ }
		modes := fn_diagnostic_parameter_modes_id(raw_type_id)
		return param_idx < modes.len && modes[param_idx] == 'mut'
	}
	return false
}

fn (tc &TypeChecker) call_indexed_fn_value_param_is_mut(call flat.Node, param_idx int) bool {
	if call.children_count == 0 || param_idx < 0 {
		return false
	}
	callee_id := tc.a.child(&call, 0)
	callee := tc.a.node(callee_id)
	if callee.kind != .index || callee.value == 'range' {
		return false
	}
	callee_type := tc.cached_expr_type(callee_id) or { tc.resolve_type(callee_id) }
	fn_type := fn_type_from_type(callee_type) or { return false }
	return param_idx < fn_type.params.len && fn_type.params[param_idx].is_mut
}

fn (tc &TypeChecker) call_field_param_is_mut(node flat.Node, param_idx int) bool {
	if node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(&node, 0)
	return tc.selector_fn_value_param_is_mut(callee, param_idx)
}

fn (tc &TypeChecker) selector_fn_value_param_is_mut(callee &flat.Node, param_idx int) bool {
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(callee, 0)))
	if receiver_type !is Struct {
		return false
	}
	field_type := tc.struct_field_type(receiver_type.source_type_id(), callee.value) or { return false }
	if source_type_id, _ := tc.struct_field_diagnostic_fn_type(receiver_type.source_type_id(), callee.value, 0) {
		modes := fn_diagnostic_parameter_modes_id(source_type_id)
		if param_idx >= 0 && param_idx < modes.len {
			return modes[param_idx] == 'mut'
		}
	}
	callable_type := match field_type {
		OptionType { *field_type.base_type }
		ResultType { *field_type.base_type }
		else { field_type }
	}
	raw_fn_type_id := if callable_type is Alias {
		tc.canonical_fn_alias_type_text_id(callable_type.source_type_id()) or { u32(0) }
	} else {
		callable_type.source_type_id()
	}
	if raw_fn_type_id == 0 {
		return false
	}
	params, _ := fn_diagnostic_type_parts_id(raw_fn_type_id)
	return param_idx >= 0 && param_idx < params.len && params[param_idx].is_mut
}

fn (tc &TypeChecker) call_local_fn_param_is_mut(node flat.Node, param_idx int) bool {
	if node.children_count == 0 {
		return false
	}
	mut callee := tc.a.child_node(&node, 0)
	for callee.kind in [.paren, .expr_stmt] && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind != .ident {
		return false
	}
	if local_type := tc.cur_scope.lookup_id(callee.name_id()) {
		if fn_type := fn_type_from_type(local_type) {
			if param_idx >= 0 && param_idx < fn_type.params.len {
				return fn_type.params[param_idx].is_mut
			}
		}
	}
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if !tc.valid_node_id(fn_id) {
		return false
	}
	fn_node := tc.a.node(fn_id)
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(fn_node, i)
		if param.kind != .param || param.value != callee.value {
			continue
		}
		modes := fn_diagnostic_parameter_modes_id(param.typ)
		return param_idx >= 0 && param_idx < modes.len && modes[param_idx] == 'mut'
	}
	return false
}

fn (tc &TypeChecker) mut_pointer_slot_arg_compatible(actual &Type, expected &Type) bool {
	if tc.type_compatible(actual, expected) {
		return true
	}
	if tc.mut_optional_pointer_arg_compatible(actual, expected) {
		return true
	}
	actual_depth, actual_base := type_pointer_depth_and_base(actual)
	expected_depth, expected_base := type_pointer_depth_and_base(expected)
	if actual_depth == expected_depth + 1 && tc.type_compatible(actual_base, expected_base) {
		// `mut &value` passes the address of an existing pointer slot to a
		// `mut value &T` parameter.
		return true
	}
	if expected is Pointer {
		if unalias_type(actual) is Primitive && tc.type_compatible(actual, expected.base_type) {
			return true
		}
		if unalias_type(actual) is Primitive && expected.base_type is Pointer
			&& tc.type_compatible(actual, expected.base_type.base_type) {
			return true
		}
	}
	return false
}

// mut_pointer_slot_arg_source_type returns the type that `arg` has in the source,
// e.g. `T` for a `mut arg T` parameter of the current function, which is a `&T`
// internally.
fn (tc &TypeChecker) mut_pointer_slot_arg_source_type(arg_id flat.NodeId) Type {
	return tc.implicit_mut_param_base_type(arg_id) or { tc.mut_pointer_slot_arg_type(arg_id) }
}

// implicit_mut_param_base_type returns `T`, when `arg` is a `mut arg T` parameter
// of the current function (not an explicit `mut arg &T` one).
fn (tc &TypeChecker) implicit_mut_param_base_type(arg_id flat.NodeId) ?Type {
	arg := tc.a.node(arg_id)
	if arg.kind != .ident || !tc.mut_param_binding_matches_lvalue(arg.value)
		|| tc.current_fn_param_is_explicit_mut_pointer(arg.value) {
		return none
	}
	return tc.fn_context.mut_param_base_types[arg.value] or { return none }
}

// mut_pointer_slot_arg_type returns the checked type of a `mut arg` argument.
fn (tc &TypeChecker) mut_pointer_slot_arg_type(arg_id flat.NodeId) Type {
	arg := tc.a.node(arg_id)
	if arg.kind == .ident {
		return tc.cur_scope.lookup_id(arg.name_id()) or { tc.resolve_type(arg_id) }
	}
	return tc.resolve_type(arg_id)
}

// mut_pointer_slot_arg_rejected reports whether `mut arg` cannot supply the `&T`
// variable that an explicit `mut param &T` parameter expects.
fn (tc &TypeChecker) mut_pointer_slot_arg_rejected(arg_id flat.NodeId, expected Type) bool {
	if base := tc.implicit_mut_param_base_type(arg_id) {
		// A `mut arg T` parameter is a `&T` internally, but it is not a `&T`
		// variable that the callee could reassign. Its binding has type `T`, so
		// this cannot be left to the type comparison below.
		if expected is Pointer && unalias_type(base) !is Pointer {
			return true
		}
	}
	return !tc.mut_pointer_slot_arg_compatible(tc.mut_pointer_slot_arg_type(arg_id), expected)
}

// mut_pointer_slot_arg_needs_ref reports whether `mut arg` is rejected by an
// explicit `mut param &T` parameter, while `mut p` with `mut p := &arg` is not.
fn (tc &TypeChecker) mut_pointer_slot_arg_needs_ref(arg_id flat.NodeId, expected Type) bool {
	if !tc.mut_pointer_slot_arg_rejected(arg_id, expected) {
		return false
	}
	source := tc.mut_pointer_slot_arg_source_type(arg_id)
	ref := Type(Pointer{
		base_type: &source
	})
	return tc.mut_pointer_slot_arg_compatible(ref, expected)
}

// mut_pointer_slot_arg_error_msg returns the error for an argument that the explicit
// `mut param &T` parameter rejects. When `&arg` would fit, it explains which call
// or declaration compiles, instead of showing the internal `&&T` slot type.
fn (tc &TypeChecker) mut_pointer_slot_arg_error_msg(call_kind string, target string, param_name string, argument_number int, expected Type, arg_id flat.NodeId) string {
	ref_type := call_argument_type_name(expected)
	if !tc.mut_pointer_slot_arg_needs_ref(arg_id, expected) {
		actual := tc.mut_pointer_slot_arg_source_type(arg_id)
		return 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual)}` as `${ref_type}` in argument ${argument_number} to `${target}`'
	}
	value_type := if expected is Pointer {
		call_argument_type_name(expected.base_type)
	} else {
		ref_type
	}
	has_name := param_name.len > 0 && param_name != '_'
	param_label := if has_name { '`${param_name}`' } else { '${argument_number}' }
	param_decl := if has_name { 'mut ${param_name}' } else { 'mut' }
	arg_text := tc.source_text_for_node(arg_id)
	// `&arr[i]` and `&m[key]` need `unsafe`, and `&arg` of an immutable `arg`
	// is not mutable, so the example only fits mutable variables and fields.
	example := if tc.a.node(arg_id).kind in [.ident, .selector]
		&& tc.expr_root_is_mutable_lvalue(arg_id) {
		ref_name := if arg_text == 'p' { 'ref' } else { 'p' }
		' (e.g. `mut ${ref_name} := &${arg_text}`, then `mut ${ref_name}`)'
	} else {
		''
	}
	return '${call_kind} `${target.all_after_last('.')}` parameter ${param_label} is `${param_decl} ${ref_type}`, a mutable reference to a `${ref_type}`: pass `mut` of a `${ref_type}` variable${example}, or declare it `${param_decl} ${value_type}`'
}

// record_mut_pointer_slot_arg_error reports an argument that cannot be passed to
// the explicit `mut param &T` parameter at `param_idx`.
fn (mut tc TypeChecker) record_mut_pointer_slot_arg_error(node flat.Node, info CallInfo, param_idx int, arg_id flat.NodeId, expected Type) {
	callee := tc.a.child_node(&node, 0)
	mut call_kind := if info.has_receiver || callee.kind == .selector {
		'method'
	} else {
		'function'
	}
	if !info.has_receiver && callee.kind == .selector && callee.children_count > 0 {
		base := tc.a.child_node(callee, 0)
		// `mod.fn(...)` is a selector too, but it does not call a method.
		if base.kind == .ident && !tc.ident_resolves_to_value(base.value)
			&& tc.resolve_import_alias(base.value) != none {
			call_kind = 'function'
		}
	}
	param_name := tc.source_call_param_name(info.name, param_idx) or { '' }
	argument_number := param_idx + 1 - (if info.has_receiver { 1 } else { 0 })
	msg := tc.mut_pointer_slot_arg_error_msg(call_kind, tc.call_argument_target_name(node, info),
		param_name, argument_number, expected, arg_id)
	tc.record_error_at(.call_arg_mismatch, msg, arg_id, tc.call_argument_diagnostic_pos(arg_id))
}

fn (tc &TypeChecker) visible_mutation_struct_field_is_public(receiver_type_id u32, field_name string, decl_mod string) ?bool {
	type_name_id := visible_mutation_receiver_type_name(receiver_type_id)
	short_id := flat.source_type_syntax(type_name_id).unqualified()
	// Every struct declaration whose name (or qualified name) can match is
	// indexed under its short name, in top-level order; the old full scan over
	// every top-level declaration ran once per checked struct-init field.
	for i in tc.type_declaration_ids[short_id] or { []int{} } {
		node := tc.a.nodes[i]
		if node.kind != .struct_decl {
			continue
		}
		file := tc.a.source_files[node.pos.id] or { continue }
		cur_mod := tc.file_modules[file.name] or { '' }
		if decl_mod != '' && cur_mod != decl_mod {
			continue
		}
		qname_id := if cur_mod in ['', 'main', 'builtin'] {
			node.source_value_id()
		} else {
			flat.source_type_composition_two(.qualified, flat.source_type_id(cur_mod), node.source_value_id())
		}
		if node.source_value_id() != short_id && qname_id != type_name_id {
			continue
		}
		for j in 0 .. node.children_count {
			field := tc.a.child_node(&node, j)
			if field.kind != .field_decl || field.value != field_name {
				continue
			}
			if source_field_decl_is_embed(field, field.typ) {
				return true
			}
			meta := field.generic_params()
			return meta.len > 0 && meta[0].contains('p')
		}
		return none
	}
	return none
}

// anonymous_struct_field_is_public reports whether field `field_name` of the anonymous
// struct `struct_name`, declared in module `decl_mod`, may be used from another module.
// Fields of anonymous structs nested in C structs are always accessible, like the fields
// of the C structs themselves, and so are those of a type inferred from a `struct { ... }`
// literal, which has no `pub` section that could make them public.
fn (tc &TypeChecker) anonymous_struct_field_is_public(struct_name_id u32, field_name string, decl_mod string) bool {
	short_name_id := flat.source_type_syntax(struct_name_id).unqualified()
	if tc.a.contextual_anon_struct_types[short_name_id] {
		return true
	}
	if decl := tc.source_struct_decl_for_name(short_name_id) {
		if comma_attr_text_has(decl.typ_text(), 'c_anon') {
			return true
		}
	}
	if is_public := tc.visible_mutation_struct_field_is_public(struct_name_id, field_name, decl_mod) {
		return is_public
	}
	// A field promoted from an embedded struct keeps the visibility it has in the
	// struct that declares it.
	for owner_source_id_2 in tc.embedded_field_candidates(struct_name_id, field_name) {
		owner := flat.source_type_name(owner_source_id_2)

		owner_mod := if visibility := tc.declaration_visibility[owner] {
			visibility.module_name
		} else {
			flat.source_type_name(flat.source_type_syntax(owner_source_id_2).qualifier())
		}
		if owner_mod == tc.cur_module || (owner_mod in ['', 'main'] && tc.cur_module in ['', 'main']) {
			continue
		}
		if !(tc.visible_mutation_struct_field_is_public(owner_source_id_2, field_name, owner_mod) or { true }) {
			return false
		}
	}
	return true
}

// struct_field_is_private_outside_module reports whether field `field_name` of the named
// struct `struct_name` is used outside the module that declares the struct, although the
// field is not in a `pub:`, `pub mut:` or `__global:` section. Like V1, the module of the
// struct used as the receiver decides: a field promoted from an embedded struct of another
// module stays accessible through a struct of the current module. C and JS structs, and
// the anonymous structs checked by `anonymous_struct_field_is_public`, are skipped.
fn (tc &TypeChecker) struct_field_is_private_outside_module(struct_name_id u32, field_name string) bool {
	// Most selectors use a struct of their own module; settle those before scanning any declaration.
	decl_mod := tc.struct_module_for_type(struct_name_id)
	if decl_mod == '' || decl_mod == tc.cur_module
		|| (decl_mod == 'main' && tc.cur_module in ['', 'main']) {
		return false
	}
	query := flat.source_type_query(struct_name_id)
	if query.has(.c_prefix) || query.has(.js_prefix)
		|| tc.is_synthesized_anon_struct(struct_name_id) {
		return false
	}
	if is_public := tc.visible_mutation_struct_field_is_public(struct_name_id, field_name, decl_mod) {
		return !is_public
	}
	for owner_source_id_3 in tc.embedded_field_candidates(struct_name_id, field_name) {
		owner_mod := tc.struct_module_for_type(owner_source_id_3)
		if !(tc.visible_mutation_struct_field_is_public(owner_source_id_3, field_name, owner_mod) or { true }) {
			return true
		}
	}
	return false
}

// alias_struct_field_is_private_outside_module is `struct_field_is_private_outside_module`
// for a field used through `alias` of a struct. Like V1, the module of the alias decides
// where the field is used from: an alias declared in the current module does not report it.
fn (tc &TypeChecker) alias_struct_field_is_private_outside_module(alias Alias, field_name string) bool {
	alias_mod := tc.type_alias_modules[alias.source_type_id()] or { return false }
	if alias_mod == tc.cur_module || (alias_mod in ['', 'main'] && tc.cur_module in ['', 'main']) {
		return false
	}
	// Selectors see through pointer aliases too (`pub type BoxRef = &Box`).
	target := unalias_and_unwrap_pointer_type(alias.base_type)
	if target is SumType {
		// An alias of a sum type (`pub type ShapeAlias = Shape`) selects the fields its variants share.
		return tc.sum_shared_field_type(target, field_name) != none
			&& tc.sum_variant_with_private_field(target.source_type_id(), field_name) != none
	}
	if target !is Struct {
		return false
	}
	if tc.is_synthesized_anon_struct(target.source_type_id()) {
		// An alias of an anonymous struct (`pub type Config = struct { ... }`) keeps the
		// `pub` sections of the fields, which `struct_field_is_private_outside_module` skips.
		anon_mod := tc.struct_module_for_type(target.source_type_id())
		return anon_mod != tc.cur_module
			&& !tc.anonymous_struct_field_is_public(target.source_type_id(), field_name, anon_mod)
	}
	return tc.struct_field_is_private_outside_module(target.source_type_id(), field_name)
}

// sum_type_private_field_owner returns the type to name in the error when field `field_name`,
// selected through sum type `sum`, is private outside its module. Like V1, a field that the
// variants share is used outside only when the sum type is declared in another module; it
// is private when it is private in any struct variant declared in another module, and the
// error names the sum type. A field of a single variant (`shapes[0].radius`, `is_indexed`)
// is checked like a field of that variant, which the error names.
fn (tc &TypeChecker) sum_type_private_field_owner(sum SumType, field_name string, is_indexed bool) ?Type {
	if _ := tc.sum_shared_field_type(sum, field_name) {
		visibility := tc.declaration_visibility[flat.source_type_name(tc.sum_base_name(sum.source_type_id()))] or { return none }
		sum_mod := visibility.module_name
		if sum_mod == tc.cur_module || (sum_mod in ['', 'main'] && tc.cur_module in ['', 'main']) {
			return none
		}
		if _ := tc.sum_variant_with_private_field(sum.source_type_id(), field_name) {
			return Type(sum)
		}
		return none
	}
	if is_indexed {
		return tc.sum_unique_field_private_variant(sum, field_name)
	}
	return none
}

// sum_unique_field_private_variant returns the variant to name in the error when field
// `field_name`, which only one variant of sum type `sum` has, is private outside the module
// that declares the variant. Like V1, that variant decides also when the field is selected
// through an alias of `sum`, wherever the alias is declared.
fn (tc &TypeChecker) sum_unique_field_private_variant(sum SumType, field_name string) ?Type {
	if tc.sum_unique_variant_field_type(sum, field_name) == none {
		return none
	}
	return tc.sum_variant_with_private_field(sum.source_type_id(), field_name)
}

// sum_variant_with_private_field returns the struct variant (or alias of one) of sum type
// `sum_name`, or of a sum type nested in it, whose field `field_name` is private outside the
// module that declares the variant (see `struct_field_is_private_outside_module`). A variant that is an alias is
// checked through it, like a direct alias receiver, so an alias of an anonymous struct
// (`pub type A = struct { ... }`) keeps the `pub` sections of its fields.
fn (tc &TypeChecker) sum_variant_with_private_field(sum_name_id u32, field_name string) ?Type {
	mut visited := map[u32]bool{}
	return tc.sum_variant_with_private_field_inner(sum_name_id, field_name, mut visited)
}

fn (tc &TypeChecker) sum_variant_with_private_field_inner(sum_name_id u32, field_name string, mut visited map[u32]bool) ?Type {
	base_id := tc.sum_base_name(sum_name_id)
	if visited[base_id] {
		return none
	}
	visited[base_id] = true
	for variant_source_id_4 in tc.sum_types.type_ids(base_id) or { []u32{} } {
		variant_source_id_8 := variant_source_id_4

		variant_type := tc.parse_type(tc.concrete_sum_variant_name(sum_name_id, variant_source_id_8))
		target := unalias_type(variant_type)
		if target is SumType {
			if owner := tc.sum_variant_with_private_field_inner(target.source_type_id(), field_name, mut
				visited)
			{
				return owner
			}
		} else if variant_type is Alias {
			if tc.alias_struct_field_is_private_outside_module(variant_type, field_name) {
				return variant_type
			}
		} else if variant_type is Struct
			&& tc.struct_field_is_private_outside_module(variant_type.source_type_id(), field_name) {
			return variant_type
		}
	}
	return none
}

fn (tc &TypeChecker) receiver_expr_mutation_visibility(expr_id flat.NodeId, root_name string, receiver_type_id u32, decl_mod string) ReceiverMutationVisibility {
	if int(expr_id) < 0 || int(expr_id) >= tc.a.nodes.len {
		return .none
	}
	node := tc.a.nodes[int(expr_id)]
	match node.kind {
		.ident {
			return if node.value == root_name { .direct } else { .none }
		}
		.paren, .prefix, .postfix, .cast_expr, .as_expr, .expr_stmt {
			if node.children_count > 0 {
				return tc.receiver_expr_mutation_visibility(tc.a.child(&node, 0), root_name, receiver_type_id, decl_mod)
			}
		}
		.selector {
			if node.children_count == 0 {
				return .none
			}
			mut parent_id := tc.a.child(&node, 0)
			for int(parent_id) >= 0 && int(parent_id) < tc.a.nodes.len {
				parent := tc.a.nodes[int(parent_id)]
				if parent.kind != .paren || parent.children_count == 0 {
					break
				}
				parent_id = tc.a.child(&parent, 0)
			}
			if int(parent_id) >= 0 && int(parent_id) < tc.a.nodes.len {
				parent := tc.a.nodes[int(parent_id)]
				if parent.kind == .ident && parent.value == root_name {
					is_pub := tc.visible_mutation_struct_field_is_public(receiver_type_id, node.value, decl_mod) or { true }
					return if is_pub { .public_path } else { .private_path }
				}
			}
			return tc.receiver_expr_mutation_visibility(parent_id, root_name, receiver_type_id, decl_mod)
		}
		.index {
			if node.children_count > 0 {
				return tc.receiver_expr_mutation_visibility(tc.a.child(&node, 0), root_name, receiver_type_id, decl_mod)
			}
		}
		.call {
			if node.children_count > 0 {
				mut fn_node := tc.a.child_node(&node, 0)
				if fn_node.kind == .index && fn_node.children_count > 0 {
					fn_node = tc.a.child_node(fn_node, 0)
				}
				if fn_node.kind == .selector && fn_node.children_count > 0 {
					return tc.receiver_expr_mutation_visibility(tc.a.child(fn_node, 0), root_name, receiver_type_id, decl_mod)
				}
			}
		}
		else {}
	}
	return .none
}

fn (tc &TypeChecker) visible_mutation_call_name(call_id flat.NodeId, call flat.Node, root_type_id u32, decl_mod string) string {
	if name := tc.resolved_call_name(call_id) {
		return name
	}
	if call.children_count == 0 {
		return ''
	}
	mut fn_node := tc.a.node(tc.a.child(&call, 0))
	if fn_node.kind == .index && fn_node.children_count > 0 {
		fn_node = tc.a.child_node(fn_node, 0)
	}
	if fn_node.kind == .ident {
		return checker_qualified_fn_name(decl_mod, fn_node.value)
	}
	if fn_node.kind == .selector && fn_node.children_count > 0 {
		base := tc.a.child_node(fn_node, 0)
		if base.kind == .ident && base.value.len > 0 && base.value[0] >= `A` && base.value[0] <= `Z` {
			return checker_qualified_fn_name(decl_mod, '${base.value}.${fn_node.value}')
		}
		receiver_name := flat.source_type_name(visible_mutation_receiver_type_name(root_type_id))
		return checker_qualified_fn_name(decl_mod, '${receiver_name}.${fn_node.value}')
	}
	return ''
}

fn (tc &TypeChecker) call_has_visible_receiver_mutation(call_id flat.NodeId, call flat.Node, root_name string, root_type_id u32, decl_mod string, mut visiting map[u64]bool) bool {
	if call.children_count == 0 {
		return false
	}
	mut fn_node := tc.a.child_node(&call, 0)
	if fn_node.kind == .index && fn_node.children_count > 0 {
		fn_node = tc.a.child_node(fn_node, 0)
	}
	called_name := tc.visible_mutation_call_name(call_id, call, root_type_id, decl_mod)
	called_mod := tc.fn_type_modules[called_name] or { decl_mod }
	decl := tc.visible_mutation_fn_decl(called_name, called_mod) or {
		if fn_node.kind == .selector && fn_node.children_count > 0 {
			recv_vis := tc.receiver_expr_mutation_visibility(tc.a.child(fn_node, 0), root_name, root_type_id, decl_mod)
			if receiver_mutation_is_visible(recv_vis) && (tc.mut_receiver_methods[called_name]
				|| checker_builtin_array_method_mutates(fn_node.value)) {
				return true
			}
		}
		for i in 1 .. call.children_count {
			arg_id := tc.a.child(&call, i)
			arg := tc.a.nodes[int(arg_id)]
			if arg.is_mut
				&& receiver_mutation_is_visible(tc.receiver_expr_mutation_visibility(arg_id, root_name, root_type_id, decl_mod)) {
				return true
			}
		}
		return false
	}
	mut is_method := false
	mut receiver_param_is_mut := false
	if first_param := tc.visible_mutation_fn_param(decl, 0) {
		is_method = first_param.op == .dot
		receiver_param_is_mut = first_param.is_mut
	}
	mut param_offset := 0
	if is_method {
		param_offset = 1
		if fn_node.kind == .selector && fn_node.children_count > 0 && receiver_param_is_mut {
			recv_vis := tc.receiver_expr_mutation_visibility(tc.a.child(fn_node, 0), root_name, root_type_id, decl_mod)
			match recv_vis {
				.direct {
					if tc.visible_mutation_fn_param_has_visible_mutation(decl, 0, mut visiting) {
						return true
					}
				}
				.public_path {
					return true
				}
				else {}
			}
		}
	}
	for i in 1 .. call.children_count {
		arg_id := tc.a.child(&call, i)
		arg := tc.a.nodes[int(arg_id)]
		if !arg.is_mut {
			continue
		}
		param_idx := i - 1 + param_offset
		param := tc.visible_mutation_fn_param(decl, param_idx) or { continue }
		if !param.is_mut {
			continue
		}
		arg_vis := tc.receiver_expr_mutation_visibility(arg_id, root_name, root_type_id, decl_mod)
		match arg_vis {
			.direct {
				if tc.visible_mutation_fn_param_has_visible_mutation(decl, param_idx, mut visiting) {
					return true
				}
			}
			.public_path {
				return true
			}
			else {}
		}
	}
	return false
}

fn (tc &TypeChecker) node_has_visible_receiver_mutation(id flat.NodeId, root_name string, root_type_id u32, decl_mod string, mut visiting map[u64]bool) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.fn_decl, .fn_literal {
			return false
		}
		.assign {
			lhs_count_value := node.value.int()
			lhs_count := if lhs_count_value > 0 { lhs_count_value } else { 1 }
			rhs_count := int(node.children_count) - lhs_count
			mut child_offset := 0
			for i in 0 .. lhs_count {
				if child_offset >= int(node.children_count) {
					break
				}
				lhs_id := tc.a.child(&node, child_offset)
				if receiver_mutation_is_visible(tc.receiver_expr_mutation_visibility(lhs_id, root_name, root_type_id, decl_mod)) {
					return true
				}
				child_offset++
				if i < rhs_count {
					child_offset++
				}
			}
		}
		.selector_assign, .index_assign {
			if node.children_count > 0
				&& receiver_mutation_is_visible(tc.receiver_expr_mutation_visibility(tc.a.child(&node, 0), root_name, root_type_id, decl_mod)) {
				return true
			}
		}
		.postfix {
			if node.op in [.inc, .dec] && node.children_count > 0
				&& receiver_mutation_is_visible(tc.receiver_expr_mutation_visibility(tc.a.child(&node, 0), root_name, root_type_id, decl_mod)) {
				return true
			}
		}
		.call {
			if tc.call_has_visible_receiver_mutation(id, node, root_name, root_type_id, decl_mod, mut visiting) {
				return true
			}
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if tc.node_has_visible_receiver_mutation(tc.a.child(&node, i), root_name, root_type_id, decl_mod, mut visiting) {
			return true
		}
	}
	return false
}

fn visible_mutation_cache_id(decl VisibleMutationFnDecl, param_idx int) u64 {
	return u64(u32(decl.idx)) << 32 | u64(u32(param_idx))
}

fn (tc &TypeChecker) cached_visible_mutation_result(key u64) ?bool {
	if !isnil(tc.visible_mutation_cache) {
		cache := tc.visible_mutation_cache
		if key in cache.results {
			return cache.results[key]
		}
	}
	return none
}

fn (tc &TypeChecker) visible_mutation_fn_param_has_visible_mutation(decl VisibleMutationFnDecl, param_idx int, mut visiting map[u64]bool) bool {
	cache_id := visible_mutation_cache_id(decl, param_idx)
	if cached := tc.cached_visible_mutation_result(cache_id) {
		return cached
	}
	if cache_id in visiting {
		return true
	}
	param := tc.visible_mutation_fn_param(decl, param_idx) or {
		tc.cache_visible_mutation_result(cache_id, true)
		return true
	}
	if !param.is_mut {
		tc.cache_visible_mutation_result(cache_id, false)
		return false
	}
	fn_node := tc.a.nodes[decl.idx]
	mut param_count := 0
	for i in 0 .. fn_node.children_count {
		if tc.a.child_node(&fn_node, i).kind != .param {
			break
		}
		param_count++
	}
	if param_count == int(fn_node.children_count) {
		// A source method with `{}` has no visible mutation. Header declarations use
		// `is_mut` as the parser's cached-body marker and remain conservative.
		tc.cache_visible_mutation_result(cache_id, fn_node.is_mut)
		return fn_node.is_mut
	}
	visiting[cache_id] = true
	mut result := false
	for i in param_count .. fn_node.children_count {
		if tc.node_has_visible_receiver_mutation(tc.a.child(&fn_node, i), param.value, param.typ, decl.mod, mut visiting) {
			result = true
			break
		}
	}
	visiting.delete(cache_id)
	tc.cache_visible_mutation_result(cache_id, result)
	return result
}

fn (tc &TypeChecker) cache_visible_mutation_result(key u64, result bool) {
	if !isnil(tc.visible_mutation_cache) {
		mut cache := tc.visible_mutation_cache
		cache.results[key] = result
	}
}

fn (tc &TypeChecker) mut_receiver_call_requires_mutable_lvalue(recv_id flat.NodeId) bool {
	if tc.expr_is_shared_arg(recv_id) {
		return false
	}
	if tc.expr_root_is_global_binding(recv_id) {
		return false
	}
	// Private fields carry state too, and mutating a value parameter's copy can
	// lose that state. The receiver's mutability does not depend on visibility.
	return true
}

fn (tc &TypeChecker) map_builtin_call_info(base_type Type, m Map, method string, mname string) ?CallInfo {
	if !checker_is_raw_collection_method_name(mname, 'map.') {
		return none
	}
	params := match method {
		'delete' {
			tarr2(base_type, m.key_type)
		}
		'clear', 'free', 'keys', 'values' {
			tarr1(base_type)
		}
		'move' {
			tarr1(base_type)
		}
		'reserve' {
			tarr2(base_type, builtin_u32_type)
		}
		else {
			return none
		}
	}

	return_type := match method {
		'keys' {
			Type(Array{
				elem_type: m.key_type
			})
		}
		'values' {
			Type(Array{
				elem_type: m.value_type
			})
		}
		'move' {
			Type(m)
		}
		else {
			builtin_void_type
		}
	}

	return CallInfo{
		name:         mname
		params:       params
		return_type:  return_type
		has_receiver: true
		params_known: true
	}
}

fn checker_is_raw_collection_method_name(name string, prefix string) bool {
	if !name.starts_with(prefix) {
		return false
	}
	rest := name[prefix.len..]
	return rest.len > 0 && !rest.contains('.')
}

fn checker_builtin_array_method_mutates(method string) bool {
	return method in ['clear', 'delete', 'delete_last', 'insert', 'move', 'pop', 'pop_left', 'prepend',
		'reverse_in_place', 'sort', 'sort_with_compare']
}

// is_print_style_fn_name reports whether is print style fn name applies in types.
fn is_print_style_fn_name(name string) bool {
	mut start := 0
	mut len := name.len
	if len > 8 {
		if len < 13 || len > 16 || !has_builtin_dot_prefix(name) {
			return false
		}
		start = 'builtin.'.len
		len -= start
	}
	return is_short_print_style_fn_name(name, start, len)
}

fn is_builtin_panic_fn_name(name string) bool {
	return name in ['panic', 'builtin.panic', 'builtin__panic']
}

fn has_builtin_dot_prefix(name string) bool {
	return name[0] == `b` && name[1] == `u` && name[2] == `i` && name[3] == `l` && name[4] == `t`
		&& name[5] == `i` && name[6] == `n` && name[7] == `.`
}

fn is_short_print_style_fn_name(name string, start int, len int) bool {
	return match len {
		5 {
			name[start] == `p` && name[start + 1] == `r` && name[start + 2] == `i`
				&& name[start + 3] == `n` && name[start + 4] == `t`
		}
		6 {
			name[start] == `e` && name[start + 1] == `p` && name[start + 2] == `r`
				&& name[start + 3] == `i` && name[start + 4] == `n` && name[start + 5] == `t`
		}
		7 {
			name[start] == `p` && name[start + 1] == `r` && name[start + 2] == `i`
				&& name[start + 3] == `n` && name[start + 4] == `t` && name[start + 5] == `l`
				&& name[start + 6] == `n`
		}
		8 {
			name[start] == `e` && name[start + 1] == `p` && name[start + 2] == `r`
				&& name[start + 3] == `i` && name[start + 4] == `n` && name[start + 5] == `t`
				&& name[start + 6] == `l` && name[start + 7] == `n`
		}
		else {
			false
		}
	}
}

fn is_builtin_void_call_name(name string) bool {
	if is_short_print_style_fn_name(name, 0, name.len) {
		return true
	}
	return name.len == 5 && name[0] == `p` && name[1] == `a` && name[2] == `n` && name[3] == `i`
		&& name[4] == `c`
}

// print_style_param_accepts_string updates print style param accepts string state for types.
fn print_style_param_accepts_string(typ &Type) bool {
	return unalias_type(typ) is String
}

// array_insert_prepend_many_arg_compatible reports whether an insert/prepend
// value argument is a many-element operand for the receiver array.
fn (tc &TypeChecker) array_insert_prepend_many_arg_compatible(node flat.Node, info CallInfo, param_idx int, actual &Type) bool {
	many_param_idx := array_insert_prepend_many_param_idx(info.name)
	if many_param_idx < 0 || param_idx != many_param_idx {
		return false
	}
	if info.params.len == 0 {
		return false
	}
	mut receiver_type := info.params[0]
	if node.children_count > 0 {
		fn_node := tc.a.child_node(&node, 0)
		if fn_node.kind == .selector && fn_node.children_count > 0 {
			receiver_id := tc.a.child(fn_node, 0)
			receiver_type = tc.cached_expr_type(receiver_id) or { tc.resolve_type(receiver_id) }
		}
	}
	elem_type := array_like_elem_type(unwrap_pointer(receiver_type)) or {
		array_like_elem_type(unwrap_pointer(info.params[0])) or { return false }
	}
	clean := unalias_type(actual)
	if clean is Array {
		return tc.receiver_compatible(clean.elem_type, elem_type)
	}
	if clean is ArrayFixed {
		return tc.receiver_compatible(clean.elem_type, elem_type)
	}
	return false
}

fn call_param_is_shared(info CallInfo, param_idx int) bool {
	return param_idx >= 0 && param_idx < info.shared_params.len && info.shared_params[param_idx]
}

fn checker_ownership_drop_intrinsic_name(name string) bool {
	return name in ['drop_owned', 'builtin.drop_owned', 'builtin__drop_owned']
		|| name.starts_with('drop_owned_T_') || name.starts_with('builtin.drop_owned_T_')
		|| name.starts_with('builtin__drop_owned_T_')
}

fn (tc &TypeChecker) expr_is_shared_arg(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		return tc.expr_is_shared_arg(tc.a.child(&node, 0))
	}
	if node.kind == .prefix && node.value == 'shared' && node.children_count > 0 {
		return tc.expr_is_shared_arg(tc.a.child(&node, 0))
	}
	if node.kind == .selector && node.children_count > 0 {
		return tc.selector_is_shared_arg(node)
	}
	if node.kind == .index && node.children_count > 0 {
		mut base := tc.a.child_node(&node, 0)
		for base.kind == .paren && base.children_count > 0 {
			base = tc.a.child_node(base, 0)
		}
		if flat.source_type_query(trimmed_source_type_id(base.typ)).has(.shared_array) {
			return true
		}
		// Idents carry their canonical type, which has no `shared` element marker. A
		// `[]shared T` local or parameter is tracked per binding instead.
		if base.kind == .ident && tc.current_binding_has_shared_elements(base.value) {
			return true
		}
		if base.kind == .selector && tc.selector_has_shared_elements(base) {
			return true
		}
	}
	if node.kind != .ident || node.value.len == 0 {
		return false
	}
	return tc.current_binding_is_shared(node.value)
}

// check_shared_array_element_receiver requires the lock that V1 requires for a method call
// on an element of a `[]shared T` array (or on a field of one): `rlock` or `lock` for a
// value receiver, `lock` for a `mut` receiver.
fn (mut tc TypeChecker) check_shared_array_element_receiver(recv_id flat.NodeId, mutating_receiver bool) {
	element_id := tc.shared_array_element_index(recv_id) or { return }
	key := tc.shared_lock_key(element_id)
	mode := tc.current_shared_lock_mode(key)
	pos := tc.a.node(element_id).pos
	if mutating_receiver {
		if mode == `r` {
			tc.record_error_at(.call_arg_mismatch, '${key} has an `rlock` but needs a `lock`',
				element_id, pos)
		} else if mode == 0 {
			tc.record_error_at(.call_arg_mismatch, 'you have to create a handle and `lock` it to modify `shared` array element',
				element_id, pos)
		}
		return
	}
	if mode != 0 {
		return
	}
	message := if tc.lock_depth > 0 {
		'`${key}` is `shared` and must be `rlock`ed or `lock`ed to be used as non-mut receiver'
	} else {
		'you have to create a handle and `rlock` it to use a `shared` element as non-mut receiver'
	}
	tc.record_error_at(.call_arg_mismatch, message, element_id, pos)
}

fn (tc &TypeChecker) unlocked_shared_access(id flat.NodeId) ?SharedAccessDiagnostic {
	return tc.unlocked_shared_access_impl(id, false)
}

fn (tc &TypeChecker) unlocked_shared_access_impl(id flat.NodeId, allow_map_autolock bool) ?SharedAccessDiagnostic {
	if !tc.valid_node_id(id) {
		return none
	}
	if allow_map_autolock && tc.shared_map_read_autolocks(id) {
		return none
	}
	node := tc.a.node(id)
	match node.kind {
		.ident {
			if tc.current_binding_is_shared(node.value)
				&& tc.current_shared_lock_mode(node.value) == 0 {
				return SharedAccessDiagnostic{
					name: node.value
					pos:  tc.node_value_diagnostic_pos(id)
				}
			}
		}
		.paren, .index {
			if node.children_count > 0 {
				return tc.unlocked_shared_access_impl(tc.a.child(node, 0), allow_map_autolock)
			}
		}
		.selector {
			if node.children_count == 0 {
				return none
			}
			if tc.selector_is_shared_arg(node) && tc.current_shared_expr_lock_mode(id) != 0 {
				return none
			}
			if access := tc.unlocked_shared_access_impl(tc.a.child(node, 0), allow_map_autolock) {
				return access
			}
			if tc.selector_is_shared_arg(node)
				&& tc.current_shared_lock_mode(tc.shared_lock_key(id)) == 0 {
				return SharedAccessDiagnostic{
					name: tc.source_text_for_node(id)
					pos:  tc.selector_field_diagnostic_pos(id, node.value)
				}
			}
		}
		else {}
	}
	return none
}

fn (tc &TypeChecker) expr_is_explicit_shared_arg(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		return tc.expr_is_explicit_shared_arg(tc.a.child(&node, 0))
	}
	return node.kind == .prefix && node.value == 'shared' && node.children_count > 0
}

fn (tc &TypeChecker) selector_is_shared_arg(node flat.Node) bool {
	if node.children_count == 0 || node.value.len == 0 {
		return false
	}
	base_id := tc.a.child(&node, 0)
	base_type := tc.smartcast_type(base_id) or {
		tc.cached_expr_type(base_id) or { tc.resolve_type(base_id) }
	}
	clean := unalias_and_unwrap_pointer_type(base_type)
	if clean is Struct {
		return tc.struct_field_is_shared(clean.source_type_id(), node.value)
	}
	return false
}

fn (tc &TypeChecker) selector_has_shared_elements(node flat.Node) bool {
	if node.children_count == 0 || node.value.len == 0 {
		return false
	}
	base_id := tc.a.child(&node, 0)
	base_type := tc.smartcast_type(base_id) or {
		tc.cached_expr_type(base_id) or { tc.resolve_type(base_id) }
	}
	clean := unalias_and_unwrap_pointer_type(base_type)
	if clean is Struct {
		return tc.struct_field_has_shared_elements(clean.source_type_id(), node.value)
	}
	return false
}

// struct_field_is_shared checks shared storage using the field owner spelling ID.
pub fn (tc &TypeChecker) struct_field_is_shared(struct_name_id u32, field_name string) bool {
	if struct_name_id == 0 || field_name == '' || tc.struct_shared_fields.len == 0 {
		return false
	}
	if tc.struct_shared_fields[struct_name_id][field_name] {
		return true
	}
	syntax := flat.source_type_syntax(struct_name_id)
	mut candidates := []u32{cap: 4}
	if syntax.application_valid() {
		candidates << syntax.application_base()
	}
	if flat.source_type_shape(struct_name_id).has(.dotted) {
		candidates << syntax.unqualified()
	} else {
		qname_id := tc.qualify_type_name(struct_name_id)
		if qname_id != struct_name_id {
			candidates << qname_id
		}
	}
	for candidate_id in candidates {
		if tc.struct_shared_fields[candidate_id][field_name] {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) struct_field_has_shared_elements(struct_name_id u32, field_name string) bool {
	if struct_name_id == 0 || field_name == '' {
		return false
	}
	if tc.struct_shared_element_fields[struct_name_id][field_name] {
		return true
	}
	syntax := flat.source_type_syntax(struct_name_id)
	mut candidates := []u32{cap: 4}
	if syntax.application_valid() {
		candidates << syntax.application_base()
	}
	if flat.source_type_shape(struct_name_id).has(.dotted) {
		candidates << syntax.unqualified()
	} else {
		qname_id := tc.qualify_type_name(struct_name_id)
		if qname_id != struct_name_id {
			candidates << qname_id
		}
	}
	for candidate_id in candidates {
		if tc.struct_shared_element_fields[candidate_id][field_name] {
			return true
		}
	}
	return false
}

// check_call_arg_types validates check call arg types state for types.
@[direct_array_access]
fn (mut tc TypeChecker) check_valid_call_arg_types(id flat.NodeId, node flat.Node, info0 CallInfo) {
	if node.children_count == 0 {
		return
	}
	info := tc.call_info_with_inferred_receiver(node, info0)
	if tc.check_builtin_map_call_args(id, node, info)
		|| tc.check_builtin_array_call_args(id, node, info) {
		return
	}
	if info.has_receiver && info.params.len > 0 {
		mut callee := tc.a.child_node(&node, 0)
		if callee.kind == .index && callee.children_count > 0 {
			callee = tc.a.child_node(callee, 0)
		}
		if callee.kind == .selector && callee.children_count > 0 {
			tc.check_node(tc.a.child(callee, 0))
		}
	}
	if !info.params_known {
		dsl_name := tc.unresolved_array_dsl_call_name(node)
		if dsl_name.len > 0 {
			tc.push_array_dsl_scope(node, dsl_name)
		}
		for i in 1 .. node.children_count {
			tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
		}
		if dsl_name.len > 0 {
			tc.pop_scope()
		}
		return
	}
	recv_extra := if info.has_receiver { 1 } else { 0 }
	actual_count := node.children_count - 1 - info.arg_offset + recv_extra
	ctx_count := if info.has_implicit_veb_ctx { 1 } else { 0 }
	ctx_omitted := ctx_count > 0 && actual_count < info.params.len
	collapsed_target := tc.collapsed_call_arg_type(node, info) or { builtin_void_type }
	mut expanded_arg_offset := 0
	for i in 1 + info.arg_offset .. node.children_count {
		raw_arg := tc.a.child_node(&node, i)
		arg_id := tc.call_arg_value(tc.a.child(&node, i))
		if raw_arg.kind == .field_init {
			if expected := tc.collapsed_field_expected_type(raw_arg.value, collapsed_target) {
				tc.check_node_with_expected_context(arg_id, expected)
			} else {
				tc.check_node(arg_id)
			}
			continue
		}
		arg_shift := if ctx_omitted { ctx_count } else { 0 }
		param_idx := i - 1 - info.arg_offset + recv_extra + arg_shift + expanded_arg_offset
		check_arg_id := tc.spread_arg_value(arg_id) or { arg_id }
		has_dsl_scope := tc.call_arg_needs_array_dsl_scope(info.name, param_idx)
		if has_dsl_scope {
			tc.push_array_dsl_scope(node, info.name)
		}
		mut has_expected := param_idx >= 0 && param_idx < info.params.len
		mut expected := builtin_void_type
		if has_expected {
			expected = info.params[param_idx]
		} else if info.is_variadic && info.params.len > 0 {
			has_expected = true
			expected = info.params[info.params.len - 1]
		}
		if has_expected {
			if info.is_variadic && expected is Array && tc.spread_arg_value(arg_id) == none {
				expected = expected.elem_type
			}
			check_node := tc.a.node(check_arg_id)
			if check_node.kind == .array_literal && check_node.children_count == 0
				&& check_node.typ == 0 && array_like_elem_type(expected) != none {
				tc.register_synth_type(check_arg_id, expected)
			}
			tc.check_node_with_expected_context(check_arg_id, expected)
		} else {
			tc.check_node(check_arg_id)
		}
		cached_type_ref0 := tc.cached_expr_type_ref(check_arg_id)
		if !isnil(cached_type_ref0) {
			if !info.is_variadic && cached_type_ref0 is MultiReturn {
				expanded_arg_offset += cached_type_ref0.types.len - 1
			}
		}
		if has_dsl_scope {
			tc.pop_scope()
		}
	}
}

// type_has_mut_receiver_method reports whether `method` is declared with a `mut`
// receiver on `recv_type`. Such a call mutates the receiver in place, so it can
// reassign a narrowed field/element within it even though the receiver is the
// call's selector child rather than a `mut` argument.
fn (tc &TypeChecker) type_has_mut_receiver_method(recv_type &Type, method string) bool {
	clean := unwrap_all_pointers(unalias_type(recv_type))
	for mname in receiver_method_name_candidates(clean, method, tc.cur_module) {
		if tc.mut_receiver_methods[mname] {
			return true
		}
	}
	return false
}

// sum_type_has_mut_receiver_method reports whether `method` is a `mut` receiver
// method on the sum `recv_type` — one that can reassign the receiver to a different
// variant, changing its runtime tag.
fn (tc &TypeChecker) sum_type_has_mut_receiver_method(recv_type &Type, method string) bool {
	if unwrap_all_pointers(unalias_type(recv_type)) !is SumType {
		return false
	}
	return tc.type_has_mut_receiver_method(recv_type, method)
}

// invalidate_smartcasts_for_mut_lvalue drops narrowings a mutable access to
// `lvalue_key` can invalidate: any narrowing on a field/element strictly within it
// (the callee can reassign that sub-field through the mutable aggregate), and the
// narrowing on `lvalue_key` itself only when `can_retag` (the parameter/receiver is
// the sum type, so the callee can change its own runtime tag). A `mut Variant`
// binding cannot change its own tag, so `can_retag` is false there.
fn (mut tc TypeChecker) invalidate_smartcasts_for_mut_lvalue(lvalue_key string, can_retag bool) {
	if lvalue_key == '' {
		return
	}
	mut writes := []string{}
	for sc_key in tc.smartcasts.keys() {
		if sc_key == lvalue_key {
			if can_retag {
				writes << sc_key
			}
		} else if write_key_invalidates_key(lvalue_key, sc_key) {
			writes << sc_key
		}
	}
	for k in writes {
		tc.invalidate_smartcasts_for_write_key(k)
	}
}

// invalidate_smartcasts_after_call drops the variant narrowing of any sum value the
// call can rebind: a `mut` argument or mut-receiver whose lvalue is a narrowed sum
// (or an ancestor of one). A `mut Variant` parameter/receiver cannot change its own
// runtime tag, so that exact narrowing is left intact, but it can still reassign a
// narrowed descendant field. This runs after the arguments are checked so that an
// argument that reads the receiver's narrowed field (`x.replace_with(x.foo)`) still
// resolves.
fn (mut tc TypeChecker) invalidate_smartcasts_after_call(node flat.Node, info CallInfo) {
	if tc.smartcasts.len == 0 || !info.params_known || node.children_count == 0 {
		return
	}
	// A mut receiver is written through the selector child rather than an argument.
	if info.has_receiver && info.params.len > 0 {
		callee := tc.a.child_node(&node, 0)
		if callee.kind == .selector && callee.children_count > 0 {
			recv_key := tc.expr_key(tc.a.child(callee, 0))
			if recv_key.len > 0 && tc.type_has_mut_receiver_method(info.params[0], callee.value) {
				can_retag := tc.sum_type_has_mut_receiver_method(info.params[0], callee.value)
				tc.invalidate_smartcasts_for_mut_lvalue(recv_key, can_retag)
			}
		}
	}
	// A `mut` argument lets the callee reassign the passed lvalue (and its fields).
	recv_extra := if info.has_receiver { 1 } else { 0 }
	for i in 1 + info.arg_offset .. node.children_count {
		arg_id := tc.call_arg_value(tc.a.child(&node, i))
		if !tc.a.node(arg_id).is_mut {
			continue
		}
		arg_key := tc.expr_key(arg_id)
		if arg_key.len == 0 {
			continue
		}
		param_idx := i - 1 - info.arg_offset + recv_extra
		if param_idx < 0 || param_idx >= info.params.len {
			continue
		}
		can_retag := tc.call_mut_param_can_retag(info, param_idx)
		tc.invalidate_smartcasts_for_mut_lvalue(arg_key, can_retag)
	}
}

// call_mut_param_can_retag reports whether a mutable sum parameter can replace
// its caller's active variant. A mut parameter is also commonly used only to
// update fields of the already selected variant (notably throughout the V1 AST
// checker); those calls do not invalidate the branch smartcast.
fn (tc &TypeChecker) call_mut_param_can_retag(info CallInfo, param_idx int) bool {
	if param_idx < 0 || param_idx >= info.params.len
		|| unwrap_all_pointers(unalias_type(info.params[param_idx])) !is SumType {
		return false
	}
	decl_module := if info.name.starts_with('C.') {
		tc.cur_module
	} else {
		tc.fn_type_modules[info.name] or { '' }
	}
	decl := tc.visible_mutation_fn_decl(info.name, decl_module) or { return true }
	mut source_param_idx := param_idx
	fn_node := tc.a.nodes[decl.idx]
	if info.has_implicit_veb_ctx {
		ctx_idx := tc.fn_implicit_veb_ctx_insert_index(fn_node)
		if source_param_idx == ctx_idx {
			return true
		}
		if source_param_idx > ctx_idx {
			source_param_idx--
		}
	}
	cache_id := visible_mutation_cache_id(decl, source_param_idx)
	if !isnil(tc.visible_mutation_cache) {
		cache := tc.visible_mutation_cache
		if cache_id in cache.rebind_results {
			return cache.rebind_results[cache_id]
		}
	}
	param := tc.visible_mutation_fn_param(decl, source_param_idx) or {
		tc.cache_mut_param_rebind_result(cache_id, true)
		return true
	}
	mut param_count := 0
	for i in 0 .. fn_node.children_count {
		if tc.a.child_node(&fn_node, i).kind != .param {
			break
		}
		param_count++
	}
	if param_count == int(fn_node.children_count) {
		tc.cache_mut_param_rebind_result(cache_id, fn_node.is_mut)
		return fn_node.is_mut
	}
	for i in param_count .. fn_node.children_count {
		if tc.subtree_can_rebind_mut_parameter(tc.a.child(&fn_node, i), param.value, info.params[param_idx]) {
			tc.cache_mut_param_rebind_result(cache_id, true)
			return true
		}
	}
	tc.cache_mut_param_rebind_result(cache_id, false)
	return false
}

fn (tc &TypeChecker) cache_mut_param_rebind_result(key u64, result bool) {
	if !isnil(tc.visible_mutation_cache) {
		mut cache := tc.visible_mutation_cache
		cache.rebind_results[key] = result
	}
}

fn (tc &TypeChecker) subtree_can_rebind_mut_parameter(id flat.NodeId, name string, typ &Type) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.fn_decl, .fn_literal, .lambda_expr] {
		return false
	}
	if node.kind == .assign {
		mut i := 0
		for i + 1 < node.children_count {
			if tc.expr_key_matches(tc.a.child(node, i), name) {
				return true
			}
			i += 2
		}
	}
	// Forwarding the same storage through a mutable argument or receiver lets the
	// nested callee rebind it even when this function has no direct assignment.
	if node.kind == .call && node.children_count > 0 {
		callee := tc.a.child_node(node, 0)
		if callee.kind == .selector && callee.children_count > 0
			&& tc.expr_key_matches(tc.a.child(callee, 0), name)
			&& tc.sum_type_has_mut_receiver_method(typ, callee.value) {
			return true
		}
		for i in 1 .. node.children_count {
			arg_id := tc.call_arg_value(tc.a.child(node, i))
			if tc.a.node(arg_id).is_mut && tc.expr_key_matches(arg_id, name) {
				return true
			}
		}
	}
	for i in 0 .. node.children_count {
		if tc.subtree_can_rebind_mut_parameter(tc.a.child(node, i), name, typ) {
			return true
		}
	}
	return false
}

// check_c_callback_abi_args rejects passing a forwarded/dynamic function value to a
// C callback parameter whose signature contains platform `int`. A named function is
// adapted with a generated ABI thunk in the C backend (C `int` <-> V i64), but a
// dynamic function-pointer value cannot be adapted — a function-pointer cast does not
// convert the arguments the C library passes — so it would silently miscompile. The
// caller must pass a named function, or declare the callback with `i32`.
fn (mut tc TypeChecker) check_c_callback_abi_args(id flat.NodeId, node flat.Node, info CallInfo) {
	if !info.params_known || !info.name.starts_with('C.') {
		return
	}
	for i in 1 .. node.children_count {
		param_idx := i - 1
		if param_idx >= info.params.len {
			break
		}
		param_fn := fn_type_from_type(info.params[param_idx]) or { continue }
		if !fn_type_has_platform_int(param_fn) {
			continue
		}
		arg_id := tc.call_arg_value(tc.a.child(&node, i))
		if fn_type_from_type(tc.resolve_type(arg_id)) == none {
			continue
		}
		if tc.fn_value_key(tc.a.node(arg_id)) != none {
			// A resolvable named function is adapted by a generated thunk.
			continue
		}
		if tc.direct_fn_literal_expr(arg_id) {
			// A direct literal is lowered to an owned closure whose generated target
			// can be replaced with the same ABI adapter without losing its captures.
			continue
		}
		if tc.should_diagnose(id) {
			tc.record_error(.call_arg_mismatch, 'cannot pass a forwarded function value with an `int` parameter/return to the C callback of `${info.name}`: a C callback receives a 32-bit `int` but the V function expects 64-bit, and a function-pointer cast cannot adapt that; pass a named function directly, or declare the callback with `i32`', arg_id)
		}
	}
}

fn (tc &TypeChecker) direct_fn_literal_expr(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] {
		return true
	}
	if node.kind in [.cast_expr, .paren, .expr_stmt] && node.children_count > 0 {
		return tc.direct_fn_literal_expr(tc.a.child(node, 0))
	}
	return false
}

fn fn_type_has_platform_int(t FnType) bool {
	if fn_param_is_platform_int(t.return_type) {
		return true
	}
	for i in 0 .. t.params.len {
		if fn_param_is_platform_int(fn_compatible_param_type(t, i)) {
			return true
		}
	}
	return false
}

// A callback returning []T still needs an array when T could not be inferred.
// Treat only the unknown element as a wildcard, preserving every array dimension.
fn generic_callback_array_return_mismatch(actual FnType, expected FnType) bool {
	if !type_contains_unknown(expected.return_type) {
		return false
	}
	mut actual_return := unalias_type(actual.return_type)
	mut expected_return := unalias_type(expected.return_type)
	for expected_return is Array {
		if actual_return is Unknown {
			return false
		}
		if actual_return !is Array {
			return true
		}
		actual_return = unalias_type((actual_return as Array).elem_type)
		expected_return = unalias_type(expected_return.elem_type)
	}
	return false
}

fn (mut tc TypeChecker) check_call_arg_types(id flat.NodeId, node flat.Node, info0 CallInfo) {
	info := tc.builtin_copy_call_info(id, node, tc.call_info_with_inferred_receiver(node,
		tc.specialized_plain_generic_call_info(node, info0)), true)
	if node.children_count == 0 {
		return
	}
	if tc.check_builtin_map_call_args(id, node, info) {
		return
	}
	if is_map_keys_values_call_name(info.name) {
		for i in 1 .. node.children_count {
			tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
		}
		arg_count := node.children_count - 1
		if arg_count != 0 && tc.should_diagnose(id) {
			tc.record_error(.call_arg_mismatch, 'expected 0 arguments, but got ${arg_count}', id)
		}
		return
	}
	if !info.params_known {
		dsl_name := tc.unresolved_array_dsl_call_name(node)
		if dsl_name.len > 0 {
			tc.push_array_dsl_scope(node, dsl_name)
		}
		for i in 1 .. node.children_count {
			arg_id := tc.call_arg_value(tc.a.child(&node, i))
			tc.check_node(arg_id)
			if tc.resolve_type(arg_id) is Void && !tc.errors.any(it.node == arg_id
				&& it.msg.contains('(used before declaration)'))
				&& !tc.expr_subtree_has_undefined_ident_error(arg_id)
				&& !tc.expr_subtree_has_no_value_error(arg_id) {
				tc.record_error(.call_arg_mismatch, '`${tc.source_text_for_node(arg_id)}` (no value) used as value in argument ${i} to `${tc.call_display_name(node)}`', arg_id)
			}
		}
		if dsl_name.len > 0 {
			tc.pop_scope()
		}
		return
	}
	if tc.check_builtin_array_call_args(id, node, info) {
		return
	}
	// Trailing `key: value` args collapse into one ordinary or `@[params]` struct argument.
	// field_init args only appear for this syntax, so they are a reliable signal.
	mut field_init_args := 0
	mut first_field_arg_idx := -1
	for i in 1 .. node.children_count {
		if tc.a.child_node(&node, i).kind == .field_init {
			field_init_args++
			if first_field_arg_idx < 0 {
				first_field_arg_idx = i
			}
		}
	}
	collapsed := if field_init_args > 0 { 1 } else { 0 }
	recv_extra := if info.has_receiver { 1 } else { 0 }
	mut actual_count := node.children_count - 1 - info.arg_offset - field_init_args + collapsed + recv_extra
	mut expanded_multi_return_arg := false
	mut expanded_overflow_arg := flat.NodeId(-1)
	mut logical_arg_count := recv_extra
	print_style := is_print_style_fn_name(info.name)
	for i in 1 + info.arg_offset .. node.children_count {
		arg_id := tc.call_arg_value(tc.a.child(&node, i))
		logical_arg_count++
		arg := tc.a.node(arg_id)
		if !info.is_variadic && arg.kind == .call && !print_style {
			arg_type := tc.cached_expr_type(arg_id) or { tc.resolve_type(arg_id) }
			if arg_type is MultiReturn {
				actual_count += arg_type.types.len - 1
				logical_arg_count += arg_type.types.len - 1
				expanded_multi_return_arg = true
			}
		}
		if int(expanded_overflow_arg) < 0 && logical_arg_count > info.params.len {
			expanded_overflow_arg = arg_id
		}
	}
	// A hidden veb `Context` parameter may be supplied implicitly from the
	// enclosing handler instead of by the caller, so accept argument counts both
	// with the ctx (route dispatch) and without it (handler delegation).
	ctx_count := if info.has_implicit_veb_ctx { 1 } else { 0 }
	ctx_omitted := ctx_count > 0 && actual_count < info.params.len
	if field_init_args > 0 && tc.should_diagnose(id) {
		// Trailing `key: value` args collapse into one struct argument; reject
		// them against a parameter that cannot take a struct literal (e.g. a
		// non-variadic `[]Point`), which cgen would otherwise zero-initialize.
		param_idx := tc.collapsed_call_arg_param_idx(node, info)
		if param_idx >= 0 && param_idx < info.params.len {
			if target := tc.collapsed_call_arg_type(node, info) {
				if call_arg_has_multiple_pointer_layers(target) {
					tc.record_error_at(.call_arg_mismatch, 'cannot use `key: value` arguments as `${info.params[param_idx].name()}` in call to `${tc.call_display_name(node)}`', id, node.pos)
					return
				}
				clean_target := unalias_and_unwrap_pointer_type(target)
				if clean_target is Interface {
					first_field_node := tc.a.child_node(&node, first_field_arg_idx)
					tc.record_error_at(.assignment_mismatch, 'cannot instantiate interface `${clean_target.name().all_after_last('.')}`', tc.a.child(&node, first_field_arg_idx), first_field_node.pos)
					return
				}
				if clean_target is Array || clean_target is ArrayFixed || clean_target is Map
					|| clean_target is String || clean_target is Primitive {
					tc.record_error(.call_arg_mismatch, 'cannot use `key: value` arguments as `${info.params[param_idx].name()}` in call to `${tc.call_display_name(node)}`', id)
				}
				if clean_target is Struct
					&& (tc.has_required_fields || tc.required_fields_ast_nodes != tc.a.nodes.len) {
					mut supplied_fields := map[string]bool{}
					for i in first_field_arg_idx .. node.children_count {
						field := tc.a.child_node(&node, i)
						if field.kind == .field_init {
							supplied_fields[field.value] = true
						}
					}
					for missing in tc.missing_required_struct_fields(clean_target.source_type_id(), supplied_fields, []u32{}) {
						tc.record_error_at(.assignment_mismatch, 'field `${missing}` must be initialized', tc.a.child(&node, first_field_arg_idx), tc.a.child_node(&node, first_field_arg_idx).pos)
					}
				}
			}
		}
	}
	if actual_count < info.params.len {
		callee := tc.a.child_node(&node, 0)
		pos := if callee.kind == .selector {
			tc.method_call_name_pos(node, callee)
		} else {
			node.pos
		}
		for param_idx in actual_count .. info.params.len {
			param := info.params[param_idx]
			if !tc.is_params_struct_type(param) {
				continue
			}
			param_struct := struct_type_from_type(unwrap_pointer(param)) or { continue }
			for missing in tc.missing_required_struct_fields(param_struct.source_type_id(), map[string]bool{}, []u32{}) {
				tc.record_error_at(.assignment_mismatch, 'field `${missing}` must be initialized', id, pos)
			}
			if _ := tc.private_type_declaration(param_struct.source_type_id()) {
				inside_module := if tc.cur_module.len > 0 { tc.cur_module } else { 'main' }
				display_name := tc.diagnostic_type_name(Type(param_struct))
				tc.record_error_at(.unknown_type, 'struct `${display_name}` was declared as private to module `${display_name.all_before_last('.')}`, so it can not be used inside module `${inside_module}`', id, pos)
				tc.record_error_at(.unknown_type, 'type `${display_name}` is private', id, pos)
			}
		}
	}
	if info.is_variadic {
		for i in 1 + info.arg_offset .. node.children_count - 1 {
			arg_id := tc.call_arg_value(tc.a.child(&node, i))
			if spread_id := tc.spread_arg_child(arg_id) {
				spread_pos := tc.a.node(spread_id).pos
				tc.record_error_at(.call_arg_mismatch, 'when forwarding a variadic variable, it must be the final argument', arg_id, token.new_span(spread_pos.id, int_max(0, spread_pos.offset - 3), spread_pos.end))
				return
			}
		}
		variadic_param_idx := info.params.len - 1
		for i in 1 + info.arg_offset .. node.children_count {
			arg_id := tc.call_arg_value(tc.a.child(&node, i))
			logical_idx := i - 1 - info.arg_offset + recv_extra
			if logical_idx > variadic_param_idx {
				if _ := tc.spread_arg_child(arg_id) {
					tc.record_error_at(.call_arg_mismatch, 'too many arguments in call to `${tc.call_display_name(node)}`', id, node.pos)
					return
				}
			}
		}
	}
	if !info.is_variadic {
		mut seen_spread := false
		for i in 1 + info.arg_offset .. node.children_count {
			arg_id := tc.call_arg_value(tc.a.child(&node, i))
			if _ := tc.spread_arg_child(arg_id) {
				seen_spread = true
			} else if seen_spread {
				tc.record_error_at(.call_arg_mismatch, 'cannot have parameter after array decompose', id, node.pos)
				return
			}
		}
		if seen_spread {
			actual_count += tc.nonvariadic_spread_extra_arg_count(node, info, recv_extra)
		}
	}
	if (actual_count < info.params.len
		&& actual_count < tc.min_required_arg_count(info) - ctx_count)
		|| (!info.is_variadic && actual_count > info.params.len) {
		for i in 1 .. node.children_count {
			arg_id := tc.call_arg_value(tc.a.child(&node, i))
			tc.check_node(arg_id)
			if spread_id := tc.spread_arg_value(arg_id) {
				spread_type := tc.resolve_type(spread_id)
				if array_like_elem_type(unwrap_pointer(spread_type)) == none {
					tc.record_error_at(.call_arg_mismatch, 'decomposition can only be used on arrays', spread_id, tc.a.node(spread_id).pos)
				}
			}
		}
		signature_param_count := if info.is_variadic && info.params.len > 0 {
			info.params.len - 1
		} else {
			c_variadic_fixed_param_count(info)
		}
		expected_count := signature_param_count - recv_extra - ctx_count
		found_count := actual_count - recv_extra
		if expanded_multi_return_arg {
			user_arg_count := node.children_count - 1 - info.arg_offset
			if user_arg_count == 1 && found_count > expected_count {
				arg_id := tc.call_arg_value(tc.a.child(&node, 1 + info.arg_offset))
				multi := tc.resolve_type(arg_id)
				if multi is MultiReturn {
					grammar := if expected_count == 1 { 'argument' } else { 'arguments' }
					tc.record_error_at(.call_arg_mismatch, 'expected ${expected_count} ${grammar}, but got ${found_count} from multi-return ${Type(multi).name()}', arg_id, tc.call_argument_diagnostic_pos(arg_id))
					return
				}
			}
			grammar := if expected_count == 1 { 'argument' } else { 'arguments' }
			pos := if int(expanded_overflow_arg) >= 0 {
				tc.call_argument_diagnostic_pos(expanded_overflow_arg)
			} else {
				node.pos
			}
			tc.record_error_with_details_at(.call_arg_mismatch, 'expected ${expected_count} ${grammar}, but got ${found_count}',
				id, pos, tc.call_count_mismatch_details(node, info0))
			return
		}
		grammar := if expected_count == 1 { 'argument' } else { 'arguments' }
		is_map_delete := info.name in ['map.delete', 'map__delete']
		pos := if is_map_delete {
			callee := tc.a.child_node(&node, 0)
			if callee.kind == .selector {
				tc.method_call_name_pos(node, callee)
			} else {
				node.pos
			}
		} else if found_count > expected_count {
			tc.surplus_call_args_pos(node, expected_count)
		} else {
			callee := tc.a.child_node(&node, 0)
			if callee.kind == .selector {
				tc.method_call_name_pos(node, callee)
			} else {
				node.pos
			}
		}
		details := if is_map_delete {
			[]string{}
		} else {
			tc.call_count_mismatch_details(node, info0)
		}
		tc.record_error_with_details_at(.call_arg_mismatch, 'expected ${expected_count} ${grammar}, but got ${found_count}',
			id, pos, details)
		return
	}
	if info.has_receiver && info.params.len > 0 {
		mut fn_node := tc.a.child_node(&node, 0)
		// For an explicit generic method call `recv.method[T](...)`, the call's fn is an
		// `.index` node (`recv.method` indexed by the type args), so its child 0 is the
		// `recv.method` selector — a method value — not the receiver. Descend through the
		// index to the underlying selector so the receiver resolves to `recv`.
		if fn_node.kind == .index && fn_node.children_count > 0 {
			fn_node = tc.a.child_node(fn_node, 0)
		}
		recv_id := tc.a.child(fn_node, 0)
		tc.check_node(recv_id)
		recv_type := tc.smartcast_type(recv_id) or {
			tc.cached_expr_type(recv_id) or { tc.resolve_type(recv_id) }
		}
		// A method that a map alias declares itself, such as `fn (m MyMap) delete(k string)`,
		// is called instead of the builtin one and keeps its own receiver mutability.
		builtin_map_mutating_receiver := unalias_and_unwrap_pointer_type(recv_type) is Map
			&& fn_node.value in ['clear', 'delete', 'move', 'reserve']
			&& (info.name.len == 0 || info.name.starts_with('map.'))
		mutating_receiver := tc.mut_receiver_methods[info.name] || builtin_map_mutating_receiver
		if mutating_receiver {
			tc.check_locked_shared_mut_receiver_mutation(recv_id)
		}
		receiver_is_shared_param := call_param_is_shared(info, 0)
		if !receiver_is_shared_param {
			tc.check_shared_array_element_receiver(recv_id, mutating_receiver)
		}
		if receiver_is_shared_param && tc.lock_depth > 0 {
			tc.record_error_at(.call_arg_mismatch, 'method with `shared` receiver cannot be called inside `lock`/`rlock` block', recv_id, tc.method_call_name_pos(node, fn_node))
		}
		if !receiver_is_shared_param {
			unlocked_access := if mutating_receiver {
				tc.unlocked_shared_access(recv_id)
			} else {
				tc.unlocked_shared_read_access(recv_id)
			}
			if access := unlocked_access {
				if mutating_receiver {
					if tc.lock_depth > 0 {
						tc.record_error_at(.call_arg_mismatch, '${access.name} must be added to the `lock` list above', recv_id, access.pos)
					}
					tc.record_error_at(.call_arg_mismatch, '${access.name} is `shared` and must be `lock`ed to be passed as `mut`', recv_id, access.pos)
				} else {
					tc.record_error_at(.call_arg_mismatch, '`${access.name}` is `shared` and must be `rlock`ed or `lock`ed to be used as non-mut receiver', recv_id, access.pos)
					if tc.direct_parent_kind(id) == .decl_assign {
						tc.record_error_at(.assignment_mismatch, '`${access.name}` is `shared` and must be `rlock`ed or `lock`ed to be used as non-mut right-hand side of assignment', recv_id, access.pos)
					}
				}
			}
		}
		literal_receiver_matches := info.name.starts_with('int_literal.')
			&& tc.integer_literal_source(recv_id) != none
		receiver_matches := literal_receiver_matches
			|| tc.method_receiver_compatible(recv_type, info.params[0], info.name)
			|| tc.receiver_embeds(recv_type, info.params[0])
		if call_param_is_shared(info, 0) && !tc.expr_is_shared_arg(recv_id) {
			if tc.should_diagnose(id) {
				tc.record_error_at(.call_arg_mismatch, 'cannot use shared method `${fn_node.value}` as `${tc.source_text_for_node(recv_id)}` is not a shared var', recv_id, tc.a.node(recv_id).pos)
			}
		}
		if tc.unsafe_depth == 0 && !tc.expr_is_inside_unsafe_block(id)
			&& mutating_receiver
			&& (builtin_map_mutating_receiver
				|| tc.mut_receiver_call_requires_mutable_lvalue(recv_id))
			&& !checker_is_raw_collection_method_name(info.name, 'array.')
			&& !tc.mut_receiver_expr_is_mutable_lvalue(recv_id) && tc.should_diagnose(id) {
			if const_name := tc.expr_root_constant_name(recv_id) {
				tc.record_error(.call_arg_mismatch, 'cannot modify constant `${const_name}`', id)
			} else {
				receiver := tc.a.node(recv_id)
				if receiver.kind == .ident {
					message := '`${receiver.value}` is immutable, declare it with `mut` to make it mutable'
					tc.record_error_at(.call_arg_mismatch, message, recv_id, tc.node_value_diagnostic_pos(recv_id))
				} else {
					tc.record_error_at(.call_arg_mismatch, 'cannot pass expression as `mut`', recv_id, tc.mutable_receiver_expression_pos(recv_id))
				}
			}
		}
		if !receiver_matches {
			tc.type_mismatch(.call_arg_mismatch, 'cannot use receiver `${recv_type.name()}` as `${info.params[0].name()}`', id)
		}
		if method := tc.flag_enum_mutating_receiver_method(fn_node, recv_type, info) {
			if !tc.flag_enum_receiver_is_mutable_lvalue(recv_id) && tc.should_diagnose(id) {
				tc.record_error(.call_arg_mismatch, 'flag enum method `${method}` requires a mutable receiver', id)
			}
		}
	}
	collapsed_target := if field_init_args > 0 {
		tc.collapsed_call_arg_type(node, info) or { builtin_void_type }
	} else {
		builtin_void_type
	}
	// Classify after all CallInfo rewrites; the immutable final name owns this result.
	channel_method := channel_builtin_call_method(info.name)
	mut expanded_arg_offset := 0
	mut pointer_slot_call_args := []flat.NodeId{}
	// The narrowed signature is authoritative for calls through smartcasts.
	smartcast_fn := if info.name.len == 0 {
		callee_id := tc.unwrap_paren_expr_id(tc.a.child(&node, 0))
		if narrowed := tc.smartcast_type(callee_id) {
			fn_type_from_type(narrowed)
		} else {
			none
		}
	} else {
		none
	}
	// The declaration and generic source of the call, resolved once for all of
	// its arguments.
	mut param_hint := CallParamHint{}
	for i in 1 + info.arg_offset .. node.children_count {
		arg_id := tc.call_arg_value(tc.a.child(&node, i))
		// field_init args are fields of one collapsed struct argument, not positional params.
		raw_arg := tc.a.child_node(&node, i)
		if raw_arg.kind == .field_init {
			$if ownership ? {
				if expected := tc.collapsed_field_expected_type(raw_arg.value, collapsed_target) {
					tc.ownership_check_node_with_expected_context_and_aggregate_consumption_mode(arg_id, expected, true)
				} else {
					tc.ownership_check_node_with_deferred_aggregate_consumption(arg_id)
				}
			} $else {
				if expected := tc.collapsed_field_expected_type(raw_arg.value, collapsed_target) {
					tc.check_node_with_expected_context(arg_id, expected)
				} else {
					tc.check_node(arg_id)
				}
			}
			if param_struct := collapsed_field_struct_type(collapsed_target) {
				if tc.struct_field_type(param_struct.source_type_id(), raw_arg.value) == none {
					tc.record_error_at(.unknown_field, tc.struct_literal_unknown_field_message(param_struct.name(), raw_arg.value, tc.struct_fields_for_init(param_struct.source_type_id())), tc.a.child(&node, i), raw_arg.pos)
					continue
				}
			}
			if tc.unsafe_depth == 0 {
				if owner_id := tc.collapsed_field_owner(raw_arg.value, collapsed_target) {
					if !is_anonymous_struct_id(owner_id) {
						owner_base := strip_generic_args_id(owner_id)
						decl_mod := tc.struct_modules[owner_base] or { '' }
						same_main_module := decl_mod in ['', 'main']
							&& tc.cur_module in ['', 'main']
						if decl_mod.len > 0 && decl_mod != tc.cur_module && !same_main_module {
							is_public := tc.visible_mutation_struct_field_is_public(owner_id, raw_arg.value, decl_mod) or { true }
							if !is_public {
								tc.record_error_at(.unknown_field, 'cannot access private field `${raw_arg.value}` on `${collapsed_field_owner_display(flat.source_type_name(owner_id))}`', tc.a.child(&node, i), raw_arg.pos)
							}
						}
					}
				}
			}
			if expected := tc.collapsed_field_expected_type(raw_arg.value, collapsed_target) {
				value_node := tc.a.node(arg_id)
				actual := if value_node.kind == .call {
					tc.direct_call_return_type(value_node) or { tc.resolve_type(arg_id) }
				} else {
					tc.resolve_expr(arg_id, expected)
				}
				if !tc.collapsed_field_expr_compatible(arg_id, actual, expected) {
					expected_name := tc.collapsed_field_diagnostic_type(raw_arg.value, collapsed_target, expected)
					actual_name := if unalias_type(expected) is FnType
						&& unalias_type(actual) is FnType {
						flat.source_type_name(tc.expr_diagnostic_fn_type(arg_id) or {
							tc.diagnostic_expr_type_id(arg_id, actual)
						})
					} else {
						tc.diagnostic_expr_type_name(arg_id, actual)
					}
					tc.record_error_at(.assignment_mismatch, 'cannot assign to field `${raw_arg.value}`: expected `${expected_name}`, not `${actual_name}`', tc.a.child(&node, i), raw_arg.pos)
				}
			}
			continue
		}
		// When the caller omitted the implicit veb `Context` parameter, skip it
		// (it is inserted right after the receiver) while mapping the caller's
		// positional arguments to the callee's params.
		arg_shift := if ctx_omitted { ctx_count } else { 0 }
		param_idx := i - 1 - info.arg_offset + (if info.has_receiver { 1 } else { 0 }) + arg_shift + expanded_arg_offset
		check_arg_id := tc.spread_arg_value(arg_id) or { arg_id }
		has_dsl_scope := tc.call_arg_needs_array_dsl_scope(info.name, param_idx)
		if has_dsl_scope {
			tc.push_array_dsl_scope(node, info.name)
		}
		if !info.is_variadic {
			if spread_id := tc.spread_arg_child(arg_id) {
				spread := tc.a.node(spread_id)
				needed := info.params.len - param_idx
				actual := int(spread.children_count)
				if spread.kind == .array_literal && actual < needed {
					element_word := if actual == 1 { 'element' } else { 'elements' }
					pos := token.new_span(spread.pos.id, int_max(0, spread.pos.offset - 3), spread.pos.end)
					tc.record_error_at(.call_arg_mismatch, 'array decompose has ${actual} ${element_word} but ${needed} are needed for `${tc.call_display_name(node)}`', arg_id, pos)
				}
				actual_spread := tc.resolve_type(spread_id)
				elem_type := array_like_elem_type(unwrap_pointer(actual_spread)) or {
					if has_dsl_scope {
						tc.pop_scope()
					}
					tc.type_mismatch(.call_arg_mismatch, 'cannot spread `${actual_spread.name()}` as arguments to `${tc.call_display_name(node)}`', id)
					continue
				}
				for spread_param_idx in param_idx .. info.params.len {
					expected := info.params[spread_param_idx]
					if !tc.receiver_compatible(elem_type, expected)
						&& !tc.type_compatible(elem_type, expected) {
						tc.record_error_at(.call_arg_mismatch, 'cannot use `${elem_type.name()}` as `${expected.name()}` in argument ${spread_param_idx + 1} to `${tc.call_display_name(node)}`', arg_id, token.new_span(tc.a.node(spread_id).pos.id, int_max(0, tc.a.node(spread_id).pos.offset - 3), tc.a.node(spread_id).pos.end))
					}
				}
				if has_dsl_scope {
					tc.pop_scope()
				}
				continue
			}
		}
		mut checked_with_context := false
		if param_idx >= 0 && param_idx < info.params.len {
			expected_for_check := if info.is_variadic && param_idx == info.params.len - 1
				&& tc.spread_arg_value(arg_id) != none {
				info.params[param_idx]
			} else {
				tc.call_arg_expected_type(info, param_idx)
			}
			check_node := tc.a.node(check_arg_id)
			if check_node.kind == .array_literal && check_node.children_count == 0
				&& check_node.typ == 0 && array_like_elem_type(expected_for_check) != none {
				tc.register_synth_type(check_arg_id, expected_for_check)
			}
			$if ownership ? {
				tc.ownership_check_node_with_expected_context_and_aggregate_consumption_mode(check_arg_id, expected_for_check, tc.ownership_should_defer_call_arg_aggregate_consumption(node, info, i))
			} $else {
				tc.check_node_with_expected_context(check_arg_id, expected_for_check)
			}
			checked_with_context = true
		}
		$if ownership ? {
			if !checked_with_context {
				tc.ownership_check_node_with_aggregate_consumption_mode(check_arg_id, tc.ownership_should_defer_call_arg_aggregate_consumption(node, info, i))
			}
		} $else {
			if !checked_with_context {
				tc.check_node(check_arg_id)
			}
		}
		multi_arg_type := if !info.is_variadic {
			tc.cached_expr_type(check_arg_id) or { tc.resolve_type(check_arg_id) }
		} else {
			builtin_void_type
		}
		if tc.errors.any(it.node == check_arg_id && it.kind == .unknown_type
			&& it.msg.starts_with('unknown module `')) {
			if has_dsl_scope {
				tc.pop_scope()
			}
			continue
		}
		if !info.is_variadic && !print_style && multi_arg_type is MultiReturn
			&& tc.a.node(check_arg_id).kind != .call {
			expected_count := info.params.len - (if info.has_receiver { 1 } else { 0 })
			found_count := node.children_count - 2 - info.arg_offset + multi_arg_type.types.len
			user_arg_count := node.children_count - 1 - info.arg_offset
			if user_arg_count == 1 {
				tc.record_error_at(.call_arg_mismatch, 'trying to pass ${found_count} argument(s), but function expects ${expected_count} argument(s)', id, node.pos)
			} else {
				grammar := if expected_count == 1 { 'argument' } else { 'arguments' }
				tc.record_error_with_details_at(.call_arg_mismatch, 'expected ${expected_count} ${grammar}, but got ${found_count}', id, node.pos, tc.call_count_mismatch_details(node, info0))
			}
			if has_dsl_scope {
				tc.pop_scope()
			}
			return
		}
		if !info.is_variadic && tc.a.node(check_arg_id).kind == .call
			&& multi_arg_type is MultiReturn {
			for multi_idx, actual in multi_arg_type.types {
				multi_param_idx := param_idx + multi_idx
				if multi_param_idx >= info.params.len {
					break
				}
				expected := info.params[multi_param_idx]
				if !tc.receiver_compatible(actual, expected)
					&& !tc.type_compatible(actual, expected) {
					argument_number := multi_param_idx + 1 - (if info.has_receiver { 1 } else { 0 })
					tc.record_error_at(.call_arg_mismatch, 'cannot use `${actual.name()}` as `${expected.name()}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}` from ${Type(multi_arg_type).name()}', check_arg_id, tc.call_argument_diagnostic_pos(check_arg_id))
				}
			}
			expanded_arg_offset += multi_arg_type.types.len - 1
			if has_dsl_scope {
				tc.pop_scope()
			}
			continue
		}
		if info.is_c_variadic && param_idx >= c_variadic_fixed_param_count(info) {
			if has_dsl_scope {
				tc.pop_scope()
			}
			continue
		}
		if tc.check_spread_over_fixed_variadic_tail(id, node, info, i, param_idx) {
			if has_dsl_scope {
				tc.pop_scope()
			}
			continue
		}
		if param_idx >= info.params.len {
			if info.is_variadic && info.params.len > 0 {
				variadic_raw := info.params[info.params.len - 1]
				if variadic_raw is Array {
					elem_type := array_elem_type(variadic_raw)
					if variadic_elem_accepts_any(elem_type) && tc.variadic_any_arg_is_scalar(arg_id) {
						if has_dsl_scope {
							tc.pop_scope()
						}
						continue
					}
					actual := tc.resolve_expr(arg_id, elem_type)
					if variadic_elem_accepts_any(elem_type) && !variadic_any_arg_has_value(actual) {
						tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${elem_type.name()}`', id)
					} else if !tc.receiver_compatible(actual, elem_type)
						&& !tc.type_compatible(actual, elem_type) {
						tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${elem_type.name()}`', id)
					}
				} else {
					actual := tc.resolve_expr(arg_id, variadic_raw)
					if !tc.receiver_compatible(actual, variadic_raw)
						&& !tc.type_compatible(actual, variadic_raw) {
						tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${variadic_raw.name()}`', id)
					}
				}
			}
			if has_dsl_scope {
				tc.pop_scope()
			}
			continue
		}
		mut expected := info.params[param_idx]
		if tc.is_zero_literal(arg_id) && is_fn_pointer_type(expected) {
			if has_dsl_scope {
				tc.pop_scope()
			}
			continue
		}
		expected_raw := expected
		if info.is_variadic && param_idx == info.params.len - 1 && expected_raw is Array {
			elem_type := array_elem_type(expected_raw)
			if spread_id := tc.spread_arg_value(arg_id) {
				spread_node := tc.a.node(spread_id)
				mut actual := tc.resolve_type(spread_id)
				if spread_node.kind == .array_literal && spread_node.children_count > 0 {
					actual = Type(Array{
						elem_type: tc.intern_type_reference(tc.array_literal_elem_type(spread_node))
					})
				}
				spread_pos := tc.a.node(spread_id).pos
				argument_number := param_idx + 1 - (if info.has_receiver { 1 } else { 0 })
				if unalias_type(unwrap_pointer(actual)) is ArrayFixed {
					tc.record_error_at(.call_arg_mismatch, 'direct decomposition of fixed array is not allowed, convert the fixed array to normal array via arr[..]', spread_id, spread_pos)
					tc.record_error_at(.call_arg_mismatch, '`ast.ArrayDecompose` (no value) used as value in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, token.new_span(spread_pos.id, int_max(0, spread_pos.offset - 3), spread_pos.end))
					if has_dsl_scope {
						tc.pop_scope()
					}
					continue
				}
				if array_like_elem_type(unwrap_pointer(actual)) == none {
					tc.record_error_at(.call_arg_mismatch, 'decomposition can only be used on arrays', spread_id, spread_pos)
					tc.record_error_at(.call_arg_mismatch, '`ast.ArrayDecompose` (no value) used as value in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, token.new_span(spread_pos.id, int_max(0, spread_pos.offset - 3), spread_pos.end))
					if has_dsl_scope {
						tc.pop_scope()
					}
					continue
				}
				allow_sum_variant := tc.call_param_has_open_generic_source_hinted(node, info, param_idx, mut param_hint)
				if !tc.variadic_spread_arg_compatible(actual, expected_raw, allow_sum_variant) {
					actual_elem := array_like_elem_type(unwrap_pointer(actual)) or {
						Type(Unknown{})
					}
					actual_display := if unalias_type(elem_type) is Interface {
						actual_elem.name()
					} else {
						'...${actual_elem.name()}'
					}
					expected_display := if unalias_type(elem_type) is Interface {
						elem_type.name()
					} else {
						'...${elem_type.name()}'
					}
					target_name := tc.call_argument_target_name(node, info)
					message := 'cannot use `${actual_display}` as `${expected_display}` in argument ${argument_number} to `${target_name}`'
					tc.record_error_at(.call_arg_mismatch, message, arg_id, token.new_span(spread_pos.id, int_max(0,
						spread_pos.offset - 3), spread_pos.end))
				}
				if has_dsl_scope {
					tc.pop_scope()
				}
				continue
			}
			if variadic_elem_accepts_any(elem_type) && tc.variadic_any_arg_is_scalar(arg_id) {
				if has_dsl_scope {
					tc.pop_scope()
				}
				continue
			}
			actual := tc.resolve_expr(arg_id, elem_type)
			actual_name := actual.name()
			expected_name := elem_type.name()
			actual_raw := actual
			if variadic_elem_accepts_any(elem_type) && !variadic_any_arg_has_value(actual) {
				tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual_name}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${expected_name}`', id)
				if has_dsl_scope {
					tc.pop_scope()
				}
				continue
			}
			if actual is Array {
				if _ := tc.current_variadic_param_elem_name(arg_id) {
					target_generic_params := tc.fn_generic_params[info.name] or { []u32{} }
					is_generic_method := info.has_receiver && target_generic_params.len > 0
					if !is_generic_method && (tc.receiver_compatible(actual.elem_type, elem_type)
						|| tc.type_compatible(actual.elem_type, elem_type)) {
						if has_dsl_scope {
							tc.pop_scope()
						}
						continue
					}
				}
				if unalias_type(elem_type) !is Array {
					if elem_interface := cast_target_interface(unalias_type(elem_type)) {
						interface_type := Type(elem_interface)
						if tc.type_compatible(actual.elem_type, interface_type)
							|| tc.receiver_compatible(actual.elem_type, interface_type) {
							if has_dsl_scope {
								tc.pop_scope()
							}
							continue
						}
					}
					if tc.call_has_explicit_generic_type_args(node) && !info.has_receiver {
						argument_number := param_idx + 1 - (if info.has_receiver { 1 } else { 0 })
						tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual)}` as `${call_argument_type_name(elem_type)}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
					} else {
						arg_text := tc.source_text_for_node(arg_id)
						actual_display_name := if elem_name_id := tc.current_variadic_param_elem_name(arg_id) {
							flat.source_type_name(elem_name_id)
						} else {
							actual_name
						}
						mut target_name := info.name
						mut diagnostic_pos := node.pos
						mut callee := tc.a.child_node(&node, 0)
						if callee.kind == .index && callee.children_count > 0 {
							callee = tc.a.child_node(callee, 0)
						}
						if callee.kind == .selector && callee.children_count > 0 {
							base := tc.a.child_node(callee, 0)
							if base.kind == .ident
								&& tc.source_declares_type_in_scope(base.source_value_id(), tc.cur_file, tc.cur_module) {
								target_name = '${base.value}__static__${callee.value}'
							}
							if info.has_receiver {
								target_name = callee.value
								name_pos := tc.method_call_name_pos(node, callee)
								diagnostic_pos = token.new_span(name_pos.id, name_pos.offset, node.pos.end)
							}
						}
						tc.record_error_at(.call_arg_mismatch, 'to pass `${arg_text}` (${actual_display_name}) to `${target_name}` (which accepts type `...${elem_type.name()}`), use `...${arg_text}`', id, diagnostic_pos)
					}
					if has_dsl_scope {
						tc.pop_scope()
					}
					continue
				}
				if !tc.receiver_compatible(actual_raw, elem_type)
					&& !tc.receiver_compatible(actual_raw, expected)
					&& !tc.type_compatible(actual_raw, elem_type)
					&& !tc.type_compatible(actual_raw, expected) {
					tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual_name}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${expected_name}`', id)
				}
				if has_dsl_scope {
					tc.pop_scope()
				}
				continue
			}
			expected = elem_type
		}
		if channel_method == .try_push && info.has_receiver
			&& param_idx == 1 {
			actual_push := unalias_type(tc.resolve_type(arg_id))
			expected_push := unalias_type(expected)
			if expected_push is Pointer {
				expected_base := *expected_push.base_type
				actual_base := if tc.type_compatible(actual_push, expected_base) {
					actual_push
				} else if actual_push is Pointer {
					actual_push.base_type
				} else {
					actual_push
				}
				same_numeric_type := !call_arg_numeric_type(actual_base)
					|| !call_arg_numeric_type(expected_base)
					|| actual_base.source_type_id() == expected_base.source_type_id()
				is_literal := tc.a.node(arg_id).kind == .float_literal
				if is_literal || !same_numeric_type
					|| !tc.type_compatible(actual_base, expected_base) {
					argument_number := param_idx + 1 - (if info.has_receiver { 1 } else { 0 })
					tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual_push)}` as `${call_argument_type_name(expected)}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
				}
			}
			if has_dsl_scope {
				tc.pop_scope()
			}
			continue
		}
		if channel_method == .try_pop && info.has_receiver
			&& param_idx == 1 {
			actual_pop := unalias_type(tc.resolve_type(arg_id))
			expected_pop := unalias_type(expected)
			if expected_pop is Pointer {
				expected_base := *expected_pop.base_type
				pop_arg := tc.a.node(tc.unwrap_paren_expr_id(arg_id))
				actual_base := if !(pop_arg.kind == .prefix && pop_arg.op == .amp)
					&& channel_element_storage_matches(actual_pop, expected_base) {
					actual_pop
				} else if actual_pop is Pointer {
					actual_pop.base_type
				} else {
					actual_pop
				}
				same_numeric_type := !call_arg_numeric_type(actual_base)
					|| !call_arg_numeric_type(expected_base)
					|| actual_base.source_type_id() == expected_base.source_type_id()
				if !same_numeric_type || !tc.type_compatible(actual_base, expected_base) {
					tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual_base)}` as argument for `try_pop` (`${call_argument_type_name(expected_base)}` expected)', arg_id, tc.call_argument_diagnostic_pos(arg_id))
					if has_dsl_scope {
						tc.pop_scope()
					}
					continue
				}
			}
		}
		mut_arg_node := tc.a.node(arg_id)
		if expected !is Pointer && mut_arg_node.kind == .ident
			&& tc.type_has_declaration_attribute(expected, 'nocopy') {
			tc.record_error_at(.call_arg_mismatch, 'cannot pass @[nocopy] struct by value: use a reference instead', arg_id, tc.call_argument_diagnostic_pos(arg_id))
		}
		if mut_arg_node.kind == .map_init && mut_arg_node.children_count == 0
			&& mut_arg_node.source_value_id() == 0 && unalias_type(expected) is Struct {
			argument_number := param_idx + 1 - (if info.has_receiver { 1 } else { 0 })
			tc.record_error_at(.call_arg_mismatch, '`{}` can not be used for initialising empty structs any more. Use `${unalias_type(expected).name()}{}` instead.', arg_id, mut_arg_node.pos)
			tc.record_error_at(.call_arg_mismatch, '`map{  }` (no value) used as value in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, mut_arg_node.pos)
			if has_dsl_scope {
				tc.pop_scope()
			}
			continue
		}
		param_is_mut := if narrowed := smartcast_fn {
			fn_param_is_mut(narrowed, param_idx)
		} else {
			(channel_method == .try_pop
				&& param_idx == 1) || tc.call_param_is_mut_hinted(info, param_idx, mut param_hint)
				|| tc.explicit_generic_source_param_is_mut_hinted(node, info, param_idx, mut param_hint)
				|| (info.name.len == 0
					&& (tc.call_literal_param_is_mut(node, param_idx)
						|| tc.call_field_param_is_mut(node, param_idx)
						|| tc.call_local_fn_param_is_mut(node, param_idx)
						|| tc.call_local_fn_value_param_is_mut(node, param_idx, id)
						|| tc.call_fn_typed_param_is_mut(node, param_idx)
						|| tc.call_indexed_fn_value_param_is_mut(node, param_idx)))
		}
		if param_is_mut && mut_arg_node.is_mut {
			tc.check_locked_shared_base_lvalue_mutation(arg_id)
		}
		implicit_receiver_arg := param_is_mut && !mut_arg_node.is_mut
			&& !tc.disable_explicit_mutability
			&& (tc.call_arg_is_callee_receiver(node, arg_id)
				|| tc.call_arg_is_lowered_method_receiver(node, info, param_idx, expected))
		if call_param_is_shared(info, param_idx) && tc.autolocked_map.len > 0
			&& tc.expr_is_explicit_shared_arg(arg_id) {
			call_kind := if info.has_receiver { 'method' } else { 'function' }
			shared_arg := tc.a.node(arg_id)
			arg_pos := if shared_arg.kind == .prefix && shared_arg.children_count > 0 {
				tc.a.child_node(shared_arg, 0).pos
			} else {
				shared_arg.pos
			}
			tc.record_error_at(.call_arg_mismatch, '${call_kind} with `shared` arguments cannot be called while `${tc.autolocked_map}` is locked automatically, call it in a separate statement', arg_id, arg_pos)
		}
		if call_param_is_shared(info, param_idx) && !tc.expr_is_explicit_shared_arg(arg_id) {
			param_name := tc.source_call_param_name_with_channel_method(info.name, param_idx, channel_method) or {
				'${param_idx + 1 - (if info.has_receiver { 1 } else { 0 })}'
			}
			call_kind := if info.has_receiver { 'method' } else { 'function' }
			if tc.lock_depth > 0 {
				tc.record_error_at(.call_arg_mismatch, '${call_kind} with `shared` arguments cannot be called inside `lock`/`rlock` block', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			}
			tc.record_error_at(.call_arg_mismatch, '${call_kind} `${tc.call_argument_target_name(node, info).all_after_last('.')}` parameter `${param_name}` is `shared`, so use `shared ${tc.source_text_for_node(arg_id)}` instead', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			if has_dsl_scope {
				tc.pop_scope()
			}
			continue
		}
		if !print_style {
			unlocked_access := if param_is_mut && mut_arg_node.is_mut {
				tc.unlocked_shared_access(arg_id)
			} else {
				tc.unlocked_shared_read_access(arg_id)
			}
			if access := unlocked_access {
				if param_is_mut && mut_arg_node.is_mut {
					if tc.lock_depth > 0 {
						tc.record_error_at(.call_arg_mismatch, '${access.name} must be added to the `lock` list above', arg_id, access.pos)
					}
					tc.record_error_at(.call_arg_mismatch, '${access.name} is `shared` and must be `lock`ed to be passed as `mut`', arg_id, access.pos)
					if has_dsl_scope {
						tc.pop_scope()
					}
					continue
				}
				if !call_param_is_shared(info, param_idx) {
					tc.record_error_at(.call_arg_mismatch, '`${access.name}` is `shared` and must be `rlock`ed or `lock`ed to be passed as non-mut argument', arg_id, access.pos)
					if has_dsl_scope {
						tc.pop_scope()
					}
					continue
				}
			}
		}
		nominal_pointer_slot := param_is_mut && mut_pointer_alias_slot_type(expected)
		// The canonical nominal signature includes its ABI caller-slot reference.
		// Pointer-storage checks compare the source pointer value, not that wrapper.
		expected_pointer_slot := if nominal_pointer_slot && expected is Pointer {
			*expected.base_type
		} else {
			expected
		}
		requires_mut_pointer_slot := param_is_mut
			&& (tc.call_param_requires_mut_pointer_slot(info, param_idx) || nominal_pointer_slot)
		if param_is_mut && !mut_arg_node.is_mut && !implicit_receiver_arg
			&& !tc.disable_explicit_mutability && requires_mut_pointer_slot
			&& tc.mut_pointer_slot_arg_needs_ref(arg_id, expected_pointer_slot) {
			// `mut arg` would be rejected below as well, so explain what the
			// parameter needs instead.
			if has_dsl_scope {
				tc.pop_scope()
			}
			tc.record_mut_pointer_slot_arg_error(node, info, param_idx, arg_id, expected_pointer_slot)
			continue
		}
		if param_is_mut && !mut_arg_node.is_mut && !implicit_receiver_arg
			&& !tc.disable_explicit_mutability {
			param_label := if param_name := tc.source_call_param_name_with_channel_method(info.name, param_idx, channel_method) {
				'`${param_name}`'
			} else {
				'${param_idx + 1 - (if info.has_receiver { 1 } else { 0 })}'
			}
			call_kind := if info.has_receiver || tc.a.child_node(&node, 0).kind == .selector {
				'method'
			} else {
				'function'
			}
			target := tc.call_argument_target_name(node, info).all_after_last('.')
			arg_text := tc.source_text_for_node(arg_id)
			if call_kind == 'function' {
				actual_depth, _ := type_pointer_depth_and_base(tc.resolve_type(arg_id))
				expected_depth, _ := type_pointer_depth_and_base(expected)
				tc.record_warning_at(.call_arg_mismatch, 'automatic referencing/dereferencing is deprecated and will be removed soon (got: ${actual_depth} references, expected: ${expected_depth} references)', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			}
			tc.record_error_at(.call_arg_mismatch, '${call_kind} `${target}` parameter ${param_label} is `mut`, so use `mut ${arg_text}` instead', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			if call_kind == 'function' && mut_arg_node.kind in [.ident, .array_literal] {
				argument_number := param_idx + 1 - (if info.has_receiver { 1 } else { 0 })
				actual := tc.resolve_type(arg_id)
				tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual)}` as `${call_argument_type_name(expected)}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			}
		}
		if mut_arg_node.is_mut && !param_is_mut {
			if mut_arg_node.kind == .array_literal {
				tc.record_error_at(.call_arg_mismatch, 'array literal can not be modified', arg_id, tc.call_argument_diagnostic_pos(arg_id))
				tc.record_error_at(.call_arg_mismatch, 'cannot pass expression as `mut`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			}
			param_label := if param_name := tc.source_call_param_name_with_channel_method(info.name, param_idx, channel_method) {
				'`${param_name}`'
			} else {
				'${param_idx + 1 - (if info.has_receiver { 1 } else { 0 })}'
			}
			target := tc.call_argument_target_name(node, info).all_after_last('.')
			tc.record_error_at(.call_arg_mismatch, '`${target}` parameter ${param_label} is not `mut`, `mut` is not needed`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
		}
		if mut_arg_node.is_mut && mut_arg_node.kind == .ident && param_is_mut
			&& !tc.ident_is_mutable_lvalue(mut_arg_node.value) {
			tc.record_error_at(.call_arg_mismatch, '`${mut_arg_node.value}` is immutable, declare it with `mut` to make it mutable', arg_id, tc.node_value_diagnostic_pos(arg_id))
			continue
		}
		if mut_arg_node.is_mut && mut_arg_node.kind == .struct_init
			&& (tc.call_param_is_mut_hinted(info, param_idx, mut param_hint)
				|| tc.call_literal_param_is_mut(node, param_idx))
			&& !tc.call_param_has_open_generic_source_hinted(node, info, param_idx, mut param_hint)
			&& !tc.type_contains_open_generic_placeholder(expected)
			&& unalias_and_unwrap_pointer_type(expected) is Struct {
			tc.record_error_at(.call_arg_mismatch, 'cannot pass a struct initialization as `mut`, you may want to use a variable `mut var := ${mut_arg_node.value_text()}{....}`', arg_id, mut_arg_node.pos)
			continue
		}
		if requires_mut_pointer_slot && mut_arg_node.is_mut
			&& tc.mut_pointer_slot_arg_rejected(arg_id, expected_pointer_slot) {
			if has_dsl_scope {
				tc.pop_scope()
			}
			tc.record_mut_pointer_slot_arg_error(node, info, param_idx, arg_id, expected_pointer_slot)
			continue
		}
		if requires_mut_pointer_slot {
			actual_slot := unalias_type(tc.resolve_type(arg_id))
			if actual_slot !is Pointer {
				if tc.a.node(arg_id).is_mut
					&& tc.mut_pointer_slot_arg_compatible(actual_slot, expected_pointer_slot) {
					// `mut value` supplies the mutable pointer slot for an explicit
					// `mut param &T`; the expression itself still has type `T`.
				} else {
					if has_dsl_scope {
						tc.pop_scope()
					}
					argument_number := param_idx + 1 - (if info.has_receiver { 1 } else { 0 })
					tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual_slot)}` as `${call_argument_type_name(expected_pointer_slot)}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
					continue
				}
			}
		}
		if requires_mut_pointer_slot && mut_arg_node.is_mut {
			pointer_slot_call_args << arg_id
		}
		// Integer arguments are implicitly converted at a concrete call boundary.
		// Resolve this before applying the expected type, since contextual resolution
		// would otherwise diagnose the conversion while resolving the argument itself.
		expected_is_integer := call_arg_integer_type(expected)
		resolved_arg_type := if expected_is_integer {
			tc.resolve_type(arg_id)
		} else {
			builtin_void_type
		}
		constant_integer_value := if expected_is_integer {
			tc.implicit_integer_constant_value(arg_id, resolved_arg_type)
		} else {
			?int(none)
		}
		negative_unsigned_literal := !tc.node_is_in_translated_file(arg_id)
			&& type_is_unsigned_integer(expected)
			&& (tc.expr_is_negative_integer_literal(arg_id)
				|| (constant_integer_value or { 0 }) < 0)
		if !negative_unsigned_literal && !tc.node_is_in_translated_file(arg_id) {
			tc.warn_if_integer_literal_outside_known_type_range(arg_id, expected, tc.a.nodes[int(arg_id)].pos)
		}
		if !call_param_is_shared(info, param_idx) && !tc.expr_is_explicit_shared_arg(arg_id)
			&& expected_is_integer && call_arg_integer_type(resolved_arg_type) {
			arg_node := tc.a.node(arg_id)
			if arg_node.kind == .int_literal
				|| (constant_integer_value != none && !negative_unsigned_literal)
				|| tc.ident_is_integer_literal_range_var(arg_id) {
				if has_dsl_scope {
					tc.pop_scope()
				}
				continue
			}
		}
		arg_context_expected := if mut_arg_node.is_mut && mut_arg_node.kind == .struct_init
			&& tc.call_param_has_open_generic_source_hinted(node, info, param_idx, mut param_hint)
			&& expected is Pointer {
			*expected.base_type
		} else {
			expected
		}
		if !checked_with_context {
			$if ownership ? {
				tc.ownership_check_node_with_expected_context_and_aggregate_consumption_mode(arg_id, arg_context_expected, tc.ownership_should_defer_call_arg_aggregate_consumption(node, info, i))
			} $else {
				tc.check_node_with_expected_context(arg_id, arg_context_expected)
			}
		}
		mut actual := builtin_void_type
		if has_dsl_scope {
			actual = tc.resolve_expr(arg_id, arg_context_expected)
			tc.pop_scope()
		} else {
			actual = tc.resolve_expr(arg_id, arg_context_expected)
		}
		actual = tc.wrapped_call_return_type(arg_id) or { actual }
		if actual is Void {
			callee := tc.a.child_node(&node, 0)
			if callee.kind == .ident && callee.value in ['print', 'println', 'eprint', 'eprintln']
				&& tc.errors.any(it.node == arg_id && it.msg.starts_with('invalid variable `')) {
				tc.record_error_at(.call_arg_mismatch, '`${callee.value}` can not print void expressions',
					id, node.pos)
				continue
			}
			if !tc.errors.any(it.node == arg_id && it.msg.contains('(used before declaration)'))
				&& !tc.expr_subtree_has_undefined_ident_error(arg_id)
				&& !tc.expr_subtree_has_no_value_error(arg_id) {
				argument_number := param_idx + 1 - (if info.has_receiver { 1 } else { 0 })
				tc.record_error(.call_arg_mismatch, '`${tc.source_text_for_node(arg_id)}` (no value) used as value in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id)
			}
			continue
		}
		if fn_param_is_voidptr_type(expected) && unalias_type(actual) is Struct
			&& !((tc.a.node(arg_id).kind == .ident
				&& tc.current_fn_param_is_mut_receiver(tc.a.node(arg_id).value))
				|| tc.expr_is_mut_struct_param(arg_id)) {
			tc.record_warning_at(.call_arg_mismatch, 'automatic ${unalias_type(actual).name()} referencing/dereferencing into voidptr is deprecated and will be removed soon; use `foo(&x)` instead of `foo(x)`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
		}
		// An untyped nil local retains Nil/voidptr until its call context is known.
		// It is compatible with pointer and interface parameters, just like an
		// inline `unsafe { nil }`.
		if (unalias_type(expected) is Pointer || cast_target_interface(expected) != none)
			&& (unalias_type(actual) is Nil || tc.immutable_local_is_unsafe_nil(arg_id)) {
			continue
		}
		if (param_is_mut || unalias_type(expected) is Pointer)
			&& !tc.check_sum_reference_argument(arg_id, actual, expected) {
			continue
		}
		expected_value := unalias_type(expected)
		actual_value := unalias_type(actual)
		clean_expected_for_interface := if expected_value is OptionType && actual_value is Pointer
			&& unalias_type(actual_value.base_type) !is Pointer
			&& unalias_type(actual_value.base_type) !is Interface {
			unalias_type(expected_value.base_type)
		} else {
			expected_value
		}
		if clean_expected_for_interface is Interface && unalias_type(actual) !is Interface
			&& tc.private_type_declaration(clean_expected_for_interface.source_type_id()) != none {
			actual_name := tc.diagnostic_expr_type_name(arg_id, actual)
			expected_name := tc.diagnostic_type_name(clean_expected_for_interface)
			tc.record_error_at(.call_arg_mismatch, '`${actual_name}` cannot implement private interface `${expected_name}` of other module', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			continue
		}
		if clean_expected_for_interface is Interface && unalias_type(actual) is FnType {
			tc.record_error_at(.call_arg_mismatch, 'cannot implement interface `${clean_expected_for_interface.name()}` using function', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			continue
		}
		mut compatible_interface_value_arg := false
		mut mutable_interface_impl_arg := false
		if expected_interface := cast_target_interface(clean_expected_for_interface) {
			allow_mut_receiver := param_is_mut && mut_arg_node.is_mut
			// A raw pointer is an explicit escape hatch for interface reference
			// parameters; it does not describe a concrete interface implementer.
			if !fn_param_is_voidptr_type(actual) {
				mut interface_actual := actual
				if actual_value is Pointer
					&& !(actual is Alias && tc.type_implements_interface(actual, expected_interface)) {
					interface_actual = actual_value.base_type
				}
				if tc.record_interface_implementation_error_with_mut_receiver(.call_arg_mismatch,
					interface_actual, expected_interface, arg_id, tc.call_argument_diagnostic_pos(arg_id),
					allow_mut_receiver) {
					continue
				}
				if tc.warn_about_allocs {
					tc.warn_implicit_interface_conversion(arg_id, actual, expected)
				}
			}
			// A concrete value passed explicitly as `mut` to a mutable interface
			// parameter is boxed as an interface reference by codegen. Its source
			// pointer depth therefore does not have to match `&Interface` directly.
			compatible_interface_value_arg = clean_expected_for_interface is Interface
				|| allow_mut_receiver
			mutable_interface_impl_arg = allow_mut_receiver
		}
		argument_number := param_idx + 1 - (if info.has_receiver {
			1
		} else {
			0
		})
		if expected_value is FnType && actual_value is FnType
			&& generic_callback_array_return_mismatch(actual_value, expected_value) {
			mut expected_display := call_argument_type_name(expected)
			if param_texts := tc.fn_param_type_texts.type_ids(info.name) {
				if param_idx < param_texts.len
					&& flat.source_type_syntax(param_texts[param_idx]).function_closed() {
					expected_display = flat.source_type_name(tc.diagnostic_fn_type_id(param_texts[param_idx]))
				}
			}
			tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual)}` as `${expected_display}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			continue
		}
		if info.name.starts_with('C.') && expected_value is ArrayFixed
			&& (actual_value is Pointer || actual_value is Nil) {
			// C adjusts fixed-array parameters to element pointers. The V array
			// length does not change that ABI, but typed pointees must still match.
			if actual_value is Nil {
				continue
			}
			pointer := actual_value as Pointer
			if unalias_type(pointer.base_type) is Void
				|| tc.c_type(pointer.base_type) == tc.c_type(tc.c_fixed_array_pointee_storage_type(expected_value.elem_type)) {
				continue
			}
			tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual)}` as `${call_argument_type_name(expected)}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			continue
		}
		// IError stringification is valid in interpolation/printing, but an error
		// constructor takes a real string and cannot embed an IError in its message.
		if info.name in ['error', 'error_with_code'] && param_idx == 0
			&& unalias_type(expected) is String && is_ierror_type(actual) {
			if info.name == 'error' {
				tc.record_warning_at(.call_arg_mismatch, '`error(err)` can be shortened to just `err`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			}
			tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual)}` as `string` in argument 1 to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			continue
		}
		if expected_display := tc.bare_generic_fntype_call_param_display(info.name, param_idx) {
			if unalias_type(actual) is FnType {
				actual_display := call_argument_type_name(actual)
				if actual_display != expected_display {
					tc.record_error_at(.call_arg_mismatch, 'cannot use `${actual_display}` as `${expected_display}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
					continue
				}
			}
		}
		if fn_param_is_voidptr_type(expected) && tc.a.node(arg_id).kind == .string_literal
			&& tc.a.node(arg_id).value == '__v3_comptime_new'
			&& tc.a.node(arg_id).children_count == 1 {
			continue
		}
		is_c_string_literal := (tc.a.node(arg_id).kind == .char_literal
			&& tc.a.node(arg_id).value.starts_with('c:') && unalias_type(actual) is Pointer)
			|| tc.raw_string_literal_pointer_compatible(arg_id, expected)
		if fn_param_is_voidptr_type(expected) && !is_c_string_literal
			&& !info.name.ends_with('Channel.push')
			&& tc.a.node(arg_id).kind in [.int_literal, .float_literal, .bool_literal, .char_literal,
				.string_literal, .string_interp] {
			if tc.is_zero_literal(arg_id) {
				continue
			}
			tc.record_error_at(.call_arg_mismatch, 'expression cannot be passed as `voidptr`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			return
		}
		if negative_unsigned_literal {
			tc.record_error_at(.call_arg_mismatch, 'cannot use literal signed integer as `${call_argument_type_name(expected)}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			continue
		}
		if expected is Pointer
			&& channel_method != .try_push
			&& tc.a.node(arg_id).kind in [.int_literal, .float_literal, .bool_literal, .char_literal,
				.string_literal, .string_interp] {
			mut raw_reference_name_id := u32(0)
			if !info.has_receiver {
				if raw_params_source_ids := tc.fn_param_type_texts.type_ids(info.name) {
					if param_idx < raw_params_source_ids.len && (raw_params_source_ids[param_idx]) != 0 {
						raw_reference_name_id = raw_params_source_ids[param_idx]
					}
				}
			}
			reference_name_id := if raw_reference_name_id != 0 {
				raw_reference_name_id
			} else {
				tc.type_name(expected)
			}
			c_string_literal := (tc.a.node(arg_id).kind == .char_literal
				&& tc.a.node(arg_id).value.starts_with('c:') && actual is Pointer)
				|| tc.raw_string_literal_pointer_compatible(arg_id, expected)
			if !info.name.starts_with('C.') && !c_string_literal
				&& reference_name_id !in [flat.source_type_voidptr, flat.source_type_byteptr,
					flat.source_type_charptr] {
				reference_name := if raw_reference_name_id != 0 {
					flat.source_type_name(raw_reference_name_id)
				} else {
					call_argument_type_name(expected)
				}
				tc.record_error_at(.call_arg_mismatch, 'literal argument cannot be passed as reference parameter `${reference_name}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
				continue
			}
		}
		if !info.name.starts_with('C.')
			&& tc.record_null_constant_reference_error(.call_arg_mismatch, arg_id, expected) {
			continue
		}
		// Float arithmetic also fits a nested alias of its base float type,
		// just as it fits a direct alias.
		if call_arg_numeric_type(expected) && call_arg_numeric_type(actual) && actual.source_type_id() != expected.source_type_id() && !(actual.source_type_id() in [
			flat.source_type_int,
			flat.source_type_i32,
		] && expected.source_type_id() in [flat.source_type_int, flat.source_type_i32]) && !call_arg_implicit_numeric_widening(actual, expected) && !call_arg_byte_rune_compatible(actual, expected) && tc.integer_literal_source(arg_id) == none && tc.a.node(arg_id).kind !in [
			.float_literal,
			.char_literal,
		] && !(expected is Alias && (actual.source_type_id() == expected.base_type.source_type_id()
			|| (actual.is_float()
				&& actual.source_type_id() == unalias_type(expected).source_type_id()))) && !(actual is Alias
			&& actual.base_type.source_type_id() == expected.source_type_id())
			&& !implicit_integer_to_float_compatible(actual, expected)
			&& !tc.c_call_arg_compatible(info.name, arg_id, expected, actual)
			&& !tc.translated_numeric_expr_compatible(arg_id, actual, expected)
			&& (tc.mut_param_expr_base(arg_id, actual) or {
				actual
			}).source_type_id() != expected.source_type_id() {
			if info.name.all_after_last('.') == 'int_str' && unalias_type(actual).is_integer()
				&& unalias_type(expected).is_integer() {
				continue
			}
			if channel_method == .try_pop && param_idx == 1 {
				tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual)}` as argument for `try_pop` (`${call_argument_type_name(expected)}` expected)', arg_id, tc.call_argument_diagnostic_pos(arg_id))
				continue
			}
			tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual)}` as `${call_argument_type_name(expected)}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			continue
		}
		arg_node := tc.a.node(arg_id)
		pointer_check_actual := if arg_node.is_mut && arg_node.kind == .ident {
			if expected is Pointer && (tc.type_compatible(actual, expected.base_type)
				|| (!requires_mut_pointer_slot && tc.type_compatible(actual, expected)
					&& (tc.expr_has_interface_smartcast_reference(arg_id)
						|| tc.expr_has_explicit_interface_smartcast_reference(arg_id)))) {
				// A narrowed interface supplies its object pointer to `mut value T`.
				// Explicit `mut value &T` still needs the declared pointer slot.
				actual
			} else {
				tc.cur_scope.lookup_id(arg_node.name_id()) or { actual }
			}
		} else {
			actual
		}
		actual_pointer_depth, actual_pointer_base :=
			type_pointer_depth_and_base(pointer_check_actual)
		expected_pointer_depth, expected_pointer_base := type_pointer_depth_and_base(expected)
		// An unresolved element type still requires an array. Inspect the pointee
		// as well for `mut []T`, preserving fixed-array conversion and unknown values.
		if expected_pointer_base is Array && type_contains_unknown(expected_pointer_base.elem_type)
			&& actual_pointer_base !is Array && actual_pointer_base !is ArrayFixed
			&& actual_pointer_base !is Unknown {
			expected_name := if param := tc.visible_call_param_hinted(info, param_idx, mut param_hint) {
				param.typ_text()
			} else {
				call_argument_type_name(expected)
			}
			tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual)}` as `${expected_name}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			continue
		}
		spawn_rvalue_address := expected_pointer_depth == actual_pointer_depth + 1
			&& tc.call_is_direct_spawn_child(id)
		mut pointer_value_arg := tc.pointer_value_compatible(actual, expected)
		if base := tc.mut_param_expr_base(arg_id, actual) {
			pointer_value_arg = pointer_value_arg || tc.type_compatible(base, expected)
				|| tc.pointer_value_compatible(base, expected)
		}
		explicit_address_depth_mismatch := !info.name.starts_with('C.')
			&& arg_node.kind == .prefix && arg_node.op == .amp
			&& actual_pointer_depth > expected_pointer_depth
			&& !(arg_node.is_mut && requires_mut_pointer_slot
				&& tc.mut_pointer_slot_arg_compatible(pointer_check_actual, expected_pointer_slot))
			&& !(arg_node.is_mut
				&& tc.mut_optional_pointer_arg_compatible(pointer_check_actual, expected))
			&& !type_contains_unknown(expected)
			&& expected.source_type_id() !in [flat.source_type_voidptr, flat.source_type_byteptr,
				flat.source_type_charptr]
			&& !tc.call_arg_is_callee_receiver(node, arg_id)
			&& !tc.call_arg_is_lowered_method_receiver(node, info, param_idx, expected)
		optional_pointer_arg := tc.optional_pointer_expr_compatible(arg_id, pointer_check_actual,
			expected)
		translated_array_arg := tc.translated_fixed_array_pointer_compatible(arg_id, actual, expected)
		pointer_depth_mismatch := !compatible_interface_value_arg && !optional_pointer_arg
			&& !translated_array_arg
			&& (explicit_address_depth_mismatch
				|| (actual_pointer_depth != expected_pointer_depth
					&& expected.source_type_id() !in [flat.source_type_voidptr,
						flat.source_type_byteptr, flat.source_type_charptr]
					&& !fn_param_is_voidptr_type(expected) && !(arg_node.is_mut
					&& tc.mut_pointer_slot_arg_compatible(pointer_check_actual, expected_pointer_slot))
					&& !tc.fn_voidptr_expr_compatible(pointer_check_actual, expected)
					&& !(info.name.starts_with('C.') && tc.is_zero_literal(arg_id))
					&& !(info.name.starts_with('C.') && fn_param_is_voidptr_type(pointer_check_actual))
					&& !tc.implicit_ref_arg_compatible(arg_id, pointer_check_actual, expected)
					&& !(actual_pointer_depth == expected_pointer_depth + 1
						&& tc.receiver_compatible(pointer_check_actual, expected))
					&& !type_contains_unknown(pointer_check_actual) && !type_contains_unknown(expected)
					&& !tc.call_arg_is_callee_receiver(node, arg_id)
					&& !tc.call_arg_is_lowered_method_receiver(node, info, param_idx, expected)
					&& !(arg_node.is_mut && expected is Pointer
						&& tc.type_compatible(actual, expected.base_type))
					&& !(arg_node.is_mut
						&& tc.mut_optional_pointer_arg_compatible(pointer_check_actual, expected))
					&& !pointer_value_arg
					&& !(info.name.starts_with('C.')
						&& c_pointer_to_voidptr_arg_compatible(pointer_check_actual, expected))))
		pointer_array_mismatch := actual_pointer_depth > 0 && expected_pointer_depth > 0
			&& unalias_type(actual_pointer_base) is Array
			&& unalias_type(expected_pointer_base) is Array
			&& actual_pointer_base.source_type_id() != expected_pointer_base.source_type_id() && !pointer_value_arg
		// A `mut` or `shared` argument is the caller's own container, so unlike a value
		// argument it is never converted: a `[]Item` cannot stand for a `mut []Named`.
		mut_container_mismatch := ((arg_node.is_mut && param_is_mut)
			|| call_param_is_shared(info, param_idx))
			&& tc.mut_arg_container_layouts_differ(actual, expected)
		// A number behind a pointer is read in place, never converted, also when the
		// argument is referenced implicitly or passed as `mut`: neither a `&u8` nor a
		// `u8` can stand for a `&u64` (pointee_number_storage_differs).
		// C calls check concrete numeric storage too. Class 1 denotes platform-sized
		// integers, whose legacy C ABI conversions remain handled at the call boundary.
		check_number_pointee := !info.name.starts_with('C.')
			|| (actual_pointer_depth > 0 && number_storage_class(actual_pointer_base) > 1
				&& number_storage_class(expected_pointer_base) > 1)
		pointee_number_mismatch := expected_pointer_depth > 0 && check_number_pointee
			&& tc.pointee_number_storage_checked()
			&& pointee_number_storage_differs(actual_pointer_base, expected_pointer_base)
		if pointer_depth_mismatch || pointer_array_mismatch || mut_container_mismatch
			|| pointee_number_mismatch {
			actual_name := tc.diagnostic_expr_type_name(arg_id, actual)
			actual_display := if mut_arg_node.is_mut && param_is_mut && actual !is Pointer {
				'&${actual_name}'
			} else {
				actual_name
			}
			expected_display := call_argument_type_name(expected)
			tc.record_error_at(.call_arg_mismatch, 'cannot use `${actual_display}` as `${expected_display}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			continue
		}
		if expected_value is OptionType && actual is Pointer
			&& unalias_type(expected_value.base_type) !is Pointer && !compatible_interface_value_arg {
			tc.record_error_at(.call_arg_mismatch, 'cannot use `&${actual.base_type.name()}` as `?${expected_value.base_type.name()}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			continue
		}
		if tc.addressed_bare_generic_value_mismatch(arg_id, actual, expected) {
			tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${expected.name()}`', id)
			continue
		}
		if enum_from_input_param(expected) && !enum_from_input_arg_compatible(actual) {
			tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected string or integer', id)
			continue
		}
		param_is_shared := call_param_is_shared(info, param_idx)
		if param_is_shared && !tc.expr_is_shared_arg(arg_id) {
			if tc.should_diagnose(id) {
				tc.record_error(.call_arg_mismatch, 'cannot use non-shared `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `shared ${expected.name()}`', id)
			}
			continue
		}
		callee_is_fn_literal := node.children_count > 0
			&& tc.a.child_node(&node, 0).kind in [.fn_literal, .lambda_expr]
		if !param_is_shared && tc.expr_is_explicit_shared_arg(arg_id) && !callee_is_fn_literal {
			if tc.should_diagnose(id) {
				tc.record_error(.call_arg_mismatch, 'cannot use explicit shared argument `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${expected.name()}`', id)
			}
			continue
		}
		if channel_method == .try_pop && info.has_receiver
			&& param_idx == 1 && mut_arg_node.is_mut
			&& !tc.chan_try_pop_destination_is_valid(arg_id, actual, expected) {
			if tc.should_diagnose(id) {
				tc.record_error(.call_arg_mismatch, 'channel try_pop destination must be a mutable lvalue or pointer', id)
			}
			continue
		}
		if info.name.starts_with('C.') && unalias_type(expected).is_integer()
			&& tc.c_literal_arg(arg_id) && !tc.c_scalar_byte_literal_arg(arg_id) {
			tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${expected.name()}`', id)
			continue
		}
		if !mutable_interface_impl_arg && !tc.expr_receiver_compatible(arg_id, actual, expected)
			&& !tc.expr_compatible(arg_id, actual, expected)
			&& !translated_array_arg
			&& !tc.pointer_value_compatible(actual, expected)
			&& !(info.name.starts_with('C.')
				&& c_pointer_to_voidptr_arg_compatible(actual, expected)) {
			if (tc.call_arg_is_callee_receiver(node, arg_id)
				|| tc.call_arg_is_lowered_method_receiver(node, info, param_idx, expected))
				&& tc.method_receiver_compatible(actual, expected, info.name) {
				continue
			}
			if tc.a.nodes[int(arg_id)].is_mut
				&& tc.mut_optional_pointer_arg_compatible(actual, expected) {
				continue
			}
			if tc.a.nodes[int(arg_id)].is_mut && expected is Pointer
				&& tc.type_compatible(actual, expected.base_type) {
				continue
			}
			if tc.a.nodes[int(arg_id)].is_mut && requires_mut_pointer_slot
				&& tc.mut_pointer_slot_arg_compatible(actual, expected_pointer_slot) {
				continue
			}
			if base := tc.mut_param_expr_base(arg_id, actual) {
				if tc.type_compatible(base, expected)
					|| tc.pointer_value_compatible(actual, expected) {
					continue
				}
			}
			if tc.receiver_compatible(actual, expected) {
				continue
			}
			// Like V1, a function call may pass a struct (or a reference to one) where
			// one of its embedded structs is expected; cgen passes the embedded field.
			if !info.has_receiver && tc.call_arg_embeds_expected(actual, expected) {
				continue
			}
			if spawn_rvalue_address {
				continue
			}
			call_name := if info.name.len > 0 { info.name } else { tc.call_display_name(node) }
			if tc.c_call_arg_compatible(call_name, arg_id, expected, actual) {
				continue
			}
			if expected is Pointer && tc.expr_tail_is_nil(arg_id) {
				continue
			}
			if tc.explicit_address_arg_compatible(arg_id, actual, expected) {
				continue
			}
			if tc.explicit_mut_pointer_arg_compatible(arg_id, expected) {
				continue
			}
			if param_is_shared && tc.shared_arg_pointer_compatible(actual, expected) {
				continue
			}
			if free_array_arg_compatible(info.name, param_idx, expected, actual) {
				continue
			}
			if actual is Alias && tc.type_compatible(actual.base_type, expected) {
				continue
			}
			if voidptr_arg_compatible(expected, actual) {
				continue
			}
			// A `voidptr`/`&void` argument is accepted where a function-pointer type
			// is expected (e.g. a `map[string]EasingFN` whose first literal element is
			// `voidptr(fn)`, making the map value type `voidptr`). voidptr and function
			// pointers are interchangeable in C; matches v1.
			if is_fn_pointer_type(expected) && fn_param_is_voidptr_type(actual) {
				continue
			}
			if !info.name.starts_with('C.') && fn_param_is_voidptr_type(expected)
				&& tc.expr_can_take_address(arg_id) {
				continue
			}
			if fn_param_is_voidptr_type(expected) && info.name.ends_with('Channel.push') {
				continue
			}
			if tc.array_insert_prepend_many_arg_compatible(node, info, param_idx, actual) {
				continue
			}
			if tc.array_dsl_fn_arg_compatible(node, info, param_idx, actual) {
				continue
			}
			if tc.is_os_args_contains_call(node) && param_idx == 1 && actual is String {
				continue
			}
			if actual is OptionType && expected !is OptionType {
				tc.record_error_at(.call_arg_mismatch, 'cannot use `?${actual.base_type.name()}` as `${expected.name()}`, it must be unwrapped first in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
				continue
			}
			actual_display := tc.diagnostic_expr_type_name(arg_id, actual)
			expected_display := call_argument_type_name(expected)
			message := if tc.is_js_backend && expected_display == 'JS.Number' {
				'cannot use `${actual_display}` as `JS.Number` without an explicit cast (e.g. `JS.Number(value)`)'
			} else {
				'cannot use `${actual_display}` as `${expected_display}` in argument ${argument_number} to `${tc.call_argument_target_name(node, info)}`'
			}
			if unalias_type(expected) is FnType && unalias_type(actual) is FnType {
				expected_alias_id := if expected is Alias {
					expected.source_type_id()
				} else {
					u32(0)
				}
				details := tc.fn_assignment_mismatch_details(flat.source_type_id(expected_display),
					expected_alias_id, flat.source_type_id(actual_display), arg_id)
				if details.len > 0 {
					tc.record_error_with_details_at(.call_arg_mismatch, message, arg_id, tc.call_argument_diagnostic_pos(arg_id), details)
					continue
				}
			}
			tc.record_error_at(.call_arg_mismatch, message, arg_id, tc.call_argument_diagnostic_pos(arg_id))
		}
	}
	for arg_id in pointer_slot_call_args {
		tc.invalidate_pointer_binding_alias_after_mut_call(arg_id)
	}
}

@[inline]
fn (mut tc TypeChecker) call_info_with_inferred_receiver(node flat.Node, info CallInfo) CallInfo {
	if info.has_receiver || info.params.len == 0 || node.children_count == 0 {
		return info
	}
	return tc.infer_call_info_receiver(node, info)
}

fn (mut tc TypeChecker) infer_call_info_receiver(node flat.Node, info CallInfo) CallInfo {
	mut callee_id := tc.a.child(&node, 0)
	mut callee := tc.a.child_node(&node, 0)
	if callee.kind == .index && callee.children_count > 0 {
		callee_id = tc.a.child(callee, 0)
		callee = tc.a.child_node(callee, 0)
		// `recv.fns[i](...)` indexes a field that holds functions, unlike the generic
		// method call `recv.method[T](...)`, so `recv` is not a receiver.
		if callee.kind == .selector && tc.selector_declared_value_type_at(callee_id, *callee) != none {
			return info
		}
	}
	if callee.kind == .ident && info.name.contains('.') && node.children_count > 1 {
		receiver_type := unwrap_pointer(info.params[0])
		owner_id := flat.source_type_id(owner_name_view(info.name))
		receiver_name_id := receiver_type.source_type_id()
		if owner_id == receiver_name_id || call_owner_has_qualified_suffix_id(owner_id, receiver_name_id)
			|| call_owner_has_qualified_suffix_id(receiver_name_id, owner_id) {
			return CallInfo{
				...info
				has_receiver: true
				arg_offset:   info.arg_offset + 1
			}
		}
	}
	if callee.kind != .selector || callee.children_count == 0 {
		return info
	}
	declared_value_type := tc.selector_declared_value_type_at(callee_id, *callee) or {
		builtin_void_type
	}
	if fn_type_from_type(declared_value_type) != none
		|| wrapped_fn_type_from_type(declared_value_type) != none {
		return info
	}
	receiver_id := tc.a.child(callee, 0)
	actual := unalias_and_unwrap_pointer_type(tc.resolve_type(receiver_id))
	expected := unalias_and_unwrap_pointer_type(info.params[0])
	if actual is Unknown || actual is Void
		|| flat.source_type_syntax(actual.source_type_id()).unqualified() !=
			flat.source_type_syntax(expected.source_type_id()).unqualified() {
		return info
	}
	return CallInfo{
		...info
		has_receiver: true
	}
}

fn (tc &TypeChecker) collapsed_field_expr_compatible(id flat.NodeId, actual &Type, expected &Type) bool {
	// Compatibility is directional: the supplied value (`actual`) must be assignable to
	// the field (`expected`). The reverse `type_compatible(expected, actual)` wrongly
	// accepted e.g. a sum `Foo | Bar` for a concrete `Foo` field (because `Foo` converts
	// to the sum), letting an invalid assignment reach C generation. Keep only the
	// directional check plus the targeted callback/pointer/voidptr exceptions.
	return tc.expr_compatible(id, actual, expected)
		|| tc.nil_interface_field_expr_compatible(id, expected)
		|| tc.pointer_value_compatible(actual, expected)
		|| tc.method_value_matches_voidptr_callback(id, actual, expected)
		|| tc.fn_callback_adapter_compatible(actual, expected)
		|| voidptr_arg_compatible(expected, actual)
		|| (fn_param_is_voidptr_type(expected) && tc.expr_can_take_address(id))
}

fn (tc &TypeChecker) nil_interface_field_expr_compatible(id flat.NodeId, expected Type) bool {
	// Interface fields can be explicitly zeroed with unsafe nil, unlike ordinary
	// non-pointer fields. A voidptr value still needs to implement the interface.
	return unalias_type(expected) is Interface
		&& (tc.expr_is_unsafe_nil(id)
			|| (tc.expr_tail_is_nil(id) && tc.expr_is_inside_unsafe_block(id)))
}

fn (tc &TypeChecker) call_is_direct_spawn_child(id flat.NodeId) bool {
	parent_id := tc.direct_parent_id(id)
	return tc.valid_node_id(parent_id) && tc.a.node(parent_id).kind == .spawn_expr
}

fn (tc &TypeChecker) immutable_local_is_unsafe_nil(id flat.NodeId) bool {
	mut value_id := id
	mut value := tc.a.node(value_id)
	for value.kind in [.paren, .expr_stmt] && value.children_count > 0 {
		value_id = tc.a.child(value, 0)
		value = tc.a.node(value_id)
	}
	if value.kind != .ident || tc.ident_is_mutable_lvalue(value.value) {
		return false
	}
	rhs_id := tc.local_decl_rhs_before(value.value, value_id) or { return false }
	return tc.expr_is_unsafe_nil(rhs_id)
}

fn (tc &TypeChecker) collapsed_field_diagnostic_type(field_name string, target &Type, expected &Type) string {
	if param_struct := struct_type_from_type(unwrap_pointer(target)) {
		if expected_id, _ := tc.struct_field_diagnostic_fn_type(param_struct.source_type_id(), field_name, 0) {
			expected_text := flat.source_type_name(expected_id)
			semantic_text := call_argument_type_name(expected)
			imports := tc.current_file_import_info()
			if !isnil(imports) {
				mut qualified_text := expected_text
				for alias, module_path in imports.imports {
					prefix := '${module_path}.'
					mut cursor := 0
					for cursor < semantic_text.len {
						relative := semantic_text[cursor..].index(prefix) or { break }
						type_start := cursor + relative + prefix.len
						mut type_end := type_start
						for type_end < semantic_text.len && (semantic_text[type_end].is_alnum()
							|| semantic_text[type_end] == `_`) {
							type_end++
						}
						if type_end > type_start {
							type_name := semantic_text[type_start..type_end]
							qualified_text = qualified_text.replace(type_name, '${alias}.${type_name}')
						}
						cursor = type_end
					}
				}
				if qualified_text != expected_text {
					return qualified_text
				}
			}
			return expected_text
		}
	}
	if display_id := tc.diagnostic_fntype_alias_display(expected) {
		return flat.source_type_name(display_id)
	}
	return expected.name()
}

// diagnostic_fntype_alias_display is the displayed function type of a function
// alias, with the type arguments of a generic alias substituted.
fn (tc &TypeChecker) diagnostic_fntype_alias_display(typ &Type) ?u32 {
	alias := if typ is Alias {
		typ
	} else {
		return none
	}
	syntax := flat.source_type_syntax(alias.source_type_id())
	lookup_id := if syntax.application_valid() {
		syntax.application_base()
	} else {
		alias.source_type_id()
	}
	raw_id := tc.canonical_fn_alias_type_text_id(lookup_id) or { return none }
	if !syntax.application_valid() {
		return tc.diagnostic_fn_type_id(raw_id)
	}
	params := tc.type_alias_generic_params[lookup_id] or {
		tc.type_alias_generic_params[tc.qualify_type_name(lookup_id)] or { return none }
	}
	if params.len != syntax.application_args().len {
		return tc.diagnostic_fn_type_id(raw_id)
	}
	return tc.diagnostic_fn_type_id(subst_generic_text(raw_id, syntax.application_args(), params))
}

fn (tc &TypeChecker) bare_generic_fntype_call_param_display(fn_name string, param_idx int) ?string {
	param_texts := tc.fn_param_type_texts.type_ids(fn_name) or { return none }
	if param_idx < 0 || param_idx >= param_texts.len {
		return none
	}
	name_id := tc.bare_generic_decl_type_name_id(param_texts[param_idx]) or { return none }
	qualified := tc.qualify_type_name(name_id)
	params := tc.type_alias_generic_params[name_id] or {
		tc.type_alias_generic_params[qualified] or { return none }
	}
	if params.len == 0 {
		return none
	}
	raw_id := tc.source_fn_alias_type_text_id(name_id) or { return none }
	if unalias_type(tc.parse_type(name_id)) is FnType {
		return flat.source_type_name(tc.diagnostic_fn_type_id(raw_id))
	}
	return none
}

fn call_argument_type_name(typ &Type) string {
	if typ is Alias {
		clean := unalias_type(typ)
		if clean is FnType {
			return Type(clean).name().replace('fn(', 'fn (').replace(' !void', ' !').replace(' ?void', ' ?')
		}
	}
	return typ.name().replace('fn(', 'fn (')
}

fn (tc &TypeChecker) call_arg_is_callee_receiver(node flat.Node, arg_id flat.NodeId) bool {
	if node.children_count == 0 || !tc.valid_node_id(arg_id) {
		return false
	}
	mut callee := tc.a.child_node(&node, 0)
	if callee.kind == .index && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	receiver_id := tc.a.child(callee, 0)
	if receiver_id == arg_id {
		return true
	}
	receiver := tc.a.node(receiver_id)
	arg := tc.a.node(arg_id)
	return receiver.pos.is_valid() && arg.pos.is_valid() && receiver.pos.id == arg.pos.id
		&& receiver.pos.offset == arg.pos.offset && receiver.pos.end == arg.pos.end
}

// call_owner_has_qualified_suffix_id compares exact raw `.suffix` components.
@[inline]
fn call_owner_has_qualified_suffix_id(name_id u32, suffix_id u32) bool {
	return flat.source_type_shape(name_id).has(.dotted)
		&& suffix_id in flat.source_type_syntax(name_id).qualifier_suffixes()
}

fn (tc &TypeChecker) call_arg_is_lowered_method_receiver(node flat.Node, info CallInfo, param_idx int, expected &Type) bool {
	if param_idx != 0 || node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .ident || !info.name.contains('.') {
		return false
	}
	receiver_type := unwrap_pointer(expected)
	owner_id := flat.source_type_id(owner_name_view(info.name))
	receiver_name_id := receiver_type.source_type_id()
	return owner_id == receiver_name_id || call_owner_has_qualified_suffix_id(owner_id, receiver_name_id)
		|| call_owner_has_qualified_suffix_id(receiver_name_id, owner_id)
}

fn (tc &TypeChecker) current_variadic_param_elem_name(id flat.NodeId) ?u32 {
	if !tc.valid_node_id(id) || tc.fn_context.node_id < 0 || tc.fn_context.node_id >= tc.a.nodes.len {
		return none
	}
	arg := tc.a.node(id)
	if arg.kind != .ident {
		return none
	}
	fn_node := tc.a.nodes[tc.fn_context.node_id]
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(&fn_node, i)
		if param.kind != .param {
			break
		}
		if param.value == arg.value && flat.source_type_shape(param.typ).has(.variadic) {
			return flat.source_type_syntax(param.typ).dots_base()
		}
	}
	return none
}

fn (tc &TypeChecker) call_argument_target_name(node flat.Node, info CallInfo) string {
	if info.name.len > 0 {
		if info.name in ['map.delete', 'map__delete'] {
			return 'Map.delete'
		}
		if node.children_count > 0 {
			mut callee := tc.a.node(tc.a.child(&node, 0))
			if callee.kind == .index && callee.children_count > 0 {
				callee = tc.a.child_node(callee, 0)
			}
			if callee.kind == .selector && callee.children_count > 0 {
				receiver_id := tc.a.child(callee, 0)
				receiver := tc.a.node(receiver_id)
				// A method declared on an alias keeps that nominal owner after specialization.
				if receiver.kind == .ident && tc.binding_is_strings_builder(receiver.value) {
					return info.name.replace('fn(', 'fn (')
				}
				if owner_id := flat.source_type_existing_id(info.name.all_before_last('.')) {
					if owner_id in tc.type_aliases.ids {
						return info.name.replace('fn(', 'fn (')
					}
				}
				receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(receiver_id))
				if flat.source_type_shape(receiver_type.source_type_id()).has(.bracketed) && !type_contains_unknown(receiver_type) {
					return '${receiver_type.name()}.${callee.value}'.replace('fn(', 'fn (')
				}
			}
			if callee.kind == .selector && callee.children_count > 0 && info.name.count('.') == 1 {
				base := tc.a.child_node(callee, 0)
				if base.kind == .ident && tc.ident_resolves_to_value(base.value)
					&& (callee.value in tc.fn_ret_types
						|| tc.qualify_fn_name(callee.value) in tc.fn_ret_types) {
					return callee.value
				}
			}
		}
		return info.name.replace('fn(', 'fn (')
	}
	if node.children_count == 0 {
		return tc.call_display_name(node)
	}
	callee := tc.a.node(tc.a.child(&node, 0))
	if callee.kind in [.fn_literal, .lambda_expr] {
		return 'anon'
	}
	if callee.kind == .selector && callee.children_count > 0 {
		base_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(callee, 0)))
		if base_type is Struct || base_type is Interface {
			return '${base_type.name()}.${callee.value}'
		}
	}
	return tc.call_display_name(node)
}

fn (tc &TypeChecker) call_argument_diagnostic_pos(id flat.NodeId) token.Pos {
	node := tc.a.node(id)
	mut unsafe_expr := *node
	for unsafe_expr.kind in [.paren, .expr_stmt] && unsafe_expr.children_count > 0 {
		unsafe_expr = *tc.a.child_node(&unsafe_expr, 0)
	}
	if unsafe_expr.kind == .block && unsafe_expr.value == 'unsafe' {
		return token.new_span(node.pos.id, node.pos.offset, int_max(node.pos.end, unsafe_expr.pos.end) + 1)
	}
	if node.kind != .cast_expr || node.children_count == 0 {
		return node.pos
	}
	child := tc.a.child_node(node, 0)
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	child_start := int_min(int_max(child.pos.offset, 0), source.len)
	value := node.value_text()
	search_start := int_max(0, child_start - value.len - 2)
	if relative := source[search_start..child_start].last_index('${value}(') {
		start := search_start + relative
		mut end := int_min(source.len, int_max(child.pos.end, child_start))
		for end < source.len && source[end] in [` `, `\t`] {
			end++
		}
		if end < source.len && source[end] == `)` {
			end++
		}
		return token.new_span(node.pos.id, start, end)
	}
	return node.pos
}

fn (tc &TypeChecker) surplus_call_args_pos(node flat.Node, expected_count int) token.Pos {
	first_surplus_child := 1 + expected_count
	if first_surplus_child < 1 || first_surplus_child >= node.children_count {
		return node.pos
	}
	first_id := tc.call_arg_value(tc.a.child(&node, first_surplus_child))
	if spread_id := tc.spread_arg_value(first_id) {
		spread := tc.a.node(spread_id)
		return token.new_span(spread.pos.id, int_max(0, spread.pos.offset - 3), spread.pos.end)
	}
	last_id := tc.call_arg_value(tc.a.child(&node, node.children_count - 1))
	if !tc.valid_node_id(first_id) || !tc.valid_node_id(last_id) {
		return node.pos
	}
	first := tc.a.nodes[int(first_id)]
	last := tc.a.nodes[int(last_id)]
	if first.pos.id != last.pos.id {
		return first.pos
	}
	return token.new_span(first.pos.id, first.pos.offset, last.pos.end)
}

fn (tc &TypeChecker) call_count_mismatch_details(node flat.Node, info CallInfo) []string {
	mut actual_names := []string{}
	for i in 1 + info.arg_offset .. node.children_count {
		arg_id := tc.call_arg_value(tc.a.child(&node, i))
		if spread_id := tc.spread_arg_value(arg_id) {
			actual := tc.resolve_type(spread_id)
			if actual is Unknown || actual is Void {
				actual_names << 'void'
				continue
			}
		}
		actual := tc.resolve_type(arg_id)
		actual_names << tc.diagnostic_expr_type_name(arg_id, actual)
	}
	mut expected_names := []string{}
	if source_ids := tc.source_call_param_type_ids(info.name) {
		param_start := if info.has_receiver && source_ids.len == info.params.len { 1 } else { 0 }
		source_end := if info.is_variadic && source_ids.len > 0 {
			source_ids.len - 1
		} else {
			source_ids.len
		}
		for i in param_start .. source_end {
			source_id := source_ids[i]
			source_name := flat.source_type_name(source_id)
			source_type := if i < info.params.len {
				unalias_type(info.params[i])
			} else {
				unalias_type(tc.parse_type(source_id))
			}
			source_is_interface := source_type is Interface || source_id in tc.interface_names
				|| tc.qualify_type_name(source_id) in tc.interface_names
				|| tc.interface_names.keys().any(flat.source_type_syntax(it).unqualified() == source_id)
			if source_is_interface && !flat.source_type_shape(source_id).has(.dotted) {
				raw_mod_name := tc.fn_type_modules[info.name] or {
					if info.name.contains('.') {
						info.name.all_before_last('.')
					} else {
						tc.cur_module
					}
				}
				mod_name := if raw_mod_name.len > 0 { raw_mod_name } else { 'main' }
				expected_names << '${mod_name}.${source_name}'
			} else {
				expected_names << source_name
			}
		}
	} else {
		param_start := if info.has_receiver { 1 } else { 0 }
		param_end := if info.is_variadic && info.params.len > 0 {
			info.params.len - 1
		} else {
			c_variadic_fixed_param_count(info)
		}
		for i in param_start .. param_end {
			param_name_id := info.params[i].source_type_id()
			param_name := flat.source_type_name(param_name_id)
			param_type := unalias_type(info.params[i])
			param_is_interface := param_type is Interface || param_name_id in tc.interface_names
				|| tc.qualify_type_name(param_name_id) in tc.interface_names
				|| tc.interface_names.keys().any(flat.source_type_syntax(it).unqualified() == param_name_id)
			if param_is_interface && !flat.source_type_shape(param_name_id).has(.dotted) {
				raw_mod_name := tc.fn_type_modules[info.name] or {
					if info.name.contains('.') {
						info.name.all_before_last('.')
					} else {
						tc.cur_module
					}
				}
				mod_name := if raw_mod_name.len > 0 { raw_mod_name } else { 'main' }
				expected_names << '${mod_name}.${param_name}'
			} else {
				expected_names << param_name
			}
		}
	}
	return [
		'have (${actual_names.join(', ')})',
		'         want (${expected_names.join(', ')})',
	]
}

fn (tc &TypeChecker) source_call_param_type_ids(call_name string) ?[]u32 {
	if call_name == '' {
		return none
	}
	for i in tc.top_level_idx {
		node := tc.a.nodes[i]
		node_ref := tc.a.node(flat.NodeId(i))
		if node.kind != .fn_decl
			|| (node.value != call_name && !call_name.ends_with('.${node.value}')) {
			continue
		}
		mut type_ids := []u32{}
		for child_index in 0 .. node.children_count {
			param := tc.a.child_node(node_ref, child_index)
			if param.kind == .param {
				type_ids << param.typ
			}
		}
		if type_ids.len > 0 {
			return type_ids
		}
	}
	return none
}

fn (tc &TypeChecker) source_call_param_name(call_name string, param_idx int) ?string {
	if call_name == '' || param_idx < 0 {
		return none
	}
	return tc.source_call_param_name_with_channel_method(call_name, param_idx,
		channel_builtin_call_method(call_name))
}

fn (tc &TypeChecker) source_call_param_name_with_channel_method(call_name string, param_idx int, channel_method ChannelBuiltinCallMethod) ?string {
	if call_name == '' || param_idx < 0 {
		return none
	}
	if channel_method == .try_pop && param_idx == 1 {
		return 'obj'
	}
	for i in tc.top_level_idx {
		node := tc.a.nodes[i]
		if node.kind != .fn_decl
			|| (node.value != call_name && !call_name.ends_with('.${node.value}')) {
			continue
		}
		mut index := 0
		for child_index in 0 .. node.children_count {
			param := tc.a.child_node(&node, child_index)
			if param.kind != .param {
				continue
			}
			if index == param_idx {
				if param.value.len > 0 && param.value != '_' {
					return param.value
				}
				return none
			}
			index++
		}
	}
	return none
}

fn (mut tc TypeChecker) check_builtin_map_call_args(_id flat.NodeId, node flat.Node, info CallInfo) bool {
	if node.children_count == 0 || info.arg_offset != 0 {
		return false
	}
	mut callee := tc.a.child_node(&node, 0)
	if callee.kind == .index && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	if info.name.len > 0 && !checker_is_raw_collection_method_name(info.name, 'map.') {
		return false
	}
	method := callee.value
	if method !in ['clone', 'move', 'keys', 'values'] {
		return false
	}
	receiver_id := tc.a.child(callee, 0)
	receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(receiver_id))
	if receiver_type !is Map {
		return false
	}
	// See check_builtin_array_call_args: the receiver, like `{'a': f()}`, is checked here.
	tc.check_node(receiver_id)
	for i in 1 .. node.children_count {
		tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
	}
	if node.children_count > 1 {
		arg_id := tc.call_arg_value(tc.a.child(&node, 1))
		tc.record_error(.call_arg_mismatch, '`.${method}()` does not have any arguments', arg_id)
	} else if method == 'move' {
		tc.check_builtin_array_mutable_receiver(receiver_id)
	}
	return true
}

// builtin_copy_call_info types a call to the builtin `copy(mut dst, src)` like Go's `copy`.
// `dst` can be any dynamic or fixed size array, and `src` any dynamic or fixed size array
// with the same element type, or a string when `dst` holds bytes. The declared `[]u8`
// parameters only describe the byte case, so they are replaced by the argument types.
// `report` records diagnostics for invalid arguments.
@[inline]
fn (mut tc TypeChecker) builtin_copy_call_info(id flat.NodeId, node flat.Node, info CallInfo, report bool) CallInfo {
	if !is_builtin_copy_call(node, info) {
		return info
	}
	return tc.resolve_builtin_copy_call_info(id, node, info, report)
}

fn (mut tc TypeChecker) resolve_builtin_copy_call_info(id flat.NodeId, node flat.Node, info CallInfo, report bool) CallInfo {
	diagnose := report && tc.should_diagnose(id)
	dst_id := tc.call_arg_value(tc.a.child(&node, 1))
	src_id := tc.call_arg_value(tc.a.child(&node, 2))
	dst_type := tc.resolve_type(dst_id)
	if dst_type is Void || dst_type is Unknown {
		return info
	}
	dst_param := Type(Pointer{
		base_type: tc.intern_type_reference(if dst_type is Pointer {
			*dst_type.base_type
		} else {
			dst_type
		})
	})
	dst_elem := copy_arg_elem_type(dst_type) or {
		if diagnose {
			tc.record_error_at(.call_arg_mismatch, '`copy` expects a dynamic or fixed size array as its destination, not `${tc.diagnostic_type_name(dst_type)}`',
				dst_id, tc.call_argument_diagnostic_pos(dst_id))
		}
		return CallInfo{
			...info
			params: [dst_param, tc.resolve_type(src_id)]
		}
	}
	// An array literal source takes its element type from the destination.
	mut src_param := Type(Array{
		elem_type: tc.intern_type_reference(dst_elem)
	})
	if tc.a.node(src_id).kind != .array_literal {
		src_type := tc.resolve_type(src_id)
		if src_type is Void || src_type is Unknown {
			return info
		}
		src_param = src_type
		if unalias_and_unwrap_pointer_type(src_type) is String {
			if !semantic_types_equal(unalias_type(dst_elem), builtin_u8_type) && diagnose {
				tc.record_error_at(.call_arg_mismatch, 'cannot copy a string to `${tc.diagnostic_type_name(dst_type)}`, only to an array of bytes',
					src_id, tc.call_argument_diagnostic_pos(src_id))
			}
		} else if src_elem := copy_arg_elem_type(src_type) {
			if !semantic_types_equal(unalias_type(dst_elem), unalias_type(src_elem))
				&& diagnose {
				tc.record_error_at(.call_arg_mismatch, '`copy` arguments have different element types: `${tc.diagnostic_type_name(dst_type)}` and `${tc.diagnostic_type_name(src_type)}`',
					src_id, tc.call_argument_diagnostic_pos(src_id))
			}
		} else if diagnose {
			tc.record_error_at(.call_arg_mismatch, '`copy` expects a dynamic or fixed size array or a string as its source, not `${tc.diagnostic_type_name(src_type)}`',
				src_id, tc.call_argument_diagnostic_pos(src_id))
		}
	}
	if diagnose && tc.ownership_type_requires_destruction(dst_elem) {
		if bad_type := tc.ownership_default_clone_missing_method(dst_elem) {
			tc.record_error_at(.call_arg_mismatch, 'cannot copy `${tc.diagnostic_type_name(dst_elem)}` elements: `${bad_type}` requires ownership destruction but has no compatible `clone()` method; implement `IClone` or use pointers',
				src_id, tc.call_argument_diagnostic_pos(src_id))
		}
	}
	return CallInfo{
		...info
		params: [dst_param, src_param]
	}
}

// builtin_copy_ownership_call_info borrows the source of a builtin `copy` call for the
// ownership analysis. `copy` duplicates its elements, so the caller keeps owning the source.
fn (mut tc TypeChecker) builtin_copy_ownership_call_info(id flat.NodeId, node flat.Node, info CallInfo) CallInfo {
	if !is_builtin_copy_call(node, info) {
		return info
	}
	copy_info := tc.builtin_copy_call_info(id, node, info, false)
	return CallInfo{
		...copy_info
		params: [copy_info.params[0], Type(Pointer{
			base_type: tc.intern_type_reference(copy_info.params[1])
		})]
	}
}

fn is_builtin_copy_call(node flat.Node, info CallInfo) bool {
	return info.name in ['copy', 'builtin.copy'] && !info.has_receiver && info.params.len == 2
		&& node.children_count == 3
}

fn copy_arg_elem_type(typ Type) ?Type {
	clean := unalias_and_unwrap_pointer_type(typ)
	if clean is Array {
		return *clean.elem_type
	}
	if clean is ArrayFixed {
		return *clean.elem_type
	}
	return none
}

// builtin_array_fully_checked_methods lists the builtin array methods whose calls
// check_builtin_array_call_args checks by itself (it returns true for them).
const builtin_array_fully_checked_methods = ['clone', 'reverse', 'first', 'last', 'pop', 'pop_left',
	'delete', 'insert', 'prepend', 'index', 'last_index', 'contains', 'sort_with_compare',
	'sorted_with_compare', 'map', 'any', 'all', 'filter', 'count']!

fn (mut tc TypeChecker) check_builtin_array_call_args(id flat.NodeId, node flat.Node, info CallInfo) bool {
	if node.children_count == 0 || info.arg_offset != 0 {
		return false
	}
	mut callee := tc.a.child_node(&node, 0)
	if callee.kind == .index && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	if info.name.len > 0 && !checker_is_raw_collection_method_name(info.name, 'array.') {
		return false
	}
	receiver_id := tc.a.child(callee, 0)
	receiver_type := tc.resolve_type(receiver_id)
	array_type := array_like_type_for_method(unalias_and_unwrap_pointer_type(receiver_type), callee.value) or { return false }
	method := callee.value
	if method in builtin_array_fully_checked_methods {
		// This call skips the generic method path, which checks the receiver first.
		// Without that, nothing in a receiver like `[a(), b()]` is checked: its errors
		// are lost, and markused, which follows the call edges that the checker records,
		// drops `a` and `b`.
		tc.check_node(receiver_id)
	}
	short_struct_start := if method == 'prepend' {
		1
	} else if method == 'insert' {
		2
	} else {
		-1
	}
	has_short_struct_arg := short_struct_start >= 0
		&& tc.builtin_array_call_has_short_struct_arg(node, short_struct_start, array_type.elem_type)
	explicit_count := if has_short_struct_arg {
		short_struct_start
	} else {
		int(node.children_count) - 1
	}
	if method in ['clone', 'reverse', 'first', 'last', 'pop', 'pop_left'] {
		for i in 1 .. node.children_count {
			tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
		}
		if explicit_count > 0 {
			arg_id := tc.call_arg_value(tc.a.child(&node, 1))
			tc.record_error(.call_arg_mismatch, '`.${method}()` does not have any arguments', arg_id)
		}
		if method in ['pop', 'pop_left'] {
			tc.check_builtin_array_mutable_receiver(receiver_id)
		}
		return true
	}
	if method == 'delete' {
		if explicit_count != 1 {
			for i in 1 .. node.children_count {
				tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
			}
			tc.record_error_at(.call_arg_mismatch, '`.delete()` expected 1 argument, but got ${explicit_count}', id, tc.method_call_name_pos(node, callee))
			tc.check_builtin_array_mutable_receiver(receiver_id)
			return true
		}
		arg_id := tc.call_arg_value(tc.a.child(&node, 1))
		tc.check_node_with_expected_context(arg_id, builtin_int_type)
		actual := tc.resolve_expr(arg_id, builtin_int_type)
		if !tc.expr_compatible(arg_id, actual, builtin_int_type) {
			tc.record_error(.call_arg_mismatch, 'cannot use `${actual.name()}` as `int` in argument 1 to `.delete()`', arg_id)
		}
		tc.check_builtin_array_mutable_receiver(receiver_id)
		return true
	}
	if method == 'insert' {
		if explicit_count != 2 {
			for i in 1 .. node.children_count {
				tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
			}
			tc.record_error_at(.call_arg_mismatch, '`array.insert()` should have 2 arguments, e.g. `insert(1, val)`',
				id, tc.method_call_name_pos(node, callee))
			return true
		}
		index_id := tc.call_arg_value(tc.a.child(&node, 1))
		tc.check_node_with_expected_context(index_id, builtin_int_type)
		index_type := tc.resolve_expr(index_id, builtin_int_type)
		index_is_valid := tc.expr_compatible(index_id, index_type, builtin_int_type)
		if !index_is_valid {
			tc.record_error(.call_arg_mismatch, 'the first argument of `array.insert()` should be integer', index_id)
		}
		value_id := tc.call_arg_value(tc.a.child(&node, 2))
		mut value_type := *array_type.elem_type
		mut value_is_valid := true
		if has_short_struct_arg {
			tc.check_builtin_array_short_struct_arg(node, 2, array_type.elem_type)
		} else {
			if tc.a.node(value_id).kind == .array_literal {
				tc.check_node(value_id)
				value_type = tc.resolve_type(value_id)
			} else {
				tc.check_node_with_expected_context(value_id, array_type.elem_type)
				value_type = tc.resolve_expr(value_id, array_type.elem_type)
				value_type = tc.wrapped_call_return_type(value_id) or { value_type }
			}
			value_is_valid = tc.array_insert_value_compatible(value_id, value_type, array_type, receiver_type)
		}
		if index_is_valid && !value_is_valid {
			clean_value := unalias_type(value_type)
			if clean_value is OptionType {
				tc.record_error(.call_arg_mismatch, 'cannot use `${value_type.name()}` as `voidptr`, it must be unwrapped first in argument 2 to `${receiver_type.name()}.insert`', value_id)
			} else {
				value_name := tc.array_insert_value_type_name(value_id, value_type)
				tc.record_error(.call_arg_mismatch, 'cannot insert `${value_name}` to `${receiver_type.name()}`',
					value_id)
			}
		}
		if index_is_valid && value_is_valid {
			tc.check_builtin_array_mutable_receiver(receiver_id)
		}
		return true
	}
	if method == 'prepend' {
		if explicit_count != 1 {
			for i in 1 .. node.children_count {
				tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
			}
			tc.record_error_at(.call_arg_mismatch, '`array.prepend()` should have 1 argument, e.g. `prepend(val)`',
				id, tc.method_call_name_pos(node, callee))
			return true
		}
		value_id := tc.call_arg_value(tc.a.child(&node, 1))
		mut value_type := *array_type.elem_type
		mut value_is_valid := true
		if has_short_struct_arg {
			tc.check_builtin_array_short_struct_arg(node, 1, array_type.elem_type)
		} else {
			if tc.a.node(value_id).kind == .array_literal {
				tc.check_node(value_id)
				value_type = tc.resolve_type(value_id)
			} else {
				tc.check_node_with_expected_context(value_id, array_type.elem_type)
				value_type = tc.resolve_expr(value_id, array_type.elem_type)
				value_type = tc.wrapped_call_return_type(value_id) or { value_type }
			}
			value_is_valid = tc.array_insert_value_compatible(value_id, value_type, array_type, receiver_type)
		}
		if !value_is_valid {
			clean_value := unalias_type(value_type)
			if clean_value is OptionType {
				tc.record_error(.call_arg_mismatch, 'cannot use `${value_type.name()}` as `voidptr`, it must be unwrapped first in argument 1 to `${receiver_type.name()}.prepend`', value_id)
			} else {
				value_name := tc.array_insert_value_type_name(value_id, value_type)
				tc.record_error(.call_arg_mismatch, 'cannot prepend `${value_name}` to `${receiver_type.name()}`',
					value_id)
			}
		}
		if value_is_valid {
			tc.check_builtin_array_mutable_receiver(receiver_id)
		}
		return true
	}
	if method in ['index', 'last_index', 'contains'] {
		if explicit_count != 1 {
			for i in 1 .. node.children_count {
				tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
			}
			tc.record_error_at(.call_arg_mismatch, '`.${method}()` expected 1 argument, but got ${explicit_count}', id, tc.method_call_name_pos(node, callee))
			return true
		}
		arg_id := tc.call_arg_value(tc.a.child(&node, 1))
		tc.check_node_with_expected_context(arg_id, array_type.elem_type)
		mut actual := tc.resolve_expr(arg_id, array_type.elem_type)
		actual = tc.wrapped_call_return_type(arg_id) or { actual }
		if base := tc.mut_param_expr_base(arg_id, actual) {
			actual = base
		}
		if !tc.expr_compatible(arg_id, actual, array_type.elem_type) {
			if unalias_type(actual) is OptionType {
				tc.record_error_at(.call_arg_mismatch, 'cannot use `${actual.name()}` as `${array_type.elem_type.name()}`, it must be unwrapped first in argument 1 to `.${method}()`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			} else {
				tc.record_error_at(.call_arg_mismatch, 'cannot use `${actual.name()}` as `${array_type.elem_type.name()}` in argument 1 to `.${method}()`', arg_id, tc.call_argument_diagnostic_pos(arg_id))
			}
		}
		return true
	}
	if method in ['sort_with_compare', 'sorted_with_compare'] {
		if method == 'sort_with_compare' {
			tc.check_builtin_array_mutable_receiver(receiver_id)
		}
		if explicit_count != 1 {
			for i in 1 .. node.children_count {
				tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
			}
			name_pos := tc.method_call_name_pos(node, callee)
			tc.record_error_at(.call_arg_mismatch, '`.${method}()` expected 1 argument, but got ${explicit_count}', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
			return true
		}
		arg_id := tc.call_arg_value(tc.a.child(&node, 1))
		tc.check_node(arg_id)
		actual := tc.resolve_type(arg_id)
		expected := Type(tc.fn_type([
			Type(Pointer{
				base_type: array_type.elem_type
			}),
			Type(Pointer{
				base_type: array_type.elem_type
			}),
		], tc.intern_type_reference(Type(int_)), []bool{}))
		if actual_fn := fn_type_from_type(actual) {
			tc.record_array_compare_callback_param_errors(method, arg_id, array_type.elem_type)
			if tc.type_compatible(Type(actual_fn), expected) {
				return true
			}
			if actual_fn.params.len == 2 && unalias_type(actual_fn.params[0].typ) is Pointer
				&& unalias_type(actual_fn.params[1].typ) is Pointer
				&& tc.type_compatible(actual_fn.return_type, Type(int_)) {
				return true
			}
			if unalias_type(array_type.elem_type) is Pointer {
				return true
			}
		}
		actual_name := tc.diagnostic_expr_type_name(arg_id, actual).replace_once('fn(', 'fn (')
		target := '[]${array_type.elem_type.name()}.${method}'
		message := 'cannot use `${actual_name}` as `fn (voidptr, voidptr) int` in argument 1 to `${target}`'
		if actual_fn := fn_type_from_type(actual) {
			if actual_fn.params.len > 0 && unalias_type(actual_fn.params[0].typ) !is Pointer {
				tc.record_error_with_details_at(.call_arg_mismatch, message, arg_id, tc.a.node(arg_id).pos, [
					"`FnSortCB`'s expected argument `const_a` to be a pointer, but the passed argument `a` is NOT a pointer",
				])
				return true
			}
		}
		tc.record_error_at(.call_arg_mismatch, message, arg_id, tc.a.node(arg_id).pos)
		return true
	}
	if method == 'map' {
		if explicit_count != 1 {
			tc.push_array_dsl_scope(node, 'array.map')
			for i in 1 .. node.children_count {
				tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
			}
			tc.pop_scope()
			tc.record_error_at(.call_arg_mismatch, 'expected 1 argument, but got ${explicit_count}', id, tc.method_call_name_pos(node, callee))
			return true
		}
		arg_id := tc.call_arg_value(tc.a.child(&node, 1))
		tc.push_array_dsl_scope(node, 'array.map')
		error_count := tc.errors.len
		tc.check_node(arg_id)
		arg_type := tc.resolve_type(arg_id)
		tc.pop_scope()
		if tc.array_dsl_it_method_value(arg_id) {
			return true
		}
		if fn_type := fn_type_from_type(arg_type) {
			if fn_type.return_type is MultiReturn {
				tc.record_error_at(.call_arg_mismatch, 'returning multiple values is not supported in .map() calls', arg_id, tc.method_call_name_pos(node, callee))
				return true
			}
			if fn_type.return_type is Void {
				arg := tc.a.node(arg_id)
				if arg.kind == .lambda_expr && arg.children_count > 0 {
					body_id := tc.a.child(arg, arg.children_count - 1)
					body := tc.a.node(body_id)
					if body.kind == .call {
						tc.record_error_at(.call_arg_mismatch, 'type mismatch, `${tc.call_display_name(*body)}` does not return anything', body_id, body.pos)
						return true
					}
				}
			}
			if fn_type.return_type is ResultType {
				tc.record_error_at(.call_arg_mismatch, 'cannot use Result type in `map`', arg_id, tc.a.node(arg_id).pos)
				return true
			}
			if fn_type.return_type is OptionType {
				pos := if tc.expr_is_direct_fn_value(arg_id) {
					tc.method_call_name_pos(node, callee)
				} else {
					tc.a.nodes[int(arg_id)].pos
				}
				tc.record_error_at(.call_arg_mismatch, 'option needs to be unwrapped before using it in map/filter', arg_id, pos)
			}
			if fn_type.params.len != 1 {
				pos := if tc.a.nodes[int(arg_id)].kind == .ident {
					tc.method_call_name_pos(node, callee)
				} else {
					tc.a.nodes[int(arg_id)].pos
				}
				message := if tc.a.nodes[int(arg_id)].kind == .lambda_expr {
					'lambda expressions used in the builtin array methods require exactly 1 parameter'
				} else {
					'function needs exactly 1 argument'
				}
				tc.record_error_at(.call_arg_mismatch, message, arg_id, pos)
				tc.register_synth_type(id, builtin_void_type)
				tc.record_enclosing_dump_void(id)
			} else if !tc.type_compatible(fn_type.params[0].typ, array_type.elem_type)
				|| fn_type.return_type is Void {
				tc.record_error(.call_arg_mismatch, 'type mismatch, should use `fn(a ${array_type.elem_type.name()}) T {...}`', arg_id)
			}
		} else if result_pos := tc.array_map_result_propagation_pos(arg_id) {
			tc.record_error_at(.call_arg_mismatch, 'cannot use Result type in `map`', arg_id, result_pos)
		} else if arg_type is Void && tc.errors.len == error_count {
			arg := tc.a.nodes[int(arg_id)]
			name := if arg.kind == .call { tc.call_display_name(arg) } else { 'expression' }
			tc.record_error(.call_arg_mismatch, 'type mismatch, `${name}` does not return anything', arg_id)
		}
		return true
	}
	if method in ['any', 'all', 'filter', 'count'] {
		if explicit_count != 1 {
			for i in 1 .. node.children_count {
				tc.check_node(tc.call_arg_value(tc.a.child(&node, i)))
			}
			message := if method in ['any', 'all'] {
				'`.${method}` expected 1 argument, but got ${explicit_count}'
			} else {
				'expected 1 argument, but got ${explicit_count}'
			}
			tc.record_error_at(.call_arg_mismatch, message, id, tc.method_call_name_pos(node, callee))
			return true
		}
		arg_id := tc.call_arg_value(tc.a.child(&node, 1))
		tc.push_array_dsl_scope(node, 'array.${method}')
		tc.check_node(arg_id)
		arg := tc.a.nodes[int(arg_id)]
		arg_type := tc.resolve_type(arg_id)
		tc.pop_scope()
		if fn_type := fn_type_from_type(arg_type) {
			if fn_type.return_type is OptionType {
				tc.record_error_at(.call_arg_mismatch, 'option needs to be unwrapped before using it in map/filter', arg_id, tc.method_call_name_pos(node, callee))
			}
			if fn_type.params.len != 1 {
				pos := if arg.kind == .ident {
					tc.method_call_name_pos(node, callee)
				} else {
					arg.pos
				}
				tc.record_error_at(.call_arg_mismatch, 'function needs exactly 1 argument', arg_id, pos)
			} else if !tc.type_compatible(fn_type.params[0].typ, array_type.elem_type)
				|| !tc.type_compatible(fn_type.return_type, Type(bool_)) {
				tc.record_error(.call_arg_mismatch, 'type mismatch, should use `fn(a ${array_type.elem_type.name()}) bool {...}`', arg_id)
			}
		} else if arg.kind in [.string_literal, .string_interp] {
			tc.record_error(.call_arg_mismatch, 'type mismatch, should use e.g. `${method}(it > 2)`', arg_id)
		} else if method == 'count'
			&& arg.kind !in [.infix, .prefix, .lambda_expr, .fn_literal, .ident, .call, .paren] {
			tc.record_error(.call_arg_mismatch, 'invalid expression, expected infix expr, lambda or function',
				arg_id)
		} else {
			actual := tc.wrapped_call_return_type(arg_id) or {
				tc.resolve_expr(arg_id, builtin_bool_type)
			}
			if !(method == 'count' && array_count_dsl_predicate_compatible(actual))
				&& !tc.expr_compatible(arg_id, actual, builtin_bool_type) {
				clean_actual := unalias_type(actual)
				if clean_actual is OptionType
					&& unalias_type(clean_actual.base_type).source_type_id() == flat.source_type_bool && arg.kind == .call {
					tc.record_error(.call_arg_mismatch, 'type mismatch, `${tc.call_display_name(arg)}` must return a bool', arg_id)
				} else if arg.kind == .call {
					tc.record_error(.call_arg_mismatch, 'type mismatch, `${tc.call_display_name(arg)}` must return a bool', arg_id)
				} else {
					tc.record_error(.call_arg_mismatch, 'invalid expression, expected infix expr, lambda or function', arg_id)
				}
			}
		}
		return true
	}
	if method in ['clear', 'delete_last', 'reverse_in_place', 'sort', 'sort_with_compare'] {
		tc.check_builtin_array_mutable_receiver(receiver_id)
	}
	return false
}

fn (tc &TypeChecker) array_dsl_it_method_value(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .selector || node.children_count == 0 {
		return false
	}
	base := tc.a.child_node(node, 0)
	return base.kind == .ident && base.value == 'it'
		&& fn_type_from_type(tc.resolve_type(id)) != none
}

fn (tc &TypeChecker) builtin_array_call_has_short_struct_arg(node flat.Node, field_start int, elem_type &Type) bool {
	if field_start < 1 || field_start >= node.children_count
		|| struct_type_from_type(elem_type) == none {
		return false
	}
	for i in field_start .. node.children_count {
		if tc.a.child_node(&node, i).kind != .field_init {
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) check_builtin_array_short_struct_arg(node flat.Node, field_start int, elem_type Type) {
	init_struct := struct_type_from_type(elem_type) or { return }
	fields := tc.struct_fields_for_init(init_struct.source_type_id())
	mut supplied_fields := map[string]bool{}
	for i in field_start .. node.children_count {
		field_id := tc.a.child(&node, i)
		field := tc.a.nodes[int(field_id)]
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		value_id := tc.a.child(&field, 0)
		expected := tc.struct_field_type(init_struct.source_type_id(), field.value) or {
			tc.check_node(value_id)
			tc.record_error_at(.unknown_field, tc.struct_literal_unknown_field_message(init_struct.name(), field.value, fields), field_id, tc.struct_init_field_deprecation_pos(field))
			continue
		}
		supplied_fields[field.value] = true
		tc.check_node_with_expected_context(value_id, expected)
		actual := tc.resolve_expr(value_id, expected)
		if !tc.expr_compatible(value_id, actual, expected) {
			tc.record_error_at(.assignment_mismatch, 'cannot assign to field `${field.value}`: expected `${expected.name()}`, not `${tc.diagnostic_expr_type_name(value_id, actual)}`', field_id, tc.struct_init_field_value_pos(field, value_id))
		}
	}
	for missing in tc.missing_required_struct_fields(init_struct.source_type_id(), supplied_fields, []u32{}) {
		tc.record_error_at(.assignment_mismatch, 'field `${missing}` must be initialized', tc.a.child(&node, field_start), tc.a.child_node(&node, field_start).pos)
	}
}

fn (tc &TypeChecker) array_map_result_propagation_pos(id flat.NodeId) ?token.Pos {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind != .or_expr || node.value != '!' || node.children_count == 0 {
		return none
	}
	source_id := tc.a.child(node, 0)
	source_type := unalias_type(tc.resolve_type(source_id))
	if source_type is ResultType && unalias_type(source_type.base_type) is Void {
		source := tc.a.node(source_id)
		if source.kind == .call && source.children_count > 0 {
			callee := tc.a.child_node(source, 0)
			if callee.kind == .selector {
				name_pos := tc.method_call_name_pos(*source, *callee)
				return token.new_span(name_pos.id, name_pos.offset, node.pos.end)
			}
		}
		return source.pos
	}
	return none
}

fn (mut tc TypeChecker) record_array_compare_callback_param_errors(method string, arg_id flat.NodeId, elem_type Type) {
	arg := tc.a.node(arg_id)
	if arg.kind != .ident {
		return
	}
	expected := Type(Pointer{
		base_type: tc.intern_type_reference(elem_type)
	})
	// The first fn_decl named `arg.value`, plain or as a method. For a dotless
	// name the short-name index records exactly that declaration (one appended
	// after the index was built follows every indexed one), so only a name it
	// does not index scans the top-level nodes.
	mut decl_idx := -1
	if arg.value.index_u8(`.`) < 0 {
		if idx := tc.fn_decl_short_name_ids[arg.value] {
			decl_idx = idx
		}
	}
	if decl_idx < 0 {
		for idx in tc.top_level_idx {
			candidate := tc.a.node(flat.NodeId(idx))
			if candidate.kind != .fn_decl
				|| (candidate.value != arg.value && !candidate.value.ends_with('.${arg.value}')) {
				continue
			}
			decl_idx = int(idx)
			break
		}
	}
	if decl_idx < 0 {
		return
	}
	fn_node := tc.a.nodes[decl_idx]
	mut param_index := 0
	for i in 0 .. fn_node.children_count {
		param_id := tc.a.child(&fn_node, i)
		param := tc.a.node(param_id)
		if param.kind != .param {
			break
		}
		if param_index < 2 {
			actual := tc.parse_type(param.typ)
			if !tc.method_param_signature_compatible(actual, expected) {
				tc.record_error_at(.call_arg_mismatch, '${method} callback function parameter `${param.value}` with type `${actual.name()}` should be `${expected.name()}`', param_id, tc.type_diagnostic_pos_id(param_id, param.typ))
			}
		}
		param_index++
	}
}

fn (mut tc TypeChecker) check_array_sort_call(id flat.NodeId, node flat.Node, callee flat.Node) {
	receiver_id := tc.a.child(&callee, 0)
	// Both sort call paths return early, so check the receiver before the comparator.
	tc.check_node(receiver_id)
	explicit_count := int(node.children_count) - 1
	if explicit_count > 1 {
		tc.record_error_at(.call_arg_mismatch, 'expected 0 or 1 argument, but got ${explicit_count}', id, tc.method_call_name_pos(node, callee))
		return
	}
	if explicit_count == 0 {
		receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(receiver_id))
		if array_type := array_like_type_for_method(receiver_type, 'sort') {
			elem_type := unalias_type(array_type.elem_type)
			if elem_type is Struct && '${elem_type.name()}.<' !in tc.fn_ret_types {
				tc.record_error_at(.call_arg_mismatch, 'custom sorting condition must be supplied for type `${elem_type.name()}`', id, tc.method_call_name_pos(node, callee))
			}
		}
		return
	}
	arg_id := tc.call_arg_value(tc.a.child(&node, 1))
	arg := tc.a.nodes[int(arg_id)]
	method_pos := tc.method_call_name_pos(node, callee)
	if arg.kind == .lambda_expr {
		param_count := int(arg.children_count) - 1
		if param_count != 2 {
			tc.record_error_at(.call_arg_mismatch, '`.sort()` lambda should have 2 parameters, but got ${param_count}', arg_id,
				arg.pos)
			return
		}
		receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(receiver_id))
		array_type := array_like_type_for_method(receiver_type, 'sort') or { return }
		mut param_types := []Type{cap: 2}
		tc.push_scope()
		for i in 0 .. 2 {
			param := tc.a.child_node(&arg, i)
			param_type := if param.typ != 0 {
				*tc.parse_type(normalize_fn_type_param_type(param.typ))
			} else {
				*array_type.elem_type
			}
			param_types << param_type
			if !tc.type_compatible(param_type, array_type.elem_type) {
				tc.record_error_at(.call_arg_mismatch, '`.sort()` lambda parameter `${param.value}` should be `${array_type.elem_type.name()}`',
					tc.a.child(&arg, i), param.pos)
			}
			if param.value.len > 0 {
				tc.cur_scope.insert_id(param.name_id(), param.value, param_type)
			}
		}
		body_id := tc.a.child(&arg, 2)
		tc.check_node_with_expected_context(body_id, builtin_bool_type)
		body_type := tc.resolve_expr(body_id, builtin_bool_type)
		tc.pop_scope()
		if !tc.expr_compatible(body_id, body_type, builtin_bool_type) {
			tc.record_error_at(.call_arg_mismatch, '`.sort()` lambda should return `bool`, not `${body_type.name()}`',
				body_id, tc.a.node(body_id).pos)
		}
		tc.remember_expr_type(arg_id, Type(tc.fn_type(param_types, tc.intern_type_reference(Type(bool_)), []bool{})))
		return
	}
	if arg.kind != .infix {
		tc.record_error_at(.call_arg_mismatch, '`.sort()` can only use `<` or `>` comparison', id, method_pos)
		tc.push_array_dsl_scope(node, 'array.sort')
		tc.check_node(arg_id)
		tc.pop_scope()
		return
	}
	if arg.op !in [.lt, .gt] {
		tc.record_error_at(.call_arg_mismatch, '`.sort()` can only use `<` or `>` comparison', id, method_pos)
	}
	lhs_id := tc.a.child(&arg, 0)
	rhs_id := tc.a.child(&arg, 1)
	lhs_key := tc.expr_key(lhs_id)
	if lhs_key.len > 0 && tc.expr_key_matches(rhs_id, lhs_key) {
		tc.record_error_at(.call_arg_mismatch, '`.sort()` cannot use same argument', id, method_pos)
	}
	if invalid_id := tc.sort_first_invalid_ident(arg_id) {
		invalid := tc.a.nodes[int(invalid_id)]
		tc.record_error_at(.unknown_ident, 'can not access external variable `${invalid.value}`', invalid_id, tc.node_value_diagnostic_pos(invalid_id))
		if tc.cur_scope.lookup_id(invalid.name_id()) == none {
			tc.record_error_at(.call_arg_mismatch, '`.sort()` can only use `a` or `b` as argument, e.g. `arr.sort(a < b)`', id, method_pos)
		}
	} else if !tc.sort_operand_has_valid_shape(lhs_id) || !tc.sort_operand_has_valid_shape(rhs_id) {
		tc.record_error_at(.call_arg_mismatch, '`.sort()` can only use `a` or `b` as argument, e.g. `arr.sort(a < b)`',
			arg_id, method_pos)
		tc.record_error_at(.call_arg_mismatch, '`.sort()` can only use ident, index, selector or call as argument,\ne.g. `arr.sort(a < b)`, `arr.sort(a.id < b.id)`, `arr.sort(a[0] < b[0])`',
			arg_id, method_pos)
	}
	tc.push_array_dsl_scope(node, 'array.sort')
	tc.sort_comparator_depth++
	tc.check_node(arg_id)
	tc.sort_comparator_depth--
	if invalid_id := tc.sort_first_invalid_ident(arg_id) {
		invalid := tc.a.node(invalid_id)
		mut error_index := tc.errors.len
		for error_index > 0 {
			error_index--
			diagnostic := tc.errors[error_index]
			if diagnostic.msg.starts_with('non-integer index `void`')
				&& diagnostic.pos.id == invalid.pos.id && diagnostic.pos.offset >= arg.pos.offset
				&& diagnostic.pos.end <= arg.pos.end {
				tc.errors.delete(error_index)
			}
		}
	}
	lhs_type := tc.resolve_type(lhs_id)
	rhs_type := tc.resolve_type(rhs_id)
	tc.pop_scope()
	if flat.source_type_shape(lhs_type.source_type_id()).has(.thread_type) && rhs_type !is Unknown
		&& !tc.type_compatible(rhs_type, lhs_type) {
		tc.record_error(.call_arg_mismatch, 'infix expr: cannot use `${rhs_type.name()}` (right expression) as `thread ${rhs_type.name()}`', arg_id)
	}
}

fn (tc &TypeChecker) sort_first_invalid_ident(id flat.NodeId) ?flat.NodeId {
	node := tc.a.nodes[int(id)]
	if node.kind == .ident && node.value !in ['a', 'b'] {
		return id
	}
	for i in 0 .. node.children_count {
		if invalid := tc.sort_first_invalid_ident(tc.a.child(&node, i)) {
			return invalid
		}
	}
	return none
}

fn (tc &TypeChecker) sort_operand_has_valid_shape(id flat.NodeId) bool {
	mut node := tc.a.nodes[int(id)]
	for node.kind == .paren && node.children_count > 0 {
		node = tc.a.nodes[int(tc.a.child(&node, 0))]
	}
	return node.kind in [.ident, .index, .selector, .call]
}

fn (tc &TypeChecker) expr_is_direct_fn_value(id flat.NodeId) bool {
	node := tc.a.nodes[int(id)]
	if tc.fn_value_shadowed_by_value(node) {
		return false
	}
	if _ := tc.fn_value_key(node) {
		return true
	}
	return false
}

fn (tc &TypeChecker) array_insert_value_compatible(value_id flat.NodeId, value_type &Type, array_type Array, receiver_type &Type) bool {
	clean_value := unalias_type(value_type)
	clean_elem := unalias_type(array_type.elem_type)
	if clean_elem is ArrayFixed
		&& (clean_value is Array || tc.a.nodes[int(value_id)].kind == .array_literal) {
		return false
	}
	return tc.expr_compatible(value_id, value_type, array_type.elem_type)
		|| tc.pointer_value_compatible(value_type, array_type.elem_type)
		|| tc.type_compatible(value_type, receiver_type)
}

fn (tc &TypeChecker) array_insert_value_type_name(value_id flat.NodeId, value_type &Type) string {
	value := tc.a.nodes[int(value_id)]
	if value.kind == .array_literal {
		return '[]${tc.array_literal_elem_type(value).name()}'
	}
	return tc.diagnostic_expr_type_name(value_id, value_type)
}

fn (mut tc TypeChecker) check_builtin_array_mutable_receiver(receiver_id flat.NodeId) {
	if !tc.valid_node_id(receiver_id) || tc.mut_receiver_expr_is_mutable_lvalue(receiver_id) {
		return
	}
	receiver := tc.a.nodes[int(receiver_id)]
	if receiver.kind != .ident || receiver.value.len == 0 {
		if tc.should_diagnose(receiver_id) {
			tc.record_error_at(.call_arg_mismatch, 'cannot pass expression as `mut`', receiver_id, tc.mutable_receiver_expression_pos(receiver_id))
		}
		return
	}
	tc.record_error(.call_arg_mismatch, '`${receiver.value}` is immutable, declare it with `mut` to make it mutable', receiver_id)
}

fn (tc &TypeChecker) mutable_receiver_expression_pos(id flat.NodeId) token.Pos {
	node := tc.a.node(id)
	if node.kind == .call && node.children_count > 0 {
		callee := tc.a.child_node(node, 0)
		if callee.kind == .selector {
			return tc.method_call_name_pos(*node, *callee)
		}
	}
	return node.pos
}

fn (tc &TypeChecker) method_call_name_pos(call flat.Node, selector flat.Node) token.Pos {
	file := tc.a.source_files[selector.pos.id] or { return selector.pos }
	source := tc.source_texts_by_file[file.name] or { return selector.pos }
	mut start := int_max(0, selector.pos.offset)
	if selector.children_count > 0 {
		receiver := tc.a.child_node(&selector, 0)
		start = int_max(start, receiver.pos.end)
	}
	mut end := int_min(call.pos.end, source.len)
	if end <= start {
		end = int_min(source.len, selector.pos.end + 2)
	}
	if start < end {
		if relative := source[start..end].index(selector.value) {
			name_start := start + relative
			if open_relative := source[name_start..end].index('(') {
				mut depth := 0
				for index := name_start + open_relative; index < end; index++ {
					if source[index] == `(` {
						depth++
					} else if source[index] == `)` {
						depth--
						if depth == 0 {
							return token.new_span(selector.pos.id, name_start, index + 1)
						}
					}
				}
			}
		}
	}
	return tc.node_value_diagnostic_pos(tc.a.child(&call, 0))
}

fn (tc &TypeChecker) mut_optional_pointer_arg_compatible(actual &Type, expected &Type) bool {
	if expected !is Pointer {
		return false
	}
	expected_pointer := expected as Pointer
	expected_option_type := *expected_pointer.base_type
	if expected_option_type !is OptionType {
		return false
	}
	expected_option := expected_option_type as OptionType
	if actual is OptionType && tc.type_compatible(actual, expected_option_type) {
		return true
	}
	if actual is OptionType && actual.base_type is Pointer {
		return tc.type_compatible(actual.base_type.base_type, expected_option.base_type)
	}
	if actual is OptionType && expected_option.base_type is Pointer {
		return tc.type_compatible(actual.base_type, expected_option.base_type.base_type)
	}
	if expected_option.base_type is Pointer {
		if actual is Pointer && actual.base_type is Pointer {
			return tc.type_compatible(actual.base_type, expected_option.base_type)
		}
		return tc.type_compatible(actual, expected_option.base_type.base_type)
	}
	return false
}

fn enum_from_input_param(typ &Type) bool {
	return typ is Unknown && typ.reason == 'enum from input'
}

fn (tc &TypeChecker) is_generic_enum_from_call(node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.value != 'from' || fn_node.children_count == 0 {
		return false
	}
	base_node := tc.a.child_node(fn_node, 0)
	return base_node.kind == .ident && tc.active_generic_param(base_node.value)
}

fn enum_from_input_arg_compatible(typ &Type) bool {
	clean := unalias_type(typ)
	return clean is Unknown || clean is String || clean.is_integer()
}

fn (tc &TypeChecker) shared_arg_pointer_compatible(actual &Type, expected &Type) bool {
	clean := unalias_type(actual)
	if clean is Pointer {
		return tc.type_compatible(clean.base_type, expected)
	}
	return false
}

fn (tc &TypeChecker) unresolved_array_dsl_call_name(node flat.Node) string {
	if node.children_count == 0 {
		return ''
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return ''
	}
	name := 'array.${callee.value}'
	return if is_array_dsl_call_name(name) { name } else { '' }
}

// channel_element_storage_matches reports whether a value has the channel element's
// pointer depth and semantic type, following aliases without applying pointer conversions.
pub fn channel_element_storage_matches(actual &Type, expected &Type) bool {
	clean_actual := unalias_type(actual)
	clean_expected := unalias_type(expected)
	if clean_actual is Pointer {
		if clean_expected !is Pointer {
			return false
		}
		return channel_element_storage_matches(clean_actual.base_type, clean_expected.base_type)
	}
	if clean_expected is Pointer {
		return false
	}
	return semantic_types_equal(clean_actual, clean_expected)
}

fn (tc &TypeChecker) chan_try_pop_destination_is_valid(arg_id flat.NodeId, actual &Type, expected &Type) bool {
	if int(arg_id) < 0 || int(arg_id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(arg_id)]
	if node.kind == .paren && node.children_count > 0 {
		return tc.chan_try_pop_destination_is_valid(tc.a.child(&node, 0), actual, expected)
	}
	if node.kind == .prefix && node.op == .amp {
		if node.children_count == 0 {
			return false
		}
		child_id := tc.a.child(&node, 0)
		return tc.expr_can_take_address(child_id) && tc.expr_root_is_mutable_lvalue(child_id)
	}
	clean_actual := unalias_type(actual)
	clean_expected := unalias_type(expected)
	// Pointer-valued elements need a mutable slot; only an extra reference already addresses it.
	if clean_actual is Pointer && clean_expected is Pointer
		&& !channel_element_storage_matches(clean_actual, clean_expected.base_type) {
		return true
	}
	return tc.expr_can_take_address(arg_id) && tc.expr_root_is_mutable_lvalue(arg_id)
}

fn free_array_arg_compatible(name string, param_idx int, expected &Type, actual &Type) bool {
	if param_idx != 0 || name !in ['free', 'builtin.free'] || !fn_param_is_voidptr_type(expected) {
		return false
	}
	mut clean := unwrap_pointer(actual)
	if clean is Alias {
		clean = clean.base_type
	}
	return clean is Array
}

// A pointer passed to a C fixed-array parameter uses its existing storage; it
// cannot use the scalar conversions at a C call boundary. C `int` elements need
// 32-bit storage even when V's platform `int` is wider.
fn (tc &TypeChecker) c_fixed_array_pointee_storage_type(typ &Type) &Type {
	clean := unalias_type(typ)
	if fn_param_is_platform_int(clean) {
		return tc.intern_type_reference(builtin_i32_type)
	}
	value := match clean {
		Pointer {
			Type(Pointer{ base_type: tc.c_fixed_array_pointee_storage_type(clean.base_type) })
		}
		ArrayFixed {
			Type(ArrayFixed{
				elem_type: tc.c_fixed_array_pointee_storage_type(clean.elem_type)
				len:       clean.len
				len_expr:  clean.len_expr
			})
		}
		FnType {
			params := clean.params.map(FnParam{
				typ:    tc.c_fixed_array_pointee_storage_type(it.typ)
				is_mut: it.is_mut
			})
			Type(FnType{
				params:      params
				is_variadic: clean.is_variadic
				return_type: tc.c_fixed_array_pointee_storage_type(clean.return_type)
			})
		}
		else { return clean }
	}
	return tc.intern_type_reference(value)
}

fn (tc &TypeChecker) c_call_arg_compatible(name string, arg_id flat.NodeId, expected &Type, actual &Type) bool {
	if !name.starts_with('C.') {
		return false
	}
	if tc.c_fn_value_signature_compatible(actual, expected) {
		return true
	}
	clean := unalias_type(expected)
	actual_clean := unalias_type(actual)
	if clean.is_integer() {
		return actual_clean.is_integer()
			|| (actual_clean is Primitive && actual_clean.props.has(.boolean))
			|| tc.c_scalar_byte_literal_arg(arg_id)
	}
	// Match V1's C-call compatibility: C APIs commonly expose boolean
	// parameters while callers use C's conventional integer representation.
	if clean is Primitive && clean.props.has(.boolean) {
		return actual_clean.source_type_id() in [flat.source_type_int, flat.source_type_i32]
	}
	if clean is Pointer {
		// Match V1: C's character types are interchangeable behind pointers
		// (`char *` is `&char` in V's C declarations and `&i8` or `&u8` in
		// translated C code).
		if c_char_pointer_types_compatible(actual, expected) {
			return true
		}
		// Keep legacy C ABI spellings and unsafe/translated numeric pointer conversions.
		// Safe calls reject incompatible explicitly sized pointees in check_call_arg_types.
		if c_number_pointer_types_compatible(actual, expected) {
			return true
		}
		base := unalias_type(clean.base_type)
		if base is Char || (base is Primitive && base.source_type_id() == flat.source_type_u8) {
			return tc.c_literal_arg(arg_id)
		}
		// C APIs commonly spell an opaque pointer parameter as `voidptr` and
		// accept a V struct value as storage (for example gg's native drawing
		// config structs). Scalars still require an explicit `voidptr(...)` cast.
		if base is Void && unalias_type(actual) is Struct {
			return tc.expr_can_take_address(arg_id)
		}
	}
	return false
}

// c_char_pointer_types_compatible reports whether `actual` and `expected` are
// pointers of the same depth to C character types: `char`, `i8` or `u8`.
fn c_char_pointer_types_compatible(actual Type, expected Type) bool {
	actual_depth, actual_base := type_pointer_depth_and_base(actual)
	expected_depth, expected_base := type_pointer_depth_and_base(expected)
	return actual_depth > 0 && actual_depth == expected_depth && is_c_char_type(actual_base)
		&& is_c_char_type(expected_base)
}

// c_number_pointer_types_compatible reports whether `actual` and `expected` are
// pointers of the same depth to numbers that `type_compatible` converts, whatever
// their storage: an integer to an integer or a float, a float to a float.
// `char` is not one of them; c_char_pointer_types_compatible handles it.
fn c_number_pointer_types_compatible(actual Type, expected Type) bool {
	actual_depth, actual_base := type_pointer_depth_and_base(actual)
	expected_depth, expected_base := type_pointer_depth_and_base(expected)
	if actual_depth == 0 || actual_depth != expected_depth {
		return false
	}
	actual_number := unalias_type(actual_base)
	expected_number := unalias_type(expected_base)
	if actual_number.is_integer() {
		return expected_number.is_integer() || expected_number.is_float()
	}
	return actual_number.is_float() && expected_number.is_float()
}

fn is_c_char_type(typ Type) bool {
	return typ is Char || (typ is Primitive && typ.source_type_id() in [
		flat.source_type_i8,
		flat.source_type_u8,
	])
}

fn (tc &TypeChecker) c_fn_value_signature_compatible(actual &Type, expected &Type) bool {
	actual_fn := fn_type_from_type(actual) or { return false }
	expected_fn := fn_type_from_type(expected) or { return false }
	if actual_fn.params.len != expected_fn.params.len {
		return false
	}
	for i in 0 .. actual_fn.params.len {
		if !fn_param_modes_compatible(actual_fn, expected_fn, i)
			|| !tc.fn_param_compatible(fn_compatible_param_type(actual_fn, i), fn_compatible_param_type(expected_fn, i)) {
			return false
		}
	}
	if tc.fn_return_compatible(actual_fn.return_type, expected_fn.return_type) {
		return true
	}
	actual_return := unalias_type(actual_fn.return_type).source_type_id()
	expected_return := unalias_type(expected_fn.return_type).source_type_id()
	// C headers and imported declarations use both spellings for the same
	// signed 32-bit ABI return type.
	return actual_return in [flat.source_type_int, flat.source_type_i32]
		&& expected_return in [flat.source_type_int, flat.source_type_i32]
}

fn (tc &TypeChecker) c_scalar_byte_literal_arg(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .char_literal {
		return c_literal_is_single_byte(node.value)
	}
	if node.kind == .paren && node.children_count > 0 {
		return tc.c_scalar_byte_literal_arg(tc.a.child(&node, 0))
	}
	return false
}

fn c_literal_is_single_byte(value string) bool {
	if !value.starts_with('c:') {
		return false
	}
	literal := value[2..]
	if literal.len == 1 {
		return true
	}
	if literal.len < 2 || literal[0] != `\\` {
		return false
	}
	if literal.len == 2 {
		return true
	}
	if literal[1] == `x` {
		mut decoded := 0
		for ch in literal[2..].bytes() {
			digit := if ch >= `0` && ch <= `9` {
				int(ch - `0`)
			} else if ch >= `a` && ch <= `f` {
				int(ch - `a`) + 10
			} else if ch >= `A` && ch <= `F` {
				int(ch - `A`) + 10
			} else {
				return false
			}
			decoded = decoded * 16 + digit
			if decoded > 0xff {
				return false
			}
		}
		return true
	}
	if literal[1] < `0` || literal[1] > `7` || literal.len > 4 {
		return false
	}
	mut decoded := 0
	for digit in literal[1..].bytes() {
		if digit < `0` || digit > `7` {
			return false
		}
		decoded = decoded * 8 + int(digit - `0`)
	}
	return decoded <= 0xff
}

fn (tc &TypeChecker) c_literal_arg(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .char_literal {
		return node.value.starts_with('c:')
	}
	if node.kind == .paren && node.children_count > 0 {
		return tc.c_literal_arg(tc.a.child(&node, 0))
	}
	return false
}

fn voidptr_arg_compatible(expected &Type, actual &Type) bool {
	if !fn_param_is_voidptr_type(expected) {
		return false
	}
	return fn_param_is_voidptr_type(actual) || voidptr_arg_type_passes_direct(actual)
}

fn voidptr_arg_type_passes_direct(typ &Type) bool {
	clean := unalias_type(typ)
	return clean is Pointer || clean is Nil || clean.source_type_id() == flat.source_type_voidptr
}

fn variadic_elem_accepts_any(typ &Type) bool {
	if typ is Pointer {
		return typ.base_type is Void
	}
	return false
}

fn variadic_any_arg_has_value(typ &Type) bool {
	return type_has_runtime_value(typ)
}

fn type_has_runtime_value(typ &Type) bool {
	if typ is OptionType {
		return typ.base_type !is Void
	}
	if typ is ResultType {
		return typ.base_type !is Void
	}
	if typ is MultiReturn {
		return false
	}
	return typ !is Void && typ !is None && typ !is Unknown && !type_contains_unknown(typ)
}

fn (tc &TypeChecker) arg_is_spread(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .prefix && (node.value == '...' || node.op == .none) && node.children_count > 0 {
		return true
	}
	return false
}

fn (tc &TypeChecker) spread_arg_value(id flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .prefix && (node.value == '...' || node.op == .none) && node.children_count > 0 {
		return tc.a.child(&node, 0)
	}
	return none
}

fn (mut tc TypeChecker) call_has_spread_covering_fixed_variadic_args(node flat.Node, info CallInfo, ctx_count int, ctx_omitted bool) bool {
	if !info.is_variadic || info.params.len == 0 {
		return false
	}
	if info.params[info.params.len - 1] !is Array {
		return false
	}
	for i in 1 + info.arg_offset .. node.children_count {
		if _ := tc.spread_arg_value(tc.a.child(&node, i)) {
			arg_shift := if ctx_omitted { ctx_count } else { 0 }
			param_idx := i - 1 - info.arg_offset + (if info.has_receiver { 1 } else { 0 }) + arg_shift
			if param_idx >= 0 && param_idx < info.params.len - 1 {
				return true
			}
		}
	}
	return false
}

fn (tc &TypeChecker) spread_elem_compatible(actual &Type, expected &Type) bool {
	clean_expected := unalias_type(expected)
	return tc.receiver_compatible(actual, expected)
		|| tc.type_compatible(actual, expected) || (clean_expected is SumType
		&& tc.direct_sum_assignment_variant_matches(actual, clean_expected))
}

fn (tc &TypeChecker) variadic_spread_arg_compatible(actual &Type, expected_array Array, allow_sum_variant bool) bool {
	actual_elem := array_like_elem_type(unwrap_pointer(actual)) or { return false }
	clean_expected_elem := unalias_type(expected_array.elem_type)
	if clean_expected_elem is Interface {
		clean_actual_elem := unalias_type(actual_elem)
		if clean_actual_elem !is Interface {
			return false
		}
		if clean_actual_elem.name_id != clean_expected_elem.name_id {
			return false
		}
	}
	if clean_expected_elem is SumType {
		clean_actual_elem := unalias_type(actual_elem)
		if clean_actual_elem !is SumType {
			if !allow_sum_variant
				|| !tc.direct_sum_assignment_variant_matches(actual_elem, clean_expected_elem) {
				return false
			}
		} else if clean_actual_elem.name_id != clean_expected_elem.name_id {
			return false
		}
	}
	expected := Type(expected_array)
	if tc.receiver_compatible(actual, expected) || tc.type_compatible(actual, expected) {
		return true
	}
	return tc.spread_elem_compatible(actual_elem, expected_array.elem_type)
}

fn (tc &TypeChecker) fixed_variadic_spread_tail_compatible(actual_elem &Type, expected_array Array) bool {
	expected := Type(expected_array)
	if tc.spread_elem_compatible(actual_elem, expected) {
		return true
	}
	return tc.spread_elem_compatible(actual_elem, expected_array.elem_type)
}

fn (mut tc TypeChecker) check_spread_over_fixed_variadic_tail(call_id flat.NodeId, node flat.Node, info CallInfo, arg_child_idx int, param_idx int) bool {
	if !info.is_variadic || info.params.len == 0 || param_idx < 0
		|| param_idx >= info.params.len - 1 {
		return false
	}
	variadic_raw := info.params[info.params.len - 1]
	variadic_array := if variadic_raw is Array {
		variadic_raw
	} else {
		return false
	}
	spread_id := tc.spread_arg_value(tc.a.child(&node, arg_child_idx)) or { return false }
	actual := tc.resolve_expr(spread_id, variadic_raw)
	actual_elem := array_like_elem_type(unwrap_pointer(actual)) or {
		tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${variadic_raw.name()}`', call_id)
		return true
	}
	for fixed_idx in param_idx .. info.params.len - 1 {
		expected := info.params[fixed_idx]
		if !tc.spread_elem_compatible(actual_elem, expected) {
			tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${expected.name()}`', call_id)
			break
		}
	}
	if !tc.fixed_variadic_spread_tail_compatible(actual_elem, variadic_array) {
		tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${variadic_raw.name()}`', call_id)
	}
	return true
}

fn (tc &TypeChecker) variadic_any_arg_is_scalar(id flat.NodeId) bool {
	if tc.arg_is_spread(id) {
		return false
	}
	if !tc.valid_node_id(id) {
		return false
	}
	if tc.a.nodes[int(id)].kind == .enum_val {
		return false
	}
	actual := tc.resolve_type(id)
	if !variadic_any_arg_has_value(actual) {
		return false
	}
	if _ := array_type_from_receiver(actual) {
		return false
	}
	return true
}

// field_init_struct_param_name returns the struct name of the parameter that a
// shorthand field-init argument initializes. The resolved parameter type is
// preferred over the declaration text, so pointer, option, result and alias
// wrappers around the struct do not hide the initialized struct.
fn field_init_struct_param_name(info CallInfo, param_idx int) ?u32 {
	if param_idx < 0 || param_idx >= info.params.len {
		return none
	}
	mut typ := info.params[param_idx]
	mut seen_aliases := map[u32]bool{}
	for {
		match typ {
			Pointer, OptionType, ResultType {
				typ = typ.base_type
			}
			Alias {
				if typ.source_type_id() in seen_aliases {
					return none
				}
				seen_aliases[typ.source_type_id()] = true
				typ = typ.base_type
			}
			else {
				break
			}
		}
	}
	if typ is Struct && typ.source_type_id() != 0 {
		return typ.source_type_id()
	}
	return none
}

fn call_arg_has_multiple_pointer_layers(target Type) bool {
	mut typ := target
	mut pointer_count := 0
	mut seen_aliases := map[u32]bool{}
	for {
		match typ {
			Alias {
				if typ.source_type_id() in seen_aliases {
					return false
				}
				seen_aliases[typ.source_type_id()] = true
				typ = typ.base_type
			}
			Pointer {
				pointer_count++
				if pointer_count > 1 {
					return true
				}
				typ = typ.base_type
			}
			OptionType, ResultType {
				typ = typ.base_type
			}
			else {
				return false
			}
		}
	}
}

// field_init_struct_field_type substitutes the struct declaration's parameters
// with the arguments in the function parameter before inferring from a field.
fn (tc &TypeChecker) field_init_struct_field_type(struct_name_id u32, param_text_id u32, field_name string) ?u32 {
	syntax := flat.source_type_syntax(comptime_static_unwrap_type_id(param_text_id))
	params := if syntax.application_valid() {
		base := syntax.application_base()
		tc.struct_generic_params[base] or {
			tc.struct_generic_params[tc.qualify_type_name(base)] or { []u32{} }
		}
	} else {
		[]u32{}
	}
	for field in tc.source_struct_field_decls(struct_name_id) {
		if field.name == field_name {
			return subst_generic_text(field.typ, syntax.application_args(), params)
		}
	}
	return none
}

@[inline]
fn (mut tc TypeChecker) specialized_plain_generic_call_info(node flat.Node, info CallInfo) CallInfo {
	if tc.call_has_explicit_generic_type_args(node) {
		return info
	}
	generic_params := tc.declared_fn_generic_params(info.name) or { return info }
	param_texts := tc.fn_param_type_texts.type_ids(info.name) or { return info }
	if generic_params.len == 0 || node.children_count == 0
		|| (node.children_count == 1 && !info.has_receiver)
		|| tc.call_has_explicit_generic_args(node) {
		return info
	}
	return tc.specialize_plain_generic_call_info(node, info, generic_params, param_texts)
}

@[noinline]
fn (mut tc TypeChecker) specialize_plain_generic_call_info(node flat.Node, info CallInfo, generic_params []u32, param_texts []u32) CallInfo {
	saved_generic_decl_file := tc.generic_decl_file
	tc.generic_decl_file = tc.fn_type_files[info.name] or { '' }
	defer {
		tc.generic_decl_file = saved_generic_decl_file
	}
	mut inferred := map[u32]u32{}
	mut inferred_types := map[u32]Type{}
	mut first_param_idx := 0
	if info.has_receiver && param_texts.len > 0 {
		fn_node := tc.a.child_node(&node, 0)
		if fn_node.kind == .selector && fn_node.children_count > 0 {
			recv_id := tc.a.child(fn_node, 0)
			resolved_receiver := tc.resolve_generic_call_arg_type(recv_id)
			// resolve_generic_struct_method has already substituted receiver type
			// arguments. Keep that declared specialization for aliases such as
			// `type Vec4 = vec.Vec4[f32]`; a short struct initializer can otherwise
			// make the expression cache look like `Vec4[int]` from its literal fields.
			actual := if info.name.contains('[') && info.params.len > 0
				&& !generic_semantic_type_has_placeholder(info.params[0])
				&& !tc.type_text_has_generic_placeholder(info.params[0].source_type_id()) {
				info.params[0]
			} else {
				resolved_receiver
			}
			tc.infer_generic_type_text_from_type(param_texts[0], actual, generic_params, mut inferred)
			tc.infer_generic_type_value_from_type(param_texts[0], actual, generic_params, mut inferred_types)
			first_param_idx = 1
		}
	}
	for param_idx in first_param_idx .. param_texts.len {
		arg_idx := param_idx - first_param_idx + 1 + info.arg_offset
		if arg_idx >= node.children_count {
			break
		}
		if info.is_variadic && param_idx == param_texts.len - 1 {
			elem_text := generic_variadic_elem_param_text(param_texts[param_idx])
			for call_arg_idx in arg_idx .. node.children_count {
				arg_id := tc.call_arg_value(tc.a.child(&node, call_arg_idx))
				if spread_id := tc.spread_arg_child(arg_id) {
					actual := tc.resolve_generic_call_arg_type(spread_id)
					tc.infer_generic_type_text_from_type(param_texts[param_idx], actual, generic_params, mut inferred)
					continue
				}
				actual := tc.resolve_generic_call_arg_type(arg_id)
				tc.infer_generic_type_text_from_type(elem_text, actual, generic_params, mut inferred)
			}
			break
		}
		raw_arg := tc.a.child_node(&node, arg_idx)
		arg_id := tc.call_arg_value(tc.a.child(&node, arg_idx))
		arg_node := tc.a.node(arg_id)
		mut actual := tc.short_struct_call_arg_type(raw_arg) or {
			tc.resolve_generic_call_arg_type(arg_id)
		}
		if arg_node.kind == .lambda_expr && param_idx < info.params.len {
			actual = tc.contextual_generic_lambda_type(arg_id, info.params[param_idx], generic_params, inferred_types) or { actual }
		}
		mut param_type_id := trimmed_source_type_id(param_texts[param_idx])
		if raw_arg.kind == .field_init {
			// A shorthand field-init argument to a generic struct parameter
			// (`f(field: value)` for `fn f[T](x Box[T])`) carries no type of its
			// own. Infer `T` from the declared type of the initialized field and
			// the shorthand value, reusing the numeric literal deferral below so
			// that a later argument can still decide the placeholder's type.
			struct_name := field_init_struct_param_name(info, param_idx) or {
				syntax := flat.source_type_syntax(param_type_id)
				if syntax.application_valid() { syntax.application_base() } else { u32(0) }
			}
			mut field_type_id := u32(0)
			if struct_name != 0 {
				if field_type_source_id := tc.field_init_struct_field_type(struct_name, param_type_id, raw_arg.value) {
					symbols := flat.source_type_syntax(field_type_source_id).symbols()
					if generic_params.any(it in symbols) {
						field_type_id = trimmed_source_type_id(field_type_source_id)
					}
				}
			}
			if field_type_id != 0 {
				if is_anonymous_struct_id(raw_arg.typ) {
					// A shorthand with a literal value is parsed as an anonymous
					// aggregate. The initialized field takes its type from the
					// value, not from that aggregate type.
					actual = tc.resolve_generic_call_arg_type(arg_id)
				}
				param_type_id = field_type_id
			}
		}
		mut defer_numeric_literal := false
		if arg_node.kind in [.int_literal, .float_literal]
			&& param_type_id in generic_params {
			for later_param_idx in param_idx + 1 .. param_texts.len {
				later_arg_idx := later_param_idx - first_param_idx + 1 + info.arg_offset
				if trimmed_source_type_id(param_texts[later_param_idx]) != param_type_id
					|| later_arg_idx >= node.children_count {
					continue
				}
				later_id := tc.call_arg_value(tc.a.child(&node, later_arg_idx))
				later_kind := tc.a.node(later_id).kind
				// A later argument that carries a type of its own decides the
				// placeholder. Between untyped numeric literals only a float may
				// override an int, never the other way round: otherwise
				// `f(0.0, 1, 1)` would take `int` from the trailing literal and then
				// reject its own `f64` first argument.
				if later_kind !in [.int_literal, .float_literal]
					|| (arg_node.kind == .int_literal && later_kind == .float_literal) {
					defer_numeric_literal = true
					break
				}
			}
		}
		if !defer_numeric_literal {
			tc.infer_generic_type_text_from_type(param_type_id, actual, generic_params, mut inferred)
			tc.infer_generic_type_value_from_type(param_type_id, actual, generic_params, mut inferred_types)
		}
	}
	mut concrete_args := []u32{cap: generic_params.len}
	mut concrete_types := []Type{cap: generic_params.len}
	for param in generic_params {
		arg_source_id := inferred[param] or { return info }
		concrete_args << arg_source_id
		// Retain the caller-side semantic type. Re-parsing a bare caller type such
		// as `User` in the generic declaration's module would incorrectly turn it
		// into `json2.User`.
		concrete_types << inferred_types[param] or {
			tc.type_from_known_symbol(arg_source_id) or { *tc.parse_type(arg_source_id) }
		}
	}
	// A generic receiver method can also have its own generic parameters, e.g.
	// `fn (v Vec3[T]) mul_scalar[U](u U) Vec3[T]`. The method inference above
	// resolves `U`, while resolve_generic_struct_method has already made the
	// receiver concrete. Retain both substitutions when rebuilding signature
	// text so the receiver's `T` does not become open again.
	mut signature_params := generic_params.clone()
	mut signature_args := []u32{cap: concrete_args.len}
	for i, arg_id in concrete_args {
		signature_args << tc.generic_signature_arg_text(info.name, arg_id, concrete_types[i])
	}
	if info.has_receiver && info.params.len > 0 && param_texts.len > 0 {
		receiver_pattern := flat.source_type_syntax(flat.source_type_id(info.name)).qualifier()
		receiver_syntax := flat.source_type_syntax(receiver_pattern)
		if receiver_syntax.application_valid() {
			receiver_params := receiver_syntax.application_args()
			mut receiver_inferred := map[u32]u32{}
			actual_receiver := unwrap_pointer(info.params[0]).source_type_id()
			tc.infer_generic_type_text_from_text(receiver_pattern, actual_receiver, receiver_params, mut receiver_inferred)
			if receiver_inferred.len == 0 {
				tc.infer_generic_type_text_from_type(param_texts[0], info.params[0], receiver_params, mut receiver_inferred)
			}
			for receiver_param in receiver_params {
				if receiver_param in signature_params {
					continue
				}
				if receiver_arg_id := receiver_inferred[receiver_param] {
					receiver_type := tc.type_from_known_symbol(receiver_arg_id) or {
						*tc.parse_type(receiver_arg_id)
					}
					signature_params << receiver_param
					signature_args << tc.generic_signature_arg_text(info.name, receiver_arg_id,
						receiver_type)
				}
			}
		}
	}
	mut sub_params := []Type{}
	for i, param_type_id in param_texts {
		if flat.source_type_syntax(param_type_id).application_valid()
			&& !(is_fn_type_id(param_type_id) && i < info.params.len) {
			// Named applications such as `Box[T]` lose their arguments in the
			// open parsed type, so retain the textual reconstruction for them.
			// A callback type keeps them (`fn (&Box[T])`), and its text would be
			// parsed again in the declaration's module, where a caller's `Row`
			// can name the declaration's own `Row`: substitute its values.
			sub_params << tc.parse_fn_signature_type(info.name, subst_generic_signature_param_type(param_type_id, signature_args, signature_params))
		} else if i < info.params.len {
			sub_params << tc.substitute_generic_param_type(info.params[i], param_type_id, concrete_types, generic_params)
		} else {
			sub_params << tc.parse_fn_signature_type(info.name, subst_generic_signature_param_type(param_type_id, concrete_args, generic_params))
		}
	}
	ret_text_source_id_3 := tc.fn_ret_type_texts.type_id(info.name) or { u32(0) }
	sub_ret := if ret_text_source_id_3 != 0 {
		ret_syntax := flat.source_type_syntax(ret_text_source_id_3)
		if (ret_syntax.application_valid() && !is_fn_type_id(ret_text_source_id_3))
			|| ret_syntax.paren_prefix() {
			tc.parse_fn_signature_type(info.name, subst_generic_text(ret_text_source_id_3, signature_args, signature_params))
		} else {
			tc.substitute_generic_type_values(info.return_type, concrete_types, generic_params)
		}
	} else {
		tc.substitute_generic_type_values(info.return_type, concrete_types, generic_params)
	}
	return CallInfo{
		name:                 info.name
		params:               sub_params
		shared_params:        info.shared_params.clone()
		return_type:          sub_ret
		has_receiver:         info.has_receiver
		is_variadic:          info.is_variadic
		is_c_variadic:        info.is_c_variadic
		params_known:         true
		has_implicit_veb_ctx: info.has_implicit_veb_ctx
		arg_offset:           info.arg_offset
	}
}

// generic_signature_arg_text spells the inferred argument `arg_id`, of type
// `arg_type`, of a call of the generic function `fn_name` for the textual
// reconstruction of its signature, which is parsed again in the declaration's
// module. A caller's `Row` can name a `Row` of that module there, so such an
// argument is spelled as an explicit `f[Row]` is (`main.Row`).
fn (tc &TypeChecker) generic_signature_arg_text(fn_name string, arg_id u32, arg_type Type) u32 {
	if context_independent_type(arg_id) {
		return arg_id
	}
	locked_id := tc.explicit_generic_concrete_arg_text(arg_id)
	if locked_id == arg_id {
		return arg_id
	}
	expected := arg_type.source_type_id()
	if tc.parse_fn_signature_type(fn_name, arg_id).source_type_id() != expected
		&& tc.parse_fn_signature_type(fn_name, locked_id).source_type_id() == expected {
		return locked_id
	}
	return arg_id
}

fn (mut tc TypeChecker) resolve_generic_call_arg_type(id flat.NodeId) Type {
	node := tc.a.node(id)
	if node.kind == .or_expr && node.children_count > 0 {
		inner := tc.resolve_generic_call_arg_type(tc.a.child(node, 0))
		unwrapped := if inner is ResultType {
			*inner.base_type
		} else if inner is OptionType {
			*inner.base_type
		} else {
			inner
		}
		if !type_contains_unknown(unwrapped) && !generic_semantic_type_has_placeholder(unwrapped) {
			tc.remember_expr_type(id, unwrapped)
			return unwrapped
		}
	}
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		child_id := tc.a.child(node, 0)
		child_type := tc.resolve_generic_call_arg_type(child_id)
		if !type_contains_unknown(child_type) {
			tc.remember_expr_type(id, child_type)
			if name := tc.resolved_fn_value_name(child_id) {
				tc.remember_resolved_fn_value_chain(id, name)
			}
			return child_type
		}
	}
	mut typ := tc.resolve_type(id)
	if type_contains_unknown(typ) && node.kind == .selector && node.children_count > 0 {
		base := tc.a.child_node(node, 0)
		if base.kind == .ident && !tc.ident_resolves_to_value(base.value) {
			method_key := '${base.value}.${node.value}'
			if method_type := tc.fn_type_from_key(method_key) {
				if _ := tc.private_declaration(method_key) {
					tc.record_error_at(.unknown_fn, 'method `${method_key}` is private', id,
						tc.node_value_diagnostic_pos(id))
					return builtin_void_type
				}
				tc.remember_resolved_fn_value(id, method_key)
				tc.remember_expr_type(id, method_type)
				return method_type
			}
			for type_id in tc.static_assoc_type_candidates(base.source_value_id()) {
				qualified_key := '${flat.source_type_name(type_id)}.${node.value}'
				if method_type := tc.fn_type_from_key(qualified_key) {
					if _ := tc.private_declaration(qualified_key) {
						tc.record_error_at(.unknown_fn, 'method `${qualified_key}` is private', id,
							tc.node_value_diagnostic_pos(id))
						return builtin_void_type
					}
					tc.remember_resolved_fn_value(id, qualified_key)
					tc.remember_expr_type(id, method_type)
					return method_type
				}
			}
		}
	}
	if node.kind == .call {
		// A cached generic call type can still be open (`Summary[W]`) when an
		// enclosing generic call asks for its argument type before the nested call
		// itself is checked. Specialize the nested signature from its own arguments
		// first so the enclosing call sees the concrete return application.
		if info0 := tc.resolve_call_info(id, node) {
			if tc.call_generic_params(info0.name).len > 0 {
				info := tc.specialized_plain_generic_call_info(node, info0)
				if info.return_type !is Void && info.return_type !is Unknown {
					typ = info.return_type
					tc.remember_expr_type(id, typ)
				}
			}
		}
	}
	if type_contains_unknown(typ) {
		if node.kind == .call && node.children_count >= 2 {
			callee := tc.a.child_node(node, 0)
			if callee.kind == .selector && callee.value == 'map' {
				elem_type := tc.array_map_return_elem_type(node)
				if elem_type !is Unknown && elem_type !is Void {
					base_id := tc.a.child(callee, 0)
					base_type := tc.selector_fn_base_type(base_id) or { tc.resolve_type(base_id) }
					typ = tc.array_map_result_type_from_receiver(base_type, elem_type)
					tc.remember_expr_type(id, typ)
					return typ
				}
			}
		}
		if node.kind !in [.lambda_expr, .fn_literal] {
			tc.check_node(id)
			typ = tc.cached_expr_type(id) or { tc.resolve_type(id) }
		}
	}
	return typ
}

fn (tc &TypeChecker) array_map_result_type_from_receiver(receiver Type, elem_type Type) Type {
	if fixed := tc.fixed_array_type_from_receiver(unwrap_pointer(receiver)) {
		return Type(ArrayFixed{
			elem_type: tc.intern_type_reference(elem_type)
			len:       fixed.len
			len_expr:  fixed.len_expr
		})
	}
	return Type(Array{ elem_type: tc.intern_type_reference(elem_type) })
}

// contextual_generic_lambda_type resolves a concise lambda body after generic
// types inferred by earlier arguments (including a method receiver) are known.
// This lets `fn (T) U` infer `U` from expressions such as `|value| value.len`.
fn (mut tc TypeChecker) contextual_generic_lambda_type(id flat.NodeId, expected Type, generic_params []u32, inferred_types map[u32]Type) ?Type {
	node := tc.a.node(id)
	if node.kind != .lambda_expr || node.children_count == 0 {
		return none
	}
	expected_fn0 := fn_type_from_type(expected) or { return none }
	param_count := node.children_count - 1
	if expected_fn0.params.len != param_count {
		return none
	}
	mut generic_types := []Type{cap: generic_params.len}
	for param in generic_params {
		generic_types << inferred_types[param] or { unknown_type_quoting_id('unresolved generic', param) }
	}
	expected_fn_type := tc.substitute_generic_type_values(Type(expected_fn0), generic_types, generic_params)
	expected_fn := fn_type_from_type(expected_fn_type) or { return none }
	mut params := []FnParam{cap: param_count}
	mut has_contextual_param := false
	tc.push_scope()
	for i in 0 .. param_count {
		param := tc.a.child_node(node, i)
		param_type := if param.typ != 0 {
			*tc.parse_type(normalize_fn_type_param_type(param.typ))
		} else {
			fn_param_type(expected_fn, i)
		}
		binding_type := if param.typ == 0 {
			fn_compatible_param_type(expected_fn, i)
		} else if param.is_mut && param_type !is Pointer {
			Type(Pointer{
				base_type: tc.intern_type_reference(param_type)
			})
		} else {
			param_type
		}
		slot := explicit_mut_ref_param_slot_type(param, param_type)
		params << FnParam{ typ: tc.intern_type_reference(slot), is_mut: param.is_mut }
		if !type_contains_unknown(binding_type) {
			has_contextual_param = true
		}
		if param.kind == .ident && param.value.len > 0 {
			tc.cur_scope.insert_id(param.name_id(), param.value, binding_type)
		}
	}
	body_type := tc.resolve_type(tc.a.child(node, param_count))
	tc.pop_scope()
	if !has_contextual_param {
		return none
	}
	return Type(FnType{ params: params, return_type: tc.intern_type_reference(body_type) })
}

fn (tc &TypeChecker) call_has_explicit_generic_args(node flat.Node) bool {
	if node.call_type_args().len > 0 {
		return true
	}
	if node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	return fn_node.kind == .index && !tc.call_callee_index_is_value(fn_node, false)
		&& tc.generic_call_type_arg_names(fn_node).len > 0
}

fn (tc &TypeChecker) call_has_explicit_generic_type_args(node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	return fn_node.kind == .index && fn_node.value != 'range'
		&& !tc.call_callee_index_is_value(fn_node, false)
		&& tc.generic_call_type_arg_names(fn_node).len > 0
}

fn (tc &TypeChecker) call_callee_index_is_value(index flat.Node, method_value bool) bool {
	if index.kind != .index || index.children_count == 0 || index.value == 'range' {
		return false
	}
	base_type := unalias_type(tc.resolve_type(tc.a.child(&index, 0)))
	// A void pointer field has no callable element. Its name can also name a
	// generic method, as in window.state[App]().
	return (base_type is Pointer && (method_value || unalias_type(base_type.base_type) !is Void))
		|| base_type is Array || base_type is ArrayFixed || base_type is Map || base_type is String
}

fn generic_variadic_elem_param_text(param_id u32) u32 {
	clean_id := trimmed_source_type_id(param_id)
	shape := flat.source_type_shape(clean_id)
	if !shape.has(.variadic) && !shape.has(.array_type) {
		return clean_id
	}
	return trimmed_source_type_id(flat.source_type_syntax(clean_id).raw_base())
}

fn (tc &TypeChecker) parse_fn_signature_type(name string, typ_id u32) Type {
	if context_independent_type(typ_id) {
		return *tc.parse_type(typ_id)
	}
	decl_file := tc.fn_type_files[name] or { return *tc.parse_type(typ_id) }
	decl_module := tc.fn_type_modules[name] or { tc.file_modules[decl_file] or { tc.cur_module } }
	// A declaration normally lives in its file's module: reuse that file's cached
	// import-aware view instead of forking a checker view for every signature.
	if !isnil(tc.resolution_type_views) && decl_module == (tc.file_modules[decl_file] or { '' }) {
		return tc.parse_resolution_type_in_file(typ_id, decl_file)
	}
	mut scoped := tc.fork_type_parse_view(decl_file, decl_module)
	// Fully qualify symbols owned by the declaration module before parsing the
	// substituted signature. A bare concrete type can belong to the generic
	// call site (notably a type from `main`), so resolution deliberately leaves
	// that spelling bare and the neutral parse context preserves its authority.
	return scoped.parse_resolution_type(typ_id)
}

// fn_signature_type resolves a raw function signature type in its declaration module.
pub fn (tc &TypeChecker) fn_signature_type(name string, typ_id u32) Type {
	return tc.parse_fn_signature_type(name, typ_id)
}

// generic_param_type_text resolves a declared type base in the declaration's
// module and imports, which can differ from those at the generic call site.
fn (tc &TypeChecker) generic_param_type_text(text_id u32) u32 {
	file := if tc.generic_decl_file.len > 0 { tc.generic_decl_file } else { tc.cur_file }
	resolved := tc.resolve_imported_type_text_in_file(text_id, file)
	if flat.source_type_shape(resolved).has(.dotted) {
		return resolved
	}
	if selected_id := tc.resolve_selective_import_type_symbol_in_file_id(resolved, file) {
		return selected_id
	}
	module_name := tc.file_modules[file] or { tc.cur_module }
	if qualified_id := qualify_decl_name_in_module_existing_id(resolved, module_name) {
		if tc.type_symbol_known(qualified_id) {
			return qualified_id
		}
	}
	return resolved
}

fn (mut tc TypeChecker) infer_generic_type_text_from_type(param_id u32, actual Type, generic_params []u32, mut inferred map[u32]u32) {
	clean_id := trimmed_source_type_id(param_id)
	if clean_id == 0 {
		return
	}
	shape := flat.source_type_shape(clean_id)
	syntax := flat.source_type_syntax(clean_id)
	if shape.has(.map_type) {
		if syntax.bracket_closed() && syntax.bracket_base() != 0 && actual is Map {
			tc.infer_generic_type_text_from_type(syntax.bracket_inner(), actual.key_type, generic_params, mut inferred)
			tc.infer_generic_type_text_from_type(syntax.bracket_base(), actual.value_type, generic_params, mut inferred)
		}
		return
	}
	if syntax.tuple_like() && actual is MultiReturn {
		parts := syntax.checker_tuple_components()
		if parts.len == actual.types.len {
			for i, part in parts {
				tc.infer_generic_type_text_from_type(part, actual.types[i], generic_params, mut inferred)
			}
		}
		return
	}
	if shape.has(.pointer) {
		if actual is Pointer {
			tc.infer_generic_type_text_from_type(syntax.raw_base(), actual.base_type, generic_params, mut inferred)
		} else {
			tc.infer_generic_type_text_from_type(syntax.raw_base(), actual, generic_params, mut inferred)
		}
		return
	}
	if shape.has(.mutable_type) || shape.has(.shared_type) {
		tc.infer_generic_type_text_from_type(syntax.raw_base(), actual, generic_params, mut inferred)
		return
	}
	if shape.has(.variadic) || shape.has(.array_type) {
		if actual_array := array_type_from_receiver(actual) {
			tc.infer_generic_type_text_from_type(syntax.raw_base(), actual_array.elem_type, generic_params, mut inferred)
		}
		return
	}
	if shape.has(.channel_type) {
		if actual is Channel {
			tc.infer_generic_type_text_from_type(syntax.raw_base(), actual.elem_type, generic_params,
				mut inferred)
		}
		return
	}
	if shape.has(.thread_type) {
		// A thread handle keeps its payload type in its struct name (`thread string`,
		// see parse_type), so `thread T` binds `T` from that payload.
		if payload := thread_payload_type(actual) {
			tc.infer_generic_type_text_from_type(syntax.raw_base(), tc.parse_type(payload),
				generic_params, mut inferred)
		}
		return
	}
	if shape.has(.leading_bracket) {
		if syntax.bracket_closed() && syntax.bracket_base() != 0 && actual is ArrayFixed {
			tc.infer_generic_type_text_from_type(syntax.bracket_base(), actual.elem_type, generic_params, mut inferred)
		}
		return
	}
	if shape.has(.option_type) {
		if actual is OptionType {
			tc.infer_generic_type_text_from_type(syntax.raw_base(), actual.base_type, generic_params, mut inferred)
		} else {
			tc.infer_generic_type_text_from_type(syntax.raw_base(), actual, generic_params, mut inferred)
		}
		return
	}
	if shape.has(.result_type) {
		if actual is ResultType {
			tc.infer_generic_type_text_from_type(syntax.raw_base(), actual.base_type, generic_params, mut inferred)
		}
		return
	}
	if shape.has(.function_compact) || shape.has(.function_spaced) {
		if actual is FnType {
			tc.infer_generic_fn_type_text_from_type(clean_id, actual, generic_params, mut inferred)
		}
		return
	}
	if syntax.application_valid() {
		actual_id := tc.generic_infer_type_text(actual)
		actual_syntax := flat.source_type_syntax(actual_id)
		param_args := syntax.application_args()
		actual_args := actual_syntax.application_args()
		// The application base is declared source text, so an import alias (`import io as csv`)
		// must be resolved before it can be told apart from a same-named loaded type.
		decl_base := tc.generic_param_type_text(syntax.application_base())
		iface_name := tc.interface_metadata_name(decl_base)
		if iface_name in tc.interface_names {
			if actual_syntax.application_valid() && tc.generic_type_base_matches(decl_base, actual_syntax.application_base())
				&& param_args.len == actual_args.len {
				for i in 0 .. param_args.len {
					tc.infer_generic_type_text_from_text(param_args[i], actual_args[i], generic_params, mut inferred)
				}
				return
			}
			if concrete_args := tc.generic_interface_implementation_type_args(iface_name,
				actual) {
				if param_args.len == concrete_args.len {
					for i in 0 .. param_args.len {
						tc.infer_generic_type_text_from_type(param_args[i], concrete_args[i], generic_params, mut inferred)
					}
					return
				}
			}
		}
		tc.infer_generic_type_text_from_text(clean_id, actual_id, generic_params, mut inferred)
		return
	}
	for param in generic_params {
		if param == clean_id && param !in inferred {
			mut actual_id := tc.generic_infer_type_text(actual)
			if actual_id == flat.source_type_unknown || actual_id == flat.source_type_generic {
				actual_id = clean_id
			}
			inferred[param] = actual_id
			return
		}
	}
}

// thread_payload_type returns the source type id of a thread handle's payload
// (`string` for `thread string`), or none when `actual` is not a typed thread handle.
fn thread_payload_type(actual Type) ?u32 {
	id := actual.source_type_id()
	if !flat.source_type_shape(id).has(.thread_type) {
		return none
	}
	return flat.source_type_syntax(id).raw_base()
}

// infer_generic_reachability_type_args infers generic arguments for a call whose checked type
// cache is unavailable to reachability analysis. Values are source-spelling IDs resolved
// in the declaration's type context.
pub fn (tc &TypeChecker) infer_generic_reachability_type_args(fn_name string, param_id u32, actual Type, generic_params []u32) map[u32]u32 {
	mut inferred := map[u32]u32{}
	clean := trimmed_source_type_id(param_id)
	syntax := flat.source_type_syntax(clean)
	is_callback := syntax.function_fragment()
	is_channel := flat.source_type_shape(clean).has(.channel_type)
	if !is_callback && !syntax.application_valid() && !is_channel {
		return inferred
	}
	file := tc.fn_type_files[fn_name] or { tc.cur_file }
	module_name := tc.fn_type_modules[fn_name] or { tc.cur_module }
	mut view := tc.fork_type_parse_view(file, module_name)
	view.generic_decl_file = file
	if !is_callback && !is_channel
		&& view.interface_metadata_name(view.generic_param_type_text(syntax.application_base())) !in view.interface_names {
		return inferred
	}
	view.infer_generic_type_text_from_type(param_id, actual, generic_params, mut inferred)
	return inferred
}

// infer_generic_type_value_from_type retains the resolved caller-side Type for
// each generic placeholder. The text inference remains useful for reconstructing
// named applications, but semantic substitution must not parse a caller-local or
// canonical qualified name again in the callee's import context.
fn (mut tc TypeChecker) infer_generic_type_value_from_type(param_id u32, actual Type, generic_params []u32, mut inferred map[u32]Type) {
	clean_id := trimmed_source_type_id(param_id)
	if clean_id == 0 {
		return
	}
	shape := flat.source_type_shape(clean_id)
	syntax := flat.source_type_syntax(clean_id)
	if shape.has(.map_type) {
		if syntax.bracket_closed() && syntax.bracket_base() != 0 && actual is Map {
			tc.infer_generic_type_value_from_type(syntax.bracket_inner(), actual.key_type, generic_params, mut inferred)
			tc.infer_generic_type_value_from_type(syntax.bracket_base(), actual.value_type, generic_params, mut inferred)
		}
		return
	}
	if syntax.tuple_like() && actual is MultiReturn {
		parts := syntax.checker_tuple_components()
		if parts.len == actual.types.len {
			for i, part in parts {
				tc.infer_generic_type_value_from_type(part, actual.types[i], generic_params, mut inferred)
			}
		}
		return
	}
	if shape.has(.pointer) {
		if actual is Pointer {
			tc.infer_generic_type_value_from_type(syntax.raw_base(), actual.base_type, generic_params, mut inferred)
		} else {
			tc.infer_generic_type_value_from_type(syntax.raw_base(), actual, generic_params, mut inferred)
		}
		return
	}
	if shape.has(.mutable_type) || shape.has(.shared_type) {
		tc.infer_generic_type_value_from_type(syntax.raw_base(), actual, generic_params, mut inferred)
		return
	}
	if shape.has(.variadic) || shape.has(.array_type) {
		if actual_array := array_type_from_receiver(actual) {
			tc.infer_generic_type_value_from_type(syntax.raw_base(), actual_array.elem_type, generic_params, mut inferred)
		}
		return
	}
	if shape.has(.channel_type) {
		if actual is Channel {
			tc.infer_generic_type_value_from_type(syntax.raw_base(), actual.elem_type, generic_params,
				mut inferred)
		}
		return
	}
	if shape.has(.thread_type) {
		if payload := thread_payload_type(actual) {
			tc.infer_generic_type_value_from_type(syntax.raw_base(), tc.parse_type(payload),
				generic_params, mut inferred)
		}
		return
	}
	if shape.has(.leading_bracket) {
		if syntax.bracket_closed() && syntax.bracket_base() != 0 && actual is ArrayFixed {
			tc.infer_generic_type_value_from_type(syntax.bracket_base(), actual.elem_type, generic_params, mut inferred)
		}
		return
	}
	if shape.has(.option_type) {
		if actual is OptionType {
			tc.infer_generic_type_value_from_type(syntax.raw_base(), actual.base_type, generic_params, mut inferred)
		} else {
			tc.infer_generic_type_value_from_type(syntax.raw_base(), actual, generic_params, mut inferred)
		}
		return
	}
	if shape.has(.result_type) {
		if actual is ResultType {
			tc.infer_generic_type_value_from_type(syntax.raw_base(), actual.base_type, generic_params, mut inferred)
		}
		return
	}
	if shape.has(.function_compact) || shape.has(.function_spaced) {
		// A placeholder bound only by a callback parameter keeps the callback's
		// caller-side type: re-parsing its text in the callee's module would turn
		// a caller's `Row` into a same-named `Row` of the callee.
		if actual is FnType {
			tc.infer_generic_fn_type_value_from_type(clean_id, actual, generic_params, mut inferred)
		}
		return
	}
	if syntax.application_valid() {
		param_args := syntax.application_args()
		actual_syntax := flat.source_type_syntax(tc.generic_infer_type_text(actual))
		actual_args := actual_syntax.application_args()
		decl_base := tc.generic_param_type_text(syntax.application_base())
		iface_name := tc.interface_metadata_name(decl_base)
		if iface_name in tc.interface_names {
			if actual_syntax.application_valid() && tc.generic_type_base_matches(decl_base, actual_syntax.application_base())
				&& param_args.len == actual_args.len {
				for i in 0 .. param_args.len {
					tc.infer_generic_type_value_from_type(param_args[i], *tc.parse_type(actual_args[i]), generic_params, mut inferred)
				}
				return
			}
			if concrete_args := tc.generic_interface_implementation_type_args(iface_name,
				actual) {
				if param_args.len == concrete_args.len {
					for i in 0 .. param_args.len {
						tc.infer_generic_type_value_from_type(param_args[i], concrete_args[i], generic_params, mut inferred)
					}
				}
			}
		}
		return
	}
	for param in generic_params {
		if param == clean_id && param !in inferred {
			inferred[param] = actual
			return
		}
	}
}

// generic_interface_implementation_type_args derives an interface's concrete generic arguments
// from the fields and method signatures of a concrete implementer.
fn (mut tc TypeChecker) generic_interface_implementation_type_args(iface_name_id u32, actual Type) ?[]Type {
	interface_params := tc.interface_generic_params[iface_name_id] or {
		tc.interface_generic_params[tc.qualify_type_name(iface_name_id)] or { return none }
	}
	if interface_params.len == 0 {
		return none
	}
	actual_name := method_type_name(unwrap_pointer(actual))
	if actual_name == 0 {
		return none
	}
	// The interface's own signature texts are not declared in the file of the
	// generic call that is being inferred.
	saved_generic_decl_file := tc.generic_decl_file
	tc.generic_decl_file = ''
	defer {
		tc.generic_decl_file = saved_generic_decl_file
	}
	mut inferred_text := map[u32]u32{}
	mut inferred_types := map[u32]Type{}
	for field in tc.interface_field_list(iface_name_id) {
		actual_field := tc.interface_actual_field(actual_name, field.name) or { continue }
		field_text := field.typ.source_type_id()
		tc.infer_generic_type_text_from_type(field_text, actual_field.typ, interface_params, mut inferred_text)
		tc.infer_generic_type_value_from_type(field_text, actual_field.typ, interface_params, mut inferred_types)
	}
	for method in tc.interface_abstract_method_names(iface_name_id) {
		expected_key := tc.interface_method_signature_key(iface_name_id, method) or { continue }
		actual_info := tc.generic_interface_inference_method(actual_name, method) or { continue }
		expected_params := tc.fn_param_types[expected_key] or { []Type{} }
		expected_param_texts := tc.fn_param_type_texts.type_ids(expected_key) or { []u32{} }
		for i in 1 .. actual_info.params.len {
			if i >= expected_params.len {
				break
			}
			param_text := if i < expected_param_texts.len {
				expected_param_texts[i]
			} else {
				expected_params[i].source_type_id()
			}
			tc.infer_generic_type_text_from_type(param_text, actual_info.params[i], interface_params, mut inferred_text)
			tc.infer_generic_type_value_from_type(param_text, actual_info.params[i], interface_params, mut inferred_types)
		}
		expected_ret := tc.fn_ret_types[expected_key] or { builtin_void_type }
		ret_text := tc.fn_ret_type_texts.type_id(expected_key) or { expected_ret.source_type_id() }
		tc.infer_generic_type_text_from_type(ret_text, actual_info.return_type, interface_params, mut inferred_text)
		tc.infer_generic_type_value_from_type(ret_text, actual_info.return_type, interface_params, mut inferred_types)
	}
	mut concrete_args := []Type{cap: interface_params.len}
	for param in interface_params {
		if inferred_type := inferred_types[param] {
			concrete_args << inferred_type
			continue
		}
		inferred := inferred_text[param] or { return none }
		concrete_args << tc.parse_type(inferred)
	}
	return concrete_args
}

fn (tc &TypeChecker) generic_interface_inference_method(actual_name_id u32, method string) ?CallInfo {
	if info := tc.resolve_generic_struct_method(actual_name_id, method) {
		return info
	}
	if key := tc.concrete_method_signature_key(actual_name_id, method) {
		return tc.call_info(key, true)
	}
	if info := tc.resolve_generic_sum_method(actual_name_id, method) {
		return info
	}
	return none
}

fn (tc &TypeChecker) generic_infer_type_text(actual &Type) u32 {
	if actual is Unknown {
		if actual.placeholder != 0 { return actual.placeholder }
	}
	return actual.source_type_id()
}

fn (tc &TypeChecker) infer_generic_type_text_from_text(param_id u32, actual_id u32, generic_params []u32, mut inferred map[u32]u32) {
	clean := trimmed_source_type_id(param_id)
	actual := trimmed_source_type_id(actual_id)
	if clean == 0 || actual == 0 {
		return
	}
	for param in generic_params {
		if param == clean && param !in inferred {
			inferred[param] = if actual == flat.source_type_unknown || actual == flat.source_type_generic {
				clean
			} else {
				actual
			}
			return
		}
	}
	shape := flat.source_type_shape(clean)
	actual_shape := flat.source_type_shape(actual)
	syntax := flat.source_type_syntax(clean)
	actual_syntax := flat.source_type_syntax(actual)
	if shape.has(.pointer) || actual_shape.has(.pointer) {
		if shape.has(.pointer) && actual_shape.has(.pointer) {
			tc.infer_generic_type_text_from_text(syntax.raw_base(), actual_syntax.raw_base(), generic_params, mut inferred)
		}
		return
	}
	if shape.has(.mutable_type) {
		tc.infer_generic_type_text_from_text(syntax.raw_base(), actual_syntax.pointer_raw_base(), generic_params, mut inferred)
		return
	}
	if shape.has(.variadic) || actual_shape.has(.variadic) {
		if shape.has(.variadic) && actual_shape.has(.variadic) {
			tc.infer_generic_type_text_from_text(syntax.raw_base(), actual_syntax.raw_base(), generic_params, mut inferred)
		}
		return
	}
	if shape.has(.array_type) || actual_shape.has(.array_type) {
		if shape.has(.array_type) && actual_shape.has(.array_type) {
			tc.infer_generic_type_text_from_text(syntax.raw_base(), actual_syntax.raw_base(), generic_params, mut inferred)
		}
		return
	}
	if shape.has(.option_type) || actual_shape.has(.option_type) {
		if shape.has(.option_type) && actual_shape.has(.option_type) {
			tc.infer_generic_type_text_from_text(syntax.raw_base(), actual_syntax.raw_base(), generic_params, mut inferred)
		}
		return
	}
	if shape.has(.result_type) || actual_shape.has(.result_type) {
		if shape.has(.result_type) && actual_shape.has(.result_type) {
			tc.infer_generic_type_text_from_text(syntax.raw_base(), actual_syntax.raw_base(), generic_params, mut inferred)
		}
		return
	}
	if shape.has(.map_type) || actual_shape.has(.map_type) {
		if !shape.has(.map_type) || !actual_shape.has(.map_type)
			|| !syntax.bracket_closed() || !actual_syntax.bracket_closed() {
			return
		}
		tc.infer_generic_type_text_from_text(syntax.bracket_inner(), actual_syntax.bracket_inner(), generic_params, mut inferred)
		tc.infer_generic_type_text_from_text(syntax.bracket_base(), actual_syntax.bracket_base(), generic_params, mut inferred)
		return
	}
	if shape.has(.leading_bracket) || actual_shape.has(.leading_bracket) {
		if !shape.has(.leading_bracket) || !actual_shape.has(.leading_bracket)
			|| !syntax.bracket_closed() || !actual_syntax.bracket_closed()
			|| syntax.bracket_prefix() != actual_syntax.bracket_prefix() {
			return
		}
		tc.infer_generic_type_text_from_text(syntax.bracket_base(), actual_syntax.bracket_base(), generic_params, mut inferred)
		return
	}
	if syntax.application_valid() || actual_syntax.application_valid() {
		decl_base := tc.generic_param_type_text(syntax.application_base())
		param_args := syntax.application_args()
		actual_args := actual_syntax.application_args()
		if !syntax.application_valid() || !actual_syntax.application_valid()
			|| param_args.len != actual_args.len
			|| !tc.generic_type_base_matches(decl_base, actual_syntax.application_base()) {
			return
		}
		for i in 0 .. param_args.len {
			tc.infer_generic_type_text_from_text(param_args[i], actual_args[i], generic_params, mut inferred)
		}
	}
}

fn (mut tc TypeChecker) infer_generic_fn_type_text_from_type(param_id u32, actual FnType, generic_params []u32, mut inferred map[u32]u32) {
	syntax := flat.source_type_syntax(param_id)
	if !syntax.function_closed() {
		return
	}
	for i, part in syntax.checker_function_params() {
		if i >= actual.params.len {
			break
		}
		tc.infer_generic_type_text_from_type(flat.source_type_syntax(part).parameter_type(), fn_compatible_param_type(actual, i), generic_params, mut inferred)
	}
	if syntax.function_result() != 0 {
		tc.infer_generic_type_text_from_type(syntax.function_result(), actual.return_type, generic_params, mut inferred)
	}
}

// infer_generic_fn_type_value_from_type binds the placeholders of a callback
// parameter type, `fn (T) U`, to the caller-side types of the callback passed.
fn (mut tc TypeChecker) infer_generic_fn_type_value_from_type(param_id u32, actual FnType, generic_params []u32, mut inferred map[u32]Type) {
	syntax := flat.source_type_syntax(param_id)
	if !syntax.function_closed() {
		return
	}
	for i, part in syntax.checker_function_params() {
		if i >= actual.params.len {
			break
		}
		tc.infer_generic_type_value_from_type(flat.source_type_syntax(part).parameter_type(), fn_compatible_param_type(actual, i), generic_params, mut inferred)
	}
	if syntax.function_result() != 0 {
		tc.infer_generic_type_value_from_type(syntax.function_result(), actual.return_type, generic_params, mut inferred)
	}
}

// is_fn_type_id reports whether a source spelling is a function type, `fn (A) R`,
// whose brackets belong to its parameter and return types rather than to an
// application of a named generic type.
fn is_fn_type_id(type_id u32) bool {
	shape := flat.source_type_shape(trimmed_source_type_id(type_id))
	return shape.has(.function_compact) || shape.has(.function_spaced)
}

// array_map_return_elem_type supports array map return elem type handling for TypeChecker.
fn (mut tc TypeChecker) array_map_return_elem_type(node flat.Node) Type {
	if node.children_count < 2 {
		return builtin_void_type
	}
	tc.push_array_dsl_scope(node, 'array.map')
	arg_id := tc.call_arg_value(tc.a.child(&node, 1))
	arg := tc.a.node(arg_id)
	if arg.kind == .lambda_expr && arg.children_count > 0 {
		arr := tc.call_receiver_array_type(node) or {
			tc.pop_scope()
			return builtin_void_type
		}
		tc.push_scope()
		for i in 0 .. arg.children_count - 1 {
			param := tc.a.child_node(arg, i)
			if param.kind == .ident && param.value.len > 0 {
				tc.cur_scope.insert_id(param.name_id(), param.value, arr.elem_type)
			}
		}
		body_id := tc.a.child(arg, arg.children_count - 1)
		elem_type := tc.resolve_type(body_id)
		tc.pop_scope()
		tc.pop_scope()
		return elem_type
	}
	// Resolve nested array DSL calls while the outer element binding is visible.
	// Otherwise chained/nested `.map()` expressions retain a provisional
	// `[]unknown` type and poison generic inference at their call site. Lambda
	// bodies are checked separately with their own parameter scope.
	if arg.kind !in [.lambda_expr, .fn_literal] {
		tc.check_node(arg_id)
	}
	mut elem_type := tc.cached_expr_type(arg_id) or { tc.resolve_type(arg_id) }
	if elem_type is Unknown && arg.kind == .selector && arg.children_count > 0 {
		base := tc.a.child_node(arg, 0)
		if base.kind == .ident && base.value == 'it' {
			if base_type := tc.cur_scope.lookup_id(flat.source_type_id('it')) {
				if method_type := tc.builtin_method_value_type(base_type, arg.value) {
					elem_type = method_type
				}
			}
		}
	}
	tc.pop_scope()
	if fn_typ := fn_type_from_type(elem_type) {
		// A literal's body has its own parameters and nested DSL bindings.
		if tc.direct_fn_literal_expr(arg_id) || !tc.expr_uses_ident(arg_id, 'it') {
			return *fn_typ.return_type
		}
	}
	if elem_type is Void || elem_type is Unknown {
		return builtin_void_type
	}
	return elem_type
}

fn (tc &TypeChecker) expr_uses_ident(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len || name == '' {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .ident && node.value == name {
		return true
	}
	if node.kind == .lambda_expr && node.children_count > 1 {
		first := tc.a.child_node(&node, 0)
		if first.kind == .ident && first.value == name {
			return false
		}
	}
	for i in 0 .. node.children_count {
		if tc.expr_uses_ident(tc.a.child(&node, i), name) {
			return true
		}
	}
	return false
}

// array_map_result_borrows_element reports whether a mapper result must be made
// independent before its source array is destroyed. Opaque function values are handled
// conservatively because their body cannot be inspected at the call site.
fn (tc &TypeChecker) array_map_result_borrows_element(node flat.Node) bool {
	if node.children_count < 2 {
		return false
	}
	arg_id := tc.call_arg_value(tc.a.child(&node, 1))
	arg := tc.a.nodes[int(arg_id)]
	if arg.kind == .fn_literal {
		return true
	}
	mut body_id := arg_id
	mut elem_name := 'it'
	if arg.kind == .lambda_expr && arg.children_count > 0 {
		body_id = tc.a.child(&arg, arg.children_count - 1)
		if arg.children_count > 1 {
			param := tc.a.child_node(&arg, 0)
			if param.kind == .ident && param.value.len > 0 {
				elem_name = param.value
			}
		}
	} else if _ := fn_type_from_type(tc.resolve_type(arg_id)) {
		return true
	}
	return tc.array_map_expr_references_ident(body_id, elem_name)
		&& !tc.ownership_expr_creates_owned_value(body_id)
}

fn (tc &TypeChecker) array_map_expr_references_ident(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) || name == '' {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .ident && node.value == name {
		return true
	}
	if node.kind == .lambda_expr && node.children_count > 1 {
		first := tc.a.child_node(&node, 0)
		if first.kind == .ident && first.value == name {
			return false
		}
	}
	for i in 0 .. node.children_count {
		if tc.array_map_expr_references_ident(tc.a.child(&node, i), name) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) array_contains_elem_type(base_node flat.Node, array_type Array) Type {
	if base_node.kind == .selector && base_node.value == 'args' && base_node.children_count > 0 {
		parent := tc.a.child_node(&base_node, 0)
		if parent.kind == .ident && parent.value == 'os' {
			return builtin_string_type
		}
	}
	return *array_type.elem_type
}

fn (tc &TypeChecker) is_os_args_contains_call(node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.value != 'contains' || fn_node.children_count == 0 {
		return false
	}
	base_node := tc.a.child_node(fn_node, 0)
	if base_node.kind != .selector || base_node.value != 'args' || base_node.children_count == 0 {
		return false
	}
	parent := tc.a.child_node(base_node, 0)
	return parent.kind == .ident && parent.value == 'os'
}

fn (tc &TypeChecker) pointer_builtin_method_call_info(base_type Type, method string) ?CallInfo {
	receiver := pointer_builtin_receiver_type_id(base_type)
	if receiver == 0 {
		return none
	}
	if receiver in [flat.source_type_charptr, flat.source_type_byteptr] && method in [
		'vstring',
		'vstring_with_len',
	] {
		mut params := tarr1(base_type)
		if method == 'vstring_with_len' {
			params << builtin_int_type
		}
		return CallInfo{
			name:         '${flat.source_type_name(receiver)}.${method}'
			params:       params
			return_type:  builtin_string_type
			has_receiver: true
			params_known: true
		}
	}
	if receiver in [flat.source_type_byteptr, flat.source_type_voidptr] && method == 'vbytes' {
		return CallInfo{
			name:         '${flat.source_type_name(receiver)}.${method}'
			params:       [base_type, builtin_int_type]
			return_type:  Type(Array{
				elem_type: tc.intern_type_reference(Type(u8_))
			})
			has_receiver: true
			params_known: true
		}
	}
	if receiver == flat.source_type_voidptr && method == 'hex_full' {
		return CallInfo{
			name:         'voidptr.hex_full'
			params:       [base_type]
			return_type:  builtin_string_type
			has_receiver: true
			params_known: true
		}
	}
	return none
}

fn pointer_builtin_receiver_type_id(typ &Type) u32 {
	if typ is Alias {
		if typ.source_type_id() in [flat.source_type_charptr, flat.source_type_byteptr,
			flat.source_type_voidptr] {
			return typ.source_type_id()
		}
		return pointer_builtin_receiver_type_id(typ.base_type)
	}
	if typ is Pointer {
		base := *typ.base_type
		if base is Alias {
			return pointer_builtin_receiver_type_id(base)
		}
		if base is Char {
			return flat.source_type_charptr
		}
		if base is Void {
			return flat.source_type_voidptr
		}
		if base is Primitive && base.source_type_id() == flat.source_type_u8 {
			return flat.source_type_byteptr
		}
	}
	if typ is Primitive && typ.source_type_id() == flat.source_type_u8 {
		return flat.source_type_byteptr
	}
	return 0
}

// min_required_arg_count supports min required arg count handling for TypeChecker.
fn (tc &TypeChecker) min_required_arg_count(info CallInfo) int {
	if info.is_variadic && info.params.len > 0 {
		return info.params.len - 1
	}
	mut n := info.params.len
	for n > 0 {
		param := info.params[n - 1]
		if param is OptionType || tc.is_params_struct_type(param) {
			n--
			continue
		}
		break
	}
	return n
}

fn c_variadic_fixed_param_count(info CallInfo) int {
	if info.is_c_variadic && info.params.len > 0 && info.params[info.params.len - 1] is Array {
		return info.params.len - 1
	}
	return info.params.len
}

fn (tc &TypeChecker) is_params_struct_type(typ &Type) bool {
	if typ is Struct {
		if typ.source_type_id() in tc.params_structs {
			return true
		}
		syntax := flat.source_type_syntax(typ.source_type_id())
		if syntax.application_valid()
			&& (syntax.application_base() in tc.params_structs
				|| flat.source_type_syntax(syntax.application_base()).unqualified() in tc.params_structs) {
			return true
		}
		qname := tc.qualify_type_name(typ.source_type_id())
		return qname in tc.params_structs
	}
	if typ is Alias {
		return tc.is_params_struct_type(typ.base_type)
	}
	// A `&Cfg` param (pointer to an `@[params]` struct, e.g. `audio.setup(desc
	// &C.saudio_desc)`) is still optional: a zero-arg or `key: value` call
	// constructs a default and passes its address, matching v1.
	if typ is Pointer {
		return tc.is_params_struct_type(typ.base_type)
	}
	return false
}

// call_arg_needs_array_dsl_scope updates call arg needs array dsl scope state for TypeChecker.
fn (tc &TypeChecker) call_arg_needs_array_dsl_scope(name string, param_idx int) bool {
	return param_idx == 1 && is_array_dsl_call_name(name)
}

fn (tc &TypeChecker) array_dsl_fn_arg_compatible(node flat.Node, info CallInfo, param_idx int, actual &Type) bool {
	if param_idx != 1 {
		return false
	}
	if info.name == 'array.count' {
		return array_count_dsl_predicate_compatible(actual)
	}
	if !is_array_filter_or_map_call_name(info.name) {
		return false
	}
	fn_typ := fn_type_from_type(actual) or { return false }
	if fn_typ.params.len != 1 {
		return false
	}
	arr := tc.call_receiver_array_type(node) or { return false }
	param := fn_compatible_param_type(fn_typ, 0)
	if !tc.receiver_compatible(param, arr.elem_type)
		&& !tc.receiver_compatible(arr.elem_type, param) {
		return false
	}
	if is_array_filter_call_name(info.name) {
		return tc.type_compatible(fn_typ.return_type, builtin_bool_type)
	}
	return true
}

fn array_count_dsl_predicate_compatible(actual &Type) bool {
	if actual is Alias {
		return array_count_dsl_predicate_compatible(actual.base_type)
	}
	return actual is Primitive
}

// is_array_dsl_call_name reports whether is array dsl call name applies in types.
fn is_array_dsl_call_name(name string) bool {
	if name.len < 9 || name.len > 12 || !has_array_dot_prefix(name) {
		return false
	}
	start := 'array.'.len
	len := name.len - start
	return match len {
		3 {
			(name[start] == `a` && ((name[start + 1] == `n` && name[start + 2] == `y`)
				|| (name[start + 1] == `l` && name[start + 2] == `l`)))
				|| (name[start] == `m` && name[start + 1] == `a` && name[start + 2] == `p`)
		}
		4 {
			name[start] == `s` && name[start + 1] == `o` && name[start + 2] == `r`
				&& name[start + 3] == `t`
		}
		5 {
			name[start] == `c` && name[start + 1] == `o` && name[start + 2] == `u`
				&& name[start + 3] == `n` && name[start + 4] == `t`
		}
		6 {
			(name[start] == `f` && name[start + 1] == `i` && name[start + 2] == `l`
				&& name[start + 3] == `t` && name[start + 4] == `e` && name[start + 5] == `r`)
				|| (name[start] == `s` && name[start + 1] == `o` && name[start + 2] == `r`
					&& name[start + 3] == `t` && name[start + 4] == `e` && name[start + 5] == `d`)
		}
		else {
			false
		}
	}
}

fn has_array_dot_prefix(name string) bool {
	return name[0] == `a` && name[1] == `r` && name[2] == `r` && name[3] == `a` && name[4] == `y`
		&& name[5] == `.`
}

fn is_array_filter_or_map_call_name(name string) bool {
	if name.len != 9 && name.len != 12 {
		return false
	}
	if !has_array_dot_prefix(name) {
		return false
	}
	start := 'array.'.len
	if name.len == 9 {
		return name[start] == `m` && name[start + 1] == `a` && name[start + 2] == `p`
	}
	return is_array_filter_method_name(name, start)
}

fn is_array_filter_call_name(name string) bool {
	return name.len == 12 && has_array_dot_prefix(name)
		&& is_array_filter_method_name(name, 'array.'.len)
}

fn is_array_filter_method_name(name string, start int) bool {
	return name[start] == `f` && name[start + 1] == `i` && name[start + 2] == `l`
		&& name[start + 3] == `t` && name[start + 4] == `e` && name[start + 5] == `r`
}

fn array_insert_prepend_many_param_idx(name string) int {
	if name.len != 12 && name.len != 13 {
		return -1
	}
	if !has_array_dot_prefix(name) {
		return -1
	}
	start := 'array.'.len
	if name.len == 12 {
		if name[start] == `i` && name[start + 1] == `n` && name[start + 2] == `s`
			&& name[start + 3] == `e` && name[start + 4] == `r` && name[start + 5] == `t` {
			return 2
		}
		return -1
	}
	if name[start] == `p` && name[start + 1] == `r` && name[start + 2] == `e`
		&& name[start + 3] == `p` && name[start + 4] == `e` && name[start + 5] == `n`
		&& name[start + 6] == `d` {
		return 1
	}
	return -1
}

fn is_map_keys_values_call_name(name string) bool {
	if name.len != 8 && name.len != 10 {
		return false
	}
	if name[0] != `m` || name[1] != `a` || name[2] != `p` || name[3] != `.` {
		return false
	}
	if name.len == 8 {
		return name[4] == `k` && name[5] == `e` && name[6] == `y` && name[7] == `s`
	}
	return name[4] == `v` && name[5] == `a` && name[6] == `l` && name[7] == `u` && name[8] == `e`
		&& name[9] == `s`
}

// call_explicit_arg_count updates call explicit arg count state for types.
fn call_explicit_arg_count(node flat.Node) int {
	if node.children_count <= 1 {
		return 0
	}
	mut n := 0
	for i in 1 .. node.children_count {
		if int(node.children_start) + i < 0 {
			continue
		}
		n++
	}
	return n
}

// push_array_dsl_scope updates push array dsl scope state for TypeChecker.
fn (mut tc TypeChecker) push_array_dsl_scope(node flat.Node, name string) {
	tc.push_scope()
	arr := tc.call_receiver_array_type(node) or { return }
	if is_array_sort_dsl_call_name(name) {
		tc.cur_scope.insert_id(flat.source_type_id('a'), 'a', arr.elem_type)
		tc.cur_scope.insert_id(flat.source_type_id('b'), 'b', arr.elem_type)
		return
	}
	tc.cur_scope.insert_id(flat.source_type_id('it'), 'it', arr.elem_type)
}

fn is_array_sort_dsl_call_name(name string) bool {
	if name.len != 10 && name.len != 12 {
		return false
	}
	if !has_array_dot_prefix(name) {
		return false
	}
	start := 'array.'.len
	if name[start] != `s` || name[start + 1] != `o` || name[start + 2] != `r`
		|| name[start + 3] != `t` {
		return false
	}
	return name.len == 10 || (name[start + 4] == `e` && name[start + 5] == `d`)
}

// call_binds_implicit_it reports whether the arguments of `call` see the implicit
// `it` of an array DSL call (`arr.filter(it > 0)`), as push_array_dsl_scope binds
// it: a `filter`, `map`, `any`, `all` or `count` call on an array receiver. A
// user-defined method with one of these names does not bind `it`.
pub fn (tc &TypeChecker) call_binds_implicit_it(call flat.Node) bool {
	dsl_name := tc.unresolved_array_dsl_call_name(call)
	if dsl_name.len == 0 || is_array_sort_dsl_call_name(dsl_name) {
		return false
	}
	if _ := tc.call_receiver_array_type(call) {
		return true
	}
	return false
}

// call_receiver_array_type updates call receiver array type state for TypeChecker.
fn (tc &TypeChecker) call_receiver_array_type(node flat.Node) ?Array {
	if node.children_count == 0 {
		return none
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return none
	}
	base_id := tc.a.child(fn_node, 0)
	base_node := tc.a.nodes[int(base_id)]
	if base_node.kind == .selector {
		if declared := tc.selector_declared_value_type(base_node) {
			if arr := call_receiver_array_from_type(declared) {
				return arr
			}
		}
	}
	if resolved := tc.expr_type(base_id) {
		if arr := call_receiver_array_from_type(resolved) {
			return arr
		}
	}
	if base_node.typ != 0 {
		if arr := call_receiver_array_from_type(tc.parse_resolution_type(base_node.typ)) {
			return arr
		}
	}
	if arr := call_receiver_array_from_type(tc.resolve_type(base_id)) {
		return arr
	}
	return none
}

fn (tc &TypeChecker) enclosing_array_dsl_ident_type(id flat.NodeId, name string) ?Type {
	if name !in ['it', 'a', 'b'] {
		return none
	}
	mut current := id
	mut parent_id := tc.direct_parent_id(current)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .call {
			dsl_name := tc.unresolved_array_dsl_call_name(parent)
			// The DSL binding applies only to call arguments. An `it` used in the
			// receiver of a nested DSL call still belongs to the enclosing DSL.
			in_call_argument := parent.children_count > 1 && current != tc.a.child(parent, 0)
			if dsl_name.len > 0 && in_call_argument {
				is_sort_ident := is_array_sort_dsl_call_name(dsl_name) && name in [
					'a',
					'b',
				]
				if (name == 'it' && !is_array_sort_dsl_call_name(dsl_name)) || is_sort_ident {
					arr := tc.call_receiver_array_type(parent) or { return none }
					return *arr.elem_type
				}
			}
		}
		if parent.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			break
		}
		current = parent_id
		parent_id = tc.direct_parent_id(current)
	}
	return none
}

fn call_receiver_array_from_type(typ Type) ?Array {
	return match typ {
		Array {
			typ
		}
		ArrayFixed {
			Array{
				elem_type: typ.elem_type
			}
		}
		Alias {
			call_receiver_array_from_type(typ.base_type)
		}
		Pointer {
			call_receiver_array_from_type(typ.base_type)
		}
		else {
			none
		}
	}
}

// call_arg_value updates call arg value state for TypeChecker.
fn (tc &TypeChecker) call_arg_value(id flat.NodeId) flat.NodeId {
	if int(id) < 0 {
		return id
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .field_init && node.children_count > 0 {
		return tc.a.child(&node, 0)
	}
	return id
}

fn (tc &TypeChecker) short_struct_call_arg_type(node flat.Node) ?Type {
	if node.kind != .field_init || !is_anonymous_struct_id(node.typ) {
		return none
	}
	typ := tc.parse_type(node.typ)
	if typ is Struct {
		return typ
	}
	return none
}

fn (tc &TypeChecker) spread_arg_child(id flat.NodeId) ?flat.NodeId {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return none
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .prefix && node.value == '...' && node.children_count > 0 {
		return tc.a.child(&node, 0)
	}
	return none
}

fn (tc &TypeChecker) nonvariadic_spread_extra_arg_count(node flat.Node, info CallInfo, recv_extra int) int {
	mut extra := 0
	mut logical_arg_idx := 0
	for i in 1 + info.arg_offset .. node.children_count {
		if tc.a.child_node(&node, i).kind == .field_init {
			continue
		}
		arg_id := tc.call_arg_value(tc.a.child(&node, i))
		if _ := tc.spread_arg_child(arg_id) {
			param_idx := logical_arg_idx + recv_extra
			count := info.params.len - param_idx
			if count > 1 {
				extra += count - 1
			}
			if count > 0 {
				logical_arg_idx += count
				continue
			}
		}
		logical_arg_idx++
	}
	return extra
}

// receiver_compatible supports receiver compatible handling for TypeChecker.
fn (tc &TypeChecker) receiver_compatible(actual &Type, expected &Type) bool {
	if tc.type_compatible(actual, expected) {
		return true
	}
	// Check the generic-base relaxation before the pointer fallbacks: it unwraps
	// pointers itself, so a bare `&Box{...}` literal still matches an expected
	// `&Box[int]` (while `&Box[string]` vs `&Box[int]` stays rejected).
	if tc.generic_receiver_base_match(actual, expected) {
		return true
	}
	if expected is Pointer {
		if actual is Pointer {
			if expected.base_type is Alias && expected.base_type.base_type is Pointer {
				return tc.type_compatible(actual, expected.base_type.base_type)
			}
			return false
		}
		if expected.base_type is Pointer {
			return false
		}
		return tc.type_compatible(actual, expected.base_type)
	}
	if actual is Pointer {
		return tc.pointer_base_value_compatible(actual.base_type, expected)
	}
	return false
}

// call_arg_embeds_expected reports whether the argument type `actual` (a struct, or a
// reference to one) embeds the expected struct type at the same reference depth.
fn (tc &TypeChecker) call_arg_embeds_expected(actual Type, expected Type) bool {
	actual_depth, actual_base := type_pointer_depth_and_base(actual)
	expected_depth, expected_base := type_pointer_depth_and_base(expected)
	if actual_depth != expected_depth || actual_depth > 1 || unalias_type(actual_base) !is Struct
		|| unalias_type(expected_base) !is Struct {
		return false
	}
	return tc.receiver_embeds(actual_base, expected_base)
}

fn (tc &TypeChecker) method_receiver_compatible(actual &Type, expected &Type, method_name string) bool {
	if tc.receiver_compatible(actual, expected) {
		return true
	}
	// A method receiver rendered as the bare/unqualified generic form (`Vec3[T]`)
	// matches the declaring module's qualified form (`vec.Vec3[T]`) — same generic,
	// only the module qualifier differs. This arises when an operator-overload result
	// on an aliased generic instance (`type Vec = vec.Vec3[f64]`) is re-checked in the
	// annotate pass with an unqualified receiver spelling.
	if tc.generic_receiver_qualifier_mismatch(actual, expected) {
		return true
	}
	actual_depth, actual_base := type_pointer_depth_and_base(actual)
	expected_depth, expected_base := type_pointer_depth_and_base(expected)
	// C receiver lowering can dereference a pointer for a value receiver, but it
	// does not adjust depth when both the actual and expected receivers are pointers.
	if actual_depth == 1 && expected_depth == 0 && (tc.type_compatible(actual_base, expected_base)
		|| tc.generic_receiver_base_match(actual_base, expected_base)
		|| tc.receiver_embeds(actual_base, expected_base)) {
		return true
	}
	// Runtime array builtins are declared with the internal `array` receiver, which is
	// represented here as `[]void`. Keep that erasure scoped to raw `array.*`
	// methods; user receivers like `fn (xs []void) touch()` must not accept `[]int`.
	if checker_is_raw_collection_method_name(method_name, 'array.') && actual is Array
		&& expected is Array && expected.elem_type is Void {
		return true
	}
	return false
}

// is_locally_declared_bare_type reports whether the bare `name_id` is a type declared in
// the current program (main module), which is bare-keyed in the type tables. Such a name
// denotes that local type, not an unqualified spelling of some other module's type.
pub fn (tc &TypeChecker) is_locally_declared_bare_type(name_id u32) bool {
	return name_id in tc.structs || name_id in tc.interface_names || tc.sum_types.contains(name_id)
		|| name_id in tc.enum_names || name_id in tc.flag_enums || tc.type_aliases.contains(name_id)
}

// qualifier_relaxed_type_name_match reports whether `a` and `b` name the same type
// allowing ONLY a missing module qualifier on one side: they are equal, or one is the
// unqualified spelling of the other (`Vec3` vs `vec.Vec3`). Two *different* qualified
// names that merely share a short name (`a.Box` vs `b.Box`, `foo.User` vs `bar.User`)
// are distinct types and do NOT match. A bare name that is itself a locally-declared
// type (`User` alongside another module's `foo.User`) denotes that local type, so it
// does NOT match a qualified name from a different module.
fn (tc &TypeChecker) qualifier_relaxed_type_name_match(a_id u32, b_id u32) bool {
	if a_id == b_id {
		return true
	}
	a_qualified := flat.source_type_shape(a_id).has(.dotted)
	b_qualified := flat.source_type_shape(b_id).has(.dotted)
	// Both bare (but unequal) or both qualified (but unequal) name different types.
	if a_qualified == b_qualified {
		return false
	}
	if flat.source_type_syntax(a_id).unqualified() != flat.source_type_syntax(b_id).unqualified() {
		return false
	}
	bare := if a_qualified { b_id } else { a_id }
	qualified := if a_qualified { a_id } else { b_id }
	qualifier := flat.source_type_syntax(qualified).qualifier()
	// A locally-declared bare type only relaxes to a qualified name that is its own
	// main spelling; against another module's same-short-named type it is distinct.
	if qualifier != checker_tail_source_main && qualifier != 0
		&& tc.is_locally_declared_bare_type(bare) {
		return false
	}
	return true
}

// generic_receiver_qualifier_mismatch accepts a method receiver that differs from
// the declared receiver ONLY by a missing module qualifier on the same generic form
// (`Vec3[T]` vs `vec.Vec3[T]`, or `Vec3[int]` vs `vec.Vec3[int]`). It requires the base
// and every generic argument to be qualifier-relaxed matches (an unqualified spelling
// of the same qualified name), and the base to be a known generic struct, so it never
// conflates two different instantiations (`Vec3[string]` vs `vec.Vec3[int]`), two
// different modules' same-short-named types (`a.Box[int]` vs `b.Box[int]`,
// `Vec[foo.User]` vs `Vec[bar.User]`), or non-generic types.
fn (tc &TypeChecker) generic_receiver_qualifier_mismatch(actual &Type, expected &Type) bool {
	if (actual is Pointer) != (expected is Pointer) {
		return false
	}
	a_full := unwrap_pointer(actual).source_type_id()
	e_full := unwrap_pointer(expected).source_type_id()
	if a_full == e_full || a_full == 0 || e_full == 0 {
		return false
	}
	a_syntax := flat.source_type_syntax(a_full)
	e_syntax := flat.source_type_syntax(e_full)
	a_args := a_syntax.application_args()
	e_args := e_syntax.application_args()
	if !a_syntax.application_valid() || !e_syntax.application_valid()
		|| a_args.len != e_args.len || a_args.len == 0 {
		return false
	}
	a_base := a_syntax.application_base()
	e_base := e_syntax.application_base()
	if !tc.qualifier_relaxed_type_name_match(a_base, e_base) {
		return false
	}
	for i in 0 .. a_args.len {
		if !tc.qualifier_relaxed_type_name_match(a_args[i], e_args[i]) {
			return false
		}
	}
	short := flat.source_type_syntax(e_base).unqualified()
	return e_base in tc.struct_generic_params
		|| a_base in tc.struct_generic_params
		|| short in tc.struct_generic_params
}

// generic_receiver_base_match relaxes compatibility between two same-base generic
// struct types when at least one side is the open/bare generic form — a bare
// `Vec4{...}` literal specializing to the expected `Vec4[f32]`, or a concrete
// `Vec4[f32]` value matching the open `Vec4` / `Vec4[T]` method-receiver form.
//
// It deliberately does NOT relax two *different concrete* instantiations. Because
// `receiver_compatible` is also used for ordinary call arguments, field inits,
// array literals, and expected-type propagation, conflating them would let
// `Box[string]` satisfy an expected `Box[int]` and emit incompatible C structs.
fn (tc &TypeChecker) generic_receiver_base_match(actual &Type, expected &Type) bool {
	// Both sides must share pointer shape before unwrapping: a `&Box{...}` value must
	// not satisfy an expected `Box[int]` value. The C argument path only
	// auto-dereferences when the actual/expected type names match exactly, so the bare
	// `Box` vs `Box[int]` mismatch would otherwise be emitted as a pointer where a value
	// is required. (A pointer receiver on a value-receiver method is handled by
	// receiver_compatible's pointer fallbacks, not here.)
	if (actual is Pointer) != (expected is Pointer) {
		return false
	}
	a_full := unwrap_pointer(actual).source_type_id()
	e_full := unwrap_pointer(expected).source_type_id()
	a := strip_generic_args_id(a_full)
	if a == 0 || a != strip_generic_args_id(e_full) {
		return false
	}
	if !(a in tc.struct_generic_params || tc.sum_params_for_base(a).len > 0) {
		return false
	}
	if a_full == e_full {
		return false
	}
	// Reject two *different concrete* instantiations (`Box[string]` vs `Box[int]`),
	// which produce incompatible C structs. Relax only when at least one side is
	// the open/bare generic form: a bare `Box{...}` literal specializing to the
	// expected `Box[int]`, or a concrete `Box[int]` value matching the open
	// `Box`/`Box[T]` method-receiver form.
	if tc.is_concrete_generic_instance(a_full) && tc.is_concrete_generic_instance(e_full) {
		return false
	}
	return true
}

// is_concrete_generic_instance reports whether `name` is a fully concrete generic
// instantiation (e.g. `Box[int]`), as opposed to the bare base (`Box`) or an open
// parameter form (`Box[T]`).
fn (tc &TypeChecker) is_concrete_generic_instance(name_id u32) bool {
	syntax := flat.source_type_syntax(name_id)
	if !syntax.application_valid() {
		return false
	}
	return tc.generic_args_are_concrete(syntax.application_args())
}

// bare_generic_literal_adopts reports whether a struct literal written as the bare
// generic base (`Box{...}`, no type args) should adopt the concrete `expected`
// instance (`Box[int]`, optionally behind a pointer). The base short-names must match
// and the base must be a known generic struct, so a non-generic same-named struct is
// left to ordinary checking.
fn (tc &TypeChecker) bare_generic_literal_adopts(lit_id u32, expected &Type) bool {
	if lit_id == 0 || flat.source_type_shape(lit_id).has(.bracketed) {
		return false
	}
	syntax := flat.source_type_syntax(unwrap_pointer(expected).source_type_id())
	base_id := syntax.application_base()
	short_id := flat.source_type_syntax(base_id).unqualified()
	if !syntax.application_valid() || short_id != flat.source_type_syntax(lit_id).unqualified() {
		return false
	}
	return base_id in tc.struct_generic_params
		|| short_id in tc.struct_generic_params
}

// is_anonymous_struct_id checks the unqualified source spelling for an anonymous struct name.
fn is_anonymous_struct_id(name_id u32) bool {
	return flat.source_type_query(flat.source_type_syntax(name_id).unqualified()).has(.anon_struct_prefix)
}

// is_anonymous_struct_name checks a spelling at a textual name boundary. The
// unqualified spelling is the raw text after the last `.`; its prefix is tested
// on the text, as the spelling query does, without interning the name.
fn is_anonymous_struct_name(name string) bool {
	return short_name_view(name).starts_with('AnonStruct_')
}

// is_anonymous_aggregate_name checks the unqualified spelling of an aggregate name.
fn is_anonymous_aggregate_name(name string) bool {
	short := short_name_view(name)
	return short.starts_with('AnonStruct_') || short.starts_with('AnonUnion_')
}

// is_synthesized_anon_struct reports whether `name` is an anonymous aggregate the
// parser made up, rather than a type a user happened to name `AnonStruct_...`. Only
// the former may be adopted as the type of a bare `struct { ... }` literal: adopting a
// user-declared one lets `holder.consume(struct { x: 42 })` reach a private type of
// another module that the caller could not have named.
fn (tc &TypeChecker) is_synthesized_anon_struct(name_id u32) bool {
	short_id := flat.source_type_syntax(name_id).unqualified()
	return tc.a.synthesized_anon_struct_types[short_id]
}

fn is_anonymous_union_literal_id(name_id u32) bool {
	return name_id == checker_source_union
		|| flat.source_type_query(flat.source_type_syntax(name_id).unqualified()).has(.anon_union_prefix)
}

fn (tc &TypeChecker) is_contextual_anonymous_struct_literal(name_id u32) bool {
	if name_id in [checker_source_struct, checker_source_union] { return true }
	query := flat.source_type_query(flat.source_type_syntax(name_id).unqualified())
	return query.has(.anon_struct_prefix)
		|| (query.has(.anon_union_prefix)
			&& tc.a.contextual_anon_struct_types[flat.source_type_syntax(name_id).unqualified()])
}

fn (mut tc TypeChecker) anonymous_struct_literal_compatible(node flat.Node, expected Type) bool {
	struct_type := struct_type_from_type(expected) or { return false }
	if !tc.is_synthesized_anon_struct(struct_type.source_type_id()) {
		return false
	}
	if is_anonymous_union_literal_id(node.source_value_id()) && struct_type.source_type_id() !in tc.unions {
		return false
	}
	fields := tc.struct_fields_for_init(struct_type.source_type_id())
	for i in 0 .. node.children_count {
		field := tc.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count == 0 {
			return false
		}
		mut field_type := builtin_void_type
		if field.value.len > 0 {
			field_type = tc.struct_field_type(struct_type.source_type_id(), field.value) or { return false }
		} else if i < fields.len {
			field_type = fields[i].typ
		} else {
			return false
		}
		value_id := tc.a.child(field, 0)
		actual := tc.resolve_expr(value_id, field_type)
		if !tc.expr_compatible(value_id, actual, field_type)
			&& !tc.pointer_value_compatible(actual, field_type) {
			return false
		}
	}
	return true
}

// generic_literal_fields_compatible checks a bare generic struct literal's named
// field initializers against the expected concrete instantiation (`Box[int]`),
// substituting the struct's type parameters into each field's declared type. It
// returns false only on a *definite* mismatch (e.g. `Box{v: 'str'}` for `Box[int]`),
// so a clearly-unrelated literal yields a clean checker error instead of adopting the
// type and emitting broken C; unresolvable fields stay lenient.
fn (mut tc TypeChecker) generic_literal_fields_compatible(node flat.Node, expected Type) bool {
	syntax := flat.source_type_syntax(unwrap_pointer(expected).source_type_id())
	if !syntax.application_valid() {
		return true
	}
	e_base := syntax.application_base()
	e_short := flat.source_type_syntax(e_base).unqualified()
	e_args := syntax.application_args()
	params := tc.struct_generic_params[e_base] or {
		tc.struct_generic_params[e_short] or { return true }
	}
	if params.len != e_args.len {
		return true
	}
	fields := tc.structs[e_base] or { tc.structs[e_short] or { return true } }
	for i in 0 .. node.children_count {
		fi := tc.a.child_node(&node, i)
		if fi.kind != .field_init || fi.children_count == 0 {
			continue
		}
		mut decl_typ := builtin_void_type
		mut found := false
		if fi.value.len > 0 {
			// Named initializer (`Box{v: 'x'}`): match by field name.
			for f in fields {
				if f.name == fi.value {
					decl_typ = f.typ
					found = true
					break
				}
			}
		} else if i < fields.len {
			// Positional initializer (`Box{'x'}`): the parser emits a `field_init` with
			// an empty name, so match by field order like `check_struct_init` does.
			decl_typ = fields[i].typ
			found = true
		}
		if !found {
			continue
		}
		sub := tc.substitute_generic_type(decl_typ, e_args, params)
		if sub is Unknown || sub is Void {
			continue
		}
		actual := tc.resolve_expr(tc.a.child(fi, 0), sub)
		if !tc.expr_receiver_compatible(tc.a.child(fi, 0), actual, sub) {
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) expr_receiver_compatible(expr_id flat.NodeId, actual Type, expected Type) bool {
	if !tc.receiver_compatible(actual, expected)
		&& !tc.implicit_ref_arg_compatible(expr_id, actual, expected) {
		return false
	}
	if actual is Pointer && expected !is Pointer
		&& !tc.explicit_address_arg_compatible(expr_id, actual, expected) {
		return false
	}
	return tc.generic_expected_expr_fields_compatible(expr_id, expected)
}

fn (tc &TypeChecker) implicit_ref_arg_compatible(expr_id flat.NodeId, actual &Type, expected &Type) bool {
	if !tc.expr_can_be_implicit_ref_arg(expr_id) {
		return false
	}
	actual_depth, actual_base := type_pointer_depth_and_base(actual)
	expected_depth, expected_base := type_pointer_depth_and_base(expected)
	// V permits implicit reference arguments to add every missing pointer layer.
	// Cgen materializes a typed `__ref_arg_N` chain rather than emitting only `&expr`.
	if expected_depth <= actual_depth {
		return false
	}
	// Nested IError references cannot be boxed by the current interface lowering.
	if expected_depth > 1 && is_ierror_type(expected_base) && !is_ierror_type(actual_base) {
		return false
	}
	if expected_base is SumType {
		storage := tc.declared_receiver_expr_type(expr_id) or { *actual }
		_, storage_base := type_pointer_depth_and_base(storage)
		return semantic_types_equal(storage_base, expected_base)
	}
	return tc.type_compatible(actual_base, expected_base)
}

fn (tc &TypeChecker) expr_can_be_implicit_ref_arg(expr_id flat.NodeId) bool {
	if tc.expr_can_take_address(expr_id) {
		return true
	}
	if !tc.valid_node_id(expr_id) {
		return false
	}
	node := tc.a.node(expr_id)
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return tc.expr_can_be_implicit_ref_arg(tc.a.child(node, 0))
	}
	if node.kind == .block && node.value == 'unsafe' {
		// `unsafe { expr }` is the value of its expression.
		tail_id := tc.branch_tail_expr_id(expr_id)
		return tc.valid_node_id(tail_id) && tc.expr_can_be_implicit_ref_arg(tail_id)
	}
	// V materializes non-addressable value expressions into stable temporaries
	// when they are passed to non-mut reference parameters.
	return node.kind in [.struct_init, .assoc, .call, .or_expr, .cast_expr, .as_expr, .if_expr,
		.match_stmt, .index, .selector, .int_literal, .float_literal, .bool_literal, .char_literal,
		.string_literal, .string_interp]
}

fn type_pointer_depth_and_base(typ Type) (int, Type) {
	mut depth := 0
	mut cur := typ
	for {
		if cur is Alias {
			cur = cur.base_type
			continue
		}
		if cur is Pointer {
			depth++
			cur = cur.base_type
			continue
		}
		break
	}
	return depth, cur
}

fn (tc &TypeChecker) explicit_address_arg_compatible(expr_id flat.NodeId, actual &Type, expected &Type) bool {
	if actual is Pointer {
		if tc.addressed_bare_generic_value_mismatch(expr_id, actual, expected) {
			return false
		}
		if expected is Pointer && tc.valid_node_id(expr_id) {
			node := tc.a.nodes[int(expr_id)]
			if node.kind == .prefix && node.op == .amp && node.children_count > 0 {
				child_id := tc.a.child(&node, 0)
				child_type := tc.smartcast_type(child_id) or { *actual.base_type }
				return tc.type_compatible(child_type, expected.base_type)
			}
		}
		return tc.pointer_base_value_compatible(actual.base_type, expected)
	}
	return false
}

fn (tc &TypeChecker) addressed_bare_generic_value_mismatch(expr_id flat.NodeId, _actual &Type, expected &Type) bool {
	if expected is Pointer || !tc.valid_node_id(expr_id) {
		return false
	}
	node := tc.a.nodes[int(expr_id)]
	if node.kind != .prefix || node.op != .amp || node.children_count != 1 {
		return false
	}
	child := tc.a.child_node(&node, 0)
	return child.kind == .struct_init && tc.bare_generic_literal_adopts(child.source_value_id(), expected)
}

fn (tc &TypeChecker) explicit_mut_pointer_arg_compatible(expr_id flat.NodeId, expected &Type) bool {
	if int(expr_id) < 0 || int(expr_id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(expr_id)]
	if !node.is_mut || expected !is Pointer || !tc.expr_root_is_mutable_lvalue(expr_id) {
		return false
	}
	expected_ptr := expected as Pointer
	return tc.type_compatible(tc.resolve_type(expr_id), expected_ptr.base_type)
}

fn (tc &TypeChecker) expr_is_addressed_byvalue_arg(expr_id flat.NodeId) bool {
	if int(expr_id) < 0 || int(expr_id) >= tc.a.nodes.len {
		return false
	}
	node := tc.a.nodes[int(expr_id)]
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return tc.expr_is_addressed_byvalue_arg(tc.a.child(&node, 0))
	}
	if node.kind != .prefix || node.op != .amp || node.children_count == 0 {
		return false
	}
	child := tc.a.child_node(&node, 0)
	return child.kind in [.struct_init, .cast_expr, .call]
		|| (child.kind == .index && child.value == 'range')
}

fn (mut tc TypeChecker) expr_generic_expected_match(expr_id flat.NodeId, actual Type, expected Type) bool {
	return tc.generic_expected_type_match(actual, expected)
		&& tc.generic_expected_expr_fields_compatible(expr_id, expected)
}

fn (mut tc TypeChecker) generic_expected_expr_fields_compatible(expr_id flat.NodeId, expected Type) bool {
	if !tc.valid_node_id(expr_id) {
		return true
	}
	node := tc.a.nodes[int(expr_id)]
	match node.kind {
		.field_init, .expr_stmt, .paren {
			if node.children_count > 0 {
				return tc.generic_expected_expr_fields_compatible(tc.a.child(&node, 0), expected)
			}
		}
		.struct_init {
			if tc.bare_generic_literal_adopts(node.source_value_id(), expected) {
				return tc.generic_literal_fields_compatible(node, expected)
			}
		}
		.prefix {
			if node.op == .amp && node.children_count == 1 && expected is Pointer {
				child := tc.a.nodes[int(tc.a.child(&node, 0))]
				if child.kind == .struct_init
					&& tc.bare_generic_literal_adopts(child.source_value_id(), expected) {
					return tc.generic_literal_fields_compatible(child, expected)
				}
			}
		}
		else {}
	}

	return true
}

// strip_generic_args_id preserves leading array syntax while removing a generic suffix.
fn strip_generic_args_id(name_id u32) u32 {
	shape := flat.source_type_shape(name_id)
	if !shape.has(.bracketed) || shape.has(.leading_bracket) {
		return name_id
	}
	return flat.source_type_syntax(name_id).generic_base()
}

// is_zero_literal reports whether is zero literal applies in types.
fn (tc &TypeChecker) is_zero_literal(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := tc.a.nodes[int(id)]
	return node.kind == .int_literal && numeric_literal_is_zero(node.value)
}

// is_fn_pointer_type reports whether is fn pointer type applies in types.
fn is_fn_pointer_type(typ &Type) bool {
	clean0 := typ
	mut clean := clean0
	if clean0 is Alias {
		clean = clean0.base_type
	}
	return clean is FnType
}

// fn_type_from_type converts fn type from type data for types.
fn fn_type_from_type(typ Type) ?FnType {
	if typ is FnType {
		return typ
	}
	if typ is Alias {
		return fn_type_from_type(typ.base_type)
	}
	if typ is Pointer {
		return fn_type_from_type(typ.base_type)
	}
	return none
}

fn struct_type_from_type(typ Type) ?Struct {
	if typ is Struct {
		return typ
	}
	if typ is Alias {
		return struct_type_from_type(typ.base_type)
	}
	return none
}

// selector_declared_value_type_at is selector_declared_value_type for the
// selector node `id`, remembered across the resolutions one check_call makes
// of its callee (the preamble, resolve_call_info_uncached and the receiver
// inference). Queries outside that active callee do not read or populate the
// memo: smartcast values can change between queries without changing map size.
// The answer holds while nothing else it was computed from changed:
// the scope and its bindings, the smartcasts, the errors, the function and
// whether the base already has a checked type; check_call clears it on exit.
@[direct_array_access; inline]
fn (tc &TypeChecker) selector_declared_value_type_at(id flat.NodeId, node flat.Node) ?Type {
	if int(id) != tc.sel_decl_memo_callee || isnil(tc.cur_scope) || node.children_count == 0 {
		return tc.selector_declared_value_type(node)
	}
	base_cached := !isnil(tc.cached_expr_type_ref(tc.a.child(&node, 0)))
	if tc.sel_decl_memo_id == int(id) && tc.sel_decl_memo_scope == voidptr(tc.cur_scope)
		&& tc.sel_decl_memo_names == tc.cur_scope.names.len
		&& tc.sel_decl_memo_lifetime == tc.cur_scope.lifetime
		&& tc.sel_decl_memo_errors == tc.errors.len
		&& tc.sel_decl_memo_smartcasts == tc.smartcasts.len
		&& tc.sel_decl_memo_fn == tc.fn_context.node_id
		&& tc.sel_decl_memo_base_cached == base_cached {
		if tc.sel_decl_memo_found {
			return tc.sel_decl_memo_type
		}
		return none
	}
	result := tc.selector_declared_value_type(node)
	mut wtc := unsafe { tc }
	wtc.sel_decl_memo_id = int(id)
	wtc.sel_decl_memo_scope = voidptr(tc.cur_scope)
	wtc.sel_decl_memo_names = tc.cur_scope.names.len
	wtc.sel_decl_memo_lifetime = tc.cur_scope.lifetime
	wtc.sel_decl_memo_errors = tc.errors.len
	wtc.sel_decl_memo_smartcasts = tc.smartcasts.len
	wtc.sel_decl_memo_fn = tc.fn_context.node_id
	wtc.sel_decl_memo_base_cached = base_cached
	if typ := result {
		wtc.sel_decl_memo_found = true
		wtc.sel_decl_memo_type = typ
	} else {
		wtc.sel_decl_memo_found = false
	}
	return result
}

fn (tc &TypeChecker) selector_declared_value_type(node flat.Node) ?Type {
	if node.children_count == 0 {
		return none
	}
	if !valid_string_data(node.value) {
		return none
	}
	base_id := tc.a.child(&node, 0)
	base_node := tc.a.node(base_id)
	base_is_local := base_node.kind == .ident && tc.ident_resolves_to_value(base_node.value)
	if !base_is_local {
		if typ := tc.global_type_for_selector(node) {
			return typ
		}
		if typ := tc.const_type_for_selector(node) {
			return typ
		}
	}
	base_type := tc.selector_fn_base_type(base_id) or { return none }
	clean := unalias_and_unwrap_pointer_type(base_type)
	if clean is Struct {
		if typ := tc.struct_field_type(clean.source_type_id(), node.value) {
			return typ
		}
	}
	if clean is SumType {
		if typ := tc.sum_shared_field_type(clean, node.value) {
			return typ
		}
	}
	if clean is Interface {
		if typ := tc.interface_field_type(clean.source_type_id(), node.value) {
			return typ
		}
	}
	return none
}

fn (tc &TypeChecker) selector_const_fn_type(node flat.Node) ?FnType {
	if typ := tc.const_type_for_selector(node) {
		return fn_type_from_type(typ)
	}
	return none
}

fn (tc &TypeChecker) selector_field_fn_type(node flat.Node, base_type Type) ?FnType {
	clean := unalias_and_unwrap_pointer_type(base_type)
	if clean is Struct {
		if typ := tc.struct_field_type(clean.source_type_id(), node.value) {
			return fn_type_from_type(typ)
		}
	}
	if clean is Interface {
		if typ := tc.interface_field_type(clean.source_type_id(), node.value) {
			return fn_type_from_type(typ)
		}
	}
	return none
}

// wrapped_fn_type_from_type returns the function type wrapped by an Option or Result type.
fn wrapped_fn_type_from_type(typ Type) ?FnType {
	payload := match typ {
		OptionType { *typ.base_type }
		ResultType { *typ.base_type }
		else {
			return none
		}
	}
	return fn_type_from_type(payload)
}

fn (tc &TypeChecker) method_value_type(receiver_name_id u32, method string) ?Type {
	receiver_name := flat.source_type_name(receiver_name_id)
	method_name := '${receiver_name}.${method}'
	mut signature := method_name
	mut ret_type := tc.fn_ret_types[method_name] or { builtin_void_type }
	mut params := tc.fn_param_types[method_name] or { []Type{} }
	if method_name !in tc.fn_ret_types && method_name !in tc.fn_param_types {
		// A concrete generic receiver (`Box[int]`) has its methods registered under the
		// open key (`Box[T].method`); resolve and substitute so a method *value* on a
		// generic struct is typed instead of reported as an unknown field. A generic
		// interface (`Shelf[User]`) and a method promoted from an embedded struct
		// resolve as their calls do.
		if ci := tc.resolve_generic_struct_method(receiver_name_id, method) {
			signature = ci.name
			ret_type = ci.return_type
			params = ci.params
		} else if ci := tc.interface_receiver_method_call_info(receiver_name_id, method) {
			signature = tc.interface_method_signature_key(receiver_name_id, method) or { ci.name }
			ret_type = ci.return_type
			params = ci.params
		} else {
			owner_id := tc.embedded_method_value_owner(receiver_name_id, method) or { return none }
			return tc.method_value_type(owner_id, method)
		}
	}
	// Read the bound signature directly: slicing shared declaration arrays
	// writes their buffer headers, and intermediate copies are unnecessary.
	params_mut := tc.declaration_param_mutability[signature] or { []bool{} }
	start := if params.len > 0 { 1 } else { 0 }
	return Type(tc.variadic_fn_type_from(params, tc.intern_type_reference(ret_type), params_mut, tc.fn_variadic[signature] or { false }, start))
}

fn (mut tc TypeChecker) check_pointer_receiver_method_value_safety(id flat.NodeId, node flat.Node, base_type Type) {
	if tc.unsafe_depth > 0 {
		return
	}
	if node.children_count > 0 {
		mut receiver := tc.a.child_node(&node, 0)
		for receiver.kind == .paren && receiver.children_count > 0 {
			receiver = tc.a.child_node(receiver, 0)
		}
		if receiver.kind == .struct_init {
			return
		}
		if receiver.kind == .prefix && receiver.op == .amp && receiver.children_count > 0 {
			receiver = tc.a.child_node(receiver, 0)
			if receiver.kind == .struct_init {
				return
			}
		}
		if receiver.kind == .ident {
			if owner := tc.cur_scope.lookup_owner_id(receiver.name_id()) {
				values := tc.pointer_binding_ident_values(owner, tc.fn_context.pointer_binding_value_keys)
				if values.len > 0
					&& values.all(it.starts_with(pointer_binding_literal_value_prefix)) {
					return
				}
			}
		}
	}
	clean := unalias_type(unwrap_pointer(base_type))
	if clean !is Struct || tc.type_has_declaration_attribute(clean, 'heap') {
		return
	}
	mut method_names := receiver_method_name_candidates(clean, node.value, tc.cur_module)
	// A method promoted from an embedded struct takes as its receiver a part of the
	// struct stored here, so `@[heap]` belongs to this struct.
	mut storage_name := ''
	if imported := tc.c_struct_receiver_method_name(base_type, node.value) {
		method_names = [imported]
	} else if owner_source_id := tc.promoted_method_owner(base_type, node.value) {
		owner := flat.source_type_name(owner_source_id)

		method_names = ['${owner}.${node.value}']
		storage_name = flat.source_type_name(flat.source_type_syntax(clean.source_type_id()).unqualified())
	}
	for method_name in method_names {
		params := tc.fn_param_types[method_name] or { continue }
		struct_name := method_name.all_before_last('.').all_after_last('.')
		heap_name := if storage_name.len > 0 { storage_name } else { struct_name }
		if params.len == 0 || unalias_type(params[0]) !is Pointer {
			continue
		}
		// Mutable bound methods borrow their receiver and are safe while used in
		// the current scope (including as an immediate callback argument). Their
		// actual escape sites are checked by reject_stored_method_value.
		if tc.mut_receiver_methods[method_name] {
			continue
		}
		tc.record_error_at(.assignment_mismatch, 'method `${struct_name}.${node.value}` cannot be used as a variable outside `unsafe` blocks as its receiver might refer to an object stored on stack. Consider declaring `${heap_name}` as `@[heap]`.', id, node.pos)
		return
	}
}

fn (tc &TypeChecker) builtin_method_value_type(base_type Type, method string) ?Type {
	clean := unalias_and_unwrap_pointer_type(base_type)
	receiver_name_id := if clean is String {
		flat.source_type_string
	} else if clean is Array {
		qualify_source_type_array
	} else if clean is Map {
		qualify_source_type_map
	} else {
		// Primitive receivers are named by their C type text.
		builtin_receiver_method_type_id(clean)
	}
	if receiver_name_id != 0 {
		if typ := tc.method_value_type(receiver_name_id, method) {
			return typ
		}
	}
	if method == 'str' && (clean is Primitive || clean is Char || clean is Rune) {
		return Type(tc.fn_type([]Type{}, tc.intern_type_reference(Type(string_)), []bool{}))
	}
	info := tc.builtin_receiver_method_call_info(base_type, method) or { return none }
	mut bound_params := []Type{}
	if info.params.len > 1 {
		bound_params = info.params[1..].clone()
	}
	return Type(tc.variadic_fn_type(bound_params, tc.intern_type_reference(info.return_type), []bool{}, info.is_variadic))
}

// selector_fn_base_type supports selector fn base type handling for TypeChecker.
fn (tc &TypeChecker) selector_fn_base_type(base_id flat.NodeId) ?Type {
	if typ := tc.smartcast_type(base_id) {
		return typ
	}
	if typ := tc.lexical_match_smartcast_type(base_id) {
		return typ
	}
	if int(base_id) >= 0 {
		base_node := tc.a.nodes[int(base_id)]
		if base_node.kind == .ident {
			if !tc.bare_name_is_const_owned_over_global(base_node.value) {
				if typ := tc.non_file_scope_type(base_node.value) {
					if base := tc.mut_param_base_for_current_ident(base_node.value, typ) {
						return base
					}
					return typ
				}
			}
		}
	}
	cached_type_ref1 := tc.cached_expr_type_ref(base_id)
	if !isnil(cached_type_ref1) {
		return *cached_type_ref1
	}
	if int(base_id) < 0 {
		return none
	}
	base_node := tc.a.nodes[int(base_id)]
	if base_node.kind in [.string_literal, .string_interp] {
		return builtin_string_type
	}
	if base_node.typ != 0 && base_node.typ != flat.source_type_unknown {
		return *tc.parse_type(base_node.typ)
	}
	if base_node.kind == .call {
		if typ := tc.resolved_call_type(base_id) {
			return typ
		}
		if typ := tc.direct_call_return_type(base_node) {
			return typ
		}
		return none
	}
	if base_node.kind == .selector {
		if typ := tc.selector_type(base_id, base_node) {
			return typ
		}
	}
	return tc.resolve_type(base_id)
}

fn (mut tc TypeChecker) wrapped_call_return_type(id flat.NodeId) ?Type {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind != .call {
		return none
	}
	info0 := tc.resolve_call_info(id, node) or { return none }
	ret := tc.specialized_plain_generic_call_info(node, info0).return_type
	if ret is OptionType || ret is ResultType {
		return ret
	}
	return none
}

// direct_call_return_type supports direct call return type handling for TypeChecker.
fn (tc &TypeChecker) direct_call_return_type(node flat.Node) ?Type {
	if node.children_count == 0 {
		return none
	}
	fn_node := tc.a.node(tc.a.child(&node, 0))
	if fn_node.kind == .index && fn_node.children_count >= 2 && fn_node.value != 'range' {
		base_node := tc.a.child_node(fn_node, 0)
		name := tc.generic_call_base_name(base_node) or { return none }
		type_args_source_ids := tc.generic_call_type_arg_names(fn_node).clone()

		if type_args_source_ids.len == 0 {
			return none
		}
		if is_decode_call_name(name) && type_args_source_ids.len == 1 {
			return Type(ResultType{
				base_type: tc.parse_type(type_args_source_ids[0])
			})
		}
		if info := tc.explicit_generic_call_info(name, false, type_args_source_ids) {
			return info.return_type
		}
		return none
	}
	if fn_node.kind == .ident {
		// A local binding (a fn-typed parameter or variable) shadows a function
		// of the same name, such as `open` or `read`. Inside a closure that does
		// not capture it, the name still calls the function.
		if !tc.ident_uses_forbidden_closure_capture(fn_node.value) {
			if local_type := tc.cur_scope.lookup_id(fn_node.name_id()) {
				if fn_type := fn_type_from_type(local_type) {
					return *fn_type.return_type
				}
				return none
			}
		}
		if local_name := tc.local_bare_fn_key(fn_node.value) {
			if typ := tc.fn_ret_types[local_name] {
				return typ
			}
		}
		if imported_name := tc.resolve_selective_import_symbol(fn_node.value) {
			if typ := tc.fn_ret_types[imported_name] {
				return typ
			}
		}
		if typ := tc.fn_ret_types[fn_node.value] {
			return typ
		}
		return none
	}
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return none
	}
	base_node := tc.a.child_node(fn_node, 0)
	if base_node.kind == .ident {
		base_is_value := tc.ident_resolves_to_value(base_node.value)
		if !base_is_value {
			if resolved := tc.resolve_import_alias(base_node.value) {
				mod_name := '${resolved}.${fn_node.value}'
				if typ := tc.fn_ret_types[mod_name] {
					return typ
				}
			}
		}
		if !base_is_value {
			if static_name := tc.static_assoc_fn_key_for_base(base_node.source_value_id(), fn_node.value) {
				return tc.fn_ret_types[static_name] or { none }
			}
		}
		return none
	}
	if base_node.kind == .selector {
		inner := tc.a.child_node(base_node, 0)
		if inner.kind == .ident {
			mod_name := tc.resolve_import_alias(inner.value) or { inner.value }
			if static_name := tc.static_assoc_fn_key_for_base(flat.source_type_composition_two(.qualified,
				flat.source_type_id(mod_name), base_node.source_value_id()), fn_node.value)
			{
				return tc.fn_ret_types[static_name] or { none }
			}
			full_name := '${mod_name}.${base_node.value}.${fn_node.value}'
			if typ := tc.fn_ret_types[full_name] {
				return typ
			}
		}
	}
	return none
}

fn (tc &TypeChecker) spawn_child_call_return_type(node flat.Node) ?Type {
	if ret := tc.direct_call_return_type(node) {
		return ret
	}
	if node.children_count == 0 {
		return none
	}
	fn_node := tc.a.node(tc.a.child(&node, 0))
	if fn_node.kind == .selector && fn_node.children_count > 0 {
		base_type := tc.resolve_type(tc.a.child(fn_node, 0))
		clean_base := unwrap_all_pointers(base_type)
		for candidate in receiver_method_name_candidates(clean_base, fn_node.value, tc.cur_module) {
			if ret := tc.fn_ret_types[candidate] {
				return ret
			}
		}
		if method_key := tc.concrete_method_signature_key(clean_base.source_type_id(), fn_node.value) {
			if ret := tc.fn_ret_types[method_key] {
				return ret
			}
		}
	}
	if fn_node.kind != .ident {
		return none
	}
	mut candidates := []string{}
	candidates << fn_node.value
	qname := tc.qualify_fn_name(fn_node.value)
	if qname != fn_node.value {
		candidates << qname
	}
	if tc.cur_module.len > 0 {
		candidates << '${tc.cur_module}.${fn_node.value}'
	}
	candidates << 'main.${fn_node.value}'
	for candidate in candidates {
		if ret := tc.fn_ret_types[candidate] {
			return ret
		}
	}
	return none
}

// module_const_receiver_method_name supports module_const_receiver_method_name handling in types.
fn (tc &TypeChecker) module_const_receiver_method_name(base_node flat.Node, method string) ?string {
	if base_node.kind != .selector || base_node.children_count == 0 || method == '' {
		return none
	}
	inner := tc.a.child_node(&base_node, 0)
	if inner.kind != .ident {
		return none
	}
	mod_name := tc.resolve_import_alias(inner.value) or { inner.value }
	const_name := '${mod_name}.${base_node.value}'
	mut const_type := tc.const_types[const_name] or { Type(Unknown{}) }
	const_type = tc.const_type_from_initializer(const_name, const_type)
	if const_type is Unknown && base_node.value == 'scanner_matcher' {
		const_type = Type(Struct{
			name_id: flat.source_type_composition_two(.qualified, flat.source_type_id(mod_name),
				checker_source_keywords_matcher_trie)
		})
	}
	clean := unwrap_pointer(const_type)
	type_name := resolve_type_name_for_method(clean)
	if type_name == 0 {
		return none
	}
	for method_name in receiver_method_name_candidates(clean, method, mod_name) {
		if method_name in tc.fn_ret_types {
			return method_name
		}
	}
	return none
}

// valid_string_data supports valid string data handling for types.
fn valid_string_data(s string) bool {
	if s == '' {
		return true
	}
	// Go through uint: C sign-extends a 32-bit pointer converted to a wider
	// integer, which put every address above 2 GiB out of range on 32-bit hosts.
	ptr := unsafe { u64(uint(voidptr(s.str))) }
	return ptr >= 4096 && ptr < 281474976710656 && s.len < 1048576
}

// share_mut_local_owners preserves the current binding owners until the next update.
@[inline]
fn (mut tc TypeChecker) share_mut_local_owners() map[string]ScopeBindingOwner {
	tc.fn_context.mut_local_owners_shared = true
	return tc.fn_context.mut_local_owners
}

// prepare_mut_local_owner_write detaches shared branch state before changing a binding owner.
@[inline]
fn (mut tc TypeChecker) prepare_mut_local_owner_write() {
	if tc.fn_context.mut_local_owners_shared {
		tc.fn_context.mut_local_owners = clone_mut_local_owners(tc.fn_context.mut_local_owners)
		tc.fn_context.mut_local_owners_shared = false
	}
}

// Reused function contexts can retain large maps after clear(). An empty
// branch snapshot needs none of that capacity, but must remain independently writable.
fn clone_mut_local_owners(src map[string]ScopeBindingOwner) map[string]ScopeBindingOwner {
	if src.len == 0 {
		return map[string]ScopeBindingOwner{}
	}
	return src.clone()
}

fn clone_unsafe_alias_owners(src map[string]bool) map[string]bool {
	if src.len == 0 {
		return map[string]bool{}
	}
	return src.clone()
}

// clone_smartcasts supports clone smartcasts handling for types.
fn clone_smartcasts(src map[string]Type) map[string]Type {
	mut dst := map[string]Type{}
	for key, typ in src {
		if valid_string_data(key) {
			dst[key] = typ
		}
	}
	return dst
}

// array_elem_type supports array elem type handling for types.
fn array_elem_type(arr Array) Type {
	return *arr.elem_type
}

// array_like_elem_type returns the element type of an `Array` or `ArrayFixed`.
fn array_like_elem_type(t Type) ?Type {
	if t is Array {
		return *t.elem_type
	}
	if t is ArrayFixed {
		return *t.elem_type
	}
	if t is Alias {
		return array_like_elem_type(t.base_type)
	}
	return none
}

// if_chain_option_head_accepts reports whether the branches of the if-expression
// `id` (possibly an `else if` link) convert to an option type set by the first
// branch of its `if`/`else if` chain. V1 types the chain by that first branch and
// wraps later payload branches, so `if c { opt } else { value }` is a `?T` (but a
// `T` first branch followed by a `?T` one is still a mismatch).
fn (tc &TypeChecker) if_chain_option_head_accepts(id flat.NodeId, then_id flat.NodeId, else_id flat.NodeId, then_type Type, else_type Type) bool {
	// Multi-value branches (`a, b`) keep their per-element checks.
	if tc.branch_explicit_comma_tail_types(then_id) != none
		|| tc.branch_explicit_comma_tail_types(else_id) != none {
		return false
	}
	mut head_id := id
	for _ in 0 .. 1024 {
		parent_id := tc.direct_parent_id(head_id)
		if !tc.valid_node_id(parent_id) {
			break
		}
		parent := tc.a.node(parent_id)
		if parent.kind != .if_expr || parent.children_count < 3 || tc.a.child(parent, 2) != head_id {
			break
		}
		head_id = parent_id
	}
	head_type := if head_id == id {
		then_type
	} else {
		head := tc.a.node(head_id)
		head_then_id := tc.a.child(head, 1)
		if tc.branch_explicit_comma_tail_types(head_then_id) != none {
			return false
		}
		tc.branch_tail_type_with_smartcasts(head_then_id, tc.extract_smartcasts(tc.a.child(head,
			0)))
	}
	head_option := unalias_type(head_type)
	if head_option !is OptionType {
		return false
	}
	return tc.if_branch_converts_to_option(then_id, then_type, head_type)
		&& tc.if_branch_converts_to_option(else_id, else_type, head_type)
}

fn (tc &TypeChecker) if_branch_converts_to_option(branch_id flat.NodeId, typ Type, option Type) bool {
	clean_option := unalias_type(option)
	if clean_option !is OptionType {
		return false
	}
	clean := unalias_type(typ)
	if clean is None {
		return true
	}
	if is_option_void_type(clean) {
		tail_id := tc.branch_tail_expr_id(branch_id)
		if tc.branch_tail_is_none_literal(tail_id) {
			return true
		}
	}
	if clean is OptionType {
		return tc.type_compatible(typ, option)
	}
	return clean !is ResultType && tc.type_compatible(typ, clean_option.base_type)
}

// if_branch_types_compatible reports whether two if-expression branch types are
// compatible. Bare array literals (`[a, b, c]`) resolve to a fixed `T[n]`, but V
// treats them as dynamic `[]T`; two *literal* branches with compatible element
// types must therefore not be flagged as a mismatch merely because their lengths
// differ. The length-agnostic relaxation is limited to literal tails: genuine
// fixed-array values keep their length (handled by `type_compatible` above), so
// e.g. `[2]int` vs `[3]int` branches still mismatch.
fn (tc &TypeChecker) if_branch_types_compatible(a &Type, b &Type, a_is_array_lit bool, b_is_array_lit bool) bool {
	if (a is None && b is ResultType) || (b is None && a is ResultType) {
		return false
	}
	if (a is OptionType) != (b is OptionType) || (a is ResultType) != (b is ResultType) {
		return false
	}
	if tc.type_compatible(a, b) || tc.type_compatible(b, a) {
		return true
	}
	for sum_name, _ in tc.sum_types.ids {
		if tc.sum_variant_type_for_pattern(sum_name, a.source_type_id()) != none
			&& tc.sum_variant_type_for_pattern(sum_name, b.source_type_id()) != none {
			return true
		}
	}
	if !a_is_array_lit || !b_is_array_lit {
		return false
	}
	a_elem := array_like_elem_type(a) or { return false }
	b_elem := array_like_elem_type(b) or { return false }
	return tc.type_compatible(a_elem, b_elem) || tc.type_compatible(b_elem, a_elem)
}

fn (tc &TypeChecker) if_branch_multi_return_compatible(a &Type, a_branch flat.NodeId, b &Type, b_branch flat.NodeId) bool {
	if a_multi := multi_return_payload_type(a) {
		b_types := tc.branch_explicit_comma_tail_types(b_branch) or {
			if b_multi := multi_return_payload_type(b) {
				return tc.multi_return_types_compatible(a_multi.types, b_multi.types)
			}
			return false
		}
		return tc.multi_return_types_compatible(a_multi.types, b_types)
	}
	if b_multi := multi_return_payload_type(b) {
		a_types := tc.branch_explicit_comma_tail_types(a_branch) or { return false }
		return tc.multi_return_types_compatible(a_types, b_multi.types)
	}
	return false
}

fn (tc &TypeChecker) multi_return_types_compatible(a []Type, b []Type) bool {
	if a.len != b.len {
		return false
	}
	for i, typ in a {
		if !tc.type_compatible(typ, b[i]) && !tc.type_compatible(b[i], typ) {
			return false
		}
	}
	return true
}

fn multi_return_wrapper_shapes_match(a []Type, b []Type) bool {
	if a.len != b.len {
		return false
	}
	for i, typ in a {
		other := b[i]
		if (unalias_type(typ) is None && unalias_type(other) is OptionType)
			|| (unalias_type(other) is None && unalias_type(typ) is OptionType)
			|| (is_ierror_type(typ) && unalias_type(other) is ResultType)
			|| (is_ierror_type(other) && unalias_type(typ) is ResultType) {
			continue
		}
		if (unalias_type(typ) is OptionType) != (unalias_type(other) is OptionType)
			|| (unalias_type(typ) is ResultType) != (unalias_type(other) is ResultType) {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) if_branch_types_compatible_with_expected(a &Type, a_tail flat.NodeId, b &Type, b_tail flat.NodeId, expected &Type) bool {
	if expected is Void || expected is Unknown {
		return false
	}
	return tc.if_branch_type_compatible_with_context(a, a_tail, expected)
		&& tc.if_branch_type_compatible_with_context(b, b_tail, expected)
}

fn (tc &TypeChecker) if_branch_type_compatible_with_context(actual &Type, tail_id flat.NodeId, expected &Type) bool {
	if tc.expr_never_returns(tail_id) {
		return true
	}
	if actual is Pointer {
		clean_expected := unalias_type(expected)
		expected_value := match clean_expected {
			OptionType { unalias_type(clean_expected.base_type) }
			ResultType { unalias_type(clean_expected.base_type) }
			else { clean_expected }
		}
		if expected_value is Struct && tc.type_compatible(actual.base_type, expected_value)
			&& tc.expr_has_interface_smartcast_reference(tail_id) {
			return true
		}
	}
	if actual is None {
		return (expected is OptionType || is_ierror_type(expected))
			&& tc.branch_tail_is_none_literal(tail_id)
	}
	if is_option_void_type(actual) {
		return (expected is OptionType || is_ierror_type(expected))
			&& tc.branch_tail_is_none_literal(tail_id)
	}
	if is_result_void_type(actual) {
		return (expected is ResultType || is_ierror_type(expected))
			&& tc.branch_tail_is_error_literal(tail_id)
	}
	if expected is OptionType {
		if is_ierror_type(actual) && unalias_type(expected.base_type) is String {
			return false
		}
		if tc.type_compatible(actual, expected.base_type) {
			return true
		}
	}
	if is_ierror_type(actual) {
		return (expected is ResultType || is_ierror_type(expected))
			&& tc.branch_tail_is_error_literal(tail_id)
	}
	if tc.type_compatible_with_ierror_payload(actual) {
		return expected is ResultType || is_ierror_type(expected)
	}
	return tc.type_compatible(actual, expected)
}

fn (mut tc TypeChecker) constant_if_selected_branch_compatible_with_expected(node flat.Node, expected Type) bool {
	selected_tail := tc.constant_if_selected_tail(node) or { return false }
	if !tc.valid_node_id(selected_tail) {
		return false
	}
	actual := tc.resolve_expr(selected_tail, expected)
	return tc.return_type_compatible(selected_tail, actual, expected)
		|| tc.if_branch_type_compatible_with_context(actual, selected_tail, expected)
}

fn (tc &TypeChecker) constant_if_selected_tail(node flat.Node) ?flat.NodeId {
	if node.kind != .if_expr || node.children_count <= 2 {
		return none
	}
	cond_id := tc.a.child(&node, 0)
	if !tc.valid_node_id(cond_id) {
		return none
	}
	cond := tc.a.nodes[int(cond_id)]
	if cond.kind != .bool_literal {
		return none
	}
	selected_id := tc.a.child(&node, if cond.value == 'true' { 1 } else { 2 })
	if tc.valid_node_id(selected_id) && tc.a.nodes[int(selected_id)].kind == .if_expr {
		return selected_id
	}
	return tc.branch_tail_expr_id(selected_id)
}

fn (tc &TypeChecker) branch_tail_is_none_literal(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .none_expr {
		return true
	}
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return tc.branch_tail_is_none_literal(tc.a.child(&node, 0))
	}
	return false
}

fn (tc &TypeChecker) branch_tail_is_error_literal(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .call {
		return tc.call_display_name(node) in ['error', 'error_with_code']
	}
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return tc.branch_tail_is_error_literal(tc.a.child(&node, 0))
	}
	return false
}

fn (tc &TypeChecker) branch_failure_literal_matches_context(id flat.NodeId, expected &Type) bool {
	if tc.branch_tail_is_none_literal(id) {
		return expected is OptionType || is_ierror_type(expected)
	}
	if tc.branch_tail_is_error_literal(id) {
		if expected is OptionType {
			return tc.type_compatible(tc.resolve_type(id), expected)
		}
		return expected is ResultType || is_ierror_type(expected)
	}
	return true
}

fn if_branch_type_needs_context(typ &Type) bool {
	if typ is None || is_ierror_type(typ) {
		return true
	}
	if typ is OptionType {
		return typ.base_type is Void
	}
	if typ is ResultType {
		return typ.base_type is Void
	}
	return false
}

fn inferred_contextual_if_type(a Type, b Type) ?Type {
	if a is None {
		return optional_if_type_from_value(b)
	}
	if b is None {
		return optional_if_type_from_value(a)
	}
	if is_option_void_type(a) {
		return optional_if_type_from_value(b)
	}
	if is_option_void_type(b) {
		return optional_if_type_from_value(a)
	}
	if is_ierror_type(a) {
		return result_if_type_from_value(b)
	}
	if is_ierror_type(b) {
		return result_if_type_from_value(a)
	}
	if is_result_void_type(a) {
		return result_if_type_from_value(b)
	}
	if is_result_void_type(b) {
		return result_if_type_from_value(a)
	}
	return none
}

fn is_option_void_type(typ &Type) bool {
	if typ is OptionType {
		return typ.base_type is Void
	}
	return false
}

fn is_result_void_type(typ &Type) bool {
	if typ is ResultType {
		return typ.base_type is Void
	}
	return false
}

fn optional_if_type_from_value(value Type) ?Type {
	if value is OptionType {
		if value.base_type is Void {
			return none
		}
		return value
	}
	if value is ResultType {
		return none
	}
	if if_branch_type_needs_context(value) || value is Void || value is Unknown {
		return none
	}
	return Type(OptionType{
		base_type: new_type_reference(Type(value))
	})
}

fn result_if_type_from_value(value Type) ?Type {
	if value is ResultType {
		if value.base_type is Void {
			return none
		}
		return value
	}
	if value is OptionType || if_branch_type_needs_context(value) || value is Void
		|| value is Unknown {
		return none
	}
	return Type(ResultType{
		base_type: new_type_reference(Type(value))
	})
}

// branch_tail_is_array_literal reports whether a branch's value tail is a bare
// array literal (`[a, b, c]`) — directly, or through a const whose initializer is
// one. V types such values as dynamic `[]T` regardless of element count, so they
// must not constrain if-branch length compatibility. Explicit fixed-array
// initializers (`[N]T{...}`, parsed as `.array_init`) are genuine fixed arrays and
// keep their length.
fn (tc &TypeChecker) branch_tail_is_array_literal(id flat.NodeId) bool {
	return tc.expr_is_bare_array_literal(tc.branch_tail_expr_id(id))
}

// expr_is_bare_array_literal reports whether `id` is a bare `[a, b, c]` literal,
// directly or through a single const reference.
fn (tc &TypeChecker) expr_is_bare_array_literal(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .array_literal {
		return true
	}
	if node.kind == .ident {
		for cand in [tc.qualify_name(node.value), node.value] {
			if expr_id := tc.const_exprs[cand] {
				if tc.valid_node_id(expr_id) {
					return tc.a.nodes[int(expr_id)].kind == .array_literal
				}
			}
		}
	}
	return false
}

// fixed_array_elem_type supports fixed array elem type handling for types.
fn fixed_array_elem_type(arr ArrayFixed) Type {
	return *arr.elem_type
}

// map_value_type supports map value type handling for types.
fn map_value_type(m Map) Type {
	return *m.value_type
}

// pointer_base_type supports pointer base type handling for types.
fn pointer_base_type(p Pointer) Type {
	return *p.base_type
}

// fn_param_type supports fn param type handling for types.
fn fn_param_type(f FnType, idx int) Type {
	return *f.params[idx].typ
}

fn fn_param_is_mut(f FnType, idx int) bool {
	return idx >= 0 && idx < f.params.len && f.params[idx].is_mut
}

// fn_compatible_param_type returns the pointer representation of a mutable parameter.
pub fn fn_compatible_param_type(f FnType, idx int) Type {
	typ := fn_param_type(f, idx)
	if fn_param_is_mut(f, idx) && typ !is Pointer {
		return Type(Pointer{
			base_type: new_type_reference(Type(typ))
		})
	}
	return typ
}

// fn_param_modes_compatible checks whether callback parameter passing modes agree.
pub fn fn_param_modes_compatible(actual FnType, expected FnType, idx int) bool {
	return fn_param_modes_compatible_at(actual, idx, expected, idx)
}

fn fn_param_modes_compatible_at(actual FnType, actual_idx int, expected FnType, expected_idx int) bool {
	if fn_param_is_mut(actual, actual_idx) == fn_param_is_mut(expected, expected_idx) {
		return true
	}
	actual_type := fn_compatible_param_type(actual, actual_idx)
	expected_type := fn_compatible_param_type(expected, expected_idx)
	if actual_type is Pointer && expected_type is Pointer {
		if unalias_type(actual_type.base_type).source_type_id() == unalias_type(expected_type.base_type).source_type_id() {
			return true
		}
	}
	if fn_param_can_cast_userdata_param(actual_type, expected_type) {
		return true
	}
	return false
}

// is_known_call reports whether is known call applies in types.
fn (tc &TypeChecker) is_known_call(node flat.Node) bool {
	if node.children_count == 0 {
		return true
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind == .selector && fn_node.children_count > 0 {
		base_id := tc.a.child(fn_node, 0)
		base := tc.a.node(base_id)
		if !tc.is_namespace_selector(*fn_node, base) {
			receiver := tc.selector_fn_base_type(base_id) or { tc.resolve_type(base_id) }
			underlying := unalias_and_unwrap_pointer_type(receiver)
			if underlying is Struct && flat.source_type_query(underlying.source_type_id()).has(.c_prefix) {
				if _ := tc.selector_field_fn_type(fn_node, receiver) { return true }
				name, ambiguous := tc.lookup_c_struct_receiver_method(receiver, fn_node.value)
				if ambiguous { return false }
				if name.len > 0 { return true }
				// Inferred return annotations do not turn static C declarations into methods.
				return fn_node.value == 'str'
					|| (fn_node.value == 'free' && type_has_runtime_value(underlying))
					|| (fn_node.value == 'clone' && tc.type_has_compiler_default_clone(underlying))
					|| (fn_node.value == 'hex' && tc.is_builtin_hex_receiver(receiver))
			}
		}
	}
	if node.typ != 0 {
		if fn_node.kind == .index && fn_node.value != 'range' {
			return tc.explicit_generic_call_target_is_known(node)
		}
		if fn_node.kind != .ident {
			return true
		}
	}
	if fn_node.kind == .selector {
		base_node := tc.a.child_node(fn_node, 0)
		if base_node.kind == .ident {
			if base_node.value == 'C' {
				return true
			}
			if _ := tc.static_assoc_fn_key_for_base(base_node.source_value_id(), fn_node.value) {
				return true
			}
			if resolved_mod := tc.resolve_import_alias(base_node.value) {
				mod_name := '${resolved_mod}.${fn_node.value}'
				if mod_name in tc.fn_ret_types {
					return true
				}
				if mod_name_id := flat.source_type_existing_id(mod_name) {
					if tc.sum_types.contains(mod_name_id) || mod_name_id in tc.structs
						|| mod_name_id in tc.enum_names {
						return true
					}
				}
			}
			if base_node.source_value_id() in tc.structs || base_node.source_value_id() in tc.enum_names {
				qname := tc.qualify_name(base_node.value)
				if '${qname}.${fn_node.value}' in tc.fn_ret_types {
					return true
				}
			} else {
				qname_id := tc.qualify_type_name(base_node.source_value_id())
				if qname_id in tc.structs || qname_id in tc.enum_names {
					if '${flat.source_type_name(qname_id)}.${fn_node.value}' in tc.fn_ret_types {
						return true
					}
				}
			}
		} else if base_node.kind == .selector {
			inner := tc.a.child_node(base_node, 0)
			if inner.kind == .ident {
				mod_name := tc.resolve_import_alias(inner.value) or { inner.value }
				if _ := tc.static_assoc_fn_key_for_base(flat.source_type_composition_two(.qualified,
					flat.source_type_id(mod_name), base_node.source_value_id()), fn_node.value)
				{
					return true
				}
				if '${mod_name}.${base_node.value}.${fn_node.value}' in tc.fn_ret_types {
					return true
				}
			}
		}
		if _ := tc.selector_const_fn_type(fn_node) {
			return true
		}
		base_id := tc.a.child(fn_node, 0)
		base_type := tc.selector_fn_base_type(base_id) or { tc.resolve_type(base_id) }
		if _ := tc.selector_field_fn_type(fn_node, base_type) {
			return true
		}
		if fn_node.value == 'hex' && tc.type_is_pointer_receiver(base_type) {
			return false
		}
		clean_type := unwrap_pointer(base_type)
		if clean_type is Array || clean_type is ArrayFixed {
			if fn_node.value == 'hex' {
				return tc.is_builtin_hex_receiver(base_type)
			}
			return tc.is_known_array_receiver_method(clean_type, fn_node.value)
		}
		if clean_type is Map {
			if fn_node.value == 'hex' {
				return tc.is_builtin_hex_receiver(base_type)
			}
			// The builtin map methods; any other name is an unknown method, as in V1.
			return fn_node.value in ['clone', 'move', 'delete', 'clear', 'free', 'keys', 'values',
				'reserve', 'str']
		}
		if clean_type is String {
			if fn_node.value == 'hex' {
				return tc.is_builtin_hex_receiver(base_type)
			}
			return 'string.${fn_node.value}' in tc.fn_ret_types
		}
		if clean_type is Alias {
			mname := '${clean_type.name()}.${fn_node.value}'
			if mname in tc.fn_ret_types {
				return true
			}
			base_name := resolve_type_name_for_method(clean_type.base_type)
			if base_name != 0 {
				for base_mname in receiver_method_name_candidates(clean_type.base_type, fn_node.value, tc.cur_module) {
					if base_mname in tc.fn_ret_types {
						return true
					}
				}
			}
		}
		if clean_type is Struct {
			return '${clean_type.name()}.${fn_node.value}' in tc.fn_ret_types
				|| (fn_node.value == 'clone' && tc.type_has_compiler_default_clone(clean_type))
		}
		if clean_type is Interface {
			return '${clean_type.name()}.${fn_node.value}' in tc.fn_ret_types
		}
		if clean_type is SumType {
			return '${clean_type.name()}.${fn_node.value}' in tc.fn_ret_types
		}
		if clean_type is Enum {
			if fn_node.value == 'str' {
				return true
			}
			return '${clean_type.name()}.${fn_node.value}' in tc.fn_ret_types
		}
		if clean_type is Primitive {
			mname := '${prim_c_type_from(clean_type.props, clean_type.size)}.${fn_node.value}'
			return mname in tc.fn_ret_types
		}
		return false
	}
	if fn_node.kind == .ident {
		if typ := tc.cur_scope.lookup_id(fn_node.name_id()) {
			return typ is FnType
		}
		qfn := tc.qualify_fn_name(fn_node.value)
		if qfn in tc.fn_ret_types || fn_node.value in tc.fn_ret_types {
			return true
		}
		if _ := tc.resolve_selective_import_symbol(fn_node.value) {
			return true
		}
	}
	return false
}

// array_method_takes_element reports whether builtin `method` applies to an array
// of `elem`. A method belongs to the receiver type it is declared on, with no
// fallback to the array shape (Go types2 LookupFieldOrMethod, Zig fieldCallBind).
// A generic element is checked when the function is instantiated.
fn array_method_takes_element(method string, elem Type) bool {
	if method !in ['bytestr', 'join'] {
		return true
	}
	clean := unalias_type(elem)
	if clean is Unknown || (clean is Struct && is_bare_generic_param(clean.name())) {
		return true
	}
	return if method == 'bytestr' { is_byte_type(clean) } else { clean is String }
}

fn (tc &TypeChecker) is_known_array_receiver_method(receiver &Type, method string) bool {
	if receiver is Array {
		for mname in receiver_method_name_candidates(receiver, method, tc.cur_module) {
			if mname in tc.fn_ret_types {
				return true
			}
		}
		// These two are declared for one element type, as `fn (a []string) join`.
		if !array_method_takes_element(method, receiver.elem_type) {
			return false
		}
		// Keep this in sync with the synthetic array receiver methods handled in
		// resolve_call_info/resolve_type, including `[]thread T.wait()`.
		return method in ['first', 'last', 'pop', 'pop_left', 'contains', 'join', 'index', 'last_index',
			'repeat', 'repeat_to_depth', 'delete', 'delete_last', 'clear', 'insert', 'prepend',
			'filter', 'map', 'any', 'all', 'count', 'sort_with_compare', 'sorted_with_compare',
			'sort', 'sorted', 'clone', 'reverse', 'reverse_in_place', 'equals', 'wait']
			|| (method == 'bytestr' && is_byte_type(receiver.elem_type))
	}
	if receiver is ArrayFixed {
		array_type := Type(Array{
			elem_type: receiver.elem_type
		})
		for mname in receiver_method_name_candidates(array_type, method, tc.cur_module) {
			if mname in tc.fn_ret_types {
				return true
			}
		}
		return method == 'pointers'
	}
	return false
}

// alias_declares_method reports whether any alias in the chain of `typ` (for
// `type MyArr = []int`, `MyArr`) declares its own `method`, which takes priority
// over the builtin methods of the aliased type.
fn (tc &TypeChecker) alias_declares_method(typ &Type, method string) bool {
	mut current := unwrap_pointer(typ)
	for current is Alias {
		if '${current.name()}.${method}' in tc.fn_ret_types {
			return true
		}
		current = unwrap_pointer(current.base_type)
	}
	return false
}

fn (tc &TypeChecker) is_unsupported_hex_call(node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.value != 'hex' || fn_node.children_count == 0 {
		return false
	}
	base_id := tc.a.child(fn_node, 0)
	if tc.receiver_expr_is_pointer(base_id) {
		return true
	}
	base_type := tc.resolve_type(base_id)
	return !tc.is_builtin_hex_receiver(base_type)
}

fn (tc &TypeChecker) call_has_ambiguous_selective_import(node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind == .index && fn_node.children_count > 0 {
		base := tc.a.child_node(fn_node, 0)
		return base.kind == .ident && tc.selective_import_symbol_is_ambiguous(base.value)
	}
	return fn_node.kind == .ident && tc.selective_import_symbol_is_ambiguous(fn_node.value)
}

// c_va_macro_call_name recognizes the macro without allocating a display name
// for every ordinary selector call.
fn (tc &TypeChecker) c_va_macro_call_name(node flat.Node) string {
	if node.children_count == 0 {
		return ''
	}
	callee := tc.a.node(tc.a.child(&node, 0))
	if callee.kind == .selector && callee.children_count > 0 {
		if tc.a.child_node(callee, 0).value != 'C' {
			return ''
		}
		return match callee.value {
			'va_arg' { 'C.va_arg' }
			'va_start' { 'C.va_start' }
			'va_end' { 'C.va_end' }
			'va_copy' { 'C.va_copy' }
			else { '' }
		}
	}
	name := if callee.kind == .ident {
		callee.value
	} else if callee.kind in [.index, .prefix, .array_init] {
		tc.call_display_name(node)
	} else {
		''
	}
	return if name in ['C.va_arg', 'C.va_start', 'C.va_end', 'C.va_copy'] { name } else { '' }
}

// call_display_name updates call display name state for TypeChecker.
fn (tc &TypeChecker) call_display_name(node flat.Node) string {
	if node.children_count == 0 {
		return '<missing>'
	}
	fn_node := tc.a.node(tc.a.child(&node, 0))
	if fn_node.kind == .ident {
		return fn_node.value_text()
	}
	if fn_node.kind == .selector && fn_node.children_count > 0 {
		base := tc.a.child_node(fn_node, 0)
		if base.value_text().len > 0 {
			return '${base.value_text()}.${fn_node.value}'
		}
	}
	if fn_node.kind in [.index, .prefix, .array_init] {
		type_name := flat.source_type_name(tc.type_expr_name(tc.a.child(&node, 0)))
		if type_name.len > 0 {
			return type_name
		}
	}
	return fn_node.value_text()
}

// check_if_expr validates check if expr state for types.
@[direct_array_access]
fn (mut tc TypeChecker) check_if_expr(id flat.NodeId, node flat.Node) {
	if node.children_count < 2 {
		return
	}
	if tc.valid_resolution_fast {
		tc.check_valid_if_expr(id, node)
		return
	}
	value_context := !tc.is_statement_node(id) && tc.expression_node_used_as_value(id)
	cond_id := tc.a.child(&node, 0)
	condition := tc.a.node(cond_id)
	// Branch hints also use .paren nodes, but their parentheses are required.
	if condition.kind == .paren
		&& condition.value !in ['__v3_comptime_d', '_likely_', '_unlikely_']
		&& !tc.if_condition_starts_with_conditional(cond_id)
		&& tc.node_source_starts_with(cond_id, '(') {
		tc.record_warning_at(.condition_mismatch, 'unnecessary `()` in `if` condition, use `if expr {` instead of `if (expr) {`.', cond_id, tc.if_parenthesized_condition_pos(condition))
	}
	saved_mut_local_owners_shared := tc.fn_context.mut_local_owners_shared
	saved_mut_local_owners := tc.share_mut_local_owners()
	defer {
		tc.fn_context.mut_local_owners = saved_mut_local_owners
		tc.fn_context.mut_local_owners_shared = saved_mut_local_owners_shared
	}
	tc.enable_explicit_mut_smartcasts(cond_id)
	guard_bindings := tc.check_condition(cond_id)
	tc.record_constant_condition_diagnostics(cond_id)
	unsafe_alias_base := tc.share_unsafe_alias_owners()
	mut unsafe_alias_paths := []map[string]bool{}
	pointer_alias_base := tc.share_pointer_binding_value_keys()
	mut pointer_alias_paths := []map[string][]string{}
	mut condition_is_true := false
	mut condition_is_false := false
	if value := tc.constant_bool_value(cond_id) {
		condition_is_true = value
		condition_is_false = !value
	}
	smartcasts := tc.extract_smartcasts(cond_id)
	then_id := tc.a.child(&node, 1)
	then_uses_block_scope := guard_bindings.len == 0 && tc.valid_node_id(then_id)
		&& tc.a.nodes[int(then_id)].kind == .block
	// Lock facts are function-wide and updated lexically. Snapshot the base
	// so a conditional `lock()` does not leak onto paths that skip it.
	base_mutex_locks, base_mutex_modes := tc.snapshot_held_mutex_locks()
	mut then_mutex_locks := map[string]int{}
	mut then_mutex_modes := map[string][]u8{}
	mut then_mutex_reachable := false
	had_saved_smartcasts := tc.smartcasts.len > 0
	saved_smartcasts := if had_saved_smartcasts {
		clone_smartcasts(tc.smartcasts)
	} else {
		tc.smartcasts
	}
	for sc in smartcasts {
		if valid_string_data(sc.name) {
			tc.smartcasts[sc.name] = sc.typ
		}
	}
	$if ownership ? {
		if value_context {
			tc.ownership_begin_value_branch_group()
		} else {
			tc.ownership_begin_branch_group()
		}
	}
	tc.push_scope()
	$if ownership ? {
		// The lowered option and result guards open their own cleanup scope, even when
		// every value is bound to `_`.
		if !then_uses_block_scope || tc.if_guard_opens_scope(cond_id) {
			tc.ownership_mark_scope_node(then_id)
		}
	}
	for binding in guard_bindings {
		$if ownership ? {
			tc.ownership_note_binding(binding.name, binding.typ, cond_id)
		}
		owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id(binding.name), binding.name, binding.typ)
		tc.initialize_unknown_pointer_binding(owner, binding.typ)
		if binding.is_mut {
			tc.prepare_mut_local_owner_write()
			tc.fn_context.mut_local_owners[binding.name] = owner
		}
	}
	$if ownership ? {
		tc.ownership_note_guard_call_slots(cond_id)
	}
	tc.check_branch_node(then_id, value_context)
	tc.pop_scope()
	$if ownership ? {
		tc.ownership_end_branch(then_id)
	}
	if !condition_is_false && !tc.stmt_definitely_returns(then_id) {
		unsafe_alias_paths << tc.share_unsafe_alias_owners()
		pointer_alias_paths << tc.share_pointer_binding_value_keys()
		then_mutex_locks, then_mutex_modes = tc.snapshot_held_mutex_locks()
		then_mutex_reachable = true
	}
	// Check the else path from the base facts, not from the then facts.
	tc.restore_held_mutex_locks(base_mutex_locks, base_mutex_modes)
	tc.fn_context.unsafe_reference_alias_owners = unsafe_alias_base
	tc.fn_context.unsafe_alias_owners_shared = true
	// Every update detaches shared maps, so restoring the base needs no copy or comparison.
	tc.fn_context.pointer_binding_value_keys = pointer_alias_base
	tc.fn_context.pointer_binding_values_shared = true
	if had_saved_smartcasts {
		tc.smartcasts = clone_smartcasts(saved_smartcasts)
	} else {
		tc.smartcasts.clear()
	}
	if node.children_count > 2 {
		else_id := tc.a.child(&node, 2)
		else_smartcasts := tc.extract_else_branch_smartcasts(cond_id)
		for sc in else_smartcasts {
			if valid_string_data(sc.name) {
				tc.smartcasts[sc.name] = sc.typ
			}
		}
		$if ownership ? {
			tc.ownership_begin_branch()
		}
		if tc.valid_node_id(else_id) && tc.a.node(else_id).kind == .if_expr {
			tc.fn_context.mut_local_owners = saved_mut_local_owners
			tc.fn_context.mut_local_owners_shared = true
		}
		tc.check_if_else_branch(cond_id, else_id, value_context)
		$if ownership ? {
			tc.ownership_end_branch(else_id)
		}
		if !condition_is_true && !tc.stmt_definitely_returns(else_id) {
			unsafe_alias_paths << tc.share_unsafe_alias_owners()
			pointer_alias_paths << tc.share_pointer_binding_value_keys()
		}
		if else_smartcasts.len > 0 {
			if had_saved_smartcasts {
				tc.smartcasts = clone_smartcasts(saved_smartcasts)
			} else {
				tc.smartcasts.clear()
			}
		}
	} else {
		if !condition_is_true {
			unsafe_alias_paths << unsafe_alias_base
			pointer_alias_paths << pointer_alias_base
		}
		$if ownership ? {
			tc.ownership_add_branch_group_base()
		}
	}
	// Merge held-mutex facts fail-closed: only locks held on every reachable
	// path survive. A conditional `lock()` without `else` never leaks, and a
	// constant condition keeps only its taken side.
	if node.children_count > 2 {
		else_id := tc.a.child(&node, 2)
		else_reachable := !condition_is_true && !tc.stmt_definitely_returns(else_id)
		if condition_is_true {
			// Else is dead; keep the then facts.
			if then_mutex_reachable {
				tc.restore_held_mutex_locks(then_mutex_locks, then_mutex_modes)
			} else {
				tc.restore_held_mutex_locks(base_mutex_locks, base_mutex_modes)
			}
		} else if condition_is_false {
			// Then is dead; current facts are already the else facts.
		} else if then_mutex_reachable && else_reachable {
			else_mutex_locks, else_mutex_modes := tc.snapshot_held_mutex_locks()
			tc.restore_held_mutex_locks(then_mutex_locks, then_mutex_modes)
			// Intersect then with else, leaving the merged facts current.
			// Snapshot else first because intersect reads both inputs.
			then_copy_locks, then_copy_modes := tc.snapshot_held_mutex_locks()
			tc.intersect_held_mutex_locks(then_copy_locks, then_copy_modes, else_mutex_locks,
				else_mutex_modes)
		} else if then_mutex_reachable {
			// Else returns; keep then.
			tc.restore_held_mutex_locks(then_mutex_locks, then_mutex_modes)
		} else if else_reachable {
			// Then returns; current facts are already else.
		} else {
			// Both sides return; keep base to avoid leaking into dead code.
			tc.restore_held_mutex_locks(base_mutex_locks, base_mutex_modes)
		}
	} else {
		if condition_is_true {
			// No else and always taken; keep the then facts.
			if then_mutex_reachable {
				tc.restore_held_mutex_locks(then_mutex_locks, then_mutex_modes)
			} else {
				tc.restore_held_mutex_locks(base_mutex_locks, base_mutex_modes)
			}
		} else if condition_is_false || !then_mutex_reachable {
			tc.restore_held_mutex_locks(base_mutex_locks, base_mutex_modes)
		} else {
			// Paths: then taken vs skipped. Keep only what both hold. The
			// current facts were already restored to the base above, so the
			// saved then facts must be intersected with the base explicitly.
			tc.restore_held_mutex_locks(then_mutex_locks, then_mutex_modes)
			then_copy_locks, then_copy_modes := tc.snapshot_held_mutex_locks()
			tc.intersect_held_mutex_locks(then_copy_locks, then_copy_modes, base_mutex_locks,
				base_mutex_modes)
		}
	}
	tc.fn_context.unsafe_reference_alias_owners = intersect_unsafe_reference_alias_states(unsafe_alias_paths, unsafe_alias_base)
	tc.fn_context.unsafe_alias_owners_shared = false
	tc.fn_context.pointer_binding_value_keys = merge_pointer_binding_snapshots(pointer_alias_paths, pointer_alias_base)
	tc.fn_context.pointer_binding_values_shared = false
	$if ownership ? {
		tc.ownership_end_branch_group()
	}
	if value_context {
		tc.check_if_value_requirements(id, node, then_id)
	}
	if !value_context {
		return
	}
	value_count := tc.enclosing_multi_assign_value_count(id)
	if value_count > 1 {
		if _ := tc.multi_expr_tail_types(id, value_count) {
			if groups := tc.multi_expr_tail_type_groups(id, value_count) {
				if groups.len > 1 {
					first := groups[0]
					for group in groups[1..] {
						if !multi_return_wrapper_shapes_match(first, group) {
							if tc.should_diagnose(id) {
								pos := token.new_span(node.pos.id, node.pos.offset, node.pos.offset + 2)
								first_name := Type(MultiReturn{
									types: first
								}).name()
								group_name := Type(MultiReturn{
									types: group
								}).name()
								tc.record_error_at(.if_branch_mismatch, 'mismatched types `${first_name}` and `${group_name}`', id, pos)
							}
							return
						}
					}
				}
			}
			return
		}
	}
	for sc in smartcasts {
		if valid_string_data(sc.name) {
			tc.smartcasts[sc.name] = sc.typ
		}
	}
	then_type := tc.branch_tail_type(then_id)
	if had_saved_smartcasts {
		tc.smartcasts = saved_smartcasts
	} else {
		tc.smartcasts.clear()
	}
	mut else_type := builtin_void_type
	if node.children_count > 2 {
		else_id := tc.a.child(&node, 2)
		else_type = tc.branch_tail_type(else_id)
	}
	if then_type !is Void && else_type !is Void {
		else_id := tc.a.child(&node, 2)
		if tc.branch_has_value_tail(then_id) && tc.branch_has_value_tail(else_id)
			&& !tc.if_branch_types_compatible(then_type, else_type, tc.branch_tail_is_array_literal(then_id), tc.branch_tail_is_array_literal(else_id))
			&& !tc.if_branch_multi_return_compatible(then_type, then_id, else_type, else_id)
			&& !tc.translated_numeric_expr_compatible(id, then_type, else_type)
			&& !tc.translated_char_pointer_expr_compatible(id, then_type, else_type) {
			if tc.if_branch_empty_array_compatible(then_type, then_id, else_type, else_id) {
				return
			}
			then_tail := tc.branch_tail_expr_id(then_id)
			else_tail := tc.branch_tail_expr_id(else_id)
			if tc.if_branch_none_has_option_context(then_type, then_tail, else_type, else_tail) {
				if _ := inferred_contextual_if_type(then_type, else_type) {
					return
				}
				if expected := tc.expected_context_for_expr(id) {
					if expected is OptionType || is_ierror_type(expected) {
						return
					}
				}
			}
			if tc.if_branch_error_has_result_context(then_type, else_type) {
				if expected := tc.expected_context_for_expr(id) {
					if expected is ResultType || is_ierror_type(expected) {
						return
					}
				}
			}
			if tc.if_branch_enum_shorthand_compatible(then_type, then_tail, else_type, else_tail) {
				return
			}
			if expected := tc.expected_context_for_expr(id) {
				if tc.constant_if_selected_branch_compatible_with_expected(node, expected) {
					return
				}
				branches_match_expected := tc.if_branch_types_compatible_with_expected(then_type, then_tail, else_type, else_tail, expected)
				if branches_match_expected {
					return
				}
			}
			if tc.if_chain_option_head_accepts(id, then_id, else_id, then_type, else_type) {
				return
			}
			if tc.should_diagnose(id) {
				pos := token.new_span(node.pos.id, node.pos.offset, node.pos.offset + 2)
				if (then_type is OptionType) != (else_type is OptionType)
					|| (then_type is ResultType) != (else_type is ResultType) {
					mut then_name := then_type.name()
					mut else_name := else_type.name()
					if then_types := tc.branch_explicit_comma_tail_types(then_id) {
						if else_types := tc.branch_explicit_comma_tail_types(else_id) {
							if then_types.len == else_types.len {
								then_name = Type(MultiReturn{
									types: then_types
								}).name()
								else_name = Type(MultiReturn{
									types: else_types
								}).name()
							}
						}
					}
					tc.record_error_at(.if_branch_mismatch, 'mismatched types `${then_name}` and `${else_name}`', id, pos)
				} else {
					then_name := tc.diagnostic_expr_type_name(then_tail, then_type)
					else_name := tc.diagnostic_expr_type_name(else_tail, else_type)
					tc.record_error_at(.if_branch_mismatch, 'mismatched types `${then_name}` and `${else_name}`', id, pos)
				}
			}
		}
	}
}

// check_if_else_branch checks the `else` branch `else_id` of an `if`. After an
// `if x := call() {` guard, a plain `else` block names the error of the call
// `err`, as an `or {}` block does; an `else if` does not.
fn (mut tc TypeChecker) check_if_else_branch(cond_id flat.NodeId, else_id flat.NodeId, value_context bool) {
	names_err := tc.valid_node_id(cond_id) && tc.a.node(cond_id).kind == .decl_assign
		&& tc.valid_node_id(else_id) && tc.a.node(else_id).kind != .if_expr
		&& tc.failure_has_error(cond_id)
	if names_err {
		tc.push_scope()
		if tc.has_ierror_interface() {
			tc.cur_scope.insert_id(flat.source_type_id('err'), 'err', tc.parse_type(ierror_source_interface_name))
		}
	}
	tc.check_branch_node(else_id, value_context)
	if names_err {
		tc.pop_scope()
	}
}

// err_block_holds reports whether the identifier `id` is in a block that names
// the error it handles `err`: an `or {}` block, or the plain `else` block right
// after an `if x := call() {` guard. It follows the tree rather than the scopes,
// for the checks that keep no scope for such a block.
pub fn (tc &TypeChecker) err_block_holds(id flat.NodeId) bool {
	mut child := id
	mut parent := tc.direct_parent_id(child)
	for tc.valid_node_id(parent) {
		node := tc.a.node(parent)
		if node.kind in [.fn_decl, .fn_literal, .lambda_expr, .file] {
			return false
		}
		if node.kind == .or_expr && node.children_count > 1 && tc.a.child(node, 1) == child
			&& tc.failure_has_error(tc.a.child(node, 0)) {
			return true
		}
		if node.kind == .if_expr && node.children_count > 2 && tc.a.child(node, 2) == child
			&& tc.a.node(child).kind != .if_expr && tc.a.child_node(node, 0).kind == .decl_assign
			&& tc.failure_has_error(tc.a.child(node, 0)) {
			return true
		}
		child = parent
		parent = tc.direct_parent_id(child)
	}
	return false
}

// check_valid_if_expr preserves scopes, guard bindings, smartcasts, and branch
// expression typing without rebuilding diagnostics for the valid self-host input.
fn (mut tc TypeChecker) check_valid_if_expr(id flat.NodeId, node flat.Node) {
	value_context := !tc.is_statement_node(id) && tc.expression_node_used_as_value(id)
	cond_id := tc.a.child(&node, 0)
	saved_mut_local_owners_shared := tc.fn_context.mut_local_owners_shared
	saved_mut_local_owners := tc.share_mut_local_owners()
	defer {
		tc.fn_context.mut_local_owners = saved_mut_local_owners
		tc.fn_context.mut_local_owners_shared = saved_mut_local_owners_shared
	}
	tc.enable_explicit_mut_smartcasts(cond_id)
	guard_bindings := tc.check_condition(cond_id)
	smartcasts := tc.extract_smartcasts(cond_id)
	had_saved_smartcasts := tc.smartcasts.len > 0
	saved_smartcasts := if had_saved_smartcasts {
		clone_smartcasts(tc.smartcasts)
	} else {
		tc.smartcasts
	}
	for sc in smartcasts {
		if valid_string_data(sc.name) {
			tc.smartcasts[sc.name] = sc.typ
		}
	}
	then_id := tc.a.child(&node, 1)
	tc.push_scope()
	for binding in guard_bindings {
		owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id(binding.name), binding.name, binding.typ)
		tc.initialize_unknown_pointer_binding(owner, binding.typ)
		if binding.is_mut {
			tc.prepare_mut_local_owner_write()
			tc.fn_context.mut_local_owners[binding.name] = owner
		}
	}
	tc.check_branch_node(then_id, value_context)
	if value_context {
		tc.branch_tail_type(then_id)
	}
	tc.pop_scope()
	if had_saved_smartcasts {
		tc.smartcasts = clone_smartcasts(saved_smartcasts)
	} else {
		tc.smartcasts.clear()
	}
	if node.children_count > 2 {
		else_id := tc.a.child(&node, 2)
		for sc in tc.extract_else_branch_smartcasts(cond_id) {
			if valid_string_data(sc.name) {
				tc.smartcasts[sc.name] = sc.typ
			}
		}
		if tc.valid_node_id(else_id) && tc.a.node(else_id).kind == .if_expr {
			tc.fn_context.mut_local_owners = saved_mut_local_owners
			tc.fn_context.mut_local_owners_shared = true
		}
		tc.check_if_else_branch(cond_id, else_id, value_context)
		if value_context {
			tc.branch_tail_type(else_id)
		}
	}
	if had_saved_smartcasts {
		tc.smartcasts = saved_smartcasts
	} else {
		tc.smartcasts.clear()
	}
}

// The parser requires a group when an if condition starts with a match. It rejects a group
// that starts with another if, except in translated code.
fn (tc &TypeChecker) if_condition_starts_with_conditional(id flat.NodeId) bool {
	mut current := id
	for tc.valid_node_id(current) {
		node := tc.a.node(current)
		if node.kind in [.if_expr, .match_stmt] {
			return true
		}
		if node.kind !in [.paren, .infix, .selector, .index, .call, .as_expr]
			|| node.children_count == 0 {
			return false
		}
		current = tc.a.child(node, 0)
	}
	return false
}

fn (tc &TypeChecker) if_parenthesized_condition_pos(condition flat.Node) token.Pos {
	file := tc.a.source_files[condition.pos.id] or { return condition.pos }
	source := tc.source_texts_by_file[file.name] or { return condition.pos }
	condition_start := int_max(0, int_min(condition.pos.offset, source.len))
	condition_end := int_max(condition_start, int_min(condition.pos.end, source.len))
	position := file.position(condition.pos)
	line_start := file.line_start(position.line)
	mut start := condition_start
	if line_start < condition_start {
		prefix := source[line_start..condition_start]
		if relative_if := prefix.last_index('if') {
			start = line_start + relative_if
			before_if := prefix[..relative_if].trim_right(' \t')
			if before_if.ends_with('else') {
				if relative_else := prefix[..relative_if].last_index('else') {
					start = line_start + relative_else
				}
			}
		}
	}
	return token.new_span(condition.pos.id, start, condition_end)
}

fn (tc &TypeChecker) branch_explicit_comma_tail_types(id flat.NodeId) ?[]Type {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .block && node.value == 'comma_exprs' {
		mut tail_types := []Type{cap: node.children_count}
		for i in 0 .. node.children_count {
			stmt_id := tc.a.child(node, i)
			if !tc.valid_node_id(stmt_id) {
				return none
			}
			stmt := tc.a.node(stmt_id)
			if stmt.kind != .expr_stmt || stmt.children_count != 1 {
				return none
			}
			value_id := tc.a.child(stmt, 0)
			typ := if tc.a.node(value_id).kind == .none_expr {
				builtin_none_type
			} else {
				tc.expr_type(value_id) or { tc.resolve_type(value_id) }
			}
			if typ is Unknown || (!type_has_runtime_value(typ) && typ !is None) {
				return none
			}
			tail_types << typ
		}
		return if tail_types.len > 1 { tail_types } else { none }
	}
	if node.kind !in [.block, .match_branch] || node.children_count == 0 {
		return none
	}
	return tc.branch_explicit_comma_tail_types(tc.a.child(node, node.children_count - 1))
}

fn (mut tc TypeChecker) check_if_value_requirements(id flat.NodeId, node flat.Node, then_id flat.NodeId) {
	tc.check_empty_or_value_tail(then_id)
	if !tc.branch_has_value_tail(then_id) && !tc.stmt_definitely_returns(then_id)
		&& !tc.branch_tail_never_returns(then_id) {
		tc.record_error_at(.if_branch_mismatch, '`if` expression requires an expression as the last statement of every branch', then_id, tc.if_branch_missing_value_pos(then_id))
	}
	if node.children_count <= 2 {
		pos := token.new_span(node.pos.id, node.pos.offset, node.pos.offset + 2)
		tc.record_error_at(.if_branch_mismatch, '`if` expression needs `else` clause', id, pos)
		return
	}
	else_id := tc.a.child(&node, 2)
	tc.check_empty_or_value_tail(else_id)
	if !tc.branch_has_value_tail(else_id) && !tc.stmt_definitely_returns(else_id)
		&& !tc.branch_tail_never_returns(else_id) {
		tc.record_error_at(.if_branch_mismatch, '`if` expression requires an expression as the last statement of every branch', else_id, tc.if_branch_missing_value_pos(else_id))
	}
	if tc.if_expr_all_tails_are_none(node) && !tc.expr_has_explicit_option_context(id) {
		pos := token.new_span(node.pos.id, node.pos.offset, node.pos.offset + 2)
		tc.record_error_at(.if_branch_mismatch, 'invalid if expression, must supply at least one value other than `none`', id, pos)
	}
}

// expr_has_explicit_option_context reports whether the value expression `id` is
// checked against an option or result type, such as the value of `return` in a
// `?T` function. V1 types an all-`none` `if`/`match` by that context, so it is
// not an untyped `none` value then.
fn (tc &TypeChecker) expr_has_explicit_option_context(id flat.NodeId) bool {
	if tc.expected_expr_id < 0 || !tc.expr_is_value_tail_of(flat.NodeId(tc.expected_expr_id), id) {
		return false
	}
	expected := unalias_type(tc.expected_expr_type)
	return expected is OptionType || expected is ResultType
}

fn (tc &TypeChecker) if_branch_missing_value_pos(branch_id flat.NodeId) token.Pos {
	if !tc.valid_node_id(branch_id) {
		return token.Pos{}
	}
	branch := tc.a.node(branch_id)
	if branch.kind != .block || branch.children_count == 0 {
		return tc.if_branch_header_pos(branch_id)
	}
	tail_id := tc.a.child(branch, branch.children_count - 1)
	if !tc.valid_node_id(tail_id) {
		return tc.if_branch_header_pos(branch_id)
	}
	tail := tc.a.node(tail_id)
	if tail.kind in [.assign, .decl_assign, .selector_assign, .index_assign]
		&& tail.children_count >= 2 {
		lhs_id := tc.a.child(tail, 0)
		rhs_id := tc.a.child(tail, 1)
		if tail.op != .assign {
			return tc.compound_assignment_operator_pos(lhs_id, rhs_id, assignment_operator_text(tail.op))
		}
		return tc.assignment_operator_pos(*tail, lhs_id, rhs_id)
	}
	return tail.pos
}

fn (mut tc TypeChecker) check_empty_or_value_tail(branch_id flat.NodeId) {
	tail_id := tc.branch_tail_expr_id(branch_id)
	if !tc.valid_node_id(tail_id) {
		return
	}
	tail := tc.a.node(tail_id)
	if tail.kind == .if_expr
		&& tc.errors.any(it.msg == '`if` expression requires an expression as the last statement of every branch'
			&& it.pos.id == tail.pos.id && it.pos.offset >= tail.pos.offset
			&& it.pos.end <= tail.pos.end) {
		return
	}
	if tail.kind == .or_expr && tail.children_count >= 2 {
		fallback := tc.a.child_node(tail, 1)
		if fallback.kind == .block && fallback.children_count == 0 {
			source_id := tc.a.child(tail, 0)
			source := tc.a.node(source_id)
			tc.record_error_at(.if_branch_mismatch, 'the final expression in `if` or `match`, must have a value of a non-void type', source_id, source.pos)
			return
		}
	}
	mut tail_type := tc.resolve_type(tail_id)
	if unalias_type(tail_type) is Void {
		// The branch is checked by now. A memoized `void` can be from before, when
		// an inferred generic call in the tail had no type yet
		// (`u32(1) << at(&cols[0], 0).from`), so resolve the tail again (inside any
		// parentheses, whose own resolution would read the memo).
		mut value_id := tail_id
		for tc.a.node(value_id).kind == .paren && tc.a.node(value_id).children_count > 0 {
			value_id = tc.a.child(tc.a.node(value_id), 0)
		}
		tail_type = tc.resolve_type_uncached(value_id)
	}
	if unalias_type(tail_type) is Void && !tc.branch_tail_never_returns(branch_id)
		&& !tc.stmt_definitely_returns(tail_id)
		&& !tc.expr_subtree_has_undefined_variable_error(tail_id) {
		tc.record_error_at(.if_branch_mismatch, 'the final expression in `if` or `match`, must have a value of a non-void type', tail_id, tail.pos)
	}
}

fn (tc &TypeChecker) if_expr_all_tails_are_none(node flat.Node) bool {
	if node.children_count <= 2 {
		return false
	}
	then_tail := tc.branch_tail_expr_id(tc.a.child(&node, 1))
	if !tc.branch_tail_is_none_literal(then_tail) {
		return false
	}
	else_id := tc.a.child(&node, 2)
	else_node := tc.a.node(else_id)
	if else_node.kind == .if_expr {
		return tc.if_expr_all_tails_are_none(else_node)
	}
	return tc.branch_tail_is_none_literal(tc.branch_tail_expr_id(else_id))
}

fn (tc &TypeChecker) if_branch_header_pos(id flat.NodeId) token.Pos {
	node := tc.a.node(id)
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	brace := node.pos.offset
	if brace < 0 || brace >= source.len {
		return node.pos
	}
	prefix := source[..brace]
	line_start := if idx := prefix.last_index('\n') { idx + 1 } else { 0 }
	line_prefix := source[line_start..brace]
	start := if idx := line_prefix.last_index('else') {
		line_start + idx
	} else if idx := line_prefix.last_index('if') {
		line_start + idx
	} else {
		brace
	}
	mut end := brace
	for end > start && source[end - 1] in [` `, `\t`] {
		end--
	}
	return token.new_span(node.pos.id, start, end)
}

fn (mut tc TypeChecker) enable_explicit_mut_smartcasts(id flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind == .is_expr && node.children_count > 0 {
		tc.enable_explicit_mut_smartcast_target(tc.a.child(node, 0))
		return
	}
	if node.kind == .infix && node.op in [.logical_and, .logical_or] {
		for i in 0 .. node.children_count {
			tc.enable_explicit_mut_smartcasts(tc.a.child(node, i))
		}
		return
	}
	if node.kind == .infix && node.op in [.eq, .ne] {
		for i in 0 .. node.children_count {
			tc.enable_explicit_mut_smartcast_target(tc.a.child(node, i))
		}
		return
	}
	if node.kind == .paren && node.children_count > 0 {
		tc.enable_explicit_mut_smartcasts(tc.a.child(node, 0))
	}
}

fn (mut tc TypeChecker) enable_explicit_mut_smartcast_target(id flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	if !tc.expr_has_explicit_mut_marker(id) {
		return
	}
	root_id := tc.lvalue_root_ident(id) or { return }
	root := tc.a.node(root_id)
	if root.value.len == 0 || root.value == '_' {
		return
	}
	owner := tc.cur_scope.lookup_owner_id(root.name_id()) or { return }
	if !tc.ident_is_mutable_lvalue(root.value) {
		tc.record_error_at(.assignment_mismatch, '`${root.value}` is immutable, declare it with `mut` to make it mutable', root_id, tc.node_value_diagnostic_pos(root_id))
	}
	tc.prepare_mut_local_owner_write()
	tc.fn_context.mut_local_owners[root.value] = owner
}

fn (mut tc TypeChecker) record_constant_condition_diagnostics(id flat.NodeId) {
	value := tc.constant_bool_value(id) or { return }
	pos := tc.constant_condition_diagnostic_pos(id)
	// Test files routinely use constant conditions on purpose (e.g. `if true`
	// to exercise a branch), so the notice is pure noise there. The
	// self-comparison warning below is kept, since it points at a probable bug.
	if !is_regular_v_test_file(tc.cur_file) {
		tc.record_notice_at(.condition_mismatch, if value {
			'condition is always true'
		} else {
			'condition is always false'
		}, id, pos)
	}
	if value && tc.is_always_true_self_comparison(id) {
		tc.record_warning_at(.condition_mismatch, 'self-comparison in `if` condition is always true; following branches may be unreachable', id, pos)
	}
}

fn (tc &TypeChecker) constant_condition_diagnostic_pos(id flat.NodeId) token.Pos {
	node := tc.a.node(id)
	if node.kind != .infix || node.op !in [.logical_and, .logical_or] {
		return node.pos
	}
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	if node.pos.offset < 0 || node.pos.offset > source.len {
		return node.pos
	}
	prefix := source[..node.pos.offset]
	line_start := if idx := prefix.last_index('\n') { idx + 1 } else { 0 }
	return token.new_span(node.pos.id, line_start, int_min(line_start + 1, source.len))
}

fn (tc &TypeChecker) constant_bool_value(id flat.NodeId) ?bool {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .paren && node.children_count > 0 {
		return tc.constant_bool_value(tc.a.child(node, 0))
	}
	if node.kind == .bool_literal {
		return node.value == 'true'
	}
	if node.kind != .infix || node.children_count < 2 {
		return none
	}
	lhs_id := tc.a.child(node, 0)
	rhs_id := tc.a.child(node, 1)
	if node.op == .logical_and {
		lhs := tc.constant_bool_value(lhs_id)?
		rhs := tc.constant_bool_value(rhs_id)?
		return lhs && rhs
	}
	if node.op == .logical_or {
		lhs := tc.constant_bool_value(lhs_id)?
		rhs := tc.constant_bool_value(rhs_id)?
		return lhs || rhs
	}
	return tc.constant_comparison_value(lhs_id, rhs_id, node.op)
}

fn (tc &TypeChecker) constant_comparison_value(lhs_id flat.NodeId, rhs_id flat.NodeId, op flat.Op) ?bool {
	if op !in [.eq, .ne, .lt, .le, .gt, .ge] {
		return none
	}
	if tc.same_simple_comparison_expr(lhs_id, rhs_id) {
		return match op {
			.eq, .le, .ge { true }
			.ne, .lt, .gt { false }
			else { false }
		}
	}
	lhs := tc.constant_scalar_value(lhs_id)?
	rhs := tc.constant_scalar_value(rhs_id)?
	if lhs.kind != rhs.kind {
		return none
	}
	if lhs.kind in [u8(1), 2] {
		return match op {
			.eq { lhs.number == rhs.number }
			.ne { lhs.number != rhs.number }
			.lt { lhs.number < rhs.number }
			.le { lhs.number <= rhs.number }
			.gt { lhs.number > rhs.number }
			.ge { lhs.number >= rhs.number }
			else { false }
		}
	}
	if lhs.kind == 3 {
		return match op {
			.eq { lhs.text == rhs.text }
			.ne { lhs.text != rhs.text }
			.lt { lhs.text < rhs.text }
			.le { lhs.text <= rhs.text }
			.gt { lhs.text > rhs.text }
			.ge { lhs.text >= rhs.text }
			else { false }
		}
	}
	if lhs.kind == 4 {
		return match op {
			.eq { lhs.bool_value == rhs.bool_value }
			.ne { lhs.bool_value != rhs.bool_value }
			else { none }
		}
	}
	if lhs.kind == 5 {
		return match op {
			.eq { true }
			.ne { false }
			else { none }
		}
	}
	return none
}

fn (tc &TypeChecker) constant_scalar_value(id flat.NodeId) ?ConstantScalar {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .paren && node.children_count > 0 {
		return tc.constant_scalar_value(tc.a.child(node, 0))
	}
	return match node.kind {
		.int_literal {
			ConstantScalar{
				kind:   1
				number: f64(v_int_literal_value(node.value)?)
			}
		}
		.float_literal {
			ConstantScalar{
				kind:   1
				number: node.value.f64()
			}
		}
		.char_literal {
			ConstantScalar{
				kind:   2
				number: f64(match_char_literal_value(node.value)?)
			}
		}
		.string_literal {
			ConstantScalar{
				kind: 3
				text: node.value
			}
		}
		.bool_literal {
			ConstantScalar{
				kind:       4
				bool_value: node.value == 'true'
			}
		}
		.none_expr {
			ConstantScalar{
				kind: 5
			}
		}
		else {
			none
		}
	}
}

fn (tc &TypeChecker) same_simple_comparison_expr(lhs_id flat.NodeId, rhs_id flat.NodeId) bool {
	lhs := tc.simple_comparison_expr(lhs_id) or { return false }
	rhs := tc.simple_comparison_expr(rhs_id) or { return false }
	if tc.resolve_type(lhs_id).is_float() || tc.resolve_type(rhs_id).is_float() {
		return false
	}
	return lhs == rhs
}

fn (tc &TypeChecker) is_always_true_self_comparison(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .paren && node.children_count > 0 {
		return tc.is_always_true_self_comparison(tc.a.child(node, 0))
	}
	return node.kind == .infix && node.op == .eq && node.children_count >= 2
		&& tc.same_simple_comparison_expr(tc.a.child(node, 0), tc.a.child(node, 1))
}

fn (tc &TypeChecker) simple_comparison_expr(id flat.NodeId) ?string {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .paren && node.children_count > 0 {
		return tc.simple_comparison_expr(tc.a.child(node, 0))
	}
	if node.kind !in [.ident, .selector] {
		return none
	}
	key := tc.expr_key(id)
	return if key.len > 0 { key } else { none }
}

fn (tc &TypeChecker) if_branch_empty_array_compatible(a &Type, a_branch flat.NodeId, b &Type, b_branch flat.NodeId) bool {
	a_empty := tc.expr_is_empty_bare_array_literal(tc.branch_tail_expr_id(a_branch))
	b_empty := tc.expr_is_empty_bare_array_literal(tc.branch_tail_expr_id(b_branch))
	return (a_empty && array_like_elem_type(b) != none)
		|| (b_empty && array_like_elem_type(a) != none)
}

fn (tc &TypeChecker) expr_is_empty_bare_array_literal(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	return node.kind == .array_literal && node.children_count == 0
}

fn (tc &TypeChecker) if_branch_none_has_option_context(a &Type, a_tail flat.NodeId, b &Type, b_tail flat.NodeId) bool {
	if (a is None || is_option_void_type(a)) && tc.branch_tail_is_none_literal(a_tail) {
		return b !is Void && b !is None && !is_option_void_type(b)
	}
	if (b is None || is_option_void_type(b)) && tc.branch_tail_is_none_literal(b_tail) {
		return a !is Void && a !is None && !is_option_void_type(a)
	}
	return false
}

fn (tc &TypeChecker) if_branch_error_has_result_context(a &Type, b &Type) bool {
	_ = tc
	if is_ierror_type(a) {
		return b !is Void && !is_ierror_type(b)
	}
	if is_ierror_type(b) {
		return a !is Void && !is_ierror_type(a)
	}
	return false
}

// match_branch_error_value_mix reports whether unifying `expected` (from the
// earlier match value tails) with `actual` mixes an `error(...)` IError tail
// with a concrete value tail. The inference would adopt a Result type for the
// mix, but codegen declares the lowered temp from the value branch, so the
// mix cannot compile: reject it like v1 did instead of inferring a Result.
fn (tc &TypeChecker) match_branch_error_value_mix(expected Type, actual Type) bool {
	_ = tc
	clean_expected := unalias_type(expected)
	clean_actual := unalias_type(actual)
	if is_ierror_type(clean_expected) {
		return match_branch_tail_is_concrete_value(clean_actual)
	}
	if is_ierror_type(clean_actual) {
		return match_branch_tail_is_concrete_value(clean_expected)
	}
	return false
}

// match_branch_tail_is_concrete_value reports whether a branch tail type is a
// plain value (not void, none, error, option, or result), i.e. a type the
// lowered match temp can actually be declared with.
fn match_branch_tail_is_concrete_value(typ Type) bool {
	return typ !is Void && typ !is Unknown && typ !is None && !is_ierror_type(typ)
		&& typ !is OptionType && typ !is ResultType
}

fn (mut tc TypeChecker) if_branch_enum_shorthand_compatible(a Type, a_tail flat.NodeId, b Type, b_tail flat.NodeId) bool {
	if a is Enum && tc.valid_node_id(b_tail) && tc.a.nodes[int(b_tail)].kind == .enum_val {
		return tc.type_compatible(tc.resolve_expr(b_tail, a), a)
	}
	if b is Enum && tc.valid_node_id(a_tail) && tc.a.nodes[int(a_tail)].kind == .enum_val {
		return tc.type_compatible(tc.resolve_expr(a_tail, b), b)
	}
	return false
}

fn (mut tc TypeChecker) check_sum_reference_argument(id flat.NodeId, actual &Type, expected &Type) bool {
	sum := unalias_and_unwrap_pointer_type(expected)
	if sum !is SumType {
		return true
	}
	storage := tc.declared_receiver_expr_type(id) or { *actual }
	narrowed := tc.smartcast_type(id) or { storage }
	view := unalias_and_unwrap_pointer_type(narrowed)
	actual_sum := if view is SumType {
		Type(view)
	} else {
		unalias_and_unwrap_pointer_type(storage)
	}
	if semantic_types_equal(sum, actual_sum) {
		return true
	}
	message := 'sum type reference requires `${sum.name()}` storage'
	tc.record_error_at(.call_arg_mismatch, message, id, tc.call_argument_diagnostic_pos(id))
	return false
}

// concrete_args_text resolves indexed types at a text integration boundary.
fn (value &GenericCompileErrorInstantiation) concrete_args_text() []string {
	return value.concrete_args.names()
}

fn (tc &TypeChecker) type_expr_name(id flat.NodeId) u32 {
	if int(id) < 0 {
		return u32(0)
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			if resolved_id := tc.resolve_selective_import_type_symbol_text_id(node.value_text()) {
				return resolved_id
			}
			return node.source_value_id()
		}
		.selector {
			if node.children_count == 0 {
				return node.source_value_id()
			}
			base_node_id := tc.a.child(&node, 0)
			base_node := tc.a.nodes[int(base_node_id)]
			base_id := if base_node.kind == .ident {
				if resolved := tc.resolve_import_alias(base_node.value_text()) {
					flat.source_type_id(resolved)
				} else {
					tc.type_expr_name(base_node_id)
				}
			} else {
				tc.type_expr_name(base_node_id)
			}
			if base_id == 0 {
				return node.source_value_id()
			}
			return flat.source_type_composition_two(.qualified, base_id, node.source_value_id())
		}
		.index {
			if node.children_count < 2 || node.value == 'range' {
				return u32(0)
			}
			base_id := tc.type_expr_name(tc.a.child(&node, 0))
			if base_id == 0 {
				return u32(0)
			}
			mut parts := [base_id]
			for i in 1 .. node.children_count {
				arg_id := tc.type_expr_name(tc.a.child(&node, i))
				if arg_id == 0 {
					return u32(0)
				}
				parts << arg_id
			}
			return flat.source_type_composition(.generic, parts)
		}
		.array_init {
			if node.source_value_id() == 0 {
				return u32(0)
			}
			return flat.source_type_composition_one(.array, node.source_value_id())
		}
		.prefix {
			if node.children_count == 0 {
				return u32(0)
			}
			child_id := tc.type_expr_name(tc.a.child(&node, 0))
			if child_id == 0 {
				return u32(0)
			}
			if node.op == .amp {
				return flat.source_type_composition_one(.pointer, child_id)
			}
			return child_id
		}
		else {
			return u32(0)
		}
	}
}

// flag_enum_method_call_info returns the call of the built-in method `method` of a flag enum,
// like `has` or `set`, on a receiver of type `base_type`, whose type without pointers is
// `receiver`: the flag enum or an alias of it. The flags are values of `receiver`, also for a
// pointer receiver.
fn flag_enum_method_call_info(receiver Type, base_type Type, method string) ?CallInfo {
	flag_enum := unalias_type(receiver)
	if flag_enum !is Enum || !(flag_enum as Enum).is_flag {
		return none
	}
	return match method {
		'has', 'all' {
			CallInfo{
				name:         ''
				params:       tarr2(base_type, receiver)
				return_type:  builtin_bool_type
				has_receiver: true
				params_known: true
			}
		}
		'set', 'clear', 'toggle' {
			CallInfo{
				name:         ''
				params:       tarr2(base_type, receiver)
				return_type:  builtin_void_type
				has_receiver: true
				params_known: true
			}
		}
		'set_all', 'clear_all' {
			CallInfo{
				name:         ''
				params:       tarr1(base_type)
				return_type:  builtin_void_type
				has_receiver: true
				params_known: true
			}
		}
		'is_empty' {
			CallInfo{
				name:         ''
				params:       tarr1(base_type)
				return_type:  builtin_bool_type
				has_receiver: true
				params_known: true
			}
		}
		else {
			none
		}
	}
}

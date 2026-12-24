// H-lang-inspired ABI and safety tooling for the V MCP server.
//
// Layouts come from the compiler's own parser and flat AST (`astquery.parse`),
// not from a line-based text parser: the flat AST separates fields from bodies,
// comments and strings, keeps field type syntax in `typ_text()`, and exposes
// `@[...]` attributes as `@attributes:<node>` directives. It also works on files
// that do not compile yet and needs no target toolchain.
//
// Everything here is a deterministic static source-level C-ABI model. It is NOT
// a cross-compiled binary check: no code is generated for the target.
module main

import mcp
import os
import strconv
import v.astjson
import v.astquery
import v.flat
import v.token

const abi_model_version = 'static-source-abi-v1'

const abi_model_note = 'Static source-level C-ABI model, not a cross-compiled binary check.'

// AbiTarget is one target's pointer width.
struct AbiTarget {
	name string
	ptr  int
}

struct AbiFieldDecl {
	name            string
	typ             string
	explicit_offset int = -1
}

struct AbiDecl {
	name      string
	file      string
	line      int
	packed    bool
	min_align int
	min_size  int
mut:
	fields []AbiFieldDecl
}

struct AbiFieldLayout {
	name   string
	typ    string
	offset int
	size   int
	align  int
	reason string
}

struct AbiStructLayout {
	name   string
	file   string
	line   int
	packed bool
mut:
	size     int
	align    int
	complete bool
	fields   []AbiFieldLayout
}

struct AbiExport {
	name      string
	symbol    string
	signature string
	file      string
	line      int
}

struct AbiModel {
	target AbiTarget
mut:
	decls      map[string]AbiDecl
	order      []string
	exports    []AbiExport
	layouts    map[string]AbiStructLayout
	unresolved []string
	active     map[string]bool
}

// spec_abi_layout declares `v_abi_layout`.
fn spec_abi_layout() ToolSpec {
	return read_only_spec('v_abi_layout',
		'Static C-ABI struct layout and @[export] functions for a target; source-level model, not a binary check.',
		input_schema([], {
			'target':  SchemaProperty{
				kind:        'string'
				description: 'Target such as linux-amd64 or generic-32 (default generic-64).'
			}
			'source':  SchemaProperty{
				kind:        'string'
				description: 'A .v file. Defaults to project sources.'
			}
			'sources': SchemaProperty{
				kind:        'array'
				description: 'List of .v files.'
			}
			'filter':  SchemaProperty{
				kind:        'string'
				description: 'Name prefix.'
			}
		}), tool_abi_layout)
}

// spec_abi_diff declares `v_abi_diff`.
fn spec_abi_diff() ToolSpec {
	return read_only_spec('v_abi_diff',
		'Compare static C-ABI layouts between two targets; source-level model, not a binary check.',
		input_schema(['from_target', 'to_target'], {
			'source':      SchemaProperty{
				kind:        'string'
				description: 'One .v file. Defaults to project sources.'
			}
			'sources':     SchemaProperty{
				kind:        'array'
				description: 'List of .v files to inspect.'
			}
			'from_target': SchemaProperty{
				kind:        'string'
				description: 'Baseline target, e.g. generic-32.'
			}
			'to_target':   SchemaProperty{
				kind:        'string'
				description: 'Comparison target, e.g. linux-amd64.'
			}
			'filter':      SchemaProperty{
				kind:        'string'
				description: 'Struct name prefix.'
			}
		}), tool_abi_diff)
}

// tool_abi_layout answers `v_abi_layout`.
fn tool_abi_layout(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	target_name := args.text('target', 'generic-64')
	target := abi_target(target_name) or { return error_json(err.msg()) }
	paths := abi_source_paths(ws, args) or { return error_json(err.msg()) }
	model := abi_build_model(ws, paths, target)
	filter := args.text('filter', '')
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('target')
	w.string(target.name)
	w.key('pointer_size')
	w.number(target.ptr)
	w.key('model')
	w.string(abi_model_version)
	w.key('note')
	w.string(abi_model_note)
	w.key_raw('sources', string_array(paths.map(ws.relative(it))))
	w.key_raw('structs', abi_structs_json(model, filter))
	w.key_raw('exports', abi_exports_json(model, filter))
	w.key_raw('unresolved', string_array(model.unresolved))
	w.end_object()
	return w.str()
}

// tool_abi_diff answers `v_abi_diff`.
fn tool_abi_diff(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	from_name := args.required_str('from_target') or { return error_json(err.msg()) }
	to_name := args.required_str('to_target') or { return error_json(err.msg()) }
	from_target := abi_target(from_name) or { return error_json(err.msg()) }
	to_target := abi_target(to_name) or { return error_json(err.msg()) }
	paths := abi_source_paths(ws, args) or { return error_json(err.msg()) }
	before := abi_build_model(ws, paths, from_target)
	after := abi_build_model(ws, paths, to_target)
	filter := args.text('filter', '')
	mut diffs := []string{}
	mut unchanged := []string{}
	mut changed_fields := 0
	for name in before.order {
		if filter != '' && !name.starts_with(filter) {
			continue
		}
		old := before.layouts[name]
		later := after.layouts[name]
		mut field_diffs := []string{}
		for i, field in old.fields {
			if i >= later.fields.len {
				break
			}
			other := later.fields[i]
			if field.offset == other.offset && field.size == other.size
				&& field.align == other.align && field.reason == other.reason {
				continue
			}
			changed_fields++
			field_diffs << abi_field_diff_json(field, other)
		}
		if old.size == later.size && old.align == later.align && field_diffs.len == 0 {
			unchanged << name
			continue
		}
		mut w := astjson.Writer{}
		w.begin_object()
		w.key('name')
		w.string(name)
		w.key('from_size')
		w.number(old.size)
		w.key('to_size')
		w.number(later.size)
		w.key('from_align')
		w.number(old.align)
		w.key('to_align')
		w.number(later.align)
		w.key_raw('fields', '[' + field_diffs.join(',') + ']')
		w.end_object()
		diffs << w.str()
	}
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('from_target')
	w.string(from_target.name)
	w.key('to_target')
	w.string(to_target.name)
	w.key('model')
	w.string(abi_model_version)
	w.key('note')
	w.string(abi_model_note)
	w.key('summary')
	w.begin_object()
	w.key('structs')
	w.number(before.order.len)
	w.key('changed_structs')
	w.number(diffs.len)
	w.key('changed_fields')
	w.number(changed_fields)
	w.key('unchanged_structs')
	w.number(unchanged.len)
	w.end_object()
	w.key_raw('diffs', '[' + diffs.join(',') + ']')
	w.key_raw('unchanged', string_array(unchanged))
	w.end_object()
	return w.str()
}

// abi_target resolves a target name to its pointer width.
fn abi_target(name string) !AbiTarget {
	match name {
		'generic-64', 'linux-amd64', 'windows-amd64', 'darwin-amd64', 'freebsd-amd64',
		'linux-arm64', 'windows-arm64', 'darwin-arm64', 'freebsd-arm64', 'linux-riscv64',
		'linux-ppc64le', 'linux-s390x' {
			return AbiTarget{
				name: name
				ptr:  8
			}
		}
		'generic-32', 'linux-386', 'windows-386', 'freebsd-386', 'linux-arm',
		'windows-arm', 'linux-armv7', 'wasm32', 'wasm' {
			return AbiTarget{
				name: name
				ptr:  4
			}
		}
		else {
			if name.ends_with('-64') || name.ends_with('-amd64') || name.ends_with('-arm64') {
				return AbiTarget{
					name: name
					ptr:  8
				}
			}
			if name.ends_with('-32') || name.ends_with('-386') || name.ends_with('-arm') {
				return AbiTarget{
					name: name
					ptr:  4
				}
			}
			return error('unknown target `${name}`; use e.g. linux-amd64, windows-amd64, linux-arm64 or generic-32')
		}
	}
}

// abi_source_paths resolves `source` / `sources`, defaulting to project sources.
fn abi_source_paths(ws &Workspace, args Args) ![]string {
	mut raw_paths := []string{}
	if args.has('source') {
		raw_paths << args.text('source', '')
	}
	raw_paths << args.list('sources')
	if raw_paths.len == 0 {
		for path in ws.v_files(ws.project_root) {
			if path.ends_with('_test.v') || path.ends_with('_test.vsh') {
				continue
			}
			raw_paths << path
		}
	}
	mut seen := map[string]bool{}
	mut unique := []string{}
	for raw in raw_paths {
		path := ws.resolve(raw) or { return error(err.msg()) }
		if !os.is_file(path) {
			return error('`${raw}` is not a file')
		}
		if !seen[path] {
			seen[path] = true
			unique << path
		}
	}
	unique.sort()
	return unique
}

// abi_build_model parses every source through the flat AST and lays out structs.
fn abi_build_model(ws &Workspace, paths []string, target AbiTarget) AbiModel {
	mut model := AbiModel{
		target: target
	}
	for path in paths {
		abi_collect_file(mut model, ws, path)
	}
	model.order.sort()
	for name in model.order {
		abi_layout_struct(mut model, name)
	}
	return model
}

// abi_collect_file reads declarations and `@[...]` directives from one file.
fn abi_collect_file(mut model AbiModel, ws &Workspace, path string) {
	a := astquery.parse(path)
	// Attributes live in `@attributes:<node index>` directive nodes and are
	// indexed by the flat AST node they decorate.
	mut attrs := map[int][]string{}
	for node in a.nodes {
		if node.kind != .directive || !node.value.starts_with('@attributes:') {
			continue
		}
		target_id := strconv.atoi(node.value.all_after(':').trim_space()) or { continue }
		attrs[target_id] = node.generic_params()
	}
	for i, node in a.nodes {
		node_attrs := attrs[i]
		match node.kind {
			.struct_decl {
				if node.value.starts_with('C.') || node.value in model.decls {
					continue
				}
				decl := AbiDecl{
					name:      node.value
					file:      ws.relative(path)
					line:      abi_line(a, node.pos)
					packed:    abi_has_attr(node_attrs, 'packed')
					min_align: abi_aligned_value(node_attrs)
					min_size:  abi_size_value(node_attrs)
				}
				model.decls[decl.name] = decl
				model.order << decl.name
			}
			.fn_decl, .c_fn_decl {
				symbol := abi_export_symbol(node_attrs) or { continue }
				model.exports << AbiExport{
					name:      node.value
					symbol:    if symbol == '' { node.value } else { symbol }
					signature: abi_signature(a, node)
					file:      ws.relative(path)
					line:      abi_line(a, node.pos)
				}
			}
			else {}
		}
	}
	// Field nodes are children of their struct, and their attributes are keyed
	// by node index, so fill in each declaration's fields in a second pass.
	for node in a.nodes {
		if node.kind != .struct_decl || node.value.starts_with('C.') {
			continue
		}
		mut decl := model.decls[node.value] or { continue }
		if decl.file != ws.relative(path) || decl.line != abi_line(a, node.pos) {
			continue
		}
		for fid in a.children_of(node) {
			field_node := a.node(fid)
			if field_node.kind != .field_decl {
				continue
			}
			decl.fields << AbiFieldDecl{
				name:            field_node.value
				typ:             field_node.typ_text().trim_space()
				explicit_offset: abi_offset_value(attrs[int(fid)])
			}
		}
		model.decls[decl.name] = decl
	}
}

// abi_line returns the 1-based source line of `pos`.
fn abi_line(a &flat.FlatAst, pos token.Pos) int {
	return if p := a.source_position(pos) { p.line } else { 0 }
}

// abi_has_attr reports whether an attribute with `name` is present.
fn abi_has_attr(attrs []string, name string) bool {
	for raw in attrs {
		if raw.all_before(':').trim_space() == name {
			return true
		}
	}
	return false
}

// abi_attr_value reads the unquoted value of `@[name: value]`, or ''.
fn abi_attr_value(attrs []string, name string) string {
	for raw in attrs {
		if raw.all_before(':').trim_space() != name {
			continue
		}
		value := raw.all_after(':').trim_space()
		if value.len >= 2 && (value[0] == `'` || value[0] == `"`) && value[value.len - 1] == value[0] {
			return value[1..value.len - 1]
		}
		return value
	}
	return ''
}

// abi_aligned_value reads `@[aligned: N]`; bare `@[aligned]` means 16 in V.
fn abi_aligned_value(attrs []string) int {
	value := abi_attr_value(attrs, 'aligned')
	if value == '' {
		return if abi_has_attr(attrs, 'aligned') { 16 } else { 0 }
	}
	parsed := strconv.atoi64(value) or { return 0 }
	if parsed <= 0 || parsed > 0x7fffffff || (parsed & (parsed - 1)) != 0 {
		return 0
	}
	return int(parsed)
}

// abi_size_value reads `@[size: N]` for explicit struct size.
fn abi_size_value(attrs []string) int {
	value := abi_attr_value(attrs, 'size')
	if value == '' {
		return 0
	}
	parsed := strconv.atoi64(value) or { return 0 }
	if parsed < 0 || parsed > 0x7fffffff {
		return 0
	}
	return int(parsed)
}

// abi_offset_value reads `@[offset: N]` on a field, or -1 when absent.
fn abi_offset_value(attrs []string) int {
	if !abi_has_attr(attrs, 'offset') {
		return -1
	}
	parsed := strconv.atoi64(abi_attr_value(attrs, 'offset')) or { return -1 }
	if parsed < 0 || parsed > 0x7fffffff {
		return -1
	}
	return int(parsed)
}

// abi_export_symbol returns the export symbol of an `@[export]` declaration.
// An empty string means bare `@[export]`; none means no export attribute.
fn abi_export_symbol(attrs []string) ?string {
	for raw in attrs {
		if raw.all_before(':').trim_space() != 'export' {
			continue
		}
		return abi_attr_value(attrs, 'export')
	}
	return none
}

// abi_signature renders a function's parameter and return types.
fn abi_signature(a &flat.FlatAst, node &flat.Node) string {
	mut params := []string{}
	for cid in a.children_of(node) {
		child := a.node(cid)
		if child.kind == .param {
			params << '${child.value} ${child.typ_text()}'.trim_space()
		}
	}
	ret := node.typ_text()
	suffix := if ret == '' || ret == 'void' { '' } else { ' ${ret}' }
	return 'fn ${node.value}(${params.join(', ')})${suffix}'
}

// abi_layout_struct computes one struct's deterministic layout.
fn abi_layout_struct(mut model AbiModel, name string) {
	if name in model.layouts || model.active[name] {
		return
	}
	model.active[name] = true
	defer {
		model.active.delete(name)
	}
	decl := model.decls[name]
	mut out := AbiStructLayout{
		name:     decl.name
		file:     decl.file
		line:     decl.line
		packed:   decl.packed
		complete: true
	}
	mut offset := 0
	mut max_align := 1
	for field in decl.fields {
		fsize, natural_align, reason := abi_type_layout(mut model, field.typ)
		mut align := if decl.packed { 1 } else { natural_align }
		if align > model.target.ptr {
			align = model.target.ptr
		}
		if align < 1 {
			align = 1
		}
		if field.explicit_offset >= 0 {
			offset = field.explicit_offset
		} else if align > 1 {
			offset = abi_align_up(offset, align)
		}
		layout := AbiFieldLayout{
			name:   field.name
			typ:    field.typ
			offset: offset
			size:   fsize
			align:  align
			reason: reason
		}
		if reason != '' {
			out.complete = false
			model.unresolved << '${decl.file}:${decl.line}: ${decl.name}.${field.name}: ${reason} (`${field.typ}`)'
		}
		out.fields << layout
		offset += fsize
		if align > max_align {
			max_align = align
		}
	}
	mut struct_align := max_align
	if decl.packed && decl.min_align == 0 {
		struct_align = 1
	}
	if decl.min_align > 0 {
		struct_align = decl.min_align
	} else if struct_align > model.target.ptr {
		struct_align = model.target.ptr
	}
	mut size := abi_align_up(offset, struct_align)
	if decl.min_size > size {
		size = abi_align_up(decl.min_size, struct_align)
	}
	out.size = size
	out.align = struct_align
	model.layouts[name] = out
}

// abi_type_layout returns size, natural alignment and an empty reason on
// success, or 0, 1 and a reason for an unmodeled type.
fn abi_type_layout(mut model AbiModel, typ string) (int, int, string) {
	t := typ.trim_space()
	if t == '' {
		return 0, 1, 'empty type'
	}
	p := model.target.ptr
	if t.starts_with('&') || t.starts_with('^') {
		return p, p, ''
	}
	match t {
		'voidptr', 'anyptr', 'char_ptr', 'map' {
			return p, p, ''
		}
		'bool', 'i8', 'u8', 'byte', 'char' {
			return 1, 1, ''
		}
		'i16', 'u16' {
			return 2, 2, ''
		}
		'i32', 'u32', 'int', 'uint', 'rune', 'f32' {
			return 4, 4, ''
		}
		'i64', 'u64', 'f64' {
			return 8, if 8 < p { 8 } else { p }, ''
		}
		'i128', 'u128' {
			return 16, if 16 < p * 2 { 16 } else { p * 2 }, ''
		}
		'usize', 'isize' {
			return p, p, ''
		}
		'string' {
			return 2 * p, p, ''
		}
		else {}
	}
	if t.starts_with('[]') {
		return 3 * p, p, ''
	}
	if t.starts_with('map[') || t.starts_with('chan ') {
		return p, p, ''
	}
	if t.starts_with('[') && t.contains(']') {
		close := t.index(']') or { return 0, 1, 'unsupported type' }
		count := strconv.atoi64(t[1..close].trim_space()) or {
			return 0, 1, 'non-constant array length'
		}
		if count <= 0 || count > 1000000 {
			return 0, 1, 'unsupported array length'
		}
		elem_size, elem_align, reason := abi_type_layout(mut model, t[close + 1..].trim_space())
		if reason != '' {
			return 0, 1, reason
		}
		if elem_size > 0 && count > 0x7fffffff / elem_size {
			return 0, 1, 'array size overflow'
		}
		return int(count) * elem_size, elem_align, ''
	}
	if model.active[t] {
		return 0, 1, 'recursive struct'
	}
	if t in model.decls {
		abi_layout_struct(mut model, t)
		if lay := model.layouts[t] {
			return lay.size, lay.align, ''
		}
	}
	return 0, 1, 'unsupported type'
}

// abi_align_up rounds `value` up to a positive power-of-two alignment.
fn abi_align_up(value int, align int) int {
	if align <= 1 {
		return value
	}
	return (value + align - 1) / align * align
}

// abi_structs_json renders the filtered struct layouts in declaration order.
fn abi_structs_json(model AbiModel, filter string) string {
	mut items := []string{}
	for name in model.order {
		if filter != '' && !name.starts_with(filter) {
			continue
		}
		lay := model.layouts[name]
		mut w := astjson.Writer{}
		w.begin_object()
		w.key('name')
		w.string(lay.name)
		w.key('file')
		w.string(lay.file)
		w.key('line')
		w.number(lay.line)
		w.key('packed')
		w.boolean(lay.packed)
		w.key('complete')
		w.boolean(lay.complete)
		w.key('size')
		w.number(lay.size)
		w.key('align')
		w.number(lay.align)
		w.key('fields')
		w.begin_array()
		for field in lay.fields {
			w.array_item()
			w.begin_object()
			w.key('name')
			w.string(field.name)
			w.key('type')
			w.string(field.typ)
			w.key('offset')
			w.number(field.offset)
			w.key('size')
			w.number(field.size)
			w.key('align')
			w.number(field.align)
			if field.reason != '' {
				w.key('reason')
				w.string(field.reason)
			}
			w.end_object()
		}
		w.end_array()
		w.end_object()
		items << w.str()
	}
	return '[' + items.join(',') + ']'
}

// abi_exports_json renders the filtered `@[export]` functions.
fn abi_exports_json(model AbiModel, filter string) string {
	mut items := []string{}
	for exp in model.exports {
		if filter != '' && !exp.name.starts_with(filter) && !exp.symbol.starts_with(filter) {
			continue
		}
		mut w := astjson.Writer{}
		w.begin_object()
		w.key('name')
		w.string(exp.name)
		w.key('symbol')
		w.string(exp.symbol)
		w.key('signature')
		w.string(exp.signature)
		w.key('file')
		w.string(exp.file)
		w.key('line')
		w.number(exp.line)
		w.end_object()
		items << w.str()
	}
	return '[' + items.join(',') + ']'
}

// abi_field_diff_json renders one differing field between two targets.
fn abi_field_diff_json(from AbiFieldLayout, to AbiFieldLayout) string {
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('name')
	w.string(from.name)
	w.key('from_offset')
	w.number(from.offset)
	w.key('to_offset')
	w.number(to.offset)
	w.key('from_size')
	w.number(from.size)
	w.key('to_size')
	w.number(to.size)
	w.key('from_align')
	w.number(from.align)
	w.key('to_align')
	w.number(to.align)
	if from.reason != '' || to.reason != '' {
		w.key('from_reason')
		w.string(from.reason)
		w.key('to_reason')
		w.string(to.reason)
	}
	w.end_object()
	return w.str()
}

// The three read-only audit prompts, matching H's `hlc mcp` checklists.
const audit_prompt_names = ['audit_noalloc_safety', 'verify_c_abi_layout', 'check_freestanding_compat']

const audit_prompt_arg = mcp.PromptArgument{
	name:        'path'
	description: 'File or directory to audit (default: src).'
	required:    false
}

// register_prompts publishes the read-only audit checklists alongside the tools.
fn register_prompts(mut server mcp.Server) ! {
	for name in audit_prompt_names {
		prompt := mcp.Prompt{
			name:        name
			description: audit_prompt_description(name)
			arguments:   [audit_prompt_arg]
		}
		server.add_prompt(prompt, audit_prompt_handler(name))!
	}
}

// audit_prompt_description returns the short `prompts/list` summary.
fn audit_prompt_description(name string) string {
	return match name {
		'audit_noalloc_safety' { 'Step-by-step read-only audit for allocation-free code paths.' }
		'verify_c_abi_layout' { 'Step-by-step read-only audit of C-ABI struct and export layouts.' }
		'check_freestanding_compat' { 'Step-by-step read-only audit for freestanding builds.' }
		else { '' }
	}
}

// audit_prompt_handler builds the `prompts/get` handler for one checklist.
fn audit_prompt_handler(name string) mcp.PromptHandler {
	return fn [name] (_ mcp.Context, arguments string) !mcp.GetPromptResult {
		args := decode_args(arguments)
		requested := args.text('path', 'src').trim_space()
		path := if requested == '' { 'src' } else { requested }
		return mcp.GetPromptResult{
			description: audit_prompt_description(name)
			messages:    [mcp.prompt_text_message('user', audit_prompt_text(name, path))]
		}
	}
}

// audit_prompt_text returns concrete step-by-step audit instructions.
// Every step is read-only: it names a tool or compiler flag to run, not an edit.
fn audit_prompt_text(name string, path string) string {
	header := 'Read-only ${name} audit for `${path}`.\n\n'
	return header + match name {
		'audit_noalloc_safety' { noalloc_checklist(path) }
		'verify_c_abi_layout' { abi_checklist(path) }
		'check_freestanding_compat' { freestanding_checklist(path) }
		else { '' }
	}
}

// noalloc_checklist audits allocation-free code paths.
fn noalloc_checklist(path string) string {
	return '1. Call `v_project_info` to confirm the workspace root and compiler.\n' +
		'2. Call `v_symbols` on `${path}` to list structs and functions.\n' +
		'3. Call `v_check` on `${path}` and resolve every diagnostic first.\n' +
		'4. Call `v_abi_layout` with `{"target":"linux-amd64","source":"${path}"}`;\n' +
		'   fields typed `string`, `[]T`, `map[...]` or pointers hold heap or\n' +
		'   indirect data and can allocate. Prefer fixed arrays and scalars.\n' +
		'5. Call `v_abi_diff` from `generic-32` to `linux-amd64` on `${path}` to\n' +
		'   catch offsets that shift with pointer width.\n' +
		'6. Call `v_build` with `flags: ["-gc none"]` on `${path}` to check the\n' +
		'   no-GC build; a build or link failure means an allocation path remains.\n' +
		'7. Call `v_verify` on `${path}` for `requires`/`ensures` bounds proofs.\n' +
		'8. Report each risk with file, line and the tool result. Change no files.\n'
}

// abi_checklist audits C-ABI layouts and exported symbols.
fn abi_checklist(path string) string {
	return '1. Call `v_project_info` to confirm the workspace root and compiler.\n' +
		'2. Call `v_check` on `${path}` to rule out declarations the parser cannot\n' +
		'   type-check; `v_abi_layout` reads the flat AST and works on broken code.\n' +
		'3. Call `v_abi_layout` with `{"target":"linux-amd64","source":"${path}"}`\n' +
		'   and record every struct size, align, field offset and `@[export]` symbol.\n' +
		'4. Check `@[packed]`, `@[aligned: N]`, `@[size: N]` and `@[offset: N]`\n' +
		'   attributes against the reported offsets; inspect `unresolved` fields.\n' +
		'5. Call `v_abi_diff` with `from_target: "generic-32"` and\n' +
		'   `to_target: "linux-amd64"` on `${path}`; verify every changed offset is\n' +
		'   intentional at the C ABI boundary.\n' +
		'6. Call `v_abi_diff` with `from_target: "linux-amd64"` and\n' +
		'   `to_target: "windows-amd64"` to check target-specific differences.\n' +
		'7. Call `v_build` with `flags: ["-gc none"]` on `${path}` for a no-GC C\n' +
		'   build. The layout tool is a static source-level model, not a\n' +
		'   cross-compiled binary check, so report model limits explicitly.\n'
}

// freestanding_checklist audits freestanding build compatibility.
fn freestanding_checklist(path string) string {
	return '1. Call `v_project_info` to confirm the workspace root and compiler.\n' +
		'2. Call `v_check` on `${path}` with `flags: ["-d", "freestanding"]` and\n' +
		'   resolve every diagnostic (freestanding excludes hosted stdlib code).\n' +
		'3. Call `v_build` on `${path}` with\n' +
		'   `flags: ["-gc none", "-d", "freestanding"]`; the binary goes to a temp\n' +
		'   dir, so the project stays untouched.\n' +
		'4. Call `v_abi_layout` with `{"target":"generic-32","source":"${path}"}`\n' +
		'   and `v_abi_diff` from `generic-32` to `linux-amd64` to confirm ABI\n' +
		'   fields and `@[export]` entry points stay within the target contract.\n' +
		'5. Review `unresolved` from `v_abi_layout`: dynamic types such as maps,\n' +
		'   slices and strings usually need hosted runtime support.\n' +
		'6. Call `v_check` with `flags: ["-gc none", "-d", "freestanding"]` and\n' +
		'   `v_verify` on the same path for contract and arithmetic bounds.\n' +
		'7. Report failures with file, line, flags and exact tool output.\n'
}

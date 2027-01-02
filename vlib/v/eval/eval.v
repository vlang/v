module eval

import math
import os
import strconv
import v.flat
import v.util
import v.parser
import v.pref
import v.token as vtoken
import v.types as vtypes

const eval_type_array = flat.source_type_id('array')
const eval_type_module = flat.source_type_id('module')
const eval_type_range = flat.source_type_id('range')
const eval_type_tuple = flat.source_type_id('tuple')
const eval_type_fn = flat.source_type_id('fn')
const eval_type_type = flat.source_type_id('Type')
const eval_type_types_type = flat.source_type_id('types.Type')
const eval_type_i128 = flat.source_type_id('i128')
const eval_type_u128 = flat.source_type_id('u128')
const eval_type_ierror = flat.source_type_id('IError')
const eval_type_option = flat.source_type_id('Option')
const eval_type_result = flat.source_type_id('Result')
const eval_type_os_result = flat.source_type_id('os.Result')

pub type Value = ArrayValue
	| EnumValue
	| FnValue
	| InterfaceValue
	| MapValue
	| ModuleValue
	| RangeValue
	| ReferenceValue
	| StructValue
	| SumValue
	| TupleValue
	| TypeValue
	| VoidValue
	| WideInteger
	| bool
	| f64
	| i64
	| string

pub struct ArrayValue {
mut:
	storage         &ArrayStorage = &ArrayStorage{}
	offset          int
	is_fixed        bool
	packed_type     u32
	packed_data     []u8
	native_data     ReferenceValue
	has_native_data bool
	native_len      int
	native_cap      int
	flags           i64
pub mut:
	elem_type_name u32
	values         []Value
}

pub struct EnumValue {
pub:
	type_name u32
	value     i64
}

pub struct FnValue {
	node          flat.NodeId
	module_name   string
	file_name     string
	captures      map[string]Value
	capture_types flat.TypeTextBindings
	type_bindings map[u32]u32
}

pub struct MapEntry {
	cell &ReferenceCell = unsafe { nil }
pub:
	key Value
pub mut:
	value Value
}

pub struct MapValue {
mut:
	storage &MapStorage = &MapStorage{}
pub mut:
	key_type_name   u32
	value_type_name u32
	default_value   &Value
	entries         []MapEntry
}

pub struct ModuleValue {
pub:
	name string
}

pub struct RangeValue {
pub:
	start          i64
	end            i64
	inclusive      bool
	elem_type_name u32
}

// ValueWrapper identifies evaluator-created options and results.
pub enum ValueWrapper {
	none
	option
	result
}

pub struct StructValue {
pub:
	type_name u32
	wrapper   ValueWrapper
pub mut:
	fields map[string]Value
}

pub struct SumValue {
pub:
	type_name    u32
	variant_name u32
pub mut:
	payload &Value
}

pub struct InterfaceValue {
pub:
	type_name     u32
	concrete_type u32
pub mut:
	payload &Value
}

pub struct TupleValue {
pub:
	values []Value
}

pub struct TypeValue {
	from_typeof bool
pub:
	name u32
}

pub struct VoidValue {}

struct FunctionDef {
	node        flat.NodeId
	name        string
	module_name string
	file_name   string
}

struct ConstEntry {
	node        flat.NodeId
	module_name string
	file_name   string
mut:
	cached     bool
	evaluating bool
	value      Value
}

struct GlobalEntry {
	name         string
	typ          u32
	default_node flat.NodeId
	module_name  string
	file_name    string
}

struct DeferredEnumField {
	reason string
	from_c bool
}

struct EnumInitEntry {
	node        flat.NodeId
	module_name string
	file_name   string
}

struct TopLevelStmt {
	node        flat.NodeId
	module_name string
	file_name   string
}

struct TypeLayoutVisit {
	source_id   u32
	module_name string
}

struct TypeLayout {
	size  i64
	align i64 = 1
}

struct StructInfo {
	params          []string
	module_name     string
	file_name       string
	name            u32
	is_union        bool
	pack            i64
	align           i64
	autostr_recurse bool
mut:
	fields []FieldInfo
}

struct TypeAliasInfo {
	params      []string
	module_name string
	file_name   string
	target      u32
}

struct FieldInfo {
	name          string
	typ           u32
	is_mut        bool
	default_node  flat.NodeId
	module_name   string
	file_name     string
	str_skip      bool
	type_bindings map[u32]u32
}

struct ScopeFrame {
mut:
	vars             map[string]Value
	mutable_bindings map[string]bool
	references       map[string]ReferenceValue
	types            flat.TypeTextBindings
	defer_stmts      []flat.NodeId
	goto_reentered   bool
}

struct CallFrame {
	module_name   string
	file_name     string
	fn_name       string
	return_type   u32
	scope_idx     int = -1
	type_bindings map[u32]u32
}

struct MaybeValue {
	found bool
	value Value
	error string
}

struct SmartcastBinding {
	name      string
	value     Value
	type_name u32
}

struct CallResult {
	values           []Value
	mutated_args     map[int]Value
	fn_value_changed bool
	fn_value         FnValue
}

struct MethodCallResult {
	value            Value
	receiver_changed bool
	receiver         Value
	mutated_args     map[int]Value
}

struct LvalueStep {
	kind              flat.NodeKind
	container         Value
	index             Value
	field_name        string
	missing_map_entry bool
}

struct ResolvedLvalue {
mut:
	signal    FlowSignal
	root_id   flat.NodeId
	value     Value
	steps     []LvalueStep
	indirect  bool
	reference ReferenceValue
}

struct InfixOperatorCallInfo {
	target  FunctionDef
	reverse bool
	negate  bool
}

enum FlowKind {
	normal
	break_
	continue_
	return_
	goto_
}

struct FlowSignal {
	kind        FlowKind
	label       string
	values      []Value
	mut_lvalues map[int]ResolvedLvalue
}

struct CInteropError {
	Error
	detail  string
	c_value bool // compile-time evaluation read a value that only the C compiler can compute
}

fn (e CInteropError) msg() string {
	return e.detail
}

// Eval interprets v3 flat AST nodes directly for a practical subset of V.
pub struct Eval {
pub mut:
	capture_output            bool
	prefs                     pref.Preferences
	comptime_result_type      u32
	comptime_structs          map[u32]map[string]u32
	comptime_runtime_bindings []string
	comptime_runtime_types    map[string]u32
	comptime_reads_c          bool // the last failed request read a C value in its own expression
mut:
	comptime_mode             bool
	script_args               []string
	script_args_set           bool
	memory                    &MemoryState = &MemoryState{}
	runtime_os_files          map[int]os.File
	runtime_os_next_file      int
	runtime_os_dirs           map[i64]&RuntimeDirectoryStream
	runtime_os_processes      map[int]RuntimeOSProcess
	runtime_os_next_process   int
	runtime_os_errno          int
	runtime_exit_code         int
	runtime_panic_message     ?string
	comptime_steps            u64
	comptime_limit            u64
	comptime_functions        map[int]bool
	comptime_type_checker     &vtypes.TypeChecker = unsafe { nil }
	comptime_type_args        []u32
	comptime_const_type_stack []flat.NodeId
	a                         &flat.FlatAst = unsafe { nil }
	stdout_data               string
	stderr_data               string
	vlib_roots                []string
	deferred_enum_fields      map[string]map[string]DeferredEnumField
	pending_enums             map[string]int
	active_enum_fields        map[flat.NodeId]bool
	deferred_globals          map[string]string
	deferred_consts           map[string]string
	deferred_c_consts         map[string]bool // deferred consts whose value only C can compute
	deferred_reference_consts map[string]string
	functions                 map[string]map[string]FunctionDef
	consts                    map[string]map[string]ConstEntry
	globals                   map[string]map[string]Value
	global_references         map[string]ReferenceValue
	global_types              map[string]map[string]u32
	global_inits              []GlobalEntry
	enum_inits                []EnumInitEntry
	implicit_main             []TopLevelStmt
	structs                   map[u32]StructInfo
	enum_fields               map[u32][]string
	enum_types                map[u32]TypeAliasInfo
	sizeof_type_bindings      map[u32]TypeLayout
	sum_types                 flat.SourceTypeListBindings
	interfaces                map[u32]bool
	type_aliases              map[u32]TypeAliasInfo
	type_names                map[string]map[u32]bool
	module_imports            map[string][]string
	module_order              []string
	file_import_alias         map[string]map[string]string
	file_import_symbols       map[string]map[string]string
	modules                   map[string]bool
	scopes                    []ScopeFrame
	call_stack                []CallFrame
}

// new returns a new evaluator configured for direct execution.
pub fn new(prefs_ &pref.Preferences) Eval {
	return Eval{
		prefs: *prefs_
	}
}

// create returns a capturing evaluator convenient for tests.
pub fn create() Eval {
	return Eval{
		capture_output: true
		prefs:          pref.new_preferences()
	}
}

// stdout returns the captured stdout stream.
pub fn (e &Eval) stdout() string {
	return e.stdout_data
}

// stderr returns the captured stderr stream.
pub fn (e &Eval) stderr() string {
	return e.stderr_data
}

// run_text parses and executes a single V source string in memory.
pub fn (mut e Eval) run_text(code string) ![]Value {
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('<eval>.v', code)
	p.lower_imported_features()
	return e.run_files(a)
}

// run_files executes parsed flat AST files and invokes `main.main`.
pub fn (mut e Eval) run_files(a &flat.FlatAst) ![]Value {
	e.comptime_mode = false
	e.reset(a)
	defer {
		e.close_runtime_os_processes()
		e.close_runtime_os_files()
		e.close_runtime_os_dirs()
	}
	return e.run_program() or {
		if err is RuntimeExit {
			e.runtime_exit_code = err.status
			return []Value{}
		}
		if err is RuntimePanic {
			e.runtime_panic_message = err.message
		}
		return err
	}
}

fn (mut e Eval) run_program() ![]Value {
	e.register_files()!
	e.run_inits()!
	if e.has_main_function() {
		return e.call_function('main', 'main', []Value{})!.values
	}
	return e.run_implicit_main()
}

// Keep a separate copy of the value for a sum payload or map default.
fn new_value_reference(value Value) &Value {
	return &value
}

fn void_value() Value {
	return VoidValue{}
}

fn normal_flow() FlowSignal {
	return FlowSignal{
		kind: .normal
	}
}

fn value_flow(value Value) FlowSignal {
	return FlowSignal{
		values: [value]
	}
}

fn (mut e Eval) reset(a &flat.FlatAst) {
	e.close_runtime_os_processes()
	e.close_runtime_os_files()
	e.close_runtime_os_dirs()
	e.runtime_exit_code = 0
	e.runtime_panic_message = none
	e.runtime_os_errno = 0
	e.a = unsafe { a }
	e.stdout_data = ''
	e.stderr_data = ''
	e.vlib_roots = []string{}
	e.deferred_enum_fields = map[string]map[string]DeferredEnumField{}
	e.pending_enums = map[string]int{}
	e.active_enum_fields = map[flat.NodeId]bool{}
	e.deferred_globals = map[string]string{}
	e.deferred_consts = map[string]string{}
	e.deferred_c_consts = map[string]bool{}
	e.deferred_reference_consts = map[string]string{}
	if e.prefs.vroot.len > 0 {
		vroot_vlib := os.join_path(e.prefs.vroot, 'vlib')
		vlib_root := (if os.exists(vroot_vlib) { os.real_path(vroot_vlib) } else { vroot_vlib }).replace('\\',
			'/').trim_right('/')
		if vlib_root.len > 0 {
			e.vlib_roots << vlib_root + '/'
		}
	}
	for sp in e.prefs.module_search_paths {
		if sp.len == 0 {
			continue
		}
		real_sp := (if os.exists(sp) { os.real_path(sp) } else { sp }).replace('\\', '/').trim_right('/')
		if real_sp.ends_with('/vlib') && os.is_file(os.join_path(real_sp, 'builtin', 'builtin.v')) {
			prefix := real_sp + '/'
			if prefix !in e.vlib_roots {
				e.vlib_roots << prefix
			}
		}
	}
	e.functions = map[string]map[string]FunctionDef{}
	e.consts = map[string]map[string]ConstEntry{}
	e.globals = map[string]map[string]Value{}
	e.global_references = map[string]ReferenceValue{}
	e.memory = &MemoryState{}
	e.global_types = map[string]map[string]u32{}
	e.global_inits = []GlobalEntry{}
	e.enum_inits = []EnumInitEntry{}
	e.implicit_main = []TopLevelStmt{}
	e.structs = map[u32]StructInfo{}
	e.enum_fields = map[u32][]string{}
	e.enum_types = map[u32]TypeAliasInfo{}
	e.sizeof_type_bindings = map[u32]TypeLayout{}
	e.comptime_type_checker = unsafe { nil }
	e.comptime_const_type_stack = []flat.NodeId{}
	e.sum_types = flat.SourceTypeListBindings{}
	e.interfaces = map[u32]bool{}
	e.type_aliases = map[u32]TypeAliasInfo{}
	e.type_names = map[string]map[u32]bool{}
	e.module_imports = map[string][]string{}
	e.module_order = []string{}
	e.file_import_alias = map[string]map[string]string{}
	e.file_import_symbols = map[string]map[string]string{}
	e.modules = map[string]bool{}
	e.scopes = []ScopeFrame{}
	e.call_stack = []CallFrame{}
}

fn (e &Eval) is_vlib_c_file(file_name string) bool {
	if !file_name.ends_with('.c.v') || e.vlib_roots.len == 0 {
		return false
	}
	norm := (if os.exists(file_name) { os.real_path(file_name) } else { file_name }).replace('\\',
		'/')
	for root in e.vlib_roots {
		if norm.starts_with(root) {
			return true
		}
	}
	return false
}

fn (e &Eval) node(id flat.NodeId) &flat.Node {
	return e.a.node(id)
}

fn (e &Eval) child(node &flat.Node, index int) flat.NodeId {
	return e.a.child(node, index)
}

fn (e &Eval) child_node(node &flat.Node, index int) &flat.Node {
	return e.a.child_node(node, index)
}

fn (e &Eval) children(node &flat.Node) []flat.NodeId {
	return e.a.children_of(node)
}

fn (mut e Eval) ensure_module_maps(module_name string) {
	if module_name !in e.functions {
		e.functions[module_name] = map[string]FunctionDef{}
	}
	if module_name !in e.consts {
		e.consts[module_name] = map[string]ConstEntry{}
	}
	if module_name !in e.globals {
		e.globals[module_name] = map[string]Value{}
	}
	if module_name !in e.global_types {
		e.global_types[module_name] = map[string]u32{}
	}
	if module_name !in e.type_names {
		e.type_names[module_name] = map[u32]bool{}
	}
}

fn (e &Eval) top_level_registration_children(node &flat.Node) []flat.NodeId {
	mut ids := []flat.NodeId{}
	for child_id in e.children(node) {
		child := e.node(child_id)
		if child.kind == .block {
			ids << e.top_level_registration_children(child)
			continue
		}
		ids << child_id
	}
	return ids
}

fn (e &Eval) has_main_function() bool {
	return 'main' in e.functions && 'main' in e.functions['main']
}

fn is_top_level_declaration_kind(kind flat.NodeKind) bool {
	match kind {
		.empty, .module_decl, .import_decl, .directive, .fn_decl, .c_fn_decl, .struct_decl,
		.field_decl, .global_decl, .const_decl, .const_field, .enum_decl, .enum_field, .type_decl,
		.interface_decl, .interface_field, .param, .comptime_if, .comptime_for {
			return true
		}
		else {
			return false
		}
	}
}

fn (mut e Eval) register_implicit_main_stmt(module_name string, file_name string, id flat.NodeId, node &flat.Node) {
	if module_name != 'main' || is_top_level_declaration_kind(node.kind) {
		return
	}
	e.implicit_main << TopLevelStmt{
		node:        id
		module_name: module_name
		file_name:   file_name
	}
}

fn (mut e Eval) register_files() ! {
	mut declaration_attrs := map[int][]string{}
	mut declared_modules := map[string]bool{}
	for node in e.a.nodes {
		if node.kind == .directive && node.value.starts_with('@attributes:') {
			declaration_attrs[node.value.all_after(':').int()] = node.generic_params().clone()
		}
		if node.kind == .module_decl {
			declared_modules[node.value] = true
		}
	}
	for file_id, file_node in e.a.nodes {
		if file_node.kind != .file || file_node.children_count == 0 {
			continue
		}
		file_name := file_node.value
		top_level_children := e.top_level_registration_children(&file_node)
		mut module_name := 'main'
		for child_id in top_level_children {
			child := e.node(child_id)
			if child.kind == .module_decl {
				module_name = child.value
				break
			}
		}
		if module_name !in e.modules {
			e.module_order << module_name
		}
		e.modules[module_name] = true
		e.ensure_module_maps(module_name)
		if module_name !in e.module_imports {
			e.module_imports[module_name] = []string{}
		}
		mut import_aliases := map[string]string{}
		mut import_symbols := map[string]string{}
		for child_id in top_level_children {
			child := e.node(child_id)
			if child.kind != .import_decl {
				continue
			}
			// The driver gives colliding dotted imports distinct canonical identities.
			// Keep those identities instead of merging both modules into their leaf name.
			// Standalone parser users still supply short module declarations.
			imported_module := if declared_modules[child.value] {
				child.value
			} else {
				child.value.all_after_last('.')
			}
			if imported_module.len > 0 && imported_module != module_name
				&& imported_module !in e.module_imports[module_name] {
				e.module_imports[module_name] << imported_module
			}
			import_aliases[child.typ_text()] = imported_module
			for symbol_id in e.children(child) {
				symbol := e.node(symbol_id)
				if symbol.kind == .ident {
					import_symbols[symbol.value] = imported_module
				}
			}
		}
		e.file_import_alias[file_name] = import_aliases.clone()
		e.file_import_symbols[file_name] = import_symbols.clone()
		for child_id in top_level_children {
			child := e.node(child_id)
			match child.kind {
				.import_decl {}
				.const_decl {
					for field_id in e.children(child) {
						field := e.node(field_id)
						if field.kind != .const_field {
							continue
						}
						e.consts[module_name][field.value] = ConstEntry{
							node:        field_id
							module_name: module_name
							file_name:   file_name
							value:       void_value()
						}
					}
				}
				.global_decl {
					for field_id in e.children(child) {
						field := e.node(field_id)
						if field.kind != .field_decl {
							continue
						}
						e.global_inits << GlobalEntry{
							name:         field.value
							typ:          field.typ
							default_node: if field.children_count > 0 {
								e.child(field, 0)
							} else {
								flat.empty_node
							}
							module_name:  module_name
							file_name:    file_name
						}
						e.global_types[module_name][field.value] = e.qualify_declared_type_name(module_name,
							file_name, field.typ)
					}
				}
				.enum_decl {
					e.type_names[module_name][child.source_value_id()] = true
					enum_name := e.qualify_type_name(module_name, child.source_value_id())
					mut enum_fields := []string{}
					for field_id in e.children(child) {
						field := e.node(field_id)
						if field.kind != .enum_field {
							continue
						}
						enum_fields << field.value
					}
					backing := child.enum_backing_type_id()
					e.enum_types[enum_name] = TypeAliasInfo{
						module_name: module_name
						file_name:   file_name
						target:      (if backing != 0 {
							backing
						} else {
							flat.source_type_i32
						})
					}
					e.enum_fields[enum_name] = enum_fields
					if module_name in ['main', 'builtin'] {
						e.enum_fields[child.source_value_id()] = enum_fields
					}
					e.enum_inits << EnumInitEntry{
						node:        child_id
						module_name: module_name
						file_name:   file_name
					}
				}
				.fn_decl {
					e.register_function(module_name, file_name, child_id, child)
				}
				.struct_decl {
					e.type_names[module_name][child.source_value_id()] = true
					mut fields := []FieldInfo{}
					for field_id in e.children(child) {
						field := e.node(field_id)
						if field.kind == .field_decl {
							field_meta := field.generic_params()
							fields << FieldInfo{
								name:         field.value
								typ:          field.typ
								is_mut:       field_meta.len > 0 && field_meta[0].contains('m')
								default_node: if field.children_count > 0 {
									e.child(field, 0)
								} else {
									flat.empty_node
								}
								module_name:  module_name
								file_name:    file_name
								str_skip:     comptime_string_attribute(field.generic_params(), 'str', 'skip')
							}
						}
					}
					attrs := declaration_attrs[int(child_id)] or { []string{} }
					mut pack := i64(0)
					for attr in attrs {
						attr_name := attr.all_before(':').trim_space()
						if attr_name in ['packed', '_packed'] { pack = 1 }
						if attr_name == '_pack' {
							pack = attr.all_after(':').trim_space().trim('\'"').i64()
						}
					}
					mut align := i64(0)
					for part in child.typ_text().split(',') {
						if part == 'aligned' { align = 16 }
						if part.starts_with('aligned=') { align = part.all_after('=').i64() }
					}
					info := StructInfo{
						params:          child.generic_params().clone()
						module_name:     module_name
						file_name:       file_name
						is_union:        'union' in child.typ_text().split(',')
						pack:            pack
						align:           align
						autostr_recurse: comptime_string_attribute(attrs, 'autostr', 'allowrecurse')
						name:            child.source_value_id()
						fields:          fields
					}
					qualified_name := e.qualify_type_name(module_name, child.source_value_id())
					e.structs[qualified_name] = info
					if module_name in ['main', 'builtin'] {
						e.structs[child.source_value_id()] = info
					}
				}
				.interface_decl {
					e.type_names[module_name][child.source_value_id()] = true
					qualified_name := e.qualify_type_name(module_name, child.source_value_id())
					e.interfaces[qualified_name] = true
					if module_name in ['main', 'builtin'] {
						e.interfaces[child.source_value_id()] = true
					}
				}
				.type_decl {
					e.type_names[module_name][child.source_value_id()] = true
					if child.children_count > 0 {
						mut variants := []u32{}
						for variant_id in e.children(child) {
							variant := e.node(variant_id)
							variants << e.qualify_type_name(module_name, variant.source_value_id())
						}
						qualified_name := e.qualify_type_name(module_name, child.source_value_id())
						e.sum_types.set_ids(qualified_name, variants)
						if module_name in ['main', 'builtin'] {
							e.sum_types.set_ids(child.source_value_id(), variants)
						}
					} else if child.typ != 0 {
						info := TypeAliasInfo{
							params:      child.generic_params().clone()
							module_name: module_name
							file_name:   file_name
							target:      child.typ
						}
						qualified_name := e.qualify_type_name(module_name, child.source_value_id())
						e.type_aliases[qualified_name] = info
						if module_name in ['main', 'builtin'] {
							e.type_aliases[child.source_value_id()] = info
						}
					}
				}
				else {
					e.register_implicit_main_stmt(module_name, file_name, child_id, child)
				}
			}
		}
		_ = file_id
	}
	e.register_comptime_specializations()
	// Checked-overflow requests are rejected after declaration lookup. Do not
	// execute enum initializers while discovering those requests.
	if !e.comptime_mode || !e.prefs.check_overflow {
		e.evaluate_enum_inits()!
	}
	if e.comptime_mode {
		return
	}
	e.install_script_args()
	e.evaluate_global_inits()!
	if !e.has_main_function() && e.implicit_main.len == 0 && !e.a.has_vsh_source {
		return error('v.eval: missing main.main entry point')
	}
}

fn (mut e Eval) evaluate_enum_inits() ! {
	for i, entry in e.enum_inits {
		e.pending_enums['${entry.module_name}.${e.node(entry.node).value}'] = i
	}
	for entry in e.enum_inits {
		e.evaluate_enum_fields(entry, '')!
		e.pending_enums.delete('${entry.module_name}.${e.node(entry.node).value}')
	}
}

// A forward read needs only the requested member and its preceding implicit
// sequence. Other explicit initializers may refer back to the caller.
fn (mut e Eval) evaluate_enum_fields(entry EnumInitEntry, requested string) ! {
	node := e.node(entry.node)
	enum_key := '${entry.module_name}.${node.value}'
	children := e.children(node)
	mut start := 0
	mut end := children.len
	if requested != '' {
		mut found := false
		for i, id in children {
			field := e.node(id)
			if field.kind != .enum_field { continue }
			if field.children_count > 0 { start = i }
			if field.value == requested {
				end = i + 1
				found = true
				break
			}
		}
		if !found { return }
	}
	defer_vlib_c := entry.module_name != 'main' && e.is_vlib_c_file(entry.file_name)
	is_flag := node.typ_text() == 'flag'
	mut next_value := if is_flag { i64(1) } else { i64(0) }
	mut failure := DeferredEnumField{}
	for field_id in children[start..end] {
		field := e.node(field_id)
		if field.kind != .enum_field { continue }
		key := '${node.value}.${field.value}'
		mut value := next_value
		if cached := e.consts[entry.module_name][key] {
			value = e.value_as_int(cached.value)!
			failure = DeferredEnumField{}
		} else if deferred := e.deferred_enum_fields[enum_key][field.value] {
			failure = deferred
			continue
		} else if field.children_count > 0 {
			if field_id in e.active_enum_fields {
				return error('v.eval: cyclic enum initializer `${enum_key}.${field.value}`')
			}
			e.active_enum_fields[field_id] = true
			saved_stack := e.call_stack.len
			saved_scopes := e.scopes.len
			evaluated := e.eval_expr_in_module(e.child(field, 0), entry.module_name,
				entry.file_name, '<enum ${key}>') or {
				e.active_enum_fields.delete(field_id)
				if !e.comptime_mode && !(defer_vlib_c && err is CInteropError) { return err }
				e.call_stack.trim(saved_stack)
				e.scopes.trim(saved_scopes)
				mut from_c := false
				if err is CInteropError {
					from_c = !e.comptime_mode || err.c_value
				}
				failure = DeferredEnumField{
					reason: err.msg()
					from_c: from_c
				}
				e.deferred_enum_fields[enum_key][field.value] = failure
				continue
			}
			e.active_enum_fields.delete(field_id)
			value = e.value_as_int(evaluated)!
			failure = DeferredEnumField{}
		} else if failure.reason != '' {
			e.deferred_enum_fields[enum_key][field.value] = if failure.from_c {
				DeferredEnumField{ reason: 'preceding enum member depends on C', from_c: true }
			} else {
				failure
			}
			continue
		}
		constant := ConstEntry{
			node:        field_id
			module_name: entry.module_name
			file_name:   entry.file_name
			cached:      true
			value:       Value(value)
		}
		if requested == '' {
			e.consts[entry.module_name][field.value] = constant
		}
		e.consts[entry.module_name][key] = constant
		next_value = if is_flag {
			if value <= 0 { i64(1) } else { value * 2 }
		} else {
			value + 1
		}
	}
}

fn (mut e Eval) run_implicit_main() ![]Value {
	e.open_scope()
	scope_idx := e.scopes.len - 1
	mut frame := CallFrame{
		module_name: 'main'
		file_name:   if e.implicit_main.len > 0 { e.implicit_main[0].file_name } else { '' }
		fn_name:     'main'
		return_type: flat.source_type_void
		scope_idx:   scope_idx
	}
	e.call_stack << frame
	mut values := [void_value()]
	mut escaped := normal_flow()
	stmts := e.implicit_main.map(it.node)
	mut i := 0
	for i < e.implicit_main.len {
		stmt := e.implicit_main[i]
		frame = CallFrame{
			module_name: stmt.module_name
			file_name:   stmt.file_name
			fn_name:     'main'
			return_type: flat.source_type_void
			scope_idx:   scope_idx
		}
		e.call_stack[e.call_stack.len - 1] = frame
		signal := e.exec_stmt(stmt.node)!
		if signal.kind == .return_ {
			values = flow_values_or_void(signal.values)
			break
		}
		if signal.kind == .goto_ {
			if target := e.statement_label_index(stmts, signal.label) {
				e.prepare_active_goto(stmts, i, target)
				i = target
				continue
			}
		}
		if signal.kind != .normal {
			escaped = signal
			break
		}
		i++
	}
	if escaped.kind == .goto_ {
		e.close_scope_for_flow(escaped)!
		e.call_stack.delete(e.call_stack.len - 1)
		return e.unresolved_goto_error(stmts, escaped.label, 'implicit main')
	}
	e.run_deferred_stmts()!
	e.close_scope()!
	e.call_stack.delete(e.call_stack.len - 1)
	if escaped.kind != .normal {
		return error('v.eval: unexpected `${escaped.kind}` escaped implicit main')
	}
	return values
}

fn (mut e Eval) evaluate_global_inits() ! {
	mut entries_by_module := map[string][]GlobalEntry{}
	for entry in e.global_inits {
		mut entries := entries_by_module[entry.module_name]
		entries << entry
		entries_by_module[entry.module_name] = entries
	}
	mut visited := map[string]bool{}
	mut visiting := map[string]bool{}
	e.evaluate_module_global_inits('main', entries_by_module, mut visited, mut visiting)!
}

fn (mut e Eval) evaluate_module_global_inits(module_name string, entries_by_module map[string][]GlobalEntry, mut visited map[string]bool, mut visiting map[string]bool) ! {
	if module_name in visited {
		return
	}
	if module_name in visiting {
		return
	}
	visiting[module_name] = true
	if module_name in e.module_imports {
		for imported_module in e.module_imports[module_name] {
			e.evaluate_module_global_inits(imported_module, entries_by_module, mut visited, mut
				visiting)!
		}
	}
	visiting.delete(module_name)
	visited[module_name] = true
	if module_name !in entries_by_module {
		return
	}
	for entry in entries_by_module[module_name] {
		if module_name != 'main' && e.is_vlib_c_file(entry.file_name) {
			saved_stack := e.call_stack.len
			saved_scopes := e.scopes.len
			e.evaluate_global_init(entry) or {
				if err is CInteropError {
					e.call_stack.trim(saved_stack)
					e.scopes.trim(saved_scopes)
					e.deferred_globals['${module_name}.${entry.name}'] = err.msg()
					continue
				}
				return err
			}
		} else {
			e.evaluate_global_init(entry)!
		}
	}
}

fn (mut e Eval) evaluate_global_init(entry GlobalEntry) ! {
	if e.uses_script_args(entry.module_name, entry.name) { return }
	saved_stack := e.call_stack.len
	e.call_stack << CallFrame{
		module_name: entry.module_name
		file_name:   entry.file_name
		fn_name:     '<global ${entry.name}>'
	}
	defer {
		e.call_stack.trim(saved_stack)
	}
	value := if int(entry.default_node) >= 0 {
		e.eval_expr(entry.default_node)!
	} else {
		e.zero_value_for_type_name_in_module(entry.typ, entry.module_name)!
	}
	e.globals[entry.module_name][entry.name] = e.adapt_value_to_type_name(value, entry.typ)
}

fn (mut e Eval) eval_expr_in_module(id flat.NodeId, module_name string, file_name string, label string) !Value {
	e.call_stack << CallFrame{
		module_name: module_name
		file_name:   file_name
		fn_name:     label
	}
	defer {
		e.call_stack.delete(e.call_stack.len - 1)
	}
	return e.eval_expr(id)
}

fn (mut e Eval) register_function(module_name string, file_name string, id flat.NodeId, node &flat.Node) {
	def := FunctionDef{
		node:        id
		name:        node.value
		module_name: module_name
		file_name:   file_name
	}
	e.functions[module_name][node.value] = def
	if module_name != 'main' && module_name != 'builtin' {
		e.functions[module_name]['${module_name}.${node.value}'] = def
	}
	if !node.is_static_type_method() && node.value.contains('.') {
		short := node.value.all_after_last('.')
		receiver := node.value.all_before_last('.').all_after_last('.')
		e.functions[module_name]['${receiver}.${short}'] = def
	}
}

fn (mut e Eval) run_inits() ! {
	mut visited := map[string]bool{}
	mut visiting := map[string]bool{}
	e.run_module_init('main', mut visited, mut visiting)!
}

fn (mut e Eval) run_module_init(module_name string, mut visited map[string]bool, mut visiting map[string]bool) ! {
	if module_name in visited {
		return
	}
	if module_name in visiting {
		return
	}
	visiting[module_name] = true
	if module_name in e.module_imports {
		for imported_module in e.module_imports[module_name] {
			e.run_module_init(imported_module, mut visited, mut visiting)!
		}
	}
	visiting.delete(module_name)
	visited[module_name] = true
	if module_name in e.functions && 'init' in e.functions[module_name] {
		init_def := e.functions[module_name]['init']
		if module_name != 'main' && e.is_vlib_c_file(init_def.file_name) {
			saved_stack := e.call_stack.len
			saved_scopes := e.scopes.len
			e.call_function(module_name, 'init', []Value{}) or {
				if err is CInteropError {
					e.call_stack.trim(saved_stack)
					e.scopes.trim(saved_scopes)
					for name, _ in e.global_types[module_name] {
						e.deferred_globals['${module_name}.${name}'] = err.msg()
					}
					return
				}
				return err
			}
			return
		}
		e.call_function(module_name, 'init', []Value{})!
	}
}

fn (mut e Eval) open_scope() {
	e.scopes << ScopeFrame{
		vars:        map[string]Value{}
		types:       flat.TypeTextBindings{}
		defer_stmts: []flat.NodeId{}
	}
}

fn (mut e Eval) close_scope() ! {
	if e.scopes.len > 0 {
		e.run_deferred_stmts()!
		e.scopes.delete(e.scopes.len - 1)
	}
}

fn (mut e Eval) declare_var(name string, value Value) {
	e.declare_var_typed(name, value, u32(0))
}

fn (mut e Eval) declare_var_typed(name string, value Value, type_name_id u32) {
	if name == '_' { return }
	if e.scopes.len == 0 { e.open_scope() }
	if e.call_stack.len > 0 && e.call_stack[e.call_stack.len - 1].scope_idx < 0 {
		frame_index := e.call_stack.len - 1
		frame := e.call_stack[frame_index]
		// A module-only metadata context acquires a scope when a binding is declared in it.
		if frame.fn_name == '' {
			e.call_stack[frame_index] = CallFrame{ ...frame, scope_idx: e.scopes.len - 1 }
		}
	}
	e.scopes[e.scopes.len - 1].vars[name] = value
	e.scopes[e.scopes.len - 1].mutable_bindings.delete(name)
	mut retained_reference := false
	if e.scopes[e.scopes.len - 1].goto_reentered {
		if reference := e.scopes[e.scopes.len - 1].references[name] {
			if !isnil(reference.cell) && isnil(reference.allocation) && reference.steps.len == 0 {
				// Re-executing a declaration in the same active lexical scope reuses
				// its local storage, including addresses that escaped before the jump.
				mut cell := reference.cell
				cell.value = value
				retained_reference = true
			}
		}
	}
	if !retained_reference { e.scopes[e.scopes.len - 1].references.delete(name) }
	declared := if type_name_id == 0 && value is ReferenceValue {
		value.type_name
	} else {
		e.qualify_expected_type_name(e.current_module_name(), type_name_id)
	}
	if declared != 0 { e.scopes[e.scopes.len - 1].types.set_id(name, declared) }
}

fn (mut e Eval) set_var(name string, value Value) ! {
	if name == '_' {
		return
	}
	for i := e.scopes.len - 1; i >= e.comptime_scope_start(); i-- {
		if name in e.scopes[i].vars {
			if reference := e.scopes[i].references[name] {
				e.reference_write(reference, value)!
			}
			e.scopes[i].vars[name] = value
			return
		}
	}
	module_name := e.current_module_name()
	if module_name in e.global_types && name in e.global_types[module_name] {
		if e.comptime_mode {
			return error('vmeta: runtime global `${module_name}.${name}` cannot be modified at compile time')
		}
		if reference := e.global_references['${module_name}.${name}'] {
			e.reference_write(reference, value)!
		}
		e.globals[module_name][name] = value
		e.deferred_globals.delete('${module_name}.${name}')
		return
	}
	return e.unknown_variable_error(name)
}

fn (mut e Eval) set_var_type(name string, type_name_id u32) {
	declared := e.qualify_expected_type_name(e.current_module_name(), type_name_id)
	if declared == 0 { return }
	for i := e.scopes.len - 1; i >= e.comptime_scope_start(); i-- {
		if name in e.scopes[i].vars {
			e.scopes[i].types.set_id(name, declared)
			return
		}
	}
}

fn (e &Eval) lookup_var(name string) MaybeValue {
	for i := e.scopes.len - 1; i >= e.comptime_scope_start(); i-- {
		if name in e.scopes[i].vars {
			if reference := e.scopes[i].references[name] {
				value := e.reference_read(reference) or {
					return MaybeValue{ found: true, error: err.msg() }
				}
				return MaybeValue{ found: true, value: value }
			}
			return MaybeValue{
				found: true
				value: e.scopes[i].vars[name] or { void_value() }
			}
		}
	}
	if e.comptime_mode && e.call_stack.len > 0
		&& e.call_stack[e.call_stack.len - 1].fn_name == '<comptime>'
		&& name in e.comptime_runtime_bindings {
		return MaybeValue{
			found: true
			error: 'vmeta: runtime binding `${name}` is not available at compile time'
		}
	}
	module_name := e.current_module_name()
	if e.comptime_mode && module_name in e.global_types && name in e.global_types[module_name] {
		return MaybeValue{
			found: true
			error: 'vmeta: runtime global `${module_name}.${name}` cannot be read at compile time'
		}
	}
	if err := e.deferred_global_error(module_name, name) {
		return MaybeValue{
			found: true
			error: err.msg()
		}
	}
	if module_name in e.globals && name in e.globals[module_name] {
		if reference := e.global_references['${module_name}.${name}'] {
			value := e.reference_read(reference) or {
				return MaybeValue{ found: true, error: err.msg() }
			}
			return MaybeValue{ found: true, value: value }
		}
		return MaybeValue{
			found: true
			value: e.globals[module_name][name] or { void_value() }
		}
	}
	return MaybeValue{}
}

fn (e &Eval) deferred_global_error(module_name string, name string) ?IError {
	if e.uses_script_args(module_name, name) { return none }
	if e.deferred_globals.len == 0 {
		return none
	}
	key := '${module_name}.${name}'
	if reason := e.deferred_globals[key] {
		return IError(CInteropError{
			detail: 'v.eval: C-backed global `${key}` is not supported (${reason})'
		})
	}
	return none
}

fn (e &Eval) deferred_const_error(module_name string, name string) ?IError {
	if e.deferred_consts.len == 0 && e.deferred_reference_consts.len == 0 {
		return none
	}
	key := '${module_name}.${name}'
	if reason := e.deferred_reference_consts[key] {
		return reference_error('v.eval: constant `${key}`: ${reason}')
	}
	if reason := e.deferred_consts[key] {
		if e.comptime_mode {
			if key in e.deferred_c_consts {
				return IError(CInteropError{
					detail:  'vmeta: constant `${key}`: ${reason}'
					c_value: true
				})
			}
			return error('vmeta: constant `${key}`: ${reason}')
		}
		return IError(CInteropError{
			detail: 'v.eval: C-backed const `${key}` is not supported (${reason})'
		})
	}
	return none
}

fn (e &Eval) read_var(name string) !MaybeValue {
	found := e.lookup_var(name)
	if found.error != '' {
		return IError(CInteropError{
			detail: found.error
		})
	}
	return found
}

fn (e &Eval) lookup_var_type(name string) ?u32 {
	scope_start := e.comptime_scope_start()
	for i := e.scopes.len - 1; i >= scope_start; i-- {
		if e.scopes[i].types.contains(name) {
			return e.scopes[i].types.value_id(name)
		}
	}
	if e.comptime_mode && e.call_stack.len > 0
		&& e.call_stack[e.call_stack.len - 1].fn_name == '<comptime>' {
		if typ := e.comptime_runtime_types[name] { return typ }
		if name in e.comptime_runtime_bindings { return none }
	}
	module_name := e.current_module_name()
	if module_name in e.global_types && name in e.global_types[module_name] {
		return e.global_types[module_name][name]
	}
	return none
}

fn (e &Eval) current_module_name() string {
	if e.call_stack.len == 0 {
		return 'main'
	}
	return e.call_stack[e.call_stack.len - 1].module_name
}

fn (e &Eval) current_file_name() string {
	if e.call_stack.len == 0 {
		return ''
	}
	return e.call_stack[e.call_stack.len - 1].file_name
}

fn (e &Eval) current_function_label() string {
	if e.call_stack.len == 0 {
		return '<top-level>'
	}
	frame := e.call_stack[e.call_stack.len - 1]
	return '${frame.module_name}.${frame.fn_name}'
}

fn (e &Eval) call_stack_trace() string {
	return e.call_stack.map('${it.module_name}.${it.fn_name}').join(' -> ')
}

fn (e &Eval) unknown_variable_error(name string) IError {
	return error('v.eval: unknown variable `${name}` in `${e.current_function_label()}` stack `${e.call_stack_trace()}`')
}

fn (mut e Eval) call_function(module_name string, fn_name string, args []Value) !CallResult {
	e.comptime_call_step()!
	type_args := e.comptime_type_args.clone()
	e.comptime_type_args.clear()
	builtin := e.maybe_call_builtin(module_name, fn_name, args)!
	if builtin.found {
		return CallResult{
			values: [builtin.value]
		}
	}
	mut target_module := if module_name == '' { e.current_module_name() } else { module_name }
	if e.a.has_vsh_source && target_module == 'main'
		&& (target_module !in e.functions || fn_name !in e.functions[target_module]) {
		os_builtin := e.maybe_call_os_builtin(fn_name, args)!
		if os_builtin.found {
			return CallResult{
				values: [os_builtin.value]
			}
		}
		if 'os' in e.functions && fn_name in e.functions['os'] {
			target_module = 'os'
		}
	}
	if target_module !in e.functions {
		return error('v.eval: unknown module `${target_module}`')
	}
	if fn_name !in e.functions[target_module] {
		return error('v.eval: unknown function `${target_module}.${fn_name}`')
	}
	def := e.functions[target_module][fn_name]
	node := e.node(def.node)
	mut params := []flat.NodeId{}
	mut body_start := 0
	for child_id in e.children(node) {
		child := e.node(child_id)
		if child.kind == .param {
			params << child_id
			body_start++
			continue
		}
		break
	}
	min_args := e.minimum_arg_count(params)
	if args.len < min_args {
		return error('v.eval: `${target_module}.${fn_name}` expected ${min_args} arguments, got ${args.len}')
	}
	if e.comptime_mode && args.len > params.len
		&& (params.len == 0 || !flat.source_type_shape(e.node(params[params.len - 1]).typ).has(.variadic)) {
		return error('vmeta: `${target_module}.${fn_name}` expected ${params.len} arguments, got ${args.len}')
	}
	e.open_scope()
	bindings := e.comptime_bind_function(node, args, type_args)
	e.call_stack << CallFrame{
		module_name:   target_module
		file_name:     def.file_name
		fn_name:       fn_name
		return_type:   node.typ
		scope_idx:     e.scopes.len - 1
		type_bindings: bindings
	}
	e.bind_call_params(params, args)!
	mut body_ids := e.children(node)
	if body_start > 0 {
		body_ids = body_ids[body_start..].clone()
	}
	signal := e.exec_stmts(body_ids)!
	if signal.kind == .goto_ {
		e.close_scope_for_flow(signal)!
		e.call_stack.delete(e.call_stack.len - 1)
		return e.unresolved_goto_error(body_ids, signal.label, '${target_module}.${fn_name}')
	}
	e.run_deferred_stmts()!
	mutated_args := e.collect_mutated_param_args(params, args)
	adapted_values := if signal.kind == .return_ {
		e.adapt_return_values(signal.values, node.typ)
	} else {
		e.adapt_return_values([void_value()], node.typ)
	}
	e.close_scope()!
	e.call_stack.delete(e.call_stack.len - 1)
	if signal.kind == .return_ {
		return CallResult{
			values:       adapted_values
			mutated_args: mutated_args
		}
	}
	if signal.kind != .normal {
		return error('v.eval: unexpected `${signal.kind}` escaped `${target_module}.${fn_name}`')
	}
	return CallResult{
		values:       adapted_values
		mutated_args: mutated_args
	}
}

fn (mut e Eval) exec_stmts(stmts []flat.NodeId) !FlowSignal {
	e.comptime_step()!
	mut i := 0
	for i < stmts.len {
		stmt_id := stmts[i]
		mut signal := normal_flow()
		mut advance := 1
		if int(stmt_id) >= 0 {
			node := e.node(stmt_id)
			if node.kind == .label_stmt && i + 1 < stmts.len {
				next_id := stmts[i + 1]
				if int(next_id) >= 0 {
					next_node := e.node(next_id)
					if next_node.kind == .for_stmt {
						signal = e.exec_for(next_node, node.value)!
						advance = 2
					} else if next_node.kind == .for_in_stmt {
						signal = e.exec_for_in(next_node, node.value)!
						advance = 2
					} else if e.is_multi_init_for_block(next_node) {
						signal = e.exec_labeled_multi_init_for(next_node, node.value)!
						advance = 2
					}
				}
			}
		}
		if advance == 1 { signal = e.exec_stmt(stmt_id)! }
		if signal.kind == .goto_ {
			if target := e.statement_label_index(stmts, signal.label) {
				e.prepare_active_goto(stmts, i, target)
				i = target
				continue
			}
		}
		if signal.kind != .normal {
			return signal
		}
		i += advance
	}
	return normal_flow()
}

fn (e &Eval) is_multi_init_for_block(node &flat.Node) bool {
	if node.kind != .block || node.children_count != 2 {
		return false
	}
	if node.value != 'for_c_style_multi' {
		return false
	}
	init_id := e.child(node, 0)
	loop_id := e.child(node, 1)
	if int(init_id) < 0 || int(loop_id) < 0 {
		return false
	}
	init_node := e.node(init_id)
	loop_node := e.node(loop_id)
	if init_node.kind !in [.assign, .decl_assign] || init_node.children_count < 3 {
		return false
	}
	if loop_node.kind != .for_stmt || loop_node.children_count < 3 {
		return false
	}
	loop_init_id := e.child(loop_node, 0)
	if int(loop_init_id) < 0 {
		return false
	}
	return e.node(loop_init_id).kind == .empty
}

fn (mut e Eval) exec_labeled_multi_init_for(node &flat.Node, loop_label string) !FlowSignal {
	init_id := e.child(node, 0)
	loop_id := e.child(node, 1)
	e.open_scope()
	if int(init_id) >= 0 {
		init_signal := e.exec_stmt(init_id)!
		if init_signal.kind != .normal {
			e.close_scope_for_flow(init_signal)!
			return init_signal
		}
	}
	signal := e.exec_for(e.node(loop_id), loop_label)!
	e.close_scope_for_flow(signal)!
	return signal
}

fn (mut e Eval) exec_block(node &flat.Node) !FlowSignal {
	e.open_scope()
	signal := e.exec_stmts(e.children(node))!
	e.close_scope_for_flow(signal)!
	return signal
}

fn (mut e Eval) exec_stmt(id flat.NodeId) !FlowSignal {
	e.comptime_step()!
	if int(id) < 0 {
		return normal_flow()
	}
	node := e.node(id)
	match node.kind {
		.block {
			return e.exec_block(node)
		}
		.expr_stmt {
			if node.children_count > 0 {
				expr_id := e.child(node, 0)
				expr := e.node(expr_id)
				if expr.kind == .infix && expr.op == .left_shift && e.left_shift_is_array_append(expr) {
					return e.exec_array_append(expr)
				} else {
					signal := e.eval_expr_flow(expr_id)!
					if signal.kind != .normal {
						return signal
					}
				}
			}
			return normal_flow()
		}
		.decl_assign {
			return e.exec_assign(node, true)
		}
		.assign, .selector_assign, .index_assign {
			return e.exec_assign(node, false)
		}
		.return_stmt {
			mut values := []Value{}
			return_type := e.current_return_type()
			return_types := split_multi_return_types(return_type)
			child_count := node.children_count
			mut child_index := 0
			for child_id in e.children(node) {
				expected_type := return_child_expected_type(return_type, return_types, child_index,
					child_count)
				signal := e.eval_expr_flow_expected(child_id, expected_type)!
				if signal.kind != .normal {
					return signal
				}
				expr_values := flow_values_or_void(signal.values)
				if expr_values.len > 1 {
					values << expr_values
					continue
				}
				value := expr_values[0]
				if value is TupleValue {
					values << value.values
				} else {
					values << value
				}
				child_index++
			}
			if values.len == 0 {
				values << void_value()
			}
			return FlowSignal{
				kind:   .return_
				values: values
			}
		}
		.if_expr {
			return e.exec_if(node)
		}
		.comptime_if {
			return e.exec_comptime_if(node)
		}
		.match_stmt {
			return e.exec_match(node)
		}
		.for_stmt {
			return e.exec_for(node, '')
		}
		.for_in_stmt {
			return e.exec_for_in(node, '')
		}
		.break_stmt {
			return FlowSignal{
				kind:  .break_
				label: node.value
			}
		}
		.continue_stmt {
			return FlowSignal{
				kind:  .continue_
				label: node.value
			}
		}
		.goto_stmt {
			if e.comptime_mode { return error('vmeta: goto is not available at compile time') }
			return FlowSignal{ kind: .goto_, label: node.value }
		}
		.assert_stmt {
			cond_signal := e.eval_expr_flow(e.child(node, 0))!
			if cond_signal.kind != .normal {
				return cond_signal
			}
			cond := flow_value(cond_signal)
			if !e.value_as_bool(cond)! {
				mut msg := 'assertion failed'
				if node.children_count > 1 {
					msg = e.display_string(e.eval_expr(e.child(node, 1))!)!
				}
				return error('v.eval: ${msg}')
			}
			return normal_flow()
		}
		.defer_stmt {
			e.register_defer_stmt(id)
			return normal_flow()
		}
		.asm_stmt {
			if e.comptime_mode { return error('vmeta: assembly cannot execute at compile time') }
			return normal_flow()
		}
		.empty, .label_stmt {
			return normal_flow()
		}
		else {
			_ = e.eval_expr(id)!
			return normal_flow()
		}
	}
}

fn (mut e Eval) register_defer_stmt(id flat.NodeId) {
	if e.scopes.len == 0 {
		e.open_scope()
	}
	node := e.node(id)
	scope_idx := if node.value == 'function' && e.call_stack.len > 0
		&& e.call_stack[e.call_stack.len - 1].scope_idx >= 0 {
		e.call_stack[e.call_stack.len - 1].scope_idx
	} else {
		e.scopes.len - 1
	}
	// A backward goto can revisit the same lexical defer in an active scope.
	// Native scoped defers execute once when that scope eventually exits.
	if node.value == 'function' || id !in e.scopes[scope_idx].defer_stmts {
		e.scopes[scope_idx].defer_stmts << id
	}
}

fn (mut e Eval) run_deferred_stmts() ! {
	if e.scopes.len == 0 {
		return
	}
	scope_idx := e.scopes.len - 1
	if e.scopes[scope_idx].defer_stmts.len == 0 { return }
	defer_stmts := e.scopes[scope_idx].defer_stmts.clone()
	e.scopes[scope_idx].defer_stmts = []flat.NodeId{}
	for defer_id in e.deferred_execution_order(defer_stmts) {
		defer_node := e.node(defer_id)
		signal := e.exec_stmts(e.children(defer_node))!
		if signal.kind != .normal {
			return error('v.eval: unexpected `${signal.kind}` escaped defer')
		}
	}
}

fn (mut e Eval) exec_assign(node &flat.Node, declare bool) !FlowSignal {
	children := e.children(node)
	if children.len == 0 {
		return normal_flow()
	}
	if children.len == 2 {
		lhs_id := children[0]
		rhs_id := children[1]
		if node.op != .assign && node.op != .none && e.target_needs_single_eval(lhs_id) {
			return e.exec_compound_assignment_pair_flow(node.op, lhs_id, rhs_id, declare)
		}
		target_type := e.assignment_target_type_name(lhs_id, declare)
		signal := e.assignment_value_flow(node.op, lhs_id, rhs_id, target_type)!
		if signal.kind != .normal {
			return signal
		}
		assign_signal := e.assign_target_typed_flow(lhs_id, flow_value(signal), declare, if target_type != 0 {
			target_type
		} else {
			e.infer_expr_type_name(rhs_id)
		})!
		if assign_signal.kind != .normal {
			return assign_signal
		}
		return normal_flow()
	}
	if children.len > 2 {
		first_target_type := e.assignment_target_type_name(children[0], declare)
		first_signal := e.assignment_value_flow(node.op, children[0], children[1],
			first_target_type)!
		if first_signal.kind != .normal {
			return first_signal
		}
		value := flow_value(first_signal)
		mut lhs_ids := [children[0]]
		for i := 2; i < children.len; i++ {
			lhs_ids << children[i]
		}
		if value is TupleValue {
			for i, lhs_id in lhs_ids {
				item := if i < value.values.len { value.values[i] } else { void_value() }
				assign_signal := e.assign_target_flow(lhs_id, item, declare)!
				if assign_signal.kind != .normal {
					return assign_signal
				}
			}
			return normal_flow()
		}
		if children.len % 2 == 1 {
			for i, lhs_id in lhs_ids {
				item := if i == 0 { value } else { void_value() }
				assign_signal := e.assign_target_flow(lhs_id, item, declare)!
				if assign_signal.kind != .normal {
					return assign_signal
				}
			}
			return normal_flow()
		}
		mut assign_lhs_ids := [children[0]]
		mut values := [value]
		mut i := 2
		for i < children.len {
			lhs_id := children[i]
			rhs_id := if i + 1 < children.len { children[i + 1] } else { flat.empty_node }
			item := if int(rhs_id) >= 0 {
				target_type := e.assignment_target_type_name(lhs_id, declare)
				signal := e.assignment_value_flow(node.op, lhs_id, rhs_id, target_type)!
				if signal.kind != .normal {
					return signal
				}
				flow_value(signal)
			} else {
				void_value()
			}
			assign_lhs_ids << lhs_id
			values << item
			i += 2
		}
		for idx, lhs_id in assign_lhs_ids {
			assign_signal := e.assign_target_flow(lhs_id, values[idx], declare)!
			if assign_signal.kind != .normal {
				return assign_signal
			}
		}
		return normal_flow()
	}
	mut i := 0
	for i < children.len {
		lhs_id := children[i]
		rhs_id := if i + 1 < children.len { children[i + 1] } else { flat.empty_node }
		value := if int(rhs_id) >= 0 {
			target_type := e.assignment_target_type_name(lhs_id, declare)
			signal := e.assignment_value_flow(node.op, lhs_id, rhs_id, target_type)!
			if signal.kind != .normal {
				return signal
			}
			flow_value(signal)
		} else {
			void_value()
		}
		assign_signal := e.assign_target_flow(lhs_id, value, declare)!
		if assign_signal.kind != .normal {
			return assign_signal
		}
		i += 2
	}
	return normal_flow()
}

fn (e &Eval) target_needs_single_eval(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := e.node(id)
	return node.kind in [.index, .selector, .paren] || (node.kind == .prefix && node.op == .mul)
}

fn (mut e Eval) exec_compound_assignment_pair_flow(op flat.Op, lhs_id flat.NodeId, rhs_id flat.NodeId, declare bool) !FlowSignal {
	target_type := e.assignment_target_type_name(lhs_id, declare)
	rhs_signal := e.eval_expr_flow_expected(rhs_id, target_type)!
	if rhs_signal.kind != .normal {
		return rhs_signal
	}
	value := flow_value(rhs_signal)
	rhs := if value is i64 && value < 0 && flat.integer_width(flat.source_type_name(target_type)) > 64 {
		e.wide_operand(rhs_id, value)
	} else {
		value
	}
	return e.apply_compound_target_flow(op, lhs_id, rhs, declare, if target_type != 0 {
		target_type
	} else {
		e.infer_expr_type_name(rhs_id)
	})
}

fn (mut e Eval) apply_compound_target_flow(op flat.Op, lhs_id flat.NodeId, rhs Value, declare bool, type_name_id u32) !FlowSignal {
	node := e.node(lhs_id)
	match node.kind {
		.index, .prefix, .paren {
			return e.update_resolved_lvalue_with_op_flow(lhs_id, op, rhs)
		}
		.selector {
			return e.update_resolved_lvalue_with_op_flow(lhs_id, op, rhs)
		}
		else {
			left_signal := e.eval_expr_flow(lhs_id)!
			if left_signal.kind != .normal {
				return left_signal
			}
			value := e.apply_assignment_op(op, flow_value(left_signal), rhs, type_name_id)!
			return e.assign_target_typed_flow(lhs_id, value, declare, type_name_id)
		}
	}
}

fn (mut e Eval) assignment_value(op flat.Op, lhs_id flat.NodeId, rhs_id flat.NodeId) !Value {
	rhs := e.eval_expr(rhs_id)!
	if op == .assign || op == .none {
		return rhs
	}
	left := e.eval_expr(lhs_id) or {
		if err is CInteropError {
			return err
		}
		e.zero_value_like(rhs)!
	}
	return match op {
		.plus_assign { e.apply_infix(.plus, left, rhs)! }
		.minus_assign { e.apply_infix(.minus, left, rhs)! }
		.mul_assign { e.apply_infix(.mul, left, rhs)! }
		.power_assign { e.apply_infix(.power, left, rhs)! }
		.div_assign { e.apply_infix(.div, left, rhs)! }
		.mod_assign { e.apply_infix(.mod, left, rhs)! }
		.amp_assign { e.apply_infix(.amp, left, rhs)! }
		.pipe_assign { e.apply_infix(.pipe, left, rhs)! }
		.xor_assign { e.apply_infix(.xor, left, rhs)! }
		.left_shift_assign { e.apply_infix(.left_shift, left, rhs)! }
		.right_shift_assign { e.apply_infix(.right_shift, left, rhs)! }
		.right_shift_unsigned_assign { e.apply_infix(.right_shift_unsigned, left, rhs)! }
		else { rhs }
	}
}

fn (mut e Eval) assignment_value_flow(op flat.Op, lhs_id flat.NodeId, rhs_id flat.NodeId, expected_type_id u32) !FlowSignal {
	rhs_signal := e.eval_expr_flow_expected(rhs_id, expected_type_id)!
	if rhs_signal.kind != .normal {
		return rhs_signal
	}
	rhs := flow_value(rhs_signal)
	if op == .assign || op == .none {
		if rhs is i64 && rhs < 0 && expected_type_id != 0 {
			target := flat.source_type_name(expected_type_id)
			if flat.is_custom_integer_name(target) && flat.integer_width(target) > 64 {
				return value_flow(e.comptime_cast(rhs, expected_type_id, e.infer_expr_type_name(rhs_id))!)
			}
		}
		// A struct copy owns its inline fixed arrays, including packed buffers.
		// Dynamic fields retain their original backing storage.
		if rhs is StructValue && e.node(rhs_id).kind != .struct_init {
			return value_flow(e.copy_inline_value(rhs)!)
		}
		return FlowSignal{
			values: [rhs]
		}
	}
	left_signal := e.eval_expr_flow(lhs_id)!
	if left_signal.kind != .normal {
		return left_signal
	}
	left := flow_value(left_signal)
	operand := if left is WideInteger { e.wide_operand(rhs_id, rhs) } else { rhs }
	return FlowSignal{
		values: [e.apply_assignment_op(op, left, operand, e.assignment_target_type_name(lhs_id, false))!]
	}
}

fn (mut e Eval) apply_assignment_op(op flat.Op, left Value, rhs Value, typ u32) !Value {
	if e.comptime_mode || custom_integer_width(typ) > 0 {
		operator := match op {
			.plus_assign { flat.Op.plus }
			.minus_assign { flat.Op.minus }
			.mul_assign { flat.Op.mul }
			.power_assign { flat.Op.power }
			.div_assign { flat.Op.div }
			.mod_assign { flat.Op.mod }
			.amp_assign { flat.Op.amp }
			.pipe_assign { flat.Op.pipe }
			.xor_assign { flat.Op.xor }
			.left_shift_assign { flat.Op.left_shift }
			.right_shift_assign { flat.Op.right_shift }
			.right_shift_unsigned_assign { flat.Op.right_shift_unsigned }
			else { flat.Op.none }
		}
		if operator != .none {
			return e.comptime_typed_infix(operator, left, rhs, e.comptime_numeric_type(typ))
		}
	}
	return match op {
		.plus_assign { e.apply_infix(.plus, left, rhs)! }
		.minus_assign { e.apply_infix(.minus, left, rhs)! }
		.mul_assign { e.apply_infix(.mul, left, rhs)! }
		.power_assign { e.apply_infix(.power, left, rhs)! }
		.div_assign { e.apply_infix(.div, left, rhs)! }
		.mod_assign { e.apply_infix(.mod, left, rhs)! }
		.amp_assign { e.apply_infix(.amp, left, rhs)! }
		.pipe_assign { e.apply_infix(.pipe, left, rhs)! }
		.xor_assign { e.apply_infix(.xor, left, rhs)! }
		.left_shift_assign { e.apply_infix(.left_shift, left, rhs)! }
		.right_shift_assign { e.apply_infix(.right_shift, left, rhs)! }
		.right_shift_unsigned_assign { e.apply_infix(.right_shift_unsigned, left, rhs)! }
		else { rhs }
	}
}

fn (mut e Eval) assignment_target_type_name(lhs_id flat.NodeId, declare bool) u32 {
	if int(lhs_id) < 0 { return 0 }
	node := e.node(lhs_id)
	match node.kind {
		.prefix {
			if node.op == .mul {
				return e.dereferenced_type_name(e.infer_expr_type_name(e.child(node, 0)))
			}
		}
		.paren { return e.assignment_target_type_name(e.child(node, 0), declare) }
		.ident {
			if !declare {
				if typ := e.lookup_var_type(node.value) { return typ }
			}
			return node.typ
		}
		.selector {
			if node.children_count > 0 {
				base_type := e.infer_expr_type_name(e.child(node, 0))
				if base_type != 0 { return e.struct_field_type_name_by_type(base_type, node.value) }
			}
		}
		.index {
			if node.children_count > 0 {
				container_type := e.infer_expr_type_name(e.child(node, 0))
				if is_reference_type(container_type) {
					return e.dereferenced_type_name(container_type)
				}
				elem := array_elem_type_name_from_type(container_type)
				if elem != 0 { return elem }
				if flat.source_type_shape(container_type).has(.map_type) {
					_, value_type := split_map_type(container_type)
					return value_type
				}
			}
		}
		else {}
	}
	return 0
}

fn flow_value(signal FlowSignal) Value {
	if signal.values.len > 0 {
		return signal.values[0]
	}
	return void_value()
}

fn flow_values_value(values []Value) Value {
	if values.len == 0 {
		return void_value()
	}
	if values.len == 1 {
		return values[0]
	}
	return TupleValue{
		values: values.clone()
	}
}

fn flow_values_or_void(values []Value) []Value {
	if values.len > 0 {
		return values.clone()
	}
	return [void_value()]
}

fn (mut e Eval) assign_target(id flat.NodeId, value Value, declare bool) ! {
	signal := e.assign_target_typed_flow(id, value, declare, u32(0))!
	if signal.kind != .normal {
		return error('v.eval: unexpected `${signal.kind}` escaped assignment target')
	}
}

fn (mut e Eval) assign_target_typed(id flat.NodeId, value Value, declare bool, type_name_id u32) ! {
	signal := e.assign_target_typed_flow(id, value, declare, type_name_id)!
	if signal.kind != .normal {
		return error('v.eval: unexpected `${signal.kind}` escaped assignment target')
	}
}

fn (mut e Eval) assign_target_flow(id flat.NodeId, value Value, declare bool) !FlowSignal {
	return e.assign_target_typed_flow(id, value, declare, u32(0))
}

fn (mut e Eval) assign_target_typed_flow(id flat.NodeId, value Value, declare bool, type_name_id u32) !FlowSignal {
	node := e.node(id)
	match node.kind {
		.ident {
			if declare {
				decl_type := if type_name_id != 0 { type_name_id } else { node.typ }
				e.declare_node_var_typed(id, e.adapt_value_to_type_name(value, decl_type), decl_type)
			} else {
				target_type := if existing := e.lookup_var_type(node.value) {
					existing
				} else {
					if type_name_id != 0 { type_name_id } else { node.typ }
				}
				e.set_var(node.value, e.adapt_value_to_type_name(value, target_type))!
				e.set_var_type(node.value, target_type)
			}
		}
		.selector { return e.update_resolved_lvalue_flow(id, value) }
		.index { return e.update_resolved_lvalue_flow(id, value) }
		.prefix {
			if node.op != .mul { return error('v.eval: assignment expects a pointer dereference') }
			return e.update_resolved_lvalue_flow(id, value)
		}
		.paren { return e.update_resolved_lvalue_flow(id, value) }
		else { return error('v.eval: unsupported assignment target `${node.kind}`') }
	}
	return normal_flow()
}

fn (e &Eval) infer_expr_type_name(id flat.NodeId) u32 {
	if int(id) < 0 { return 0 }
	node := e.node(id)
	if node.kind in [.struct_init, .cast_expr, .as_expr, .map_init]
		&& node.source_value_id() != 0 {
		return e.qualify_nested_type_name(e.current_module_name(), node.source_value_id())
	}
	if node.kind == .fn_literal {
		mut parts := e.fn_literal_param_type_names(node)
		if node.typ == 0 || node.typ == flat.source_type_void {
			return flat.source_type_composition(.void_function_type, parts)
		}
		parts << e.qualify_nested_type_name(e.current_module_name(), node.typ)
		return flat.source_type_composition(.function_type, parts)
	}
	if node.typ != 0 {
		return e.qualify_expected_type_name(e.current_module_name(), node.typ)
	}
	match node.kind {
		.int_literal { return flat.source_type_int }
		.float_literal { return flat.source_type_f64 }
		.bool_literal { return flat.source_type_bool }
		.char_literal {
			return if node.value.starts_with('c:') && !e.comptime_mode {
				flat.source_type_char
			} else {
				flat.source_type_rune
			}
		}
		.string_literal, .string_interp { return flat.source_type_string }
		.ident {
			if typ := e.lookup_var_type(node.value_text()) { return typ }
			if !e.comptime_mode {
				found := e.lookup_var(node.value_text())
				if found.found { return e.runtime_type_id(found.value) }
			}
			if e.comptime_mode && !e.lookup_var(node.value_text()).found {
				return e.sizeof_const_type_name(node.value_text(), []) or { u32(0) }
			}
		}
		.infix {
			if node.children_count == 2 {
				if node.op in [.eq, .ne, .lt, .le, .gt, .ge, .logical_and, .logical_or] {
					return flat.source_type_bool
				}
				return e.comptime_infix_operand_type(node)
			}
		}
		.paren, .expr_stmt {
			if node.children_count > 0 { return e.infer_expr_type_name(e.child(node, 0)) }
		}
		.none_expr { return flat.source_type_none }
		.if_expr { return e.runtime_if_type(node) }
		.block { return e.runtime_statement_tail_type(e.children(node)) }
		.match_stmt { return e.runtime_match_type(node) }
		.or_expr { return e.runtime_or_type(node) }
		.in_expr, .is_expr { return flat.source_type_bool }
		.postfix {
			if node.op == .not && node.children_count > 0 {
				literal := e.child_node(node, 0)
				if literal.kind == .array_literal {
					elem_type := e.array_literal_elem_type_name(literal)
					if elem_type != 0 {
						return flat.source_type_fixed_array(int(literal.children_count), '', elem_type, false)
					}
				}
			}
		}
		.prefix {
			if node.children_count > 0 {
				typ := e.infer_expr_type_name(e.child(node, 0))
				if typ != 0 {
					if node.op == .amp {
						return flat.source_type_composition_one(.pointer, typ)
					}
					if node.op == .mul { return e.dereferenced_type_name(typ) }
					if node.op in [.plus, .minus, .bit_not] { return typ }
					if node.op == .not { return flat.source_type_bool }
				}
			}
		}
		.call {
			if node.children_count > 0 {
				if typ := e.comptime_call_return_type(node) { return typ }
				return e.infer_call_return_type_name(e.child(node, 0), true)
			}
		}
		.selector {
			if node.children_count > 0 {
				base := e.child_node(node, 0)
				mut type_base := base.kind == .ident && !e.lookup_var(base.value).found
				if base.kind == .selector && base.children_count > 0 {
					module_base := e.child_node(base, 0)
					type_base = module_base.kind == .ident && !e.lookup_var(module_base.value).found
				}
				if e.comptime_mode && type_base {
					if type_id := e.type_value_name_from_expr(e.child(node, 0)) {
						enum_type := e.resolve_enum_type_name(type_id)
						if enum_type in e.enum_fields { return enum_type }
					}
				}
				if e.comptime_mode && base.kind == .ident && !e.lookup_var(base.value).found {
					if typ := e.sizeof_const_type_name('${e.resolve_module_name(base.value)}.${node.value}', []) {
						return typ
					}
				}
				if typ_source_id := e.type_value_name_from_expr(e.child(node, 0)) {
					return typ_source_id
				}
				base_type := e.infer_expr_type_name(e.child(node, 0))
				if base_type != 0 {
					if base_type == flat.source_type_string {
						if node.value in ['len', 'is_lit'] { return flat.source_type_int }
						if node.value == 'str' {
							return flat.source_type_composition_one(.pointer, flat.source_type_u8)
						}
					}
					if flat.source_type_shape(base_type).has(.array_type) {
						if node.value in ['len', 'cap', 'offset', 'element_size'] {
							return flat.source_type_int
						}
						if node.value == 'data' { return flat.source_type_id('voidptr') }
					}
					if flat.source_type_shape(base_type).has(.map_type) && node.value == 'len' {
						return flat.source_type_int
					}
					return e.struct_field_type_name_by_type(base_type, node.value_text())
				}
			}
		}
		.index {
			if node.children_count > 0 {
				container_type := e.infer_expr_type_name(e.child(node, 0))
				if node.value == 'range' {
					// Slicing keeps the outer dimension. A fixed array yields a dynamic slice.
					sliced := eval_pointer_base_type_id(container_type)
					if is_fixed_array_type_name(sliced) {
						return flat.source_type_composition_one(.array, fixed_array_elem_type_name(sliced))
					}
					return sliced
				}
				if container_type == flat.source_type_string { return flat.source_type_u8 }
				if is_reference_type(container_type) {
					return e.dereferenced_type_name(container_type)
				}
				elem := array_elem_type_name_from_type(container_type)
				if elem != 0 { return elem }
				if flat.source_type_shape(container_type).has(.map_type) {
					_, value_type := split_map_type(container_type)
					return value_type
				}
			}
		}
		.array_literal {
			elem_type_name := e.array_literal_elem_type_name(node)
			if elem_type_name != 0 {
				return flat.source_type_composition_one(.array, elem_type_name)
			}
		}
		else {}
	}
	return 0
}

fn (e &Eval) dereferenced_type_name(type_name_id u32) u32 {
	mut name := type_name_id
	mut seen := map[u32]bool{}
	for name != 0 && name !in seen {
		seen[name] = true
		if flat.source_type_shape(name).has(.pointer) {
			return flat.source_type_syntax(name).raw_base()
		}
		if alias := e.type_alias_info_in_module(name, e.current_module_name()) {
			name = e.qualify_declared_type_name(alias.module_name, alias.file_name, alias.target)
		} else {
			break
		}
	}
	return 0
}

fn (e &Eval) infer_call_return_type_name(callee_id flat.NodeId, allow_locals bool) u32 {
	callee := e.node(callee_id)
	if callee.kind == .ident {
		if allow_locals {
			scope_start := if e.call_stack.len > 0 {
				e.call_stack[e.call_stack.len - 1].scope_idx
			} else {
				0
			}
			for i := e.scopes.len - 1; i >= 0 && i >= scope_start; i-- {
				if value := e.scopes[i].vars[callee.value_text()] {
					if value is FnValue {
						return e.qualify_declared_type_name(value.module_name, value.file_name, e.node(value.node).typ)
					}
					return u32(0)
				}
			}
		}
		if target := e.function_def(e.unqualified_call_module(callee.value_text()), callee.value_text()) {
			return e.qualify_declared_type_name(target.module_name, target.file_name, e.node(target.node).typ)
		}
	}
	if callee.kind == .selector && callee.children_count > 0 {
		receiver_id := e.child(callee, 0)
		receiver := e.node(receiver_id)
		if type_name_source_id := e.type_value_name_from_expr(receiver_id) {
			static_name := flat.encode_static_type_method_name(flat.source_type_name(flat.source_type_syntax(type_name_source_id).unqualified()),
				callee.value_text())
			module_name := e.type_value_module_name(TypeValue{ name: type_name_source_id })
			if target := e.function_def(module_name, static_name) {
				return e.qualify_declared_type_name(target.module_name, target.file_name, e.node(target.node).typ)
			}
		}
		if receiver.kind == .ident && (!allow_locals || !e.lookup_var(receiver.value_text()).found) {
			module_name := e.resolve_module_name(receiver.value_text())
			if target := e.function_def(module_name, callee.value_text()) {
				return e.qualify_declared_type_name(target.module_name, target.file_name, e.node(target.node).typ)
			}
		}
		mut receiver_type := if !allow_locals && receiver.kind == .ident {
			module_name := e.current_module_name()
			e.global_types[module_name][receiver.value_text()] or { u32(0) }
		} else if !allow_locals && receiver.kind == .call && receiver.children_count > 0 {
			e.infer_call_return_type_name(e.child(receiver, 0), false)
		} else if e.comptime_mode {
			e.infer_sizeof_operand_type_name(receiver_id, [], false)
		} else {
			e.infer_expr_type_name(receiver_id)
		}
		mut seen := map[u32]bool{}
		for receiver_type != 0 && receiver_type !in seen {
			seen[receiver_type] = true
			if target := e.resolve_method_target(eval_pointer_base_type_id(receiver_type), callee.value_text()) {
				return e.qualify_declared_type_name(target.module_name, target.file_name, e.node(target.node).typ)
			}
			if alias := e.type_alias_info_in_module(receiver_type, e.current_module_name()) {
				receiver_type = e.qualify_declared_type_name(alias.module_name, alias.file_name, eval_pointer_base_type_id(alias.target))
			} else {
				break
			}
		}
	}
	if callee.kind == .fn_literal {
		return e.qualify_nested_type_name(e.current_module_name(), callee.typ)
	}
	return u32(0)
}

fn (e &Eval) array_literal_elem_type_name(node &flat.Node) u32 {
	if node.typ != 0 {
		return array_elem_type_name_from_type(node.typ)
	}
	if node.source_value_id() != 0 {
		return array_elem_type_name_from_type(node.source_value_id())
	}
	if node.children_count > 0 {
		return e.infer_expr_type_name(e.child(node, 0))
	}
	return u32(0)
}

fn array_elem_type_name_from_type(type_name_id u32) u32 {
	if flat.source_type_shape(type_name_id).has(.array_type) {
		return flat.source_type_syntax(type_name_id).raw_base()
	}
	if is_fixed_array_type_name(type_name_id) {
		return fixed_array_elem_type_name(type_name_id)
	}
	return u32(0)
}

fn (mut e Eval) update_target(id flat.NodeId, value Value) ! {
	signal := e.update_target_flow(id, value)!
	if signal.kind != .normal {
		return error('v.eval: unexpected `${signal.kind}` escaped assignment target')
	}
}

fn (mut e Eval) update_target_flow(id flat.NodeId, value Value) !FlowSignal {
	return e.assign_target_flow(id, value, false)
}

fn (mut e Eval) update_resolved_lvalue_flow(id flat.NodeId, value Value) !FlowSignal {
	resolved := e.resolve_lvalue_flow(id)!
	if resolved.signal.kind != .normal {
		return resolved.signal
	}
	return e.write_resolved_lvalue_flow(resolved, value)
}

fn (mut e Eval) update_resolved_lvalue_with_op_flow(id flat.NodeId, op flat.Op, rhs Value) !FlowSignal {
	resolved := e.resolve_lvalue_flow(id)!
	if resolved.signal.kind != .normal {
		return resolved.signal
	}
	value := e.apply_assignment_op(op, resolved.value, rhs, e.infer_expr_type_name(id))!
	return e.write_resolved_lvalue_flow(resolved, value)
}

fn (mut e Eval) update_resolved_lvalue_postfix_flow(id flat.NodeId, op flat.Op) !FlowSignal {
	resolved := e.resolve_lvalue_flow(id)!
	if resolved.signal.kind != .normal {
		return resolved.signal
	}
	value := e.apply_postfix_op(op, resolved.value, e.infer_expr_type_name(id))!
	update_signal := e.write_resolved_lvalue_flow(resolved, value)!
	if update_signal.kind != .normal {
		return update_signal
	}
	return value_flow(resolved.value)
}

fn (mut e Eval) resolve_lvalue_flow(id flat.NodeId) !ResolvedLvalue {
	node := e.node(id)
	match node.kind {
		.paren { return e.resolve_lvalue_flow(e.child(node, 0)) }
		.prefix {
			if node.op != .mul {
				signal := e.eval_expr_flow(id)!
				return ResolvedLvalue{ signal: signal, root_id: id, value: flow_value(signal) }
			}
			if e.comptime_mode {
				return error('vmeta: pointer operations are not available at compile time')
			}
			signal := e.eval_expr_flow(e.child(node, 0))!
			if signal.kind != .normal { return ResolvedLvalue{ signal: signal } }
			reference := flow_value(signal)
			if reference !is ReferenceValue {
				return reference_error('v.eval: dereference expects a pointer')
			}
			return ResolvedLvalue{
				root_id:   id
				value:     e.reference_read(reference)!
				indirect:  true
				reference: reference
			}
		}
		.selector {
			mut base := e.resolve_lvalue_flow(e.child(node, 0))!
			if base.signal.kind != .normal {
				return base
			}
			e.dereference_lvalue(mut base)!
			value := e.eval_selector_value(base.value, node.value)!
			base.steps << LvalueStep{
				kind:       .selector
				container:  base.value
				index:      void_value()
				field_name: node.value
			}
			base.value = value
			return base
		}
		.index {
			if node.value == 'range' {
				signal := e.eval_index_flow(id, node)!
				return ResolvedLvalue{ signal: signal, root_id: id, value: flow_value(signal) }
			}
			mut base := e.resolve_lvalue_flow(e.child(node, 0))!
			if base.signal.kind != .normal {
				return base
			}
			index_signal := if base.value is MapValue {
				e.eval_expr_flow_expected(e.child(node, 1), base.value.key_type_name)!
			} else {
				e.eval_expr_flow(e.child(node, 1))!
			}
			if index_signal.kind != .normal {
				return ResolvedLvalue{
					signal: index_signal
				}
			}
			index := flow_value(index_signal)
			if base.value is ReferenceValue {
				reference := e.reference_offset(base.value, e.value_as_int(index)!)!
				return ResolvedLvalue{ root_id: id, value: e.reference_read(reference)!, indirect: true, reference: reference }
			}
			missing := base.value is MapValue && !e.map_contains_key(base.value, index)
			value := e.index_value(base.value, index)!
			base.steps << LvalueStep{
				kind:              .index
				container:         base.value
				index:             index
				missing_map_entry: missing
			}
			base.value = value
			return base
		}
		else {
			signal := e.eval_expr_flow(id)!
			if signal.kind != .normal {
				return ResolvedLvalue{
					signal: signal
				}
			}
			return ResolvedLvalue{
				root_id: id
				value:   flow_value(signal)
			}
		}
	}
}

fn (mut e Eval) write_resolved_lvalue_flow(resolved ResolvedLvalue, value Value) !FlowSignal {
	// An address of a missing map entry intentionally refers to a temporary value.
	// Assignment must instead insert it through the normal container reconstruction.
	if resolved.indirect && !resolved.steps.any(it.missing_map_entry) {
		reference := e.reference_from_resolved(resolved, e.runtime_type_id(resolved.value))!
		e.reference_write(reference, value)!
		return normal_flow()
	}
	if !resolved.indirect && !e.comptime_mode && resolved.steps.len > 0 {
		root := e.node(resolved.root_id)
		if root.kind == .ident {
			mut native_path := true
			for step in resolved.steps {
				if (step.kind == .selector && step.container is StructValue)
					|| (step.kind == .index && step.container is ArrayValue && step.container.is_fixed) {
					continue
				}
				native_path = false
				break
			}
			if native_path {
				if binding := e.allocated_variable_reference(root.value_text()) {
					// Preserve native field paths instead of serializing the complete
					// mut parameter. Dynamic containers keep their normal reconstruction.
					target := ResolvedLvalue{ ...resolved, indirect: true, reference: binding }
					reference := e.reference_from_resolved(target, e.runtime_type_id(resolved.value))!
					e.reference_write(reference, value)!
					return normal_flow()
				}
			}
		}
	}
	mut new_value := value
	for i := resolved.steps.len - 1; i >= 0; i-- {
		step := resolved.steps[i]
		match step.kind {
			.index {
				new_value = e.set_index_value(step.container, step.index, new_value)!
				if step.container is MapValue
					|| (step.container is ArrayValue && !step.container.is_fixed) {
					if !resolved.steps[..i].any(it.missing_map_entry) { return normal_flow() }
				}
			}
			.selector {
				new_value = e.set_selector_value(step.container, step.field_name, new_value)!
			}
			else {}
		}
	}
	if resolved.indirect {
		e.reference_write(resolved.reference, new_value)!
		return normal_flow()
	}
	return e.update_target_flow(resolved.root_id, new_value)
}

fn (mut e Eval) set_index_value(container Value, index Value, value Value) !Value {
	match container {
		ArrayValue {
			mut arr := container
			idx := e.checked_index_value(index)!
			if idx < 0 || idx >= arr.array_len() {
				return error('v.eval: array index out of bounds')
			}
			if arr.packed_type != 0 {
				e.packed_set(mut arr, idx, value)!
				return arr
			}
			if arr.has_native_data {
				e.reference_write(e.reference_offset(arr.native_data, idx)!,
					e.adapt_value_to_type_name(value, arr.elem_type_name))!
				return arr
			}
			// Index writes target the existing allocation shared by array headers and slices.
			unsafe { arr.values[idx] = e.adapt_value_to_type_name(value, arr.elem_type_name) }
			if !isnil(arr.storage.cell) { e.refresh_managed_memory_strings(arr.storage.cell)! }
			return arr
		}
		MapValue {
			return e.map_set_value(container, index, value)
		}
		else {
			return error('v.eval: indexed assignment expects array or map')
		}
	}
}

fn (mut e Eval) set_selector_value(container Value, field_name string, value Value) !Value {
	match container {
		ArrayValue { return e.set_array_header_field(container, field_name, value) }
		StructValue {
			mut st := StructValue{
				...container
				fields: container.fields.clone()
			}
			st.fields[field_name] = e.adapt_value_to_type_name(value, e.struct_field_type_name(container,
				field_name))
			return st
		}
		SumValue {
			mut sv := container
			sv.payload = new_value_reference(e.set_selector_value(sv.payload, field_name, value)!)
			return sv
		}
		InterfaceValue {
			mut iv := container
			iv.payload = new_value_reference(e.set_selector_value(iv.payload, field_name, value)!)
			return iv
		}
		else {
			return error('v.eval: selector assignment expects struct, got `${e.runtime_type_name(container)}`')
		}
	}
}

// left_shift_is_array_append reports whether a `<<` node is an array append
// rather than a bit shift. Both share the operator, so the type of the left
// operand decides, as it does in cgen. An unknown type keeps the append
// interpretation, which was the only one before.
fn (e &Eval) left_shift_is_array_append(node &flat.Node) bool {
	if node.children_count < 2 {
		return true
	}
	type_name := e.comptime_unaliased_type(e.infer_expr_type_name(e.child(node, 0)))
	if type_name == 0 {
		return true
	}
	return flat.source_type_shape(type_name).has(.array_type)
		|| is_fixed_array_type_name(type_name)
}

fn (mut e Eval) exec_array_append(node &flat.Node) !FlowSignal {
	lhs_id := e.child(node, 0)
	rhs_id := e.child(node, 1)
	resolved := e.resolve_lvalue_flow(lhs_id)!
	if resolved.signal.kind != .normal {
		return resolved.signal
	}
	current := resolved.value
	if current !is ArrayValue {
		return error('v.eval: `<<` is only supported for arrays')
	}
	mut arr := current as ArrayValue
	rhs_type_name := e.infer_expr_type_name(rhs_id)
	rhs_expected_type := if rhs_type_name != 0
		&& e.array_type_spreads_into_elem(rhs_type_name, arr.elem_type_name) {
		rhs_type_name
	} else {
		arr.elem_type_name
	}
	rhs_signal := e.eval_expr_flow_expected(rhs_id, rhs_expected_type)!
	if rhs_signal.kind != .normal {
		return rhs_signal
	}
	rhs := flow_value(rhs_signal)
	if rhs is ArrayValue && e.array_append_rhs_spreads(rhs_id, rhs, arr.elem_type_name) {
		arr = e.append_array_values(arr, e.array_values(rhs)!)!
	} else {
		arr = e.append_array_values(arr, [rhs])!
	}
	return e.write_resolved_lvalue_flow(resolved, arr)
}

fn (e &Eval) array_append_rhs_spreads(rhs_id flat.NodeId, rhs ArrayValue, elem_type_name_id u32) bool {
	rhs_type_name := e.infer_expr_type_name(rhs_id)
	if rhs_type_name != 0 {
		return e.array_type_spreads_into_elem(rhs_type_name, elem_type_name_id)
	}
	return rhs.elem_type_name != 0 && e.type_name_matches(rhs.elem_type_name, elem_type_name_id)
}

fn (e &Eval) array_type_spreads_into_elem(array_type_name_id u32, elem_type_name_id u32) bool {
	rhs_elem_type_name := array_elem_type_name_from_type(array_type_name_id)
	return rhs_elem_type_name != 0 && e.type_name_matches(rhs_elem_type_name, elem_type_name_id)
}

fn (mut e Eval) exec_if(node &flat.Node) !FlowSignal {
	if node.children_count < 2 {
		return normal_flow()
	}
	cond_id := e.child(node, 0)
	cond_is_guard := e.node(cond_id).kind == .decl_assign
	if cond_is_guard {
		e.open_scope()
	}
	cond_signal := e.eval_condition_flow(cond_id)!
	if cond_signal.kind != .normal {
		if cond_is_guard {
			e.close_scope_for_flow(cond_signal)!
		}
		return cond_signal
	}
	if e.value_as_bool(flow_value(cond_signal))! {
		mut smartcast_scope := false
		if !cond_is_guard {
			if binding := e.smartcast_binding_from_condition(cond_id) {
				e.open_scope()
				e.declare_smartcast_binding(binding)
				smartcast_scope = true
			}
		}
		signal := e.exec_stmt(e.child(node, 1))!
		if smartcast_scope {
			e.close_scope_for_flow(signal)!
		}
		if cond_is_guard {
			e.close_scope_for_flow(signal)!
		}
		return signal
	}
	if cond_is_guard {
		e.close_scope()!
	}
	if node.children_count > 2 {
		return e.exec_stmt(e.child(node, 2))
	}
	return normal_flow()
}

fn (mut e Eval) smartcast_binding_from_condition(cond_id flat.NodeId) ?SmartcastBinding {
	if int(cond_id) < 0 {
		return none
	}
	node := e.node(cond_id)
	if node.kind == .paren {
		return e.smartcast_binding_from_condition(e.child(node, 0))
	}
	if node.kind == .infix && node.op == .logical_and {
		return e.smartcast_binding_from_condition(e.child(node, 0))
	}
	if node.kind != .is_expr || node.children_count == 0 {
		return none
	}
	left_id := e.child(node, 0)
	left := e.node(left_id)
	if left.kind != .ident {
		return none
	}
	found := e.lookup_var(left.value)
	if !found.found {
		return none
	}
	if value := e.smartcast_value(found.value, node.source_value_id()) {
		return SmartcastBinding{
			name:      left.value
			value:     value
			type_name: e.resolve_declared_source_type(node.source_value_id())
		}
	}
	return none
}

fn (e &Eval) smartcast_value(value Value, target_type_id u32) ?Value {
	resolved_target := e.resolve_as_target_type(target_type_id)
	if value is InterfaceValue {
		if e.is_interface_type_name(resolved_target) {
			if e.runtime_type_matches_target(value.type_name, resolved_target)
				|| e.type_id_implements_interface(value.concrete_type, resolved_target) {
				return InterfaceValue{
					type_name:     resolved_target
					concrete_type: value.concrete_type
					payload:       value.payload
				}
			}
			return none
		}
		if e.interface_concrete_matches_target(value, target_type_id) {
			return *value.payload
		}
		return none
	}
	if value is SumValue {
		mut current := Value(value)
		for current is SumValue {
			sum := current as SumValue
			if e.runtime_type_matches_target(sum.type_name, resolved_target) {
				return current
			}
			if sum.variant_name != 0 && e.sum_direct_variant_matches(sum, target_type_id, resolved_target) {
				return *sum.payload
			}
			payload := *sum.payload
			if payload is SumValue && e.sum_should_recurse_into_payload(sum, payload, target_type_id)
				&& e.value_matches_type_name(payload, target_type_id) {
				current = payload
				continue
			}
			if sum.variant_name != 0
				&& e.sum_type_has_direct_variant_nominal(sum.type_name, e.resolve_declared_source_type(target_type_id)) {
				return none
			}
			if sum.variant_name != 0 && e.sum_type_has_direct_variant_nominal(sum.type_name, sum.variant_name) {
				return none
			}
			if e.sum_variant_matches_target(sum, target_type_id) {
				current = payload
				continue
			}
			return none
		}
		if e.value_matches_type_name(current, target_type_id) {
			return current
		}
	}
	return none
}

fn (mut e Eval) eval_condition(id flat.NodeId) !bool {
	signal := e.eval_condition_flow(id)!
	return e.value_as_bool(flow_value(signal))
}

fn (mut e Eval) eval_condition_flow(id flat.NodeId) !FlowSignal {
	node := e.node(id)
	if node.kind == .decl_assign {
		rhs_id := e.child(node, 1)
		rhs_node := e.node(rhs_id)
		mut ok := false
		mut bind_value := Value(void_value())
		mut bind_type := u32(0)
		if rhs_node.kind == .index && rhs_node.value != 'range' && rhs_node.children_count > 1 {
			container_signal := e.eval_expr_flow(e.child(rhs_node, 0))!
			if container_signal.kind != .normal {
				return container_signal
			}
			container := flow_value(container_signal)
			index_signal := if container is MapValue {
				e.eval_expr_flow_expected(e.child(rhs_node, 1), container.key_type_name)!
			} else {
				e.eval_expr_flow(e.child(rhs_node, 1))!
			}
			if index_signal.kind != .normal {
				return index_signal
			}
			if container is MapValue {
				value, found := e.map_lookup(container, flow_value(index_signal))
				ok = found
				bind_value = value
				bind_type = container.value_type_name
			} else {
				value := e.index_value(container, flow_value(index_signal))!
				ok = e.value_is_truthy(value)
				bind_value = e.unwrap_option_like(value)
				bind_type = e.guard_binding_type_name(rhs_id, value)
			}
		} else {
			rhs_signal := e.eval_expr_flow(rhs_id)!
			if rhs_signal.kind != .normal {
				return rhs_signal
			}
			value := flow_value(rhs_signal)
			ok = e.value_is_truthy(value)
			bind_value = e.unwrap_option_like(value)
			bind_type = e.guard_binding_type_name(rhs_id, value)
		}
		if ok {
			e.assign_target_typed(e.child(node, 0), bind_value, true, bind_type)!
		}
		return value_flow(Value(ok))
	}
	signal := e.eval_expr_flow(id)!
	if signal.kind != .normal {
		return signal
	}
	return value_flow(Value(e.value_as_bool(flow_value(signal))!))
}

fn (e &Eval) guard_binding_type_name(rhs_id flat.NodeId, value Value) u32 {
	name := eval_pointer_base_type_id(e.infer_expr_type_name(rhs_id))
	if flat.source_type_shape(name).has(.optional) {
		return flat.source_type_syntax(name).raw_base()
	}
	if name != 0 { return name }
	return e.runtime_type_id(e.unwrap_option_like(value))
}

fn (e &Eval) unwrap_option_like(value Value) Value {
	if value is StructValue {
		if (!e.comptime_mode || value.wrapper != .none) && 'data' in value.fields {
			return value.fields['data'] or { void_value() }
		}
	}
	return value
}

fn (e &Eval) value_is_truthy(value Value) bool {
	match value {
		bool {
			return value
		}
		VoidValue {
			return false
		}
		StructValue {
			if e.comptime_mode && value.wrapper == .none {
				return true
			}
			state := value.fields['state'] or { void_value() }
			if state is i64 {
				return state == 0
			}
			is_error := value.fields['is_error'] or { void_value() }
			if is_error is bool {
				return !is_error
			}
			return true
		}
		else {
			return true
		}
	}
}

fn (mut e Eval) exec_for(node &flat.Node, loop_label string) !FlowSignal {
	if node.children_count < 3 {
		return normal_flow()
	}
	init_id := e.child(node, 0)
	cond_id := e.child(node, 1)
	post_id := e.child(node, 2)
	e.open_scope()
	if int(init_id) >= 0 && e.node(init_id).kind != .empty {
		init_signal := e.exec_stmt(init_id)!
		if init_signal.kind != .normal {
			e.close_scope_for_flow(init_signal)!
			return init_signal
		}
	}
	body := e.children(node)
	for {
		if int(cond_id) >= 0 && e.node(cond_id).kind != .empty {
			cond_signal := e.eval_condition_flow(cond_id)!
			if cond_signal.kind != .normal {
				e.close_scope_for_flow(cond_signal)!
				return cond_signal
			}
			if !e.value_as_bool(flow_value(cond_signal))! {
				break
			}
		}
		e.open_scope()
		signal := e.exec_stmts(body[3..])!
		e.close_scope_for_flow(signal)!
		if signal.kind == .break_ {
			if e.flow_targets_loop(signal, loop_label) {
				e.close_scope()!
				return normal_flow()
			}
			e.close_scope()!
			return signal
		}
		if signal.kind == .continue_ {
			if !e.flow_targets_loop(signal, loop_label) {
				e.close_scope()!
				return signal
			}
		}
		if signal.kind in [.return_, .goto_] {
			e.close_scope_for_flow(signal)!
			return signal
		}
		if int(post_id) >= 0 && e.node(post_id).kind != .empty {
			post_signal := e.exec_stmt(post_id)!
			if post_signal.kind != .normal {
				e.close_scope_for_flow(post_signal)!
				return post_signal
			}
		}
	}
	e.close_scope()!
	return normal_flow()
}

fn (mut e Eval) exec_for_in(node &flat.Node, loop_label string) !FlowSignal {
	header_count := if node.value.int() > 0 { node.value.int() } else { 3 }
	key_id := e.child(node, 0)
	val_id := e.child(node, 1)
	container_id := e.child(node, 2)
	is_mut_loop := node.op == .amp
	mut source := IterationSource{}
	if header_count == 4 {
		signal := e.eval_expr_flow(container_id)!
		source = IterationSource{ signal: signal, value: flow_value(signal) }
	} else {
		source = e.iteration_source(container_id)!
	}
	if source.signal.kind != .normal { return source.signal }
	container := source.value
	body := e.children(node)[header_count..]
	if header_count == 4 {
		start := e.value_as_int(container)!
		end_id := e.child(node, 3)
		end_signal := e.eval_expr_flow(end_id)!
		if end_signal.kind != .normal {
			return end_signal
		}
		mut end := e.value_as_int(flow_value(end_signal))!
		live_end := e.is_stable_expr_for_reuse(end_id)
		for i := start; true; i++ {
			if i != start && live_end {
				current_end := e.eval_expr_flow(end_id)!
				if current_end.kind != .normal { return current_end }
				end = e.value_as_int(flow_value(current_end))!
			}
			if i >= end { break }
			e.open_scope()
			e.assign_loop_vars(key_id, val_id, Value(i), void_value(), false,
				e.infer_expr_type_name(container_id), u32(0))
			signal := e.exec_stmts(body)!
			e.close_scope_for_flow(signal)!
			if signal.kind == .break_ {
				if e.flow_targets_loop(signal, loop_label) {
					return normal_flow()
				}
				return signal
			}
			if signal.kind == .continue_ {
				if e.flow_targets_loop(signal, loop_label) {
					continue
				}
				return signal
			}
			if signal.kind in [.return_, .goto_] {
				return signal
			}
		}
		return normal_flow()
	}
	match container {
		RangeValue {
			mut last := if container.inclusive { container.end + 1 } else { container.end }
			range_node := e.node(container_id)
			end_id := if range_node.kind == .range {
				e.child(range_node, 1)
			} else {
				flat.empty_node
			}
			live_end := e.is_stable_expr_for_reuse(end_id)
			for i := container.start; true; i++ {
				if i != container.start && live_end {
					current_end := e.eval_expr_flow(end_id)!
					if current_end.kind != .normal { return current_end }
					last = e.value_as_int(flow_value(current_end))! + if container.inclusive {
						1
					} else {
						0
					}
				}
				if i >= last { break }
				e.open_scope()
				e.assign_loop_vars(key_id, val_id, Value(i), void_value(), false,
					if container.elem_type_name != 0 {
						container.elem_type_name
					} else {
						flat.source_type_int
					}, u32(0))
				signal := e.exec_stmts(body)!
				e.close_scope_for_flow(signal)!
				if signal.kind == .break_ {
					if e.flow_targets_loop(signal, loop_label) {
						return normal_flow()
					}
					return signal
				}
				if signal.kind == .continue_ {
					if e.flow_targets_loop(signal, loop_label) {
						continue
					}
					return signal
				}
				if signal.kind in [.return_, .goto_] {
					return signal
				}
			}
		}
		ArrayValue {
			mut arr := container
			for i := 0; true; i++ {
				if i > 0 {
					current := e.iteration_source_value(source)!
					if current.kind != .normal { return current }
					arr = flow_value(current) as ArrayValue
				}
				if i >= arr.array_len() { break }
				item := e.array_element_value(arr, i)!
				reference := if is_mut_loop {
					e.iteration_element_reference(source, arr, i)!
				} else {
					ReferenceValue{}
				}
				e.open_scope()
				e.assign_loop_vars(key_id, val_id, Value(i64(i)), item, true,
					flat.source_type_int, arr.elem_type_name)
				if is_mut_loop { e.bind_iteration_reference(key_id, val_id, reference) }
				signal := e.exec_stmts(body)!
				e.close_scope_for_flow(signal)!
				if signal.kind == .break_ {
					if e.flow_targets_loop(signal, loop_label) {
						return normal_flow()
					}
					return signal
				}
				if signal.kind == .continue_ {
					if e.flow_targets_loop(signal, loop_label) {
						continue
					}
					return signal
				}
				if signal.kind in [.return_, .goto_] {
					return signal
				}
			}
		}
		MapValue {
			mut m := container
			use_snapshot := e.iteration_map_needs_snapshot(body, container_id)
			snapshot := if use_snapshot { e.iteration_map_snapshot(m)! } else { m }
			for i := 0; true; i++ {
				if i > 0 && (!use_snapshot || is_mut_loop) {
					current := e.iteration_source_value(source)!
					if current.kind != .normal { return current }
					m = flow_value(current) as MapValue
				}
				entries := if use_snapshot {
					snapshot.map_storage().entries
				} else {
					m.map_storage().entries
				}
				if i >= entries.len { break }
				entry := entries[i]
				mut reference := ReferenceValue{}
				mut item := map_entry_value(entry)
				if is_mut_loop {
					reference = if !use_snapshot || e.map_contains_key(m, entry.key) {
						e.container_element_reference(m, entry.key)!
					} else {
						e.container_element_reference(snapshot, entry.key)!
					}
					item = e.reference_read(reference)!
				}
				e.open_scope()
				e.assign_loop_vars(key_id, val_id, entry.key, item, true,
					m.key_type_name, m.value_type_name)
				if is_mut_loop { e.bind_iteration_reference(key_id, val_id, reference) }
				signal := e.exec_stmts(body)!
				e.close_scope_for_flow(signal)!
				if signal.kind == .break_ {
					if e.flow_targets_loop(signal, loop_label) {
						return normal_flow()
					}
					return signal
				}
				if signal.kind == .continue_ {
					if e.flow_targets_loop(signal, loop_label) {
						continue
					}
					return signal
				}
				if signal.kind in [.return_, .goto_] {
					return signal
				}
			}
		}
		string {
			mut text := container
			for i := 0; true; i++ {
				if i > 0 {
					current := e.iteration_source_value(source)!
					if current.kind != .normal { return current }
					text = flow_value(current) as string
				}
				if i >= text.len { break }
				ch := text[i]
				e.open_scope()
				e.assign_loop_vars(key_id, val_id, Value(i64(i)), Value(i64(ch)), true,
					flat.source_type_int, flat.source_type_u8)
				signal := e.exec_stmts(body)!
				e.close_scope_for_flow(signal)!
				if signal.kind == .break_ {
					if e.flow_targets_loop(signal, loop_label) {
						return normal_flow()
					}
					return signal
				}
				if signal.kind == .continue_ {
					if e.flow_targets_loop(signal, loop_label) {
						continue
					}
					return signal
				}
				if signal.kind in [.return_, .goto_] {
					return signal
				}
			}
		}
		else {
			return error('v.eval: unsupported for-in iterable `${e.runtime_type_name(container)}`')
		}
	}

	return normal_flow()
}

fn (e &Eval) flow_targets_loop(signal FlowSignal, loop_label string) bool {
	return signal.label.len == 0 || signal.label == loop_label
}

fn (mut e Eval) assign_loop_vars(key_id flat.NodeId, val_id flat.NodeId, key Value, value Value, has_value bool, key_type u32, value_type u32) {
	if int(val_id) >= 0 && e.node(val_id).kind != .empty {
		e.assign_target_typed(key_id, key, true, key_type) or {}
		e.assign_target_typed(val_id, value, true, value_type) or {}
	} else if has_value {
		e.assign_target_typed(key_id, value, true, value_type) or {}
	} else {
		e.assign_target_typed(key_id, key, true, key_type) or {}
	}
}

fn (mut e Eval) eval_expr(id flat.NodeId) !Value {
	e.comptime_step()!
	if int(id) < 0 {
		return void_value()
	}
	node := e.node(id)
	match node.kind {
		.empty {
			return void_value()
		}
		.int_literal {
			return Value(comptime_integer_literal(node.value)!)
		}
		.float_literal {
			return Value(strconv.atof64(clean_number_literal(node.value), allow_overflow: true) or {
				0.0
			})
		}
		.bool_literal {
			return Value(node.value == 'true')
		}
		.char_literal {
			if e.comptime_mode || !node.value.starts_with('c:') {
				return Value(e.comptime_char_literal(node.value)!)
			}
			return Value(e.char_literal_value(node.value))
		}
		.string_literal {
			return Value(if e.comptime_mode {
				node.value
			} else {
				e.runtime_string_literal(node.value)
			})
		}
		.string_interp {
			return flow_value(e.eval_string_interp_flow(node)!)
		}
		.ident {
			return e.eval_ident(node.value_text())
		}
		.enum_val {
			return e.lookup_const(e.current_module_name(), node.value) or {
				if e.comptime_mode {
					return error('vmeta: cannot resolve enum member `${node.value}` without a type')
				}
				Value(i64(0))
			}
		}
		.paren {
			return e.eval_expr(e.child(node, 0))
		}
		.prefix {
			return e.eval_prefix(node)
		}
		.postfix {
			return e.eval_postfix(node)
		}
		.infix {
			if node.op == .logical_and {
				left := e.eval_expr(e.child(node, 0))!
				if !e.value_as_bool(left)! {
					return Value(false)
				}
				return Value(e.value_as_bool(e.eval_expr(e.child(node, 1))!)!)
			}
			if node.op == .logical_or {
				left := e.eval_expr(e.child(node, 0))!
				if e.value_as_bool(left)! {
					return Value(true)
				}
				return Value(e.value_as_bool(e.eval_expr(e.child(node, 1))!)!)
			}
			if e.is_enum_shorthand_expr(e.child(node, 0)) {
				// A shorthand has no side effects; resolve its type from the other value.
				right := e.eval_expr(e.child(node, 1))!
				expected_type := if right is EnumValue { right.type_name } else { u32(0) }
				left := e.eval_expr_expected(e.child(node, 0), expected_type)!
				return e.comptime_infix(node, left, right)
			}
			left := e.eval_expr(e.child(node, 0))!
			expected_type := if left is EnumValue { left.type_name } else { u32(0) }
			right := e.eval_expr_expected(e.child(node, 1), expected_type)!
			return e.comptime_infix(node, left, right)
		}
		.call {
			return flow_value(e.eval_call_flow(id, node)!)
		}
		.selector {
			return e.eval_selector(node)
		}
		.index {
			return e.eval_index(id, node)
		}
		.if_expr {
			return e.eval_if_value(node)
		}
		.block {
			return e.eval_block_value(node)
		}
		.array_literal {
			mut values := []Value{}
			elem_type_name := e.array_literal_elem_type_name(node)
			for child_id in e.children(node) {
				values << e.adapt_value_to_type_name(e.eval_expr_expected(child_id, elem_type_name)!,
					elem_type_name)
			}
			return ArrayValue{
				elem_type_name: elem_type_name
				values:         values
			}
		}
		.array_init {
			return e.eval_array_init(node)
		}
		.map_init {
			return flow_value(e.eval_map_init_flow(node)!)
		}
		.struct_init {
			return e.eval_struct_init(node)
		}
		.assoc {
			return e.eval_assoc(node)
		}
		.range {
			return RangeValue{
				start:          e.value_as_int(e.eval_expr(e.child(node, 0))!)!
				end:            e.value_as_int(e.eval_expr(e.child(node, 1))!)!
				elem_type_name: e.infer_expr_type_name(e.child(node, 0))
			}
		}
		.cast_expr {
			if result := e.wide_literal(node) { return result }
			value := e.eval_expr(e.child(node, 0))!
			return e.comptime_cast(value, node.source_value_id(), e.infer_expr_type_name(e.child(node, 0)))
		}
		.as_expr {
			child_id := e.child(node, 0)
			value := e.eval_expr(child_id)!
			return e.eval_as_cast(value, node.source_value_id(), e.infer_expr_type_name(child_id),
				e.smartcast_origin_sum_type(child_id))
		}
		.is_expr {
			child_id := e.child(node, 0)
			value := e.eval_expr(child_id)!
			return Value(e.eval_is_expr(value, node.source_value_id(), e.infer_expr_type_name(child_id),
				e.smartcast_origin_sum_type(child_id)))
		}
		.in_expr {
			return flow_value(e.eval_in_expr_flow(node)!)
		}
		.or_expr {
			return e.eval_or_expr(node)
		}
		.match_stmt {
			return e.eval_match_value(node)
		}
		.none_expr {
			return void_value()
		}
		.nil_literal {
			return if e.comptime_mode {
				void_value()
			} else {
				Value(ReferenceValue{ type_name: flat.source_type_voidptr })
			}
		}
		.sizeof_expr {
			if e.comptime_mode {
				mut typ := if node.children_count > 0 {
					e.infer_sizeof_operand_type_name(e.child(node, 0), [], false)
				} else {
					node.source_value_id()
				}
				if node.children_count == 0 {
					if declared := e.comptime_value_type_query(node.value_text()) {
						typ = declared
					} else if e.call_stack.len > 0 && e.call_stack[e.call_stack.len - 1].fn_name == '<comptime>'
						&& node.value_text().all_before('.') in e.comptime_runtime_bindings {
						return error('vmeta: static type of runtime binding `${node.value_text()}` is unavailable')
					} else if declared := e.sizeof_const_type_name(node.value_text(), []) {
						typ = declared
					}
				}
				return Value(e.comptime_sizeof(typ)!)
			}
			if node.children_count > 0 {
				return Value(e.sizeof_type_name(e.infer_sizeof_operand_type_name(e.child(node,
					0), [], false)))
			}
			if typ_source_id := e.lookup_var_type(node.value_text()) {
				return Value(e.sizeof_type_name(typ_source_id))
			}
			if typ_source_id := e.sizeof_const_type_name(node.value_text(), []) {
				return Value(e.sizeof_type_name(typ_source_id))
			}
			return Value(e.sizeof_type_name(node.source_value_id()))
		}
		.typeof_expr {
			inferred := if node.children_count == 0 {
				typ := node.source_value_id()
				// An anonymous return belongs to its declaration, even when the
				// caller publishes the result as an alias in another module.
				if typ in e.a.synthesized_anon_struct_types {
					e.comptime_bound_type(e.qualify_type_name(e.current_module_name(), typ))
				} else {
					e.comptime_bound_type(typ)
				}
			} else {
				e.infer_expr_type_name(e.child(node, 0))
			}
			if inferred != 0 { return TypeValue{ name: inferred, from_typeof: true } }
			value := e.eval_expr(e.child(node, 0))!
			return TypeValue{
				from_typeof: true
				name:        e.runtime_type_id(value)
			}
		}
		.defer_result {
			return error('`$res()` is not supported by the V3 eval backend')
		}
		.fn_literal {
			return Value(e.eval_fn_literal(id, node)!)
		}
		else {
			return error('v.eval: unsupported expression `${node.kind}` in `${e.current_function_label()}`')
		}
	}
}

fn (mut e Eval) eval_fn_literal(id flat.NodeId, node &flat.Node) !FnValue {
	mut captures := map[string]Value{}
	mut capture_types := flat.TypeTextBindings{}
	for child_id in e.children(node) {
		child := e.node(child_id)
		if child.kind != .ident {
			break
		}
		found := e.read_var(child.value)!
		if !found.found {
			return error('v.eval: unknown captured variable `${child.value}`')
		}
		captures[child.value] = found.value
		if typ_source_id := e.lookup_var_type(child.value) {
			capture_types.set_id(child.value, typ_source_id)
		}
	}
	return FnValue{
		node:          id
		module_name:   e.current_module_name()
		file_name:     e.current_file_name()
		captures:      captures
		capture_types: capture_types
		type_bindings: if e.call_stack.len > 0 {
			e.call_stack.last().type_bindings.clone()
		} else {
			map[u32]u32{}
		}
	}
}

fn (mut e Eval) eval_expr_flow(id flat.NodeId) !FlowSignal {
	e.comptime_step()!
	if int(id) < 0 {
		return FlowSignal{
			values: [void_value()]
		}
	}
	node := e.node(id)
	match node.kind {
		.or_expr {
			return e.eval_or_expr_flow(node)
		}
		.call {
			return e.eval_call_flow(id, node)
		}
		.index {
			return e.eval_index_flow(id, node)
		}
		.if_expr {
			return e.eval_if_value_flow(node)
		}
		.match_stmt {
			return e.eval_match_value_flow(node)
		}
		.selector {
			left_signal := e.eval_expr_flow(e.child(node, 0))!
			if left_signal.kind != .normal {
				return left_signal
			}
			return value_flow(e.eval_selector_value(flow_value(left_signal), node.value)!)
		}
		.paren {
			return e.eval_expr_flow(e.child(node, 0))
		}
		.prefix {
			if node.op in [.amp, .mul] {
				return e.eval_reference_prefix_flow(node)
			}
			value_signal := e.eval_expr_flow(e.child(node, 0))!
			if value_signal.kind != .normal {
				return value_signal
			}
			return value_flow(e.comptime_prefix(node.op, flow_value(value_signal), e.infer_expr_type_name(e.child(node, 0)))!)
		}
		.postfix {
			return e.eval_postfix_flow(node)
		}
		.infix {
			return e.eval_infix_flow(node)
		}
		.range {
			start_signal := e.eval_expr_flow(e.child(node, 0))!
			if start_signal.kind != .normal {
				return start_signal
			}
			end_signal := e.eval_expr_flow(e.child(node, 1))!
			if end_signal.kind != .normal {
				return end_signal
			}
			return value_flow(RangeValue{
				start:          e.value_as_int(flow_value(start_signal))!
				end:            e.value_as_int(flow_value(end_signal))!
				elem_type_name: e.infer_expr_type_name(e.child(node, 0))
			})
		}
		.cast_expr {
			if result := e.wide_literal(node) { return value_flow(result) }
			value_signal := e.eval_expr_flow(e.child(node, 0))!
			if value_signal.kind != .normal {
				return value_signal
			}
			return value_flow(e.comptime_cast(flow_value(value_signal), node.source_value_id(), e.infer_expr_type_name(e.child(node, 0)))!)
		}
		.as_expr {
			child_id := e.child(node, 0)
			value_signal := e.eval_expr_flow(child_id)!
			if value_signal.kind != .normal {
				return value_signal
			}
			return value_flow(e.eval_as_cast(flow_value(value_signal), node.source_value_id(),
				e.infer_expr_type_name(child_id), e.smartcast_origin_sum_type(child_id))!)
		}
		.is_expr {
			child_id := e.child(node, 0)
			value_signal := e.eval_expr_flow(child_id)!
			if value_signal.kind != .normal {
				return value_signal
			}
			return value_flow(Value(e.eval_is_expr(flow_value(value_signal), node.source_value_id(),
				e.infer_expr_type_name(child_id), e.smartcast_origin_sum_type(child_id))))
		}
		.in_expr { return e.eval_in_expr_flow(node) }
		.array_literal {
			mut values := []Value{}
			elem_type_name := e.array_literal_elem_type_name(node)
			for child_id in e.children(node) {
				child_signal := e.eval_expr_flow_expected(child_id, elem_type_name)!
				if child_signal.kind != .normal {
					return child_signal
				}
				values << e.adapt_value_to_type_name(flow_value(child_signal), elem_type_name)
			}
			return value_flow(ArrayValue{
				elem_type_name: elem_type_name
				values:         values
			})
		}
		.array_init {
			return e.eval_array_init_flow(node)
		}
		.struct_init {
			return e.eval_struct_init_flow(node)
		}
		.map_init {
			return e.eval_map_init_flow(node)
		}
		.assoc {
			return e.eval_assoc_flow(node)
		}
		.string_interp {
			return e.eval_string_interp_flow(node)
		}
		else {
			return FlowSignal{
				values: [e.eval_expr(id)!]
			}
		}
	}
}

fn (mut e Eval) eval_expr_expected(id flat.NodeId, expected_type_id u32) !Value {
	signal := e.eval_expr_flow_expected(id, expected_type_id)!
	if signal.kind != .normal {
		return flow_value(signal)
	}
	return flow_value(signal)
}

fn (mut e Eval) eval_expr_flow_expected(id flat.NodeId, expected_type_id u32) !FlowSignal {
	if int(id) >= 0 {
		node := e.node(id)
		if node.kind == .enum_val && expected_type_id != 0 {
			if err := e.enum_field_error(expected_type_id, node.value) {
				return err
			}
			if value := e.lookup_enum_value(expected_type_id, node.value) {
				return value_flow(value)
			}
		}
		if expected_type_id != 0 {
			match node.kind {
				.if_expr {
					return e.eval_if_value_flow_expected(node, expected_type_id)
				}
				.match_stmt {
					return e.eval_match_value_flow_expected(node, expected_type_id)
				}
				.block {
					return e.eval_block_value_flow_expected(node, expected_type_id)
				}
				.paren {
					return e.eval_expr_flow_expected(e.child(node, 0), expected_type_id)
				}
				else {}
			}
		}
	}
	source_type := if int(id) >= 0 { e.infer_expr_type_name(id) } else { u32(0) }
	if e.comptime_mode && int(id) >= 0 && expected_type_id != 0 {
		e.comptime_check_error_interface_conversion(source_type, expected_type_id)!
	}
	signal := e.eval_expr_flow(id)!
	if signal.kind == .normal && e.comptime_is_intrinsic_error_result(id, expected_type_id, flow_value(signal)) {
		// Direct error()/error_with_code() returns enter the error branch even
		// when the successful payload is itself IError or another interface.
		return value_flow(comptime_error_result(flow_value(signal)))
	}
	if signal.kind == .normal && expected_type_id != 0 && e.needs_source_typed_adaptation(expected_type_id) {
		return value_flow(e.adapt_value_to_type_name_from(flow_value(signal), expected_type_id, source_type))
	}
	return signal
}

fn (e &Eval) current_return_type() u32 {
	if e.call_stack.len == 0 { return 0 }
	return e.call_stack[e.call_stack.len - 1].return_type
}

fn return_child_expected_type(return_type_id u32, return_types_ids []u32, child_index int, child_count int) u32 {
	if return_types_ids.len > 0 {
		if child_count == return_types_ids.len && child_index < return_types_ids.len {
			return return_types_ids[child_index]
		}
		return 0
	}
	return if child_count == 1 { return_type_id } else { u32(0) }
}

fn (e &Eval) is_enum_shorthand_expr(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := e.node(id)
	if node.kind == .paren && node.children_count > 0 {
		return e.is_enum_shorthand_expr(e.child(node, 0))
	}
	return node.kind == .enum_val
}

fn (mut e Eval) eval_infix_flow(node &flat.Node) !FlowSignal {
	if node.op !in [.logical_and, .logical_or] && e.is_enum_shorthand_expr(e.child(node, 0)) {
		right_signal := e.eval_expr_flow(e.child(node, 1))!
		if right_signal.kind != .normal {
			return right_signal
		}
		right := flow_value(right_signal)
		expected_type := if right is EnumValue { right.type_name } else { u32(0) }
		left_signal := e.eval_expr_flow_expected(e.child(node, 0), expected_type)!
		if left_signal.kind != .normal {
			return left_signal
		}
		return value_flow(e.comptime_infix(node, flow_value(left_signal), right)!)
	}
	left_signal := e.eval_expr_flow(e.child(node, 0))!
	if left_signal.kind != .normal {
		return left_signal
	}
	left := flow_value(left_signal)
	if node.op == .logical_and {
		if !e.value_as_bool(left)! {
			return value_flow(Value(false))
		}
		mut smartcast_scope := false
		if binding := e.smartcast_binding_from_condition(e.child(node, 0)) {
			e.open_scope()
			e.declare_smartcast_binding(binding)
			smartcast_scope = true
		}
		right_signal := e.eval_expr_flow(e.child(node, 1))!
		if smartcast_scope {
			e.close_scope()!
		}
		if right_signal.kind != .normal {
			return right_signal
		}
		return value_flow(Value(e.value_as_bool(flow_value(right_signal))!))
	}
	if node.op == .logical_or {
		if e.value_as_bool(left)! {
			return value_flow(Value(true))
		}
		right_signal := e.eval_expr_flow(e.child(node, 1))!
		if right_signal.kind != .normal {
			return right_signal
		}
		return value_flow(Value(e.value_as_bool(flow_value(right_signal))!))
	}
	expected_type := if left is EnumValue { left.type_name } else { u32(0) }
	right_signal := e.eval_expr_flow_expected(e.child(node, 1), expected_type)!
	if right_signal.kind != .normal {
		return right_signal
	}
	return value_flow(e.comptime_infix(node, left, flow_value(right_signal))!)
}

fn clean_number_literal(value string) string {
	return value.replace('_', '')
}

fn (e &Eval) char_literal_value(raw string) i64 {
	mut s := raw
	if s.len >= 2 && ((s[0] == `'` && s[s.len - 1] == `'`)
		|| (s[0] == `\`` && s[s.len - 1] == `\``)) {
		s = s[1..s.len - 1]
	}
	if s.len == 0 {
		return 0
	}
	if s.len >= 2 && s[0] == `\\` {
		return match s[1] {
			`n` { i64(`\n`) }
			`t` { i64(`\t`) }
			`r` { i64(`\r`) }
			`\\` { i64(`\\`) }
			`'` { i64(`'`) }
			`"` { i64(`"`) }
			`$` { i64(`$`) }
			`0` { i64(0) }
			`a` { i64(7) }
			`b` { i64(8) }
			`f` { i64(12) }
			`v` { i64(11) }
			else { i64(s[0]) }
		}
	}
	return i64(s[0])
}

fn (mut e Eval) eval_ident(name string) !Value {
	if name == '_' {
		return void_value()
	}
	found := e.read_var(name)!
	if found.found {
		return found.value
	}
	if e.comptime_mode && e.current_return_type() == flat.source_type_meta {
		id := flat.source_type_id(name)
		bound := e.comptime_bound_type(id)
		if bound != id || is_builtin_type_name(id) {
			return TypeValue{ name: bound }
		}
	}
	// Only imports visible in this file take precedence over bare enum members
	// in the constant table. Unrelated modules must not hide local constants.
	if imported := e.file_import_alias[e.current_file_name()][name] {
		return ModuleValue{
			name: imported
		}
	}
	if value := e.lookup_const(e.current_module_name(), name) {
		return value
	}
	if err := e.deferred_const_error(e.current_module_name(), name) {
		return err
	}
	if name in e.modules || name in ['os', 'time', 'strings', 'runtime', 'sync'] {
		return ModuleValue{
			name: name
		}
	}
	if e.has_type_name(e.current_module_name(), flat.source_type_id(name)) {
		return TypeValue{
			name: e.qualify_type_name(e.current_module_name(), flat.source_type_id(name))
		}
	}
	if target := e.function_def(e.unqualified_call_module(name), name) {
		return FnValue{ node: target.node, module_name: target.module_name, file_name: target.file_name }
	}
	if name == 'C' {
		if !e.comptime_mode { return ModuleValue{ name: 'C' } }
		return IError(CInteropError{
			detail:  e.unknown_variable_error(name).msg()
			c_value: true
		})
	}
	return e.unknown_variable_error(name)
}

fn (e &Eval) resolve_module_name(name string) string {
	file_name := e.current_file_name()
	if file_name in e.file_import_alias {
		aliases := e.file_import_alias[file_name].clone()
		if name in aliases {
			return aliases[name]
		}
	}
	return name
}

fn (e &Eval) has_type_name(module_name string, name_id u32) bool {
	if module_name in e.type_names && name_id in e.type_names[module_name] {
		return true
	}
	if flat.source_type_shape(name_id).has(.dotted) {
		syntax := flat.source_type_syntax(name_id)
		mod := flat.source_type_name(syntax.qualifier())
		short := syntax.unqualified()
		return mod in e.type_names && short in e.type_names[mod]
	}
	return name_id in e.structs || e.sum_types.contains(name_id)
}

fn (mut e Eval) lookup_const(module_name string, name string) ?Value {
	if module_name in e.consts && name in e.consts[module_name] {
		if '${module_name}.${name}' in e.deferred_consts
			|| '${module_name}.${name}' in e.deferred_reference_consts {
			return none
		}
		mut entry := e.consts[module_name][name]
		if entry.cached {
			return entry.value
		}
		if entry.evaluating {
			if e.comptime_mode {
				e.deferred_consts['${module_name}.${name}'] = 'cyclic compile-time constant dependency'
			}
			return none
		}
		entry.evaluating = true
		e.consts[module_name][name] = entry
		mut value := Value(void_value())
		if e.node(entry.node).children_count > 0 {
			saved_stack := e.call_stack.len
			saved_scopes := e.scopes.len
			e.call_stack << CallFrame{
				module_name: entry.module_name
				file_name:   entry.file_name
				fn_name:     '<const ${name}>'
			}
			value = e.eval_expr(e.child(e.node(entry.node), 0)) or {
				e.call_stack.trim(saved_stack)
				e.scopes.trim(saved_scopes)
				entry.evaluating = false
				e.consts[module_name][name] = entry
				if e.comptime_mode || err is CInteropError {
					e.deferred_consts['${module_name}.${name}'] = err.msg()
					if err is CInteropError && err.c_value {
						e.deferred_c_consts['${module_name}.${name}'] = true
					}
				} else if err is ReferenceError {
					e.deferred_reference_consts['${module_name}.${name}'] = err.msg()
				}
				return none
			}
			if e.comptime_mode {
				if typ := e.sizeof_const_type_name(name, []) {
					value = e.adapt_value_to_type_name(value, typ)
				}
			}
			e.call_stack.trim(saved_stack)
		}
		entry.cached = true
		entry.evaluating = false
		entry.value = value
		e.consts[module_name][name] = entry
		return value
	}
	if module_name != 'builtin' && 'builtin' in e.consts && name in e.consts['builtin'] {
		return e.lookup_const('builtin', name)
	}
	file_name := e.current_file_name()
	if file_name in e.file_import_symbols && name in e.file_import_symbols[file_name] {
		imported := e.file_import_symbols[file_name][name]
		if imported != module_name {
			return e.lookup_const(imported, name)
		}
	}
	return none
}

fn (mut e Eval) eval_call_flow(id flat.NodeId, node &flat.Node) !FlowSignal {
	if node.children_count == 0 {
		return FlowSignal{
			values: [void_value()]
		}
	}
	mut callee_id := e.child(node, 0)
	mut callee := e.node(callee_id)
	if e.comptime_mode && callee.kind == .ident && callee.value == '$struct' {
		if node.children_count != 1 {
			return error('vmeta: `$struct()` takes no arguments')
		}
		mut index := e.comptime_structs.len
		for {
			name := flat.source_type_id('AnonStruct_comptime_${index}')
			if name !in e.comptime_structs && name !in e.a.synthesized_anon_struct_types
				&& !e.has_type_name(e.call_stack[0].module_name, name) {
				e.comptime_structs[name] = map[string]u32{}
				return value_flow(TypeValue{ name: name })
			}
			index++
		}
	}
	if callee.kind == .ident && callee.value_text() == 'array__clone_static_to_depth'
		&& !callee.pos.is_valid() {
		return e.eval_lowered_array_clone(node)
	}
	mut explicit_method_type_args := []u32{}
	if callee.kind == .index {
		closure_call := e.eval_generic_closure_call(node, callee)!
		if closure_call.found { return closure_call.signal }
		if target := e.comptime_generic_target(callee) {
			type_args := e.comptime_generic_args(callee)!
			args_signal := e.eval_call_arg_values(node, e.specialized_call_param_type_names(node, target, 0, 0))!
			if args_signal.kind != .normal { return args_signal }
			e.comptime_type_args = type_args
			result := e.call_function(target.module_name, target.name, args_signal.values)!
			e.write_back_mutated_args(node, result, args_signal.mut_lvalues)!
			return value_flow(e.call_result_value(result))
		}
		if _ := e.generic_method_call_target(callee) {
			explicit_method_type_args = e.comptime_generic_args(callee)!
			callee_id = e.child(callee, 0)
			callee = e.node(callee_id)
		}
	}
	disabled := e.disabled_call_value(node, callee)!
	if disabled.found {
		return value_flow(disabled.value)
	}
	if callee.kind == .ident {
		fn_name := callee.value_text()
		found := e.read_var(fn_name)!
		if found.found && found.value is FnValue {
			fv := found.value as FnValue
			args_signal := e.eval_call_arg_values(node, e.fn_value_param_type_names(fv))!
			if args_signal.kind != .normal {
				return args_signal
			}
			result := e.call_fn_value(fv, args_signal.values)!
			e.write_back_fn_value(callee_id, result)!
			e.write_back_mutated_arg_values(node, result.mutated_args, args_signal.mut_lvalues)!
			return FlowSignal{
				values: [e.call_result_value(result)]
			}
		}
		call_module := e.unqualified_call_module(fn_name)
		expected_types := if target := e.function_def(call_module, fn_name) {
			e.specialized_call_param_type_names(node, target, 0, 0)
		} else if e.a.has_vsh_source && call_module == 'main' {
			if os_target := e.function_def('os', fn_name) {
				e.function_param_type_names(os_target, 0)
			} else {
				[]u32{}
			}
		} else {
			[]u32{}
		}
		args_signal := e.eval_call_arg_values(node, expected_types)!
		if args_signal.kind != .normal {
			return args_signal
		}
		e.comptime_type_args = e.comptime_inferred_call_type_args(node, call_module, fn_name)
		call_args := e.runtime_output_args(node, call_module, fn_name, args_signal.values)!
		result := e.call_function(call_module, fn_name, call_args)!
		e.write_back_mutated_args(node, result, args_signal.mut_lvalues)!
		return FlowSignal{
			values: [e.call_result_value(result)]
		}
	}
	if callee.kind == .selector {
		receiver_id := e.child(callee, 0)
		receiver_resolved := e.resolve_lvalue_flow(receiver_id)!
		if receiver_resolved.signal.kind != .normal {
			return receiver_resolved.signal
		}
		left := receiver_resolved.value
		if left is ArrayValue && callee.value in ['map', 'filter', 'any', 'all', 'count'] {
			return e.eval_array_callback_flow(left, callee.value, node)
		}
		if left is ArrayValue && callee.value in ['sort', 'sorted', 'sort_with_compare',
			'sorted_with_compare'] {
			return e.eval_array_sort_flow(left, callee.value, node)
		}
		if left is ModuleValue {
			expected_types := if target := e.function_def(left.name, callee.value_text()) {
				e.specialized_call_param_type_names(node, target, 0, 0)
			} else {
				[]u32{}
			}
			args_signal := e.eval_call_arg_values(node, expected_types)!
			if args_signal.kind != .normal {
				return args_signal
			}
			e.comptime_type_args = e.comptime_inferred_call_type_args(node, left.name, callee.value_text())
			call_args := e.runtime_output_args(node, left.name, callee.value_text(), args_signal.values)!
			result := e.call_function(left.name, callee.value_text(), call_args)!
			e.write_back_mutated_args(node, result, args_signal.mut_lvalues)!
			return FlowSignal{
				values: [e.call_result_value(result)]
			}
		}
		if left is TypeValue {
			if e.comptime_mode && callee.value == 'add_field' && left.name in e.comptime_structs {
				e.add_comptime_field(left.name, node)!
				return value_flow(void_value())
			}
			static_name := flat.encode_static_type_method_name(flat.source_type_name(flat.source_type_syntax(left.name).unqualified()),
				callee.value_text())
			static_module := e.type_value_module_name(left)
			disabled_static := e.disabled_function_zero_value(static_module, static_name, node)!
			if disabled_static.found {
				return value_flow(disabled_static.value)
			}
			expected_types := if target := e.function_def(static_module, static_name) {
				e.specialized_call_param_type_names(node, target, 0, 0)
			} else {
				[]u32{}
			}
			args_signal := e.eval_call_arg_values(node, expected_types)!
			if args_signal.kind != .normal {
				return args_signal
			}
			e.comptime_type_args = e.comptime_inferred_call_type_args(node, static_module, static_name)
			result := e.call_function(static_module, static_name, args_signal.values)!
			e.write_back_mutated_args(node, result, args_signal.mut_lvalues)!
			return FlowSignal{
				values: [e.call_result_value(result)]
			}
		}
		selector_value := e.eval_selector_value(left, callee.value_text()) or { void_value() }
		if selector_value is FnValue {
			args_signal :=
				e.eval_call_arg_values(node, e.fn_value_param_type_names(selector_value))!
			if args_signal.kind != .normal {
				return args_signal
			}
			result := e.call_fn_value(selector_value, args_signal.values)!
			e.write_back_fn_value(callee_id, result)!
			e.write_back_mutated_arg_values(node, result.mutated_args, args_signal.mut_lvalues)!
			return FlowSignal{
				values: [e.call_result_value(result)]
			}
		}
		receiver_type_name := e.infer_expr_type_name(receiver_id)
		expected_types := e.specialized_method_param_type_names(node, left, receiver_type_name, callee.value_text())
		args_signal := e.eval_call_arg_values(node, expected_types)!
		if args_signal.kind != .normal {
			return args_signal
		}
		e.comptime_type_args = if explicit_method_type_args.len > 0 {
			explicit_method_type_args
		} else {
			e.inferred_method_type_args(node, left, receiver_type_name, callee.value_text())
		}
		receiver := e.reference_method_receiver(receiver_resolved, receiver_id, receiver_type_name,
			callee.value_text())!
		result := e.call_value_method(receiver, receiver_type_name, callee.value_text(), args_signal.values)!
		if result.receiver_changed {
			if e.is_assignable_target(receiver_id) {
				write_signal := e.write_resolved_lvalue_flow(receiver_resolved, result.receiver)!
				if write_signal.kind != .normal {
					return write_signal
				}
			}
		}
		e.write_back_mutated_arg_values(node, result.mutated_args, args_signal.mut_lvalues)!
		return FlowSignal{
			values: [result.value]
		}
	}
	if callee.kind == .fn_literal {
		fv := e.eval_fn_literal(callee_id, callee)!
		args_signal := e.eval_call_arg_values(node, e.fn_literal_param_type_names(callee))!
		if args_signal.kind != .normal {
			return args_signal
		}
		result := e.call_fn_value(fv, args_signal.values)!
		e.write_back_mutated_arg_values(node, result.mutated_args, args_signal.mut_lvalues)!
		return FlowSignal{
			values: [e.call_result_value(result)]
		}
	}
	value := e.eval_expr(callee_id)!
	if value is FnValue {
		args_signal := e.eval_call_arg_values(node, e.fn_value_param_type_names(value))!
		if args_signal.kind != .normal {
			return args_signal
		}
		result := e.call_fn_value(value, args_signal.values)!
		e.write_back_fn_value(callee_id, result)!
		e.write_back_mutated_arg_values(node, result.mutated_args, args_signal.mut_lvalues)!
		return FlowSignal{
			values: [e.call_result_value(result)]
		}
	}
	_ = id
	return error('v.eval: unsupported call target `${callee.kind}`')
}

fn (mut e Eval) disabled_call_value(call_node &flat.Node, callee &flat.Node) !MaybeValue {
	match callee.kind {
		.ident {
			found := e.read_var(callee.value_text())!
			if found.found && found.value is FnValue {
				return MaybeValue{}
			}
			return e.disabled_function_zero_value(e.unqualified_call_module(callee.value_text()),
				callee.value_text(), call_node)
		}
		.selector {
			if callee.children_count == 0 {
				return MaybeValue{}
			}
			base_id := e.child(callee, 0)
			base := e.node(base_id)
			receiver_type := e.infer_expr_type_name(base_id)
			if receiver_type != 0 {
				if target := e.resolve_method_target(receiver_type, callee.value_text()) {
					if e.is_disabled_fn_name_in_module(target.module_name, target.name) {
						return MaybeValue{
							found: true
							value: e.zero_value_for_disabled_function(call_node, target)!
						}
					}
				}
			}
			if base.kind == .ident {
				full_name := '${base.value_text()}.${callee.value_text()}'
				found := e.disabled_function_zero_value(e.current_module_name(), full_name,
					call_node)!
				if found.found {
					return found
				}
				local := e.read_var(base.value_text())!
				if !local.found {
					module_name := e.resolve_module_name(base.value_text())
					return e.disabled_function_zero_value(module_name, callee.value_text(), call_node)
				}
			}
		}
		else {}
	}
	return MaybeValue{}
}

fn (e &Eval) unqualified_call_module(fn_name string) string {
	module_name := e.current_module_name()
	if _ := e.function_def(module_name, fn_name) {
		return module_name
	}
	file_name := e.current_file_name()
	if file_name in e.file_import_symbols {
		if imported := e.file_import_symbols[file_name][fn_name] {
			if _ := e.function_def(imported, fn_name) {
				return imported
			}
		}
	}
	if _ := e.function_def('builtin', fn_name) {
		return 'builtin'
	}
	// The checker renames a call of a library generic to its instance's qualified
	// name (`arrays.bisect_left_T_v_int`), which register_function also records.
	if fn_name.contains('.') {
		qualifier := fn_name.all_before_last('.')
		if _ := e.function_def(qualifier, fn_name) {
			return qualifier
		}
	}
	return module_name
}

fn (e &Eval) function_def(module_name string, fn_name string) ?FunctionDef {
	target_module := if module_name == '' { e.current_module_name() } else { module_name }
	if target_module !in e.functions {
		return none
	}
	if fn_name in e.functions[target_module] {
		return e.functions[target_module][fn_name]
	}
	if target_module !in ['main', 'builtin'] && !fn_name.contains('.') {
		qualified := '${target_module}.${fn_name}'
		if qualified in e.functions[target_module] {
			return e.functions[target_module][qualified]
		}
	}
	return none
}

fn (e &Eval) function_param_type_names(def FunctionDef, skip int) []u32 {
	node := e.node(def.node)
	mut types := []u32{}
	mut param_index := 0
	for child_id in e.children(node) {
		child := e.node(child_id)
		if child.kind != .param { break }
		if param_index >= skip { types << e.qualify_expected_type_name(def.module_name, child.typ) }
		param_index++
	}
	return types
}

fn (e &Eval) qualify_expected_type_name(module_name string, type_name_id u32) u32 {
	name := eval_trimmed_source_type_id(type_name_id)
	if name == 0 { return 0 }
	shape := flat.source_type_shape(name)
	if shape.has(.pointer) || shape.has(.mutable_type) {
		return flat.source_type_composition_one(.pointer,
			e.qualify_expected_type_name(module_name, flat.source_type_syntax(name).raw_base()))
	}
	if shape.has(.variadic) {
		return flat.source_type_composition_one(.variadic_parameter,
			e.qualify_expected_type_name(module_name, flat.source_type_syntax(name).raw_base()))
	}
	return e.qualify_nested_type_name(module_name, name)
}

fn (e &Eval) fn_value_param_type_names(fv FnValue) []u32 {
	context := e.fn_value_type_context(fv)
	return context.fn_literal_param_type_names_in_module(e.node(fv.node), fv.module_name)
}

fn (e &Eval) fn_literal_param_type_names(node &flat.Node) []u32 {
	return e.fn_literal_param_type_names_in_module(node, e.current_module_name())
}

fn (e &Eval) fn_literal_param_type_names_in_module(node &flat.Node, module_name string) []u32 {
	children := e.children(node)
	mut i := 0
	for i < children.len {
		if e.node(children[i]).kind != .ident { break }
		i++
	}
	mut types := []u32{}
	for i < children.len {
		child := e.node(children[i])
		if child.kind != .param { break }
		types << e.qualify_expected_type_name(module_name, child.typ)
		i++
	}
	return types
}

fn (e &Eval) method_call_param_type_names(receiver Value, receiver_type_name_id u32, method_name string) []u32 {
	static_type_name := e.normalize_type_name(receiver_type_name_id)
	if static_type_name != 0 {
		if target := e.resolve_method_target(static_type_name, method_name) {
			return e.function_param_type_names(target, 1)
		}
	}
	if receiver is StructValue {
		if target := e.resolve_method_target(receiver.type_name, method_name) {
			return e.function_param_type_names(target, 1)
		}
	}
	if receiver is EnumValue || receiver is SumValue {
		if target := e.resolve_method_target(comptime_nominal_value_type(receiver), method_name) {
			return e.function_param_type_names(target, 1)
		}
	}
	if receiver is EnumValue && method_name in ['has', 'all', 'set', 'clear', 'toggle'] {
		return [receiver.type_name]
	}
	if receiver is ArrayValue { return e.array_method_param_type_names(receiver, method_name) }
	if receiver is MapValue { return e.map_method_param_type_names(receiver, method_name) }
	if receiver is SumValue {
		return e.method_call_param_type_names(receiver.payload, receiver.variant_name, method_name)
	}
	if receiver is InterfaceValue {
		return e.method_call_param_type_names(*receiver.payload, receiver.concrete_type, method_name)
	}
	return []u32{}
}

fn (e &Eval) array_method_param_type_names(receiver ArrayValue, method_name string) []u32 {
	return match method_name {
		'contains', 'index' { [receiver.elem_type_name] }
		else { []u32{} }
	}
}

fn (e &Eval) map_method_param_type_names(receiver MapValue, method_name string) []u32 {
	if !e.comptime_mode && method_name == 'reserve' { return [flat.source_type_u32] }
	return match method_name {
		'delete' { [receiver.key_type_name] }
		else { []u32{} }
	}
}

fn (mut e Eval) eval_call_arg_values(node &flat.Node, expected_types_ids []u32) !FlowSignal {
	mut args := []Value{}
	mut mut_lvalues := map[int]ResolvedLvalue{}
	for child_index in 1 .. node.children_count {
		arg_index := child_index - 1
		expected_type := call_arg_expected_type(expected_types_ids, arg_index)
		value_expected_type := call_arg_value_expected_type(expected_type)
		arg_id := e.child(node, child_index)
		if e.node(arg_id).kind == .field_init {
			signal := e.eval_named_call_arg_values(node, child_index, value_expected_type)!
			if signal.kind != .normal { return signal }
			args << flow_value(signal)
			return FlowSignal{ values: args, mut_lvalues: mut_lvalues }
		}
		if flat.source_type_shape(expected_type).has(.pointer) && e.is_assignable_target(arg_id) {
			resolved := e.resolve_lvalue_flow(arg_id)!
			if resolved.signal.kind != .normal { return resolved.signal }
			if !e.comptime_mode
				&& (e.node(arg_id).is_mut || resolved.value !is ReferenceValue) {
				typ := e.infer_expr_type_name(arg_id)
				args << e.reference_from_resolved(resolved, if typ != 0 {
					typ
				} else {
					e.runtime_type_id(resolved.value)
				})!
				continue
			}
			args << resolved.value
			mut_lvalues[arg_index] = resolved
			continue
		}
		arg_expected_type := if flat.source_type_shape(expected_type).has(.pointer) {
			expected_type
		} else {
			value_expected_type
		}
		signal := e.eval_expr_flow_expected(arg_id, arg_expected_type)!
		if signal.kind != .normal { return signal }
		args << flow_value(signal)
	}
	return FlowSignal{ values: args, mut_lvalues: mut_lvalues }
}

fn call_arg_expected_type(expected_types_ids []u32, index int) u32 {
	if index < expected_types_ids.len {
		typ := expected_types_ids[index]
		return if flat.source_type_shape(typ).has(.variadic) {
			flat.source_type_syntax(typ).raw_base()
		} else {
			typ
		}
	}
	if expected_types_ids.len > 0 {
		last := expected_types_ids.last()
		if flat.source_type_shape(last).has(.variadic) {
			return flat.source_type_syntax(last).raw_base()
		}
	}
	return 0
}

fn call_arg_value_expected_type(type_name_id u32) u32 {
	name := eval_trimmed_source_type_id(type_name_id)
	shape := flat.source_type_shape(name)
	if shape.has(.pointer) || shape.has(.mutable_type) || shape.has(.variadic) {
		return call_arg_value_expected_type(flat.source_type_syntax(name).raw_base())
	}
	return name
}

fn (mut e Eval) disabled_function_zero_value(module_name string, fn_name string, call_node &flat.Node) !MaybeValue {
	target_module := if module_name == '' { e.current_module_name() } else { module_name }
	mut candidates := []string{cap: 3}
	candidates << fn_name
	if target_module.len > 0 && target_module !in ['main', 'builtin'] && !fn_name.contains('.') {
		candidates << '${target_module}.${fn_name}'
	}
	if target_module in e.functions {
		for candidate in candidates {
			if candidate in e.functions[target_module] {
				target := e.functions[target_module][candidate]
				if e.is_disabled_fn_name_in_module(target.module_name, target.name)
					|| e.is_disabled_fn_name_in_module(target_module, candidate) {
					return MaybeValue{
						found: true
						value: e.zero_value_for_disabled_function(call_node, target)!
					}
				}
			}
		}
	}
	for candidate in candidates {
		if e.is_disabled_fn_name_in_module(target_module, candidate) {
			return MaybeValue{
				found: true
				value: e.zero_value_for_disabled_return_type(call_node.typ, target_module)!
			}
		}
	}
	return MaybeValue{}
}

fn (mut e Eval) zero_value_for_disabled_function(call_node &flat.Node, target FunctionDef) !Value {
	target_node := e.node(target.node)
	return e.zero_value_for_disabled_return_type(if call_node.typ != 0 {
		call_node.typ
	} else {
		target_node.typ
	}, target.module_name)
}

fn (mut e Eval) zero_value_for_disabled_return_type(return_type_id u32, module_name string) !Value {
	if return_type_id == 0 || return_type_id == flat.source_type_void { return void_value() }
	return e.zero_value_for_type_name_in_module(return_type_id, module_name)
}

fn (e &Eval) is_disabled_fn_name_in_module(module_name string, fn_name string) bool {
	if module_name.len > 0 && module_name !in ['main', 'builtin'] {
		if '${module_name}.${fn_name}' in e.a.disabled_fns {
			return true
		}
		if module_name in e.functions && fn_name in e.functions[module_name] {
			// A function of the module itself, not the disabled one of `main`.
			return false
		}
	}
	return fn_name in e.a.disabled_fns
}

fn (e &Eval) call_result_value(result CallResult) Value {
	if result.values.len == 1 {
		return result.values[0]
	}
	return TupleValue{
		values: result.values
	}
}

fn (mut e Eval) write_back_mutated_args(node &flat.Node, result CallResult, mut_lvalues map[int]ResolvedLvalue) ! {
	e.write_back_mutated_arg_values(node, result.mutated_args, mut_lvalues)!
}

fn (mut e Eval) adapt_return_values(values []Value, return_type_id u32) []Value {
	return_types := split_multi_return_types(return_type_id)
	if return_types.len > 0 {
		mut adapted := []Value{cap: values.len}
		for i, value in values {
			adapted << if i < return_types.len {
				e.adapt_value_to_type_name(value, return_types[i])
			} else {
				value
			}
		}
		return adapted
	}
	if values.len == 1 && return_type_id != 0 {
		return [e.adapt_value_to_type_name(values[0], return_type_id)]
	}
	return values.clone()
}

fn split_multi_return_types(return_type_id u32) []u32 {
	parts := flat.source_type_syntax(return_type_id).eval_tuple_parts()
	return if parts.len > 1 { parts.clone() } else { []u32{} }
}

fn (e &Eval) minimum_arg_count(params []flat.NodeId) int {
	if params.len == 0 {
		return 0
	}
	last_param := e.node(params[params.len - 1])
	if flat.source_type_shape(last_param.typ).has(.variadic) {
		return params.len - 1
	}
	return params.len
}

fn (mut e Eval) bind_call_params(params []flat.NodeId, args []Value) ! {
	for i, param_id in params {
		param := e.node(param_id)
		param_type := e.comptime_bound_type(param.typ)
		if flat.source_type_shape(param_type).has(.variadic) {
			elem_type := flat.source_type_syntax(param_type).raw_base()
			mut values := []Value{cap: if args.len > i { args.len - i } else { 0 }}
			for j := i; j < args.len; j++ {
				values << e.adapt_value_to_type_name(args[j], elem_type)
			}
			if param.value.len > 0 {
				e.declare_node_var_typed(param_id, ArrayValue{
					elem_type_name: elem_type
					values:         values
				}, flat.source_type_composition_one(.array, elem_type))
			}
			return
		}
		if i < args.len {
			if args[i] is ReferenceValue {
				mut reference := args[i] as ReferenceValue
				if param.is_mut {
					value_type := if param.op == .amp {
						param_type
					} else {
						e.dereferenced_type_name(param_type)
					}
					reference = ReferenceValue{
						...reference
						type_name:    flat.source_type_composition_one(.pointer, value_type)
						storage_type: if reference.storage_type != 0 {
							reference.storage_type
						} else {
							reference.type_name
						}
					}
					e.declare_node_var_typed(param_id, e.reference_read(reference)!, value_type)
					e.scopes[e.scopes.len - 1].references[param.value] = reference
					continue
				}
				if !is_reference_type(param_type) {
					e.declare_node_var_typed(param_id, e.adapt_value_to_type_name(e.reference_read(reference)!, param_type), param_type)
					continue
				}
			}
			// A mutable array passed by value is written back after the call.
			// Bind its array type, not the pointer used by the calling convention.
			value_type := if param.is_mut && args[i] is ArrayValue && param.op != .amp {
				eval_pointer_base_type_id(param_type)
			} else {
				param_type
			}
			e.declare_node_var_typed(param_id, e.adapt_value_to_type_name(args[i], value_type),
				value_type)
		}
	}
}

fn (mut e Eval) collect_mutated_param_args(params []flat.NodeId, args []Value) map[int]Value {
	mut mutated_args := map[int]Value{}
	for i, param_id in params {
		param := e.node(param_id)
		if param.value.len == 0 {
			continue
		}
		if flat.source_type_shape(param.typ).has(.variadic) {
			continue
		}
		found := e.lookup_var(param.value)
		if !found.found {
			continue
		}
		if flat.source_type_shape(param.typ).has(.pointer) {
			if i < args.len && args[i] is ReferenceValue {
				continue
			}
			mutated_args[i] = found.value
			continue
		}
		if i < args.len && args[i] is FnValue && found.value is FnValue {
			fn_value := found.value as FnValue
			if fn_value.captures.len > 0 {
				mutated_args[i] = found.value
			}
		}
	}
	return mutated_args
}

fn (mut e Eval) write_back_fn_value(callee_id flat.NodeId, result CallResult) ! {
	if result.fn_value_changed && e.is_assignable_target(callee_id) {
		e.update_target(callee_id, Value(result.fn_value))!
	}
}

fn (mut e Eval) write_back_mutated_arg_values(node &flat.Node, mutated_args map[int]Value, mut_lvalues map[int]ResolvedLvalue) ! {
	for child_index := 1; child_index < node.children_count; child_index++ {
		arg_index := child_index - 1
		if arg_index !in mutated_args {
			continue
		}
		value := mutated_args[arg_index] or { continue }
		if resolved := mut_lvalues[arg_index] {
			signal := e.write_resolved_lvalue_flow(resolved, value)!
			if signal.kind != .normal {
				return error('v.eval: unexpected `${signal.kind}` escaped mut argument writeback')
			}
			continue
		}
		arg_id := e.child(node, child_index)
		if e.is_assignable_target(arg_id) {
			e.update_target(arg_id, value)!
		}
	}
}

fn (e &Eval) is_assignable_target(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := e.node(id)
	if node.kind == .paren { return e.is_assignable_target(e.child(node, 0)) }
	if node.kind == .index && node.value == 'range' { return false }
	return node.kind in [.ident, .selector, .index] || (node.kind == .prefix && node.op == .mul)
}

fn (mut e Eval) call_fn_value(fv FnValue, args []Value) !CallResult {
	e.comptime_call_step()!
	type_args := e.comptime_type_args.clone()
	e.comptime_type_args.clear()
	bindings := e.fn_value_type_bindings(fv, args, type_args)
	node := e.node(fv.node)
	mut params := []flat.NodeId{}
	mut body_start := 0
	children := e.children(node)
	for body_start < children.len {
		child := e.node(children[body_start])
		if child.kind != .ident {
			break
		}
		body_start++
	}
	for body_start < children.len {
		child_id := children[body_start]
		child := e.node(child_id)
		if child.kind == .param {
			params << child_id
			body_start++
			continue
		}
		break
	}
	e.open_scope()
	e.call_stack << CallFrame{
		module_name:   fv.module_name
		file_name:     fv.file_name
		fn_name:       '<anonymous>'
		return_type:   node.typ
		scope_idx:     e.scopes.len - 1
		type_bindings: bindings
	}
	for child_id in children {
		capture := e.node(child_id)
		if capture.kind != .ident { break }
		value := fv.captures[capture.value] or { continue }
		e.declare_node_var_typed(child_id, value, fv.capture_types.value_id(capture.value))
	}
	e.bind_call_params(params, args)!
	signal := e.exec_stmts(children[body_start..])!
	if signal.kind == .goto_ {
		e.close_scope_for_flow(signal)!
		e.call_stack.delete(e.call_stack.len - 1)
		return e.unresolved_goto_error(children[body_start..], signal.label, 'anonymous function')
	}
	e.run_deferred_stmts()!
	mutated_args := e.collect_mutated_param_args(params, args)
	mut updated_fn_value := fv
	if fv.captures.len > 0 {
		mut captures := fv.captures.clone()
		for name, _ in fv.captures {
			found := e.lookup_var(name)
			if found.found {
				captures[name] = found.value
			}
		}
		updated_fn_value = FnValue{
			node:          fv.node
			module_name:   fv.module_name
			file_name:     fv.file_name
			captures:      captures
			capture_types: fv.capture_types.clone()
			type_bindings: fv.type_bindings
		}
	}
	adapted_values := if signal.kind == .return_ {
		e.adapt_return_values(signal.values, node.typ)
	} else {
		e.adapt_return_values([void_value()], node.typ)
	}
	e.close_scope()!
	e.call_stack.delete(e.call_stack.len - 1)
	if signal.kind == .return_ {
		return CallResult{
			values:           adapted_values
			mutated_args:     mutated_args
			fn_value_changed: fv.captures.len > 0
			fn_value:         updated_fn_value
		}
	}
	if signal.kind != .normal {
		return error('v.eval: unexpected `${signal.kind}` escaped anonymous function')
	}
	return CallResult{
		values:           adapted_values
		mutated_args:     mutated_args
		fn_value_changed: fv.captures.len > 0
		fn_value:         updated_fn_value
	}
}

fn (mut e Eval) eval_selector(node &flat.Node) !Value {
	left := e.eval_expr(e.child(node, 0))!
	return e.eval_selector_value(left, node.value)
}

fn (mut e Eval) eval_selector_value(left Value, field string) !Value {
	match left {
		ReferenceValue {
			return e.eval_selector_value(e.reference_read(left)!, field)
		}
		ModuleValue {
			if left.name == 'C' {
				if field == 'errno' { return Value(i64(e.runtime_os_errno)) }
				constant := runtime_os_c_constant(field)
				if constant.found { return constant.value }
				return IError(CInteropError{ detail: 'v.eval: unsupported native constant `C.${field}` in `${e.current_function_label()}`' })
			}
			if e.comptime_mode && left.name in e.global_types && field in e.global_types[left.name] {
				return error('vmeta: runtime global `${left.name}.${field}` cannot be read at compile time')
			}
			if err := e.deferred_global_error(left.name, field) {
				return err
			}
			if left.name in e.globals && field in e.globals[left.name] {
				if reference := e.global_references['${left.name}.${field}'] {
					return e.reference_read(reference)
				}
				return e.globals[left.name][field] or { void_value() }
			}
			if value := e.lookup_const(left.name, field) {
				return value
			}
			if err := e.deferred_const_error(left.name, field) {
				return err
			}
			if !e.comptime_mode && left.name == 'time' {
				constant := runtime_time_constant(field)
				if constant.found { return constant.value }
			}
			return TypeValue{
				name: flat.source_type_id('${left.name}.${field}')
			}
		}
		TypeValue {
			// typeof(expr).name always denotes metadata, even for an enum with a name member.
			if left.from_typeof && field == 'name' {
				return Value(left.name_text())
			}
			mod := e.type_value_module_name(left)
			qualified_enum := e.qualify_type_name(mod, left.name)
			if err := e.enum_field_error(qualified_enum, field) {
				return err
			}
			if value := e.lookup_enum_value(qualified_enum, field) {
				return value
			}
			if field == 'name' {
				return Value(left.name_text())
			}
			if value := e.lookup_const(mod, field) {
				return e.enum_value(left.name, value)
			}
			return TypeValue{
				name: flat.source_type_composition_two(.qualified, left.name, flat.source_type_id(field))
			}
		}
		ArrayValue { return e.array_header_field(left, field) }
		MapValue {
			if field == 'len' {
				return Value(i64(left.map_storage().entries.len))
			}
		}
		string {
			if field == 'str' {
				if e.comptime_mode {
					return error('vmeta: pointer operations are not available at compile time')
				}
				return e.string_reference(left)
			}
			if field == 'is_lit' {
				return Value(if e.comptime_mode { i64(1) } else { e.string_literal_flag(left) })
			}
			if field == 'len' {
				return Value(i64(left.len))
			}
		}
		StructValue {
			if field in left.fields {
				return left.fields[field] or { void_value() }
			}
		}
		SumValue {
			return e.eval_sum_selector(left, field)
		}
		InterfaceValue {
			if field == '_typ' {
				return Value(i64(left.concrete_type))
			}
			inner := *left.payload
			if inner is StructValue {
				if field in inner.fields {
					return inner.fields[field] or { void_value() }
				}
			}
			if inner is SumValue {
				return e.eval_sum_selector(inner, field)
			}
		}
		else {}
	}

	return error('v.eval: unsupported selector `${field}` on `${e.runtime_type_name(left)}` in `${e.current_function_label()}`')
}

fn (e &Eval) eval_sum_selector(value SumValue, field string) !Value {
	if field == '_typ' {
		return Value(i64(e.sum_variant_index(value.type_name, value.variant_name)))
	}
	if value.payload is StructValue {
		payload := value.payload as StructValue
		if field in payload.fields {
			return payload.fields[field] or { void_value() }
		}
	}
	return error('v.eval: unknown sum type field `${field}` on `${value.type_name_text()}`')
}

fn (e &Eval) sum_variant_index(type_name_id u32, variant_name_id u32) int {
	if variants := e.sum_types.type_ids(type_name_id) {
		sum_module := if flat.source_type_shape(type_name_id).has(.dotted) {
			flat.source_type_name(flat.source_type_syntax(type_name_id).qualifier())
		} else {
			e.current_module_name()
		}
		expected_name := e.qualify_type_name(sum_module, variant_name_id)
		for i, variant in variants {
			if variant == expected_name || variant == variant_name_id { return i }
		}
		mut short_match_index := -1
		short_variant := flat.source_type_syntax(variant_name_id).unqualified()
		for i, variant in variants {
			if flat.source_type_syntax(variant).unqualified() == short_variant {
				if short_match_index >= 0 { return 0 }
				short_match_index = i
			}
		}
		if short_match_index >= 0 { return short_match_index }
	}
	return 0
}

fn (mut e Eval) eval_index(id flat.NodeId, node &flat.Node) !Value {
	container := e.eval_expr(e.child(node, 0))!
	if node.value == 'range' {
		start := if node.children_count > 1 && e.node(e.child(node, 1)).kind != .empty {
			int(e.value_as_int(e.eval_expr(e.child(node, 1))!)!)
		} else {
			0
		}
		mut end := 0
		match container {
			ArrayValue { end = container.array_len() }
			string { end = container.len }
			else {}
		}

		if node.children_count > 2 {
			end = int(e.value_as_int(e.eval_expr(e.child(node, 2))!)!)
		}
		return e.slice_expression_value(id, node, container, start, end)!
	}
	index := if container is MapValue {
		e.eval_expr_expected(e.child(node, 1), container.key_type_name)!
	} else {
		e.eval_expr(e.child(node, 1))!
	}
	return e.index_value(container, index)
}

fn (mut e Eval) eval_index_flow(id flat.NodeId, node &flat.Node) !FlowSignal {
	container_signal := e.eval_expr_flow(e.child(node, 0))!
	if container_signal.kind != .normal {
		return container_signal
	}
	container := flow_value(container_signal)
	if node.value == 'range' {
		mut start := 0
		if node.children_count > 1 && e.node(e.child(node, 1)).kind != .empty {
			start_signal := e.eval_expr_flow(e.child(node, 1))!
			if start_signal.kind != .normal {
				return start_signal
			}
			start = int(e.value_as_int(flow_value(start_signal))!)
		}
		mut end := 0
		match container {
			ArrayValue { end = container.array_len() }
			string { end = container.len }
			else {}
		}

		if node.children_count > 2 {
			end_signal := e.eval_expr_flow(e.child(node, 2))!
			if end_signal.kind != .normal {
				return end_signal
			}
			end = int(e.value_as_int(flow_value(end_signal))!)
		}
		return value_flow(e.slice_expression_value(id, node, container, start, end)!)
	}
	index_signal := if container is MapValue {
		e.eval_expr_flow_expected(e.child(node, 1), container.key_type_name)!
	} else {
		e.eval_expr_flow(e.child(node, 1))!
	}
	if index_signal.kind != .normal {
		return index_signal
	}
	return value_flow(e.index_value(container, flow_value(index_signal))!)
}

fn (e &Eval) checked_index_value(index Value) !int {
	if index is WideInteger && index.number.bit_len() >= sizeof(int) * 8 {
		return error('v.eval: array index out of bounds')
	}
	return int(e.value_as_int(index)!)
}

fn (mut e Eval) index_value(container Value, index Value) !Value {
	match container {
		ReferenceValue {
			return e.reference_read(e.reference_offset(container, e.value_as_int(index)!)!)
		}
		ArrayValue {
			idx := e.checked_index_value(index)!
			if idx < 0 || idx >= container.array_len() {
				return error('v.eval: array index out of bounds')
			}
			return e.array_element_value(container, idx)
		}
		MapValue {
			value, ok := e.map_lookup(container, e.adapt_value_to_type_name(index,
				container.key_type_name))
			if ok {
				return value
			}
			return e.clone_storage_value(container.default_value)
		}
		string {
			idx := e.checked_index_value(index)!
			if idx < 0 || idx >= container.len {
				return error('v.eval: string index out of bounds')
			}
			return Value(i64(container[idx]))
		}
		else {
			return error('v.eval: unsupported index target `${e.runtime_type_name(container)}`')
		}
	}
}

fn (e &Eval) slice_value(container Value, start int, end int) !Value {
	match container {
		ArrayValue {
			if start < 0 || end < start || end > container.array_len() {
				return error('v.eval: array slice out of bounds')
			}
			if container.has_native_data {
				return ArrayValue{
					...container
					native_data: e.reference_offset(container.native_data, start)!
					native_len:  end - start
					native_cap:  end - start
					offset:      container.offset + start
				}
			}
			container.array_storage_cell()
			mut arr := container
			arr.values = arr.values[start..end]
			arr.offset += start
			arr.is_fixed = false
			return arr
		}
		string {
			if start < 0 || end < start || end > container.len {
				return error('v.eval: string slice out of bounds')
			}
			sliced := container[start..end]
			return Value(sliced)
		}
		else {
			return error('v.eval: slicing is only supported for arrays and strings')
		}
	}
}

fn (mut e Eval) eval_if_value(node &flat.Node) !Value {
	signal := e.eval_if_value_flow(node)!
	return flow_values_value(signal.values)
}

fn (mut e Eval) eval_if_value_flow(node &flat.Node) !FlowSignal {
	return e.eval_if_value_flow_expected(node, u32(0))
}

fn (mut e Eval) eval_if_value_flow_expected(node &flat.Node, expected_type_id u32) !FlowSignal {
	if node.children_count < 2 {
		return value_flow(void_value())
	}
	result_type := if node.typ != 0 {
		e.qualify_expected_type_name(e.current_module_name(), node.typ)
	} else {
		e.runtime_if_type(node)
	}
	cond_id := e.child(node, 0)
	cond_is_guard := e.node(cond_id).kind == .decl_assign
	if cond_is_guard {
		e.open_scope()
	}
	cond_signal := e.eval_condition_flow(cond_id)!
	if cond_signal.kind != .normal {
		if cond_is_guard {
			e.close_scope_for_flow(cond_signal)!
		}
		return cond_signal
	}
	if e.value_as_bool(flow_value(cond_signal))! {
		mut smartcast_scope := false
		if !cond_is_guard {
			if binding := e.smartcast_binding_from_condition(cond_id) {
				e.open_scope()
				e.declare_smartcast_binding(binding)
				smartcast_scope = true
			}
		}
		signal := e.eval_value_expr_flow_expected(e.child(node, 1), expected_type_id)!
		if smartcast_scope {
			e.close_scope_for_flow(signal)!
		}
		if cond_is_guard {
			e.close_scope_for_flow(signal)!
		}
		return e.runtime_typed_expression_flow(signal, result_type)
	}
	if cond_is_guard {
		e.close_scope()!
	}
	if node.children_count > 2 {
		signal := e.eval_value_expr_flow_expected(e.child(node, 2), expected_type_id)!
		return e.runtime_typed_expression_flow(signal, result_type)
	}
	return value_flow(void_value())
}

fn (mut e Eval) eval_value_expr_flow(id flat.NodeId) !FlowSignal {
	return e.eval_value_expr_flow_expected(id, u32(0))
}

fn (mut e Eval) eval_value_expr_flow_expected(id flat.NodeId, expected_type_id u32) !FlowSignal {
	if int(id) >= 0 {
		node := e.node(id)
		if node.kind == .block {
			return e.eval_block_value_flow_expected(node, expected_type_id)
		}
	}
	return e.eval_expr_flow_expected(id, expected_type_id)
}

fn (mut e Eval) eval_block_value(node &flat.Node) !Value {
	signal := e.eval_block_value_flow(node)!
	if signal.kind == .return_ && signal.values.len > 0 {
		return flow_values_value(signal.values)
	}
	return flow_values_value(signal.values)
}

fn (mut e Eval) eval_block_value_flow(node &flat.Node) !FlowSignal {
	return e.eval_block_value_flow_expected(node, u32(0))
}

fn (mut e Eval) eval_block_value_flow_expected(node &flat.Node, expected_type_id u32) !FlowSignal {
	return e.eval_block_value_flow_collect(node, false, expected_type_id)
}

fn (mut e Eval) eval_block_value_flow_collect(node &flat.Node, collect_expr_values bool, expected_type_id u32) !FlowSignal {
	e.open_scope()
	mut values := []Value{}
	for child_index, child_id in e.children(node) {
		child := e.node(child_id)
		conditional_tail := child_index + 1 == node.children_count
			&& child.kind in [.if_expr, .match_stmt]
		if (child.kind == .expr_stmt && child.children_count > 0) || conditional_tail {
			// The parser keeps a nested conditional tail directly in the branch block.
			expr_id := if conditional_tail { child_id } else { e.child(child, 0) }
			expr := e.node(expr_id)
			if expr.kind == .infix && expr.op == .left_shift && e.left_shift_is_array_append(expr) {
				signal := e.exec_stmt(child_id)!
				if signal.kind != .normal {
					e.close_scope_for_flow(signal)!
					return signal
				}
				continue
			}
			signal := e.eval_expr_flow_expected(expr_id, expected_type_id)!
			if signal.kind != .normal {
				e.close_scope_for_flow(signal)!
				return signal
			}
			expr_values := flow_values_or_void(signal.values)
			if collect_expr_values {
				for expr_value in expr_values {
					if expr_value !is VoidValue {
						values << expr_value
					}
				}
			} else {
				values = expr_values.clone()
			}
			continue
		}
		if child.kind == .block {
			collect_child_expr_values := node.children_count == 1
				&& e.block_has_only_expr_stmts(child) && child.children_count > 1
			signal := e.eval_block_value_flow_collect(child, collect_child_expr_values,
				expected_type_id)!
			if signal.kind != .normal {
				e.close_scope_for_flow(signal)!
				return signal
			}
			values = flow_values_or_void(signal.values)
			continue
		}
		signal := e.exec_stmt(child_id)!
		if signal.kind != .normal {
			e.close_scope_for_flow(signal)!
			return signal
		}
	}
	e.close_scope()!
	return FlowSignal{
		values: flow_values_or_void(values)
	}
}

fn (e &Eval) block_has_only_expr_stmts(node &flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	for child_id in e.children(node) {
		if e.node(child_id).kind != .expr_stmt {
			return false
		}
	}
	return true
}

fn (mut e Eval) eval_array_init(node &flat.Node) !Value {
	return flow_value(e.eval_array_init_flow(node)!)
}

fn (mut e Eval) eval_array_init_flow(node &flat.Node) !FlowSignal {
	array_type_name := if node.typ != 0 { node.typ } else { node.source_value_id() }
	if info := flat.packed_array(array_type_name) {
		return value_flow(e.new_packed_array(array_type_name, info)!)
	}
	is_fixed_array := is_fixed_array_type_name(array_type_name)
	elem_type_name := if is_fixed_array {
		fixed_array_elem_type_name(array_type_name)
	} else {
		node.source_value_id()
	}
	mut len := 0
	mut cap := 0
	mut has_cap := false
	mut init_id := flat.empty_node
	mut has_init := false
	mut values := []Value{}
	for child_id in e.children(node) {
		child := e.node(child_id)
		if child.kind == .field_init {
			if child.value == 'len' {
				signal := e.eval_expr_flow(e.child(child, 0))!
				if signal.kind != .normal {
					return signal
				}
				len = int(e.value_as_int(flow_value(signal))!)
			} else if child.value == 'cap' {
				signal := e.eval_expr_flow(e.child(child, 0))!
				if signal.kind != .normal {
					return signal
				}
				cap = int(e.value_as_int(flow_value(signal))!)
				has_cap = true
			} else if child.value == 'init' {
				init_id = e.child(child, 0)
				has_init = true
			}
		} else {
			signal := e.eval_expr_flow_expected(child_id, elem_type_name)!
			if signal.kind != .normal {
				return signal
			}
			values << e.adapt_value_to_type_name(flow_value(signal), elem_type_name)
		}
	}
	if len > 0 || has_cap {
		array_cap := if has_cap { cap } else { len }
		return e.eval_array_init_values(len, array_cap, has_init, init_id, elem_type_name, is_fixed_array)
	}
	if is_fixed_array && values.len == 0 {
		fixed_len := e.fixed_array_len(array_type_name)!
		return e.eval_array_init_values(fixed_len, fixed_len, has_init, init_id, elem_type_name, true)
	}
	return value_flow(ArrayValue{
		elem_type_name: elem_type_name
		values:         values
		is_fixed:       is_fixed_array
	})
}

fn (mut e Eval) eval_array_init_values(len int, cap int, has_init bool, init_id flat.NodeId, elem_type_name_id u32, is_fixed bool) !FlowSignal {
	if e.comptime_mode {
		if len < 0 || cap < 0 || cap > int(e.comptime_limit) || len > int(e.comptime_limit) {
			return error('vmeta: array allocation exceeds compile-time evaluation limit (${e.comptime_limit})')
		}
	}
	if len < 0 || cap < 0 { return error('v.eval: array size must not be negative') }
	// Reserved capacity is logical storage, not a reservation of the host Value union.
	mut values := []Value{cap: len}
	for i in 0 .. len {
		e.comptime_step()!
		if has_init {
			e.open_scope()
			e.declare_var_typed('index', Value(i64(i)), flat.source_type_int)
			signal := e.eval_expr_flow_expected(init_id, elem_type_name_id) or {
				e.close_scope()!
				return err
			}
			e.close_scope()!
			if signal.kind != .normal {
				return signal
			}
			values << e.adapt_value_to_type_name(flow_value(signal), elem_type_name_id)
		} else {
			values << e.zero_value_for_type_name(elem_type_name_id)!
		}
	}
	if !is_fixed {
		return value_flow(e.array_with_capacity(elem_type_name_id, values, if cap > len {
			cap
		} else {
			len
		})!)
	}
	return value_flow(ArrayValue{
		elem_type_name: elem_type_name_id
		values:         values
		is_fixed:       is_fixed
	})
}

fn is_fixed_array_type_name(type_name_id u32) bool {
	if flat.packed_array(type_name_id) != none { return true }
	shape := flat.source_type_shape(type_name_id)
	if !shape.has(.bracketed) || shape.has(.array_type) || shape.has(.map_type) {
		return false
	}
	return shape.has(.leading_bracket) || flat.source_type_query(type_name_id).has(.bracket_suffix)
}

fn (mut e Eval) fixed_array_len(type_name_id u32) !int {
	return e.fixed_array_len_in_module(type_name_id, e.current_module_name())
}

fn (mut e Eval) fixed_array_len_in_module(type_name_id u32, module_name string) !int {
	text := fixed_array_len_text(type_name_id)
	if len := fixed_array_len_literal(text) {
		return len
	}
	if value := e.lookup_const(module_name, text) {
		return int(e.value_as_int(value)!)
	}
	if text.contains('.') {
		mod_name := text.all_before_last('.')
		const_name := text.all_after_last('.')
		if value := e.lookup_const(mod_name, const_name) {
			return int(e.value_as_int(value)!)
		}
	}
	return 0
}

fn fixed_array_len_literal(text string) ?int {
	normalized := text.replace('_', '')
	if normalized.len == 0 {
		return none
	}
	mut len := 0
	for ch in normalized {
		if ch < `0` || ch > `9` {
			return none
		}
		len = len * 10 + int(ch - `0`)
	}
	return len
}

fn fixed_array_len_text(type_name_id u32) string {
	if info := flat.packed_array(type_name_id) { return info.len.str() }
	return flat.source_type_name(flat.source_type_syntax(type_name_id).first_bracket_length())
}

fn fixed_array_elem_type_name(type_name_id u32) u32 {
	if info := flat.packed_array(type_name_id) { return info.elem }
	syntax := flat.source_type_syntax(type_name_id)
	if flat.source_type_shape(type_name_id).has(.leading_bracket) {
		return if syntax.first_bracket_closed() {
			syntax.first_bracket_base()
		} else {
			type_name_id
		}
	}
	return syntax.generic_base()
}

fn (mut e Eval) eval_map_init(node &flat.Node) !Value {
	return flow_value(e.eval_map_init_flow(node)!)
}

fn (mut e Eval) eval_map_init_flow(node &flat.Node) !FlowSignal {
	map_type := if node.typ != 0 { node.typ } else { node.source_value_id() }
	mut key_type, mut value_type := split_map_type(map_type)
	children := e.children(node)
	mut keys := []Value{}
	mut values := []Value{}
	mut i := 0
	for i + 1 < children.len {
		key_signal := e.eval_expr_flow_expected(children[i], key_type)!
		if key_signal.kind != .normal {
			return key_signal
		}
		key := flow_value(key_signal)
		if key_type == 0 {
			key_type = e.infer_expr_type_name(children[i])
			if key_type == 0 {
				key_type = e.runtime_type_id(key)
			}
		}
		typed_key := e.adapt_value_to_type_name(key, key_type)
		value_signal := e.eval_expr_flow_expected(children[i + 1], value_type)!
		if value_signal.kind != .normal {
			return value_signal
		}
		value := flow_value(value_signal)
		if value_type == 0 {
			value_type = e.infer_expr_type_name(children[i + 1])
			if value_type == 0 {
				value_type = e.runtime_type_id(value)
			}
		}
		keys << typed_key
		values << value
		i += 2
	}
	mut m := MapValue{
		key_type_name:   key_type
		value_type_name: value_type
		default_value:   new_value_reference(e.zero_value_for_type_name(value_type)!)
	}
	for j, key in keys {
		m = e.map_set_value(m, key, values[j])
	}
	return value_flow(m)
}

fn (mut e Eval) eval_string_interp_flow(node &flat.Node) !FlowSignal {
	mut out := ''
	for child_id in e.children(node) {
		child := e.node(child_id)
		if child.kind == .string_literal {
			if e.comptime_mode && child.value.len > comptime_string_max_len - out.len {
				return error('vmeta: compile-time string exceeds the 16 MiB value limit')
			}
			out += child.value
			continue
		}
		mut expr_id := child_id
		mut format := ''
		if e.comptime_mode && child.kind == .directive && child.value == 'string_interp_format'
			&& child.children_count > 0 {
			expr_id = e.child(child, 0)
			format = child.typ_text()
		}
		if !e.comptime_mode && child.kind == .directive && child.value == 'string_interp_format' {
			signal := e.eval_runtime_string_format_flow(child)!
			if signal.kind != .normal { return signal }
			out += e.value_string(flow_value(signal))
			continue
		}
		signal := e.eval_expr_flow(expr_id)!
		if signal.kind != .normal {
			return signal
		}
		text := if e.comptime_mode {
			if format.len > 0 {
				e.comptime_format_string(flow_value(signal), e.infer_expr_type_name(expr_id), format)!
			} else {
				e.comptime_display_string(flow_value(signal), e.infer_expr_type_name(expr_id))!
			}
		} else {
			e.runtime_display_string(flow_value(signal), e.infer_expr_type_name(child_id))!
		}
		if e.comptime_mode && text.len > comptime_string_max_len - out.len {
			return error('vmeta: compile-time string exceeds the 16 MiB value limit')
		}
		out += text
	}
	return value_flow(Value(out))
}

fn split_map_type(type_name_id u32) (u32, u32) {
	if !flat.source_type_shape(type_name_id).has(.map_type) { return 0, 0 }
	syntax := flat.source_type_syntax(type_name_id)
	if !syntax.first_bracket_closed() { return 0, 0 }
	return syntax.first_bracket_raw_inner(), syntax.first_bracket_base()
}

fn (mut e Eval) eval_struct_init(node &flat.Node) !Value {
	return flow_value(e.eval_struct_init_flow(node)!)
}

fn (mut e Eval) eval_struct_init_flow(node &flat.Node) !FlowSignal {
	type_name := if e.comptime_mode {
		e.qualify_nested_type_name(e.current_module_name(), node.source_value_id())
	} else {
		e.normalize_type_name(node.source_value_id())
	}
	mut initialized_fields := []string{}
	fields := e.struct_fields(type_name)
	mut pos_init := 0
	for child_id in e.children(node) {
		child := e.node(child_id)
		if child.kind != .field_init {
			continue
		}
		if child.value.len > 0 {
			initialized_fields << child.value
		} else if pos_init < fields.len {
			initialized_fields << fields[pos_init].name
			pos_init++
		}
	}
	mut st := e.zero_struct_value(type_name, initialized_fields)!
	mut positional := 0
	for child_id in e.children(node) {
		child := e.node(child_id)
		if child.kind != .field_init {
			continue
		}
		if child.value.len > 0 {
			field_type := e.struct_field_type_name(st, child.value)
			value_signal := e.eval_expr_flow_expected(e.child(child, 0), field_type)!
			if value_signal.kind != .normal {
				return value_signal
			}
			value := flow_value(value_signal)
			st.fields[child.value] = e.adapt_value_to_type_name(value, field_type)
		} else {
			if positional < fields.len {
				field := fields[positional]
				field_type := e.comptime_generic_field_type(type_name, field.name) or {
					e.qualify_nested_type_name(field.module_name, field.typ)
				}
				value_signal := e.eval_expr_flow_expected(e.child(child, 0), field_type)!
				if value_signal.kind != .normal {
					return value_signal
				}
				value := flow_value(value_signal)
				st.fields[field.name] = e.adapt_value_to_type_name(value, field_type)
			}
			positional++
		}
	}
	if !e.comptime_mode && type_name == flat.source_type_string {
		return value_flow(Value(e.native_string_from_fields(st)!))
	}
	return value_flow(st)
}

fn (mut e Eval) eval_assoc(node &flat.Node) !Value {
	return flow_value(e.eval_assoc_flow(node)!)
}

fn (mut e Eval) eval_assoc_flow(node &flat.Node) !FlowSignal {
	if node.children_count == 0 {
		return value_flow(e.zero_struct_value(node.source_value_id(), []string{})!)
	}
	base_signal := e.eval_expr_flow(e.child(node, 0))!
	if base_signal.kind != .normal {
		return base_signal
	}
	base := flow_value(base_signal)
	if base !is StructValue {
		return error('v.eval: assoc base must be struct')
	}
	mut st := e.copy_inline_value(base)! as StructValue
	for i in 1 .. node.children_count {
		field := e.child_node(node, i)
		if field.kind == .field_init {
			field_type := e.struct_field_type_name(st, field.value)
			value_signal := e.eval_expr_flow_expected(e.child(field, 0), field_type)!
			if value_signal.kind != .normal {
				return value_signal
			}
			st.fields[field.value] = e.adapt_value_to_type_name(flow_value(value_signal),
				field_type)
		}
	}
	return value_flow(st)
}

fn (mut e Eval) eval_prefix(node &flat.Node) !Value {
	if node.op in [.amp, .mul] {
		return flow_value(e.eval_reference_prefix_flow(node)!)
	}
	value := e.eval_expr(e.child(node, 0))!
	return e.comptime_prefix(node.op, value, e.infer_expr_type_name(e.child(node, 0)))
}

fn (e &Eval) apply_prefix(op flat.Op, value Value) !Value {
	if value is WideInteger && op in [.minus, .bit_not] {
		return wide_infix(.minus, Value(if op == .minus { i64(0) } else { i64(-1) }), value)
	}
	if e.comptime_mode && op in [.amp, .mul] {
		return error('vmeta: pointer operations are not available at compile time')
	}
	match op {
		.minus {
			if value is f64 {
				negated := -value
				return Value(negated)
			}
			return Value(-e.value_as_int(value)!)
		}
		.not {
			return Value(!e.value_as_bool(value)!)
		}
		.bit_not {
			return Value(~e.value_as_int(value)!)
		}
		.amp, .mul {
			return reference_error('v.eval: pointer operations require an addressable operand')
		}
		.plus { return value }
		else {
			if e.comptime_mode { return error('vmeta: unsupported prefix operator `${op}`') }
			return value
		}
	}
}

fn (mut e Eval) eval_postfix(node &flat.Node) !Value {
	return flow_value(e.eval_postfix_flow(node)!)
}

fn (mut e Eval) eval_postfix_flow(node &flat.Node) !FlowSignal {
	target_id := e.child(node, 0)
	if node.op == .not && e.node(target_id).kind == .array_literal {
		signal := e.eval_expr_flow(target_id)!
		if signal.kind != .normal { return signal }
		value := flow_value(signal)
		if value is ArrayValue {
			return value_flow(ArrayValue{ ...value, is_fixed: true })
		}
		return signal
	}
	return e.apply_postfix_target_flow(target_id, node.op)
}

fn (mut e Eval) apply_postfix_target_flow(target_id flat.NodeId, op flat.Op) !FlowSignal {
	target := e.node(target_id)
	match target.kind {
		.index, .selector, .prefix, .paren {
			return e.update_resolved_lvalue_postfix_flow(target_id, op)
		}
		else {
			old_signal := e.eval_expr_flow(target_id)!
			if old_signal.kind != .normal {
				return old_signal
			}
			old := flow_value(old_signal)
			value := e.apply_postfix_op(op, old, e.infer_expr_type_name(target_id))!
			update_signal := e.update_target_flow(target_id, value)!
			if update_signal.kind != .normal {
				return update_signal
			}
			return value_flow(old)
		}
	}
}

fn (mut e Eval) apply_postfix_op(op flat.Op, old Value, typ u32) !Value {
	if (e.comptime_mode || custom_integer_width(typ) > 0) && op in [.inc, .dec] {
		return e.comptime_typed_infix(if op == .inc { .plus } else { .minus }, old, Value(i64(1)), e.comptime_numeric_type(typ))
	}
	if op == .inc {
		return e.apply_infix(.plus, old, Value(i64(1)))
	}
	if op == .dec {
		return e.apply_infix(.minus, old, Value(i64(1)))
	}
	return old
}

fn (mut e Eval) eval_or_expr(node &flat.Node) !Value {
	signal := e.eval_or_expr_flow(node)!
	if signal.kind == .return_ && signal.values.len > 0 {
		return signal.values[0]
	}
	return flow_value(signal)
}

fn (mut e Eval) eval_or_expr_flow(node &flat.Node) !FlowSignal {
	signal := e.eval_or_expr_flow_raw(node)!
	return e.runtime_typed_expression_flow(signal, e.runtime_or_type(node))
}

fn (mut e Eval) eval_or_expr_flow_raw(node &flat.Node) !FlowSignal {
	left_id := e.child(node, 0)
	left_node := e.node(left_id)
	if left_node.kind == .index && left_node.value != 'range' {
		container_signal := e.eval_expr_flow(e.child(left_node, 0))!
		if container_signal.kind != .normal {
			return container_signal
		}
		container := flow_value(container_signal)
		if container is MapValue {
			index_signal := e.eval_expr_flow_expected(e.child(left_node, 1),
				container.key_type_name)!
			if index_signal.kind != .normal {
				return index_signal
			}
			value, ok := e.map_lookup(container, flow_value(index_signal))
			if ok {
				return value_flow(e.unwrap_option_like(value))
			}
			return e.eval_or_failure(node, container.default_value)
		}
		index_signal := e.eval_expr_flow(e.child(left_node, 1))!
		if index_signal.kind != .normal {
			return index_signal
		}
		index := flow_value(index_signal)
		if !e.value_is_truthy(index) {
			return e.eval_or_failure(node, index)
		}
		value := e.index_value(container, e.unwrap_option_like(index))!
		if e.value_is_truthy(value) {
			return value_flow(e.unwrap_option_like(value))
		}
		return e.eval_or_failure(node, value)
	}
	left_signal := e.eval_expr_flow(left_id)!
	if left_signal.kind != .normal {
		return left_signal
	}
	left := flow_value(left_signal)
	if e.value_is_truthy(left) {
		return FlowSignal{
			values: [e.unwrap_option_like(left)]
		}
	}
	return e.eval_or_failure(node, left)
}

fn (mut e Eval) eval_or_failure(node &flat.Node, value Value) !FlowSignal {
	if node.children_count > 1 && e.node(e.child(node, 1)).kind != .empty {
		or_id := e.child(node, 1)
		or_node := e.node(or_id)
		if or_node.kind == .block {
			e.open_scope()
			if value is StructValue
				&& (value.wrapper == .result || (!e.comptime_mode && value.type_name == eval_type_result)) {
				e.declare_var('err', value.fields['err'] or { void_value() })
			}
			signal := e.eval_block_value_flow_expected(or_node, e.runtime_or_type(node)) or {
				e.close_scope() or {}
				return err
			}
			e.close_scope_for_flow(signal)!
			return signal
		}
		return e.eval_expr_flow_expected(or_id, e.runtime_or_type(node))
	}
	if node.value == '?' || node.value == '!' {
		return FlowSignal{
			kind:   .return_
			values: [value]
		}
	}
	return FlowSignal{
		values: [void_value()]
	}
}

fn (mut e Eval) exec_match(node &flat.Node) !FlowSignal {
	target_id := e.child(node, 0)
	target_signal := e.eval_expr_flow(target_id)!
	if target_signal.kind != .normal {
		return target_signal
	}
	// Match lowering stores a nontrivial subject before testing its branches.
	target := e.adapt_value_to_type_name(flow_value(target_signal), e.infer_expr_type_name(target_id))
	for i in 1 .. node.children_count {
		branch := e.child_node(node, i)
		if branch.kind != .match_branch {
			continue
		}
		cond_count := if branch.value == 'else' { 0 } else { branch.value.int() }
		mut matched := branch.value == 'else'
		mut matched_cond := Value(void_value())
		for j in 0 .. cond_count {
			cond_signal := e.eval_match_condition_flow(e.child(branch, j), target_id, target)!
			if cond_signal.kind != .normal {
				return cond_signal
			}
			cond := flow_value(cond_signal)
			if e.match_condition_matches(target, cond) {
				matched = true
				matched_cond = cond
				break
			}
		}
		if matched {
			e.open_scope()
			if binding := e.smartcast_binding_from_match(target_id, target, matched_cond) {
				e.declare_smartcast_binding(binding)
			}
			signal := e.exec_stmts(e.children(branch)[cond_count..])!
			e.close_scope_for_flow(signal)!
			if signal.kind != .normal {
				return signal
			}
			return normal_flow()
		}
	}
	return normal_flow()
}

fn (mut e Eval) eval_match_value(node &flat.Node) !Value {
	signal := e.eval_match_value_flow(node)!
	if signal.kind == .return_ && signal.values.len > 0 {
		return flow_values_value(signal.values)
	}
	return flow_values_value(signal.values)
}

fn (mut e Eval) eval_match_value_flow(node &flat.Node) !FlowSignal {
	return e.eval_match_value_flow_expected(node, u32(0))
}

fn (mut e Eval) eval_match_value_flow_expected(node &flat.Node, expected_type_id u32) !FlowSignal {
	result_type := if node.typ != 0 {
		e.qualify_expected_type_name(e.current_module_name(), node.typ)
	} else {
		e.runtime_match_type(node)
	}
	target_id := e.child(node, 0)
	target_signal := e.eval_expr_flow(target_id)!
	if target_signal.kind != .normal {
		return target_signal
	}
	// Match lowering stores a nontrivial subject before testing its branches.
	target := e.adapt_value_to_type_name(flow_value(target_signal), e.infer_expr_type_name(target_id))
	for i in 1 .. node.children_count {
		branch := e.child_node(node, i)
		if branch.kind != .match_branch {
			continue
		}
		cond_count := if branch.value == 'else' { 0 } else { branch.value.int() }
		mut matched := branch.value == 'else'
		mut matched_cond := Value(void_value())
		for j in 0 .. cond_count {
			cond_signal := e.eval_match_condition_flow(e.child(branch, j), target_id, target)!
			if cond_signal.kind != .normal {
				return cond_signal
			}
			cond := flow_value(cond_signal)
			if e.match_condition_matches(target, cond) {
				matched = true
				matched_cond = cond
				break
			}
		}
		if matched {
			e.open_scope()
			if binding := e.smartcast_binding_from_match(target_id, target, matched_cond) {
				e.declare_smartcast_binding(binding)
			}
			mut values := []Value{}
			for j in cond_count .. branch.children_count {
				stmt_id := e.child(branch, j)
				stmt := e.node(stmt_id)
				conditional_tail := j + 1 == branch.children_count
					&& stmt.kind in [.if_expr, .match_stmt]
				if (stmt.kind == .expr_stmt && stmt.children_count > 0) || conditional_tail {
					expr_id := if conditional_tail { stmt_id } else { e.child(stmt, 0) }
					expr := e.node(expr_id)
					if expr.kind == .infix && expr.op == .left_shift && e.left_shift_is_array_append(expr) {
						signal := e.exec_stmt(stmt_id)!
						if signal.kind != .normal {
							e.close_scope_for_flow(signal)!
							return signal
						}
						continue
					}
					signal := e.eval_expr_flow_expected(expr_id, expected_type_id)!
					if signal.kind != .normal {
						e.close_scope_for_flow(signal)!
						return signal
					}
					values = flow_values_or_void(signal.values)
				} else {
					signal := e.exec_stmt(stmt_id)!
					if signal.kind != .normal {
						e.close_scope_for_flow(signal)!
						return signal
					}
				}
			}
			e.close_scope()!
			return e.runtime_typed_expression_flow(FlowSignal{
				values: flow_values_or_void(values)
			}, result_type)
		}
	}
	return value_flow(void_value())
}

fn (e &Eval) match_condition_matches(target Value, cond Value) bool {
	if cond is RangeValue {
		return e.value_in(target, cond)
	}
	if cond is TypeValue {
		return e.value_matches_type_name(target, cond.name)
	}
	return e.value_eq(target, cond)
}

fn (e &Eval) smartcast_binding_from_match(target_id flat.NodeId, target Value, cond Value) ?SmartcastBinding {
	if cond !is TypeValue {
		return none
	}
	type_cond := cond as TypeValue
	target_node := e.node(target_id)
	if target_node.kind != .ident {
		return none
	}
	if value := e.smartcast_value(target, type_cond.name) {
		return SmartcastBinding{
			name:      target_node.value
			value:     value
			type_name: e.normalize_type_name(type_cond.name)
		}
	}
	return none
}

fn (mut e Eval) eval_match_condition(cond_id flat.NodeId, target_id flat.NodeId, target Value) !Value {
	return flow_value(e.eval_match_condition_flow(cond_id, target_id, target)!)
}

fn (mut e Eval) eval_match_condition_flow(cond_id flat.NodeId, target_id flat.NodeId, target Value) !FlowSignal {
	cond := e.node(cond_id)
	if cond.kind == .array_init && cond.typ != 0 {
		return value_flow(TypeValue{
			name: e.qualify_nested_type_name(e.current_module_name(), e.comptime_bound_type(cond.typ))
		})
	}
	if e.is_enum_shorthand_expr(cond_id) {
		enum_type_source_id := if target is EnumValue {
			target.type_name
		} else {
			e.match_target_enum_type_name(target_id) or { u32(0) }
		}
		if enum_type_source_id != 0 {
			return e.eval_expr_flow_expected(cond_id, enum_type_source_id)
		}
	}
	if cond.kind == .ident && is_builtin_type_name(cond.source_value_id()) {
		return value_flow(TypeValue{
			name: cond.source_value_id()
		})
	}
	signal := e.eval_expr_flow(cond_id)!
	if signal.kind != .normal {
		return signal
	}
	value := flow_value(signal)
	if value is RangeValue {
		return value_flow(RangeValue{
			...value
			inclusive: true
		})
	}
	return value_flow(value)
}

fn (e &Eval) match_target_enum_type_name(target_id flat.NodeId) ?u32 {
	target := e.node(target_id)
	match target.kind {
		.ident {
			if typ := e.lookup_var_type(target.value_text()) { return typ }
			if target.typ != 0 { return e.normalize_type_name(target.typ) }
		}
		.selector {
			if target.children_count > 0 { return e.type_value_name_from_expr(e.child(target, 0)) }
		}
		else {}
	}
	return none
}

fn (e &Eval) type_value_name_from_expr(id flat.NodeId) ?u32 {
	node := e.node(id)
	match node.kind {
		.ident {
			if e.has_type_name(e.current_module_name(), node.source_value_id()) {
				return e.qualify_type_name(e.current_module_name(), node.source_value_id())
			}
		}
		.selector {
			if node.children_count > 0 {
				left := e.node(e.child(node, 0))
				if left.kind == .ident {
					mod := e.resolve_module_name(left.value)
					if e.has_type_name(mod, node.source_value_id()) {
						return e.qualify_type_name(mod, node.source_value_id())
					}
				}
			}
		}
		else {}
	}
	return none
}

fn (e &Eval) resolve_enum_type_name(type_name_id u32) u32 {
	mut raw := eval_trimmed_source_type_id(type_name_id)
	for flat.source_type_shape(raw).has(.optional) || flat.source_type_shape(raw).has(.pointer) {
		raw = eval_trimmed_source_type_id(flat.source_type_syntax(raw).raw_base())
	}
	mut name := e.normalize_type_name(raw)
	if name == 0 {
		return 0
	}
	if first_alias := e.type_alias_info_in_module(name, e.current_module_name()) {
		mut seen := map[u32]bool{}
		seen[name] = true
		name = e.qualify_declared_type_name(first_alias.module_name, first_alias.file_name,
			first_alias.target)
		for flat.source_type_shape(name).has(.optional)
			|| flat.source_type_shape(name).has(.pointer) {
			name = eval_trimmed_source_type_id(flat.source_type_syntax(name).raw_base())
		}
		for name != 0 && name !in seen {
			seen[name] = true
			if alias := e.type_alias_info_in_module(name, e.current_module_name()) {
				name = e.qualify_declared_type_name(alias.module_name, alias.file_name, alias.target)
				for flat.source_type_shape(name).has(.optional)
					|| flat.source_type_shape(name).has(.pointer) {
					name = eval_trimmed_source_type_id(flat.source_type_syntax(name).raw_base())
				}
			} else {
				break
			}
		}
	}
	return name
}

fn (mut e Eval) enum_field_error(enum_type_name_id u32, field string) ?IError {
	if e.deferred_enum_fields.len == 0 && e.pending_enums.len == 0 {
		return none
	}
	resolved := e.resolve_enum_type_name(enum_type_name_id)
	syntax := flat.source_type_syntax(resolved)
	raw_mod := if flat.source_type_shape(resolved).has(.dotted) {
		flat.source_type_name(syntax.qualifier())
	} else {
		e.current_module_name()
	}
	mod := e.resolve_module_name(raw_mod)
	unqual := flat.source_type_name(syntax.unqualified())
	enum_key := '${mod}.${unqual}'
	mut names := [field]
	plain := if field.starts_with('@') { field[1..] } else { field }
	if vtoken.Token.from_string_tinyv(plain).is_keyword() {
		names << if field.starts_with('@') { plain } else { '@' + field }
	}
	for name in names {
		if idx := e.pending_enums[enum_key] {
			if '${unqual}.${name}' !in e.consts[mod] && name !in e.deferred_enum_fields[enum_key] {
				e.evaluate_enum_fields(e.enum_inits[idx], name) or { return err }
			}
		}
		if failure := e.deferred_enum_fields[enum_key][name] {
			if !failure.from_c { return error(failure.reason) }
			return IError(CInteropError{
				detail:  'v.eval: C-backed enum field `${enum_key}.${name}` is not supported (${failure.reason})'
				c_value: e.comptime_mode
			})
		}
	}
	return none
}

fn (mut e Eval) lookup_enum_value(enum_type_name_id u32, field string) ?Value {
	resolved := e.resolve_enum_type_name(enum_type_name_id)
	syntax := flat.source_type_syntax(resolved)
	mod := if flat.source_type_shape(resolved).has(.dotted) {
		flat.source_type_name(syntax.qualifier())
	} else {
		e.current_module_name()
	}
	mut fields := [field]
	plain := if field.starts_with('@') { field[1..] } else { field }
	if vtoken.Token.from_string_tinyv(plain).is_keyword() {
		fields << if field.starts_with('@') { plain } else { '@' + field }
	}
	for name in fields {
		enum_key := '${flat.source_type_name(syntax.unqualified())}.${name}'
		if value := e.lookup_const(mod, enum_key) {
			return e.enum_value(e.qualify_type_name(mod, resolved), value)
		}
	}
	return none
}

fn (e &Eval) enum_value(type_name_id u32, value Value) Value {
	return EnumValue{ type_name: e.normalize_type_name(type_name_id), value: e.value_as_int(value) or { i64(0) } }
}

fn (mut e Eval) maybe_call_builtin(module_name string, fn_name string, args []Value) !MaybeValue {
	if !e.comptime_mode {
		sync_value := e.maybe_call_runtime_sync_builtin(module_name, fn_name, args)!
		if sync_value.found { return sync_value }
		host_time := e.maybe_call_runtime_time_builtin(module_name, fn_name, args)!
		if host_time.found { return host_time }
		memory := e.maybe_call_memory_builtin(module_name, fn_name, args)!
		if memory.found { return memory }
		if module_name == 'C' {
			dirs_value := e.maybe_call_runtime_dirs_builtin(fn_name, args)!
			if dirs_value.found { return dirs_value }
			if fn_name == 'writev' { return e.runtime_os_writev(args) }
			bits_value := e.maybe_call_runtime_bits_builtin(fn_name, args)!
			if bits_value.found { return bits_value }
			native_value := e.maybe_call_runtime_native_builtin(fn_name, args)!
			if native_value.found { return native_value }
			process_value := e.maybe_call_runtime_process_c_builtin(fn_name, args)!
			if process_value.found { return process_value }
			atomic_value := e.maybe_call_atomic_builtin(fn_name, args)!
			if atomic_value.found { return atomic_value }
			return IError(CInteropError{ detail: 'v.eval: unsupported native function `C.${fn_name}` in `${e.current_function_label()}`' })
		}
	}
	if module_name in ['', 'main', 'builtin', e.current_module_name()] {
		if e.comptime_mode && fn_name in ['print', 'println', 'eprint', 'eprintln'] {
			return error('vmeta: output operation `${fn_name}` is not available at compile time')
		}
		match fn_name {
			'exit' {
				if e.comptime_mode {
					return error('vmeta: host operation `exit` is not available at compile time')
				}
				status := int(e.value_as_int(args[0] or { Value(i64(0)) })!)
				return IError(RuntimeExit{ status: status })
			}
			'isnil' {
				value := args[0] or { return reference_error('v.eval: isnil expects a pointer') }
				if value is ReferenceValue {
					return MaybeValue{ found: true, value: Value(is_nil_reference(value)) }
				}
				return reference_error('v.eval: isnil expects a pointer')
			}
			'error', 'error_with_code' {
				if args.len == 0 || args[0] !is string {
					return error('vmeta: `${fn_name}` expects an error message')
				}
				return MaybeValue{
					found: true
					value: StructValue{
						type_name: if e.comptime_mode {
							comptime_builtin_message_error
						} else {
							flat.source_type_id('MessageError')
						}
						fields:    {
							'msg':  args[0]
							'code': if args.len > 1 { args[1] } else { Value(i64(0)) }
						}
					}
				}
			}
			'print' {
				if args.len > 0 {
					e.write_stdout(e.display_string(args[0])!)
				}
				return MaybeValue{
					found: true
					value: void_value()
				}
			}
			'println' {
				if args.len > 0 {
					e.write_stdout(e.display_string(args[0])! + '\n')
				} else {
					e.write_stdout('\n')
				}
				return MaybeValue{
					found: true
					value: void_value()
				}
			}
			'eprint' {
				if args.len > 0 {
					e.write_stderr(e.display_string(args[0])!)
				}
				return MaybeValue{
					found: true
					value: void_value()
				}
			}
			'eprintln' {
				if args.len > 0 {
					e.write_stderr(e.display_string(args[0])! + '\n')
				} else {
					e.write_stderr('\n')
				}
				return MaybeValue{
					found: true
					value: void_value()
				}
			}
			'int_str', 'i64_str', 'u64_str' {
				return MaybeValue{
					found: true
					value: Value(e.value_as_int(args[0] or { Value(i64(0)) })!.str())
				}
			}
			'str' {
				return MaybeValue{
					found: true
					value: Value(e.display_string(args[0] or { void_value() })!)
				}
			}
			'string__clone', 'string__clone_static' {
				// Ownership transforms insert a clone around string reads; in the
				// compile-time evaluator values are immutable, so return it as is.
				return MaybeValue{
					found: true
					value: args[0] or { Value('') }
				}
			}
			'panic' {
				return IError(RuntimePanic{
					message: e.display_string(args[0] or { Value('panic') })!
				})
			}
			else {}
		}
	}
	if module_name == 'os' {
		return e.maybe_call_os_builtin(fn_name, args)
	}
	if module_name == 'strconv' && fn_name in ['common_parse_int', 'parse_int'] {
		return e.call_signed_integer_parser(fn_name, args)
	}
	if module_name == 'strconv' && fn_name == 'atof64' {
		return e.call_float_parser(args)
	}
	return MaybeValue{}
}

fn (e &Eval) call_signed_integer_parser(fn_name string, args []Value) !MaybeValue {
	expected_args := if fn_name == 'parse_int' { 3 } else { 5 }
	if args.len != expected_args {
		return error('v.eval: strconv.${fn_name} expects ${expected_args} arguments')
	}
	input := e.expect_string_arg(args, 0)!
	base := int(e.value_as_int(args[1])!)
	bit_size := int(e.value_as_int(args[2])!)
	width := if bit_size == 0 {
		int(e.sizeof_type_layout(flat.source_type_int, 'builtin', []).size) * 8
	} else {
		bit_size
	}
	// The evaluator stores integers as i64, so it cannot compare the parser's u64 cutoff.
	mut parsed := i64(0)
	if fn_name == 'parse_int' {
		parsed = strconv.parse_int(input, base, width) or { return signed_parser_error(err, e.comptime_mode) }
	} else {
		error_on_non_digit := e.value_as_bool(args[3])!
		error_on_high_digit := e.value_as_bool(args[4])!
		parsed = strconv.common_parse_int(input, base, width, error_on_non_digit, error_on_high_digit) or {
			return signed_parser_error(err, e.comptime_mode)
		}
	}
	return MaybeValue{
		found: true
		value: e.adapt_value_to_type_name(Value(parsed), flat.source_type_id('!i64'))
	}
}

// signed_parser_error is the evaluator's Result value for a host parser error.
fn signed_parser_error(err IError, comptime_mode bool) MaybeValue {
	return MaybeValue{
		found: true
		value: StructValue{
			type_name: eval_type_result
			wrapper:   .result
			fields:    {
				'is_error': Value(true)
				'err':      Value(StructValue{
					type_name: if comptime_mode {
						comptime_builtin_message_error
					} else {
						flat.source_type_id('MessageError')
					}
					fields:    {
						'msg':  Value(err.msg())
						'code': Value(i64(err.code()))
					}
				})
				'data':     void_value()
			}
		}
	}
}

fn (mut e Eval) maybe_call_os_builtin(fn_name string, args []Value) !MaybeValue {
	if e.comptime_mode {
		return error('vmeta: host operation `os.${fn_name}` is not available at compile time')
	}
	match fn_name {
		'exec' {
			if args.len == 0 || args[0] !is ArrayValue {
				return error('v.eval: os.exec expects an argument array')
			}
			array := args[0] as ArrayValue
			mut command := []string{cap: array.array_len()}
			for value in e.array_values(array)! {
				command << e.value_string(value)
			}
			return MaybeValue{
				found: true
				value: os_result_value(os.exec(command))
			}
		}
		'execute' {
			cmd := e.expect_string_arg(args, 0)!
			return MaybeValue{
				found: true
				value: os_result_value(os.exec(if os.user_os() == 'windows' {
					['cmd.exe', '/d', '/s', '/c', cmd]
				} else {
					['sh', '-c', cmd]
				}))
			}
		}
		'user_os' {
			return MaybeValue{
				found: true
				value: Value(os.user_os())
			}
		}
		'getenv' {
			return MaybeValue{
				found: true
				value: Value(os.getenv(e.expect_string_arg(args, 0)!))
			}
		}
		'temp_dir' {
			return MaybeValue{
				found: true
				value: Value(os.temp_dir())
			}
		}
		'getpid' {
			return MaybeValue{
				found: true
				value: Value(i64(os.getpid()))
			}
		}
		'join_path' {
			parts := args.map(e.value_string(it))
			if parts.len == 0 {
				return MaybeValue{
					found: true
					value: Value('')
				}
			}
			return MaybeValue{
				found: true
				value: Value(os.join_path(parts[0], ...parts[1..]))
			}
		}
		'join_path_single' {
			a := e.expect_string_arg(args, 0)!
			b := e.expect_string_arg(args, 1)!
			return MaybeValue{
				found: true
				value: Value(os.join_path_single(a, b))
			}
		}
		'dir' {
			return MaybeValue{
				found: true
				value: Value(os.dir(e.expect_string_arg(args, 0)!))
			}
		}
		'is_dir' {
			return MaybeValue{
				found: true
				value: Value(os.is_dir(e.expect_string_arg(args, 0)!))
			}
		}
		'exists' {
			return MaybeValue{
				found: true
				value: Value(os.exists(e.expect_string_arg(args, 0)!))
			}
		}
		'quoted_path' {
			return MaybeValue{
				found: true
				value: Value(os.quoted_path(e.expect_string_arg(args, 0)!))
			}
		}
		else {
			return e.maybe_call_runtime_os_builtin(fn_name, args)
		}
	}
}

fn os_result_value(result os.Result) Value {
	return StructValue{
		type_name: flat.source_type_id('os.Result')
		fields:    {
			'exit_code': Value(i64(result.exit_code))
			'output':    Value(result.output)
		}
	}
}

fn (mut e Eval) call_value_method(receiver Value, receiver_type_name_id u32, method_name string, args []Value) !MethodCallResult {
	if !e.comptime_mode && receiver !is ReferenceValue {
		time_method := e.maybe_call_runtime_time_method(receiver, receiver_type_name_id, method_name, args)!
		if time_method.found { return time_method.result }
	}
	if !e.comptime_mode && receiver is StructValue {
		sync_method := e.maybe_call_runtime_sync_method(receiver, method_name, args)!
		if sync_method.found { return sync_method.result }
		process_method := e.maybe_call_runtime_process_method(receiver, method_name, args)!
		if process_method.found { return process_method.result }
		os_method := e.maybe_call_runtime_os_method(receiver, method_name, args)!
		if os_method.found {
			if method_name == 'close' && receiver.type_name == flat.source_type_id('os.File') {
				mut closed := receiver
				closed.fields = receiver.fields.clone()
				closed.fields['is_opened'] = Value(false)
				return MethodCallResult{ value: os_method.value, receiver_changed: true, receiver: closed }
			}
			return MethodCallResult{ value: os_method.value, receiver: receiver }
		}
	}
	if receiver is ReferenceValue {
		if !e.comptime_mode {
			pointer_method := e.maybe_call_pointer_method(receiver, method_name, args)!
			if pointer_method.found {
				return MethodCallResult{ value: pointer_method.value, receiver: receiver }
			}
		}
		typ := e.normalize_type_name(receiver.type_name)
		if !e.comptime_mode && (typ in [flat.source_type_id('os.File'),
			flat.source_type_id('os.Process'), flat.source_type_id('time.StopWatch'),
			flat.source_type_id('time.Time'), flat.source_type_id('sync.Mutex'),
			flat.source_type_id('sync.RwMutex'), flat.source_type_id('sync.Semaphore')]
			|| (typ == flat.source_type_string && method_name == 'free')) {
			result := e.call_value_method(e.reference_read(receiver)!, typ, method_name, args)!
			if result.receiver_changed { e.reference_write(receiver, result.receiver)! }
			return MethodCallResult{ value: result.value, receiver: receiver }
		}
		if target := e.resolve_method_target(typ, method_name) {
			return e.call_method_target(receiver, target, args)
		}
		result := e.call_value_method(e.reference_read(receiver)!, e.dereferenced_type_name(receiver.type_name), method_name, args)!
		if result.receiver_changed { e.reference_write(receiver, result.receiver)! }
		return MethodCallResult{ value: result.value, receiver: receiver, mutated_args: result.mutated_args }
	}
	static_type_name := e.normalize_type_name(receiver_type_name_id)
	if receiver is i64 && custom_integer_width(static_type_name) > 0
		&& ((method_name in ['hex', 'bin'] && args.len == 0) || (method_name == 'str_base' && args.len == 1)) {
		base := match method_name {
			'hex' { 16 }
			'bin' { 2 }
			else { int(e.value_as_int(args[0])!) }
		}
		if base < 2 || base > 36 { return error('v.eval: invalid integer base') }
		text := format_custom_integer(receiver, custom_integer_width(static_type_name), base)
		return MethodCallResult{ value: Value(text), receiver: receiver }
	}
	if receiver is StructValue
		&& receiver.type_name in [comptime_builtin_message_error, flat.source_type_id('MessageError'),
			flat.source_type_id('builtin.MessageError')]
		&& method_name in ['msg', 'code'] && args.len == 0 {
		return MethodCallResult{ value: receiver.fields[method_name] or { void_value() }, receiver: receiver }
	}
	if e.comptime_mode && method_name == 'str' && args.len == 0 {
		if !is_builtin_str_receiver_type_name(static_type_name) {
			if target := e.comptime_string_method(static_type_name) {
				if target.module_name != 'builtin' {
					result := e.call_method_target(receiver, target, args)!
					if result.value is string && result.value.len > comptime_string_max_len {
						return error('vmeta: compile-time string exceeds the 16 MiB value limit')
					}
					return result
				}
			}
		}
		return MethodCallResult{ value: Value(e.comptime_display_string(receiver, static_type_name)!), receiver: receiver }
	}
	if value := e.direct_builtin_str_method_value(receiver, static_type_name, method_name, args) {
		return MethodCallResult{
			value:    value
			receiver: receiver
		}
	}
	if !e.comptime_mode && receiver is string && static_type_name in [u32(0), flat.source_type_string] {
		memory_method := e.maybe_call_string_memory_method(receiver, method_name, args)!
		if memory_method.found { return memory_method.result }
		method := e.maybe_call_runtime_string_method(receiver, method_name, args)!
		if method.found { return MethodCallResult{ value: method.value, receiver: receiver } }
	}
	if receiver is InterfaceValue {
		if target := e.resolve_method_target(receiver.concrete_type, method_name) {
			result := e.call_method_target(*receiver.payload, target, args)!
			if result.receiver_changed {
				return MethodCallResult{
					value:            result.value
					receiver_changed: true
					receiver:         InterfaceValue{
						type_name:     receiver.type_name
						concrete_type: receiver.concrete_type
						payload:       new_value_reference(result.receiver)
					}
					mutated_args:     result.mutated_args
				}
			}
			return result
		}
		if target := e.resolve_method_target(receiver.type_name, method_name) {
			return e.call_method_target(receiver, target, args)!
		}
		result := e.call_value_method(*receiver.payload, receiver.concrete_type, method_name, args)!
		if result.receiver_changed {
			return MethodCallResult{
				value:            result.value
				receiver_changed: true
				receiver:         InterfaceValue{
					type_name:     receiver.type_name
					concrete_type: receiver.concrete_type
					payload:       new_value_reference(result.receiver)
				}
				mutated_args:     result.mutated_args
			}
		}
		return result
	}
	if static_type_name != 0 {
		if target := e.resolve_method_target(static_type_name, method_name) {
			return e.call_method_target(receiver, target, args)!
		}
	}
	if receiver is EnumValue || receiver is SumValue {
		if target := e.resolve_method_target(comptime_nominal_value_type(receiver), method_name) {
			return e.call_method_target(receiver, target, args)!
		}
	}
	if value := e.direct_str_method_value(receiver, method_name, args) {
		return MethodCallResult{
			value:    value
			receiver: receiver
		}
	}
	if receiver is string {
		value := e.call_string_method(receiver, method_name, args)!
		return MethodCallResult{
			value:    value
			receiver: receiver
		}
	}
	if receiver is EnumValue && method_name in ['has', 'all', 'set', 'clear', 'toggle', 'set_all',
		'clear_all'] {
		return e.call_enum_flag_method(receiver, method_name, args)
	}
	if receiver is ArrayValue {
		if is_array_mutating_method(method_name) {
			return e.call_array_mutating_method(receiver, method_name, args)
		}
		value := e.call_array_method(receiver, method_name, args)!
		return MethodCallResult{
			value:    value
			receiver: receiver
		}
	}
	if receiver is MapValue {
		if method_name == 'move' { return move_map_value(receiver) }
		value := e.call_map_method(receiver, method_name, args)!
		return MethodCallResult{
			value:            value
			receiver_changed: method_name in ['clear', 'delete']
			receiver:         if method_name == 'reserve' { Value(receiver) } else { value }
		}
	}
	if receiver is StructValue {
		if target := e.resolve_method_target(receiver.type_name, method_name) {
			return e.call_method_target(receiver, target, args)!
		}
	}
	if receiver is SumValue {
		result := e.call_value_method(receiver.payload, receiver.variant_name, method_name, args)!
		if result.receiver_changed {
			return MethodCallResult{
				value:            result.value
				receiver_changed: true
				receiver:         SumValue{
					type_name:    receiver.type_name
					variant_name: receiver.variant_name
					payload:      new_value_reference(result.receiver)
				}
				mutated_args:     result.mutated_args
			}
		}
		return result
	}
	return error('v.eval: unsupported method `${method_name}` on `${e.runtime_type_name(receiver)}` in `${e.current_function_label()}`')
}

fn (mut e Eval) direct_builtin_str_method_value(receiver Value, static_type_name_id u32, method_name string, args []Value) ?Value {
	if !is_builtin_str_receiver_type_name(static_type_name_id) {
		return none
	}
	if method_name == 'str' && args.len == 0 {
		return Value(e.comptime_display_string(receiver, static_type_name_id) or { return none })
	}
	return none
}

fn (mut e Eval) direct_str_method_value(receiver Value, method_name string, args []Value) ?Value {
	if method_name != 'str' || args.len != 0 {
		return none
	}
	match receiver {
		bool, i64, f64, string, EnumValue {
			return Value(e.value_string(receiver))
		}
		StructValue {
			if _ := e.resolve_method_target(receiver.type_name, 'str') {
				return none
			}
			return Value(e.default_struct_string(receiver))
		}
		else {}
	}

	return none
}

fn is_builtin_str_receiver_type_name(name_id u32) bool {
	return name_id in [flat.source_type_bool, flat.source_type_int, flat.source_type_i8,
		flat.source_type_i16, flat.source_type_i32, flat.source_type_i64, flat.source_type_isize,
		flat.source_type_u8, flat.source_type_u16, flat.source_type_u32, flat.source_type_u64,
		flat.source_type_uint, flat.source_type_f32, flat.source_type_f64, flat.source_type_rune,
		flat.source_type_char, flat.source_type_string]
}

fn (mut e Eval) call_method_target(receiver Value, target FunctionDef, args []Value) !MethodCallResult {
	mut call_args := []Value{}
	call_args << receiver
	call_args << args
	result := e.call_function(target.module_name, target.name, call_args)!
	mut value := Value(void_value())
	if result.values.len == 1 {
		value = result.values[0]
	} else {
		value = TupleValue{
			values: result.values
		}
	}
	mut updated_receiver := receiver
	mut receiver_changed := false
	if 0 in result.mutated_args {
		receiver_changed = true
		updated_receiver = result.mutated_args[0] or { receiver }
	}
	mut mutated_args := map[int]Value{}
	for arg_index, mutated_value in result.mutated_args {
		if arg_index > 0 {
			mutated_args[arg_index - 1] = mutated_value
		}
	}
	return MethodCallResult{
		value:            value
		receiver_changed: receiver_changed
		receiver:         updated_receiver
		mutated_args:     mutated_args
	}
}

fn (e &Eval) resolve_method_target(type_name_id u32, method_name string) ?FunctionDef {
	if target := e.generic_method_target(type_name_id, method_name) { return target }
	syntax := flat.source_type_syntax(type_name_id)
	type_name := flat.source_type_name(type_name_id)
	short_type := flat.source_type_name(syntax.unqualified())
	module_name := if flat.source_type_shape(type_name_id).has(.dotted) {
		flat.source_type_name(syntax.qualifier())
	} else {
		e.current_module_name()
	}
	names := ['${type_name}.${method_name}', '${short_type}.${method_name}']
	if module_name in e.functions {
		for name in names {
			if name in e.functions[module_name] {
				return e.functions[module_name][name]
			}
		}
	}
	for mod in e.functions.keys() {
		for name in names {
			if name in e.functions[mod] {
				return e.functions[mod][name]
			}
		}
	}
	return none
}

fn (e &Eval) infix_operator_call_info(left Value, op flat.Op) ?InfixOperatorCallInfo {
	type_name := e.infix_operator_receiver_type_name(left)
	if type_name == 0 {
		return none
	}
	if op_name := infix_operator_symbol(op) {
		if target := e.resolve_method_target(type_name, op_name) {
			return InfixOperatorCallInfo{
				target: target
			}
		}
	}
	match op {
		.gt {
			if target := e.resolve_method_target(type_name, '<') {
				return InfixOperatorCallInfo{
					target:  target
					reverse: true
				}
			}
		}
		.ge {
			if target := e.resolve_method_target(type_name, '<') {
				return InfixOperatorCallInfo{
					target: target
					negate: true
				}
			}
		}
		.le {
			if target := e.resolve_method_target(type_name, '<') {
				return InfixOperatorCallInfo{
					target:  target
					reverse: true
					negate:  true
				}
			}
		}
		.ne {
			if target := e.resolve_method_target(type_name, '==') {
				return InfixOperatorCallInfo{
					target: target
					negate: true
				}
			}
		}
		else {}
	}

	return none
}

fn (e &Eval) infix_operator_receiver_type_name(value Value) u32 {
	return match value {
		StructValue { value.type_name }
		else { u32(0) }
	}
}

fn infix_operator_symbol(op flat.Op) ?string {
	return match op {
		.plus { '+' }
		.minus { '-' }
		.mul { '*' }
		.power { '**' }
		.div { '/' }
		.mod { '%' }
		.eq { '==' }
		.ne { '!=' }
		.lt { '<' }
		.gt { '>' }
		.le { '<=' }
		.ge { '>=' }
		else { none }
	}
}

fn (mut e Eval) apply_infix_operator_overload(op flat.Op, left Value, right Value) !MaybeValue {
	if call_info := e.infix_operator_call_info(left, op) {
		mut receiver := left
		mut arg := right
		if call_info.reverse {
			receiver = right
			arg = left
		}
		result := e.call_method_target(receiver, call_info.target, [arg])!
		mut value := result.value
		if call_info.negate {
			value = Value(!e.value_as_bool(value)!)
		}
		return MaybeValue{
			found: true
			value: value
		}
	}
	return MaybeValue{}
}

fn (mut e Eval) call_string_method(receiver string, method_name string, args []Value) !Value {
	if !e.comptime_mode {
		method := e.maybe_call_runtime_string_method(receiver, method_name, args)!
		if method.found { return method.value }
	}
	if method_name in ['int', 'i8', 'i16', 'i32', 'i64'] {
		if target := e.resolve_method_target(flat.source_type_string, method_name) {
			result := e.call_method_target(Value(receiver), target, args)!
			return result.value
		}
	}
	match method_name {
		// string.int() accepts `1_000`; strconv.parse_int rejects underscores in base 10.
		'int' {
			return Value(strconv.common_parse_int(receiver, 10, 64, true, false) or { i64(0) })
		}
		'i64' {
			return Value(strconv.common_parse_int(receiver, 10, 64, true, false) or { i64(0) })
		}
		'f32' {
			return Value(f64(receiver.f32()))
		}
		'f64' {
			return Value(receiver.f64())
		}
		'str' {
			return Value(receiver)
		}
		'contains' {
			return Value(receiver.contains(e.expect_string_arg(args, 0)!))
		}
		'starts_with' {
			return Value(receiver.starts_with(e.expect_string_arg(args, 0)!))
		}
		'ends_with' {
			return Value(receiver.ends_with(e.expect_string_arg(args, 0)!))
		}
		'all_after_last' {
			return Value(receiver.all_after_last(e.expect_string_arg(args, 0)!))
		}
		'all_before_last' {
			return Value(receiver.all_before_last(e.expect_string_arg(args, 0)!))
		}
		'trim_space' {
			return Value(receiver.trim_space())
		}
		else {
			return error('v.eval: unsupported string method `${method_name}`')
		}
	}
}

fn (mut e Eval) call_array_method(receiver ArrayValue, method_name string, args []Value) !Value {
	if method_name == 'str' && receiver.packed_type != 0 {
		return Value(e.display_string(receiver)!)
	}
	if method_name == 'clone' { return e.array_clone(receiver) }
	values := e.array_values(receiver)!
	match method_name {
		'reverse' {
			mut reversed := values.clone()
			reversed.reverse_in_place()
			return ArrayValue{
				elem_type_name: receiver.elem_type_name
				values:         reversed
			}
		}
		'first' {
			if values.len == 0 {
				return error('v.eval: array.first on empty array')
			}
			return values[0]
		}
		'last' {
			if values.len == 0 {
				return error('v.eval: array.last on empty array')
			}
			return values[values.len - 1]
		}
		'contains' {
			return Value(values.any(e.value_eq(it, args[0] or { void_value() })))
		}
		'index' {
			needle := args[0] or { void_value() }
			for i, item in values {
				if e.value_eq(item, needle) {
					return Value(i64(i))
				}
			}
			return Value(i64(-1))
		}
		'join' {
			sep := e.expect_string_arg(args, 0) or { '' }
			return Value(values.map(e.value_string(it)).join(sep))
		}
		else {
			return error('v.eval: unsupported array method `${method_name}`')
		}
	}
}

fn (mut e Eval) call_map_method(receiver MapValue, method_name string, args []Value) !Value {
	match method_name {
		'reserve' {
			if e.comptime_mode {
				return error('v.eval: unsupported map method `${method_name}`')
			}
			if args.len != 1 { return error('v.eval: map.reserve expects one argument') }
			requested := u64(u32(e.value_as_int(args[0])!))
			max_capacity := if e.sizeof_type_name(flat.source_type_int) == 4 {
				u64(0x7fffffff)
			} else {
				u64(0x7fffffffffffffff)
			}
			if requested > max_capacity { return error('map.reserve: max_int will be exceeded') }
			// Managed maps allocate entries lazily and expose no capacity. A reservation
			// leaves their contents and shared storage intact without allocating spare slots.
			return void_value()
		}
		'keys' {
			return e.map_keys(receiver)
		}
		'values' {
			return e.map_values(receiver)
		}
		'clone' {
			return e.map_clone(receiver)
		}
		'clear' {
			mut storage := receiver.map_storage()
			storage.entries.clear()
			storage.index.clear()
			return MapValue{ ...receiver, entries: []MapEntry{} }
		}
		'delete' {
			if args.len == 0 {
				return receiver
			}
			return e.map_delete_value(receiver, args[0])
		}
		else {
			return error('v.eval: unsupported map method `${method_name}`')
		}
	}
}

fn (mut e Eval) apply_infix(op flat.Op, left Value, right Value) !Value {
	if left is WideInteger || right is WideInteger { return wide_infix(op, left, right) }
	if left is ReferenceValue && right is ReferenceValue {
		if op == .minus { return Value(e.reference_difference(left, right)!) }
		if op in [.lt, .le, .gt, .ge] {
			order := e.reference_compare(left, right)!
			return Value(match op {
				.lt { order < 0 }
				.le { order <= 0 }
				.gt { order > 0 }
				else { order >= 0 }
			})
		}
	}
	if left is ReferenceValue && right is i64 && op in [.plus, .minus] {
		return e.reference_offset(left, if op == .plus { right } else { -right })
	}
	if right is ReferenceValue && left is i64 && op == .plus {
		return e.reference_offset(right, left)
	}
	if (left is ReferenceValue || right is ReferenceValue) && op !in [.eq, .ne] {
		return reference_error('v.eval: pointer operation `${op}` is not supported')
	}
	overloaded := e.apply_infix_operator_overload(op, left, right)!
	if overloaded.found {
		return overloaded.value
	}
	match op {
		.plus {
			if left is string || right is string {
				if e.comptime_mode && e.value_string(left).len + e.value_string(right).len > 16 * 1024 * 1024 {
					return error('vmeta: compile-time string exceeds the 16 MiB value limit')
				}
				return Value(e.value_string(left) + e.value_string(right))
			}
			if left is f64 || right is f64 {
				return Value(e.value_as_f64(left)! + e.value_as_f64(right)!)
			}
			return Value(e.value_as_int(left)! + e.value_as_int(right)!)
		}
		.minus {
			if left is f64 || right is f64 {
				return Value(e.value_as_f64(left)! - e.value_as_f64(right)!)
			}
			return Value(e.value_as_int(left)! - e.value_as_int(right)!)
		}
		.mul {
			if left is f64 || right is f64 {
				return Value(e.value_as_f64(left)! * e.value_as_f64(right)!)
			}
			return Value(e.value_as_int(left)! * e.value_as_int(right)!)
		}
		.power {
			if left is f64 || right is f64 {
				return Value(math.pow(e.value_as_f64(left)!, e.value_as_f64(right)!))
			}
			return Value(eval_integer_power(e.value_as_int(left)!, e.value_as_int(right)!))
		}
		.div {
			if left is f64 || right is f64 {
				return Value(e.value_as_f64(left)! / e.value_as_f64(right)!)
			}
			rhs := e.value_as_int(right)!
			if rhs == 0 {
				return error('v.eval: division by zero')
			}
			return Value(e.value_as_int(left)! / rhs)
		}
		.mod {
			rhs := e.value_as_int(right)!
			if rhs == 0 {
				return error('v.eval: remainder by zero')
			}
			return Value(e.value_as_int(left)! % rhs)
		}
		.eq {
			return Value(e.value_eq(left, right))
		}
		.ne {
			return Value(!e.value_eq(left, right))
		}
		.lt {
			return Value(e.compare_values(left, right) < 0)
		}
		.gt {
			return Value(e.compare_values(left, right) > 0)
		}
		.le {
			return Value(e.compare_values(left, right) <= 0)
		}
		.ge {
			return Value(e.compare_values(left, right) >= 0)
		}
		.amp {
			return Value(e.value_as_int(left)! & e.value_as_int(right)!)
		}
		.pipe {
			return Value(e.value_as_int(left)! | e.value_as_int(right)!)
		}
		.xor {
			return Value(e.value_as_int(left)! ^ e.value_as_int(right)!)
		}
		.left_shift {
			mut result := e.value_as_int(left)!
			shift := e.value_as_int(right)!
			if e.comptime_mode && (shift < 0 || shift >= 64) {
				return error('vmeta: shift count ${shift} is outside the integer width')
			}
			for _ in 0 .. int(shift) {
				result *= 2
			}
			return Value(result)
		}
		.right_shift {
			return Value(e.value_as_int(left)! >> e.value_as_int(right)!)
		}
		.right_shift_unsigned {
			return Value(i64(u64(e.value_as_int(left)!) >>> e.value_as_int(right)!))
		}
		else {
			return error('v.eval: unsupported infix operator `${op}`')
		}
	}
}

@[ignore_overflow]
fn eval_integer_power(base i64, exponent i64) i64 {
	if exponent < 0 {
		if base == 0 {
			return -1
		}
		if base != 1 && base != -1 {
			return 0
		}
		return if exponent & 1 != 0 { base } else { 1 }
	}
	mut value := i64(1)
	mut power := base
	mut remaining := exponent
	for remaining > 0 {
		if remaining & 1 != 0 {
			value *= power
		}
		power *= power
		remaining >>= 1
	}
	return value
}

fn (e &Eval) value_in(left Value, right Value) bool {
	match right {
		ArrayValue {
			return (e.array_values(right) or { return false }).any(e.value_eq(it, left))
		}
		MapValue {
			return e.map_contains_key(right, left)
		}
		string {
			return right.contains(e.value_string(left))
		}
		RangeValue {
			v := e.value_as_int(left) or { return false }
			if right.inclusive {
				return v >= right.start && v <= right.end
			}
			return v >= right.start && v < right.end
		}
		else {
			return false
		}
	}
}

fn (e &Eval) compare_values(left Value, right Value) int {
	if left is string && right is string {
		return left.compare(right)
	}
	if (left is i64 || left is EnumValue) && (right is i64 || right is EnumValue) {
		li := e.value_as_int(left) or { 0 }
		ri := e.value_as_int(right) or { 0 }
		if li < ri {
			return -1
		}
		if li > ri {
			return 1
		}
		return 0
	}
	lf := e.value_as_f64(left) or { 0.0 }
	rf := e.value_as_f64(right) or { 0.0 }
	if lf < rf {
		return -1
	}
	if lf > rf {
		return 1
	}
	return 0
}

fn (e &Eval) value_eq(left Value, right Value) bool {
	match left {
		ReferenceValue { return right is ReferenceValue && e.references_equal(left, right) }
		bool {
			return right is bool && left == right
		}
		i64 {
			if right is f64 {
				return f64(left) == right
			}
			return e.value_as_int(right) or { return false } == left
		}
		EnumValue {
			if right is EnumValue {
				return e.type_name_matches(left.type_name, right.type_name)
					&& left.value == right.value
			}
			return e.value_as_int(right) or { return false } == left.value
		}
		f64 {
			return e.value_as_f64(right) or { return false } == left
		}
		string {
			return right is string && left == right
		}
		VoidValue {
			return right is VoidValue
		}
		TypeValue {
			return right is TypeValue && left.name == right.name
		}
		ModuleValue {
			return right is ModuleValue && left.name == right.name
		}
		ArrayValue {
			if right !is ArrayValue {
				return false
			}
			right_arr := right as ArrayValue
			if left.array_len() != right_arr.array_len() {
				return false
			}
			for i in 0 .. left.array_len() {
				item := e.array_element_value(left, i) or { return false }
				other := e.array_element_value(right_arr, i) or { return false }
				if !e.value_eq(item, other) {
					return false
				}
			}
			return true
		}
		MapValue {
			if right !is MapValue { return false }
			if left.map_storage().entries.len != right.map_storage().entries.len { return false }
			for entry in left.map_entries() {
				value, found := e.map_lookup(right, entry.key)
				if !found || !e.value_eq(entry.value, value) { return false }
			}
			return true
		}
		StructValue {
			if right !is StructValue {
				return false
			}
			right_struct := right as StructValue
			if left.type_name != right_struct.type_name
				|| left.fields.len != right_struct.fields.len {
				return false
			}
			for name, value in left.fields {
				right_value := right_struct.fields[name] or { return false }
				if !e.value_eq(value, right_value) {
					return false
				}
			}
			return true
		}
		SumValue {
			return right is SumValue && left.type_name == right.type_name
				&& left.variant_name == right.variant_name
				&& e.value_eq(left.payload, right.payload)
		}
		InterfaceValue {
			if right is InterfaceValue {
				return left.concrete_type == right.concrete_type
					&& e.value_eq(*left.payload, *right.payload)
			}
			return e.value_eq(*left.payload, right)
		}
		else {
			return false
		}
	}
}

fn (e &Eval) map_lookup(receiver MapValue, key Value) (Value, bool) {
	typed_key := e.adapt_value_to_type_name(key, receiver.key_type_name)
	storage := e.indexed_map_storage(receiver)
	if encoded := e.map_key_index(typed_key) {
		if index := storage.index[encoded] {
			entry := storage.entries[index]
			if e.value_eq(entry.key, typed_key) { return map_entry_value(entry), true }
		}
		return receiver.default_value, false
	}
	for entry in storage.entries {
		if e.value_eq(entry.key, typed_key) { return map_entry_value(entry), true }
	}
	return receiver.default_value, false
}

fn (e &Eval) map_contains_key(receiver MapValue, key Value) bool {
	_, ok := e.map_lookup(receiver, key)
	return ok
}

fn (e &Eval) map_set_value(receiver MapValue, key Value, value Value) MapValue {
	entry_key := e.adapt_value_to_type_name(key, receiver.key_type_name)
	entry_value := e.adapt_value_to_type_name(value, receiver.value_type_name)
	mut storage := e.indexed_map_storage(receiver)
	mut existing := -1
	if encoded := e.map_key_index(entry_key) {
		existing = storage.index[encoded] or { -1 }
	} else {
		for i, entry in storage.entries {
			if e.value_eq(entry.key, entry_key) {
				existing = i
				break
			}
		}
	}
	if existing >= 0 {
		mut cell := storage.entries[existing].cell
		cell.value = entry_value
		storage.entries[existing].value = entry_value
	} else {
		if encoded := e.map_key_index(entry_key) { storage.index[encoded] = storage.entries.len }
		storage.entries << MapEntry{
			key:   entry_key
			value: entry_value
			cell:  &ReferenceCell{ value: entry_value }
		}
	}
	// The public field is a header snapshot; entries_snapshot reads through live element cells.
	return MapValue{ ...receiver, entries: unsafe { storage.entries } }
}

fn (e &Eval) map_delete_value(receiver MapValue, key Value) MapValue {
	mut storage := e.indexed_map_storage(receiver)
	typed_key := e.adapt_value_to_type_name(key, receiver.key_type_name)
	mut found := -1
	if encoded := e.map_key_index(typed_key) {
		found = storage.index[encoded] or { -1 }
		storage.index.delete(encoded)
	} else {
		for i, entry in storage.entries {
			if e.value_eq(entry.key, typed_key) {
				found = i
				break
			}
		}
	}
	if found >= 0 {
		storage.entries.delete(found)
		for i := found; i < storage.entries.len; i++ {
			if encoded := e.map_key_index(storage.entries[i].key) { storage.index[encoded] = i }
		}
	}
	return MapValue{ ...receiver, entries: unsafe { storage.entries } }
}

fn (e &Eval) map_keys(receiver MapValue) ArrayValue {
	return ArrayValue{
		elem_type_name: receiver.key_type_name
		values:         receiver.map_storage().entries.map(it.key)
	}
}

fn (e &Eval) map_values(receiver MapValue) ArrayValue {
	return ArrayValue{
		elem_type_name: receiver.value_type_name
		values:         receiver.map_storage().entries.map(map_entry_value(it))
	}
}

fn (e &Eval) map_clone(receiver MapValue) MapValue {
	return MapValue{
		key_type_name:   receiver.key_type_name
		value_type_name: receiver.value_type_name
		default_value:   receiver.default_value
		entries:         receiver.map_entries()
	}
}

fn (mut e Eval) zero_value_like(value Value) !Value {
	match value {
		ReferenceValue { return ReferenceValue{ type_name: value.type_name } }
		bool {
			return Value(false)
		}
		i64 {
			return Value(i64(0))
		}
		f64 {
			return Value(0.0)
		}
		EnumValue {
			return EnumValue{
				type_name: value.type_name
			}
		}
		string {
			return Value('')
		}
		ArrayValue {
			return ArrayValue{
				elem_type_name: value.elem_type_name
			}
		}
		MapValue {
			return MapValue{
				key_type_name:   value.key_type_name
				value_type_name: value.value_type_name
				default_value:   value.default_value
			}
		}
		StructValue {
			return e.zero_struct_value(value.type_name, []string{})!
		}
		SumValue {
			return SumValue{
				type_name:    value.type_name
				variant_name: value.variant_name
				payload:      new_value_reference(e.zero_value_like(value.payload)!)
			}
		}
		InterfaceValue {
			return InterfaceValue{
				type_name:     value.type_name
				concrete_type: value.concrete_type
				payload:       new_value_reference(e.zero_value_like(value.payload)!)
			}
		}
		else {
			return void_value()
		}
	}
}

fn (mut e Eval) zero_value_for_type_name(type_name_id u32) !Value {
	return e.zero_value_for_type_name_in_module(type_name_id, e.current_module_name())
}

fn (mut e Eval) zero_value_for_type_name_in_module(type_name_id u32, module_name string) !Value {
	bound := e.comptime_bound_type(type_name_id)
	if !e.comptime_mode && is_reference_type(bound) {
		return ReferenceValue{ type_name: e.qualify_nested_type_name(module_name, bound) }
	}
	name := eval_pointer_base_type_id(e.comptime_bound_type(type_name_id))
	if name in [u32(0), flat.source_type_void] { return void_value() }
	// An absent option/result has no payload to resolve or initialize.
	if flat.source_type_shape(name).has(.optional) { return void_value() }
	if alias := e.type_alias_info_in_module(name, module_name) {
		return e.zero_value_for_type_name_in_module(e.qualify_declared_type_name(alias.module_name,
			alias.file_name, alias.target), alias.module_name)
	}
	if name == flat.source_type_bool { return Value(false) }
	if name in [flat.source_type_f32, flat.source_type_f64] { return Value(0.0) }
	if name == flat.source_type_string { return Value('') }
	if name in [flat.source_type_int, flat.source_type_i8, flat.source_type_i16, flat.source_type_i32,
		flat.source_type_i64, flat.source_type_u8, flat.source_type_u16, flat.source_type_u32,
		flat.source_type_u64, flat.source_type_isize, flat.source_type_uint, flat.source_type_rune,
		flat.source_type_char] {
		return Value(i64(0))
	}
	if flat.source_type_shape(name).has(.array_type) {
		return ArrayValue{ elem_type_name: e.qualify_nested_type_name(module_name, flat.source_type_syntax(name).raw_base()) }
	}
	if _ := e.generic_struct_info(name, module_name) {
		return e.zero_struct_value(e.qualify_nested_type_name(module_name, name), []string{})!
	}
	if info := flat.packed_array(name) { return e.new_packed_array(name, info)! }
	if is_fixed_array_type_name(name) {
		elem_type := e.qualify_nested_type_name(module_name, fixed_array_elem_type_name(name))
		len := e.fixed_array_len_in_module(name, module_name) or { 0 }
		if e.comptime_mode && (len < 0 || u64(len) > e.comptime_limit) {
			return error('vmeta: fixed-array allocation exceeds compile-time evaluation limit (${e.comptime_limit})')
		}
		return ArrayValue{
			elem_type_name: elem_type
			values:         []Value{len: len, cap: len, init: e.zero_value_for_type_name_in_module(elem_type, module_name)!}
			is_fixed:       true
		}
	}
	if flat.source_type_shape(name).has(.map_type) {
		key_type, value_type := split_map_type(name)
		qualified_key_type := e.qualify_nested_type_name(module_name, key_type)
		qualified_value_type := e.qualify_nested_type_name(module_name, value_type)
		return MapValue{
			key_type_name:   qualified_key_type
			value_type_name: qualified_value_type
			default_value:   new_value_reference(e.zero_value_for_type_name_in_module(qualified_value_type, module_name)!)
		}
	}
	enum_name := e.resolve_enum_type_name(e.qualify_type_name(module_name, name))
	if fields := e.enum_fields[enum_name] {
		if fields.len > 0 {
			if err := e.enum_field_error(enum_name, fields[0]) { return err }
			if value := e.lookup_enum_value(enum_name, fields[0]) { return value }
		}
		return EnumValue{ type_name: enum_name }
	}
	sum_name := e.qualify_type_name(module_name, name)
	if e.sum_types.contains(sum_name) {
		return SumValue{ type_name: sum_name, payload: new_value_reference(void_value()) }
	}
	if e.sum_types.contains(name) {
		return SumValue{ type_name: name, payload: new_value_reference(void_value()) }
	}
	struct_name := e.resolve_struct_type_name_in_module(name, module_name)
	if struct_name in e.structs { return e.zero_struct_value(struct_name, []string{})! }
	return void_value()
}

fn (e &Eval) qualify_nested_type_name(module_name string, type_name_id u32) u32 {
	name := eval_trimmed_source_type_id(e.comptime_bound_type(type_name_id))
	if name == 0 { return 0 }
	if flat.packed_array(name) != none { return name }
	if e.sizeof_type_bindings.len > 0 && name in e.sizeof_type_bindings {
		return name
	}
	shape := flat.source_type_shape(name)
	if shape.has(.pointer) || shape.has(.optional) || shape.has(.array_type) {
		inner := e.qualify_nested_type_name(module_name, flat.source_type_syntax(name).raw_base())
		kind := if shape.has(.pointer) {
			flat.SourceTypeComposition.pointer
		} else if shape.has(.option_type) {
			flat.SourceTypeComposition.option
		} else if shape.has(.result_type) {
			flat.SourceTypeComposition.result
		} else {
			flat.SourceTypeComposition.array
		}
		return flat.source_type_composition_one(kind, inner)
	}
	if generic := e.qualify_generic_type_name(module_name, name) { return generic }
	if is_fixed_array_type_name(name) && !e.sizeof_is_generic_aggregate(name, module_name) {
		elem := e.qualify_nested_type_name(module_name, fixed_array_elem_type_name(name))
		raw_len := flat.source_type_syntax(name).first_bracket_length()
		len := if module_name in e.consts && flat.source_type_name(raw_len) in e.consts[module_name] {
			flat.source_type_composition_two(.qualified, flat.source_type_id(module_name), raw_len)
		} else {
			raw_len
		}
		kind := if shape.has(.leading_bracket) {
			flat.SourceTypeComposition.fixed_array
		} else {
			flat.SourceTypeComposition.fixed_array_suffix
		}
		return flat.source_type_composition_two(kind, len, elem)
	}
	if shape.has(.map_type) {
		key, value := split_map_type(name)
		return flat.source_type_composition_two(.map,
			e.qualify_nested_type_name(module_name, key), e.qualify_nested_type_name(module_name, value))
	}
	return e.qualify_type_name(module_name, name)
}

fn (mut e Eval) zero_struct_value(type_name_id u32, initialized_fields []string) !StructValue {
	name := e.resolve_struct_type_name(type_name_id)
	mut fields := map[string]Value{}
	info := e.struct_info(name)
	for field in info.fields {
		if field.name in initialized_fields {
			continue
		}
		mut typed_field := field
		if typ := e.comptime_generic_field_type(type_name_id, field.name) {
			typed_field = FieldInfo{ ...field, typ: typ }
		}
		fields[field.name] = if int(typed_field.default_node) >= 0 {
			e.eval_struct_field_default(typed_field)!
		} else {
			e.zero_value_for_type_name_in_module(typed_field.typ, info.module_name)!
		}
	}
	return StructValue{ type_name: type_name_id, fields: fields }
}

fn (mut e Eval) eval_struct_field_default(field FieldInfo) !Value {
	saved_stack := e.call_stack.len
	saved_scopes := e.scopes.len
	e.call_stack << CallFrame{
		module_name:   field.module_name
		file_name:     field.file_name
		fn_name:       '<field ${field.name}>'
		type_bindings: field.type_bindings
	}
	defer {
		e.call_stack.trim(saved_stack)
		e.scopes.trim(saved_scopes)
	}
	value := e.eval_expr_expected(field.default_node, field.typ) or {
		if e.comptime_mode || err is CInteropError || err is ReferenceError {
			return err
		}
		return e.zero_value_for_type_name_in_module(field.typ, field.module_name)
	}
	return e.adapt_value_to_type_name(value, field.typ)
}

fn (e &Eval) struct_fields(type_name_id u32) []FieldInfo {
	return e.struct_info(type_name_id).fields
}

fn (e &Eval) struct_field_type_name(value StructValue, field_name string) u32 {
	return e.struct_field_type_name_by_type(value.type_name, field_name)
}

fn (e &Eval) struct_field_type_name_by_type(type_name_id u32, field_name string) u32 {
	if typ := e.comptime_generic_field_type(type_name_id, field_name) {
		return typ
	}
	info := e.struct_info(type_name_id)
	for field in info.fields {
		if field.name == field_name {
			return e.qualify_declared_type_name(field.module_name, field.file_name, field.typ)
		}
	}
	return u32(0)
}

fn (e &Eval) struct_info(type_name_id u32) StructInfo {
	mut name := eval_pointer_base_type_id(type_name_id)
	mut seen := map[u32]bool{}
	for name != 0 && name !in seen {
		seen[name] = true
		if alias := e.type_alias_info_in_module(name, e.current_module_name()) {
			qualified := e.qualify_declared_type_name(alias.module_name, alias.file_name, alias.target)
			name = eval_pointer_base_type_id(qualified)
		} else {
			break
		}
	}
	if !e.comptime_mode || isnil(e.comptime_type_checker) {
		if info := e.generic_struct_info(name, e.current_module_name()) { return info }
	}
	syntax := flat.source_type_syntax(name)
	resolved := e.resolve_struct_type_name(if e.comptime_mode && syntax.application_valid() {
		syntax.application_base()
	} else {
		name
	})
	if info := e.structs[resolved] { return info }
	return StructInfo{}
}

fn (e &Eval) resolve_struct_type_name(type_name_id u32) u32 {
	return e.resolve_struct_type_name_in_module(type_name_id, e.current_module_name())
}

fn (e &Eval) resolve_struct_type_name_in_module(type_name_id u32, module_name string) u32 {
	if flat.source_type_shape(type_name_id).has(.dotted) { return type_name_id }
	qualified := e.qualify_type_name(module_name, type_name_id)
	if qualified in e.structs { return qualified }
	if type_name_id in e.structs { return type_name_id }
	short := flat.source_type_syntax(type_name_id).unqualified()
	if short in e.structs { return short }
	return type_name_id
}

fn (e &Eval) adapt_value_to_type_name(value Value, type_name_id u32) Value {
	return e.adapt_value_to_type_name_from(value, type_name_id, u32(0))
}

fn (e &Eval) needs_source_typed_adaptation(type_name_id u32) bool {
	if type_name_id == 0 {
		return false
	}
	bound := eval_trimmed_source_type_id(e.comptime_bound_type(type_name_id))
	if bound == 0 || is_reference_type(bound) || flat.source_type_shape(bound).has(.optional) {
		return false
	}
	resolved := e.resolve_as_target_type(bound)
	return resolved != 0 && !is_reference_type(resolved)
		&& !flat.source_type_shape(resolved).has(.optional)
		&& (e.sum_types.contains(resolved) || e.is_interface_type_name(resolved))
}

fn (e &Eval) adapt_value_to_type_name_from(value Value, type_name_id u32, source_type_id u32) Value {
	bound := e.comptime_bound_type(type_name_id)
	if bound != type_name_id { return e.adapt_value_to_type_name_from(value, bound, source_type_id) }
	shape := flat.source_type_shape(type_name_id)
	if !e.comptime_mode && is_reference_type(type_name_id) {
		if value is ReferenceValue {
			return ReferenceValue{
				...value
				type_name:    type_name_id
				storage_type: if value.storage_type != 0 {
					value.storage_type
				} else {
					value.type_name
				}
			}
		}
		return value
	}
	if alias := e.type_alias_info_in_module(type_name_id, e.current_module_name()) {
		return e.adapt_value_to_type_name_from(value, e.qualify_type_name(alias.module_name,
			alias.target), source_type_id)
	}
	if value is i64 && comptime_is_integer_type(type_name_id) {
		return Value(e.comptime_integer_cast(value, type_name_id))
	}
	if type_name_id == flat.source_type_f32 {
		if value is f64 { return Value(f64(f32(value))) }
		if value is i64 { return Value(f64(f32(value))) }
	}
	if shape.has(.option_type) {
		if value is VoidValue || e.is_option_like_value(value) {
			return value
		}
		inner_type := flat.source_type_syntax(type_name_id).raw_base()
		data := if inner_type != 0 {
			e.adapt_value_to_type_name(value, inner_type)
		} else {
			value
		}
		return StructValue{
			type_name: eval_type_option
			wrapper:   .option
			fields:    {
				'state': Value(i64(0))
				'data':  data
			}
		}
	}
	if shape.has(.result_type) {
		if e.is_option_like_value(value) {
			return value
		}
		inner_type := flat.source_type_syntax(type_name_id).raw_base()
		if e.result_value_is_error(value, inner_type) {
			return comptime_error_result(value)
		}
		data := if inner_type != 0 {
			e.adapt_value_to_type_name_from(value, inner_type, source_type_id)
		} else {
			value
		}
		return StructValue{
			type_name: eval_type_result
			wrapper:   .result
			fields:    {
				'is_error': Value(false)
				'err':      Value('')
				'data':     data
			}
		}
	}
	if !e.comptime_mode && shape.has(.array_type) && value is StructValue
		&& value.type_name in [flat.source_type_id('array'), flat.source_type_id('builtin.array')] {
		return e.array_from_header(value, type_name_id) or { return value }
	}
	if value is ArrayValue && value.packed_type != 0 && type_name_id == value.packed_type {
		return ArrayValue{ ...value, packed_data: value.packed_data.clone() }
	}
	if is_fixed_array_type_name(type_name_id) && value is ArrayValue {
		return ArrayValue{
			elem_type_name: value.elem_type_name
			values:         value.values.clone()
			is_fixed:       true
		}
	}
	if shape.has(.array_type) && value is ArrayValue {
		elem_type_name := e.qualify_nested_type_name(e.current_module_name(), flat.source_type_syntax(type_name_id).raw_base())
		if value.elem_type_name == elem_type_name { return value }
		if value.has_native_data {
			return ArrayValue{
				...value
				elem_type_name: elem_type_name
				native_data:    ReferenceValue{
					...value.native_data
					type_name: flat.source_type_composition_one(.pointer, elem_type_name)
				}
			}
		}
		mut arr := value
		arr.storage = &ArrayStorage{}
		arr.offset = 0
		arr.elem_type_name = elem_type_name
		mut values := []Value{cap: arr.values.cap}
		for item in arr.values {
			values << e.adapt_value_to_type_name(item, elem_type_name)
		}
		arr.values = values
		return arr
	}
	if shape.has(.map_type) && value is MapValue {
		key_type_name, value_type_name := split_map_type(type_name_id)
		qualified_key_type_name := e.qualify_nested_type_name(e.current_module_name(),
			key_type_name)
		qualified_value_type_name := e.qualify_nested_type_name(e.current_module_name(),
			value_type_name)
		if value.key_type_name == qualified_key_type_name
			&& value.value_type_name == qualified_value_type_name {
			return value
		}
		mut m := MapValue{
			key_type_name:   qualified_key_type_name
			value_type_name: qualified_value_type_name
			default_value:   new_value_reference(e.adapt_value_to_type_name(value.default_value,
				qualified_value_type_name))
		}
		for entry in value.map_entries() {
			m = e.map_set_value(m, entry.key, entry.value)
		}
		return m
	}
	target_type_name := e.normalize_type_name(type_name_id)
	if target_type_name in e.enum_fields {
		return e.enum_value(target_type_name, value)
	}
	if type_name_id in e.enum_fields {
		return e.enum_value(type_name_id, value)
	}
	if e.sum_types.contains(target_type_name) {
		if value is SumValue && e.runtime_type_matches_target(value.type_name, target_type_name) {
			return value
		}
		return e.wrap_sum_value_typed(target_type_name, value, source_type_id)
	}
	if e.sum_types.contains(type_name_id) {
		if value is SumValue && e.runtime_type_matches_target(value.type_name, type_name_id) {
			return value
		}
		return e.wrap_sum_value_typed(type_name_id, value, source_type_id)
	}
	if !is_reference_type(type_name_id) && e.is_interface_type_name(target_type_name) {
		return e.wrap_interface_value(target_type_name, value, source_type_id)
	}
	if !is_reference_type(type_name_id) && e.is_interface_type_name(type_name_id) {
		return e.wrap_interface_value(type_name_id, value, source_type_id)
	}
	return value
}

fn (e &Eval) is_option_like_value(value Value) bool {
	if value is StructValue {
		if e.comptime_mode {
			return value.wrapper != .none
		}
		return 'data' in value.fields && ('state' in value.fields || 'is_error' in value.fields)
	}
	return false
}

fn (e &Eval) wrap_sum_value(type_name_id u32, value Value) Value {
	return e.wrap_sum_value_typed(type_name_id, value, u32(0))
}

fn (e &Eval) wrap_sum_value_typed(type_name_id u32, value Value, source_type_id u32) Value {
	candidate_source := e.resolve_declared_source_type(source_type_id)
	runtime_id := e.canonical_runtime_type_nominal(e.runtime_type_id(value))
	variants := e.sum_types.type_ids(type_name_id) or { []u32{} }
	// Priority 1: exact nominal match on the source expression's declared type.
	if candidate_source != 0 {
		for variant in variants {
			if e.canonical_runtime_type_nominal(variant) == candidate_source {
				payload := e.adapt_sum_variant_payload(value, variant, candidate_source)
				return SumValue{
					type_name:    type_name_id
					variant_name: variant
					payload:      new_value_reference(payload)
				}
			}
		}
	}
	// Priority 2: exact nominal match on the runtime value's type.
	if runtime_id != 0 {
		for variant in variants {
			if e.canonical_runtime_type_nominal(variant) == runtime_id {
				payload := e.adapt_sum_variant_payload(value, variant, candidate_source)
				return SumValue{
					type_name:    type_name_id
					variant_name: variant
					payload:      new_value_reference(payload)
				}
			}
		}
	}
	// Priority 3: nested sum type variant containing the source/runtime type.
	nested_probe := if candidate_source != 0 { candidate_source } else { runtime_id }
	for variant in variants {
		resolved_variant := e.resolve_runtime_type(variant)
		if e.sum_types.contains(resolved_variant)
			&& (nested_probe != 0 && e.sum_type_contains_target(resolved_variant, nested_probe, [])) {
			inner := e.wrap_sum_value_typed(resolved_variant, value, source_type_id)
			return SumValue{
				type_name:    type_name_id
				variant_name: variant
				payload:      new_value_reference(inner)
			}
		}
	}
	// Priority 4: interface variant implemented by the value.
	concrete_id := if candidate_source != 0 && !e.is_interface_type_name(candidate_source) {
		candidate_source
	} else {
		runtime_id
	}
	for variant in variants {
		if e.is_interface_type_name(variant) && e.type_id_implements_interface(concrete_id, variant) {
			boxed := e.wrap_interface_value(variant, value, source_type_id)
			return SumValue{
				type_name:    type_name_id
				variant_name: variant
				payload:      new_value_reference(boxed)
			}
		}
	}
	// Priority 5: unique alias/compatible variant fallback (e.g. untyped literal to u8/MyStr).
	mut unique_variant := u32(0)
	for variant in variants {
		resolved_v := e.resolve_runtime_type(variant)
		matches_source := candidate_source != 0
			&& e.resolve_runtime_type(candidate_source) == resolved_v
		if matches_source || e.value_matches_type_name(value, resolved_v) {
			if unique_variant != 0 {
				unique_variant = 0
				break
			}
			unique_variant = variant
		}
	}
	if unique_variant != 0 {
		payload := e.adapt_sum_variant_payload(value, unique_variant, candidate_source)
		return SumValue{
			type_name:    type_name_id
			variant_name: unique_variant
			payload:      new_value_reference(payload)
		}
	}
	fallback := if candidate_source != 0 { candidate_source } else { runtime_id }
	return SumValue{
		type_name:    type_name_id
		variant_name: fallback
		payload:      new_value_reference(value)
	}
}

fn (e &Eval) adapt_sum_variant_payload(value Value, variant_id u32, source_type_id u32) Value {
	resolved := e.resolve_runtime_type(variant_id)
	if e.is_interface_type_name(resolved) {
		return e.wrap_interface_value(resolved, value, source_type_id)
	}
	if e.sum_types.contains(resolved) {
		if value is SumValue && e.runtime_type_matches_target(value.type_name, resolved) {
			return value
		}
		return e.wrap_sum_value_typed(resolved, value, source_type_id)
	}
	if value is i64 && comptime_is_integer_type(resolved) {
		return Value(e.comptime_integer_cast(value, resolved))
	}
	if resolved == flat.source_type_f32 && value is f64 {
		return Value(f64(f32(value)))
	}
	if flat.source_type_shape(resolved).has(.option_type) {
		return e.adapt_value_to_type_name(value, resolved)
	}
	return value
}

fn (e &Eval) wrap_interface_value(iface_type_id u32, value Value, source_type_id u32) Value {
	resolved_iface := e.resolve_as_target_type(iface_type_id)
	if value is InterfaceValue {
		if value.type_name == resolved_iface {
			return value
		}
		return InterfaceValue{
			type_name:     resolved_iface
			concrete_type: value.concrete_type
			payload:       value.payload
		}
	}
	concrete := e.resolve_interface_concrete_type(value, source_type_id)
	return InterfaceValue{
		type_name:     resolved_iface
		concrete_type: concrete
		payload:       new_value_reference(value)
	}
}

fn (e &Eval) resolve_interface_concrete_type(value Value, source_type_id u32) u32 {
	if value is InterfaceValue {
		return value.concrete_type
	}
	candidate := e.resolve_declared_source_type(source_type_id)
	if candidate != 0 && !e.is_interface_type_name(candidate) {
		resolved_candidate := e.resolve_runtime_type(candidate)
		if !e.sum_types.contains(resolved_candidate)
			&& e.value_matches_type_name(value, resolved_candidate) {
			return candidate
		}
	}
	return e.canonical_runtime_type_nominal(e.runtime_type_id(value))
}

fn (e &Eval) unwrap_sum_cast_value(value Value, type_name_id u32) Value {
	if value is SumValue {
		if !e.type_name_matches(value.type_name, type_name_id)
			&& (e.type_name_matches(value.variant_name, type_name_id) || e.value_matches_type_name(value.payload, type_name_id)) {
			return *value.payload
		}
	}
	return value
}

fn (e &Eval) cast_value(value Value, type_name_id u32) !Value {
	return e.cast_value_in_module_from(value, type_name_id, e.current_module_name(), u32(0))
}

fn (e &Eval) cast_value_with_source(value Value, type_name_id u32, source_type_id u32) !Value {
	return e.cast_value_in_module_from(value, type_name_id, e.current_module_name(), source_type_id)
}

fn (e &Eval) cast_value_in_module(value Value, type_name_id u32, module_name string) !Value {
	return e.cast_value_in_module_from(value, type_name_id, module_name, u32(0))
}

fn (e &Eval) cast_value_in_module_from(value Value, type_name_id u32, module_name string, source_type_id u32) !Value {
	bound := e.comptime_bound_type(type_name_id)
	if value is StructValue && flat.source_type_shape(bound).has(.array_type) {
		return e.array_from_header(value, bound)
	}
	if is_reference_type(bound) {
		return e.cast_reference(value, e.qualify_nested_type_name(module_name, bound))
	}
	name := eval_pointer_base_type_id(e.comptime_bound_type(type_name_id))
	if name == 0 { return value }
	if alias := e.type_alias_info_in_module(name, module_name) {
		return e.cast_value_in_module_from(value, alias.target, alias.module_name, source_type_id)
	}
	target_name := e.qualify_type_name(module_name, name)
	source := e.unwrap_sum_cast_value(value, target_name)
	if comptime_is_integer_type(name) {
		integer := e.value_as_int(source)!
		return Value(e.comptime_integer_cast(integer, name))
	}
	if flat.is_custom_integer_name(flat.source_type_name(name)) {
		return wide_value(name, wide_number(source)!)
	}
	if name in [flat.source_type_f32, flat.source_type_f64] {
		float_value := e.value_as_f64(source)!
		return Value(if name == flat.source_type_f32 {
			f64(f32(float_value))
		} else {
			float_value
		})
	}
	if name == flat.source_type_bool { return Value(e.value_as_bool(source)!) }
	if name == flat.source_type_string { return Value(e.value_string(source)) }
	if target_name in e.enum_fields {
		return e.enum_value(target_name, source)
	}
	if name in e.enum_fields { return e.enum_value(name, source) }
	if flat.source_type_shape(name).has(.option_type) {
		if source is VoidValue { return source }
		inner_type := flat.source_type_syntax(name).raw_base()
		data := if inner_type != 0 {
			e.adapt_value_to_type_name(source, inner_type)
		} else {
			source
		}
		return StructValue{
			type_name: eval_type_option
			wrapper:   .option
			fields:    {
				'state': Value(i64(0))
				'data':  data
			}
		}
	}
	if e.sum_types.contains(target_name) || e.sum_types.contains(name) {
		sum_name := if e.sum_types.contains(target_name) {
			target_name
		} else {
			name
		}
		if value is SumValue && e.runtime_type_matches_target(value.type_name, sum_name) {
			return value
		}
		return e.wrap_sum_value_typed(sum_name, value, source_type_id)
	}
	if e.is_interface_type_name(target_name) || e.is_interface_type_name(name) {
		iface_name := if e.is_interface_type_name(target_name) {
			target_name
		} else {
			name
		}
		return e.wrap_interface_value(iface_name, value, source_type_id)
	}
	return source
}

fn (e &Eval) type_alias_info_in_module(type_name_id u32, module_name string) ?TypeAliasInfo {
	name := eval_pointer_base_type_id(type_name_id)
	if name == 0 { return none }
	if alias := e.generic_alias_info(name, module_name) { return alias }
	qualified := e.qualify_type_name(module_name, name)
	if alias := e.type_aliases[qualified] { return alias }
	if alias := e.type_aliases[name] { return alias }
	return none
}

fn (e &Eval) smartcast_origin_sum_type(id flat.NodeId) u32 {
	if int(id) < 0 {
		return 0
	}
	mut cur := id
	for e.node(cur).kind == .paren && e.node(cur).children_count > 0 {
		cur = e.child(e.node(cur), 0)
	}
	node := e.node(cur)
	if node.kind != .ident {
		return 0
	}
	name := node.value
	start := if e.call_stack.len > 0 && e.call_stack[e.call_stack.len - 1].scope_idx >= 0 {
		e.call_stack[e.call_stack.len - 1].scope_idx
	} else {
		0
	}
	for i := start; i < e.scopes.len; i++ {
		if val := e.scopes[i].vars[name] {
			if val is SumValue {
				return val.type_name
			}
			if typ := e.scopes[i].types.type_id(name) {
				resolved := e.resolve_as_target_type(typ)
				if e.sum_types.contains(resolved) {
					return resolved
				}
			}
			break
		}
	}
	return 0
}

fn (mut e Eval) eval_is_expr(value Value, target_type_id u32, source_type_id u32, origin_sum_type u32) bool {
	bound_target := eval_trimmed_source_type_id(e.comptime_bound_type(target_type_id))
	resolved_target := e.resolve_as_target_type(bound_target)
	if e.is_interface_type_name(resolved_target) && isnil(e.comptime_type_checker) && !isnil(e.a) {
		e.prepare_comptime_types()
	}
	mut current := value
	if !is_reference_type(resolved_target) && current is ReferenceValue {
		if deref := e.reference_read(current) {
			current = deref
		}
	}
	if matched := e.concrete_source_matches_target(current, source_type_id, bound_target,
		resolved_target, origin_sum_type) {
		return matched
	}
	return e.value_matches_type_name(current, bound_target)
}

fn (e &Eval) concrete_source_matches_target(value Value, source_type_id u32, bound_target u32, resolved_target u32, origin_sum_type u32) ?bool {
	if source_type_id == 0 || value is SumValue || value is InterfaceValue || value is ReferenceValue
		|| resolved_target == eval_type_array {
		return none
	}
	src_nominal := e.resolve_declared_source_type(source_type_id)
	if src_nominal == 0 || is_reference_type(src_nominal) {
		return none
	}
	src_resolved := e.resolve_runtime_type(src_nominal)
	if e.sum_types.contains(src_resolved) || e.is_interface_type_name(src_resolved) {
		return none
	}
	if e.is_interface_type_name(resolved_target) {
		return e.type_id_implements_interface(src_nominal, resolved_target)
	}
	if e.runtime_type_matches_nominal(src_nominal, bound_target) {
		return true
	}
	if origin_sum_type != 0 && e.sum_type_contains_target_nominal(origin_sum_type, bound_target, []) {
		return false
	}
	return e.runtime_type_matches_target(src_nominal, resolved_target)
}

fn (mut e Eval) eval_as_cast(value Value, target_type_id u32, source_type_id u32, origin_sum_type u32) !Value {
	if e.comptime_mode {
		e.comptime_check_error_interface_conversion(source_type_id, target_type_id)!
	}
	bound_target := eval_trimmed_source_type_id(e.comptime_bound_type(target_type_id))
	if bound_target == 0 {
		return value
	}
	resolved_target := e.resolve_as_target_type(bound_target)
	if e.is_interface_type_name(resolved_target) && isnil(e.comptime_type_checker) && !isnil(e.a) {
		e.prepare_comptime_types()
	}
	mut current := value
	if !is_reference_type(resolved_target) && current is ReferenceValue {
		current = e.reference_read(current)!
	}
	mut unwrap_verified := false
	for current is SumValue {
		sum := current as SumValue
		if e.runtime_type_matches_target(sum.type_name, resolved_target) {
			return current
		}
		if sum.variant_name != 0 && e.sum_direct_variant_matches(sum, bound_target, resolved_target) {
			current = *sum.payload
			unwrap_verified = true
			continue
		}
		payload := *sum.payload
		if payload is SumValue && e.sum_should_recurse_into_payload(sum, payload, bound_target) {
			current = payload
			unwrap_verified = false
			continue
		}
		if sum.variant_name == 0
			|| !e.sum_type_has_direct_variant_nominal(sum.type_name, sum.variant_name) {
			if e.sum_variant_matches_target(sum, bound_target) {
				current = payload
				unwrap_verified = false
				continue
			}
		}
		return e.as_cast_mismatch_error(e.as_cast_actual_type_name(current), bound_target)
	}
	if !unwrap_verified {
		if current is InterfaceValue {
			iv := current as InterfaceValue
			if e.is_interface_type_name(resolved_target) {
				if e.runtime_type_matches_target(iv.type_name, resolved_target)
					|| e.type_id_implements_interface(iv.concrete_type, resolved_target) {
					return InterfaceValue{
						type_name:     resolved_target
						concrete_type: iv.concrete_type
						payload:       iv.payload
					}
				}
				return e.as_cast_mismatch_error(e.as_cast_actual_type_name(current), bound_target)
			}
			if !e.interface_concrete_matches_target(iv, bound_target) {
				return e.as_cast_mismatch_error(e.as_cast_actual_type_name(current), bound_target)
			}
			current = *iv.payload
		} else if matched := e.concrete_source_matches_target(current, source_type_id, bound_target,
			resolved_target, origin_sum_type) {
			if !matched {
				return e.as_cast_mismatch_error(flat.source_type_name(e.resolve_declared_source_type(source_type_id)),
					bound_target)
			}
			if e.is_interface_type_name(resolved_target) && !is_reference_type(resolved_target) {
				return e.wrap_interface_value(resolved_target, current, source_type_id)
			}
		} else if !e.value_matches_type_name(current, bound_target) {
			return e.as_cast_mismatch_error(e.as_cast_actual_type_name(current), bound_target)
		} else if e.is_interface_type_name(resolved_target) && !is_reference_type(resolved_target) {
			return e.wrap_interface_value(resolved_target, current, source_type_id)
		}
	}
	if current is i64 && comptime_is_integer_type(resolved_target) {
		return Value(e.comptime_integer_cast(current, resolved_target))
	}
	if current is f64 && resolved_target == flat.source_type_f32 {
		return Value(f64(f32(current)))
	}
	return current
}

fn (e &Eval) as_cast_mismatch_error(actual string, target_type_id u32) IError {
	target := flat.source_type_name(target_type_id)
	return IError(RuntimePanic{
		message: 'as cast: cannot cast `${actual}` to `${target}`'
	})
}

fn (e &Eval) as_cast_actual_type_name(value Value) string {
	if value is InterfaceValue {
		if value.concrete_type != 0 {
			return flat.source_type_name(value.concrete_type)
		}
		return flat.source_type_name(e.runtime_type_id(*value.payload))
	}
	if value is SumValue {
		if value.variant_name != 0 {
			if e.sum_type_has_direct_variant_nominal(value.type_name, value.variant_name)
				|| e.sum_type_has_direct_variant(value.type_name, value.variant_name) {
				return flat.source_type_name(value.variant_name)
			}
			resolved_sum := e.resolve_runtime_type(value.type_name)
			variants := e.sum_types.type_ids(resolved_sum) or {
				e.sum_types.type_ids(value.type_name) or { []u32{} }
			}
			mut matched := u32(0)
			for variant in variants {
				if e.value_matches_type_name(*value.payload, e.resolve_runtime_type(variant)) {
					if matched != 0 {
						matched = 0
						break
					}
					matched = variant
				}
			}
			if matched != 0 {
				return flat.source_type_name(matched)
			}
			return flat.source_type_name(value.variant_name)
		}
		return flat.source_type_name(e.runtime_type_id(*value.payload))
	}
	return flat.source_type_name(e.runtime_type_id(value))
}

fn (e &Eval) fn_value_type_id(fv FnValue) u32 {
	if int(fv.node) < 0 || isnil(e.a) {
		return 0
	}
	node := e.node(fv.node)
	context := e.fn_value_type_context(fv)
	mut parts := if node.kind == .fn_decl {
		context.function_param_type_names(FunctionDef{
			node:        fv.node
			module_name: fv.module_name
			file_name:   fv.file_name
		}, 0)
	} else if node.kind == .fn_literal {
		context.fn_literal_param_type_names_in_module(node, fv.module_name)
	} else {
		return 0
	}
	ret := if node.typ == 0 || node.typ == flat.source_type_void {
		u32(0)
	} else {
		context.qualify_nested_type_name(fv.module_name, node.typ)
	}
	if ret == 0 {
		return flat.source_type_composition(.void_function_type, parts)
	}
	parts << ret
	return flat.source_type_composition(.function_type, parts)
}

fn (e &Eval) canonical_fn_type_id(type_id u32, module_name string) u32 {
	if type_id == 0 {
		return 0
	}
	syntax := flat.source_type_syntax(type_id)
	if syntax.kind() != .function_type {
		return type_id
	}
	raw_params := syntax.function_params()
	mut parts := []u32{cap: raw_params.len + 1}
	for param in raw_params {
		param_syntax := flat.source_type_syntax(param)
		param_type := if param_syntax.parameter_type() != 0 {
			param_syntax.parameter_type()
		} else {
			param
		}
		parts << if module_name.len > 0 {
			e.qualify_expected_type_name(module_name, param_type)
		} else {
			eval_trimmed_source_type_id(param_type)
		}
	}
	ret := syntax.function_result()
	if ret == 0 || ret == flat.source_type_void {
		return flat.source_type_composition(.void_function_type, parts)
	}
	parts << if module_name.len > 0 {
		e.qualify_nested_type_name(module_name, ret)
	} else {
		eval_trimmed_source_type_id(ret)
	}
	return flat.source_type_composition(.function_type, parts)
}

fn (e &Eval) canonical_runtime_type_nominal(type_name_id u32) u32 {
	resolved := eval_trimmed_source_type_id(type_name_id)
	if resolved == 0 {
		return 0
	}
	if is_reference_type(resolved) {
		base := eval_pointer_base_type_id(resolved)
		return flat.source_type_composition_one(.pointer, e.canonical_runtime_type_nominal(base))
	}
	return e.canonical_fn_type_id(resolved, '')
}

fn (e &Eval) resolve_declared_source_type(type_name_id u32) u32 {
	bound := eval_trimmed_source_type_id(e.comptime_bound_type(type_name_id))
	if bound == 0 {
		return 0
	}
	if is_reference_type(bound) {
		base := eval_pointer_base_type_id(bound)
		return flat.source_type_composition_one(.pointer, e.resolve_declared_source_type(base))
	}
	qualified := e.qualify_nested_type_name(e.current_module_name(), bound)
	return e.canonical_fn_type_id(qualified, e.current_module_name())
}

fn (e &Eval) resolve_runtime_type(type_name_id u32) u32 {
	mut resolved := eval_trimmed_source_type_id(type_name_id)
	if resolved == 0 {
		return 0
	}
	if is_reference_type(resolved) {
		base := eval_pointer_base_type_id(resolved)
		return flat.source_type_composition_one(.pointer, e.resolve_runtime_type(base))
	}
	mut seen := map[u32]bool{}
	for resolved != 0 && resolved !in seen {
		seen[resolved] = true
		if is_reference_type(resolved) {
			return e.resolve_runtime_type(resolved)
		}
		if alias := e.type_aliases[resolved] {
			resolved = e.qualify_declared_type_name(alias.module_name, alias.file_name, alias.target)
		} else {
			return e.canonical_fn_type_id(resolved, '')
		}
	}
	return e.canonical_fn_type_id(resolved, '')
}

fn (e &Eval) resolve_as_target_type(type_name_id u32) u32 {
	bound := eval_trimmed_source_type_id(e.comptime_bound_type(type_name_id))
	if bound == 0 {
		return 0
	}
	if is_reference_type(bound) {
		base := eval_pointer_base_type_id(bound)
		return flat.source_type_composition_one(.pointer, e.resolve_as_target_type(base))
	}
	mut resolved := e.qualify_nested_type_name(e.current_module_name(), bound)
	mut seen := map[u32]bool{}
	for resolved != 0 && resolved !in seen {
		seen[resolved] = true
		if is_reference_type(resolved) {
			return e.resolve_as_target_type(resolved)
		}
		if alias := e.type_alias_info_in_module(resolved, e.current_module_name()) {
			resolved = e.qualify_declared_type_name(alias.module_name, alias.file_name, alias.target)
		} else {
			return e.canonical_fn_type_id(resolved, e.current_module_name())
		}
	}
	return e.canonical_fn_type_id(resolved, e.current_module_name())
}

fn (e &Eval) strip_builtin_qualifier(type_id u32) u32 {
	if !flat.source_type_shape(type_id).has(.dotted) {
		return type_id
	}
	syntax := flat.source_type_syntax(type_id)
	if flat.source_type_name(syntax.qualifier()) != 'builtin' {
		return type_id
	}
	unqualified := syntax.unqualified()
	mod := e.current_module_name()
	if mod != 'builtin' && mod in e.type_names && unqualified in e.type_names[mod] {
		return type_id
	}
	return unqualified
}

fn (e &Eval) runtime_type_matches_nominal(actual_id u32, target_id u32) bool {
	resolved_actual := e.canonical_runtime_type_nominal(actual_id)
	resolved_target := e.resolve_declared_source_type(target_id)
	if resolved_actual == 0 || resolved_target == 0 {
		return false
	}
	if resolved_actual == resolved_target {
		return true
	}
	actual_unqual := e.strip_builtin_qualifier(resolved_actual)
	target_unqual := e.strip_builtin_qualifier(resolved_target)
	return (actual_unqual != resolved_actual || target_unqual != resolved_target)
		&& actual_unqual == target_unqual
}

fn (e &Eval) runtime_type_matches_target(actual_id u32, target_id u32) bool {
	resolved_actual := e.resolve_runtime_type(actual_id)
	resolved_target := e.resolve_as_target_type(target_id)
	if resolved_actual == 0 || resolved_target == 0 {
		return false
	}
	if resolved_actual == resolved_target {
		return true
	}
	actual_unqual := e.strip_builtin_qualifier(resolved_actual)
	target_unqual := e.strip_builtin_qualifier(resolved_target)
	return (actual_unqual != resolved_actual || target_unqual != resolved_target)
		&& actual_unqual == target_unqual
}

fn (e &Eval) interface_concrete_matches_target(iv InterfaceValue, target_id u32) bool {
	if iv.concrete_type == 0 {
		return false
	}
	if e.runtime_type_matches_nominal(iv.concrete_type, target_id) {
		return true
	}
	return e.runtime_type_matches_target(iv.concrete_type, target_id)
}

fn (e &Eval) is_interface_type_name(type_name_id u32) bool {
	if type_name_id == 0 {
		return false
	}
	resolved := eval_pointer_base_type_id(e.resolve_as_target_type(type_name_id))
	if resolved == 0 {
		return false
	}
	if resolved in [eval_type_ierror, flat.source_type_id('builtin.IError')] {
		return true
	}
	if resolved in e.interfaces {
		return true
	}
	generic_base := flat.source_type_syntax(resolved).generic_base()
	return generic_base != 0 && generic_base in e.interfaces
}

fn (e &Eval) type_id_implements_interface(actual_id u32, iface_type_id u32) bool {
	iface_id := eval_pointer_base_type_id(e.resolve_as_target_type(iface_type_id))
	if actual_id == 0 || iface_id == 0 {
		return false
	}
	if actual_id == comptime_builtin_message_error
		&& iface_id in [eval_type_ierror, flat.source_type_id('builtin.IError')] {
		return true
	}
	if isnil(e.comptime_type_checker) {
		return false
	}
	mut checker := *e.comptime_type_checker
	checker.cur_module = e.current_module_name()
	checker.cur_file = e.current_file_name()
	parsed_target := checker.parse_type(iface_id)
	if parsed_target !is vtypes.Interface {
		return false
	}
	mut actual_checker := checker
	if actual_checker.cur_module != 'main' && !flat.source_type_shape(actual_id).has(.dotted)
		&& !is_builtin_type_name(actual_id) && 'main' in e.type_names
		&& actual_id in e.type_names['main']
		&& !(actual_checker.cur_module in e.type_names
			&& actual_id in e.type_names[actual_checker.cur_module]) {
		actual_checker.cur_module = 'main'
	}
	return checker.slot_value_compatible(actual_checker.parse_type(actual_id), parsed_target)
}

fn (e &Eval) sum_type_has_direct_variant_nominal(sum_type_id u32, variant_id u32) bool {
	resolved_sum := e.resolve_runtime_type(sum_type_id)
	nominal_variant := e.canonical_runtime_type_nominal(variant_id)
	if nominal_variant == 0 {
		return false
	}
	variants := e.sum_types.type_ids(resolved_sum) or {
		e.sum_types.type_ids(sum_type_id) or { return false }
	}
	for variant in variants {
		if e.canonical_runtime_type_nominal(variant) == nominal_variant {
			return true
		}
	}
	return false
}

fn (e &Eval) sum_type_has_direct_variant(sum_type_id u32, variant_id u32) bool {
	resolved_sum := e.resolve_runtime_type(sum_type_id)
	resolved_variant := e.resolve_runtime_type(variant_id)
	if resolved_variant == 0 {
		return false
	}
	variants := e.sum_types.type_ids(resolved_sum) or {
		e.sum_types.type_ids(sum_type_id) or { return false }
	}
	for variant in variants {
		if e.resolve_runtime_type(variant) == resolved_variant {
			return true
		}
	}
	return false
}

fn (e &Eval) sum_direct_variant_matches(sum SumValue, nominal_target u32, resolved_target u32) bool {
	if sum.variant_name == 0 {
		return false
	}
	if e.runtime_type_matches_nominal(sum.variant_name, nominal_target) {
		return true
	}
	if e.sum_type_contains_target_nominal(sum.type_name, nominal_target, []) {
		return false
	}
	return e.runtime_type_matches_target(sum.variant_name, resolved_target)
}

fn (e &Eval) sum_type_contains_target_nominal(sum_type_id u32, target_id u32, visited []u32) bool {
	resolved_sum := e.resolve_runtime_type(sum_type_id)
	if resolved_sum == 0 || resolved_sum in visited {
		return false
	}
	variants := e.sum_types.type_ids(resolved_sum) or {
		e.sum_types.type_ids(sum_type_id) or { return false }
	}
	mut next_visited := visited.clone()
	next_visited << resolved_sum
	for variant in variants {
		if e.runtime_type_matches_nominal(variant, target_id) {
			return true
		}
		if e.sum_type_contains_target_nominal(variant, target_id, next_visited) {
			return true
		}
	}
	return false
}

fn (e &Eval) sum_type_contains_target(sum_type_id u32, target_id u32, visited []u32) bool {
	if e.sum_type_contains_target_nominal(sum_type_id, target_id, visited) {
		return true
	}
	resolved_sum := e.resolve_runtime_type(sum_type_id)
	if resolved_sum == 0 || resolved_sum in visited {
		return false
	}
	variants := e.sum_types.type_ids(resolved_sum) or {
		e.sum_types.type_ids(sum_type_id) or { return false }
	}
	mut next_visited := visited.clone()
	next_visited << resolved_sum
	for variant in variants {
		if e.runtime_type_matches_target(variant, target_id) {
			return true
		}
		if e.sum_type_contains_target(variant, target_id, next_visited) {
			return true
		}
	}
	return false
}

fn (e &Eval) sum_should_recurse_into_payload(sum SumValue, payload SumValue, target_id u32) bool {
	if e.sum_type_has_direct_variant_nominal(sum.type_name, e.resolve_declared_source_type(target_id)) {
		return false
	}
	if e.sum_type_contains_target_nominal(sum.type_name, target_id, []) {
		return e.sum_type_contains_target_nominal(payload.type_name, target_id, [])
	}
	return e.sum_type_contains_target(payload.type_name, target_id, [])
}

fn (e &Eval) sum_variant_matches_target(sum SumValue, target_id u32) bool {
	resolved_target := e.resolve_as_target_type(target_id)
	if resolved_target == 0 {
		return false
	}
	if sum.variant_name != 0 {
		if e.sum_direct_variant_matches(sum, target_id, resolved_target) {
			return true
		}
		payload := *sum.payload
		if payload is SumValue {
			if e.sum_should_recurse_into_payload(sum, payload, target_id) {
				return e.value_matches_type_name(payload, target_id)
			}
			return false
		}
		if e.sum_type_has_direct_variant_nominal(sum.type_name, sum.variant_name) {
			return false
		}
	}
	if e.is_interface_type_name(resolved_target) {
		if sum.variant_name != 0 && !e.runtime_type_matches_target(sum.variant_name, resolved_target)
			&& e.sum_type_has_direct_variant(sum.type_name, sum.variant_name) {
			return false
		}
	}
	return (sum.variant_name != 0 && e.runtime_type_matches_target(sum.variant_name, resolved_target))
		|| e.value_matches_type_name(*sum.payload, target_id)
}

fn (e &Eval) value_matches_type_name(value Value, target_name_id u32) bool {
	name := e.resolve_as_target_type(target_name_id)
	if name == 0 {
		return false
	}
	if value is ReferenceValue {
		if !is_reference_type(name) {
			return false
		}
		actual_base := eval_pointer_base_type_id(value.type_name)
		target_base := eval_pointer_base_type_id(name)
		if e.runtime_type_matches_target(actual_base, target_base) {
			return true
		}
		return e.is_interface_type_name(target_base)
			&& e.type_id_implements_interface(actual_base, target_base)
	}
	if value is InterfaceValue {
		if e.is_interface_type_name(name) {
			return e.runtime_type_matches_target(value.type_name, name)
				|| e.type_id_implements_interface(value.concrete_type, name)
		}
		return e.interface_concrete_matches_target(value, target_name_id)
	}
	matched := match value {
		bool { name == flat.source_type_bool }
		i64 {
			name in [flat.source_type_int, flat.source_type_i8, flat.source_type_i16,
				flat.source_type_i32, flat.source_type_i64, flat.source_type_u8, flat.source_type_u16,
				flat.source_type_u32, flat.source_type_u64, flat.source_type_isize,
				flat.source_type_usize, flat.source_type_uint, flat.source_type_rune,
				flat.source_type_char]
		}
		WideInteger { e.runtime_type_matches_target(value.typ, name) }
		EnumValue { e.runtime_type_matches_target(value.type_name, name) }
		f64 { name in [flat.source_type_f32, flat.source_type_f64] }
		string { name == flat.source_type_string }
		ArrayValue {
			if name == eval_type_array {
				true
			} else if value.is_fixed {
				if value.packed_type != 0 && e.runtime_type_matches_target(value.packed_type, name) {
					true
				} else if !is_fixed_array_type_name(name) {
					false
				} else {
					mut len_ok := true
					if expected_len := e.sizeof_fixed_array_len(fixed_array_len_text(name),
						e.current_module_name(), []) {
						len_ok = int(expected_len) == value.array_len()
					}
					len_ok && e.runtime_type_matches_target(value.elem_type_name,
						fixed_array_elem_type_name(name))
				}
			} else if !flat.source_type_shape(name).has(.array_type) {
				false
			} else {
				e.runtime_type_matches_target(value.elem_type_name,
					flat.source_type_syntax(name).raw_base())
			}
		}
		MapValue {
			if !flat.source_type_shape(name).has(.map_type) {
				false
			} else {
				key_type, value_type := split_map_type(name)
				e.runtime_type_matches_target(value.key_type_name, key_type)
					&& e.runtime_type_matches_target(value.value_type_name, value_type)
			}
		}
		StructValue {
			if value.wrapper == .option && flat.source_type_shape(name).has(.option_type) {
				state := value.fields['state'] or { Value(i64(0)) }
				if state is i64 && state != 0 {
					true
				} else if data := value.fields['data'] {
					e.value_matches_type_name(data, flat.source_type_syntax(name).raw_base())
				} else {
					true
				}
			} else if value.wrapper == .result && flat.source_type_shape(name).has(.result_type) {
				is_err := value.fields['is_error'] or { Value(false) }
				if is_err is bool && is_err {
					true
				} else if data := value.fields['data'] {
					e.value_matches_type_name(data, flat.source_type_syntax(name).raw_base())
				} else {
					true
				}
			} else {
				e.runtime_type_matches_target(value.type_name, name)
			}
		}
		SumValue {
			e.runtime_type_matches_target(value.type_name, name)
				|| e.sum_variant_matches_target(value, target_name_id)
		}
		FnValue {
			actual_fn := e.fn_value_type_id(value)
			target_fn := e.canonical_fn_type_id(name, e.current_module_name())
			actual_fn != 0 && actual_fn == target_fn
		}
		TypeValue { name in [eval_type_type, eval_type_types_type] }
		else { false }
	}
	if matched {
		return true
	}
	if value !is SumValue && e.is_interface_type_name(name) {
		return e.type_id_implements_interface(e.runtime_type_id(value), name)
	}
	return false
}

fn (e &Eval) type_name_matches(actual_id u32, expected_id u32) bool {
	return e.normalize_type_name(actual_id) == e.normalize_type_name(expected_id)
}

fn (e &Eval) type_value_module_name(value TypeValue) string {
	if flat.source_type_shape(value.name).has(.dotted) {
		return flat.source_type_name(flat.source_type_syntax(value.name).qualifier())
	}
	return e.current_module_name()
}

fn is_builtin_type_name(name_id u32) bool {
	return is_builtin_str_receiver_type_name(name_id)
		|| name_id in [flat.source_type_void, flat.source_type_voidptr, flat.source_type_charptr,
			flat.source_type_byteptr, eval_type_array]
}

fn (e &Eval) qualify_type_name(module_name string, type_name_id u32) u32 {
	name := e.resolve_import_alias_type_id(type_name_id)
	shape := flat.source_type_shape(name)
	if name == 0 || shape.has(.dotted) || shape.has(.array_type) || shape.has(.map_type)
		|| is_builtin_type_name(name) {
		return name
	}
	if module_name != '' && module_name != 'main' && module_name != 'builtin' {
		return flat.source_type_composition_two(.qualified, flat.source_type_id(module_name), name)
	}
	return name
}

fn (e &Eval) normalize_type_name(type_name_id u32) u32 {
	name := eval_pointer_base_type_id(e.comptime_bound_type(type_name_id))
	if name == 0 { return 0 }
	if generic := e.qualify_generic_type_name(e.current_module_name(), name) {
		return generic
	}
	return e.qualify_type_name(e.current_module_name(), name)
}

fn (e &Eval) qualify_declared_type_name(module_name string, file_name string, type_name_id u32) u32 {
	context := e.declaration_type_context(module_name, file_name)
	return context.qualify_nested_type_name(module_name, type_name_id)
}

// Declaration context avoids caller locals and resolves imports from the declaring file.
fn (e &Eval) declaration_type_context(module_name string, file_name string) Eval {
	mut context := *e
	context.call_stack = [CallFrame{ module_name: module_name, file_name: file_name }]
	context.scopes = []ScopeFrame{}
	context.sizeof_type_bindings = map[u32]TypeLayout{}
	return context
}

fn (e &Eval) infer_sizeof_operand_type_name(id flat.NodeId, seen []flat.NodeId, from_const bool) u32 {
	node := e.node(id)
	if from_const && node.kind == .ident && node.typ == 0 {
		return e.sizeof_const_type_name(node.value, seen) or { u32(0) }
	}
	if node.typ == 0 && node.kind == .selector && node.children_count > 0 {
		base := e.node(e.child(node, 0))
		if base.kind == .ident && (from_const || !e.lookup_var(base.value).found) {
			module_name := e.resolve_module_name(base.value)
			if typ := e.sizeof_const_type_name('${module_name}.${node.value}', seen) { return typ }
		}
		base_type := e.infer_sizeof_operand_type_name(e.child(node, 0), seen, from_const)
		if base_type != 0 { return e.struct_field_type_name_by_type(base_type, node.value) }
	}
	if node.typ == 0 && node.kind == .paren && node.children_count > 0 {
		return e.infer_sizeof_operand_type_name(e.child(node, 0), seen, from_const)
	}
	if node.typ == 0 && node.kind == .prefix && node.children_count > 0 {
		typ := e.infer_sizeof_operand_type_name(e.child(node, 0), seen, from_const)
		if typ != 0 {
			if node.op == .amp { return flat.source_type_composition_one(.pointer, typ) }
			if node.op == .mul { return e.dereferenced_type_name(typ) }
		}
	}
	if node.typ == 0 && node.kind == .index && node.children_count > 0 {
		typ := e.infer_sizeof_operand_type_name(e.child(node, 0), seen, from_const)
		shape := flat.source_type_shape(typ)
		if shape.has(.array_type) { return flat.source_type_syntax(typ).raw_base() }
		if is_fixed_array_type_name(typ) { return fixed_array_elem_type_name(typ) }
		if shape.has(.map_type) {
			_, value_type := split_map_type(typ)
			return value_type
		}
	}
	if from_const && node.kind == .call && node.typ == 0 && node.children_count > 0 {
		if e.comptime_mode {
			if typ := e.comptime_call_return_type(node) { return typ }
		}
		return e.infer_call_return_type_name(e.child(node, 0), false)
	}
	typ := e.infer_expr_type_name(id)
	if typ != 0 { return typ }
	if e.comptime_mode && node.kind == .ident && node.value in e.comptime_runtime_bindings {
		return 0
	}
	if node.kind == .ident { return e.sizeof_const_type_name(node.value, seen) or { u32(0) } }
	return 0
}

fn (e &Eval) sizeof_const_type_name(name string, seen []flat.NodeId) ?u32 {
	mut module_name := e.current_module_name()
	mut constant_name := name
	name_id := flat.source_type_id(name)
	if flat.source_type_shape(name_id).has(.dotted) && name !in e.consts[module_name] {
		qualified := flat.source_type_syntax(e.resolve_import_alias_type_id(name_id))
		module_name = flat.source_type_name(qualified.qualifier())
		constant_name = flat.source_type_name(qualified.unqualified())
	}
	if module_name in e.consts && constant_name in e.consts[module_name] {
		entry := e.consts[module_name][constant_name]
		if entry.node in seen || entry.node in e.comptime_const_type_stack { return none }
		mut context := e.declaration_type_context(entry.module_name, entry.file_name)
		if e.comptime_mode {
			context.comptime_const_type_stack = e.comptime_const_type_stack.clone()
			context.comptime_const_type_stack << entry.node
		}
		node := e.node(entry.node)
		if node.typ != 0 {
			return context.qualify_nested_type_name(entry.module_name, node.typ)
		}
		if node.children_count > 0 {
			mut visited := seen.clone()
			visited << entry.node
			return context.infer_sizeof_operand_type_name(e.child(node, 0), visited, true)
		}
	}
	if e.comptime_mode && !name.contains('.') {
		file_name := e.current_file_name()
		if file_name in e.file_import_symbols && name in e.file_import_symbols[file_name] {
			imported := e.file_import_symbols[file_name][name]
			if imported != module_name {
				return e.sizeof_const_type_name('${imported}.${name}', seen)
			}
		}
		if module_name != 'builtin' && 'builtin' in e.consts && name in e.consts['builtin'] {
			return e.sizeof_const_type_name('builtin.${name}', seen)
		}
	}
	return none
}

fn (e &Eval) sizeof_type_name(name_id u32) i64 {
	return e.sizeof_type_name_in_module(name_id, e.current_module_name(), [])
}

fn (e &Eval) sizeof_type_name_in_module(name_id u32, module_name string, seen []TypeLayoutVisit) i64 {
	return e.sizeof_type_layout(name_id, module_name, seen).size
}

fn sizeof_aligned_size(size i64, align i64) i64 {
	return if align > 1 { (size + align - 1) / align * align } else { size }
}

fn (e &Eval) sizeof_is_generic_aggregate(name_id u32, module_name string) bool {
	if base, _ := sizeof_generic_parts(name_id) {
		qualified := e.qualify_type_name(module_name, base)
		if info := e.structs[qualified] { return info.params.len > 0 }
		if alias := e.type_alias_info_in_module(base, module_name) { return alias.params.len > 0 }
	}
	return false
}

fn sizeof_generic_parts(name_id u32) ?(u32, []u32) {
	if !flat.source_type_shape(name_id).has(.bracketed) { return none }
	syntax := flat.source_type_syntax(name_id)
	if !syntax.receiver_app_valid() { return none }
	text := eval_trimmed_source_type_id(syntax.receiver_app_inner())
	if text == 0 { return none }
	parts := split_multi_return_types(flat.source_type_composition_one(.multi_return, text))
	return syntax.receiver_app_base(), if parts.len > 0 { parts } else { [text] }
}

fn (e &Eval) sizeof_generic_context(module_name string, file_name string, params []string, args_ids []u32, caller_module string, seen []TypeLayoutVisit) Eval {
	mut context := e.declaration_type_context(module_name, file_name)
	if params.len != args_ids.len { return context }
	// Resolve each argument before entering the declaration's module. Layout bindings
	// keep caller types distinct from same-named types in imported generic fields.
	for i, param in params {
		context.sizeof_type_bindings[flat.source_type_id(param)] = e.sizeof_type_layout(args_ids[i], caller_module, seen)
	}
	return context
}

fn (e &Eval) sizeof_type_layout(raw_name_id u32, module_name string, seen []TypeLayoutVisit) TypeLayout {
	trimmed_id := eval_trimmed_source_type_id(e.comptime_bound_type(raw_name_id))
	if e.sizeof_type_bindings.len > 0 {
		if layout := e.sizeof_type_bindings[trimmed_id] { return layout }
	}
	name_id := e.qualify_nested_type_name(module_name, trimmed_id)
	shape := flat.source_type_shape(name_id)
	pointer_size := if e.comptime_mode { i64(e.prefs.target.pointer_bits / 8) } else { i64(8) }
	if shape.has(.pointer) { return TypeLayout{ size: pointer_size, align: pointer_size } }
	if e.comptime_mode && name_id in [flat.source_type_int, flat.source_type_uint,
		flat.source_type_isize, flat.source_type_voidptr, flat.source_type_byteptr,
		flat.source_type_charptr] {
		return TypeLayout{ size: pointer_size, align: pointer_size }
	}
	for entry in seen {
		if entry.source_id == name_id && entry.module_name == module_name {
			return TypeLayout{ size: 8, align: 8 }
		}
	}
	mut visited := seen.clone()
	visited << TypeLayoutVisit{ source_id: name_id, module_name: module_name }
	// Generic aliases need the caller's layout bindings before entering their
	// declaration module. The generic branch below preserves those bindings.
	if !e.sizeof_is_generic_aggregate(name_id, module_name) {
		if alias := e.type_alias_info_in_module(name_id, module_name) {
			context := e.declaration_type_context(alias.module_name, alias.file_name)
			return context.sizeof_type_layout(alias.target, alias.module_name, visited)
		}
	}
	if variants := e.sum_types.type_ids(name_id) {
		return e.sizeof_sum_layout(variants, module_name, visited)
	}
	if (shape.has(.map_type) && !e.comptime_mode) || shape.has(.function_spaced) || shape.has(.channel_type)
		|| shape.has(.thread_type) {
		return TypeLayout{ size: pointer_size, align: pointer_size }
	}
	if shape.has(.optional) {
		// An option is `{ bool ok; T value; }`, and a result keeps its 16 byte IError
		// in a union with the value. A bare `?` or `!` stores an `int`.
		elem_name := eval_trimmed_source_type_id(flat.source_type_syntax(name_id).raw_base())
		elem := if elem_name in [u32(0), flat.source_type_void] {
			TypeLayout{ size: 4, align: 4 }
		} else {
			e.sizeof_type_layout(elem_name, module_name, visited)
		}
		if shape.has(.option_type) {
			align := if elem.align > 1 { elem.align } else { i64(1) }
			return TypeLayout{ size: sizeof_aligned_size(sizeof_aligned_size(1, align) + elem.size, align), align: align }
		}
		align := if elem.align > pointer_size { elem.align } else { pointer_size }
		union_size := sizeof_aligned_size(if elem.size > 2 * pointer_size {
			elem.size
		} else {
			2 * pointer_size
		}, align)
		return TypeLayout{ size: sizeof_aligned_size(1, align) + union_size, align: align }
	}
	if info := flat.packed_array(name_id) { return TypeLayout{ size: info.bytes, align: 1 } }
	if is_fixed_array_type_name(name_id) && !e.sizeof_is_generic_aggregate(name_id, module_name) {
		if len := e.sizeof_fixed_array_len(fixed_array_len_text(name_id), module_name, []) {
			if len >= 0 {
				elem := e.sizeof_type_layout(fixed_array_elem_type_name(name_id), module_name, visited)
				return TypeLayout{ size: len * elem.size, align: elem.align }
			}
		}
		return TypeLayout{ size: 8, align: 8 }
	}
	if backing := e.enum_types[name_id] {
		context := e.declaration_type_context(backing.module_name, backing.file_name)
		return context.sizeof_type_layout(backing.target, backing.module_name, visited)
	}
	mut struct_type_name := if shape.has(.array_type) {
		eval_type_array
	} else if e.comptime_mode && shape.has(.map_type) {
		flat.source_type_id('map')
	} else {
		name_id
	}
	mut args := []u32{}
	if base, parameters := sizeof_generic_parts(name_id) {
		struct_type_name = base
		args = parameters.clone()
		if alias := e.type_alias_info_in_module(base, module_name) {
			if alias.params.len == args.len {
				context := e.sizeof_generic_context(alias.module_name, alias.file_name, alias.params, args, module_name, visited)
				return context.sizeof_type_layout(alias.target, alias.module_name, visited)
			}
		}
	}
	struct_name := e.resolve_struct_type_name_in_module(struct_type_name, module_name)
	if info := e.structs[struct_name] {
		context := e.sizeof_generic_context(info.module_name, info.file_name, info.params, args, module_name, visited)
		mut size := i64(0)
		mut align := i64(1)
		for field in info.fields {
			layout := context.sizeof_type_layout(field.typ, field.module_name, visited)
			field_align := if info.pack > 0 && info.pack < layout.align {
				info.pack
			} else {
				layout.align
			}
			if field_align > align { align = field_align }
			if info.is_union {
				if layout.size > size { size = layout.size }
			} else {
				size = sizeof_aligned_size(size, field_align) + layout.size
			}
		}
		if info.align > align { align = info.align }
		return TypeLayout{ size: sizeof_aligned_size(size, align), align: align }
	}
	if shape.has(.array_type) || name_id == eval_type_array {
		return TypeLayout{ size: 6 * pointer_size, align: pointer_size }
	}
	name := flat.source_type_name(name_id)
	if flat.is_custom_integer_name(name) {
		size := (i64(flat.integer_width(name)) + 7) / 8
		align := if size in [i64(1), 2, 4] {
			size
		} else if size % 8 == 0 {
			i64(8)
		} else {
			i64(1)
		}
		return TypeLayout{ size: size, align: align }
	}
	return match name_id {
		flat.source_type_bool, flat.source_type_i8, flat.source_type_u8, flat.source_type_char {
			TypeLayout{ size: 1, align: 1 }
		}
		flat.source_type_i16, flat.source_type_u16 { TypeLayout{ size: 2, align: 2 } }
		flat.source_type_i32, flat.source_type_u32, flat.source_type_rune, flat.source_type_f32 {
			TypeLayout{ size: 4, align: 4 }
		}
		eval_type_i128, eval_type_u128 { TypeLayout{ size: 16, align: 16 } }
		flat.source_type_string { TypeLayout{ size: 3 * pointer_size, align: pointer_size } }
		eval_type_ierror { TypeLayout{ size: 2 * pointer_size, align: pointer_size } }
		flat.source_type_i64, flat.source_type_u64, flat.source_type_f64 {
			TypeLayout{
				size:  8
				align: if e.comptime_mode && e.prefs.target.arch == 'x86' && e.prefs.target.os != 'windows' {
					i64(4)
				} else {
					i64(8)
				}
			}
		}
		else { TypeLayout{ size: 8, align: 8 } }
	}
}

fn (e &Eval) sizeof_sum_layout(variants []u32, module_name string, seen []TypeLayoutVisit) TypeLayout {
	mut size := i64(1)
	mut align := i64(1)
	mut owns_pointer := false
	for variant in variants {
		layout := e.sizeof_type_layout(variant, module_name, seen)
		if layout.size > size { size = layout.size }
		if layout.align > align { align = layout.align }
		owns_pointer = owns_pointer || e.sum_variant_has_pointer_payload(variant, module_name, []u32{})
	}
	header := if owns_pointer {
		if e.comptime_mode { i64(e.prefs.target.pointer_bits / 8) } else { i64(8) }
	} else {
		i64(4)
	}
	offset := sizeof_aligned_size(header, align)
	if align < 4 { align = 4 }
	return TypeLayout{ size: sizeof_aligned_size(offset + size, align), align: align }
}

// sum_variant_has_pointer_payload follows nominal aliases without entering value containers.
fn (e &Eval) sum_variant_has_pointer_payload(raw_name_id u32, module_name string, seen []u32) bool {
	name_id := e.qualify_nested_type_name(module_name, raw_name_id)
	if flat.source_type_shape(name_id).has(.pointer)
		|| name_id in [flat.source_type_voidptr, flat.source_type_byteptr, flat.source_type_charptr] {
		return true
	}
	if name_id in seen { return false }
	if alias := e.type_alias_info_in_module(name_id, module_name) {
		mut visited := seen.clone()
		visited << name_id
		context := e.declaration_type_context(alias.module_name, alias.file_name)
		return context.sum_variant_has_pointer_payload(alias.target, alias.module_name, visited)
	}
	return false
}

fn (e &Eval) sizeof_fixed_array_len(text string, module_name string, seen []flat.NodeId) ?i64 {
	if len := fixed_array_len_literal(text) {
		return i64(len)
	}
	mut constant_name := text
	mut constant_module := module_name
	text_id := flat.source_type_id(text)
	if flat.source_type_shape(text_id).has(.dotted) {
		qualified := flat.source_type_syntax(e.resolve_import_alias_type_id(text_id))
		constant_module = flat.source_type_name(qualified.qualifier())
		constant_name = flat.source_type_name(qualified.unqualified())
	}
	if constant_module in e.consts && constant_name in e.consts[constant_module] {
		entry := e.consts[constant_module][constant_name]
		if entry.node in seen {
			return none
		}
		node := e.node(entry.node)
		if node.children_count > 0 {
			mut visited := seen.clone()
			visited << entry.node
			context := e.declaration_type_context(entry.module_name, entry.file_name)
			return context.sizeof_integer_expr(e.child(node, 0), constant_module, visited)
		}
	}
	return none
}

fn (e &Eval) sizeof_integer_expr(id flat.NodeId, module_name string, seen []flat.NodeId) ?i64 {
	node := e.node(id)
	match node.kind {
		.int_literal {
			return strconv.parse_int(clean_number_literal(node.value), util.v_literal_parse_base(node.value), 64) or { return none }
		}
		.ident {
			return e.sizeof_fixed_array_len(node.value, module_name, seen)
		}
		.selector {
			base := e.node(e.child(node, 0))
			if base.kind == .ident {
				return e.sizeof_fixed_array_len('${base.value}.${node.value}', module_name, seen)
			}
			return none
		}
		.cast_expr, .as_expr, .paren {
			return e.sizeof_integer_expr(e.child(node, 0), module_name, seen)
		}
		.prefix {
			value := e.sizeof_integer_expr(e.child(node, 0), module_name, seen) or { return none }
			return match node.op {
				.plus { value }
				.minus { -value }
				.bit_not { ~value }
				else { return none }
			}
		}
		.infix {
			left := e.sizeof_integer_expr(e.child(node, 0), module_name, seen) or { return none }
			right := e.sizeof_integer_expr(e.child(node, 1), module_name, seen) or { return none }
			if node.op in [.div, .mod] && right == 0 {
				return none
			}
			return match node.op {
				.plus { left + right }
				.minus { left - right }
				.mul { left * right }
				.div { left / right }
				.mod { left % right }
				.amp { left & right }
				.pipe { left | right }
				.xor { left ^ right }
				.left_shift, .right_shift, .right_shift_unsigned {
					if right < 0 || right >= 64 {
						return none
					}
					match node.op {
						.left_shift { left << right }
						.right_shift { left >> right }
						else { i64(u64(left) >>> right) }
					}
				}
				.power { eval_integer_power(left, right) }
				else { return none }
			}
		}
		else {
			return none
		}
	}
}

fn (e &Eval) expect_string_arg(args []Value, index int) !string {
	if index >= args.len {
		return error('v.eval: missing argument ${index}')
	}
	return e.value_string(args[index])
}

fn (e &Eval) value_as_bool(value Value) !bool {
	match value {
		bool { return value }
		i64 { return value != 0 }
		EnumValue { return value.value != 0 }
		VoidValue { return false }
		else { return error('v.eval: `${e.runtime_type_name(value)}` can not be used as bool') }
	}
}

fn (e &Eval) value_as_int(value Value) !i64 {
	match value {
		WideInteger { return value.low_word() }
		i64 {
			return value
		}
		ReferenceValue { return e.reference_address(value) }
		EnumValue {
			return value.value
		}
		f64 {
			return i64(value)
		}
		bool {
			return if value { i64(1) } else { i64(0) }
		}
		string {
			return strconv.common_parse_int(value, 10, 64, true, false) or { i64(0) }
		}
		StructValue {
			if 'value' in value.fields {
				return e.value_as_int(value.fields['value'] or { void_value() })
			}
		}
		else {}
	}

	if !e.comptime_mode {
		return error('v.eval: `${e.runtime_type_name(value)}` can not be used as int in `${e.current_function_label()}`')
	}
	return error('v.eval: `${e.runtime_type_name(value)}` can not be used as int')
}

fn (e &Eval) value_as_f64(value Value) !f64 {
	match value {
		f64 { return value }
		i64 { return f64(value) }
		EnumValue { return f64(value.value) }
		bool { return if value { 1.0 } else { 0.0 } }
		string { return strconv.atof64(value, allow_overflow: true) or { 0.0 } }
		else { return error('v.eval: `${e.runtime_type_name(value)}` can not be used as float') }
	}
}

fn (e &Eval) value_string(value Value) string {
	match value {
		WideInteger { return value.number.str() }
		ReferenceValue { return if is_nil_reference(value) { 'nil' } else { '<pointer>' } }
		bool {
			return value.str()
		}
		i64 {
			return value.str()
		}
		EnumValue {
			return e.enum_value_string(value)
		}
		f64 {
			return value.str()
		}
		string {
			return value
		}
		VoidValue {
			return ''
		}
		ArrayValue {
			return '[' + (e.array_values(value) or { []Value{} }).map(e.value_string(it)).join(', ') + ']'
		}
		MapValue {
			return '{' +
				value.map_entries().map('${e.value_string(it.key)}: ${e.value_string(it.value)}').join(', ') +
				'}'
		}
		ModuleValue {
			return value.name
		}
		RangeValue {
			return '${value.start}..${value.end}'
		}
		StructValue {
			if value.type_name == eval_type_os_result && 'output' in value.fields {
				return e.value_string(value.fields['output'] or { void_value() })
			}
			return e.default_struct_string(value)
		}
		SumValue {
			return e.value_string(value.payload)
		}
		InterfaceValue {
			return e.value_string(*value.payload)
		}
		TupleValue {
			return value.values.map(e.value_string(it)).join(', ')
		}
		TypeValue {
			return value.name_text()
		}
		FnValue {
			return '<fn>'
		}
	}
}

fn (mut e Eval) display_string(value Value) !string {
	match value {
		ArrayValue {
			mut parts := []string{cap: value.array_len()}
			for item in e.array_values(value)! {
				parts << e.display_string(item)!
			}
			return '[' + parts.join(', ') + ']'
		}
		MapValue {
			mut parts := []string{cap: value.map_storage().entries.len}
			for entry in value.map_entries() {
				key := e.display_string(entry.key)!
				map_value := e.display_string(entry.value)!
				parts << '${key}: ${map_value}'
			}
			return '{' + parts.join(', ') + '}'
		}
		StructValue {
			if value.type_name == eval_type_os_result && 'output' in value.fields {
				return e.display_string(value.fields['output'] or { void_value() })
			}
			if target := e.resolve_method_target(value.type_name, 'str') {
				result := e.call_method_target(value, target, [])!
				return e.value_string(result.value)
			}
			return e.default_struct_string(value)
		}
		SumValue {
			return e.display_string(value.payload)
		}
		InterfaceValue {
			return e.display_string(*value.payload)
		}
		TupleValue {
			mut parts := []string{cap: value.values.len}
			for item in value.values {
				parts << e.display_string(item)!
			}
			return parts.join(', ')
		}
		else {
			return e.value_string(value)
		}
	}
}

fn (e &Eval) default_struct_string(value StructValue) string {
	if value.fields.len == 0 {
		return '${value.type_name_text()}{}'
	}
	mut names := []string{}
	fields := e.struct_fields(value.type_name)
	for field in fields {
		if field.name in value.fields {
			names << field.name
		}
	}
	if names.len == 0 {
		names = value.fields.keys()
		names.sort()
	}
	mut out := '${value.type_name_text()}{\n'
	for name in names {
		field_value := value.fields[name] or { void_value() }
		out += '    ${name}: ${e.struct_field_value_string(field_value)}\n'
	}
	out += '}'
	return out
}

fn (e &Eval) struct_field_value_string(value Value) string {
	match value {
		string {
			return "'${value}'"
		}
		else {
			return e.value_string(value)
		}
	}
}

fn (e &Eval) enum_value_string(value EnumValue) string {
	enum_name := e.normalize_type_name(value.type_name)
	if fields := e.enum_fields[enum_name] {
		module_name := if flat.source_type_shape(enum_name).has(.dotted) {
			flat.source_type_name(flat.source_type_syntax(enum_name).qualifier())
		} else {
			e.current_module_name()
		}
		short_name := flat.source_type_name(flat.source_type_syntax(enum_name).unqualified())
		if module_name in e.consts {
			for field in fields {
				if entry := e.consts[module_name]['${short_name}.${field}'] {
					if e.value_as_int(entry.value) or { i64(-1) } == value.value {
						return field
					}
				}
			}
		}
		index := int(value.value)
		if index >= 0 && index < fields.len {
			return fields[index]
		}
	}
	return value.value.str()
}

fn (e &Eval) runtime_type_name(value Value) string {
	match value {
		WideInteger { return flat.source_type_name(value.typ) }
		ReferenceValue { return flat.source_type_name(value.type_name) }
		bool { return 'bool' }
		i64 { return 'int' }
		EnumValue { return value.type_name_text() }
		f64 { return 'f64' }
		string { return 'string' }
		VoidValue { return 'void' }
		ArrayValue { return '[]${value.elem_type_name_text()}' }
		MapValue { return 'map[${value.key_type_name_text()}]${value.value_type_name_text()}' }
		ModuleValue { return 'module' }
		RangeValue { return 'range' }
		StructValue { return value.type_name_text() }
		SumValue { return value.type_name_text() }
		InterfaceValue { return flat.source_type_name(value.type_name) }
		TupleValue { return 'tuple' }
		TypeValue { return value.name_text() }
		FnValue { return 'fn' }
	}
}

fn (e &Eval) runtime_type_id(value Value) u32 {
	return match value {
		WideInteger { value.typ }
		ReferenceValue { value.type_name }
		bool { flat.source_type_bool }
		i64 { flat.source_type_int }
		EnumValue { value.type_name }
		f64 { flat.source_type_f64 }
		string { flat.source_type_string }
		VoidValue { flat.source_type_void }
		ArrayValue {
			if value.packed_type != 0 {
				value.packed_type
			} else if value.is_fixed {
				flat.source_type_fixed_array(value.array_len(), '', value.elem_type_name, false)
			} else {
				flat.source_type_composition_one(.array, value.elem_type_name)
			}
		}
		MapValue {
			flat.source_type_composition_two(.map, value.key_type_name, value.value_type_name)
		}
		ModuleValue { eval_type_module }
		RangeValue { eval_type_range }
		StructValue { value.type_name }
		SumValue { value.type_name }
		InterfaceValue { value.type_name }
		TupleValue { eval_type_tuple }
		TypeValue { value.name }
		FnValue {
			sig := e.fn_value_type_id(value)
			if sig != 0 { sig } else { eval_type_fn }
		}
	}
}

fn (mut e Eval) write_stdout(s string) {
	if e.capture_output {
		e.stdout_data += s
	} else {
		print(s)
	}
}

fn (mut e Eval) write_stderr(s string) {
	if e.capture_output {
		e.stderr_data += s
	} else {
		eprint(s)
	}
}

// typ_text resolves the indexed source type spelling.
@[inline]
fn (value &GlobalEntry) typ_text() string {
	return flat.source_type_name(value.typ)
}

// typ_text resolves the indexed source type spelling.
@[inline]
fn (value &FieldInfo) typ_text() string {
	return flat.source_type_name(value.typ)
}

// return_type_text resolves the indexed source type spelling.
@[inline]
fn (value &CallFrame) return_type_text() string {
	return flat.source_type_name(value.return_type)
}

// elem_type_name_text resolves the indexed source type spelling.
@[inline]
pub fn (value &ArrayValue) elem_type_name_text() string {
	return flat.source_type_name(value.elem_type_name)
}

// type_name_text resolves the indexed source type spelling.
@[inline]
pub fn (value &EnumValue) type_name_text() string {
	return flat.source_type_name(value.type_name)
}

// key_type_name_text resolves the indexed source type spelling.
@[inline]
pub fn (value &MapValue) key_type_name_text() string {
	return flat.source_type_name(value.key_type_name)
}

// value_type_name_text resolves the indexed source type spelling.
@[inline]
pub fn (value &MapValue) value_type_name_text() string {
	return flat.source_type_name(value.value_type_name)
}

// type_name_text resolves the indexed source type spelling.
@[inline]
pub fn (value &StructValue) type_name_text() string {
	return flat.source_type_name(value.type_name)
}

// type_name_text resolves the indexed source type spelling.
@[inline]
pub fn (value &SumValue) type_name_text() string {
	return flat.source_type_name(value.type_name)
}

// variant_name_text resolves the indexed source type spelling.
@[inline]
pub fn (value &SumValue) variant_name_text() string {
	return flat.source_type_name(value.variant_name)
}

// type_name_text resolves the indexed source type spelling.
@[inline]
fn (value &SmartcastBinding) type_name_text() string {
	return flat.source_type_name(value.type_name)
}

// target_text resolves the stored source spelling for a text consumer.
fn (value &TypeAliasInfo) target_text() string {
	return flat.source_type_name(value.target)
}

// name_text resolves the stored source spelling for a text consumer.
pub fn (value &TypeValue) name_text() string {
	return flat.source_type_name(value.name)
}

// name_text resolves the stored type name at a textual boundary.
fn (info &StructInfo) name_text() string {
	return flat.source_type_name(info.name)
}

fn eval_trimmed_source_type_id(type_id u32) u32 {
	return if flat.source_type_shape(type_id).has(.padded) {
		flat.source_type_syntax(type_id).trimmed()
	} else {
		type_id
	}
}

fn (e &Eval) resolve_import_alias_type_id(type_id u32) u32 {
	if !flat.source_type_shape(type_id).has(.dotted) { return type_id }
	syntax := flat.source_type_syntax(type_id)
	alias := flat.source_type_name(syntax.first_dot_prefix())
	real_module := e.resolve_module_name(alias)
	if real_module == alias { return type_id }
	return flat.source_type_composition_two(.qualified, flat.source_type_id(real_module), syntax.first_dot_suffix())
}

// eval_pointer_base_type_id strips the pointer spelling grammar without decoding plain identities.
fn eval_pointer_base_type_id(source_id u32) u32 {
	return if flat.source_type_shape(source_id).has(.pointer) {
		flat.source_type_syntax(source_id).pointer_raw_base()
	} else {
		source_id
	}
}

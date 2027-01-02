module parser

import compress.gzip
import compress.zlib
import hash.fnv1a
import os
import strconv
import strings
import sync
import v.cmdexec
import v.flat
import v.pref
import v.scanner
import v.token
import v.util

const max_parse_diagnostics = 100
const max_expr_depth = 100
const parser_invalid_source_type = flat.source_type_id('invalid')

const inline_sum_type_deprecation = 'inline sum types have been deprecated and will be removed on January 1, 2023 due to complicating the language and the compiler too much; define named sum types with `type Foo = Bar | Baz` instead'

// https://www.felixcloutier.com/x86/lock
const inline_asm_allowed_lock_instructions = ['add', 'adc', 'and', 'btc', 'btr', 'bts', 'cmpxchg',
	'cmpxchg8b', 'cmpxchg16b', 'dec', 'inc', 'neg', 'not', 'or', 'sbb', 'sub', 'xor', 'xadd', 'xchg']

const inline_asm_prefixes_before_mnemonic = ['rep', 'repe', 'repz', 'repne', 'repnz']

const inline_asm_encoding_prefixes_before_mnemonic = ['rex', 'vex', 'xop']

const sql_query_data_alias_reserved_tokens = [
	'select',
	'from',
	'where',
	'set',
	'insert',
	'update',
	'delete',
	'create',
	'drop',
	'table',
	'order',
	'by',
	'limit',
	'offset',
	'dynamic',
]

// Diagnostic is a structured source-ingestion, lexical, or parse diagnostic.
pub struct Diagnostic {
pub:
	file           string
	pos            token.Pos
	line           int
	column         int
	severity       string
	message        string
	details        []string
	detail_pos     token.Pos
	detail_message string
}

struct MalformedScannerDeclaration {
	message string
	offset  int
	scope   token.Pos
}

struct SkippedComptimeLambdaScope {
	names         []string
	paren_depth   int
	bracket_depth int
	brace_depth   int
	block_depth   int
	body_pos      int
}

struct SkippedComptimeFnLiteralState {
mut:
	awaiting_params    bool
	in_params          bool
	base_paren_depth   int
	base_bracket_depth int
	base_brace_depth   int
	param_paren_depth  int
}

// Parser represents parser data used by parser.
pub struct Parser {
	prefs &pref.Preferences
mut:
	spec_predicates              map[string]SpecPredicate
	spec_interface_methods       map[string][]SpecInterfaceMethod
	spec_struct_interfaces       map[string][]string
	spec_struct_nodes            map[string]flat.NodeId
	spec_inherited_methods       map[string]bool
	parsing_spec_interface       bool
	s                            scanner.Scanner
	pending_children             []flat.NodeId
	tok                          token.Token
	lit                          string
	tok_pos                      int
	tok_end                      int
	prev_tok_end                 int
	peek_tok                     token.Token = .eof
	peek_lit                     string
	peek_pos                     int
	peek_end                     int
	has_peek                     bool
	cur_file                     string
	cur_file_id                  int
	next_file_id                 int = 1
	cur_module                   string
	is_translated                bool
	is_generated                 bool         // `@[generated] module x`: type names need not be capitalized
	file_type_names              map[u32]bool // source spelling IDs of types declared so far in the current file
	file_type_names_indexed      int          // nodes before this index are in `file_type_names`
	cur_fn                       string
	cur_fn_offset                int = -1
	unclosed_fn_offset           int = -1 // cur_fn_offset of the last function reported as missing its `}`
	cur_fn_generic_params        []string
	inside_type_fn               bool
	public_type_fn               bool
	cur_veb_ctx_name             string // source-level name of the active veb request context
	veb_tmpl_counter             int    // monotonic id for unique `$veb.html`/`$tmpl` builder var names
	module_features              u8
	public_predicates            map[flat.NodeId]flat.NodeId
	dynamic_predicates           map[flat.NodeId]bool
	has_veb_template             bool
	generated_template_sources   []GeneratedTemplateSource
	typed_template_names         map[string]string // typed-template key -> generated fn name, per file
	typed_template_counter       int               // monotonic id for collision-free typed-template fn names
	emitted_typed_templates      map[string]bool   // typed-template fns already emitted in this file
	html_template_stack          []string          // active `@html`/`$html` typed templates, for cycle detection
	in_generated_template        bool              // parsing generated template source, not a user file
	pending_template_diagnostics []TemplateDiagnostic
	may_have_local_types         bool
	cur_struct                   string   // receiver type name of the current method, for `@STRUCT`
	cur_method_is_static         bool     // distinguishes `Type.method()` from `(x Type) method()` for `@LOCATION`
	defer_depth                  int      // >0 while parsing a `defer` block body; gates `$res()` to defer contexts only
	defer_result_allowed         bool     // true when the active defer is guaranteed to run during function return
	unsafe_depth                 int      // >0 while parsing an `unsafe` block body
	defer_unsafe_depth           int      // `unsafe_depth` at the start of the innermost `defer` body
	nested_block_depth           int      // lexical block depth below the current function body's outer scope
	in_assign_rhs                bool     // the RHS of an assignment is depth-checked as a whole after parsing
	comptime_for_vars            []string // active `$for` loop variables; a `$if` that reads one is deferred to unroll time
	comptime_method_var          string   // innermost active `$for method in Type.methods` loop variable
	comptime_const_values        map[string]string
	comptime_string_consts       map[string]bool
	comptime_string_imports      map[string]string
	comptime_local_values        map[string]string
	imported_module_names        map[string]bool   // import aliases in the current file; not captured by inlined template closures
	imported_module_aliases      map[string]string // import alias -> full module path, for alias-aware intrinsics
	named_variant_import_types   map[u64]bool
	named_variant_import_scans   map[string]bool
	file_method_names            map[string]bool // qualified method names declared so far in the current file, for duplicate diagnostics
	check_imports                bool            // enabled by the compiler driver, but not by syntax-only parser clients
	// local_binding_* track the variable/parameter names currently in scope, so an inlined
	// template closure captures a bare callee only when it is an actual local binding (a
	// function-valued parameter/local) rather than a module/top-level function. Scoped like
	// comptime_value_*: a name is in scope when local_binding_counts[name] > 0.
	local_binding_counts              map[string]int
	global_names                      map[string]bool
	parse_batch_paths                 []string
	translated_sizeof_type_names      map[u64]bool
	translated_sizeof_const_names     map[string]bool
	translated_sizeof_global_names    map[string]bool
	translated_sizeof_scanned_modules map[string]bool
	// Context and type spelling IDs share the key layout of translated_sizeof_type_key.
	// Earlier lookups never rescan nodes already indexed.
	parsed_type_decls               map[u64]bool
	parsed_type_decls_end           int
	parsed_type_decls_dir           string
	parsed_type_decls_module        string
	parsed_type_decls_context       u32
	type_declaration_context_file   string
	type_declaration_context_module string
	type_declaration_context        u32
	// The sibling-file declarations the workers of one parse batch share (see
	// scan_translated_sizeof_declarations), and this worker's place among them.
	translated_sizeof_shared       &TranslatedSizeofShared = unsafe { nil }
	translated_sizeof_worker       int
	translated_sizeof_branch_evals int
	// The token buffer that scan_translated_sizeof_source reuses for every source
	// it indexes, and whether a scan holds it right now.
	sizeof_scan_tokens []InlineAsmScanToken
	sizeof_scan_busy   bool
	// The line table that the resolvers of a const prepass share.
	prepass_lines PrepassLineFile
	// The sources that a parallel parse batch read once for all of its passes
	// (see parse_files_dispatch); nil outside of such a batch.
	batch_sources &BatchSources = unsafe { nil }
	// C-allocated batch texts retained by unscoped parse chunks until source
	// storage can be released after parsing and comptime declaration resolution.
	batch_source_buffers []string
	// C-owned sources that outlive parsing because source_texts still borrows them.
	retained_source_buffers []string
	// The files that the caller expects in the batch after the next one, and the
	// parse of such files that the batch before this one did ahead of time (see
	// speculate_next_batch).
	next_batch_paths []string
	speculated_batch voidptr // &SpeculatedBatch
	// Set for a worker that parses files of the batch after the current one.
	parses_ahead bool
	// Texts that the caller read for the next parallel parse batch, which owns
	// them from then on (see preload_batch_source), and the index of each by path.
	batch_preloads                    []string
	batch_preload_index               map[string]int
	local_binding_undos               []LocalBindingUndo
	local_binding_scopes              []int
	active_lambda_param_counts        map[string]int
	comptime_value_undos              []ComptimeValueUndo
	comptime_value_scopes             []int
	pending_flag                      bool
	parsed_lifetime_names             []u32
	pending_json_as_number            bool // `@[json_as_number]` seen before the next enum decl
	pending_params                    bool
	pending_typedef                   bool
	pending_export                    string
	pending_noreturn                  bool
	pending_soa                       bool
	pending_has_aligned               bool
	pending_aligned                   string
	skip_next_decl                    bool
	disable_fn_body                   bool
	pending_decl_pub                  bool
	pending_decl_attrs                []string
	pending_decl_attr_kinds           []int
	pending_decl_attr_sources         []string
	pending_decl_has_non_plain_attrs  bool
	in_for_container                  bool
	in_select_branch_condition        int
	in_match_branch_condition         int
	in_array_literal                  int
	inside_array_init_type_expr       bool
	in_map_value                      int
	in_struct_init_value              int
	in_enum_field_value               int
	unsupported_inline_asm_guards     map[int]bool
	cross_asm_arch                    string
	cross_asm_pair                    bool
	parsing_inferred_fixed_array_type bool
	parsing_struct_field_type         bool
	in_const_value                    bool
	parsing_c_struct_fields           bool
	seen_default_param_value          bool
	diagnostic_limit_reached          bool
	local_type_names                  flat.TypeTextBindings
	local_type_decls_by_block         map[int][]string
	local_type_decls_indexed          bool
	local_type_scopes                 []LocalTypeScope
	anonymous_struct_types            AnonymousStructShapeCache
	anonymous_union_types             AnonymousStructShapeCache
	anonymous_struct_count            int
	// anonymous_aggregate_scope caches the name part that anonymous aggregates of
	// anonymous_aggregate_scope_file get; see anonymous_aggregate_file_scope.
	anonymous_aggregate_scope      string
	anonymous_aggregate_scope_file string
	sql_query_data_aliases         map[string]bool
	export_records                 []ExportRecord
	disabled_fn_records            []DisabledFnRecord
	// The offsets of the `#line` directives of the file that are between statements, or in
	// skipped code; report_misplaced_line_directives reports the others.
	accepted_line_directives map[int]bool
	// The probe caches that canonicalize the texts of each file of a batch (see
	// intern_parsed_node_texts): nil outside of a batch.
	text_value_cache &flat.TextProbeCache = unsafe { nil }
	text_type_cache  &flat.TextProbeCache = unsafe { nil }
	// The probe cache that rebinds node texts when a parallel parse is merged: a
	// scoped worker's lives in its arena and dies with it, the caller's serves
	// every merge (see parse_merge_copy_thread, merge_parsed_workers_parallel).
	merge_text_cache &flat.TextProbeCache = unsafe { nil }
	// What file_scan_hook answered for each file of the last parse batch.
	batch_scan_flags []u8
pub mut:
	a &flat.FlatAst = unsafe { nil }
	// no_source_digests leaves the SHA-256 of each parsed source out (see
	// token.File.index_line_starts). The driver enables this for ordinary builds.
	no_source_digests bool
	// quick_source_sums records the quick_sum of each parsed source instead of
	// its SHA-256 (see token.File.index_lines_with_quick_sum).
	quick_source_sums bool
	// keep_source_texts records the text of each parsed source in
	// FlatAst.source_texts, for the stages that would read the file again.
	keep_source_texts bool
	// preloaded_sources holds the text of files that the caller read already and
	// is about to parse (see preload_source).
	preloaded_sources map[string]string
	// file_scan_hook, when set, is called for every parsed file with the tree that
	// holds its nodes and their range, on the thread that parsed it; it may only
	// read those nodes. batch_file_scan_flags returns what it answered for the
	// files of the last batch.
	file_scan_hook             fn (&flat.FlatAst, int, int) u8 = unsafe { nil }
	parsed_v_files             int
	parsed_v_file_paths        []string
	parsed_v_header_files      int
	parsed_v_header_file_paths []string
	diagnostics                []Diagnostic
	// last_type_span is the source span of the most recently parsed type annotation.
	last_type_span token.Pos
	// receiver_type_span and receiver_name_span are the spans of the current method
	// receiver's type and name, set before fn_decl_body runs.
	receiver_type_span token.Pos
	receiver_name_span token.Pos
}

struct ScriptModeState {
mut:
	start       int = -1
	end         int = -1
	has_main_fn bool
	// Start/end offset pairs of statements after `main`, reported at the next
	// definition or the end of the file.
	after_main_spans []int
}

// reserve_selfhost_ast prepares the shared AST for a compiler-sized input
// without retaining successively doubled backing arrays during transform.
pub fn (mut p Parser) reserve_selfhost_ast() {
	// Reserve transform headroom without ensure_cap rounding the slabs up to the
	// next power of two. Parallel transform partitions this capacity, so extra
	// room also spreads worker writes across more physical pages. Keep both above
	// reserve_parallel_transform_ast's targets (9/4 of the nodes, 8/3 of the
	// children) with room for the compiler to grow: once the self-host AST
	// outgrows them, transform copies the whole ~115 MB node slab. These fit
	// 2.79M parsed nodes and 2.75M parsed children; the compiler had 1.89M of
	// each in 2026-11. The parallel transform cuts its work into many small
	// pieces, whose append regions need more slack than whole chunks do, so the
	// slabs are also a third larger than those targets alone would make them.
	// Untouched capacity costs no physical memory.
	selfhost_node_capacity := 6_291_456
	selfhost_child_capacity := 7_340_032
	if p.a.nodes.cap < selfhost_node_capacity {
		old_nodes := p.a.nodes
		p.a.nodes = []flat.Node{cap: selfhost_node_capacity}
		p.a.nodes << old_nodes
	}
	if p.a.children.cap < selfhost_child_capacity {
		old_children := p.a.children
		p.a.children = []flat.NodeId{cap: selfhost_child_capacity}
		p.a.children << old_children
	}
}

// enable_import_diagnostics enables parser diagnostics that require a complete
// source file rather than syntax-only parsing.
pub fn (mut p Parser) enable_import_diagnostics() {
	p.check_imports = true
}

// ExportRecord retains the source file until the final module name is known.
struct ExportRecord {
	file   string
	module string
	name   string
	qname  string
	value  string
}

// DisabledFnRecord is one `@[if flag ?]` function whose body is compiled out, with
// the file and the declared module that requalify_function_records needs.
struct DisabledFnRecord {
	name   string
	file   string
	module string
}

// LocalBindingUndo keeps a source/AST-owned name for the current lexical scope.
struct LocalBindingUndo {
	name string
}

// LocalTypeScope retains the lexical scope name until the scope closes.
struct LocalTypeScope {
	name string
}

struct ComptimeValueUndo {
	name      string
	old_value string
	had_value bool
}

struct ParsedFieldAttrs {
	attrs               []string
	kinds               []int
	sources             []string
	has_non_plain_attrs bool
}

enum InlineAsmMnemonicState {
	expect_mnemonic
	after_dot
	encoding_prefix
	encoding_prefix_dot
	maybe_label
	operands
}

// new creates a Parser value for parser.
pub fn Parser.new(prefs &pref.Preferences) &Parser {
	return &Parser{
		prefs:                          unsafe { prefs }
		s:                              scanner.new_scanner(prefs, .normal)
		local_type_names:               flat.TypeTextBindings{}
		translated_sizeof_type_names:   map[u64]bool{}
		translated_sizeof_const_names:  map[string]bool{}
		translated_sizeof_global_names: map[string]bool{}
		anonymous_struct_types:         AnonymousStructShapeCache{}
		anonymous_union_types:          AnonymousStructShapeCache{}
		comptime_const_values:          map[string]string{}
		comptime_local_values:          map[string]string{}
		imported_module_names:          map[string]bool{}
		imported_module_aliases:        map[string]string{}
		typed_template_names:           map[string]string{}
		emitted_typed_templates:        map[string]bool{}
		file_method_names:              map[string]bool{}
		local_binding_counts:           map[string]int{}
		global_names:                   map[string]bool{}
		active_lambda_param_counts:     map[string]int{}
		unsupported_inline_asm_guards:  map[int]bool{}
		sql_query_data_aliases:         map[string]bool{}
		a:                              &flat.FlatAst{
			// Parallel-parse workers reserve for their chunk before parsing and
			// the self-host reserves the whole AST, so start without capacity.
			nodes:                         []flat.Node{}
			children:                      []flat.NodeId{}
			disabled_fns:                  map[string]bool{}
			comptime_skipped_names:        map[string]bool{}
			comptime_skipped_read_names:   map[string]bool{}
			comptime_skipped_decl_names:   map[string]bool{}
			comptime_skipped_qualifiers:   map[string]bool{}
			comptime_skipped_goto_labels:  map[string]bool{}
			export_fn_names:               map[string]string{}
			contextual_anon_struct_types:  map[u32]bool{}
			synthesized_anon_struct_types: map[u32]bool{}
			source_files:                  map[int]&token.File{}
			template_call_sites:           map[int]token.Pos{}
			template_actions:              map[int]string{}
			missing_imports:               map[int]string{}
			resolved_module_dirs:          map[string]string{}
			cached_header_sources:         map[string]string{}
			missing_import_hints:          map[int]string{}
			formatter_sources:             map[int]string{}
			formatter_file_sources:        map[int]string{}
			formatter_node_ends:           map[int]int{}
			formatter_expanded_calls:      map[int]bool{}
			formatter_assignment_ops:      map[int]string{}
			formatter_param_list_end:      map[int]int{}
			formatter_type_spans:          map[int][]token.Pos{}
			formatter_name_spans:          map[int]token.Pos{}
			formatter_for_in_mut:          map[int]u8{}
			formatter_local_sels:          map[int]bool{}
			text_ids:                      map[string]flat.TextId{}
			specialized_fn_nodes:          map[int]bool{}
			specialized_fn_modules:        map[int]string{}
			specialized_fn_files:          map[int]string{}
		}
	}
}

// parse_file reads parse file input for parser.
pub fn (mut p Parser) parse_file(path string) &flat.FlatAst {
	p.parse_into(path)
	return p.a
}

// parse_files reads parse files input for parser.
pub fn (mut p Parser) parse_files(paths []string) &flat.FlatAst {
	p.parse_files_with_starts(paths)
	return p.a
}

// release_source_storage canonicalizes retained metadata and drops parser/scanner
// references to raw file buffers. Parsed node text is canonicalized as each file
// is completed and when parallel worker ASTs are merged.
pub fn (mut p Parser) release_source_storage() {
	p.a.intern_metadata_texts()
	p.lit = ''
	p.peek_lit = ''
	p.cur_module = ''
	p.type_declaration_context_file = ''
	p.type_declaration_context_module = ''
	p.type_declaration_context = 0
	p.is_translated = false
	p.is_generated = false
	p.cur_fn = ''
	p.cur_struct = ''
	p.pending_export = ''
	p.local_type_names = flat.TypeTextBindings{}
	p.local_type_decls_by_block = map[int][]string{}
	p.local_type_decls_indexed = false
	p.export_records = []ExportRecord{}
	p.disabled_fn_records = []DisabledFnRecord{}
	p.s.src = ''
	p.s.lit = ''
	// A kept file text is the whole buffer that the file was parsed from: such a
	// C-allocated buffer stays, owned by the table of kept texts from here on,
	// instead of being copied and freed. Ordinary node/metadata text has been
	// interned, so nothing refers to the other buffers.
	mut kept_buffers := map[u64]bool{}
	if p.batch_source_buffers.len > 0 && p.keep_source_texts {
		for _, text in p.a.source_texts {
			kept_buffers[u64(voidptr(text.str))] = true
		}
	}
	// Index the array: a `for src in` loop clones string elements in ownership
	// builds, and freeing the clone instead of the C-allocated buffer aborts.
	for i in 0 .. p.batch_source_buffers.len {
		src := p.batch_source_buffers[i]
		if u64(voidptr(src.str)) in kept_buffers {
			p.retained_source_buffers << borrowed_source(src)
		} else {
			unsafe { C.free(src.str) }
		}
	}
	p.batch_source_buffers = []string{}
	p.a.source_buffers = []string{}
}

// parse_files_with_starts parses paths in order like parse_files, recording the
// first node id of each file's region. Import resolution uses the starts to
// bound per-file post-processing (module-name canonicalization) when files are
// parsed in batches instead of one at a time.
pub fn (mut p Parser) parse_files_with_starts(paths []string) []int {
	first_file := p.a.file_node_ids.len
	previous_paths := p.parse_batch_paths
	p.parse_batch_paths = paths.clone()
	p.reset_translated_sizeof_declarations()
	defer { p.parse_batch_paths = previous_paths }
	mut starts := []int{cap: paths.len}
	p.batch_scan_flags = []u8{}
	p.begin_text_cache_batch(paths.len)
	for path in paths {
		starts << p.a.nodes.len
		p.parse_into(path)
		if !isnil(p.file_scan_hook) {
			p.batch_scan_flags << p.file_scan_hook(p.a, starts.last(), p.a.nodes.len)
		}
	}
	p.end_text_cache_batch()
	p.lower_modules(first_file)
	return starts
}

// batch_file_scan_flags returns what file_scan_hook answered for each file of
// the batch that parse_files_dispatch or parse_files_with_starts parsed last,
// in the order of its paths: an empty list without a hook.
pub fn (p &Parser) batch_file_scan_flags() []u8 {
	return p.batch_scan_flags
}

// begin_text_cache_batch gives the files of a batch one pair of probe caches to
// canonicalize their texts with, instead of a pair each. The caches are dropped
// with the batch (end_text_cache_batch), so they never outlive the arena that
// the batch was parsed in.
fn (mut p Parser) begin_text_cache_batch(files int) {
	if files > 1 && isnil(p.text_value_cache) {
		p.text_value_cache = flat.new_text_probe_cache()
		p.text_type_cache = flat.new_text_probe_cache()
	}
}

fn (mut p Parser) end_text_cache_batch() {
	p.text_value_cache = unsafe { nil }
	p.text_type_cache = unsafe { nil }
}

// intern_parsed_node_texts canonicalizes the texts of the file parsed from
// `first_node` on.
fn (mut p Parser) intern_parsed_node_texts(first_node int) {
	if isnil(p.text_value_cache) {
		p.a.intern_node_texts_from(first_node)
		return
	}
	p.a.intern_node_texts_range_cached(first_node, p.a.nodes.len, mut p.text_value_cache, mut
		p.text_type_cache)
}

// reset_file_state clears the per-file parser state before a file is parsed.
// Both parse_into and parse_text share it, so a file parsed from disk and the
// same text parsed from memory produce the same AST.
fn (mut p Parser) reset_file_state(path string) {
	p.cur_file = path
	p.type_declaration_context_file = ''
	p.type_declaration_context_module = ''
	p.type_declaration_context = 0
	p.cur_file_id = p.next_file_id
	p.next_file_id++
	p.spec_predicates.clear()
	p.spec_interface_methods.clear()
	p.spec_struct_interfaces.clear()
	p.spec_struct_nodes.clear()
	p.spec_inherited_methods.clear()
	p.parsing_spec_interface = false
	p.file_type_names.clear()
	p.file_type_names_indexed = p.a.nodes.len
	p.tok_pos = 0
	p.tok_end = 0
	p.prev_tok_end = 0
	p.peek_pos = 0
	p.peek_end = 0
	p.cur_module = ''
	p.is_translated = false
	p.is_generated = false
	p.cur_fn = ''
	p.unclosed_fn_offset = -1
	p.defer_depth = 0
	p.defer_result_allowed = false
	p.nested_block_depth = 0
	p.has_peek = false
	p.pending_flag = false
	p.pending_params = false
	p.pending_typedef = false
	p.pending_export = ''
	p.pending_noreturn = false
	p.pending_soa = false
	p.pending_has_aligned = false
	p.pending_aligned = ''
	p.skip_next_decl = false
	p.disable_fn_body = false
	p.pending_decl_pub = false
	p.pending_decl_attrs.clear()
	p.pending_decl_attr_kinds.clear()
	p.pending_decl_attr_sources.clear()
	p.pending_decl_has_non_plain_attrs = false
	p.in_map_value = 0
	p.comptime_local_values.clear()
	p.comptime_value_undos.clear()
	p.comptime_value_scopes.clear()
	p.imported_module_names.clear()
	p.imported_module_aliases.clear()
	p.file_method_names.clear()
	if !p.prefs.is_fmt && p.is_vsh_path(path) {
		// V script mode: `os` is in scope from the first statement on, so the alias
		// has to be known before the body is parsed, not only once the synthetic
		// `import os` node below is appended.
		p.imported_module_names['os'] = true
	}
	p.local_binding_counts.clear()
	if p.parse_batch_paths.len == 0 {
		p.reset_translated_sizeof_declarations()
	}
	p.local_binding_undos.clear()
	p.local_binding_scopes.clear()
	p.active_lambda_param_counts.clear()
	p.in_for_container = false
	p.parsing_inferred_fixed_array_type = false
	p.parsing_struct_field_type = false
	p.parsing_c_struct_fields = false
	p.local_type_scopes = []LocalTypeScope{}
	p.local_type_decls_by_block = map[int][]string{}
	p.local_type_decls_indexed = false
	p.anonymous_struct_types = AnonymousStructShapeCache{}
	p.anonymous_union_types = AnonymousStructShapeCache{}
	p.anonymous_struct_count = 0
	p.sql_query_data_aliases.clear()
	p.accepted_line_directives.clear()
}

// parse_into reads parse into input for parser.
pub fn (mut p Parser) parse_into(path string) {
	p.parse_into_source(path, '')
}

// parse_into_source is parse_into for a file that a parallel parse batch has
// already read into `source`; an empty `source` reads the file here.
fn (mut p Parser) parse_into_source(path string, source string) {
	if p.diagnostic_limit_reached {
		return
	}
	first_node := p.a.nodes.len
	defer {
		p.intern_parsed_node_texts(first_node)
	}
	p.reset_file_state(path)
	// File marker before content so import resolver can track source files
	marker_id := p.add_node(flat.Node{
		kind:  .file
		value: path
	})
	p.a.file_node_ids << int(marker_id)
	// Scanner token strings are zero-copy views into the source. The AST owns
	// every source buffer so those views remain valid through later phases.
	// Reuse a buffer owned by the parallel parse batch, or retain the file read here.
	if source.len > 0 {
		p.a.source_buffers << borrowed_source(source)
	} else {
		p.a.source_buffers << p.read_source_file(path) or {
			p.record_diagnostic('error reading source: ${err.msg()}', 0)
			// The trailing .file node is never added: the (marker, trailing)
			// pairing in file_node_ids is broken for this AST.
			p.a.file_index_incomplete = true
			return
		}
	}
	p.parse_buffer(path, p.a.source_buffers.last())
}

// borrowed_source retains a source buffer already owned by a parallel parse batch.
fn borrowed_source(source string) string {
	return source
}

// parse_buffer parses source text already owned by the AST's source_buffers.
// Scanner token strings are zero-copy views into that buffer, so it must stay
// alive through later phases; the buffer pairing in source_buffers guarantees it.
fn (mut p Parser) parse_buffer(path string, stable_src string) {
	if p.keep_source_texts {
		p.a.source_texts[p.cur_file_id] = stable_src
	}
	p.module_features = 0
	p.has_veb_template = false
	p.generated_template_sources.clear()
	p.typed_template_names.clear()
	p.emitted_typed_templates.clear()
	p.html_template_stack.clear()
	p.may_have_local_types = source_has_struct_or_union(stable_src)
	p.unsupported_inline_asm_guards.clear()
	if !p.prefs.supports_inline_asm && !p.supports_c_inline_asm_lowering()
		&& !p.supports_native_inline_asm_lowering() {
		p.precollect_unsupported_inline_asm_guards(stable_src, p.prefs.target.arch)
	}
	if path.ends_with('.v') || path.ends_with('.vv') {
		p.parsed_v_files++
		p.parsed_v_file_paths << path
	} else if path.ends_with('.vh') {
		p.parsed_v_header_files++
		p.parsed_v_header_file_paths << path
	}
	p.reserve_for_source(stable_src.len)
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file(path, stable_src.len)
	if p.quick_source_sums {
		file.index_lines_with_quick_sum(stable_src)
	} else if p.no_source_digests {
		file.index_line_starts(stable_src)
	} else {
		file.index_lines(stable_src)
	}
	p.a.source_files[p.cur_file_id] = file
	p.s.init(file, stable_src)
	p.s.line_directives = true
	if source_may_have_dynamic_sql(stable_src) {
		p.collect_sql_query_data_aliases()
	}
	p.next()

	mut ids := []flat.NodeId{}
	mut script_mode := ScriptModeState{}
	mut malformed_const_line_end := -1
	// Top-level executable statements are lowered into a synthetic main function.
	// Track their declarations as locals while parsing the file so closures in
	// script mode can explicitly capture values declared by preceding statements.
	p.begin_local_binding_scope()
	for p.tok != .eof && !p.diagnostic_limit_reached {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		if p.tok == .key_module {
			p.check_module_order(ids, p.tok_pos)
			module_end := p.tok_end
			p.next()
			if p.tok == .semicolon {
				p.next()
			}
			if (p.tok == .name || p.tok.is_keyword()) && module_end <= p.tok_pos
				&& p.s.src[module_end..p.tok_pos].contains('\n') {
				p.record_diagnostic_span('`module` and `${p.lit}` must be at same line', p.tok_pos, p.tok_end)
			}
			if p.lit.starts_with('@') {
				p.record_diagnostic_span('module names cannot use `@` escapes', p.tok_pos,
					p.tok_end)
			}
			p.cur_module = p.lit
			module_name_end := p.tok_end
			mod_id := p.add_node(flat.Node{
				kind:  .module_decl
				value: p.cur_module
			})
			ids << mod_id
			p.next()
			mut malformed_module := false
			if p.tok == .dot {
				p.record_diagnostic_span('`module ${p.cur_module}`, unexpected `.` after module name',
					p.tok_pos, p.tok_end)
				malformed_module = true
			}
			if p.tok == .name && module_name_end <= p.tok_pos
				&& !p.s.src[module_name_end..p.tok_pos].contains('\n') {
				p.record_diagnostic_span('`module ${p.cur_module}`, you can only declare one module, unexpected `${p.lit}`',
					p.tok_pos, p.tok_end)
				malformed_module = true
			}
			if malformed_module {
				line_end := p.s.src.index_after('\n', module_name_end) or { p.s.src.len }
				for p.tok != .eof && p.tok_pos < line_end {
					p.next()
				}
				continue
			}
			if p.tok == .semicolon || p.lit == '' {
				p.next()
			}
			continue
		}
		if p.tok == .name && p.lit == 'spec' {
			if p.peek() == .key_fn {
				id := p.parse_spec_predicate()
				if int(id) >= 0 { ids << id }
				continue
			}
			if p.peek() == .key_interface {
				start := p.tok_pos
				p.next()
				p.parsing_spec_interface = true
				id := p.interface_decl()
				p.parsing_spec_interface = false
				if int(id) >= 0 {
					p.a.nodes[int(id)].pos = token.Pos{ ...p.a.nodes[int(id)].pos, offset: start }
					ids << id
				}
				continue
			}
		}
		stmt_start := p.tok_pos
		stmt_end := p.tok_end
		if p.tok == .rcbr {
			// A stray `}` at file scope, usually left by an extra brace in the
			// previous declaration. Statement parsers leave `}` to the enclosing
			// block, and there is none here, so report it once and skip it.
			p.record_diagnostic_span('invalid expression: unexpected token `}`', stmt_start,
				stmt_end)
			drop_cut_off_script_statements(mut script_mode)
			p.next()
			continue
		}
		if p.tok == .name && p.lit == 'cosnt' && p.peek() == .name {
			malformed_const_line_end = p.s.src.index_after('\n', stmt_start) or { p.s.src.len }
		}
		is_malformed_const := stmt_start < malformed_const_line_end
		stmt_tok := p.tok
		id := p.top_level_stmt()
		if p.tok == stmt_tok && p.tok_pos == stmt_start && p.tok != .eof {
			// The statement consumed nothing (its diagnostic is already recorded);
			// skip the token, or the same error repeats until the diagnostic limit.
			p.next()
		}
		if expansion := p.expand_veb_template_stmt(id) {
			ids << expansion
			continue
		}
		if int(id) >= 0 {
			if p.a.nodes[int(id)].kind == .module_decl {
				p.check_module_order(ids, p.a.nodes[int(id)].pos.offset)
			}
			p.remember_spec_struct(id)
			if p.cur_module !in ['', 'main'] {
				ids << id
				continue
			}
			if !p.prefs.is_fmt {
				p.track_script_mode(id, stmt_start, stmt_end, is_malformed_const, mut script_mode)
			}
			ids << id
		}
	}
	p.finish_spec_interface_implementations()
	p.report_script_statements_after_main(mut script_mode)
	p.end_local_binding_scope()
	if !p.prefs.is_fmt && p.is_vsh_path(path) {
		p.a.has_vsh_source = true
		if !path.ends_with('.vsh') {
			p.a.raw_vsh_file = path
		}
		if implicit_os_id := p.vsh_implicit_os_import(ids) {
			ids << implicit_os_id
		}
	}
	// Typed templates used anywhere in this file become top-level functions here, after
	// the file body is parsed. Appending them to `ids` keeps them in the file node, so
	// the checker and codegen see ordinary declarations.
	if !p.prefs.is_fmt {
		for decl in p.generated_template_sources {
			ids << p.parse_top_level_from_source(decl.source, decl.template_path,
				decl.call_pos, decl.source_lines, decl.mode, decl.helper, decl.signature)
		}
	}
	// Keep generated function declarations inside their source file's node span.
	if !p.prefs.is_fmt && p.module_features & invariant_feature != 0 {
		p.add_invariant_helpers(mut ids)
	}
	start := p.add_children(ids)
	trailing_id := p.add_node(flat.Node{
		flags:          p.module_features
		kind:           .file
		value:          path
		children_start: start
		children_count: flat.child_count(ids.len)
		pos:            token.new_span(p.cur_file_id, 0, stable_src.len)
	})
	p.a.file_node_ids << int(trailing_id)
	if p.parse_batch_paths.len == 0 && !p.prefs.preserve_fn_contracts {
		p.lower_modules(p.a.file_node_ids.len - 2)
	}
	if p.prefs.is_fmt {
		p.a.formatter_migrate_json2 = p.prefs.migrate_json2
		p.a.formatter_file_sources[p.cur_file_id] = stable_src
		p.collect_source_comments(file, stable_src)
	} else if p.prefs.backend in ['js', 'ts'] {
		// The JS/TS backends carry preceding doc comments into the JSDoc they emit.
		p.collect_source_comments(file, stable_src)
	}
	p.report_misplaced_line_directives()
	p.collect_scanner_diagnostics()
}

// parse_text parses V source text held in memory, without reading a file.
// `name` is recorded as the file name: pass a `.v` name (or `.vsh` for script
// mode), since extension checks behave exactly as in parse_into. The AST takes
// ownership of a copy of `src`. Useful where no filesystem exists, like the
// Emscripten build.
// Reusing a Parser appends files to the same AST and retains earlier diagnostics,
// like parse_file; inspect diagnostics for parser errors.
pub fn (mut p Parser) parse_text(name string, src string) &flat.FlatAst {
	if p.diagnostic_limit_reached {
		return p.a
	}
	first_node := p.a.nodes.len
	defer {
		p.intern_parsed_node_texts(first_node)
	}
	p.reset_file_state(name)
	// File marker before content so import resolver can track source files
	marker_id := p.add_node(flat.Node{
		kind:  .file
		value: name
	})
	p.a.file_node_ids << int(marker_id)
	// Scanner token strings are zero-copy views into the source. The AST owns
	// every source buffer so those views remain valid through later phases.
	p.a.source_buffers << src.clone()
	p.parse_buffer(name, p.a.source_buffers.last())
	return p.a
}

// report_misplaced_line_directives reports the `#line` directives of the file that are
// not at the top level or between statements, like one in an expression or in a struct:
// the parser reads them as something else, while they still renumber the lines after them.
fn (mut p Parser) report_misplaced_line_directives() {
	for offset in p.s.line_directive_offsets {
		if offset !in p.accepted_line_directives {
			p.record_diagnostic_span('a `#line` directive can only be used at the top level of a file or between statements',
				offset, p.s.src.index_after('\n', offset) or { p.s.src.len })
		}
	}
}

// accept_skipped_line_directives accepts the `#line` directives scanned since the byte
// offset `start` and before the current token, like the ones of a skipped `$if` branch.
fn (mut p Parser) accept_skipped_line_directives(start int) {
	offsets := p.s.line_directive_offsets
	for i := offsets.len - 1; i >= 0 && offsets[i] >= start; i-- {
		if offsets[i] < p.tok_pos {
			p.accepted_line_directives[offsets[i]] = true
		}
	}
}

fn (mut p Parser) track_script_mode(id flat.NodeId, fallback_start int, fallback_end int, ignore_statement bool, mut state ScriptModeState) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.node(id)
	if node.kind == .expr_stmt && node.value == '__v_comptime_statement' {
		return
	}
	if node.kind == .block {
		for i in 0 .. node.children_count {
			child_id := p.a.child(node, i)
			child := p.a.node(child_id)
			child_start := if child.pos.is_valid() { int(child.pos.offset) } else { fallback_start }
			child_end := if child.pos.is_valid() { int(child.pos.end) } else { fallback_end }
			p.track_script_mode(child_id, child_start, child_end, false, mut state)
		}
		return
	}
	is_definition := node.kind in [.fn_decl, .c_fn_decl, .struct_decl, .enum_decl, .interface_decl,
		.type_decl, .const_decl, .global_decl]
	is_script_statement := node.kind !in [.empty, .import_decl, .module_decl, .directive, .comptime_if,
		.asm_stmt]
		&& !is_definition && !ignore_statement
	if is_definition {
		p.report_script_statements_after_main(mut state)
		if state.start >= 0 {
			p.record_notice_span('script mode started here', state.start, state.end)
			def_start, def_end := p.script_definition_diagnostic_span(node, fallback_start,
				fallback_end)
			p.record_diagnostic_span('all definitions must occur before code in script mode',
				def_start, def_end)
		}
		if node.kind == .fn_decl && node.value == 'main' {
			state.has_main_fn = true
		}
	} else if is_script_statement {
		if state.has_main_fn {
			state.after_main_spans << fallback_start
			state.after_main_spans << fallback_end
		} else if state.start < 0 {
			state.start = fallback_start
			state.end = fallback_end
		}
	}
}

// report_script_statements_after_main reports the statements held back since the
// last definition, once it is clear that a stray `}` did not cut them off.
fn (mut p Parser) report_script_statements_after_main(mut state ScriptModeState) {
	for i := 0; i + 1 < state.after_main_spans.len; i += 2 {
		p.record_diagnostic_span('function `main` is already defined, put your script statements inside it',
			state.after_main_spans[i], state.after_main_spans[i + 1])
	}
	state.after_main_spans.clear()
}

// drop_cut_off_script_statements handles a stray `}` at file scope: the statements
// since the last definition are the tail of a function body that an extra brace
// closed early, so they are not script code, and reporting them as such would
// bury the actual error.
fn drop_cut_off_script_statements(mut state ScriptModeState) {
	state.start = -1
	state.end = -1
	state.after_main_spans.clear()
}

// is_vsh_path reports whether `path` is parsed in V script mode: a `.vsh` file, or
// the extensionless script passed with `-raw-vsh-tmp-prefix`.
fn (p &Parser) is_vsh_path(path string) bool {
	if path.ends_with('.vsh') {
		return true
	}
	return p.prefs.raw_vsh_file != '' && os.real_path(path) == p.prefs.raw_vsh_file
}

fn (p &Parser) script_definition_diagnostic_span(node flat.Node, fallback_start int, fallback_end int) (int, int) {
	if node.kind == .fn_decl {
		start := clamp_source_offset(node.pos.offset, p.s.src.len)
		name := node.value.all_after_last('.')
		return start, int_min(p.s.src.len, start + name.len)
	}
	if node.kind == .struct_decl {
		search_start := clamp_source_offset(node.pos.offset, p.s.src.len)
		search_end := clamp_source_offset(node.pos.end, p.s.src.len)
		if search_end >= search_start {
			if relative := p.s.src[search_start..search_end].index(node.value.all_after_last('.')) {
				start := search_start + relative
				return start, start + node.value.all_after_last('.').len
			}
		}
	}
	return fallback_start, fallback_end
}

// vsh_implicit_os_import gives a `.vsh` script the implicit `import os` of V's
// script mode. It is only added when the script does not already import `os`
// itself, so that an explicit import keeps its own alias and selected symbols.
fn (mut p Parser) vsh_implicit_os_import(ids []flat.NodeId) ?flat.NodeId {
	for id in ids {
		node := p.a.nodes[int(id)]
		if node.kind == .import_decl && node.value == 'os' {
			return none
		}
	}
	return p.add_node(flat.Node{
		kind:  .import_decl
		value: 'os'
		typ:   flat.source_type_id('os')
		pos:   token.new_span(p.cur_file_id, 0, 0)
	})
}

// collect_source_comments records every comment of a file for syntax-preserving
// tools (vfmt) and for backends that reproduce documentation (js/ts).
fn (mut p Parser) collect_source_comments(file &token.File, source string) {
	mut s := scanner.new_scanner(p.prefs, .scan_comments)
	s.init(file, source)
	for {
		tok := s.scan()
		if tok == .comment {
			p.a.comments << flat.Comment{
				text: s.lit.replace('\r\n', '\n').trim_right('\r')
				pos:  token.new_span(p.cur_file_id, s.pos, s.offset)
			}
		}
		if tok == .eof {
			break
		}
	}
}

fn (mut p Parser) reserve_for_source(src_len int) {
	if src_len <= 0 {
		return
	}
	node_cap := p.a.nodes.len + src_len / 6 + 64
	if node_cap > p.a.nodes.cap {
		p.a.nodes.ensure_cap(node_cap)
	}
	child_cap := p.a.children.len + src_len / 10 + 64
	if child_cap > p.a.children.cap {
		p.a.children.ensure_cap(child_cap)
	}
}

fn (p &Parser) current_pos() token.Pos {
	start := clamp_source_offset(p.tok_pos, p.s.src.len)
	end := clamp_source_offset(p.tok_end, p.s.src.len)
	return token.new_span(p.cur_file_id, start, end)
}

fn (mut p Parser) add_node(node flat.Node) flat.NodeId {
	if node.pos.is_valid() {
		return p.a.add_node(node)
	}
	return p.a.add_node(node.with_pos(p.current_pos()))
}

fn (mut p Parser) add(kind flat.NodeKind) flat.NodeId {
	return p.add_node(flat.Node{
		kind: kind
	})
}

// cast_value_expr parses the value of a type cast after its `(`. `Type()` has no value:
// the `)` stays for the caller, and the empty child is reported by the checker. Calling
// `expr` there would consume the `)` and then the `)` of an enclosing call.
fn (mut p Parser) cast_value_expr() flat.NodeId {
	if p.tok == .rpar {
		return p.add(flat.NodeKind.empty)
	}
	value := p.expr(.lowest)
	p.skip_trailing_comma()
	return value
}

// skip_trailing_comma skips the `,` that may follow the only argument of a cast or a `dump`.
fn (mut p Parser) skip_trailing_comma() {
	if p.tok == .comma && p.peek() == .rpar {
		p.next()
	}
}

// is_receiver_generic_param reports whether `name` is a generic parameter of the
// current method's receiver, e.g. `T` in `fn (b Box[T]) zero() T`.
fn (p &Parser) is_receiver_generic_param(name string) bool {
	bracket := p.cur_struct.index_u8(`[`)
	if bracket < 0 {
		return false
	}
	for arg in p.cur_struct[bracket + 1..].trim_right(']').split(',') {
		if arg.trim_space() == name {
			return true
		}
	}
	return false
}

fn (mut p Parser) add_id(kind_id int) flat.NodeId {
	return p.add_node(flat.Node{
		kind: flat.node_kind_from_id(kind_id)
	})
}

fn (mut p Parser) add_val(kind flat.NodeKind, value string) flat.NodeId {
	return p.add_node(flat.Node{
		kind:  kind
		value: value
		flags: if kind == .string_literal { string_literal_flags(value) } else { 0 }
	})
}

fn (mut p Parser) add_val_id(kind_id int, value string) flat.NodeId {
	return p.add_val(flat.node_kind_from_id(kind_id), value)
}

// span_start returns the clamped start offset of the current (not-yet-consumed)
// token. Capture it before consuming a construct so the node's span reflects the
// construct's own location rather than whatever token happens to be current when
// the node is finally created.
fn (p &Parser) span_start() int {
	return clamp_source_offset(p.tok_pos, p.s.src.len)
}

// span_to builds a half-open span from a previously captured start offset to the
// end of the most recently consumed token (prev_tok_end).
fn (p &Parser) span_to(start int) token.Pos {
	end := clamp_source_offset(p.prev_tok_end, p.s.src.len)
	return token.new_span(p.cur_file_id, start, end)
}

// add_val_id_at builds a leaf value node with an explicit, already-captured span.
fn (mut p Parser) add_val_id_at(kind_id int, value string, pos token.Pos) flat.NodeId {
	kind := flat.node_kind_from_id(kind_id)
	return p.a.add_node(flat.Node{
		kind:  kind
		value: value
		pos:   pos
		flags: if kind == .string_literal { string_literal_flags(value) } else { 0 }
	})
}

// add_id_at builds a leaf node (no value) with an explicit, already-captured span.
fn (mut p Parser) add_id_at(kind_id int, pos token.Pos) flat.NodeId {
	return p.a.add_node(flat.Node{
		kind: flat.node_kind_from_id(kind_id)
		pos:  pos
	})
}

// node_start returns the start offset of an already-built node, or -1 when the
// node has no valid span.
fn (p &Parser) node_start(id flat.NodeId) int {
	i := int(id)
	if i < 0 || i >= p.a.nodes.len {
		return -1
	}
	pos := p.a.nodes[i].pos
	if !pos.is_valid() {
		return -1
	}
	return pos.offset
}

// add_node_from builds a compound node whose span runs from the start of its
// leftmost child (`first`) to the end of the most recently consumed token. Use
// it for postfix/infix constructs (index, range, ...) that are assembled after
// their children are parsed, so the node covers the whole construct rather than
// inheriting the current token's position. Falls back to the current token start
// when the child has no usable span.
fn (mut p Parser) add_node_from(node flat.Node, first flat.NodeId) flat.NodeId {
	start := p.node_start(first)
	span := if start >= 0 { p.span_to(start) } else { p.span_to(p.span_start()) }
	return p.a.add_node(node.with_pos(span))
}

fn (mut p Parser) record_diagnostic(message string, offset int) {
	clamped_offset := clamp_source_offset(offset, p.s.src.len)
	mut line := 1
	mut column := clamped_offset + 1
	if p.s.src.len > 0 && p.s.current_file().name == p.cur_file {
		line, column = p.s.current_file().find_line_and_column(clamped_offset)
	}
	p.append_diagnostic(Diagnostic{
		file:    p.cur_file
		pos:     token.new_pos(p.cur_file_id, clamped_offset)
		line:    line
		column:  column
		message: message
	})
}

fn (mut p Parser) record_diagnostic_span(message string, start int, end int) {
	p.record_diagnostic_span_with_details(message, start, end, '', [], -1, '')
}

fn (mut p Parser) record_diagnostic_span_with_details(message string, start int, end int, severity string, details []string, detail_offset int, detail_message string) {
	clamped_start := clamp_source_offset(start, p.s.src.len)
	clamped_end := clamp_source_offset(end, p.s.src.len)
	if message.starts_with('unexpected name `') {
		mut line_start := clamped_start
		for line_start > 0 && p.s.src[line_start - 1] != `\n` {
			line_start--
		}
		line_end := p.s.src.index_after('\n', clamped_start) or { p.s.src.len }
		if p.s.diagnostics.any(it.message.starts_with('invalid character `')
			&& it.offset >= line_start && it.offset <= line_end) {
			return
		}
	}
	mut line := 1
	mut column := clamped_start + 1
	if p.s.src.len > 0 && p.s.current_file().name == p.cur_file {
		line, column = p.s.current_file().find_line_and_column(clamped_start)
	}
	detail_pos := if detail_offset >= 0 {
		token.new_pos(p.cur_file_id, clamp_source_offset(detail_offset, p.s.src.len))
	} else {
		token.Pos{}
	}
	p.append_diagnostic(Diagnostic{
		file:           p.cur_file
		pos:            token.new_span(p.cur_file_id, clamped_start, clamped_end)
		line:           line
		column:         column
		severity:       severity
		message:        message
		details:        details
		detail_pos:     detail_pos
		detail_message: detail_message
	})
}

fn (mut p Parser) record_warning_span(message string, start int, end int) {
	clamped_start := clamp_source_offset(start, p.s.src.len)
	clamped_end := clamp_source_offset(end, p.s.src.len)
	mut line := 1
	mut column := clamped_start + 1
	if p.s.src.len > 0 && p.s.current_file().name == p.cur_file {
		line, column = p.s.current_file().find_line_and_column(clamped_start)
	}
	p.append_diagnostic(Diagnostic{
		file:     p.cur_file
		pos:      token.new_span(p.cur_file_id, clamped_start, clamped_end)
		line:     line
		column:   column
		severity: 'warning:'
		message:  message
	})
}

fn (mut p Parser) record_notice_span(message string, start int, end int) {
	clamped_start := clamp_source_offset(start, p.s.src.len)
	clamped_end := clamp_source_offset(end, p.s.src.len)
	mut line := 1
	mut column := clamped_start + 1
	if p.s.src.len > 0 && p.s.current_file().name == p.cur_file {
		line, column = p.s.current_file().find_line_and_column(clamped_start)
	}
	p.append_diagnostic(Diagnostic{
		file:     p.cur_file
		pos:      token.new_span(p.cur_file_id, clamped_start, clamped_end)
		line:     line
		column:   column
		severity: 'notice:'
		message:  message
	})
}

fn (mut p Parser) append_diagnostic(diagnostic Diagnostic) {
	if p.diagnostic_limit_reached {
		return
	}
	// Deprecations must not make otherwise valid legacy sources hit the error limit.
	if diagnostic.severity in ['warning:', 'notice:'] {
		p.diagnostics << diagnostic
		return
	}
	if p.diagnostics.filter(it.severity !in ['warning:', 'notice:']).len >= max_parse_diagnostics {
		p.diagnostics << Diagnostic{
			file:    diagnostic.file
			pos:     diagnostic.pos
			line:    diagnostic.line
			column:  diagnostic.column
			message: 'too many errors; stopping after ${max_parse_diagnostics} diagnostics'
		}
		p.diagnostic_limit_reached = true
		return
	}
	p.diagnostics << diagnostic
}

fn (mut p Parser) collect_scanner_diagnostics() {
	mut malformed_declarations := []MalformedScannerDeclaration{}
	for diagnostic in p.s.diagnostics {
		if diagnostic.message.starts_with('identifier name `')
			&& scanner_diagnostic_starts_assignment(p.s.src, diagnostic.end) {
			malformed_declarations << MalformedScannerDeclaration{
				message: diagnostic.message
				offset:  diagnostic.offset
				scope:   p.scanner_diagnostic_lexical_scope(diagnostic.offset, diagnostic.end)
			}
		}
	}
	for diagnostic in p.s.diagnostics {
		is_declaration := scanner_diagnostic_starts_assignment(p.s.src, diagnostic.end)
		if !is_declaration && malformed_declarations.any(it.message == diagnostic.message
			&& it.offset < diagnostic.offset && it.scope.id == p.cur_file_id
			&& diagnostic.offset >= it.scope.offset && diagnostic.end <= it.scope.end) {
			continue
		}
		p.record_diagnostic_span_with_details(diagnostic.message, diagnostic.offset, diagnostic.end,
			diagnostic.severity, diagnostic.details.clone(), diagnostic.detail_offset,
			diagnostic.detail_message)
	}
}

fn (p &Parser) scanner_diagnostic_lexical_scope(start int, end int) token.Pos {
	mut scope := token.new_span(p.cur_file_id, 0, p.s.src.len)
	mut scope_len := p.s.src.len
	mut scope_scanner := scanner.new_scanner(p.prefs, .normal)
	scope_scanner.init(p.s.current_file(), p.s.src)
	mut open_braces := []int{}
	for {
		tok := scope_scanner.scan()
		if tok == .lcbr {
			open_braces << scope_scanner.pos
		} else if tok == .rcbr && open_braces.len > 0 {
			open := open_braces.pop()
			close := scope_scanner.offset
			if open <= start && close >= end && close - open < scope_len {
				scope = token.new_span(p.cur_file_id, open, close)
				scope_len = close - open
			}
		}
		if tok == .eof {
			break
		}
	}
	return scope
}

fn scanner_diagnostic_starts_assignment(source string, start int) bool {
	mut cursor := start
	for cursor < source.len && source[cursor] in [` `, `\t`, `\r`, `\n`] {
		cursor++
	}
	if cursor >= source.len {
		return false
	}
	if source[cursor] == `:` {
		return cursor + 1 < source.len && source[cursor + 1] == `=`
	}
	return source[cursor] == `=` && (cursor + 1 >= source.len || source[cursor + 1] != `=`)
}

// read_source_file_raw reads the complete file or returns the I/O error. Source
// size is intentionally not capped: a compiler must never silently parse a
// prefix as if it were the whole file.
fn read_source_file_raw(path string) !string {
	return os.read_file(path)
}

// read_source_file returns the text of a source that is about to be parsed: the
// one the caller preloaded for the path, or else the contents of the file.
fn (p &Parser) read_source_file(path string) !string {
	if p.preloaded_sources.len > 0 && path in p.preloaded_sources {
		return p.preloaded_sources[path]
	}
	return read_source_file_raw(path)
}

// preload_source hands the parser the text of a file that the caller has read
// already, so that parsing `path` does not read the file a second time. The
// text has to stay valid for as long as the parsed AST does.
pub fn (mut p Parser) preload_source(path string, source string) {
	p.preloaded_sources[path] = source
}

// clear_preloaded_sources drops the texts that preload_source recorded.
pub fn (mut p Parser) clear_preloaded_sources() {
	if p.preloaded_sources.len > 0 {
		p.preloaded_sources = map[string]string{}
	}
}

// vmod_root_for_file supports vmod root for file handling for parser.
fn vmod_root_for_file(path string) string {
	mut dir := if path.len > 0 { os.dir(path) } else { os.getwd() }
	if dir.len == 0 {
		dir = os.getwd()
	}
	return util.nearest_vmod_root(path) or { os.real_path(dir) }
}

fn vmod_hash_for_file(path string) !string {
	root := vmod_root_for_file(path)
	if !os.is_file(os.join_path_single(root, 'v.mod')) {
		return error('@VMODHASH can only be used in projects that have a v.mod file')
	}
	return util.githash(root)
}

// next supports next handling for Parser.
@[inline]
fn (mut p Parser) next() {
	// Remember the end of the token being consumed so a production can build a
	// span that ends at the last token it actually consumed.
	p.prev_tok_end = p.tok_end
	if p.has_peek {
		p.tok = p.peek_tok
		p.lit = p.peek_lit
		p.tok_pos = p.peek_pos
		p.tok_end = p.peek_end
		p.has_peek = false
		return
	}
	p.tok = p.s.scan()
	p.lit = p.s.lit
	p.tok_pos = p.s.pos
	p.tok_end = p.s.offset
}

// line_nr_for_pos returns the 1-based line number of a byte offset.
@[direct_array_access]
fn (p &Parser) line_nr_for_pos(pos int) int {
	offset := clamp_source_offset(pos, p.s.src.len)
	return p.s.current_file().find_line(offset)
}

// pseudo_location returns the file and line that `@LINE`, `@FILE_LINE` and `@LOCATION`
// report for a byte offset: they follow the `#line` directives of the file.
fn (p &Parser) pseudo_location(pos int) (string, int) {
	line := p.line_nr_for_pos(pos)
	file := p.s.current_file()
	if !file.has_line_directives() {
		return p.cur_file, line
	}
	name, logical_line := file.logical_line(line)
	return if name == file.name { p.cur_file } else { name }, logical_line
}

// pseudo_file returns the value of `@FILE` at a byte offset: the absolute path of the
// source file, or the file named by a `#line` directive, as it is written there.
fn (p &Parser) pseudo_file(pos int) string {
	file, _ := p.pseudo_location(pos)
	return if file == p.cur_file { os.real_path(p.cur_file) } else { file }
}

fn (p &Parser) column_for_pos(pos int) int {
	offset := clamp_source_offset(pos, p.s.src.len)
	_, column := p.s.current_file().find_line_and_column(offset)
	return column
}

fn clamp_source_offset(pos int, source_len int) int {
	if pos < 0 {
		return 0
	}
	if pos > source_len {
		return source_len
	}
	return pos
}

fn (p &Parser) current_token_is_newline_semicolon() bool {
	return p.tok == .semicolon && p.tok_pos >= 0 && p.tok_pos < p.s.src.len
		&& p.s.src[p.tok_pos] == `\n`
}

fn (p &Parser) line_indent_for_pos(pos int) int {
	mut i := if pos < p.s.src.len { pos } else { p.s.src.len }
	for i > 0 && p.s.src[i - 1] != `\n` {
		i--
	}
	mut column := 0
	for i < p.s.src.len && p.s.src[i] in [` `, `\t`] {
		i++
		column++
	}
	return column
}

// peek supports peek handling for Parser.
@[inline]
fn (mut p Parser) peek() token.Token {
	if !p.has_peek {
		p.peek_tok = p.s.scan()
		p.peek_lit = p.s.lit
		p.peek_pos = p.s.pos
		p.peek_end = p.s.offset
		p.has_peek = true
	}
	return p.peek_tok
}

// peek_is supports peek is handling for Parser.
@[inline]
fn (mut p Parser) peek_is(tok token.Token) bool {
	return p.peek() == tok
}

@[inline]
fn (mut p Parser) check(expected token.Token) {
	if p.tok == expected {
		p.next()
		return
	}
	// Consume a multiline closing parenthesis here so the statement parser
	// does not mistake it for the start of a new statement.
	if expected == .rpar && p.current_token_is_newline_semicolon() && p.peek() == .rpar {
		p.next()
		p.next()
		return
	}
	// Recovery is deliberately silent for most tokens, but a file can never legitimately end
	// while a closing delimiter is still owed. Reporting it stops `v fmt` from accepting a
	// truncated file and printing the balanced - i.e. invented - version of it.
	if p.tok == .eof && expected in [token.Token.rcbr, .rpar, .rsbr] {
		if p.diagnostics.any(it.file == p.cur_file && it.severity != 'warning:') {
			return
		}
		pos := if expected == .rcbr { p.s.src.len } else { p.tok_pos }
		p.record_diagnostic('unexpected eof, expecting `${expected}`', pos)
	}
}

fn (mut p Parser) expect(expected token.Token) string {
	lit := p.lit
	if p.tok != expected {
		p.record_diagnostic('expected ${expected}, got ${p.tok} "${p.lit}"', p.tok_pos)
	}
	p.next()
	return lit
}

fn (mut p Parser) expect_name() string {
	name := p.lit
	if p.tok != .name && p.lit.len == 0 {
		p.record_diagnostic('expected name, got ${p.tok} "${p.lit}"', p.tok_pos)
	}
	p.next()
	return name
}

// expect_module_name reads a module path segment, including keyword names.
fn (mut p Parser) expect_module_name() string {
	if p.lit.starts_with('@') {
		p.record_diagnostic_span('module names cannot use `@` escapes', p.tok_pos, p.tok_end)
	}
	return p.expect_name_or_keyword()
}

fn (mut p Parser) expect_name_or_keyword() string {
	name := if p.lit.len > 0 {
		p.lit
	} else if p.tok.is_keyword() {
		p.tok.str()
	} else {
		''
	}
	p.next()
	return name
}

@[inline]
fn token_is_infix(tok token.Token) bool {
	return tok.is_infix()
}

@[inline]
fn token_is_postfix(tok token.Token) bool {
	return tok.is_postfix()
}

@[inline]
fn token_is_assignment(tok token.Token) bool {
	return tok.is_assignment()
}

@[inline]
fn token_id_left_binding_power(tv int) token.BindingPower {
	return unsafe { token.Token(tv) }.left_binding_power()
}

@[inline]
fn token_left_binding_power(tok token.Token) token.BindingPower {
	return tok.left_binding_power()
}

@[inline]
fn token_id_right_binding_power(tv int) token.BindingPower {
	return unsafe { token.Token(tv) }.right_binding_power()
}

@[inline]
fn token_right_binding_power(tok token.Token) token.BindingPower {
	return tok.right_binding_power()
}

@[inline]
fn token_id_to_op(tv int) flat.Op {
	return token_to_op(unsafe { token.Token(tv) })
}

fn (p &Parser) formatter_assignment_op() string {
	if !p.prefs.is_fmt || p.tok !in [.and_assign, .or_assign, .decl_assign] || p.tok_pos < 0
		|| p.tok_end > p.s.src.len {
		return ''
	}
	spelling := p.s.src[p.tok_pos..p.tok_end]
	if spelling in ['&&=', '||=', ':='] {
		return spelling
	}
	return ''
}

fn (mut p Parser) record_formatter_assignment_op(id flat.NodeId, spelling string) flat.NodeId {
	if spelling.len > 0 && int(id) >= 0 {
		p.a.formatter_assignment_ops[int(id)] = spelling
	}
	return id
}

fn (p &Parser) tok_can_be_decl_name() bool {
	return p.tok == .name || (p.tok.is_keyword() && p.tok != .key_volatile)
}

fn (mut p Parser) copy_pending_children(mark int) int {
	start := p.a.children.len
	for i in mark .. p.pending_children.len {
		p.a.children << p.pending_children[i]
	}
	return start
}

fn (mut p Parser) add_children(ids []flat.NodeId) int {
	start := p.a.children.len
	p.a.children << ids
	return start
}

@[inline]
fn (mut p Parser) add_child(id flat.NodeId) int {
	start := p.a.children.len
	p.a.children << id
	return start
}

@[inline]
fn (mut p Parser) add_children2(a flat.NodeId, b flat.NodeId) int {
	start := p.a.children.len
	p.a.children << a
	p.a.children << b
	return start
}

// ==================== top-level ====================

fn (mut p Parser) top_level_stmt() flat.NodeId {
	if p.starts_comptime_fn_decl() {
		return p.comptime_fn_decl()
	}
	match p.tok {
		.key_fn {
			return p.fn_decl()
		}
		.key_pub {
			p.pending_decl_pub = true
			p.next()
			return p.top_level_stmt()
		}
		.key_struct, .key_union {
			return p.struct_decl()
		}
		.key_global {
			return p.global_decl()
		}
		.key_const {
			return p.const_decl()
		}
		.key_enum {
			return p.enum_decl()
		}
		.key_type {
			return p.type_decl()
		}
		.key_interface {
			return p.interface_decl()
		}
		.key_import {
			return p.import_stmt()
		}
		.key_module {
			return p.module_stmt()
		}
		.attribute {
			p.parse_pending_decl_attrs()
			return p.parse_decl_after_attrs()
		}
		.lsbr {
			p.parse_pending_decl_attrs()
			return p.parse_decl_after_attrs()
		}
		.dollar {
			if p.peek() == .name && (p.peek_lit == 'comptime' || p.peek_starts_comptime_fn_call()) {
				expr := p.parse_comptime_expr()
				return p.add_node_from(flat.Node{
					kind:           .expr_stmt
					value:          '__v_comptime_statement'
					children_start: p.add_child(expr)
					children_count: 1
				}, expr)
			}
			if p.peek() == .name && p.peek_lit == 'dbg' {
				return p.debugger_stmt()
			}
			return p.parse_top_level_comptime_if()
		}
		.hash {
			return p.directive()
		}
		.key_assert {
			return p.assert_stmt()
		}
		.semicolon {
			p.next()
			return flat.empty_node
		}
		.lcbr {
			id := p.stmt()
			// Tell a written block apart from a compile-time-selected branch, which
			// is flattened into the synthetic main and into the formatted file.
			if int(id) >= 0 && int(id) < p.a.nodes.len && p.a.nodes[int(id)].kind == .block
				&& p.a.nodes[int(id)].value == '' {
				p.a.nodes[int(id)].value = flat.top_level_scope_block
			}
			return id
		}
		else {
			return p.stmt()
		}
	}
}

// parse_decl_after_attrs parses the declaration that follows an attribute group.
// A newline after `@[...]` yields an auto-inserted semicolon, which is consumed
// here so the declaration itself is parsed next. When the attribute group is a
// disabled `@[if flag ?]` (skip_next_decl set), functions are emitted as no-op
// stubs (empty body): the signature must remain so call sites still type-check
// and link, but the body is elided. Other disabled declarations are skipped.
fn (mut p Parser) parse_decl_after_attrs() flat.NodeId {
	p.consume_decl_prefix_after_attrs()
	if p.skip_next_decl {
		// An allocator context is part of the callable signature even when a
		// conditional function is emitted as a no-op stub.
		allocator_attrs := p.pending_decl_attrs.filter(it.all_before(':').trim_space() == 'allocator')
		p.pending_params = false
		p.pending_typedef = false
		p.pending_has_aligned = false
		p.pending_aligned = ''
		// A skipped enum (e.g. disabled by a preceding `@[if false]`) never reaches
		// enum_decl to consume this flag, so clear it here to avoid tagging the next
		// enum as `@[json_as_number]`.
		p.pending_json_as_number = false
		p.skip_next_decl = false
		p.pending_decl_attrs.clear()
		p.pending_decl_attr_kinds.clear()
		p.pending_decl_attr_sources.clear()
		p.pending_decl_has_non_plain_attrs = false
		if p.cur_decl_is_fn() {
			p.pending_decl_attrs = allocator_attrs
			p.pending_decl_attr_kinds = []int{len: allocator_attrs.len}
			p.disable_fn_body = true
			res := p.top_level_stmt()
			p.disable_fn_body = false
			if allocator_attrs.len > 0 {
				p.apply_decl_attrs(res)
			}
			p.skip_next_decl = false
			p.pending_soa = false
			p.pending_has_aligned = false
			p.pending_aligned = ''
			return res
		}
		p.skip_top_level_stmt()
		p.skip_next_decl = false
		p.pending_export = ''
		p.pending_noreturn = false
		p.pending_soa = false
		p.pending_has_aligned = false
		p.pending_aligned = ''
		return flat.empty_node
	}
	res := p.top_level_stmt()
	p.apply_decl_attrs(res)
	p.pending_params = false
	p.pending_typedef = false
	p.pending_export = ''
	p.pending_noreturn = false
	p.pending_json_as_number = false
	p.pending_soa = false
	p.pending_has_aligned = false
	p.pending_aligned = ''
	return res
}

fn (mut p Parser) consume_decl_prefix_after_attrs() {
	for p.tok == .semicolon || p.tok == .attribute || p.tok == .lsbr {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		p.parse_pending_decl_attrs()
	}
}

fn (mut p Parser) parse_pending_decl_attrs() {
	parsed := p.parse_decl_attrs_with_kinds()
	p.apply_decl_attr_flags(parsed.attrs)
	p.pending_decl_attrs << parsed.attrs
	p.pending_decl_attr_kinds << parsed.kinds
	p.pending_decl_attr_sources << parsed.sources
	p.pending_decl_has_non_plain_attrs = p.pending_decl_has_non_plain_attrs || parsed.has_non_plain_attrs
}

fn (mut p Parser) apply_decl_attrs(decl_id flat.NodeId) {
	if p.pending_decl_attrs.len == 0 || int(decl_id) < 0 || int(decl_id) >= p.a.nodes.len {
		p.pending_decl_attrs.clear()
		p.pending_decl_attr_kinds.clear()
		p.pending_decl_attr_sources.clear()
		p.pending_decl_has_non_plain_attrs = false
		return
	}
	mut id := decl_id
	// A sum type with named variants is a block of its hidden variant structs
	// followed by the sum type declaration, which owns the attributes.
	decl_node := p.a.node(decl_id)
	if decl_node.kind == .block && decl_node.children_count > 0 {
		last := p.a.child(decl_node, decl_node.children_count - 1)
		if p.a.node(last).kind == .type_decl {
			id = last
		}
	}
	if p.a.node(id).kind == .module_decl {
		for attr in p.pending_decl_attrs {
			key := attr.all_before(':').trim_space()
			value := attr.all_after(':').trim_space().trim("'").trim('"')
			if (key == 'verify' && value !in ['stone', 'bronze', 'silver', 'gold', 'platinum']) || (key == 'profile' && value != 'ravenscar') {
				p.record_diagnostic('unsupported module ${key} setting `${value}`', p.a.node(id).pos.offset)
			}
		}
		if 'translated' in p.pending_decl_attrs {
			p.is_translated = true
		}
		if 'generated' in p.pending_decl_attrs {
			p.is_generated = true
		}
	}
	if !p.prefs.is_fmt && p.pending_decl_attrs.any(it.all_before(':').trim_space() == 'allocator') {
		if p.a.node(id).kind != .fn_decl {
			p.record_diagnostic_span('@[allocator] is only supported on V function declarations',
				p.a.node(id).pos.offset, p.a.node(id).pos.end)
		}
		if p.pending_decl_attrs.any(it.all_before(':').trim_space() == 'allocator' && it != 'allocator') {
			p.record_diagnostic_span('@[allocator] does not accept arguments',
				p.a.node(id).pos.offset, p.a.node(id).pos.end)
		}
	}
	attr_id := p.add_node(flat.Node{
		kind:    .directive
		value:   '@attributes:${int(id)}'
		typ:     flat.source_type_id(p.pending_decl_attr_kinds.map(it.str()).join(','))
		payload: flat.node_payload(p.pending_decl_attrs.clone())
	})
	if p.prefs.is_fmt && p.pending_decl_attr_sources.len > 0 {
		p.a.formatter_sources[int(attr_id)] = p.pending_decl_attr_sources.join('\n')
	}
	if p.pending_decl_attrs.any(it.all_before(':').trim_space() == 'deprecated') {
		// Mirror the attribute on the declaration itself: backends and tools
		// that only need "is this deprecated" should not scan directives.
		p.a.nodes[int(id)].flags |= flat.node_flag_deprecated
	}
	p.pending_decl_attrs.clear()
	p.pending_decl_attr_kinds.clear()
	p.pending_decl_attr_sources.clear()
	p.pending_decl_has_non_plain_attrs = false
}

fn (mut p Parser) apply_decl_attr_flags(attrs []string) {
	for attr in attrs {
		name := attr.all_before(':').trim_space()
		match name {
			'flag' {
				p.pending_flag = true
			}
			'json_as_number' {
				p.pending_json_as_number = true
			}
			'params' {
				p.pending_params = true
			}
			'typedef' {
				p.pending_typedef = true
			}
			'noreturn' {
				p.pending_noreturn = true
			}
			'soa' {
				p.pending_soa = true
			}
			'aligned' {
				p.pending_has_aligned = true
				p.pending_aligned = if attr.contains(':') {
					attr.all_after(':').trim_space()
				} else {
					''
				}
			}
			'export' {
				p.pending_export = attr_unquote(attr.all_after(':').trim_space())
			}
			else {}
		}
	}
}

fn (mut p Parser) cur_decl_is_fn() bool {
	if p.tok == .key_fn || p.starts_comptime_fn_decl() {
		return true
	}
	return p.tok == .key_pub && p.peek() == .key_fn
}

// starts_comptime_fn_decl reports whether the parser is at `comptime fn`.
fn (mut p Parser) starts_comptime_fn_decl() bool {
	return p.tok == .name && p.lit == 'comptime' && p.peek() == .key_fn
}

// comptime_fn_decl parses `comptime fn name(...) {...}`. The `comptime` keyword
// marks the declaration the same way the `comptime` attribute does.
fn (mut p Parser) comptime_fn_decl() flat.NodeId {
	p.next() // skip `comptime`
	if 'comptime' !in p.pending_decl_attrs {
		p.pending_decl_attrs << 'comptime'
		p.pending_decl_attr_kinds << 0
		if p.prefs.is_fmt && p.pending_decl_attr_sources.len > 0 {
			p.pending_decl_attr_sources << '@[comptime]'
		}
	}
	id := p.fn_decl()
	p.apply_decl_attrs(id)
	return id
}

fn (mut p Parser) fn_decl() flat.NodeId {
	p.check(.key_fn)
	mut name := ''
	mut name_pos := p.tok_pos
	mut receiver_name := ''
	mut receiver_type := ''
	mut receiver_is_mut := false
	mut is_method := false
	mut is_static_type_method := false
	mut formatter_method_name := ''
	mut receiver_type_span := token.Pos{}
	mut receiver_name_span := token.Pos{}

	// method receiver: fn (mut r Type) name()
	if p.tok == .lpar {
		is_method = true
		p.next()
		mut is_mut := false
		mut is_shared := false
		if p.tok == .key_mut || p.tok == .key_shared {
			is_mut = p.tok == .key_mut
			is_shared = p.tok == .key_shared
			receiver_is_mut = is_mut
			p.next()
		}
		receiver_name_pos := p.current_pos()
		receiver_name = p.expect_name()
		if p.tok == .rpar {
			// V permits an unnamed type-only receiver, e.g. `fn (File) read()`.
			// Keep an explicit ignored receiver binding so downstream method
			// signature and dispatch indexes still receive parameter 0.
			receiver_type_span = receiver_name_pos
			receiver_type = p.canonical_integer_type(receiver_name, name_pos, p.prev_tok_end)
			receiver_name = '_'
		} else if p.tok == .name && p.lit == 'chan' && p.peek() == .rpar {
			// The builtin channel methods use the generic `chan` receiver. A bare
			// channel is invalid everywhere else because it has no element type.
			receiver_type_span = p.current_pos()
			receiver_type = p.lit
			p.next()
		} else {
			receiver_name_span = receiver_name_pos
			receiver_type = p.parse_type_name_bytes()
			receiver_type_span = p.last_type_span
		}
		if receiver_type.starts_with('mut ') {
			receiver_is_mut = true
			receiver_type = receiver_type[4..].trim_space()
		}
		if receiver_is_mut && !receiver_type.starts_with('&') {
			receiver_type = '&' + receiver_type
		}
		if is_shared {
			receiver_type = 'shared ' + receiver_type
		}
		p.receiver_type_span = receiver_type_span
		p.receiver_name_span = receiver_name_span
		receiver_closed := p.tok == .rpar
		if p.tok == .pipe {
			p.record_diagnostic_span('unexpected token `|`, expecting `)`', p.tok_pos, p.tok_end)
		}
		p.check(.rpar)

		// operator overload: fn (r Type) + (other Type) RetType { }
		if p.tok != .name && p.tok != .eof {
			if p.tok in [.plus_assign, .minus_assign, .div_assign, .mul_assign, .power_assign,
				.mod_assign] {
				name_pos = p.tok_pos
				assignment_op := p.tok.str()
				base_op := match p.tok {
					.plus_assign { '+' }
					.minus_assign { '-' }
					.div_assign { '/' }
					.mul_assign { '*' }
					.power_assign { '**' }
					.mod_assign { '%' }
					else { '' }
				}
				clean_type := method_receiver_type_name(receiver_type)
				has_base_overload := '${clean_type}.${base_op}' in p.file_method_names
				message := if has_base_overload {
					'cannot overload `${assignment_op}`, operator is implicitly overloaded because the `${base_op}` operator is overloaded'
				} else {
					'cannot overload `${assignment_op}`, overload `${base_op}` and `${assignment_op}` will be automatically generated'
				}
				if !p.prefs.is_fmt {
					p.record_diagnostic_span(message, p.tok_pos, p.tok_end)
				}
				p.next()
				return p.fn_operator_overload(receiver_name, flat.source_type_id(receiver_type), receiver_is_mut,
					assignment_op, name_pos)
			}
			if p.tok == .lsbr && p.peek() == .rsbr {
				name_pos = p.tok_pos
				p.next()
				p.check(.rsbr)
				mut op_name := '[]'
				if p.tok == .assign {
					p.next()
					op_name = '[]='
				}
				return p.fn_operator_overload(receiver_name, flat.source_type_id(receiver_type), receiver_is_mut, op_name, name_pos)
			}
			if p.tok.is_overloadable() {
				name_pos = p.tok_pos
				op_name := overload_token_name(p.tok)
				clean_type := method_receiver_type_name(receiver_type)
				if !p.prefs.is_fmt {
					if message := rejected_operator_method_message(p.tok) {
						// A `|` in an unclosed receiver (`fn (x int | string)`) is already reported.
						if receiver_closed {
							p.record_diagnostic_span(message, p.tok_pos, p.tok_end)
						}
					} else if '${clean_type}.${op_name}' in p.file_method_names {
						p.record_diagnostic_span('cannot duplicate operator overload `${op_name}`',
							p.tok_pos, p.tok_end)
					}
				}
				p.next()
				return p.fn_operator_overload(receiver_name, flat.source_type_id(receiver_type), receiver_is_mut, op_name, name_pos)
			}
			if p.tok == .lsbr && p.peek() == .rsbr {
				name_pos = p.tok_pos
				p.next()
				p.next()
				if p.tok == .assign {
					p.next()
					return p.fn_operator_overload(receiver_name, flat.source_type_id(receiver_type), receiver_is_mut, '[]=', name_pos)
				}
				return p.fn_operator_overload(receiver_name, flat.source_type_id(receiver_type), receiver_is_mut, '[]', name_pos)
			}
		}
	}

	// function name
	if !is_method && p.tok.is_overloadable() {
		name_pos = p.tok_pos
		name = p.tok.str()
		if !p.prefs.is_fmt {
			p.record_diagnostic_span('cannot use operator overloading with normal functions', p.tok_pos,
				p.tok_end)
		}
		p.next()
	}
	if p.tok_can_be_decl_name() {
		name_pos = p.tok_pos
		name = p.expect_name_or_keyword()
		if p.tok == .dot {
			qualified_start := name_pos
			p.next()
			if name == 'C' || name == 'JS' || name == 'TS' {
				// C.func, JS.func or TS.func
				interop_prefix := name
				if (p.cur_file.ends_with('.c.v') || p.cur_file.ends_with('.c.vv'))
					&& interop_prefix in ['JS', 'TS'] && !p.prefs.is_fmt {
					p.record_diagnostic_span('${interop_prefix} code is not allowed in .c.v files, please move it to a .${interop_prefix.to_lower()}.v file',
						qualified_start, qualified_start + interop_prefix.len)
				} else if (p.cur_file.ends_with('.js.v') || p.cur_file.ends_with('.js.vv')
					|| p.cur_file.ends_with('.ts.v') || p.cur_file.ends_with('.ts.vv'))
					&& interop_prefix == 'C' && !p.prefs.is_fmt {
					p.record_diagnostic_span('C code is not allowed in .js.v files, please move it to a .c.v file',
						qualified_start, qualified_start + interop_prefix.len)
				}
				name_pos = p.tok_pos
				name = p.expect_name_or_keyword()
				for p.tok == .dot {
					p.next()
					name += '.' + p.expect_name_or_keyword()
				}
				if is_method && !p.prefs.is_fmt {
					clean_type := method_receiver_type_name(receiver_type)
					name = '${clean_type}.${name}'
				}
				return p.fn_decl_body(name, receiver_name, flat.source_type_id(receiver_type), receiver_is_mut, is_method, interop_prefix, name_pos)
			}
			// module.func or Type.static_method
			name_pos = p.tok_pos
			second := p.expect_name_or_keyword()
			if is_method {
				if !p.prefs.is_fmt {
					p.record_diagnostic_span('cannot declare a static function as a receiver method',
						qualified_start, p.prev_tok_end)
				}
				name = name + '.' + second
				formatter_method_name = name
			} else {
				// Static method: Type.name
				receiver_type = name
				name = second
				is_method = true
				is_static_type_method = true
			}
		}
	}

	if is_method && receiver_type.len > 0 {
		clean_type := method_receiver_type_name(receiver_type)
		name = if is_static_type_method {
			flat.encode_static_type_method_name(clean_type, name)
		} else {
			'${clean_type}.${name}'
		}
		// Scanning every AST node here made parsing quadratic in program size;
		// the methods of the current file are tracked as they are declared instead.
		if !p.prefs.is_fmt && name in p.file_method_names {
			method_name := name.all_after_last('.')
			p.record_diagnostic_span('duplicate method `${method_name}`', name_pos,
				name_pos + method_name.len)
		}
		p.file_method_names[name] = true
	}

	id := p.fn_decl_body(name, receiver_name, flat.source_type_id(receiver_type), receiver_is_mut, is_method, '', name_pos)
	if p.prefs.is_fmt && formatter_method_name.len > 0 {
		// Compiler method names include receiver ownership; retain the source qualifier.
		p.a.formatter_sources[int(id)] = formatter_method_name
	}
	return id
}

fn (mut p Parser) fn_operator_overload(receiver_name string, receiver_type_id u32, receiver_is_mut bool, op_name string, name_pos int) flat.NodeId {
	if !p.prefs.is_fmt && p.pending_decl_attrs.any(it.all_before(':').trim_space() == 'allocator') {
		p.record_diagnostic_span('@[allocator] is not supported on operator declarations',
			name_pos, name_pos + op_name.len)
	}
	is_pub := p.pending_decl_pub
	p.pending_decl_pub = false
	disable_body := p.disable_fn_body
	p.disable_fn_body = false
	// parse parameter
	p.check(.lpar)
	mut param_ids := []flat.NodeId{}
	// receiver
	receiver_id := p.add_node(flat.Node{
		kind:   .param
		value:  receiver_name
		typ:    receiver_type_id
		is_mut: receiver_is_mut
		op:     .dot // receiver marker; ordinary declared parameters use `.none`
	})
	p.record_type_span_pos(receiver_id, p.receiver_type_span)
	p.record_name_span_pos(receiver_id, p.receiver_name_span)
	param_ids << receiver_id
	// operator param
	for p.tok != .rpar && p.tok != .eof {
		if p.prefs.is_fmt && p.tok == .semicolon {
			p.next()
			continue
		}
		start_offset := p.s.offset
		param_ids << p.parse_param_group(false)
		if p.s.offset == start_offset && p.tok != .rpar && p.tok != .eof {
			p.next()
		}
	}
	param_list_end := p.tok_pos
	p.check(.rpar)

	mut ret_type := 'void'
	ret_type_start := p.tok_pos
	mut ret_type_span := token.Pos{}
	if p.tok != .lcbr && p.tok != .semicolon && p.tok != .eof {
		ret_type = p.parse_type_name_bytes()
		ret_type_span = p.last_type_span
		ret_type = p.validate_fn_return_type(ret_type, ret_type_start)
		p.record_inline_sum_return_type_diagnostic(ret_type, ret_type_start)
		if p.tok == .question {
			ret_type += '?'
			p.next()
		} else if p.tok == .not {
			p.record_diagnostic_span('wrong syntax, it must be !${ret_type}, not ${ret_type}!', ret_type_start, p.tok_pos)
			p.next()
		}
		if ret_type_span.is_valid() && p.prev_tok_end > int(ret_type_span.end) {
			ret_type_span = token.new_span(p.cur_file_id, int(ret_type_span.offset), p.prev_tok_end)
		}
	}

	clean_type := flat.source_type_name(method_receiver_type_id(receiver_type_id))
	name := '${clean_type}.${op_name}'
	p.file_method_names[name] = true

	// Match the bodyless-header marker used by ordinary functions and methods.
	is_v_header_decl := p.cur_file.ends_with('.vh') && p.tok != .lcbr
	mut body_ids := []flat.NodeId{}
	if p.tok == .lcbr {
		prev_fn := p.cur_fn
		prev_fn_offset := p.cur_fn_offset
		prev_struct := p.cur_struct
		prev_method_is_static := p.cur_method_is_static
		outer_defer_depth := p.defer_depth
		outer_defer_result_allowed := p.defer_result_allowed
		outer_nested_block_depth := p.nested_block_depth
		p.cur_fn = name
		// The declaration records `name_pos` as its position, the same as
		// `fn_decl_body` does, so a skipped body of it is keyed on it too.
		p.cur_fn_offset = name_pos
		p.cur_struct = flat.source_type_name(flat.source_type_syntax(method_receiver_type_id(receiver_type_id)).unqualified())
		p.cur_method_is_static = false
		p.defer_depth = 0
		p.defer_result_allowed = false
		p.nested_block_depth = 0
		p.push_local_type_scope(name)
		p.begin_comptime_value_scope()
		p.begin_local_binding_scope()
		// Seed the operator's parameters as local bindings before the body is parsed, so a
		// `$tmpl()` in a short-circuit/subexpression template that calls a function-valued
		// operator parameter (`@{render(row)}`) captures it into the inlined IIFE —
		// collect_template_free_idents only captures a bare callee that is_local_binding().
		// Mirrors fn_decl_body's parameter seeding.
		for pid in param_ids {
			pnode := p.a.nodes[int(pid)]
			if pnode.kind == .param {
				p.declare_local_binding(pnode.value)
				p.forget_comptime_local_value(pnode.value)
			}
		}
		if disable_body {
			p.mark_disabled_fn(name)
			p.skip_block()
		} else {
			body_start := p.tok_pos
			p.check(.lcbr)
			p.predeclare_local_type_names_in_block(body_start)
			for p.tok != .rcbr && p.tok != .eof {
				id := p.stmt()
				// Lower a `$tmpl()` / `$veb.html()` used in an operator overload body, so
				// its `.veb_template` placeholder does not leak past the parser (no later
				// phase handles it), matching normal function/block parsing.
				if expansion := p.expand_veb_template_stmt(id) {
					body_ids << expansion
					continue
				}
				if int(id) >= 0 {
					body_ids << id
				}
			}
			p.check(.rcbr)
		}
		p.end_local_binding_scope()
		p.end_comptime_value_scope()
		p.pop_local_type_scope()
		p.cur_fn = prev_fn
		p.cur_fn_offset = prev_fn_offset
		p.cur_struct = prev_struct
		p.cur_method_is_static = prev_method_is_static
		p.defer_depth = outer_defer_depth
		p.defer_result_allowed = outer_defer_result_allowed
		p.nested_block_depth = outer_nested_block_depth
	}

	start := p.add_children(param_ids)
	p.add_children(body_ids)
	id := p.add_node(flat.Node{
		kind:           .fn_decl
		op:             if is_pub { .arrow } else { .none }
		is_mut:         is_v_header_decl
		value:          name
		typ:            flat.source_type_id(ret_type)
		pos:            token.new_pos(p.cur_file_id, name_pos)
		children_start: start
		children_count: flat.child_count(param_ids.len + body_ids.len)
	})
	p.record_formatter_param_list_end(id, param_list_end)
	p.record_type_span_pos(id, ret_type_span)
	p.register_pending_export(name, disable_body)
	return id
}

fn (mut p Parser) fn_decl_body(name string, receiver_name string, receiver_type_id u32, receiver_is_mut bool, is_method bool, interop_prefix string, name_pos int) flat.NodeId {
	is_c_decl := interop_prefix.len > 0
	has_allocator_context := !p.prefs.is_fmt && !is_c_decl
		&& p.pending_decl_attrs.any(it.all_before(':').trim_space() == 'allocator')
	is_static_type_method := is_method && receiver_name.len == 0 && !is_c_decl
	if !p.prefs.is_fmt && !is_c_decl && !is_method && p.cur_module in ['', 'main']
		&& name in ['dump', 'sizeof', 'typeof', 'isreftype'] {
		p.record_diagnostic_span('cannot redefine builtin function `${name}`', name_pos,
			name_pos + name.len)
	}
	is_pub := p.pending_decl_pub
	p.pending_decl_pub = false
	// Capture & clear here so it applies only to this function (not nested closures
	// or a following declaration), and is cleared even on the extern/no-body path.
	disable_body := p.disable_fn_body
	p.disable_fn_body = false
	// generic params — skip
	mut generic_params := []string{}
	mut generic_constraints := []u32{}
	if p.tok == .lt {
		p.record_diagnostic_span('unexpected token `<`, expecting `(`', p.tok_pos, p.tok_end)
		for p.tok !in [.gt, .eof] {
			p.next()
		}
		if p.tok == .gt {
			p.next()
		}
	}
	if p.tok == .lsbr {
		generic_params, generic_constraints = p.parse_generic_params()
	}
	if p.pending_export.len > 0 {
		if is_c_decl {
			p.record_export_attr_diagnostic('interop function cannot be exported', name_pos)
		} else if generic_params.len > 0 {
			p.record_export_attr_diagnostic('generic functions cannot be exported', name_pos)
		}
	}

	// params
	p.check(.lpar)
	mut param_ids := []flat.NodeId{}
	was_seen_default_param_value := p.seen_default_param_value
	p.seen_default_param_value = false
	if is_method && receiver_name.len > 0 {
		receiver_id := p.add_node(flat.Node{
			kind:   .param
			value:  receiver_name
			typ:    receiver_type_id
			is_mut: receiver_is_mut
			op:     .dot // receiver marker; static methods do not inject this parameter
		})
		p.record_type_span_pos(receiver_id, p.receiver_type_span)
		p.record_name_span_pos(receiver_id, p.receiver_name_span)
		param_ids << receiver_id
	}
	for p.tok != .rpar && p.tok != .eof {
		if p.prefs.is_fmt && p.tok == .semicolon {
			p.next()
			continue
		}
		start_offset := p.s.offset
		param_ids << p.parse_param_group(is_c_decl)
		if p.s.offset == start_offset && p.tok != .rpar && p.tok != .eof {
			p.next()
		}
	}
	param_list_end := p.tok_pos
	p.check(.rpar)
	if has_allocator_context {
		is_test_file := p.cur_file.ends_with('_test.v') || p.cur_file.contains('_test.')
		is_entry_point := !is_method && (name == 'init'
			|| (name == 'main' && p.cur_module in ['', 'main'])
			|| (is_test_file && (name.starts_with('test_') || name in [
				'testsuite_begin',
				'testsuite_end',
			])))
		if is_entry_point || p.pending_export.len > 0 {
			p.record_diagnostic_span('@[allocator] requires an ordinary V caller; entry points and exported functions cannot receive an implicit allocator',
				name_pos, name_pos + name.len)
		}
		p.add_allocator_context_parameter(mut param_ids, is_method && receiver_name.len > 0, name_pos)
	}
	is_legacy_generic_return := p.tok == .lsbr && generic_params.any(p.s.src[p.tok_pos..].starts_with('[${it}]'))
	if p.tok == .lsbr && !p.current_lbr_starts_array_type() && !is_legacy_generic_return {
		p.record_diagnostic_span('unexpected token `[` after function signature, expecting `{`',
			p.tok_pos, p.tok_end)
	}

	// return type
	mut ret_type := 'void'
	ret_type_start := p.tok_pos
	mut ret_type_span := token.Pos{}
	anonymous_struct_return := p.tok == .key_struct
	mut named_returns := []flat.NodeId{}
	if p.is_named_contract_return_list() {
		ret_type, named_returns = p.parse_named_contract_returns()
	} else if p.tok == .key_type {
		if !p.prefs.is_fmt && 'comptime' !in p.pending_decl_attrs {
			p.record_diagnostic('only `comptime` functions can return `type`', p.tok_pos)
		}
		ret_type = 'type'
		p.next()
	} else if (p.can_start_type_name() || p.starts_comptime_type()) && !p.is_fn_contract_keyword() {
		ret_type = p.parse_type_name_bytes()
		ret_type_span = p.last_type_span
		ret_type = p.validate_fn_return_type(ret_type, ret_type_start)
		for generic_name in generic_params {
			if ret_type == '[${generic_name}]' && !p.prefs.is_fmt {
				p.record_diagnostic_span('invalid generic return, use `${generic_name}` instead',
					ret_type_start, p.prev_tok_end)
				break
			}
		}
		p.record_inline_sum_return_type_diagnostic(ret_type, ret_type_start)
		if p.tok == .question {
			ret_type += '?'
			p.next()
		} else if p.tok == .not {
			p.record_diagnostic_span('wrong syntax, it must be !${ret_type}, not ${ret_type}!', ret_type_start, p.tok_pos)
			p.next()
		}
		if ret_type_span.is_valid() && ret_type_span.offset >= 0 {
			mut end := int(ret_type_span.end)
			if p.prev_tok_end > end {
				end = p.prev_tok_end
			}
			ret_type_span = token.new_span(p.cur_file_id, int(ret_type_span.offset), end)
		}
	}
	if p.tok == .semicolon && (p.peek() == .lcbr || (p.peek() == .name
		&& p.peek_lit in ['requires', 'ensures', 'decreases', 'modifies'])) {
		p.next()
	}
	mut contract_ids := []flat.NodeId{}
	if p.is_fn_contract_keyword() {
		contract_ids = p.parse_fn_contracts(param_ids, named_returns, ret_type, .lcbr)
		if contract_ids.any(p.a.node(it).value == 'modifies') {
			if ret_type != 'void' || is_c_decl || generic_params.len > 0 || contract_ids.any(p.a.node(it).value !in [
				'modifies',
				'requires',
				'ensures',
			]) {
				p.record_diagnostic('modifies supports void functions with preconditions and postconditions', name_pos)
			}
		} else {
			p.validate_fn_contract_signature(param_ids, named_returns, ret_type, is_method,
				is_c_decl, generic_params.len > 0, disable_body, name_pos)
		}
	}
	if named_returns.len > 0 {
		if !contract_ids.any(p.a.node(it).value == 'ensures') {
			p.record_diagnostic('named return bindings require an `ensures` clause', ret_type_start)
		}
		if p.prefs.is_fmt || p.prefs.preserve_fn_contracts {
			// Keep names for formatting and verification; the ABI uses only the types.
			contract_ids.insert(0, p.add_node(flat.Node{
				kind:           .fn_contract
				value:          'returns'
				children_start: p.add_children(named_returns)
				children_count: flat.child_count(named_returns.len)
				pos:            token.new_pos(p.cur_file_id, ret_type_start)
			}))
		}
	}
	mut inherited_contract := false
	if p.spec_struct_interfaces.len > 0 && is_method {
		inherited := p.inherited_spec_contract(name, param_ids, ret_type,
			is_c_decl, generic_params.len > 0, disable_body, name_pos)
		if inherited.len > 0 {
			inherited_contract = true
			if contract_ids.len > 0 {
				p.record_diagnostic('inherited interface contracts cannot be combined with local method contracts', name_pos)
			}
			if !p.prefs.is_fmt || p.prefs.preserve_fn_contracts {
				contract_ids << inherited
			}
		}
	}
	if !p.prefs.is_fmt && p.tok == .lcbr && !p.seen_default_param_value
		&& param_ids.any(p.a.node(it).kind == .param && p.a.node(it).typ == 0
			&& p.a.node(it).value.len > 0) {
		p.record_diagnostic_span('functions with type only params can not have bodies', p.tok_pos,
			p.tok_end)
	}
	p.seen_default_param_value = was_seen_default_param_value
	if p.tok == .lsbr {
		p.record_diagnostic_span('unexpected token `[` after function signature, expecting `{`',
			p.tok_pos, p.tok_end)
	}
	if is_c_decl && p.tok == .lcbr && !p.prefs.is_fmt {
		p.record_diagnostic_span('interop functions cannot have a body', p.tok_pos, p.tok_end)
	}
	// no body — extern/C declaration
	if p.tok != .lcbr {
		if contract_ids.len > 0 {
			p.record_diagnostic('function contracts require a function body', name_pos)
		}
		for p.tok == .semicolon {
			p.next()
		}
		start := p.add_children(param_ids)
		is_v_header_decl := !is_c_decl && p.cur_file.ends_with('.vh')
		// In `fn f() struct {}` the braces were consumed as part of the return type.
		if anonymous_struct_return && !is_c_decl && !is_v_header_decl && !p.is_translated
			&& contract_ids.len == 0 {
			p.record_diagnostic('expected function body after anonymous struct return type',
				ret_type_start)
		}
		is_trusted_c_decl := is_c_decl
			&& p.pending_decl_attrs.any(it.all_before(':').trim_space() == 'trusted')
		if disable_body && is_v_header_decl {
			p.mark_disabled_fn(name)
		}
		id := p.add_node(flat.Node{
			kind:           if is_v_header_decl { .fn_decl } else { .c_fn_decl }
			op:             if is_pub { .arrow } else { .none }
			value:          if p.prefs.is_fmt {
				if interop_prefix.len > 0 { '${interop_prefix}:${name}' } else { 'V:${name}' }
			} else {
				name
			}
			typ:            flat.source_type_id(ret_type)
			pos:            token.new_pos(p.cur_file_id, name_pos)
			payload:        flat.node_payload_with_constraint_ids(generic_params, named_constraints(generic_constraints))
			children_start: start
			children_count: flat.child_count(param_ids.len)
			flags:          flat.node_flags(false, is_static_type_method)
			// Function nodes do not otherwise use is_mut. On a .vh declaration it
			// records that the body lives in a cached object and must not be emitted;
			// on a C declaration it preserves the parser's implicit unsafe/trusted state.
			is_mut:         is_v_header_decl || is_trusted_c_decl
		})
		p.record_formatter_param_list_end(id, param_list_end)
		p.record_type_span_pos(id, ret_type_span)
		if is_v_header_decl {
			// Cached export wrappers still require the program's runtime initializer.
			p.register_pending_export(name, disable_body)
		} else {
			p.pending_export = ''
		}
		p.register_pending_noreturn(name, interop_prefix)
		return id
	}

	// body
	mut body_ids := []flat.NodeId{}
	mut framed := []flat.NodeId{}
	if contract_ids.any(p.a.node(it).value == 'modifies') && (!p.prefs.is_fmt || p.prefs.preserve_fn_contracts) {
		if !p.prefs.preserve_fn_contracts {
			requirements := contract_ids.filter(p.a.node(it).value == 'requires')
			framed << p.lower_fn_contracts(requirements, named_returns)
		}
		framed << p.lower_frame_checks(contract_ids)
	} else if contract_ids.len > 0 && !p.prefs.is_fmt && !p.prefs.preserve_fn_contracts {
		body_ids << p.lower_fn_contracts(contract_ids, named_returns)
	}
	mut formatter_end := 0
	prev_fn := p.cur_fn
	prev_fn_offset := p.cur_fn_offset
	prev_fn_generic_params := p.cur_fn_generic_params
	prev_type_fn := p.inside_type_fn
	prev_public_type_fn := p.public_type_fn
	prev_struct := p.cur_struct
	prev_method_is_static := p.cur_method_is_static
	prev_veb_ctx_name := p.cur_veb_ctx_name
	outer_defer_depth := p.defer_depth
	outer_defer_result_allowed := p.defer_result_allowed
	outer_nested_block_depth := p.nested_block_depth
	p.cur_fn = name
	p.cur_fn_generic_params = generic_params
	p.inside_type_fn = ret_type == 'type'
	p.public_type_fn = p.inside_type_fn && is_pub
	// The declaration's node records `name_pos` as its position, so keying the
	// names of its skipped bodies on it lets the checker find them again.
	p.cur_fn_offset = name_pos
	// `@STRUCT` inside a method expands to the receiver's (dereferenced) type name.
	p.cur_struct = if is_method {
		flat.source_type_name(flat.source_type_syntax(method_receiver_type_id(receiver_type_id)).unqualified())
	} else {
		''
	}
	p.cur_method_is_static = is_method && receiver_name.len == 0
	p.cur_veb_ctx_name = veb_context_binding_name(p.a, param_ids, flat.source_type_id(ret_type))
	p.defer_depth = 0
	p.defer_result_allowed = false
	p.nested_block_depth = 0
	p.push_local_type_scope(name)
	p.begin_comptime_value_scope()
	// The parameters (and receiver) are the function body's outermost local bindings.
	p.begin_local_binding_scope()
	for pid in param_ids {
		pnode := p.a.nodes[int(pid)]
		if pnode.kind == .param {
			p.declare_local_binding(pnode.value)
			p.forget_comptime_local_value(pnode.value)
		}
	}
	if has_allocator_context && !disable_body {
		body_ids << p.allocator_context_prologue(name_pos)
	}
	// A disabled `@[if flag ?]` function keeps its signature but gets an empty body
	// (a no-op stub), so callers still resolve while the body is compiled out.
	if disable_body {
		p.mark_disabled_fn(name)
		p.skip_block()
		formatter_end = p.prev_tok_end
	} else {
		body_start := p.tok_pos
		p.check(.lcbr)
		p.predeclare_local_type_names_in_block(body_start)
		for p.tok != .rcbr && p.tok != .eof {
			id := p.stmt()
			if expansion := p.expand_veb_template_stmt(id) {
				body_ids << expansion
				continue
			}
			if int(id) >= 0 {
				body_ids << id
			}
		}
		p.check(.rcbr)
		formatter_end = p.prev_tok_end
	}
	p.end_local_binding_scope()
	p.end_comptime_value_scope()
	p.pop_local_type_scope()
	p.cur_fn = prev_fn
	p.cur_fn_offset = prev_fn_offset
	p.cur_fn_generic_params = prev_fn_generic_params
	p.inside_type_fn = prev_type_fn
	p.public_type_fn = prev_public_type_fn
	p.cur_struct = prev_struct
	p.cur_method_is_static = prev_method_is_static
	p.cur_veb_ctx_name = prev_veb_ctx_name
	p.defer_depth = outer_defer_depth
	p.defer_result_allowed = outer_defer_result_allowed
	p.nested_block_depth = outer_nested_block_depth

	if contract_ids.len > 0 { p.check_write_frame(contract_ids, param_ids, body_ids) }
	if framed.len > 0 {
		body_ids.insert(0, framed)
		// The verifier needs the entry conditions at call sites. The lowered
		// defer checks the postconditions against snapshots in the body.
		contract_ids = contract_ids.filter(p.a.node(it).value in ['requires', 'modifies'])
	}

	start := p.add_children(param_ids)
	if p.prefs.is_fmt || p.prefs.preserve_fn_contracts {
		p.add_children(contract_ids)
	}
	p.add_children(body_ids)
	id := p.add_node(flat.Node{
		kind:           .fn_decl
		op:             if is_pub { .arrow } else { .none }
		value:          if p.prefs.is_fmt && is_c_decl { '${interop_prefix}:${name}' } else { name }
		typ:            flat.source_type_id(ret_type)
		pos:            token.new_pos(p.cur_file_id, name_pos)
		payload:        flat.node_payload_with_constraint_ids(generic_params, named_constraints(generic_constraints))
		children_start: start
		children_count: flat.child_count(param_ids.len + body_ids.len + if p.prefs.is_fmt
			|| p.prefs.preserve_fn_contracts {
			contract_ids.len
		} else {
			0
		})
		flags:          flat.node_flags(false, is_static_type_method) | (if inherited_contract {
			flat.node_flag_inherited_spec_contract
		} else {
			u8(0)
		})
	})
	if p.prefs.is_fmt && formatter_end > 0 {
		p.a.formatter_node_ends[int(id)] = formatter_end
	}
	p.record_formatter_param_list_end(id, param_list_end)
	p.record_type_span_pos(id, ret_type_span)
	p.register_pending_export(name, disable_body)
	p.register_pending_noreturn(name, interop_prefix)
	return id
}

fn (mut p Parser) record_export_attr_diagnostic(message string, before int) {
	if p.prefs.is_fmt {
		return
	}
	prefix := p.s.src[..clamp_source_offset(before, p.s.src.len)]
	start := prefix.last_index('@[export') or { before }
	end := p.s.src.index_after(']', start) or { start + 1 }
	p.record_diagnostic_span(message, start, end + 1)
}

fn (mut p Parser) validate_fn_return_type(first string, start int) string {
	if first.trim_left('?!').starts_with('mut ') && !p.prefs.is_fmt {
		mut_start := p.s.src.index_after('mut', start) or { start }
		p.record_diagnostic_span('cannot use `mut` on fn return type', mut_start, mut_start + 3)
	}
	if p.tok != .comma {
		return first
	}
	mut types := [first]
	for p.tok == .comma {
		p.next()
		types << p.parse_type_name_bytes()
	}
	p.record_diagnostic_span('multiple return types in function declaration must use parentheses, e.g. (int, string)',
		start, p.prev_tok_end)
	return '(' + types.join(', ') + ')'
}

fn veb_context_binding_name(a &flat.FlatAst, param_ids []flat.NodeId, ret_type_id u32) string {
	mut ret_type := ret_type_id
	for flat.source_type_shape(ret_type).has(.optional) {
		ret_type = flat.source_type_syntax(ret_type).raw_base()
	}
	if flat.source_type_syntax(ret_type).unqualified() != flat.source_type_id('Result') {
		return ''
	}
	for id in param_ids {
		param := a.nodes[int(id)]
		if param.kind != .param {
			continue
		}
		if flat.source_type_syntax(method_receiver_type_id(param.typ)).unqualified() == flat.source_type_id('Context') {
			return param.value
		}
	}
	// Custom veb context types need not be named `Context`. The mutable non-app
	// parameter of a Result-returning method is the request context.
	for id in param_ids {
		param := a.nodes[int(id)]
		if param.kind == .param && param.is_mut && param.op != .dot {
			return param.value
		}
	}
	// An app handler can omit its request-context parameter. Its only mutable
	// parameter is then the method receiver, which must not become the context
	// used by `$veb.html()`; the checker supplies the implicit `ctx` binding.
	return ''
}

fn method_receiver_type_name(receiver_type string) string {
	return flat.source_type_name(method_receiver_type_id(flat.source_type_id(receiver_type)))
}

fn method_receiver_type_id(receiver_type u32) u32 {
	mut clean := if flat.source_type_shape(receiver_type).has(.padded) {
		flat.source_type_syntax(receiver_type).trimmed()
	} else {
		receiver_type
	}
	for {
		shape := flat.source_type_shape(clean)
		if shape.has(.pointer) || shape.has(.shared_type) {
			clean = flat.source_type_syntax(clean).raw_base()
			if flat.source_type_shape(clean).has(.padded) {
				clean = flat.source_type_syntax(clean).trimmed()
			}
			continue
		}
		return clean
	}
}

// mark_disabled_fn records the qualified name of a function whose body is compiled
// out. The bare name would also match the functions of other modules.
fn (mut p Parser) mark_disabled_fn(name string) {
	if name.len == 0 {
		return
	}
	p.a.disabled_fns[qualified_decl_name(p.cur_module, name)] = true
	p.disabled_fn_records << DisabledFnRecord{
		name:   name
		file:   p.cur_file
		module: p.cur_module
	}
}

fn qualified_decl_name(module_name string, name string) string {
	if module_name in ['', 'main', 'builtin'] || name.starts_with('${module_name}.') {
		return name
	}
	return '${module_name}.${name}'
}

// requalify_function_records keys disabled functions and exports by the final names of their
// modules. The parser only knows the declared name, `util`. Import resolution
// renames the module declaration to `b.util` when another module owns that name.
pub fn (mut p Parser) requalify_function_records() {
	if p.disabled_fn_records.len == 0 && p.export_records.len == 0 {
		return
	}
	mut file_modules := map[string]string{}
	for record in p.disabled_fn_records {
		file_modules[record.file] = record.module
	}
	for record in p.export_records {
		file_modules[record.file] = record.module
	}
	for file_id in p.a.file_node_ids {
		file := p.a.node(flat.NodeId(file_id))
		if file.children_count == 0 || file.value !in file_modules {
			continue
		}
		for i in 0 .. file.children_count {
			child := p.a.child_node(file, i)
			if child.kind == .module_decl {
				file_modules[file.value] = child.value
				break
			}
		}
	}
	if p.disabled_fn_records.all(file_modules[it.file] == it.module)
		&& p.export_records.all(file_modules[it.file] == it.module) {
		return
	}
	p.a.disabled_fns.clear()
	for record in p.disabled_fn_records {
		_, name := p.a.intern_text(qualified_decl_name(file_modules[record.file], record.name))
		p.a.disabled_fns[name] = true
	}
	p.a.export_fn_names.clear()
	for record in p.export_records {
		_, name := p.a.intern_text(qualified_decl_name(file_modules[record.file], record.name))
		p.a.export_fn_names[name] = record.value
	}
}

// register_pending_noreturn records a `@[noreturn]` function so the checker's
// missing-return analysis treats calls to it as terminating.
fn (mut p Parser) register_pending_noreturn(name string, interop_prefix string) {
	if !p.pending_noreturn || name.len == 0 {
		p.pending_noreturn = false
		return
	}
	if interop_prefix.len > 0 {
		// Foreign names are global: `C.name()` resolves to `C.name()` in every module.
		p.a.noreturn_fns['${interop_prefix}.${name}'] = true
	} else if p.cur_module.len > 0 && p.cur_module != 'main' && p.cur_module != 'builtin'
		&& !name.starts_with('${p.cur_module}.') {
		p.a.noreturn_fns['${p.cur_module}.${name}'] = true
	} else {
		p.a.noreturn_fns[name] = true
	}
	p.pending_noreturn = false
}

fn (mut p Parser) register_pending_export(name string, disabled bool) {
	// A different module can still share this declaration's short name.
	if disabled || p.pending_export.len == 0 || name.len == 0 {
		p.pending_export = ''
		return
	}
	qname := qualified_decl_name(p.cur_module, name)
	p.a.export_fn_names[qname] = p.pending_export
	p.export_records << ExportRecord{
		file:   p.cur_file
		module: p.cur_module
		name:   name
		qname:  qname
		value:  p.pending_export
	}
	p.pending_export = ''
}

fn (mut p Parser) check_parameter_name_keyword(is_c_decl bool) {
	if p.prefs.is_fmt {
		return
	}
	if p.tok == .key_struct && !is_c_decl {
		p.record_diagnostic_span('unexpected keyword `struct`, expecting name', p.tok_pos, p.tok_end)
	} else if p.tok == .name && p.lit == 'sql' {
		p.record_diagnostic_span('unexpected keyword `sql`, expecting name', p.tok_pos, p.tok_end)
	}
}

fn (mut p Parser) parse_param_group(is_c_decl bool) []flat.NodeId {
	param_start := p.current_pos()
	mut ids := []flat.NodeId{}
	// Newlines separate parameters just like commas. The scanner represents a
	// newline inside a parameter list as a synthetic semicolon.
	for p.current_token_is_newline_semicolon() {
		p.next()
	}
	if p.tok in [.rpar, .eof] {
		return ids
	}
	mut names := []string{}
	mut name_positions := []token.Pos{}
	mut name_mutabilities := []bool{}
	mut is_mut := false
	mut is_shared := false
	mut is_atomic := false
	if p.tok == .key_mut {
		is_mut = true
		p.next()
	}
	if p.tok == .key_shared && !p.shared_parameter_token_is_identifier() {
		is_shared = true
		p.next()
	}
	if p.tok == .key_atomic {
		is_atomic = true
		p.next()
	}
	// variadic ...Type (no param name)
	if p.tok == .ellipsis {
		typ := p.parse_type_name_bytes()
		type_span := p.last_type_span
		if is_mut || is_shared || is_atomic {
			p.record_variadic_modifier_diagnostic(typ, p.prev_tok_end)
		}
		id := p.add_node(flat.Node{
			kind:   .param
			value:  ''
			typ:    flat.source_type_id(typ)
			is_mut: is_mut
			pos:    if p.prefs.is_fmt { param_start } else { token.Pos{} }
		})
		p.record_type_span_pos(id, type_span)
		ids << id
		p.record_formatter_param_end(id, p.prev_tok_end)
		if p.tok == .comma {
			p.next()
		}
		return ids
	}
	if is_c_decl && p.c_anon_param_starts_type() {
		mut typ := p.parse_type_name_bytes()
		type_span := p.last_type_span
		if is_mut && !typ.starts_with('&') {
			typ = '&' + typ
		}
		if is_shared {
			typ = 'shared ' + typ
		}
		if is_atomic {
			typ = 'atomic ' + typ
		}
		id := p.add_node(flat.Node{
			kind:   .param
			value:  ''
			typ:    flat.source_type_id(typ)
			is_mut: is_mut
			pos:    if p.prefs.is_fmt { param_start } else { token.Pos{} }
		})
		p.record_type_span_pos(id, type_span)
		ids << id
		p.record_formatter_param_end(id, p.prev_tok_end)
		if p.tok == .comma {
			p.next()
		}
		return ids
	}
	p.check_parameter_name_keyword(is_c_decl)
	name_positions << p.current_pos()
	names << p.expect_name_or_keyword()
	name_mutabilities << is_mut
	for p.tok == .comma {
		p.next()
		mut name_is_mut := is_mut
		if p.tok == .key_mut {
			name_is_mut = true
			p.next()
		}
		if p.tok_can_be_decl_name() {
			p.check_parameter_name_keyword(is_c_decl)
			name_positions << p.current_pos()
			names << p.expect_name_or_keyword()
			name_mutabilities << name_is_mut
		}
	}
	if p.tok == .key_mut {
		if !p.prefs.is_fmt {
			p.record_warning_span('use `mut f Foo` instead of `f mut Foo`', p.tok_pos, p.tok_end)
		}
		is_mut = true
		p.next()
	}
	type_start := p.span_start()
	mut typ := p.parse_type_name_bytes()
	type_span := p.last_type_span
	if typ.len > 0 && !is_c_decl && !p.prefs.is_fmt {
		for i, name in names {
			if name.len > 0 && name[0] >= `A` && name[0] <= `Z` {
				p.record_diagnostic_span('parameter name must not begin with upper case letter (`${name[0].ascii_str()}`)',
					name_positions[i].offset, name_positions[i].end)
			}
		}
	}
	if typ.starts_with('...') {
		if is_mut || is_shared || is_atomic {
			p.record_variadic_modifier_diagnostic(typ, p.prev_tok_end)
		}
		if p.tok == .comma && names.len > 0 && !p.prefs.is_fmt {
			p.record_diagnostic_span('cannot use ...(variadic) with non-final parameter ${names[0]}',
				name_positions[0].offset, name_positions[0].end)
		}
	}
	p.record_inline_sum_type_deprecation(type_start, p.prev_tok_end)
	// V has no default parameter values: `fn f(a int = 2)` is invalid.
	// Diagnose the `=` here instead of letting the params loop re-enter
	// parse_param_group on it, which shredded the rest of the signature
	// into phantom params (`2`, `b`, ...) and reported argument-count
	// errors at call sites far from the actual mistake.
	if p.tok == .assign {
		p.record_diagnostic_span('default parameter values are not supported', p.tok_pos,
			p.tok_end)
		p.seen_default_param_value = true
		p.next()
		if p.tok !in [.comma, .rpar, .eof] {
			p.expr(.lowest)
		}
	}
	param_group_end := p.prev_tok_end
	for i, name in names {
		param_is_mut := is_mut || (p.prefs.is_fmt && name_mutabilities[i])
		explicit_mut_ref := param_is_mut && typ.starts_with('&')
		mut_builtin_pointer := param_is_mut && typ in ['voidptr', 'byteptr', 'charptr']
		mut param_type := typ
		if param_is_mut && !param_type.starts_with('&') {
			param_type = '&' + param_type
		}
		if is_shared {
			param_type = 'shared ' + param_type
		}
		if is_atomic {
			param_type = 'atomic ' + param_type
		}
		id := p.add_node(flat.Node{
			kind:   .param
			op:     if explicit_mut_ref { .amp } else { .none }
			value:  name
			typ:    flat.source_type_id(param_type)
			is_mut: param_is_mut
			flags:  if mut_builtin_pointer { flat.node_flag_mut_builtin_pointer_param } else { 0 }
			pos:    name_positions[i]
		})
		p.record_type_span_pos(id, type_span)
		ids << id
		param_end := if i < names.len - 1 { name_positions[i].end } else { param_group_end }
		p.record_formatter_param_end(id, param_end)
	}
	if p.tok == .comma {
		p.next()
	} else if p.tok == .name {
		p.record_diagnostic_span('unexpected name `${p.lit}`, expecting `,`', p.tok_pos,
			p.tok_end)
	}
	return ids
}

fn (mut p Parser) record_formatter_param_end(id flat.NodeId, end int) {
	if p.prefs.is_fmt && end > 0 {
		p.a.formatter_node_ends[int(id)] = end
	}
}

fn (mut p Parser) record_formatter_param_list_end(id flat.NodeId, end int) {
	if p.prefs.is_fmt && end > 0 {
		p.a.formatter_param_list_end[int(id)] = end
	}
}

fn (mut p Parser) c_anon_param_starts_type() bool {
	if p.tok in [.amp, .and, .question, .not, .lsbr, .lpar, .key_fn, .key_atomic, .key_struct] {
		return true
	}
	if p.tok == .name {
		if p.lit == '&' {
			return true
		}
		pk := p.peek()
		if pk == .dot || pk == .rpar || pk == .eof {
			return true
		}
		if pk == .comma && (is_builtin_type(p.lit) || is_c_anon_simple_type_name(p.lit)) {
			return true
		}
	}
	return false
}

fn (mut p Parser) struct_field_name() string {
	if p.lit == '@' {
		p.record_diagnostic_span('invalid field name', p.tok_pos, p.tok_end)
	}
	return p.expect_name_or_keyword()
}

fn (mut p Parser) struct_decl() flat.NodeId {
	struct_start := p.tok_pos
	is_pub := p.pending_decl_pub
	p.pending_decl_pub = false
	is_union := p.tok == .key_union
	is_params := p.pending_params
	is_typedef := p.pending_typedef
	is_soa := p.pending_soa
	is_aligned := p.pending_has_aligned
	aligned := p.pending_aligned
	p.pending_params = false
	p.pending_typedef = false
	p.pending_soa = false
	p.pending_has_aligned = false
	p.pending_aligned = ''
	p.next() // skip 'struct' or 'union'
	name_start := p.tok_pos
	mut name := p.expect(.name)
	name_end := name_start + name.len
	if (name == 'C' || name == 'JS' || name == 'TS') && p.tok == .dot {
		for p.tok == .dot {
			p.next()
			name += '.' + p.expect_name_or_keyword()
		}
	}
	local_scope := p.current_local_type_scope()
	if local_scope.len > 0 && !name.contains('.') {
		name = p.declare_local_type_name(name, local_scope)
	}
	// generic params — skip
	mut is_generic := false
	mut generic_params := []string{}
	mut generic_constraints := []u32{}
	if p.tok == .lsbr {
		generic_params, generic_constraints = p.parse_generic_params()
		is_generic = generic_params.len > 0
	}
	// implements clause
	mut implements_types := []u32{}
	mut implements_spans := []token.Pos{}
	if p.tok == .name && p.lit == 'implements' {
		p.next()
		implements_types << p.parse_type_name()
		implements_spans << p.last_type_span
		for p.tok == .comma {
			p.next()
			implements_types << p.parse_type_name()
			implements_spans << p.last_type_span
		}
	}
	if p.tok == .semicolon && p.peek() == .lcbr {
		p.next()
	}
	// no body (C struct forward decl)
	if p.tok != .lcbr {
		if !name.starts_with('C.') && !name.starts_with('JS.') {
			kind := if is_union { 'union' } else { 'struct' }
			p.record_diagnostic_span('`${kind}` lacks body', name_start, name_end)
		}
		if p.tok == .semicolon {
			p.next()
		}
		struct_id := p.add_node(flat.Node{
			kind:    .struct_decl
			op:      if is_pub { .arrow } else { .none }
			value:   name
			typ:     flat.source_type_id(struct_decl_typ(is_union, is_generic, is_params, is_typedef, is_soa, is_aligned, aligned, implements_types))
			payload: flat.node_payload_with_constraint_ids(generic_params, named_constraints(generic_constraints))
			pos:     p.span_to(struct_start)
		})
		p.record_name_span_pos(struct_id, token.new_span(p.cur_file_id, name_start, name_end))
		for span in implements_spans {
			p.record_type_span_pos(struct_id, span)
		}
		return struct_id
	}
	p.check(.lcbr)
	previously_parsing_c_struct_fields := p.parsing_c_struct_fields
	p.parsing_c_struct_fields = name.starts_with('C.')
	mut ids := []flat.NodeId{}
	// Track the current `pub:`/`mut:` section and any leading attributes so each field's real
	// mutability/visibility/attrs are recorded on its `field_decl` node for `$for` reflection.
	mut sect_is_pub := false
	mut sect_is_mut := false
	mut sect_is_global := false
	mut sect_is_module := false
	mut pending_attrs := []string{}
	mut pending_attr_kinds := []int{}
	mut pending_attrs_start := -1
	mut has_c_embed := false
	mut embedding_allowed := true
	mut embedded_types := map[u32]bool{}
	mut embedded_names := map[string]u32{}
	for p.tok != .rcbr && p.tok != .eof {
		mut field_is_pub := sect_is_pub
		mut field_is_mut := sect_is_mut
		mut inline_access := false
		// A colon changes the section; an inline modifier applies to this field only.
		if p.tok == .key_pub && p.struct_access_is_modifier() {
			p.next()
			mut access_mut := false
			if p.tok == .key_mut && p.struct_access_is_modifier() {
				access_mut = true
				p.next()
			}
			if p.tok == .name && p.lit == 'module_mut' {
				access_mut = true
				p.next()
			}
			if p.tok == .colon {
				p.next()
				sect_is_pub = true
				sect_is_mut = access_mut
				sect_is_global = false
				sect_is_module = false
				embedding_allowed = false
				continue
			}
			field_is_pub = true
			field_is_mut = access_mut
			inline_access = true
		}
		if !inline_access && p.tok == .key_mut && p.struct_access_is_modifier() {
			p.next()
			if p.tok == .key_mut && p.peek() == .colon {
				p.record_diagnostic_span('duplicate `mut` in struct section', p.tok_pos, p.tok_end)
				p.next()
			}
			if p.tok == .colon {
				p.next()
				sect_is_pub = false
				sect_is_mut = true
				sect_is_global = false
				sect_is_module = false
				embedding_allowed = false
				continue
			}
			field_is_pub = false
			field_is_mut = true
			inline_access = true
		}
		if inline_access {
			pending_attrs << '__v_inline_field_access'
			pending_attr_kinds << 0
			embedding_allowed = false
			// Keep this declaration's access flags while consuming attributes after its modifier.
			for p.tok == .attribute {
				if pending_attrs_start < 0 {
					pending_attrs_start = p.tok_pos
				}
				parsed := p.parse_field_attrs_with_kinds()
				pending_attrs << parsed.attrs
				pending_attr_kinds << parsed.kinds
			}
		}
		if p.tok == .key_global {
			if p.peek() == .colon {
				p.next()
				p.next()
				sect_is_pub = true
				sect_is_mut = true
				sect_is_global = true
				sect_is_module = false
				embedding_allowed = false
				continue
			}
		}
		if p.tok == .key_module && p.peek() == .colon {
			p.next()
			p.next()
			sect_is_pub = false
			sect_is_mut = false
			sect_is_global = false
			sect_is_module = true
			embedding_allowed = false
			continue
		}
		if p.tok == .semicolon {
			p.next()
			continue
		}
		// comptime $if in struct fields
		if p.tok == .dollar {
			id := p.parse_comptime_if()
			if int(id) >= 0 {
				ids << id
			}
			continue
		}
		// leading attributes apply to the next field
		if p.tok == .attribute {
			if pending_attrs_start < 0 {
				pending_attrs_start = p.tok_pos
			}
			parsed := p.parse_field_attrs_with_kinds()
			pending_attrs << parsed.attrs
			pending_attr_kinds << parsed.kinds
			continue
		}
		if p.tok == .key_volatile {
			saved_s := p.s
			saved_tok := p.tok
			saved_lit := p.lit
			saved_tok_pos := p.tok_pos
			saved_peek_tok := p.peek_tok
			saved_peek_lit := p.peek_lit
			saved_peek_pos := p.peek_pos
			saved_peek_end := p.peek_end
			saved_has_peek := p.has_peek
			p.next()
			volatile_is_field_name := p.peek() in [.semicolon, .rcbr, .assign, .attribute]
			p.s = saved_s
			p.tok = saved_tok
			p.lit = saved_lit
			p.tok_pos = saved_tok_pos
			p.peek_tok = saved_peek_tok
			p.peek_lit = saved_peek_lit
			p.peek_pos = saved_peek_pos
			p.peek_end = saved_peek_end
			p.has_peek = saved_has_peek
			if !volatile_is_field_name {
				pending_attrs << '__v_volatile_field'
				pending_attr_kinds << 0
				p.next()
			}
		}
		// field: name type [= default] [@[attrs]]
		if p.tok == .name || p.tok.is_keyword() {
			field_start := p.span_start()
			field_name := p.struct_field_name()
			if p.tok == .dot {
				if name.starts_with('C.') {
					has_c_embed = true
				}
				p.next()
				second := p.expect_name_or_keyword()
				if !p.prefs.is_fmt && second.len > 0 && second[0] >= `a` && second[0] <= `z` {
					p.record_diagnostic_span('invalid field name', field_start, field_start + field_name.len)
				}
				full_type := '${field_name}.${second}'
				field_type := full_type + p.parse_type_generic_suffix()
				// `mod.Type = mod.Type{...}`: an imported embed with a default value.
				mut children_start := 0
				mut children_count := 0
				if p.tok == .assign {
					p.next()
					children_start = p.add_child(p.expr_with_context(.lowest, true))
					children_count = 1
				}
				fid := p.add_node(flat.Node{
					kind:           .field_decl
					value:          field_type
					typ:            flat.source_type_id(field_type)
					children_start: children_start
					children_count: flat.child_count(children_count)
					pos:            p.span_to(field_start)
				})
				p.validate_struct_embed(flat.source_type_id(field_type), field_start, p.prev_tok_end, embedding_allowed,
					pending_attrs_start, mut embedded_types, mut embedded_names)
				p.apply_field_meta(fid, field_is_mut, field_is_pub, sect_is_global && !inline_access, sect_is_module && !inline_access, pending_attrs, true)
				pending_attrs = []string{}
				pending_attr_kinds = []int{}
				pending_attrs_start = -1
				ids << fid
				if p.tok == .semicolon {
					p.next()
				}
				continue
			}
			// `Size [json: size]` is the legacy embed attribute form, but a capitalized field
			// name followed by a fixed array type (`Data4 [8]u8`) is a regular field.
			if !p.parsing_c_struct_fields && p.tok == .lsbr && p.tok_pos > p.prev_tok_end
				&& field_name.len > 0
				&& field_name[0] >= `A` && field_name[0] <= `Z` && p.peek() != .rsbr
				&& !p.current_lbr_starts_fixed_array_type() {
				attr_start := p.tok_pos
				mut embed_attrs := pending_attrs.clone()
				embed_attrs << p.parse_field_attrs()
				embedded_type := p.resolve_local_type_name(field_name)
				fid := p.add_node(flat.Node{
					kind:  .field_decl
					value: embedded_type
					typ:   flat.source_type_id(embedded_type)
					pos:   p.span_to(field_start)
				})
				p.validate_struct_embed(flat.source_type_id(embedded_type), field_start, p.prev_tok_end,
					embedding_allowed, if pending_attrs_start >= 0 {
						pending_attrs_start
					} else {
						attr_start
					},
					mut embedded_types, mut embedded_names)
				p.apply_field_meta(fid, field_is_mut, field_is_pub, sect_is_global && !inline_access, sect_is_module && !inline_access,
					embed_attrs, true)
				pending_attrs = []string{}
				pending_attr_kinds = []int{}
				pending_attrs_start = -1
				ids << fid
				if p.tok == .semicolon {
					p.next()
				}
				continue
			}
			if !p.parsing_c_struct_fields && p.tok == .lsbr && field_name.len > 0
				&& field_name[0] >= `A` && field_name[0] <= `Z` {
				saved_s := p.s
				saved_tok := p.tok
				saved_lit := p.lit
				saved_tok_pos := p.tok_pos
				saved_peek_tok := p.peek_tok
				saved_peek_lit := p.peek_lit
				saved_peek_pos := p.peek_pos
				saved_has_peek := p.has_peek
				suffix := p.parse_type_generic_suffix()
				if suffix.len > 0 && (p.tok == .semicolon || p.tok == .rcbr) {
					if name.starts_with('C.') {
						has_c_embed = true
					}
					embedded_type := p.resolve_local_type_name(field_name + suffix)
					fid := p.a.add_node(flat.Node{
						kind:  .field_decl
						value: embedded_type
						typ:   flat.source_type_id(embedded_type)
						pos:   p.span_to(field_start)
					})
					p.validate_struct_embed(flat.source_type_id(embedded_type), field_start, p.prev_tok_end,
						embedding_allowed, pending_attrs_start, mut embedded_types, mut embedded_names)
					p.apply_field_meta(fid, field_is_mut, field_is_pub, sect_is_global && !inline_access, sect_is_module && !inline_access, pending_attrs, true)
					pending_attrs = []string{}
					pending_attr_kinds = []int{}
					pending_attrs_start = -1
					ids << fid
					if p.tok == .semicolon {
						p.next()
					}
					continue
				}
				p.s = saved_s
				p.tok = saved_tok
				p.lit = saved_lit
				p.tok_pos = saved_tok_pos
				p.peek_tok = saved_peek_tok
				p.peek_lit = saved_peek_lit
				p.peek_pos = saved_peek_pos
				p.has_peek = saved_has_peek
			}
			// embedded struct (type on its own line, followed by semicolon)
			if p.tok == .semicolon || p.tok == .rcbr {
				if name.starts_with('C.') {
					has_c_embed = true
				}
				embedded_type := p.resolve_local_type_name(field_name)
				fid := p.add_node(flat.Node{
					kind:  .field_decl
					value: embedded_type
					typ:   flat.source_type_id(embedded_type)
					pos:   p.span_to(field_start)
				})
				p.validate_struct_embed(flat.source_type_id(embedded_type), field_start, p.prev_tok_end, embedding_allowed,
					pending_attrs_start, mut embedded_types, mut embedded_names)
				p.apply_field_meta(fid, field_is_mut, field_is_pub, sect_is_global && !inline_access, sect_is_module && !inline_access, pending_attrs, true)
				pending_attrs = []string{}
				pending_attr_kinds = []int{}
				pending_attrs_start = -1
				ids << fid
				if p.tok == .semicolon {
					p.next()
				}
				continue
			}
			// grouped fields: x, y int
			if p.tok == .comma {
				// Each name keeps its own start, as in `parse_anonymous_aggregate_type`.
				mut names := []string{}
				mut name_starts := []int{}
				names << field_name
				name_starts << field_start
				for p.tok == .comma {
					p.next()
					name_starts << p.span_start()
					names << p.struct_field_name()
				}
				field_type_id := p.parse_struct_field_type()
				field_type_span := p.last_type_span
				mut group_attrs := pending_attrs.clone()
				mut group_attr_kinds := pending_attr_kinds.clone()
				pending_attrs = []string{}
				pending_attr_kinds = []int{}
				pending_attrs_start = -1
				if p.tok == .attribute || p.tok == .lsbr {
					parsed := p.parse_field_attrs_with_kinds()
					group_attrs << parsed.attrs
					group_attr_kinds << parsed.kinds
				}
				for index, n in names {
					fid := p.add_node(flat.Node{
						kind:  .field_decl
						value: n
						typ:   field_type_id
						pos:   p.span_to(name_starts[index])
					})
					p.record_type_span_pos(fid, field_type_span)
					p.apply_field_meta_with_kinds(fid, field_is_mut, field_is_pub, sect_is_global && !inline_access,
						sect_is_module && !inline_access, group_attrs, group_attr_kinds, false)
					ids << fid
				}
				if p.tok == .semicolon {
					p.next()
				}
				embedding_allowed = false
				continue
			}
			// For embedded structs followed by access modifier or another field,
			// check if the next token could be a type
			field_type_id := p.parse_struct_field_type()
			field_type_span := p.last_type_span
			mut fattrs := pending_attrs.clone()
			mut fattr_kinds := pending_attr_kinds.clone()
			pending_attrs = []string{}
			pending_attr_kinds = []int{}
			pending_attrs_start = -1
			mut has_attrs_before_default := false
			if p.tok == .attribute || p.tok == .lsbr {
				parsed := p.parse_field_attrs_with_kinds()
				fattrs << parsed.attrs
				fattr_kinds << parsed.kinds
				has_attrs_before_default = true
			}
			mut default_id := flat.empty_node
			// default value
			if p.tok == .assign {
				if has_attrs_before_default {
					p.record_diagnostic_span('expecting type declaration', p.tok_pos, p.tok_end)
				}
				p.next()
				default_id = p.expr_with_context(.lowest, true)
			}
			mut children_start := 0
			mut children_count := 0
			if int(default_id) >= 0 {
				children_start = p.add_child(default_id)
				children_count = 1
			}
			// trailing field attributes
			if p.tok == .attribute || p.tok == .lsbr {
				parsed := p.parse_field_attrs_with_kinds()
				fattrs << parsed.attrs
				fattr_kinds << parsed.kinds
			}
			fid := p.add_node(flat.Node{
				kind:           .field_decl
				value:          field_name
				typ:            field_type_id
				children_start: children_start
				children_count: flat.child_count(children_count)
				pos:            p.span_to(field_start)
			})
			p.record_type_span_pos(fid, field_type_span)
			p.apply_field_meta_with_kinds(fid, field_is_mut, field_is_pub, sect_is_global && !inline_access,
				sect_is_module && !inline_access, fattrs, fattr_kinds, false)
			ids << fid
			if p.tok == .semicolon {
				p.next()
			}
			embedding_allowed = false
		} else {
			if p.tok in [.plus, .minus, .mul, .div, .mod, .power] {
				p.record_diagnostic_span('unexpected operator `${p.tok.str()}` in struct field declaration',
					p.tok_pos, p.tok_end)
			}
			p.next()
		}
	}
	if has_c_embed {
		p.record_diagnostic('expecting type declaration', p.tok_pos)
	}
	p.check(.rcbr)
	p.parsing_c_struct_fields = previously_parsing_c_struct_fields
	p.pending_params = false
	if p.tok == .name && p.lit in ['invariant', 'static_predicate', 'dynamic_predicate'] {
		predicate := p.lit
		start_inv := p.tok_pos
		p.next()
		expression := p.expr(.lowest)
		mut names := map[string]bool{}
		for fid in ids { names[p.a.node(fid).value] = true }
		p.validate_fn_contract_expr(expression, names, map[string]bool{}, false, 'void')
		ids << p.add_node(flat.Node{ kind: .fn_contract, value: 'invariant', typ: flat.source_type_id(predicate), children_start: p.add_child(expression), children_count: 1, pos: p.span_to(start_inv) })
		p.module_features |= invariant_feature
	}

	start := p.add_children(ids)
	struct_id := p.add_node(flat.Node{
		kind:           .struct_decl
		op:             if is_pub { .arrow } else { .none }
		value:          name
		typ:            flat.source_type_id(struct_decl_typ(is_union, is_generic, is_params, is_typedef, is_soa, is_aligned, aligned, implements_types))
		payload:        flat.node_payload_with_constraint_ids(generic_params, named_constraints(generic_constraints))
		pos:            p.span_to(struct_start)
		children_start: start
		children_count: flat.child_count(ids.len)
	})
	p.record_name_span_pos(struct_id, token.new_span(p.cur_file_id, name_start, name_end))
	for span in implements_spans {
		p.record_type_span_pos(struct_id, span)
	}
	return struct_id
}

// struct_access_is_modifier distinguishes inline access from fields named `pub` or `mut`.
fn (p &Parser) struct_access_is_modifier() bool {
	mut lookahead := p.s
	next := if p.has_peek { p.peek_tok } else { lookahead.scan() }
	next_lit := if p.has_peek { p.peek_lit } else { lookahead.lit }
	if next in [.colon, .key_mut, .attribute] {
		return true
	}
	if next != .name && !next.is_keyword() {
		return false
	}
	after := lookahead.scan()
	after_lit := lookahead.lit
	if after == .name && after_lit == next_lit {
		// `mut thread thread` names the field `thread`, like `mut i64 i64`,
		// rather than a field named `mut` of the composite type `thread thread`.
		return true
	}
	if interface_param_token_continues_type(next, next_lit, after) || after == .dot {
		return false
	}
	if after == .lsbr {
		// `pub Box[int]` names the field `pub`; `pub items []int` modifies `items`.
		mut depth := 1
		for depth > 0 {
			tok := lookahead.scan()
			if tok == .eof {
				return false
			}
			if tok == .lsbr {
				depth++
			} else if tok == .rsbr {
				depth--
			}
		}
		return token_can_start_type_name(lookahead.scan())
	}
	return after !in [.semicolon, .rcbr, .assign, .attribute, .eof]
}

fn struct_decl_typ(is_union bool, is_generic bool, is_params bool, is_typedef bool, is_soa bool, is_aligned bool, aligned string, implements_types []u32) string {
	mut parts := []string{}
	if is_union {
		parts << 'union'
	}
	if is_generic {
		parts << 'generic'
	}
	if is_params {
		parts << 'params'
	}
	if is_typedef {
		parts << 'typedef'
	}
	if is_soa {
		parts << 'soa'
	}
	if is_aligned {
		if aligned.len > 0 {
			parts << 'aligned=' + aligned
		} else {
			parts << 'aligned'
		}
	}
	if implements_types.len > 0 {
		parts << 'implements=' + implements_types.map(flat.source_type_name(it)).join('|')
	}
	return parts.join(',')
}

fn (mut p Parser) global_decl() flat.NodeId {
	is_pub := p.pending_decl_pub
	p.pending_decl_pub = false
	global_start := p.span_start()
	p.next() // skip '__global'
	is_grouped := p.tok == .lpar
	if is_grouped {
		p.next()
	}
	header_pos := p.span_to(global_start)
	mut ids := []flat.NodeId{}
	for {
		if p.tok == .eof {
			// An unterminated `__global (` used to spin here forever: `p.next()` cannot
			// advance past eof, and the grouped form never breaks on its own.
			if is_grouped {
				p.record_diagnostic('unexpected eof, expecting `)`', p.s.src.len)
			}
			break
		}
		if p.tok == .semicolon {
			p.next()
			if !is_grouped {
				break
			}
			if p.tok == .rpar {
				p.next()
				if p.tok == .semicolon {
					p.next()
				}
				break
			}
			continue
		}
		mut field_is_pub := is_pub
		if p.tok == .key_pub {
			field_is_pub = true
			p.next()
		}
		if p.tok == .key_mut {
			p.next()
		}
		mut is_const := false
		if p.tok == .key_const {
			is_const = true
			p.next()
		}
		// `volatile x = ...` is a qualifier on the global, not its name. Without
		// this the name below ate `volatile`, the real name became the type, and
		// every use of the global reported an undefined identifier.
		mut is_volatile := false
		if p.tok == .key_volatile {
			is_volatile = true
			p.next()
		}
		if p.tok == .name || p.tok.is_keyword() {
			field_start := p.span_start()
			gname := p.expect_name_or_keyword()
			p.global_names[gname] = true
			if is_builtin_type(gname) && !p.prefs.is_fmt {
				p.record_diagnostic_span('invalid use of reserved type `${gname}` as a global name',
					field_start, field_start + gname.len)
			}
			// handle qualified names: C.errno
			mut full_name := gname
			for p.tok == .dot {
				p.next()
				full_name += '.' + p.expect_name_or_keyword()
			}
			mut gtype := u32(0)
			mut val_id := flat.empty_node
			mut gtype_span := token.Pos{}
			if p.tok != .assign {
				gtype = p.parse_type_name()
				gtype_span = p.last_type_span
				if gtype == 0 {
					p.record_diagnostic_span('expecting type declaration', p.tok_pos, p.tok_end)
				}
			}
			if p.tok == .assign {
				// global with initializer: __global name = expr, or __global name Type = expr
				p.next()
				was_in_const_value := p.in_const_value
				p.in_const_value = true
				val_id = p.expr(.lowest)
				p.in_const_value = was_in_const_value
			}
			mut qualifiers := []string{}
			if is_const {
				qualifiers << 'const'
			}
			if is_volatile {
				qualifiers << 'volatile'
			}
			if int(val_id) >= 0 {
				vstart := p.add_child(val_id)
				gid := p.add_node(flat.Node{
					kind:           .field_decl
					value:          full_name
					typ:            gtype
					op:             if field_is_pub { .arrow } else { .none }
					payload:        flat.node_payload(qualifiers)
					children_start: vstart
					children_count: 1
					pos:            p.span_to(field_start)
				})
				p.record_type_span_pos(gid, gtype_span)
				ids << gid
			} else {
				gid := p.add_node(flat.Node{
					kind:    .field_decl
					value:   full_name
					typ:     gtype
					op:      if field_is_pub { .arrow } else { .none }
					payload: flat.node_payload(qualifiers)
					pos:     p.span_to(field_start)
				})
				p.record_type_span_pos(gid, gtype_span)
				ids << gid
			}
			if p.tok == .semicolon {
				p.next()
			}
			if !is_grouped {
				break
			}
			if is_grouped && p.tok == .rpar {
				p.next()
				if p.tok == .semicolon {
					p.next()
				}
				break
			}
		} else if p.tok == .rpar {
			p.next()
			if p.tok == .semicolon {
				p.next()
			}
			break
		} else {
			p.next()
			if !is_grouped {
				break
			}
		}
	}
	start := p.add_children(ids)
	return p.add_node(flat.Node{
		kind:           .global_decl
		value:          if p.prefs.is_fmt && !is_grouped { 'ungrouped' } else { '' }
		op:             if is_pub { .arrow } else { .none }
		children_start: start
		children_count: flat.child_count(ids.len)
		pos:            if p.prefs.is_fmt { p.span_to(global_start) } else { header_pos }
	})
}

fn (mut p Parser) const_decl() flat.NodeId {
	is_pub := p.pending_decl_pub
	p.pending_decl_pub = false
	const_start := p.span_start()
	p.next() // skip 'const'
	is_grouped := p.tok == .lpar
	if is_grouped {
		p.next()
	}
	mut ids := []flat.NodeId{}
	for {
		if p.tok == .eof {
			// An unterminated `const (` used to spin here forever: `p.next()` cannot
			// advance past eof, and the grouped form never breaks on its own.
			if is_grouped {
				// The wording and the acute quotes match the existing fixtures.
				p.record_diagnostic('unexpected eof, expecting ´)´', p.s.src.len)
			} else if ids.len == 0 {
				p.record_diagnostic('unexpected eof, expecting name', p.s.src.len)
			}
			break
		}
		if p.tok == .semicolon {
			p.next()
			if !is_grouped {
				break
			}
			if p.tok == .rpar {
				p.next()
				if p.tok == .semicolon {
					p.next()
				}
				break
			}
			continue
		}
		if p.tok == .name {
			field_start := p.span_start()
			cname := p.expect_name()
			mut full_name := cname
			// C.NAME
			if full_name == 'C' && p.tok == .dot {
				p.next()
				full_name = 'C.' + p.expect_name_or_keyword()
			} else if p.tok == .dot && is_plain_capitalized_ident(cname) {
				full_name = p.type_constant_name(cname)
			}
			if p.tok == .comma {
				p.record_diagnostic_span('const declaration do not support multiple assign yet',
					p.tok_pos, p.tok_end)
				for p.tok !in [.semicolon, .eof] {
					p.next()
				}
				ids << p.add_node(flat.Node{
					kind:  .const_field
					value: full_name
					pos:   p.span_to(field_start)
				})
				if p.tok == .semicolon {
					p.next()
				}
				continue
			}
			if p.tok == .assign || (p.prefs.is_fmt && p.tok == .decl_assign) {
				p.next()
				val_id := if p.tok == .eof {
					p.record_diagnostic('unexpected eof, expecting an expression', p.s.src.len)
					p.add(flat.NodeKind.empty)
				} else {
					was_in_const_value := p.in_const_value
					p.in_const_value = true
					val_id := p.expr(.lowest)
					p.in_const_value = was_in_const_value
					val_id
				}
				p.comptime_string_consts[comptime_const_value_key(p.cur_module, full_name)] = true
				if value := p.comptime_node_value(val_id) {
					p.comptime_const_values[comptime_const_value_key(p.cur_module, full_name)] = value
				}
				vstart := p.add_child(val_id)
				ids << p.add_node(flat.Node{
					kind:           .const_field
					value:          full_name
					children_start: vstart
					children_count: 1
					pos:            p.span_to(field_start)
				})
			} else {
				// const with type only (header files)
				ctype := p.parse_type_name()
				ctype_span := p.last_type_span
				if ctype == 0 {
					display_name := flat.display_type_constants(full_name)
					p.record_diagnostic_span('expected a value or type for constant `${display_name}`',
						field_start, field_start + display_name.len)
				}
				cid := p.add_node(flat.Node{
					kind:  .const_field
					value: full_name
					typ:   ctype
					pos:   p.span_to(field_start)
				})
				p.record_type_span_pos(cid, ctype_span)
				ids << cid
			}
			if p.tok == .semicolon {
				p.next()
			}
			if !is_grouped {
				break
			}
			if is_grouped && p.tok == .rpar {
				p.next()
				if p.tok == .semicolon {
					p.next()
				}
				break
			}
		} else if p.tok == .rpar {
			p.next()
			if p.tok == .semicolon {
				p.next()
			}
			break
		} else {
			// Keywords cannot name consts (a const named `in` could never be
			// referenced in an expression), so diagnose them instead of letting
			// `const (x = 2 / in = 3)` silently emit a garbage field.
			if p.tok.is_keyword() {
				p.record_diagnostic_span('unexpected keyword `${p.tok.str()}`, expecting name',
					p.tok_pos, p.tok_end)
			}
			p.next()
			if !is_grouped {
				break
			}
		}
	}
	start := p.add_children(ids)
	return p.add_node(flat.Node{
		kind:           .const_decl
		op:             if is_pub { .arrow } else { .none }
		children_start: start
		children_count: flat.child_count(ids.len)
		pos:            p.span_to(const_start)
	})
}

fn (mut p Parser) enum_decl() flat.NodeId {
	is_pub := p.pending_decl_pub
	p.pending_decl_pub = false
	p.next() // skip 'enum'
	name_pos := p.current_pos()
	name := p.expect(.name)
	mut enum_base_type := u32(0)
	mut enum_base_span := token.Pos{}
	// `as` type
	if p.tok == .key_as {
		p.next()
		enum_base_type = p.parse_type_name()
		enum_base_span = p.last_type_span
	}
	p.check(.lcbr)
	ids := p.enum_decl_fields()
	p.check(.rcbr)
	enum_end := p.prev_tok_end
	start := p.add_children(ids)
	mut typ := ''
	if p.pending_flag {
		typ = 'flag'
		p.pending_flag = false
	}
	mut enum_node := flat.Node{
		kind:           .enum_decl
		op:             if is_pub { .arrow } else { .none }
		value:          name
		typ:            flat.source_type_id(typ)
		pos:            name_pos
		children_start: start
		children_count: flat.child_count(ids.len)
	}
	// The backing source type is numeric; generic metadata carries only attribute markers.
	enum_node.payload = flat.node_payload_with_type_metadata(if p.pending_json_as_number {
		['json_as_number']
	} else {
		[]string{}
	}, enum_base_type, []u32{})
	p.pending_json_as_number = false
	id := p.add_node(enum_node)
	p.record_type_span_pos(id, enum_base_span)
	if p.prefs.is_fmt {
		p.a.formatter_node_ends[int(id)] = enum_end
	}
	return id
}

fn (mut p Parser) enum_decl_fields() []flat.NodeId {
	mut ids := []flat.NodeId{}
	mut pending_attrs := []string{}
	mut pending_attr_kinds := []int{}
	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		if p.tok == .dollar && p.peek() == .key_if {
			if p.prefs.preserve_comptime_conditionals {
				ids << p.formatter_enum_comptime_if()
			} else {
				ids << p.enabled_enum_comptime_fields()
			}
			continue
		}
		// Leading attributes apply to the next enum field.
		if p.tok == .attribute || p.tok == .lsbr {
			parsed := p.parse_field_attrs_with_kinds()
			pending_attrs << parsed.attrs
			pending_attr_kinds << parsed.kinds
			continue
		}
		if p.tok == .number {
			p.record_diagnostic_span('invalid enum field name', p.tok_pos, p.tok_end)
			p.next()
			continue
		}
		field_pos := p.current_pos()
		field_name := p.expect_name_or_keyword()
		mut attrs := pending_attrs.clone()
		mut attr_kinds := pending_attr_kinds.clone()
		pending_attrs = []string{}
		pending_attr_kinds = []int{}
		mut children_start := 0
		mut children_count := flat.child_count(0)
		if p.tok == .assign {
			p.next()
			p.in_enum_field_value++
			val_id := p.expr(.lowest)
			p.in_enum_field_value--
			children_start = p.add_child(val_id)
			children_count = 1
		}
		if p.tok == .attribute || p.tok == .lsbr {
			parsed := p.parse_field_attrs_with_kinds()
			attrs << parsed.attrs
			attr_kinds << parsed.kinds
		}
		mut field := flat.Node{
			kind:           .enum_field
			value:          field_name
			pos:            field_pos
			children_start: children_start
			children_count: children_count
		}
		if attrs.len > 0 {
			field.payload = flat.node_payload_with_attribute_kinds(attrs, p.field_attribute_kinds_id(attrs,
				attr_kinds))
		}
		ids << p.add_node(field)
		if p.tok == .semicolon {
			p.next()
		}
	}
	return ids
}

fn (mut p Parser) enum_field_block() (flat.NodeId, []flat.NodeId) {
	block_start := p.span_start()
	p.check(.lcbr)
	ids := p.enum_decl_fields()
	p.check(.rcbr)
	start := p.add_children(ids)
	return p.add_node(flat.Node{
		kind:           .block
		children_start: start
		children_count: flat.child_count(ids.len)
		pos:            p.span_to(block_start)
	}), ids
}

fn (mut p Parser) formatter_enum_comptime_if() flat.NodeId {
	start := p.span_start()
	p.next() // skip $
	p.next() // skip if
	_ = p.parse_comptime_cond()
	p.enum_field_block()
	if p.tok == .semicolon && p.peek() == .dollar {
		p.next()
	}
	if p.tok == .dollar && p.peek() == .key_else {
		p.next()
		p.next()
		if p.tok == .dollar {
			p.formatter_enum_comptime_if()
		} else {
			p.enum_field_block()
		}
	}
	id := p.add_node(flat.Node{
		kind: .comptime_if
		pos:  p.span_to(start)
	})
	if start >= 0 && p.prev_tok_end > start && p.prev_tok_end <= p.s.src.len {
		p.a.formatter_sources[int(id)] = p.s.src[start..p.prev_tok_end].clone()
	}
	return id
}

fn (mut p Parser) enabled_enum_comptime_fields() []flat.NodeId {
	p.next() // skip $
	p.next() // skip if
	cond := p.resolve_comptime_const_values(p.resolve_comptime_at_values(p.parse_comptime_cond()))
	if p.eval_comptime_cond(cond) {
		_, fields := p.enum_field_block()
		p.skip_comptime_else()
		return fields
	}
	p.skip_comptime_block()
	if p.tok == .semicolon && p.peek() == .dollar {
		p.next()
	}
	if p.tok != .dollar || p.peek() != .key_else {
		return []flat.NodeId{}
	}
	p.next()
	p.next()
	if p.tok == .dollar {
		return p.enabled_enum_comptime_fields()
	}
	_, fields := p.enum_field_block()
	return fields
}

fn (mut p Parser) type_decl() flat.NodeId {
	decl_start := p.span_start()
	is_pub := p.pending_decl_pub
	p.pending_decl_pub = false
	p.next() // skip 'type'
	// C., JS. or TS. prefix
	mut language_prefix := ''
	if p.tok == .name && (p.lit == 'C' || p.lit == 'JS' || p.lit == 'TS') {
		language_prefix = p.lit + '.'
		p.next()
		if p.tok == .dot {
			p.next()
		}
	}
	name_pos := p.current_pos()
	name := language_prefix + p.expect_name()
	// generic params
	mut generic_params := []string{}
	mut generic_constraints := []u32{}
	if p.tok == .lsbr {
		generic_params, generic_constraints = p.parse_generic_params()
	}
	if p.tok == .assign {
		p.next()
	} else {
		unexpected := if p.tok == .name { 'name `${p.lit}`' } else { 'token `${p.tok.str()}`' }
		p.record_diagnostic_span('unexpected ${unexpected}, expecting `=`', p.tok_pos, p.tok_end)
	}
	type_start := p.span_start()
	distinct := p.tok == .name && p.lit == 'distinct' && p.peek() == .name
	if distinct {
		p.next()
	}
	first_type_id := p.parse_type_name()
	first_type_span := p.last_type_span
	is_sum_type := p.tok == .pipe || (p.tok == .semicolon && p.peek_is(token.Token.pipe))
	if distinct && (is_sum_type || p.tok in [.lpar, .key_in] || generic_params.len != 0
		|| flat.source_type_name(first_type_id) !in ['int', 'i8', 'i16', 'i32', 'i64', 'isize',
			'u8', 'u16', 'u32', 'u64', 'usize', 'f32', 'f64']) {
		p.record_diagnostic_span('distinct types require a builtin numeric base', type_start, p.prev_tok_end)
	}
	if !p.prefs.is_fmt && flat.source_type_shape(first_type_id).has(.function_compact) && !is_sum_type {
		first_type_syntax := flat.source_type_syntax(first_type_id)
		if first_type_syntax.parser_fn_decl_valid() {
			name_id := flat.source_type_id(name)
			if flat.source_type_contains_word(first_type_syntax.parser_fn_decl_params(), name_id) {
				pos := p.s.src.index_after(name, type_start) or { type_start }
				p.record_diagnostic_span('`${name}` cannot be a parameter as it references the fntype',
					pos, pos + name.len)
			} else if flat.source_type_contains_word(first_type_syntax.parser_fn_decl_result(), name_id) {
				pos := p.s.src.index_after(name, type_start) or { type_start }
				p.record_diagnostic_span('`${name}` cannot be a return type as it references the fntype',
					pos, pos + name.len)
			} else if generic_params.len == 0 && first_type_syntax.generic_mentions().len > 0 {
				p.record_diagnostic_span('`${name}` type is generic fntype, must specify the generic type names, e.g. ${name}[T]',
					name_pos.offset, name_pos.end)
			}
		}
	}
	// check for sum type: type T = A | B | C
	// skip auto-semicolon before pipe
	if is_sum_type || p.tok == .lpar {
		if !p.prefs.is_fmt && language_prefix.len == 0 && name.len == 1 && name[0] >= `A`
			&& name[0] <= `Z` {
			p.record_diagnostic_span('single letter capital names are reserved for generic template types',
				name_pos.offset, name_pos.end)
		}
		mut parsed := []ParsedSumVariant{}
		parsed << p.parse_sum_type_variant(first_type_id, type_start)
		for p.tok == .pipe || (p.tok == .semicolon && p.peek_is(token.Token.pipe)) {
			if p.tok == .semicolon {
				p.next()
			}
			p.next() // skip |
			variant_start := p.span_start()
			variant_type := p.parse_type_name()
			parsed << p.parse_sum_type_variant(variant_type, variant_start)
		}
		if p.tok == .semicolon {
			p.next()
		}
		if parsed.any(it.is_named) {
			return p.named_sum_type_decl(name, is_pub, language_prefix, generic_params,
				generic_constraints, parsed, type_start, name_pos)
		}
		mut variants := []flat.NodeId{}
		for variant in parsed {
			if !p.prefs.is_fmt && variant.text == flat.source_type_none {
				p.record_diagnostic_span('named sum type cannot have none as its variant',
					variant.start, variant.end)
			}
			variants << p.add_node(flat.Node{
				kind:         .ident
				source_value: variant.text
				pos:          token.new_span(p.cur_file_id, variant.start, variant.end)
			})
		}
		start := p.add_children(variants)
		sum_id := p.add_node(flat.Node{
			kind:           .type_decl
			op:             if is_pub { .arrow } else { .none }
			value:          name
			payload:        flat.node_payload_with_constraint_ids(generic_params, named_constraints(generic_constraints))
			children_start: start
			children_count: flat.child_count(variants.len)
			pos:            p.span_to(type_start)
		})
		p.record_name_span_pos(sum_id, token.new_span(p.cur_file_id, int(name_pos.offset), int(name_pos.end)))
		return sum_id
	}
	if !p.prefs.is_fmt && language_prefix.len == 0 && first_type_id == flat.source_type_id(name)
		&& !p.has_prior_type_declaration(name) {
		p.record_diagnostic_span('a type alias can not refer to itself: ${name}', decl_start,
			p.prev_tok_end)
	}
	if p.tok == .semicolon {
		p.next()
	}
	// type alias
	mut alias_payload := flat.node_payload_with_constraint_ids(generic_params, named_constraints(generic_constraints))
	if p.tok == .key_in {
		if flat.source_type_name(first_type_id) != 'int' || generic_params.len != 0 {
			p.record_diagnostic_span('range subtypes require a non-generic int alias', type_start, p.tok_end)
		}
		p.next()
		low := p.range_bound()
		p.expect(.dotdot)
		high := p.range_bound()
		alias_payload = flat.integer_range_payload('${low}..${high}')
		p.module_features |= range_feature
	}
	alias_id := p.add_node(flat.Node{
		kind:    .type_decl
		op:      if is_pub { .arrow } else { .none }
		value:   name
		typ:     first_type_id
		payload: alias_payload
		flags:   if distinct { flat.node_flag_distinct } else { u8(0) }
		pos:     p.span_to(type_start)
	})
	p.record_type_span_pos(alias_id, first_type_span)
	p.record_name_span_pos(alias_id, token.new_span(p.cur_file_id, int(name_pos.offset), int(name_pos.end)))
	return alias_id
}

// is_generated_type_name reports whether `name`, which does not start with a capital
// letter, is a type declared in the current `@[generated]` module. Generated code may
// use any identifier as a type name, so there the capital-letter heuristic that tells
// `Type{...}` and `Type(x)` apart from `expr {` and calls needs the declared names.
fn (mut p Parser) is_generated_type_name(name string) bool {
	return p.is_generated && p.is_lowercase_type_name(name)
}

fn (mut p Parser) is_generated_type_id(name u32) bool {
	return p.is_generated && p.is_lowercase_type_id(name)
}

// lowercase_type_name_starts_struct_init reports whether `name{` is a struct literal
// of a type declared without a leading capital letter. Outside `@[generated]` modules
// such a declaration is invalid, but parsing the literal lets the checker report the
// declaration's name instead of `expression evaluated but not used` at the `{`. There
// only the earlier declarations of the same file count: indexing the other files of
// the module would cost every ordinary build a rescan of its sources.
fn (mut p Parser) lowercase_type_name_starts_struct_init(name string) bool {
	if p.is_generated {
		return p.is_lowercase_type_name(name)
	}
	if p.cur_module == 'builtin' || !p.may_be_lowercase_type_name(name) {
		return false
	}
	if p.prefs.is_fmt {
		p.scan_formatter_type_declarations()
		return p.translated_sizeof_has_type(name)
	}
	return p.resolve_local_type_name(name) != name || p.file_declares_type_name(name)
}

// scan_formatter_type_declarations indexes the current file regardless of declaration
// order or conditional compilation. Formatting must preserve inactive branches too.
fn (mut p Parser) scan_formatter_type_declarations() {
	key := p.translated_sizeof_declaration_key('\x01formatter_types')
	if p.translated_sizeof_scanned_modules[key] {
		return
	}
	p.translated_sizeof_scanned_modules[key] = true
	mut scan := scanner.new_scanner(p.prefs, .skip_interpolation)
	scan.init(p.s.current_file(), p.s.src)
	mut previous := token.Token.eof
	mut expects_type_name := false
	for {
		kind := scan.scan()
		if kind == .eof {
			break
		}
		if kind == .name && expects_type_name {
			p.translated_sizeof_type_names[p.translated_sizeof_type_key(flat.source_type_id(scan.lit))] = true
		}
		// Dotted member names and assembly directives such as `.type` are not declarations.
		expects_type_name = kind in [.key_struct, .key_type, .key_enum, .key_interface, .key_union]
			&& previous != .dot
		previous = kind
	}
}

// may_be_lowercase_type_name reports whether `name`, which does not start with a capital
// letter, can name a type of the current module rather than a value.
fn (p &Parser) may_be_lowercase_type_name(name string) bool {
	return name.len > 0 && !(name[0] >= `A` && name[0] <= `Z`) && !name.contains('.')
		&& !is_builtin_type(name) && !p.is_local_binding(name)
}

// file_declares_type_name reports whether a type named `name` is declared earlier in
// the current file. It indexes the nodes added since its previous call.
fn (mut p Parser) file_declares_type_name(name string) bool {
	if p.file_type_names_indexed > p.a.nodes.len {
		p.file_type_names_indexed = p.a.nodes.len
	}
	for p.file_type_names_indexed < p.a.nodes.len {
		node := p.a.nodes[p.file_type_names_indexed]
		p.file_type_names_indexed++
		if node.pos.id == p.cur_file_id
			&& node.kind in [.struct_decl, .type_decl, .interface_decl, .enum_decl] {
			p.file_type_names[flat.source_type_id(node.value)] = true
		}
	}
	name_id := flat.source_type_existing_id(name) or { return false }
	return p.file_type_names[name_id]
}

// is_lowercase_type_name reports whether `name`, which does not start with a capital
// letter, is a type declared in the current module.
fn (mut p Parser) is_lowercase_type_name(name string) bool {
	if !p.may_be_lowercase_type_name(name) {
		return false
	}
	return p.is_lowercase_type_id(flat.source_type_id(name))
}

fn (mut p Parser) is_lowercase_type_id(name u32) bool {
	if name == 0 || flat.source_type_syntax(name).first_capital()
		|| flat.source_type_shape(name).has(.dotted) || is_builtin_type_id(name)
		|| p.is_local_binding(flat.source_type_name(name)) {
		return false
	}
	if p.prefs.is_fmt {
		p.scan_formatter_type_declarations()
	}
	if p.resolve_local_type_id(name) != name {
		return true
	}
	p.scan_translated_sizeof_declarations()
	if p.prefs.is_fmt && p.is_generated {
		p.scan_generated_sibling_files()
	}
	return p.translated_sizeof_type_names[p.translated_sizeof_type_key(name)]
}

// scan_generated_sibling_files indexes the type declarations of every `.v` file next
// to the current one. vfmt parses a single file, but a `@[generated]` module can use
// type names declared in its other files, and misreading them would corrupt the code.
fn (mut p Parser) scan_generated_sibling_files() {
	key := p.translated_sizeof_declaration_key('\x01siblings')
	if p.translated_sizeof_scanned_modules[key] {
		return
	}
	p.translated_sizeof_scanned_modules[key] = true
	dir := os.dir(p.cur_file)
	current := os.file_name(p.cur_file)
	for name in os.ls(dir) or { []string{} } {
		if name == current || !name.ends_with('.v') {
			continue
		}
		p.scan_translated_sizeof_sibling(os.join_path(dir, name))
	}
}

fn (p &Parser) has_prior_type_declaration(name string) bool {
	for i := p.a.nodes.len - 1; i >= 0; i-- {
		node := p.a.nodes[i]
		if node.pos.id == p.cur_file_id
			&& node.kind in [.struct_decl, .type_decl, .interface_decl, .enum_decl]
			&& node.value == name {
			return true
		}
	}
	return false
}

fn is_name_char(c u8) bool {
	return (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`)
		|| c == `_`
}

fn (mut p Parser) interface_decl() flat.NodeId {
	is_spec := p.parsing_spec_interface
	interface_start := p.span_start()
	is_pub := p.pending_decl_pub
	p.pending_decl_pub = false
	p.next() // skip 'interface'
	name_start := p.tok_pos
	mut name := p.expect(.name)
	for p.tok == .dot {
		p.next()
		name += '.' + p.expect(.name)
	}
	short_name := name.all_after_last('.')
	if !p.prefs.is_fmt && short_name.len == 1 && short_name[0] >= `A` && short_name[0] <= `Z` {
		p.record_diagnostic_span('single letter capital names are reserved for generic template types.',
			name_start, name_start + 1)
	}
	// generic params
	mut generic_params := []string{}
	mut generic_constraints := []u32{}
	lifetime_params_start := p.parsed_lifetime_names.len
	if p.tok == .lsbr {
		generic_params, generic_constraints = p.parse_generic_params()
	}
	interface_lifetimes := p.parsed_lifetimes_since(lifetime_params_start)
	if p.tok == .semicolon && p.peek() == .lcbr {
		p.next()
	}
	p.check(.lcbr)
	mut ids := []flat.NodeId{}
	mut method_names := map[string]bool{}
	mut spec_methods := []SpecInterfaceMethod{}
	if is_spec && (is_pub || generic_params.len > 0 || p.pending_decl_attrs.len > 0) {
		p.record_diagnostic('specification interfaces must be private, non-generic and unattributed', interface_start)
	}
	mut fields_are_mut := false
	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .key_mut {
			fields_are_mut = true
			p.next()
			if p.tok == .colon {
				p.next()
			}
			continue
		}
		if p.tok == .semicolon {
			p.next()
			continue
		}
		attr_start := p.span_start()
		mut is_unsafe := false
		if p.tok == .attribute {
			p.next()
			if p.tok == .key_unsafe {
				p.next()
				is_unsafe = p.tok == .rsbr
			}
			if !is_unsafe {
				for p.tok !in [.rsbr, .rcbr, .eof] && !p.current_token_is_newline_semicolon() {
					p.next()
				}
				p.record_diagnostic_span('only `@[unsafe]` is supported before an interface method',
					attr_start, if p.tok == .rsbr { p.tok_end } else { p.prev_tok_end })
			}
			p.check(.rsbr)
			if p.tok == .semicolon {
				p.next()
			}
		}
		if p.tok == .number {
			p.record_diagnostic_span('invalid interface member name', p.tok_pos, p.tok_end)
			p.next()
			continue
		}
		method_start := p.span_start()
		mut field_name := p.expect_name_or_keyword()
		for p.tok == .dot {
			p.next()
			field_name += '.' + p.expect_name_or_keyword()
		}
		mut method_generic_params := []string{}
		method_lifetime_params_start := p.parsed_lifetime_names.len
		method_generic_start := p.tok_pos
		if p.tok == .lsbr && p.peek() in [.name, .lifetime] {
			if p.peek() == .lifetime {
				// Keep named lifetimes in metadata. Formatter parsing also keeps
				// their source-facing generic parameter spelling.
				lifetime_params := p.parse_generic_param_names()
				if p.prefs.is_fmt {
					method_generic_params = lifetime_params.clone()
				}
			} else {
				// Keep parsing after the redundant generic names so the checker can report
				// the focused interface-method diagnostic instead of parser cascades.
				method_generic_params = p.parse_generic_param_names()
			}
		}
		method_lifetime_params := p.parsed_lifetimes_since(method_lifetime_params_start)
		if !p.prefs.is_fmt && generic_params.len == 0 && method_generic_params.len > 0 {
			p.record_diagnostic_span('non-generic interface `${name}` cannot define a generic method',
				method_generic_start, method_generic_start + 1)
		}
		if p.tok != .lpar && method_generic_params.len > 0 {
			field_name += '[${method_generic_params.join(', ')}]'
		}
		if is_unsafe && p.tok != .lpar {
			p.record_diagnostic_span('`@[unsafe]` applies to interface methods', attr_start,
				method_start)
		}
		if p.tok == .lpar {
			if !p.prefs.is_fmt && method_names[field_name] {
				p.record_diagnostic_span('duplicate method `${field_name}`', method_start,
					method_start + field_name.len)
			}
			method_names[field_name] = true
			// method: name(params) ret_type
			p.next() // skip (
			mut params := []flat.NodeId{}
			for p.tok != .rpar && p.tok != .eof {
				if p.prefs.is_fmt && p.tok == .semicolon {
					p.next()
					continue
				}
				param_start_offset := p.s.offset
				param_start_pos := p.current_pos()
				mut param_is_mut := false
				mut param_name := ''
				mut param_pos := token.Pos{}
				if p.tok == .key_mut {
					param_is_mut = true
					p.next()
				}
				// Interface method params may be named (e.g. `seed_data []u32`,
				// `module string`, `struct Foo`) or type-only (`[]u32`, `struct {}`).
				// A token is a type head only when the following token can continue that
				// specific syntax; otherwise it remains available as a declaration name,
				// matching ordinary parameter parsing.
				nt := p.peek()
				current_starts_type := interface_param_token_continues_type(p.tok, p.lit, nt)
				can_be_param_name := p.tok_can_be_decl_name() && !current_starts_type
				if can_be_param_name {
					next_starts_type := if nt == .lsbr {
						p.peek_lbr_starts_array_type()
					} else {
						token_can_start_type_name(nt)
							|| nt in [.and, .key_union, .key_nil, .key_none]
					}
					if next_starts_type {
						param_pos = p.current_pos()
						param_name = p.expect_name_or_keyword()
					}
				}
				param_lifetimes_start := p.parsed_lifetime_names.len
				mut ptype := p.parse_type_name_bytes()
				ptype_span := p.last_type_span
				param_lifetimes := p.parsed_lifetimes_since(param_lifetimes_start)
				param_end := p.prev_tok_end
				// V has no default parameter values: diagnose `=` here instead of
				// letting the loop re-enter on it and shred the rest of the
				// signature into phantom empty params.
				if p.tok == .assign {
					p.record_diagnostic_span('default parameter values are not supported', p.tok_pos,
						p.tok_end)
					p.next()
					if p.tok !in [.comma, .rpar, .eof] {
						p.expr(.lowest)
					}
				}
				explicit_mut_ref := param_is_mut && ptype.starts_with('&')
				mut_builtin_pointer := param_is_mut
					&& ptype in ['voidptr', 'byteptr', 'charptr']
				// `mut` params are references, exactly like fn decls record them
				// (parse_param_group), so implementation signatures compare equal.
				if param_is_mut && !ptype.starts_with('&') {
					ptype = '&' + ptype
				}
				if p.prefs.is_fmt && !param_pos.is_valid() {
					param_pos = param_start_pos
				}
				param_id := p.add_node(flat.Node{
					kind:   .param
					value:  param_name
					typ:    flat.source_type_id(ptype)
					op:     if explicit_mut_ref { .amp } else { .none }
					is_mut: param_is_mut
					flags:  if mut_builtin_pointer {
						flat.node_flag_mut_builtin_pointer_param
					} else {
						0
					}
					pos:    param_pos
				})
				p.record_type_span_pos(param_id, ptype_span)
				if param_lifetimes != 0 {
					p.a.nodes[int(param_id)].set_lifetime_syntax(flat.LifetimeSyntax{
						type_uses: param_lifetimes
					})
				}
				params << param_id
				p.record_formatter_param_end(param_id, param_end)
				if p.tok == .comma {
					p.next()
				}
				if p.s.offset == param_start_offset && p.tok != .rpar && p.tok != .eof {
					p.next()
				}
			}
			param_list_end := p.tok_pos
			p.check(.rpar) // skip )
			mut ret_type := u32(0)
			mut ret_type_span := token.Pos{}
			result_lifetimes_start := p.parsed_lifetime_names.len
			if p.tok != .semicolon && p.tok != .rcbr && p.tok != .eof
				&& !(is_spec && p.tok == .lcbr) {
				ret_type = p.parse_type_name()
				ret_type_span = p.last_type_span
			}
			result_lifetimes := p.parsed_lifetimes_since(result_lifetimes_start)
			mut clauses := []flat.NodeId{}
			if is_spec {
				if p.tok == .semicolon && p.peek() == .lcbr { p.next() }
				if p.tok != .lcbr {
					p.record_diagnostic('specification interface methods require a contract block', method_start)
				} else {
					ret := if ret_type == 0 { 'void' } else { flat.source_type_name(ret_type) }
					p.validate_fn_contract_signature(params, [], ret, fields_are_mut, false,
						method_generic_params.len > 0, false, method_start)
					p.next()
					for p.tok == .semicolon { p.next() }
					clauses = p.parse_fn_contracts(params, [], ret, .rcbr)
					if clauses.len == 0 {
						p.record_diagnostic('specification interface method contract cannot be empty', method_start)
					}
					p.check(.rcbr)
					spec_methods << SpecInterfaceMethod{
						name:     field_name
						params:   params.clone()
						ret_type: ret
						clauses:  clauses.clone()
					}
				}
			}
			mut method_children := params.clone()
			if is_spec && p.prefs.is_fmt && !p.prefs.preserve_fn_contracts {
				method_children << clauses
			}
			start := p.add_children(method_children)
			method_id := p.add_node(flat.Node{
				kind:           .interface_field
				op:             .dot
				is_mut:         fields_are_mut
				flags:          if is_unsafe { flat.node_flag_unsafe_interface_method } else { 0 }
				value:          field_name
				typ:            ret_type
				payload:        flat.node_payload(method_generic_params)
				children_start: start
				children_count: flat.child_count(method_children.len)
				pos:            p.span_to(attr_start)
			})
			if method_lifetime_params != 0 || result_lifetimes != 0 {
				p.a.nodes[int(method_id)].set_lifetime_syntax(flat.LifetimeSyntax{
					parameters: method_lifetime_params
					type_uses:  result_lifetimes
				})
			}
			ids << method_id
			p.record_formatter_param_list_end(method_id, param_list_end)
			p.record_type_span_pos(method_id, ret_type_span)
			if is_unsafe && p.prefs.is_fmt {
				p.a.formatter_sources[int(method_id)] = p.s.src[attr_start..method_start].clone()
			}
		} else if p.tok == .semicolon || p.tok == .rcbr {
			if is_spec {
				p.record_diagnostic('specification interfaces cannot embed types or declare fields', method_start)
			}
			// embedded type or field without explicit type
			ids << p.add_node(flat.Node{
				kind:   .interface_field
				is_mut: fields_are_mut
				value:  field_name
				pos:    p.span_to(method_start)
			})
		} else {
			if is_spec {
				p.record_diagnostic('specification interfaces cannot declare fields', method_start)
			}
			// field: name type
			ftype := p.parse_struct_field_type()
			ftype_span := p.last_type_span
			ifield_id := p.add_node(flat.Node{
				kind:   .interface_field
				is_mut: fields_are_mut
				value:  field_name
				typ:    ftype
				pos:    p.span_to(method_start)
			})
			p.record_type_span_pos(ifield_id, ftype_span)
			ids << ifield_id
		}
		if p.tok == .semicolon {
			p.next()
		}
	}
	p.check(.rcbr)
	if is_spec {
		if name in p.spec_interface_methods || spec_methods.len == 0 {
			p.record_diagnostic('duplicate or empty specification interface', interface_start)
		}
		p.spec_interface_methods[name] = spec_methods
	}
	start := p.add_children(ids)
	id := p.add_node(flat.Node{
		kind:           .interface_decl
		flags:          if is_spec { flat.node_flag_spec_interface } else { u8(0) }
		op:             if is_pub { .arrow } else { .none }
		value:          name
		payload:        flat.node_payload_with_constraint_ids(generic_params, named_constraints(generic_constraints))
		children_start: start
		children_count: flat.child_count(ids.len)
		pos:            p.span_to(interface_start)
	})
	if interface_lifetimes != 0 {
		p.a.nodes[int(id)].set_lifetime_syntax(flat.LifetimeSyntax{ parameters: interface_lifetimes })
	}
	return id
}

fn (mut p Parser) import_stmt() flat.NodeId {
	import_start := p.span_start()
	p.next() // skip 'import'
	mut alias := p.lit
	mut name := p.expect_module_name()
	mut selective_ids := []flat.NodeId{}
	for p.tok == .dot {
		p.next()
		alias = p.lit
		name += '.' + p.expect_module_name()
	}
	if p.tok == .key_as {
		p.next()
		alias = p.expect_name()
	}
	// Record the module's in-file alias (the identifier used as a `mod.symbol` base) so
	// an inlined template closure does not try to capture it as if it were a local.
	if alias.len > 0 {
		p.imported_module_names[alias] = true
		p.imported_module_aliases[alias] = name
	}
	// selective import: import mod { sym1, sym2 }
	if p.tok == .lcbr {
		p.next()
		for p.tok != .rcbr && p.tok != .eof {
			if p.current_token_is_newline_semicolon() {
				p.next()
				continue
			}
			if p.tok != .name && !p.tok.is_keyword() {
				for p.tok !in [.rcbr, .semicolon, .eof] {
					p.next()
				}
				break
			}
			sym_pos := p.current_pos()
			sym := p.expect_name_or_keyword()
			selective_ids << p.add_node(flat.Node{
				kind:  .ident
				value: sym
				pos:   sym_pos
			})
			if p.tok == .comma {
				p.next()
			}
		}
		p.check(.rcbr)
	}
	if p.tok !in [.semicolon, .eof, .key_import] && (p.prev_tok_end >= p.tok_pos
		|| !p.s.src[p.prev_tok_end..p.tok_pos].contains('\n')) {
		p.record_diagnostic_span('cannot import multiple modules at a time', p.tok_pos,
			p.tok_end)
		for p.tok !in [.semicolon, .eof] {
			p.next()
		}
	}
	if p.tok == .semicolon {
		p.next()
	}
	import_pos := p.span_to(import_start)
	if !p.prefs.is_fmt && !p.cur_file.ends_with('.vh') && alias.len > 1 && alias[0] == `_` {
		p.record_diagnostic_span('module alias `${alias}` cannot start with `_`', import_pos.offset, import_pos.end)
	}
	return p.add_node(flat.Node{
		kind:           .import_decl
		value:          name
		typ:            flat.source_type_id(alias)
		payload:        flat.node_payload([name])
		children_start: p.add_children(selective_ids)
		children_count: flat.child_count(selective_ids.len)
		pos:            import_pos
	})
}

fn (mut p Parser) check_module_order(ids []flat.NodeId, start int) {
	for id in ids {
		if p.a.nodes[int(id)].kind != .directive {
			p.record_diagnostic_span('module declaration must be the first statement', start,
				start + 'module'.len)
			return
		}
	}
}

fn (mut p Parser) module_stmt() flat.NodeId {
	module_start := p.span_start()
	p.next() // skip 'module'
	name := p.expect_module_name()
	p.cur_module = name
	if p.tok == .semicolon {
		p.next()
	}
	return p.add_node(flat.Node{
		kind:  .module_decl
		value: name
		pos:   p.span_to(module_start)
	})
}

fn (mut p Parser) directive() flat.NodeId {
	directive_start := p.tok_pos
	directive_end := p.tok_end
	mut full := p.lit
	p.next() // skip '#' (lit already contains the full line)
	if full.starts_with('#') {
		full = full[1..]
	}
	mut name := full
	mut value := ''
	space_idx := full.index_u8(` `)
	if space_idx > 0 {
		name = full[..space_idx]
		value = full[space_idx + 1..].trim_space()
	}
	if name == 'flag' && value.len == 0 {
		p.record_diagnostic_span('no argument(s) provided for #flag', directive_start, directive_end)
	}
	if full == 'line' || (full.len > 4 && full.starts_with('line') && full[4] in [` `, `\t`]) {
		// The scanner already recorded a valid directive in the line table of the file.
		// It only remaps positions, so later stages never see it; vfmt keeps it.
		if p.s.line_directives {
			p.accepted_line_directives[directive_start] = true
		}
		mut line_begin := clamp_source_offset(directive_start, p.s.src.len)
		for line_begin > 0 && p.s.src[line_begin - 1] in [` `, `\t`] {
			line_begin--
		}
		if line_begin > 0 && p.s.src[line_begin - 1] != `\n` {
			p.record_diagnostic_span('a `#line` directive must be on a line of its own',
				directive_start, directive_end)
		} else {
			token.parse_line_directive(full[4..]) or {
				p.record_diagnostic_span('invalid `#line` directive: ${err.msg()}', directive_start,
					directive_end)
			}
		}
		if !p.prefs.is_fmt {
			if p.tok == .semicolon {
				p.next()
			}
			return flat.empty_node
		}
	}
	if name.starts_with('!') && directive_start > 0 && !p.prefs.is_fmt {
		p.record_diagnostic_span('a shebang is only valid at the top of the file', directive_start,
			directive_end)
	}
	if p.tok == .semicolon {
		p.next()
	}
	return p.a.add_node(flat.Node{
		kind:  .directive
		value: name
		typ:   flat.source_type_id(value)
		pos:   token.new_span(p.cur_file_id, directive_start, directive_end)
	})
}

fn (mut p Parser) skip_attrs() {
	if p.tok == .attribute {
		p.next()
		if p.tok == .key_if {
			p.next()
			if !p.eval_attribute_comptime_cond(p.parse_attribute_comptime_cond()) {
				p.skip_next_decl = true
			}
		}
		for p.tok != .rsbr && p.tok != .eof {
			if p.tok == .name {
				if p.lit == 'flag' {
					p.pending_flag = true
				} else if p.lit == 'json_as_number' {
					p.pending_json_as_number = true
				} else if p.lit == 'params' {
					p.pending_params = true
				} else if p.lit == 'typedef' {
					p.pending_typedef = true
				} else if p.lit == 'noreturn' {
					p.pending_noreturn = true
				} else if p.lit == 'soa' {
					p.pending_soa = true
				} else if p.lit == 'aligned' {
					p.pending_has_aligned = true
					p.next()
					if p.tok == .colon {
						p.next()
						p.pending_aligned = p.lit.trim_space()
					} else {
						p.pending_aligned = ''
					}
					continue
				} else if p.lit == 'export' {
					p.try_parse_export_attr()
					continue
				}
			}
			p.next()
		}
		p.check(.rsbr)
		return
	}
	if p.tok == .lsbr {
		mut depth := 1
		p.next()
		for depth > 0 && p.tok != .eof {
			if depth == 1 && p.tok == .name {
				if p.lit == 'flag' {
					p.pending_flag = true
				} else if p.lit == 'json_as_number' {
					p.pending_json_as_number = true
				} else if p.lit == 'params' {
					p.pending_params = true
				} else if p.lit == 'typedef' {
					p.pending_typedef = true
				} else if p.lit == 'noreturn' {
					p.pending_noreturn = true
				} else if p.lit == 'soa' {
					p.pending_soa = true
				} else if p.lit == 'aligned' {
					p.pending_has_aligned = true
					p.next()
					if p.tok == .colon {
						p.next()
						p.pending_aligned = p.lit.trim_space()
					} else {
						p.pending_aligned = ''
					}
					continue
				} else if p.lit == 'export' {
					p.try_parse_export_attr()
					continue
				}
			}
			if p.tok == .lsbr {
				depth++
			} else if p.tok == .rsbr {
				depth--
			}
			p.next()
		}
	}
}

fn (mut p Parser) parse_attribute_comptime_cond() string {
	mut cond := strings.new_builder(32)
	for p.tok != .rsbr && p.tok != .eof {
		raw_tok_str := p.comptime_cond_token_text()
		tok_str := if !p.prefs.is_fmt && raw_tok_str.starts_with('@') {
			p.resolve_comptime_at_values_at(raw_tok_str, p.tok_pos)
		} else {
			raw_tok_str
		}
		if cond.len > 0 && (tok_str != '?' || p.prefs.is_fmt) {
			cond.write_string(' ')
		}
		cond.write_string(tok_str)
		p.next()
	}
	return cond.str()
}

// apply_field_meta records a struct field's mutability, visibility, global status, and attributes on its
// `field_decl` node so `$for field in T.fields` reflection can expose `field.is_mut`,
// `field.is_pub`, and `field.attrs`. Everything is packed into the otherwise-unused
// `generic_params` (element 0 is a flag string: `m` = mut, `p` = pub, `g` = global,
// `o` = module; the rest are the attributes) - the node's own `kind_id`/`is_mut` are load-bearing
// (kind dispatch) and must not
// be repurposed. A default field (private, immutable, no attrs) is left untouched so it costs no
// allocation and reads back as the default.
// Embed state is passed separately because attribute names are an unrestricted user namespace.
fn (mut p Parser) apply_field_meta(id flat.NodeId, is_mut bool, is_pub bool, is_global bool, is_module bool, attrs []string, is_embedded bool) {
	p.apply_field_meta_with_kinds(id, is_mut, is_pub, is_global, is_module, attrs, []int{}, is_embedded)
}

// apply_field_meta_with_kinds also records the VAttribute kind of each attribute (`attr_kinds`
// is aligned with `attrs`), so the typed `field.attributes` view can tell `@['x']` from `@[x]`.
fn (mut p Parser) apply_field_meta_with_kinds(id flat.NodeId, is_mut bool, is_pub bool, is_global bool, is_module bool, attrs []string, attr_kinds []int, is_embedded bool) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	is_volatile := '__v_volatile_field' in attrs
	is_inline := '__v_inline_field_access' in attrs
	stored_attrs := attrs.filter(it !in ['__v_volatile_field', '__v_inline_field_access'])
	if !is_mut && !is_pub && !is_global && !is_module && !is_volatile && !is_embedded
		&& !is_inline && stored_attrs.len == 0 {
		return
	}
	mut flags := ''
	if is_mut {
		flags += 'm'
	}
	if is_pub {
		flags += 'p'
	}
	if is_global {
		flags += 'g'
	}
	if is_module {
		flags += 'o'
	}
	if is_volatile {
		flags += 'v'
	}
	if is_embedded {
		flags += 'e'
	}
	if is_inline {
		flags += 'i'
	}
	mut gp := []string{cap: stored_attrs.len + 1}
	gp << flags
	gp << stored_attrs
	p.a.nodes[int(id)].payload = flat.node_payload_with_attribute_kinds(gp, p.field_attribute_kinds_id(attrs,
		attr_kinds))
}

// field_attribute_kinds_id interns the kinds of the stored field attributes (internal field
// markers dropped) as a comma-separated spelling, or returns 0 when they are not known.
fn (p &Parser) field_attribute_kinds_id(attrs []string, attr_kinds []int) u32 {
	if p.prefs.is_fmt || attrs.len == 0 || attr_kinds.len != attrs.len {
		return 0
	}
	mut kinds := []string{cap: attrs.len}
	for i, attr in attrs {
		if attr !in ['__v_volatile_field', '__v_inline_field_access'] {
			kinds << attr_kinds[i].str()
		}
	}
	if kinds.len == 0 {
		return 0
	}
	return flat.source_type_id(kinds.join(','))
}

fn (mut p Parser) validate_struct_embed(field_type_id u32, start int, end int, placement_ok bool, attr_start int, mut embedded_types map[u32]bool, mut embedded_names map[string]u32) {
	short_name := flat.source_type_name(flat.source_type_syntax(field_type_id).unqualified())
	line, _ := p.s.current_file().find_line_and_column(clamp_source_offset(start, p.s.src.len))
	has_prior_line_diagnostic := p.diagnostics.any(it.file == p.cur_file && it.line == line)
	// A malformed field can leave type fragments for recovery. Do not report those
	// fragments as additional embedded fields on the same line.
	if !p.prefs.is_fmt && !has_prior_line_diagnostic {
		if attr_start >= 0 {
			p.record_diagnostic_span('cannot use attributes on embedded structs', attr_start,
				attr_start + 1)
		} else if !placement_ok {
			p.record_diagnostic_span('struct embedding must be declared at the beginning of the struct body',
				start, end)
		} else if field_type_id in embedded_types {
			p.record_diagnostic_span('cannot embed `${flat.source_type_name(field_type_id)}` more than once', start, end)
		} else if previous_type := embedded_names[short_name] {
			if previous_type != field_type_id {
				p.record_diagnostic_span('duplicate field `${short_name}`', start, end)
			}
		}
	}
	embedded_types[field_type_id] = true
	embedded_names[short_name] = field_type_id
}

// attr_unquote strips a single pair of surrounding quotes from an attribute key (unlike
// strip_quotes, it does not treat a leading `r` as a raw-string prefix).
fn attr_unquote(s string) string {
	if s.len >= 2 && (s[0] == `'` || s[0] == `"`) && s[s.len - 1] == s[0] {
		return s[1..s.len - 1]
	}
	return s
}

fn parsed_attribute_kind(tok token.Token) int {
	return match tok {
		.string { 1 }
		.number { 2 }
		.key_true, .key_false { 3 }
		else { 0 }
	}
}

// parse_field_attrs captures the attributes on a struct field (`@[json: 'x']`, `@[required]`,
// `@[sql: serial]`) as their `key` / `key: value` string forms, mirroring V's `FieldData.attrs`.
fn (mut p Parser) parse_field_attrs() []string {
	return p.parse_field_attrs_with_kinds().attrs
}

// parse_field_attrs_with_kinds also retains the structured VAttribute kind. Declaration
// reflection needs this sidecar because the legacy string form intentionally unquotes `@['x']`.
// A comptime `@[if cond]` guard keeps its existing evaluation semantics and is not exposed as an
// attribute. Regardless of how the content splits, the loop always consumes through the closing
// `]`, so parsing stays correct even for attribute forms it does not fully model.
fn (mut p Parser) parse_field_attrs_with_kinds() ParsedFieldAttrs {
	return p.parse_field_attrs_with_kinds_mode(false, false)
}

// parse_decl_attrs_with_kinds parses one `@[...]` group attached to a declaration.
// Declaration attributes can be split across several groups, so duplicates are also
// checked against the groups already collected in `pending_decl_attrs`. Field
// attributes live in their own scope and must not be compared with the declaration's.
fn (mut p Parser) parse_decl_attrs_with_kinds() ParsedFieldAttrs {
	return p.parse_field_attrs_with_kinds_mode(false, true)
}

// parse_single_field_attr_group consumes only the trailing `@[]` group attached to an assignment.
fn (mut p Parser) parse_single_field_attr_group() ParsedFieldAttrs {
	return p.parse_field_attrs_with_kinds_mode(true, false)
}

fn (mut p Parser) parse_field_attrs_with_kinds_mode(single_group bool, check_pending_decl_attrs bool) ParsedFieldAttrs {
	mut attrs := []string{}
	mut kinds := []int{}
	mut sources := []string{}
	mut has_non_plain_attrs := false
	mut deprecated_after_spans := []token.Pos{}
	mut groups := 0
	for p.tok == .attribute || p.tok == .lsbr {
		if single_group && groups > 0 {
			break
		}
		group_start := p.span_start()
		if groups > 0 && !p.prefs.is_fmt {
			p.record_diagnostic_span('multiple attributes should be in the same @[], with ; separators', int_max(0, p.tok_pos - 1), p.tok_pos + 1)
		}
		groups++
		group_attrs_start := attrs.len
		p.next() // consume `@[` / `[`
		mut invalid_group := false
		if p.tok == .rsbr {
			p.record_diagnostic_span('attributes cannot be empty', group_start, p.tok_end)
		}
		if p.tok == .key_if {
			has_non_plain_attrs = true
			p.next()
			cond := p.parse_attribute_comptime_cond()
			if p.prefs.is_fmt {
				attrs << 'if ${cond}'
				kinds << 0
			} else if !p.eval_attribute_comptime_cond(cond) {
				p.skip_next_decl = true
			}
			p.check(.rsbr)
			if p.prefs.is_fmt {
				pos := p.span_to(group_start)
				sources << p.s.src[pos.offset..pos.end].clone()
			}
			continue
		}
		for p.tok != .rsbr && p.tok != .eof {
			if p.tok == .comma {
				p.next()
				continue
			}
			if p.tok == .semicolon {
				p.next()
				if p.tok == .rsbr {
					p.record_diagnostic('unexpected token `]`, expecting name', p.tok_pos)
				}
				continue
			}
			if p.tok == .dollar && p.peek() == .key_if {
				start := p.tok_pos
				p.next()
				p.record_diagnostic_span('use `if` instead of `$if` in a conditional attribute',
					start, p.tok_end)
				for p.tok !in [.rsbr, .eof] {
					p.next()
				}
				break
			}
			piece_kind := parsed_attribute_kind(p.tok)
			is_raw_string_piece := piece_kind == 1 && (p.lit.starts_with("r'") || p.lit.starts_with('r"'))
			// The formatter re-emits field attributes from these strings, so it must keep
			// the quotes of a whole-string attribute (`@['C\x5cnD']`) - unquoted, the
			// escape is no longer valid syntax. Reflection keeps the legacy unquoted form.
			piece_start := p.tok_pos
			piece_end := p.tok_end
			is_name_piece := p.tok == .name || p.tok == .key_pub
			piece_name := attr_unquote(p.lit).all_before(':').trim_space()
			// Only a resolved schema can opt in to repeated uses.
			if !p.prefs.is_fmt && piece_name.len > 0
				&& !(is_name_piece && flat.attribute_schema_name_candidate(piece_name))
				&& (attrs.any(it.all_before(':').trim_space() == piece_name)
					|| (check_pending_decl_attrs
						&& p.pending_decl_attrs.any(it.all_before(':').trim_space() == piece_name))) {
				p.record_diagnostic_span('duplicate attribute `${piece_name}`', piece_start, piece_end)
			}
			mut piece := if p.prefs.is_fmt { p.lit } else { attr_unquote(p.lit) }
			p.next()
			// A module-qualified attribute name is one attribute: `@[mod.Name]`
			// and `@[mod.Name(args)]` must reach the checker as a single
			// `mod.Name` name, not as `mod` plus `Name` split on the dot
			// (vlang/rfcs#35). Only a name followed by `.` and another name
			// merges; every other token sequence keeps the legacy pieces.
			if is_name_piece && p.tok == .dot && (p.peek() == .name || p.peek() == .key_pub) {
				qualifier := piece
				p.next()
				piece += '.' + p.lit
				p.next()
				if !p.prefs.is_fmt {
					merged_name := piece.trim_space()
					can_resolve_schema := flat.attribute_schema_name_candidate(merged_name)
						&& (qualifier == p.cur_module || qualifier in p.imported_module_names
							|| (qualifier == 'main' && p.cur_module.len == 0))
					if !can_resolve_schema
						&& (attrs.any(it.all_before(':').trim_space() == merged_name)
							|| (check_pending_decl_attrs
								&& p.pending_decl_attrs.any(it.all_before(':').trim_space() == merged_name))) {
						p.record_diagnostic_span('duplicate attribute `${merged_name}`',
							piece_start, p.prev_tok_end)
					}
				}
			}
			if p.tok == .lpar {
				has_non_plain_attrs = true
				attr_name := piece
				track_call := is_name_piece && (flat.attribute_schema_name_candidate(attr_name)
					|| attr_name == 'repeatable')
				// Field and enum attributes are emitted from these pieces. Preserve
				// call syntax even when the name is not a schema candidate.
				preserve_call := p.prefs.is_fmt && !check_pending_decl_attrs && !single_group
				mut call_args := []string{}
				call_attrs_start := attrs.len
				mut has_base_arg := false
				mut base_attr := attr_name
				mut base_kind := piece_kind
				mut positional_arg_idx := 1
				p.next()
				for p.tok != .rpar && p.tok != .eof {
					if p.tok == .comma {
						p.next()
						continue
					}
					mut arg_name := ''
					if p.tok == .name && p.peek() == .colon {
						arg_name = p.lit
						p.next()
						p.check(.colon)
					}
					arg_kind := parsed_attribute_kind(p.tok)
					mut arg := p.lit.trim_space()
					if p.tok == .dot && p.peek() == .name {
						p.next()
						arg = '.' + p.lit
					}
					p.next()
					if preserve_call {
						call_args << if arg_name == '' { arg } else { '${arg_name}: ${arg}' }
						continue
					}
					if attr_name == 'deprecated' && arg_name == 'msg' {
						if has_base_arg && !p.prefs.is_fmt {
							p.record_diagnostic_span('duplicate `msg` argument for `@[deprecated(...)]` attribute',
								piece_start, p.prev_tok_end)
						}
						base_attr = '${attr_name}: ${arg}'
						base_kind = arg_kind
						has_base_arg = true
					} else if arg_name.len > 0 {
						attrs << '${attr_name}_${arg_name}: ${arg}'
						kinds << arg_kind
					} else if !has_base_arg {
						base_attr = '${attr_name}: ${arg}'
						base_kind = arg_kind
						has_base_arg = true
					} else {
						attrs << '${attr_name}_${positional_arg_idx}: ${arg}'
						kinds << arg_kind
						positional_arg_idx++
					}
				}
				p.check(.rpar)
				if preserve_call {
					attrs << '${attr_name}(${call_args.join(', ')})'
					kinds << piece_kind
					continue
				}
				attrs.insert(call_attrs_start, base_attr)
				if track_call {
					for i in call_attrs_start .. kinds.len {
						kinds[i] |= flat.attribute_kind_call_arg
					}
				}
				kinds.insert(call_attrs_start, if track_call {
					base_kind | flat.attribute_kind_call
				} else {
					base_kind
				})
				continue
			}
			mut kind := piece_kind
			if piece_kind == 1 && p.tok != .colon {
				kind |= flat.attribute_kind_no_arg
				if is_raw_string_piece {
					kind |= flat.attribute_kind_raw_string
				}
			}
			if p.tok == .colon {
				p.next()
				if p.tok in [.rsbr, .colon, .lsbr, .rcbr] {
					p.record_diagnostic_span('unexpected token `${p.tok.str()}`, an argument is expected after `:`',
						p.tok_pos, p.tok_end)
					invalid_group = true
					for p.tok !in [.rsbr, .rcbr, .semicolon, .eof] {
						p.next()
					}
					continue
				}
				kind = parsed_attribute_kind(p.tok)
				piece += ': ' + p.lit.trim_space()
				p.next()
			}
			piece = piece.trim_space()
			if piece.len > 0 {
				attrs << piece
				kinds << kind
			}
		}
		if !invalid_group || p.tok == .rsbr {
			p.check(.rsbr)
		}
		if !p.prefs.is_fmt
			&& attrs[group_attrs_start..].any(it.all_before(':').trim_space() == 'deprecated_after') {
			deprecated_after_spans << token.new_span(p.cur_file_id, group_start, p.prev_tok_end)
		}
		if p.prefs.is_fmt {
			pos := p.span_to(group_start)
			sources << p.s.src[pos.offset..pos.end].clone()
		}
	}
	has_deprecated := p.pending_decl_attrs.any(it.all_before(':').trim_space() == 'deprecated')
		|| attrs.any(it.all_before(':').trim_space() == 'deprecated')
	if deprecated_after_spans.len > 0 && !has_deprecated {
		for pos in deprecated_after_spans {
			p.record_warning_span('@[deprecated_after] is only valid, in the presence of a `@[deprecated]` attribute',
				pos.offset, pos.end)
		}
	}
	return ParsedFieldAttrs{
		attrs:               attrs
		kinds:               kinds
		sources:             sources
		has_non_plain_attrs: has_non_plain_attrs
	}
}

fn (mut p Parser) try_parse_export_attr() {
	p.next()
	if p.tok != .colon {
		return
	}
	p.next()
	if p.tok != .string {
		return
	}
	p.pending_export = strip_quotes(p.lit)
	p.next()
}

fn (mut p Parser) skip_top_level_stmt() {
	// A newline after the attribute group (`@[if flag ?]`) yields an auto-inserted
	// semicolon before the declaration; skip it (and any further attributes) so the
	// declaration itself — not just the empty statement — is skipped.
	for p.tok == .attribute || p.tok == .lsbr || p.tok == .semicolon {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		p.skip_attrs()
	}
	if p.tok == .key_pub {
		p.next()
	}
	match p.tok {
		.key_fn {
			p.next()
			for p.tok != .lcbr && p.tok != .semicolon && p.tok != .eof {
				p.next()
			}
			if p.tok == .lcbr {
				p.skip_block()
			} else if p.tok == .semicolon {
				p.next()
			}
		}
		.key_struct, .key_union, .key_enum, .key_interface, .key_const, .key_global {
			for p.tok != .lcbr && p.tok != .semicolon && p.tok != .eof {
				p.next()
			}
			if p.tok == .lcbr {
				p.skip_block()
			} else if p.tok == .semicolon {
				p.next()
			}
		}
		else {
			for p.tok != .semicolon && p.tok != .eof {
				p.next()
			}
			if p.tok == .semicolon {
				p.next()
			}
		}
	}
}

fn (mut p Parser) parse_comptime_if() flat.NodeId {
	dollar_start := p.span_start() // start offset of the leading `$`
	p.next() // skip $
	if p.tok != .key_if {
		if p.tok == .key_for {
			return p.parse_comptime_for(dollar_start)
		}
		if p.tok == .key_match {
			if p.prefs.is_fmt {
				expr := p.parse_formatter_comptime_match(dollar_start)
				return p.add_node_from(flat.Node{
					kind:           .expr_stmt
					children_start: p.add_child(expr)
					children_count: 1
				}, expr)
			}
			return p.parse_comptime_match(false, false)
		}
		if p.tok == .name && p.lit == 'compile_error' {
			return p.parse_compile_error_stmt(dollar_start)
		}
		if p.tok == .name && p.lit == 'compile_warn' {
			return p.parse_compile_warn_stmt(dollar_start)
		}
		if p.tok == .name && p.lit == 'compile_notice' {
			return p.parse_compile_notice_stmt(dollar_start)
		}
		if p.prefs.is_fmt && p.formatter_comptime_call_starts() {
			call := p.parse_formatter_comptime_call(dollar_start)
			return p.add_node_from(flat.Node{
				kind:           .expr_stmt
				children_start: p.add_child(call)
				children_count: 1
			}, call)
		}
		// other comptime — skip
		for p.tok != .semicolon && p.tok != .eof {
			p.next()
		}
		if p.tok == .semicolon {
			p.next()
		}
		return flat.empty_node
	}
	p.next() // skip 'if'
	cond_start := p.tok_pos
	mut cond := p.parse_comptime_cond()
	if !p.prefs.is_fmt {
		p.record_unknown_bare_comptime_flag(cond, cond_start)
	}
	if p.prefs.preserve_comptime_conditionals {
		then_block := p.block_stmt()
		else_block := p.parse_comptime_else()
		return p.comptime_if_node_at(cond, then_block, else_block, dollar_start)
	}
	cond = p.resolve_comptime_const_values(p.resolve_comptime_at_values(cond))
	if cross_cond := p.cross_deferred_comptime_cond(cond) {
		// A nested OS check keeps the enclosing architecture guard.
		outer_arch := p.cross_asm_arch
		for arch in inline_asm_c_lowering_arches {
			if cross_cond == inline_asm_comptime_flag(arch) {
				p.cross_asm_arch = arch
				break
			}
		}
		then_block := p.block_stmt()
		// The bare runtime restricts declarations to amd64 or arm64, then
		// uses the other architecture implicitly in the else branch.
		p.cross_asm_arch = if p.cross_asm_pair && cross_cond == 'amd64' {
			'arm64'
		} else if p.cross_asm_pair && cross_cond == 'arm64' {
			'amd64'
		} else {
			outer_arch
		}
		else_block := p.parse_comptime_else()
		p.cross_asm_arch = outer_arch
		return p.comptime_if_node_at(cross_cond, then_block, else_block, dollar_start)
	}
	// Only defer conditions that need information unavailable at parse time: a `$for` loop var
	// (`field.typ_text()`, `field.indirections`, `value.value`), known once the loop is unrolled, or a
	// type test (`T is int`), known after monomorphization. Ordinary platform/custom flags
	// (`$if linux`) must still be evaluated here — the transformer only folds loop-var/type
	// conditions and the C backend drops any `.comptime_if` that survives.
	if p.comptime_cond_needs_loop_var(cond) || comptime_cond_has_type_test(cond)
		|| comptime_cond_has_type_metadata(cond) || comptime_cond_has_builtin_threads(cond)
		|| p.comptime_cond_references_unresolved_local(cond) {
		cond = p.simplify_deferred_comptime_cond(cond)
		if p.comptime_cond_needs_loop_var(cond) || comptime_cond_has_type_test(cond)
			|| comptime_cond_has_type_metadata(cond) || comptime_cond_has_builtin_threads(cond)
			|| p.comptime_cond_references_unresolved_local(cond) {
			then_block := p.block_stmt()
			else_block := p.parse_comptime_else()
			return p.comptime_if_node_at(cond, then_block, else_block, dollar_start)
		}
	}
	taken := p.eval_comptime_cond(cond)
	if taken {
		result := p.block_stmt()
		p.skip_comptime_else()
		return result
	} else {
		p.skip_comptime_block()
		return p.parse_comptime_else()
	}
}

fn (mut p Parser) record_unknown_bare_comptime_flag(cond string, cond_start int) {
	name := cond.trim_space()
	if name.len == 0 || name.ends_with('?') || name in ['true', 'false']
		|| p.known_bare_comptime_flag(name) || p.is_local_binding(name)
		|| p.comptime_value(name) != none
		|| p.comptime_string_consts[comptime_const_value_key(p.cur_module, name)] {
		return
	}
	for c in name {
		if !c.is_letter() && !c.is_digit() && c != `_` {
			return
		}
	}
	p.record_diagnostic_span('undefined ident: `${name}`', cond_start, cond_start + name.len)
	p.record_diagnostic_span('unknown var: `${name}` (pass `-d ${name}` to define a custom compile-time flag, or use `\$if ${name} ?` to allow it to be absent)', cond_start, cond_start + name.len)
}

fn (p &Parser) known_bare_comptime_flag(name string) bool {
	if name in [
		'windows',
		'ios',
		'macos',
		'mac',
		'mach',
		'darwin',
		'hpux',
		'gnu',
		'qnx',
		'linux',
		'freebsd',
		'openbsd',
		'netbsd',
		'posix',
		'unix',
		'bsd',
		'dragonfly',
		'android',
		'termux',
		'solaris',
		'haiku',
		'serenity',
		'vinix',
		'plan9',
		'wasm32_emscripten',
		'gcc',
		'tinyc',
		'clang',
		'mingw',
		'msvc',
		'cplusplus',
		'amd64',
		'i386',
		'aarch64',
		'arm64',
		'arm32',
		'rv64',
		'rv32',
		's390x',
		'ppc64le',
		'loongarch64',
		'mips64',
		'mips64el',
		'mips64le',
		'sparc64',
		'ppc64',
		'ppc',
		'x64',
		'x32',
		'little_endian',
		'big_endian',
		'apk',
		'js',
		'debug',
		'prod',
		'test',
		'glibc',
		'prealloc',
		'no_bounds_checking',
		'freestanding',
		'syscalls',
		'threads',
		'js_node',
		'js_browser',
		'js_freestanding',
		'interpreter',
		'es5',
		'profile',
		'wasm32',
		'wasm32_wasi',
		'fast_math',
		'autofree',
	] {
		return true
	}
	for define in p.prefs.user_defines {
		if define == name || define.starts_with('${name}=') {
			return true
		}
	}
	return false
}

fn (mut p Parser) parse_compile_error_stmt(directive_start int) flat.NodeId {
	call := p.parse_compile_error_call(directive_start)
	return p.add_node_from(flat.Node{
		kind:           .expr_stmt
		children_start: p.add_child(call)
		children_count: 1
	}, call)
}

fn (mut p Parser) parse_compile_error_call(directive_start int) flat.NodeId {
	return p.parse_compile_message_call(directive_start, '__v_compile_error')
}

fn (mut p Parser) parse_compile_warn_stmt(directive_start int) flat.NodeId {
	call := p.parse_compile_message_call(directive_start, '__v_compile_warn')
	return p.add_node_from(flat.Node{
		kind:           .expr_stmt
		children_start: p.add_child(call)
		children_count: 1
	}, call)
}

fn (mut p Parser) parse_compile_notice_stmt(directive_start int) flat.NodeId {
	call := p.parse_compile_message_call(directive_start, '__v_compile_notice')
	return p.add_node_from(flat.Node{
		kind:           .expr_stmt
		children_start: p.add_child(call)
		children_count: 1
	}, call)
}

fn (mut p Parser) parse_compile_message_call(directive_start int, sentinel string) flat.NodeId {
	p.next() // skip `compile_error` / `compile_warn`
	p.check(.lpar)
	message := if p.tok == .rpar {
		p.a.add_val_id(5, 'compile-time error')
	} else {
		p.expr(.lowest)
	}
	if sentinel == '__v_compile_error' || sentinel == '__v_compile_notice' {
		arg := p.a.node(message)
		if arg.kind != .string_literal || arg.children_count != 0 {
			name := if sentinel == '__v_compile_notice' {
				'$compile_notice'
			} else {
				'$compile_error'
			}
			p.record_diagnostic_span('`${name}` expects a string literal', directive_start,
				p.prev_tok_end)
		}
	}
	for p.tok != .rpar && p.tok != .eof {
		p.next()
	}
	p.check(.rpar)
	if p.tok == .semicolon {
		p.next()
	}
	return p.make_compile_message_call(message, directive_start, p.prev_tok_end, sentinel)
}

// make_compile_error_call builds the compiler-only `__v_compile_error` sentinel
// call. `start`/`end` are the directive's source offsets so the checker reports
// the compile-error diagnostic against a positioned node instead of a zero span.
// Callers that have already consumed the directive can pass `p.prev_tok_end` as
// `end`; callers resolving a directive out of a condition string (where the token
// has not been consumed) must pass the token's own end.
fn (mut p Parser) make_compile_error_call(message flat.NodeId, start int, end int) flat.NodeId {
	return p.make_compile_message_call(message, start, end, '__v_compile_error')
}

fn (mut p Parser) make_compile_message_call(message flat.NodeId, start int, end int, sentinel string) flat.NodeId {
	// Keep this as a compiler-only sentinel call. The checker reports it immediately for a
	// selected concrete branch, while a deferred generic branch keeps it until specialization;
	// if that branch is selected, generic validation rejects the sentinel as well.
	name := if p.prefs.is_fmt {
		match sentinel {
			'__v_compile_warn' { '\$compile_warn' }
			'__v_compile_notice' { '\$compile_notice' }
			else { '\$compile_error' }
		}
	} else {
		sentinel
	}
	callee := p.a.add_val(.ident, name)
	cstart := p.add_children2(callee, message)
	return p.a.add_node(flat.Node{
		kind:           .call
		value:          sentinel
		children_start: cstart
		children_count: 2
		pos:            token.new_span(p.cur_file_id, clamp_source_offset(start, p.s.src.len), clamp_source_offset(end, p.s.src.len))
	})
}

fn (mut p Parser) parse_top_level_compile_error(directive_start int) flat.NodeId {
	call := p.parse_compile_error_call(directive_start)
	if p.prefs.is_fmt {
		return p.add_node_from(flat.Node{
			kind:           .expr_stmt
			children_start: p.add_child(call)
			children_count: 1
		}, call)
	}
	return p.make_top_level_compile_error(call)
}

fn (mut p Parser) make_top_level_compile_error(call flat.NodeId) flat.NodeId {
	stmt := p.add_node_from(flat.Node{
		kind:           .expr_stmt
		children_start: p.add_child(call)
		children_count: 1
	}, call)
	start := p.add_child(stmt)
	return p.a.add_node(flat.Node{
		kind:           .fn_decl
		value:          '__v_top_level_compile_error_${p.a.nodes.len}'
		typ:            flat.source_type_void
		children_start: start
		children_count: 1
	})
}

// parse_comptime_for parses `$for <var> in <Type>.<kind> { body }` into a comptime_for node.
// The loop is unrolled later (once <Type> is concrete) by the transformer. `value` holds
// `<var>|<kind>` (e.g. `field|fields`); `typ` holds the base type so generic substitution can
// turn `T` into the concrete type during monomorphization.
fn (mut p Parser) parse_comptime_for(dollar_start int) flat.NodeId {
	p.next() // skip 'for'
	val_var := p.expect_name()
	if p.tok == .key_in {
		p.next()
	} else if p.tok == .name && p.lit == 'in' {
		p.next()
	}
	mut invalid_expr := false
	if p.tok == .dollar {
		dollar_pos := p.tok_pos
		p.next()
		p.record_diagnostic_span('invalid expr, use `${p.lit}` instead', dollar_pos,
			dollar_pos + 1)
		invalid_expr = true
	}
	source_id := p.control_header_expr(.lowest)
	source := p.a.nodes[int(source_id)]
	mut kind := 'fields'
	mut base_id := p.type_expr_name(source_id)
	if source.kind == .selector && source.children_count == 1 {
		kind = source.value
		base_id = p.type_expr_name(p.a.child(&source, 0))
		if kind !in ['methods', 'fields', 'values', 'variants', 'attributes', 'params']
			&& !p.prefs.is_fmt {
			p.record_diagnostic_span('unknown kind `${kind}`, available are: `methods`, `fields`, `values`, `variants`, `attributes` or `params`',
				source.pos.end - kind.len, source.pos.end)
		}
	}
	// A source without a name is a call on a string or an expression that `$for` cannot iterate,
	// such as an array literal. The checker reads its nodes to tell them apart.
	is_string_source := !p.comptime_for_source_has_name(source_id)
	if is_string_source {
		kind = 'strings'
		base_id = 0
	} else {
		// The array types in the name of the source, as in `Box[[]int].fields`, are not values.
		p.discard_generic_type_array_init_warnings(source.pos)
		// Metadata headers are stored as spelling IDs; orphan selectors can otherwise
		// look like unresolved method values to whole-AST runtime helper scans.
		p.discard_comptime_branch(source_id)
		base_id = p.resolve_local_type_id(base_id)
	}
	if invalid_expr {
		p.skip_block()
		return flat.empty_node
	}
	p.comptime_for_vars << val_var
	previous_method_var := p.comptime_method_var
	if kind == 'methods' {
		p.comptime_method_var = val_var
	}
	p.begin_comptime_value_scope()
	p.begin_local_binding_scope()
	p.declare_local_binding(val_var)
	p.forget_comptime_local_value(val_var)
	body := p.block_stmt()
	p.end_local_binding_scope()
	p.end_comptime_value_scope()
	p.comptime_method_var = previous_method_var
	p.comptime_for_vars.pop()
	children := if is_string_source { [body, source_id] } else { [body] }
	start := p.add_children(children)
	return p.add_node(flat.Node{
		kind:           .comptime_for
		value:          '${val_var}|${kind}'
		typ:            base_id
		children_start: start
		children_count: flat.child_count(children.len)
		pos:            p.span_to(dollar_start)
	})
}

// comptime_for_source_has_name reports whether a `$for` source starts with the name of a type or
// a value, as `T.fields`, `field.typ.variants` and `[]int` do.
fn (p &Parser) comptime_for_source_has_name(id flat.NodeId) bool {
	mut root_id := id
	mut root := p.a.node(root_id)
	for root.kind == .selector && root.children_count == 1 {
		root_id = p.a.child(root, 0)
		root = p.a.node(root_id)
	}
	// Only the dynamic `value.$(name)` is still a selector here.
	return root.kind != .selector && p.type_expr_name(root_id) != 0
}

fn (mut p Parser) parse_top_level_comptime_if() flat.NodeId {
	dollar_start := p.span_start() // start offset of the leading `$`
	p.next() // skip $
	if p.tok != .key_if {
		if p.tok == .eof {
			p.record_diagnostic_span('unexpected eof', dollar_start, dollar_start + 1)
			return flat.empty_node
		}
		if p.tok == .key_fn {
			p.record_diagnostic_span('unexpected token `\$`', dollar_start, dollar_start + 1)
			p.skip_top_level_stmt()
			return flat.empty_node
		}
		if p.tok == .key_for {
			return p.parse_comptime_for(dollar_start)
		}
		if p.tok == .key_match {
			if p.prefs.is_fmt {
				expr := p.parse_formatter_comptime_match(dollar_start)
				return p.add_node_from(flat.Node{
					kind:           .expr_stmt
					children_start: p.add_child(expr)
					children_count: 1
				}, expr)
			}
			return p.parse_comptime_match(true, false)
		}
		if p.tok == .name && p.lit == 'compile_error' {
			return p.parse_top_level_compile_error(dollar_start)
		}
		if p.tok == .name && p.lit == 'compile_warn' {
			call := p.parse_compile_message_call(dollar_start, '__v_compile_warn')
			if p.prefs.is_fmt {
				return p.add_node_from(flat.Node{
					kind:           .expr_stmt
					children_start: p.add_child(call)
					children_count: 1
				}, call)
			}
			return p.make_top_level_compile_error(call)
		}
		if p.tok == .name && p.lit == 'compile_notice' {
			call := p.parse_compile_message_call(dollar_start, '__v_compile_notice')
			if p.prefs.is_fmt {
				return p.add_node_from(flat.Node{
					kind:           .expr_stmt
					children_start: p.add_child(call)
					children_count: 1
				}, call)
			}
			return p.make_top_level_compile_error(call)
		}
		// Other top-level comptime constructs are not represented yet.
		for p.tok != .semicolon && p.tok != .eof {
			p.next()
		}
		if p.tok == .semicolon {
			p.next()
		}
		return flat.empty_node
	}
	p.next() // skip 'if'
	mut cond := p.parse_comptime_cond()
	if p.prefs.preserve_comptime_conditionals {
		then_block := p.top_level_block_stmt()
		else_block := p.parse_top_level_comptime_else()
		return p.comptime_if_node_at(cond, then_block, else_block, dollar_start)
	}
	cond = p.resolve_comptime_const_values(p.resolve_comptime_at_values(cond))
	if cross_cond := p.cross_deferred_comptime_cond(cond) {
		outer_pair := p.cross_asm_pair
		p.cross_asm_pair = outer_pair || cross_condition_limits_asm_pair(cross_cond)
		then_block := p.top_level_block_stmt()
		p.cross_asm_pair = outer_pair
		else_block := p.parse_top_level_comptime_else()
		// Only `#include`/`#flag` directives can carry their condition into
		// portable C, where the backend wraps them in `#if` (see
		// `index_cross_directive_guards`). A declaration cannot be guarded that
		// way - the generator collects nested functions, types, constants and
		// globals directly - so a top-level `$if` holding one is resolved for the
		// generating host, exactly as in an ordinary build. Keeping both branches
		// would emit both declarations unguarded, and the first one would win.
		if p.comptime_subtree_is_directives_only(then_block)
			&& p.comptime_subtree_is_directives_only(else_block) {
			return p.comptime_if_node_at(cross_cond, then_block, else_block, dollar_start)
		}
		taken := p.eval_comptime_cond(cond)
		p.discard_comptime_branch(if taken { else_block } else { then_block })
		return if taken { then_block } else { else_block }
	}
	if comptime_cond_has_type_test(cond) || comptime_cond_has_type_metadata(cond)
		|| comptime_cond_has_builtin_threads(cond)
		|| p.comptime_cond_references_unresolved_local(cond) {
		cond = p.simplify_deferred_comptime_cond(cond)
		if comptime_cond_has_type_test(cond) || comptime_cond_has_type_metadata(cond)
			|| comptime_cond_has_builtin_threads(cond)
			|| p.comptime_cond_references_unresolved_local(cond) {
			saved_values := p.comptime_const_values.clone()
			then_block := p.top_level_block_stmt()
			p.defer_comptime_branch_constants(saved_values)
			else_block := p.parse_top_level_comptime_else()
			p.defer_comptime_branch_constants(saved_values)
			return p.comptime_if_node(cond, then_block, else_block)
		}
	}
	taken := p.eval_comptime_cond(cond)
	if taken {
		result := p.top_level_block_stmt()
		p.skip_comptime_else()
		return result
	}
	p.skip_comptime_block()
	return p.parse_top_level_comptime_else()
}

// Values declared in an undecided branch must not decide later conditions during parsing.
fn (mut p Parser) defer_comptime_branch_constants(previous map[string]string) {
	for key, value in p.comptime_const_values {
		if previous[key] != value { p.comptime_string_consts[key] = true }
	}
	p.comptime_const_values = previous.clone()
}

// parse_comptime_match desugars `$match subj { pat1 { ... } pat2, pat3 { ... } $else { ... } }`
// into the equivalent `$if subj is pat1 { ... } $else $if ... $else { ... }` chain, reusing
// the comptime-if machinery (deferral, monomorph-time folding).
fn (mut p Parser) parse_comptime_match(is_top_level bool, is_expr bool) flat.NodeId {
	p.next() // skip 'match'
	explicit_mut := p.tok == .key_mut || (p.tok == .name && p.lit == 'mut')
	if explicit_mut {
		p.next()
	}
	subject_is_pseudo := p.tok == .name && p.lit.starts_with('@')
	subject_start := p.tok_pos
	subject, subject_is_literal := p.parse_comptime_match_subject()
	subject_end := p.prev_tok_end
	for p.tok == .semicolon {
		p.next()
	}
	p.check(.lcbr)
	if subject_is_literal && !explicit_mut {
		return p.parse_known_comptime_match_value(subject, is_top_level, is_expr,
			!subject_is_pseudo)
	}
	subject_is_unresolved_local := p.is_local_binding(subject)
		&& subject !in p.comptime_local_values
	if !explicit_mut && !subject_is_unresolved_local && !p.is_local_binding(subject) {
		if value := p.comptime_value(subject) {
			return p.parse_known_comptime_match_value(value, is_top_level, is_expr, true)
		}
	}
	if !explicit_mut && subject.starts_with('@') {
		return p.parse_known_comptime_match_value(p.resolve_comptime_at_values(subject), is_top_level,
			is_expr, false)
	}
	mut branch_patterns := [][]string{}
	mut blocks := []flat.NodeId{}
	mut match_metadata := [
		'__v_comptime_match',
		subject,
		subject_start.str(),
		subject_end.str(),
		explicit_mut.str(),
		subject_is_unresolved_local.str(),
	]
	mut else_block := flat.empty_node
	previous_values := if is_top_level {
		p.comptime_const_values.clone()
	} else {
		map[string]string{}
	}
	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		if (p.tok == .dollar && p.peek() == .key_else) || p.tok == .key_else {
			if p.tok == .dollar {
				p.next()
			}
			p.next() // skip 'else'
			else_block = if is_top_level {
				p.top_level_block_stmt()
			} else if is_expr {
				p.parse_comptime_expr_block()
			} else {
				p.block_stmt()
			}
			if is_top_level { p.defer_comptime_branch_constants(previous_values) }
			continue
		}
		pattern_start := p.tok_pos
		first_pattern := p.parse_comptime_match_pattern()
		mut pats := [first_pattern]
		match_metadata << first_pattern
		match_metadata << pattern_start.str()
		match_metadata << p.prev_tok_end.str()
		match_metadata << comptime_match_pattern_kind(first_pattern)
		for p.tok == .comma {
			p.next()
			next_pattern_start := p.tok_pos
			pattern := p.parse_comptime_match_pattern()
			pats << pattern
			match_metadata << pattern
			match_metadata << next_pattern_start.str()
			match_metadata << p.prev_tok_end.str()
			match_metadata << comptime_match_pattern_kind(pattern)
		}
		branch_patterns << pats
		blocks << if is_top_level {
			p.top_level_block_stmt()
		} else if is_expr {
			p.parse_comptime_expr_block()
		} else {
			p.block_stmt()
		}
		if is_top_level { p.defer_comptime_branch_constants(previous_values) }
	}
	p.check(.rcbr)
	match_kind := if branch_patterns.len > 0 && branch_patterns[0].len > 0 {
		comptime_match_pattern_kind(branch_patterns[0][0])
	} else {
		'value'
	}
	match_metadata.insert(5, match_kind)
	mut conds := []string{cap: branch_patterns.len}
	condition_subject := if match_kind == 'value' {
		if explicit_mut { subject } else { p.comptime_value(subject) or { subject } }
	} else {
		subject
	}
	for pats in branch_patterns {
		op := if match_kind == 'type' { ' is ' } else { ' == ' }
		conds << pats.map('${condition_subject}${op}${it}').join(' || ')
	}
	mut result := else_block
	for i := conds.len - 1; i >= 0; i-- {
		result = p.comptime_if_node(conds[i], blocks[i], result)
	}
	if int(result) < 0 {
		return flat.empty_node
	}
	p.a.nodes[int(result)].payload = flat.node_payload(match_metadata)
	return result
}

fn comptime_match_pattern_kind(pattern string) string {
	clean := pattern.trim_space()
	if clean.len == 0 || clean[0].is_digit() || clean[0] in [`'`, `"`, `\``]
		|| clean in ['true', 'false'] || clean.starts_with('@') {
		return 'value'
	}
	return 'type'
}

fn (mut p Parser) parse_comptime_match_subject() (string, bool) {
	if p.tok == .dollar {
		p.next()
		return '\$' + p.expect_name_or_keyword(), false
	}
	if p.tok == .name && p.lit.starts_with('@') {
		name_pos := p.tok_pos
		name := p.expect_name()
		return p.resolve_comptime_at_values_at(name, name_pos), true
	}
	if p.tok == .string || p.tok == .char {
		value := p.comptime_cond_token_text()
		p.next()
		return value, true
	}
	if p.tok == .number {
		value := p.lit
		p.next()
		return value, true
	}
	if p.tok == .key_true || p.tok == .key_false {
		value := if p.tok == .key_true { 'true' } else { 'false' }
		p.next()
		return value, true
	}
	mut segs := [p.expect_name()]
	for p.tok == .dot {
		p.next()
		segs << p.expect_name()
	}
	name := segs.join('.')
	return name, false
}

fn (mut p Parser) parse_known_comptime_match_value(value string, is_top_level bool, is_expr bool, report_condition_notices bool) flat.NodeId {
	mut result := flat.empty_node
	mut matched := false
	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		if (p.tok == .dollar && p.peek() == .key_else) || p.tok == .key_else {
			if p.tok == .dollar {
				p.next()
			}
			p.next()
			if matched {
				p.skip_comptime_block()
			} else {
				result = if is_top_level {
					p.top_level_block_stmt()
				} else if is_expr {
					p.parse_comptime_expr_block()
				} else {
					p.block_stmt()
				}
				matched = true
			}
			continue
		}
		mut pattern_matches := false
		for {
			pattern_start := p.tok_pos
			pattern := p.parse_comptime_match_pattern()
			pattern_end := p.prev_tok_end
			mut pattern_value := pattern
			if known_value := p.comptime_value(pattern) {
				pattern_value = known_value
			} else if pattern.starts_with('@') {
				pattern_value = p.resolve_comptime_at_values(pattern)
			}
			matches := comptime_cond_value(pattern_value) == comptime_cond_value(value)
			if matches {
				pattern_matches = true
			}
			if report_condition_notices && !p.prefs.is_fmt {
				p.record_notice_span(if matches {
					'match is always true'
				} else {
					'match is always false'
				},
					pattern_start, pattern_end)
			}
			if p.tok != .comma {
				break
			}
			p.next()
		}
		if !matched && pattern_matches {
			result = if is_top_level {
				p.top_level_block_stmt()
			} else if is_expr {
				p.parse_comptime_expr_block()
			} else {
				p.block_stmt()
			}
			matched = true
		} else {
			p.skip_comptime_block()
		}
	}
	p.check(.rcbr)
	return result
}

fn (mut p Parser) parse_comptime_match_pattern() string {
	if p.tok == .dollar {
		p.next()
		return '\$' + p.expect_name_or_keyword()
	}
	if p.tok == .name && p.lit.starts_with('@') {
		name_pos := p.tok_pos
		name := p.expect_name()
		return p.resolve_comptime_at_values_at(name, name_pos)
	}
	if p.tok == .string || p.tok == .char {
		value := p.comptime_cond_token_text()
		p.next()
		return value
	}
	if p.tok == .number {
		value := p.lit
		p.next()
		return value
	}
	if p.tok == .key_true || p.tok == .key_false {
		value := if p.tok == .key_true { 'true' } else { 'false' }
		p.next()
		return value
	}
	if p.tok == .name && p.comptime_value(p.lit) != none {
		name := p.lit
		p.next()
		return name
	}
	// Reflected selectors (`field.typ_text()`) and nested wrappers (`[]?int`) are valid type
	// patterns but are deliberately broader than a declaration type name. Preserve the
	// complete source spelling up to the branch delimiter for later compile-time folding.
	start := p.tok_pos
	for p.tok !in [.comma, .lcbr, .eof] {
		p.next()
	}
	end := p.tok_pos
	if start >= 0 && end > start && end <= p.s.src.len {
		return p.s.src[start..end].trim_space()
	}
	return ''
}

fn (mut p Parser) comptime_if_node(cond string, then_block flat.NodeId, else_block flat.NodeId) flat.NodeId {
	return p.comptime_if_node_at(cond, then_block, else_block, -1)
}

fn (mut p Parser) comptime_if_node_at(cond string, then_block flat.NodeId, else_block flat.NodeId, source_start int) flat.NodeId {
	mut ids := []flat.NodeId{cap: 2}
	if int(then_block) >= 0 {
		ids << then_block
	}
	if int(else_block) >= 0 {
		ids << else_block
	}
	start := p.add_children(ids)
	node := flat.Node{
		kind:           .comptime_if
		value:          cond
		children_start: start
		children_count: flat.child_count(ids.len)
	}
	if source_start >= 0 {
		return p.a.add_node(node.with_pos(p.span_to(source_start)))
	}
	return p.add_node(node)
}

fn (mut p Parser) top_level_block_stmt() flat.NodeId {
	ids := p.parse_top_level_block_body()
	start := p.add_children(ids)
	return p.add_node(flat.Node{
		kind:           .block
		children_start: start
		children_count: flat.child_count(ids.len)
	})
}

fn (mut p Parser) parse_top_level_block_body() []flat.NodeId {
	p.check(.lcbr)
	mut ids := []flat.NodeId{}
	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		id := p.top_level_stmt()
		if expansion := p.expand_veb_template_stmt(id) {
			ids << expansion
			continue
		}
		if int(id) >= 0 {
			ids << id
		}
	}
	p.check(.rcbr)
	return ids
}

fn (mut p Parser) parse_comptime_cond() string {
	mut cond := strings.new_builder(64)
	mut prev_tok_str := ''
	mut prev_and_starts_type := false
	mut prev_unary := false
	for p.tok != .lcbr && p.tok != .eof {
		raw_tok_str := p.comptime_cond_token_text()
		tok_str := if raw_tok_str.starts_with('@') && !p.prefs.is_fmt {
			p.resolve_comptime_at_values_at(raw_tok_str, p.tok_pos)
		} else {
			raw_tok_str
		}
		if tok_str.len == 0 {
			// A condition that wraps onto the next line gets an automatic semicolon, which has
			// no textual form. Writing it would leave a double separator (`a  || b`) that the
			// formatter then prints verbatim and collapses on the next run.
			p.next()
			continue
		}
		// Source style writes the optional-flag marker detached (`$if flag ? {`), but the
		// condition is otherwise stored without that space so flag lookups can match on it.
		// Keep it only when formatting, as parse_attribute_comptime_cond does for `@[if flag ?]`.
		// `in`/`!in` must stay detached from the type list too: the scanner only recognises
		// `!in` when a space follows, so `T !in[...]` would re-scan as `!` `in` `[`.
		mut needs_space := comptime_cond_needs_space(prev_tok_str, tok_str)
			|| (p.prefs.is_fmt && tok_str == '?')
			|| (p.prefs.is_fmt && tok_str == '[' && prev_tok_str in ['in', '!in'])
		and_starts_type := tok_str == '&&' && p.comptime_and_starts_type()
		if p.prefs.is_fmt {
			needs_space = comptime_cond_fmt_needs_space(prev_tok_str, tok_str, needs_space,
				and_starts_type, prev_and_starts_type)
		}
		repeated_sign := tok_str == prev_tok_str && tok_str in ['+', '-']
		if cond.len > 0 && needs_space && (!prev_unary || repeated_sign) {
			cond.write_string(' ')
		}
		cond.write_string(tok_str)
		prev_unary = tok_str == '~' || (tok_str in ['-', '+']
			&& prev_tok_str in ['', '(', '==', '!=', '>', '<', '>=', '<=', '+', '-', '*', '/',
				'%', '**', '|', '^', '&', '<<', '>>', '>>>'])
		prev_tok_str = tok_str
		prev_and_starts_type = and_starts_type
		p.next()
	}
	return cond.str()
}

fn (mut p Parser) resolve_comptime_at_values(cond string) string {
	return p.resolve_comptime_at_values_at(cond, p.tok_pos)
}

fn (p &Parser) current_source_fn_name() string {
	if p.cur_method_is_static {
		_, method := flat.decode_static_type_method_name(p.cur_fn) or {
			return p.cur_fn.all_after_last('.')
		}
		return method
	}
	return p.cur_fn.all_after_last('.')
}

fn (mut p Parser) resolve_comptime_at_values_at(cond string, pseudo_pos int) string {
	module_name := if p.cur_module.len > 0 { p.cur_module } else { 'main' }
	fn_name := p.current_source_fn_name()
	method_name := if p.cur_struct.len > 0 { '${p.cur_struct}.${fn_name}' } else { fn_name }
	mut out := strings.new_builder(cond.len)
	mut i := 0
	mut quote := u8(0)
	for i < cond.len {
		c := cond[i]
		if quote != 0 {
			out.write_u8(c)
			if c == `\\` && i + 1 < cond.len {
				i++
				out.write_u8(cond[i])
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if c in [`'`, `"`, `\``] {
			quote = c
			out.write_u8(c)
			i++
			continue
		}
		if c == `@` {
			start := i
			i++
			for i < cond.len && (cond[i].is_letter() || cond[i].is_digit() || cond[i] == `_`) {
				i++
			}
			name := cond[start..i]
			match name {
				'@FILE' {
					write_comptime_cond_string(mut out, p.pseudo_file(pseudo_pos))
				}
				'@DIR' {
					write_comptime_cond_string(mut out, os.real_path(os.dir(p.cur_file)))
				}
				'@VMODROOT' {
					write_comptime_cond_string(mut out, os.real_path(vmod_root_for_file(p.cur_file)))
				}
				'@VMOD_FILE' {
					vmod_file := os.join_path_single(vmod_root_for_file(p.cur_file), 'v.mod')
					content := os.read_file(vmod_file) or {
						p.record_diagnostic_span('@VMOD_FILE can only be used in projects that have a v.mod file', pseudo_pos + start, pseudo_pos + i)
						''
					}
					write_comptime_cond_string(mut out, content.replace('\r\n', '\n'))
				}
				'@VMODHASH' {
					hash := vmod_hash_for_file(p.cur_file) or {
						message := p.a.add_val_id(5, err.msg())
						call := p.make_compile_error_call(message, pseudo_pos + start, pseudo_pos + i)
						_ = p.make_top_level_compile_error(call)
						''
					}
					write_comptime_cond_string(mut out, hash)
				}
				'@VEXEROOT', '@VROOT' {
					write_comptime_cond_string(mut out, p.prefs.vroot)
				}
				'@VEXE' {
					vexe := if p.prefs.vexe.len > 0 { p.prefs.vexe } else { p.prefs.vroot + '/v' }
					write_comptime_cond_string(mut out, vexe)
				}
				'@LINE' {
					_, line := p.pseudo_location(pseudo_pos)
					write_comptime_cond_string(mut out, line.str())
				}
				'@COLUMN' {
					write_comptime_cond_string(mut out, p.column_for_pos(pseudo_pos + start).str())
				}
				'@FILE_LINE' {
					file, line := p.pseudo_location(pseudo_pos)
					write_comptime_cond_string(mut out, '${os.file_name(file)}:${line}')
				}
				'@METHOD' {
					write_comptime_cond_string(mut out, method_name)
				}
				'@STRUCT' {
					write_comptime_cond_string(mut out, p.cur_struct)
				}
				'@MOD' {
					write_comptime_cond_string(mut out, module_name)
				}
				'@FN' {
					write_comptime_cond_string(mut out, fn_name)
				}
				'@LOCATION' {
					mut location_method := '${module_name}.${fn_name}'
					if p.cur_struct.len > 0 {
						if p.cur_method_is_static {
							location_method = '${module_name}.${p.cur_struct}.${fn_name} (static)'
						} else {
							location_method = '${module_name}.${p.cur_struct}{}.${fn_name}'
						}
					}
					file, line := p.pseudo_location(pseudo_pos)
					write_comptime_cond_string(mut out, '${file}:${line}, ${location_method}')
				}
				'@BUILD_DATE' {
					write_comptime_cond_string(mut out, p.prefs.build_date)
				}
				'@BUILD_TIME' {
					write_comptime_cond_string(mut out, p.prefs.build_time)
				}
				'@BUILD_TIMESTAMP' {
					write_comptime_cond_string(mut out, p.prefs.build_timestamp)
				}
				'@OS' {
					write_comptime_cond_string(mut out, p.prefs.normalized_target_os())
				}
				'@CCOMPILER' {
					write_comptime_cond_string(mut out, p.prefs.ccompiler)
				}
				'@BACKEND' {
					write_comptime_cond_string(mut out, p.prefs.backend)
				}
				'@PLATFORM' {
					write_comptime_cond_string(mut out, p.prefs.comptime_platform())
				}
				'@VCURRENTHASH', '@VHASH' {
					hash := if name == '@VHASH' {
						p.prefs.vhash
					} else {
						p.prefs.vcurrent_hash
					}
					write_comptime_cond_string(mut out, hash)
				}
				else {
					out.write_string(name)
				}
			}

			continue
		}
		out.write_u8(c)
		i++
	}
	return out.str()
}

fn write_comptime_cond_string(mut out strings.Builder, value string) {
	out.write_u8(`'`)
	if !value.contains('\\') && !value.contains("'") {
		out.write_string(value)
	} else {
		for i := 0; i < value.len; i++ {
			if value[i] == `\\` || value[i] == `'` {
				out.write_u8(`\\`)
			}
			out.write_u8(value[i])
		}
	}
	out.write_u8(`'`)
}

// comptime_char_is_name_cont reports whether the byte at `pos` continues an identifier. Used
// to keep the word operators `!is`/`!in` from matching identifiers such as `!isset`/`!inner`.
fn comptime_char_is_name_cont(src string, pos int) bool {
	if pos < 0 || pos >= src.len {
		return false
	}
	c := src[pos]
	return c.is_letter() || c.is_digit() || c == `_`
}

fn (p &Parser) comptime_cond_token_text() string {
	if p.s.pos >= 0 && p.s.pos < p.s.src.len {
		c := p.s.src[p.s.pos]
		if c == `&` && p.s.pos + 1 < p.s.src.len && p.s.src[p.s.pos + 1] == `&` {
			return '&&'
		}
		if c == `|` && p.s.pos + 1 < p.s.src.len && p.s.src[p.s.pos + 1] == `|` {
			return '||'
		}
		if c == `!` && p.s.pos + 2 < p.s.src.len && p.s.src[p.s.pos + 1] == `i`
			&& p.s.src[p.s.pos + 2] == `s` && !comptime_char_is_name_cont(p.s.src, p.s.pos + 3) {
			return '!is'
		}
		if c == `!` && p.s.pos + 2 < p.s.src.len && p.s.src[p.s.pos + 1] == `i`
			&& p.s.src[p.s.pos + 2] == `n` && !comptime_char_is_name_cont(p.s.src, p.s.pos + 3) {
			return '!in'
		}
		if c == `!` && p.s.pos + 1 < p.s.src.len && p.s.src[p.s.pos + 1] == `=` {
			return '!='
		}
		if c == `!` {
			return '!'
		}
		if c == `?` {
			return '?'
		}
	}
	tok := p.tok
	if tok == .char {
		if p.lit.len >= 2 && p.lit[0] == `\`` && p.lit[p.lit.len - 1] == `\`` {
			return p.lit
		}
		return '`${p.lit}`'
	}
	if tok == .string {
		return comptime_cond_string_token_text(p.lit)
	}
	if tok == .and {
		return '&&'
	}
	if tok in [.plus, .minus, .mul, .div, .mod, .power, .pipe, .xor, .bit_not] {
		return tok.str()
	}
	if tok == .amp {
		return '&'
	}
	if tok == .logical_or {
		return '||'
	}
	if tok == .not {
		return '!'
	}
	if tok == .lpar {
		return '('
	}
	if tok == .rpar {
		return ')'
	}
	if tok == .key_is {
		return 'is'
	}
	if tok == .not_is {
		return '!is'
	}
	if tok == .eq {
		return '=='
	}
	if tok == .ne {
		return '!='
	}
	if tok == .lt {
		return '<'
	}
	if tok == .gt {
		return '>'
	}
	if tok == .le {
		return '<='
	}
	if tok == .ge {
		return '>='
	}
	if tok == .left_shift {
		return '<<'
	}
	if tok == .right_shift {
		return '>>'
	}
	if tok == .right_shift_unsigned {
		return '>>>'
	}
	if tok == .key_in {
		return 'in'
	}
	if tok == .not_in {
		return '!in'
	}
	if tok == .dollar {
		return '\$'
	}
	if tok == .lsbr {
		return '['
	}
	if tok == .rsbr {
		return ']'
	}
	if tok == .dot {
		return '.'
	}
	if tok == .dotdot {
		return '..'
	}
	if tok == .comma {
		return ','
	}
	if tok == .question {
		return '?'
	}
	if tok == .key_true {
		return 'true'
	}
	if tok == .key_false {
		return 'false'
	}
	if p.lit.len > 0 {
		return p.lit
	}
	return ''
}

fn comptime_cond_string_token_text(lit string) string {
	if lit.len >= 2 && lit[0] in [`'`, `"`] && lit[lit.len - 1] == lit[0] {
		return lit
	}
	if lit.len >= 3 && lit[0] == `r` && lit[1] in [`'`, `"`] && lit[lit.len - 1] == lit[1] {
		return comptime_cond_quoted_string(lit[2..lit.len - 1])
	}
	return comptime_cond_quoted_string(lit)
}

fn comptime_cond_quoted_string(value string) string {
	mut out := strings.new_builder(value.len + 2)
	write_comptime_cond_string(mut out, value)
	return out.str()
}

fn comptime_cond_needs_space(prev string, cur string) bool {
	if prev == 'is' || prev == '!is' {
		return true
	}
	if prev == '?' || prev == '!' || prev == '&' {
		return false
	}
	if cur == '?' || cur == ']' || cur == '[' || cur == '.' || cur == '..' || cur == ',' {
		return false
	}
	if prev == '\$' || prev == '[' || prev == ']' || prev == '.' || prev == '..' {
		return false
	}
	return true
}

// comptime_cond_fmt_needs_space is the space `v fmt` writes between two pieces of
// a `$if` condition where it differs from the text the checker reads
// (comptime_cond_needs_space): none inside parentheses or between a name and its
// parentheses, `!(a is T)` and `sizeof(T)`; one before an operator after a list,
// `[f32, f64] && b`; and none around a `&&` that starts a type, `[]&&int`.
fn comptime_cond_fmt_needs_space(prev string, cur string, default_space bool, cur_starts_type bool, prev_starts_type bool) bool {
	if prev == '(' || cur == ')' || prev_starts_type {
		return false
	}
	if cur == '(' && comptime_cond_piece_is_name(prev) {
		return false
	}
	if prev == ']' {
		if cur == '&&' {
			return !cur_starts_type
		}
		return cur in ['||', '==', '!=', '<', '>', '<=', '>=', 'is', '!is', 'in', '!in']
	}
	return default_space
}

// comptime_cond_piece_is_name reports whether a piece of a `$if` condition is a
// name that parentheses can follow as a call, `sizeof` or `$d`, and not a word
// of the condition, `is` or `in`.
fn comptime_cond_piece_is_name(piece string) bool {
	if piece.len == 0 || piece in ['is', '!is', 'in', '!in'] {
		return false
	}
	for i, c in piece {
		if !(c.is_letter() || c == `_` || (i > 0 && (c.is_digit() || c == `.`))) {
			return false
		}
	}
	return true
}

// comptime_and_starts_type reports whether the `&&` at the current token starts
// a type, as in `[]&&int`, rather than joining two conditions: the type follows
// it without a space, where `a && b` has one.
fn (p &Parser) comptime_and_starts_type() bool {
	next := p.s.pos + 2
	return next < p.s.src.len && !p.s.src[next].is_space()
}

fn comptime_cond_has_type_test(cond string) bool {
	return cond.contains(' is ') || cond.contains(' !is ') || cond.contains(' in[')
		|| cond.contains(' in [') || cond.contains(' !in[') || cond.contains(' !in [')
}

fn comptime_cond_has_type_metadata(cond string) bool {
	if cond.contains('sizeof(') || cond.contains('sizeof (') {
		return true
	}
	if (cond.contains('typeof[') || cond.contains('typeof(')
		|| cond.contains('typeof (')) && cond.contains('.idx') {
		return true
	}
	for member in ['.indirections', '.typ', '.unaliased_typ', '.key_type', '.value_type',
		'.element_type', '.pointee_type', '.payload_type', '.variant_types'] {
		if cond.contains(member) {
			return true
		}
	}
	return false
}

// comptime_cond_has_builtin_threads reports whether a condition contains the bare builtin
// `threads` flag. Optional `threads?` flags and `$d('threads', ...)` defines are evaluated
// normally at parse time.
fn comptime_cond_has_builtin_threads(cond string) bool {
	c := comptime_cond_strip_outer_parens(cond.trim_space())
	left_or, right_or, has_or := comptime_cond_split_top_level(c, '||')
	if has_or {
		return comptime_cond_has_builtin_threads(left_or)
			|| comptime_cond_has_builtin_threads(right_or)
	}
	left_and, right_and, has_and := comptime_cond_split_top_level(c, '&&')
	if has_and {
		return comptime_cond_has_builtin_threads(left_and)
			|| comptime_cond_has_builtin_threads(right_and)
	}
	if c.starts_with('!') {
		return comptime_cond_has_builtin_threads(c[1..])
	}
	return c == 'threads'
}

// comptime_cond_needs_loop_var reports whether a `$if` condition reads any currently active
// `$for` loop variable, meaning it can only be evaluated once the loop is unrolled.
fn (p &Parser) comptime_cond_needs_loop_var(cond string) bool {
	for var_name in p.comptime_for_vars {
		if comptime_cond_references_var(cond, var_name) {
			return true
		}
	}
	return false
}

fn (p &Parser) comptime_cond_references_unresolved_local(cond string) bool {
	if comptime_cond_has_string_operation(cond) {
		return true
	}
	mut i := 0
	mut quote := u8(0)
	for i < cond.len {
		c := cond[i]
		if quote != 0 {
			if c == `\\` && i + 1 < cond.len {
				i += 2
				continue
			}
			if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if c in [`'`, `"`, `\``] {
			quote = c
			i++
			continue
		}
		if c.is_letter() || c == `_` {
			start := i
			for i < cond.len && (cond[i].is_letter() || cond[i].is_digit() || cond[i] == `_`) {
				i++
			}
			name := cond[start..i]
			// A known flag (`$if windows`) is never a local: a `$if` cannot read a variable,
			// so a local of the same name must not defer the condition past the parser.
			if !p.known_bare_comptime_flag(name)
				&& (p.is_local_binding(name)
					|| p.comptime_string_consts[comptime_const_value_key(p.cur_module, name)])
				&& p.comptime_value(name) == none {
				return true
			}
			continue
		}
		i++
	}
	return false
}

fn (p &Parser) simplify_deferred_comptime_cond(cond string) string {
	c := comptime_cond_strip_outer_parens(cond.trim_space())
	if !p.comptime_cond_needs_loop_var(c) && !comptime_cond_has_type_test(c)
		&& !comptime_cond_has_type_metadata(c) && !comptime_cond_has_builtin_threads(c)
		&& !p.comptime_cond_references_unresolved_local(c) {
		// A target predicate beside a deferred type predicate must survive portable
		// parsing so monomorphization can fold the type part for each specialization.
		if p.prefs.output_cross_c && comptime_cond_has_target_flag(c) {
			return p.cross_normalized_comptime_cond(c)
		}
		return if p.eval_comptime_cond(c) { 'true' } else { 'false' }
	}
	left_or, right_or, has_or := comptime_cond_split_top_level(c, '||')
	if has_or {
		left := p.simplify_deferred_comptime_cond(left_or)
		if left == 'true' {
			return 'true'
		}
		right := p.simplify_deferred_comptime_cond(right_or)
		if right == 'true' {
			return 'true'
		}
		if left == 'false' {
			return right
		}
		if right == 'false' {
			return left
		}
		return '(${left}) || (${right})'
	}
	left_and, right_and, has_and := comptime_cond_split_top_level(c, '&&')
	if has_and {
		left := p.simplify_deferred_comptime_cond(left_and)
		if left == 'false' {
			return 'false'
		}
		right := p.simplify_deferred_comptime_cond(right_and)
		if right == 'false' {
			return 'false'
		}
		if left == 'true' {
			return right
		}
		if right == 'true' {
			return left
		}
		return '(${left}) && (${right})'
	}
	if c.starts_with('!') {
		inner := p.simplify_deferred_comptime_cond(c[1..])
		if inner == 'true' {
			return 'false'
		}
		if inner == 'false' {
			return 'true'
		}
		return '!(${inner})'
	}
	return c
}

// comptime_cond_references_var reports whether `cond` reads `var_name` as a whole identifier
// (bare `var_name` or the base of a `var_name.member` selector), so `field` is not matched
// inside `fields_enabled` or `myfield`.
fn comptime_cond_references_var(cond string, var_name string) bool {
	if var_name.len == 0 {
		return false
	}
	mut i := 0
	for i < cond.len {
		c := cond[i]
		if c.is_letter() || c == `_` {
			start := i
			for i < cond.len && (cond[i].is_letter() || cond[i].is_digit() || cond[i] == `_`) {
				i++
			}
			if cond[start..i] == var_name {
				return true
			}
		} else {
			i++
		}
	}
	return false
}

fn (mut p Parser) skip_comptime_else() {
	for {
		if p.tok == .semicolon {
			p.next()
		}
		if p.tok != .dollar || p.peek() != .key_else {
			return
		}
		p.next() // skip $
		p.next() // skip else
		if p.tok == .semicolon {
			p.next()
		}
		if p.tok != .dollar || p.peek() != .key_if {
			p.skip_comptime_block()
			return
		}
		p.next() // skip $
		p.next() // skip if
		for p.tok != .lcbr && p.tok != .eof {
			p.next()
		}
		p.skip_comptime_block()
	}
}

fn (mut p Parser) parse_comptime_else() flat.NodeId {
	// Skip auto-semicolons before $else
	if p.tok == .semicolon && p.peek() == .dollar {
		p.next()
	}
	if p.tok != .dollar {
		return flat.empty_node
	}
	if p.peek() != .key_else {
		return flat.empty_node
	}
	p.next() // skip $
	p.next() // skip else
	// $else $if — recurse
	if p.tok == .dollar || (p.tok == .semicolon && p.peek() == .dollar) {
		if p.tok == .semicolon {
			p.next()
		}
		return p.parse_comptime_if()
	}
	return p.block_stmt()
}

fn (mut p Parser) parse_top_level_comptime_else() flat.NodeId {
	// Skip auto-semicolons before $else
	if p.tok == .semicolon && p.peek() == .dollar {
		p.next()
	}
	if p.tok != .dollar {
		return flat.empty_node
	}
	if p.peek() != .key_else {
		return flat.empty_node
	}
	p.next() // skip $
	p.next() // skip else
	// $else $if - recurse
	if p.tok == .dollar || (p.tok == .semicolon && p.peek() == .dollar) {
		if p.tok == .semicolon {
			p.next()
		}
		return p.parse_top_level_comptime_if()
	}
	return p.top_level_block_stmt()
}

// comptime_subtree_is_directives_only reports whether a retained `$if` branch
// holds nothing the C backend would have to guard by itself, i.e. only `#include`
// and `#flag` directives (possibly nested in further blocks or `$if`s).
fn (p &Parser) comptime_subtree_is_directives_only(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return true
	}
	node := p.a.nodes[int(id)]
	match node.kind {
		.directive, .empty {
			return true
		}
		.block, .comptime_if {
			for i in 0 .. node.children_count {
				if !p.comptime_subtree_is_directives_only(p.a.child(&node, i)) {
					return false
				}
			}
			return true
		}
		else {
			return false
		}
	}
}

// discard_comptime_branch empties a parsed subtree that is no longer retained.
// Whole-AST scans would otherwise still find discarded declarations or headers.
fn (mut p Parser) discard_comptime_branch(id flat.NodeId) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	for i in 0 .. node.children_count {
		p.discard_comptime_branch(p.a.child(&node, i))
	}
	p.a.nodes[int(id)] = flat.Node{
		kind: .empty
	}
}

// cross_condition_limits_asm_pair recognizes a required amd64-or-arm64
// conjunct in the normalized condition. A disjunction with other targets
// cannot establish that the alternate branch names just one architecture.
fn cross_condition_limits_asm_pair(cond string) bool {
	clean := comptime_cond_strip_outer_parens(cond.trim_space())
	if clean in ['amd64 || arm64', 'arm64 || amd64'] { return true }
	left, right, has_and := comptime_cond_split_top_level(clean, '&&')
	return has_and && (cross_condition_limits_asm_pair(left)
		|| cross_condition_limits_asm_pair(right))
}

// cross_deferred_comptime_cond returns the condition to keep in the AST when
// portable C output (`-os cross`) lets the C preprocessor decide a `$if` on the
// machine that finally compiles the generated C, or none when the condition is
// resolved here as usual.
fn (p &Parser) cross_deferred_comptime_cond(cond string) ?string {
	if !p.prefs.output_cross_c || !comptime_cond_has_target_flag(cond) {
		return none
	}
	// A condition that also needs information unavailable at parse time keeps its
	// existing deferral path, so that the transformer can still fold it once that
	// information exists.
	if p.comptime_cond_needs_loop_var(cond) || comptime_cond_has_type_test(cond)
		|| comptime_cond_has_type_metadata(cond) || comptime_cond_has_builtin_threads(cond)
		|| p.comptime_cond_references_unresolved_local(cond) {
		return none
	}
	return p.cross_normalized_comptime_cond(cond)
}

// cross_normalized_comptime_cond folds every target-independent part of a
// condition to `true`/`false`, leaving only the target flags that the C
// preprocessor has to decide. The C backend then needs no build settings to
// translate what is left.
fn (p &Parser) cross_normalized_comptime_cond(cond string) string {
	clean := comptime_cond_strip_outer_parens(cond.trim_space())
	if clean.len == 0 {
		return 'false'
	}
	left_or, right_or, has_or := comptime_cond_split_top_level(clean, '||')
	if has_or {
		return '(${p.cross_normalized_comptime_cond(left_or)} || ${p.cross_normalized_comptime_cond(right_or)})'
	}
	left_and, right_and, has_and := comptime_cond_split_top_level(clean, '&&')
	if has_and {
		return '(${p.cross_normalized_comptime_cond(left_and)} && ${p.cross_normalized_comptime_cond(right_and)})'
	}
	if clean.starts_with('!') {
		return '!(${p.cross_normalized_comptime_cond(clean[1..])})'
	}
	if comptime_cond_has_target_flag(clean) {
		return clean
	}
	return if p.eval_comptime_cond(clean) { 'true' } else { 'false' }
}

// comptime_cond_has_target_flag reports whether any bare identifier in a comptime
// condition names a target-dependent flag (OS, architecture, word size, byte
// order or C compiler).
fn comptime_cond_has_target_flag(cond string) bool {
	mut i := 0
	for i < cond.len {
		c := cond[i]
		if c in [`'`, `"`, `\``] {
			i++
			for i < cond.len && cond[i] != c {
				i++
			}
			i++
			continue
		}
		if !(c.is_letter() || c == `_`) {
			i++
			continue
		}
		start := i
		for i < cond.len && (cond[i].is_letter() || cond[i].is_digit() || cond[i] == `_`) {
			i++
		}
		// `name ?` asks whether the user passed `-d name`. That is a build option
		// even when it shares a spelling with a target flag, so it stays resolved.
		mut j := i
		for j < cond.len && cond[j] in [` `, `\t`] {
			j++
		}
		if j < cond.len && cond[j] == `?` {
			continue
		}
		if pref.comptime_flag_is_target_dependent(cond[start..i]) {
			return true
		}
	}
	return false
}

fn (p &Parser) eval_comptime_cond(cond string) bool {
	return p.eval_comptime_cond_with_target_override(cond, p.tok_pos in p.unsupported_inline_asm_guards)
}

fn (p &Parser) eval_attribute_comptime_cond(cond string) bool {
	name := comptime_cond_strip_outer_parens(cond.trim_space())
	mut is_name := name.len > 0
	for c in name {
		if !c.is_letter() && !c.is_digit() && c != `_` {
			is_name = false
			break
		}
	}
	if is_name {
		for define in p.prefs.user_defines {
			if define == name || define.starts_with('${name}=') {
				// Attribute guards allow explicit `-d` overrides even when the
				// name is also a built-in flag. `$if debug` still follows -g/-cg.
				return true
			}
		}
	}
	return p.eval_comptime_cond(cond)
}

fn (p &Parser) eval_comptime_cond_with_target_override(cond string, disable_target_arch bool) bool {
	c := comptime_cond_strip_outer_parens(cond.trim_space())
	left_or, right_or, has_or := comptime_cond_split_top_level(c, '||')
	if has_or {
		return p.eval_comptime_cond_with_target_override(left_or, disable_target_arch)
			|| p.eval_comptime_cond_with_target_override(right_or, disable_target_arch)
	}
	left_and, right_and, has_and := comptime_cond_split_top_level(c, '&&')
	if has_and {
		return p.eval_comptime_cond_with_target_override(left_and, disable_target_arch)
			&& p.eval_comptime_cond_with_target_override(right_and, disable_target_arch)
	}
	left_ne, right_ne, has_ne := comptime_cond_split_top_level(c, '!=')
	if has_ne {
		return comptime_cond_value(left_ne) != comptime_cond_value(right_ne)
	}
	left_eq, right_eq, has_eq := comptime_cond_split_top_level(c, '==')
	if has_eq {
		return comptime_cond_value(left_eq) == comptime_cond_value(right_eq)
	}
	if c.starts_with('!') {
		return !p.eval_comptime_cond_with_target_override(c[1..], disable_target_arch)
	}
	if c == 'true' {
		return true
	}
	if c == 'false' {
		return false
	}
	if c.starts_with('pkgconfig') || c.starts_with('\$pkgconfig') {
		return eval_pkgconfig_cond(c)
	}
	if value := eval_comptime_define_cond(p.prefs, c) {
		return value
	}
	if c.ends_with('?') {
		flag := c[..c.len - 1].trim_space()
		return pref.comptime_optional_flag_value(p.prefs, flag)
	}
	name := c.trim_space()
	if disable_target_arch && comptime_flag_is_target_arch(name, p.prefs.target.arch) {
		return false
	}
	return pref.comptime_flag_value(p.prefs, name)
}

fn source_contains_target_inline_asm(source string, target_arch string) bool {
	if source.len < 3 || !source.contains('asm') {
		return false
	}
	mut offset := 0
	mut sequence := 0 // 0: asm, 1: volatile/target arch, 2: target arch, 3: opening brace
	for offset < source.len {
		c := source[offset]
		if c in [` `, `\t`, `\r`, `\n`] {
			offset++
			continue
		}
		if c == `/` && offset + 1 < source.len && source[offset + 1] in [`/`, `*`] {
			offset = inline_asm_skip_comment(source, offset)
			continue
		}
		if c in [`'`, `"`, `\``] {
			offset = inline_asm_skip_quoted(source, offset, c, false)
			sequence = 0
			continue
		}
		if inline_asm_ident_start(c) {
			start := offset
			offset++
			for offset < source.len && inline_asm_ident_char(source[offset]) {
				offset++
			}
			mut ident_end := offset
			if source[start..offset] == 'ia' && offset + 3 <= source.len
				&& source[offset..offset + 3] == '-32' {
				ident_end += 3
			}
			ident := source[start..ident_end]
			offset = ident_end
			if ident == 'r' && offset < source.len && source[offset] in [`'`, `"`] {
				offset = inline_asm_skip_quoted(source, offset, source[offset], true)
				sequence = 0
				continue
			}
			if sequence == 0 {
				sequence = if ident == 'asm' { 1 } else { 0 }
			} else if sequence == 1 {
				sequence = if comptime_flag_is_target_arch(ident, target_arch) {
					3
				} else if ident == 'volatile' {
					2
				} else if ident == 'asm' {
					1
				} else {
					0
				}
			} else if sequence == 2 {
				sequence = if comptime_flag_is_target_arch(ident, target_arch) {
					3
				} else if ident == 'asm' {
					1
				} else {
					0
				}
			} else if sequence == 3 && ident in ['raw', 'intel'] {
				// Keep waiting for the opening brace after optional asm modifiers.
			} else {
				sequence = if ident == 'asm' { 1 } else { 0 }
			}
			continue
		}
		if c == `{` && sequence == 3 {
			return true
		}
		sequence = 0
		offset++
	}
	return false
}

struct InlineAsmScanToken {
	kind token.Token
	lit  string
	pos  int
	end  int
}

struct InlineAsmScanResult {
	unguarded bool
	next      int
}

// Tokenize only asm-shaped sources, precollect ordered file constants, and follow
// parse-time-known `$if` branches. Deferred generic conditions remain conservative.
fn (mut p Parser) precollect_unsupported_inline_asm_guards(source string, target_arch string) {
	if !source_contains_target_inline_asm(source, target_arch) {
		return
	}
	saved_module := p.cur_module
	mut saved_const_values := p.comptime_const_values.clone()
	defer {
		p.cur_module = saved_module
		p.comptime_const_values = saved_const_values.move()
	}
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file('<inline asm scan>', source.len)
	mut s := scanner.new_scanner(p.prefs, .skip_interpolation)
	s.init(file, source)
	mut tokens := []InlineAsmScanToken{}
	for {
		kind := s.scan()
		tokens << InlineAsmScanToken{
			kind: kind
			lit:  s.lit
			pos:  s.pos
			end:  s.offset
		}
		if kind == .eof {
			break
		}
	}
	p.inline_asm_scan_range(source, tokens, 0, tokens.len - 1, target_arch, true)
}

fn (mut p Parser) inline_asm_scan_range(source string, tokens []InlineAsmScanToken, start int, end int, target_arch string, collect_consts bool) InlineAsmScanResult {
	mut i := start
	mut unguarded := false
	for i < end {
		if collect_consts && tokens[i].kind == .key_module && i + 1 < end
			&& tokens[i + 1].kind == .name {
			p.cur_module = tokens[i + 1].lit
			i += 2
			continue
		}
		if collect_consts && tokens[i].kind == .key_const {
			i = p.inline_asm_collect_const_decl(tokens, i, end)
			continue
		}
		if tokens[i].kind == .dollar && i + 1 < end && tokens[i + 1].kind == .key_if {
			result := p.inline_asm_scan_comptime_if(source, tokens, i, end, target_arch, true, collect_consts)
			if result.unguarded {
				unguarded = true
			}
			i = if result.next > i { result.next } else { i + 1 }
			continue
		}
		if tokens[i].kind == .key_asm && inline_asm_tokens_match_target(tokens, i, end, target_arch) {
			unguarded = true
		}
		i++
	}
	return InlineAsmScanResult{
		unguarded: unguarded
		next:      end
	}
}

fn (mut p Parser) inline_asm_scan_comptime_if(source string, tokens []InlineAsmScanToken, start int, end int, target_arch string, inspect bool, collect_consts bool) InlineAsmScanResult {
	open := inline_asm_comptime_open_brace(tokens, start + 2, end)
	if open >= end {
		return InlineAsmScanResult{
			next: start + 1
		}
	}
	close := inline_asm_matching_close_brace(tokens, open, end)
	if close >= end {
		return InlineAsmScanResult{
			next: end
		}
	}
	cond_start := tokens[start + 1].end
	cond_end := tokens[open].pos
	condition := if cond_start < cond_end { source[cond_start..cond_end] } else { '' }
	mut resolved_condition := condition
	mut known := true
	mut taken := true
	if inspect {
		resolved_condition, known, taken = p.inline_asm_comptime_condition(condition)
	}
	mut unguarded := false
	if inspect && (!known || taken) {
		collect_then_consts := collect_consts && known && taken
		then_result := p.inline_asm_scan_range(source, tokens, open + 1, close, target_arch, collect_then_consts)
		then_unguarded := p.inline_asm_guard_branch(resolved_condition, tokens[open].pos, true, known, then_result.unguarded, target_arch)
		if then_unguarded {
			unguarded = true
		}
	}
	mut next := inline_asm_skip_semicolons(tokens, close + 1, end)
	if next + 1 >= end || tokens[next].kind != .dollar || tokens[next + 1].kind != .key_else {
		return InlineAsmScanResult{
			unguarded: unguarded
			next:      close + 1
		}
	}
	next = inline_asm_skip_semicolons(tokens, next + 2, end)
	if next + 1 < end && tokens[next].kind == .dollar && tokens[next + 1].kind == .key_if {
		inspect_else := inspect && (!known || !taken)
		collect_else_consts := collect_consts && inspect && known && !taken
		else_result := p.inline_asm_scan_comptime_if(source, tokens, next, end, target_arch, inspect_else, collect_else_consts)
		else_unguarded := p.inline_asm_guard_branch(resolved_condition, tokens[open].pos, false, known, else_result.unguarded, target_arch)
		if else_unguarded {
			unguarded = true
		}
		return InlineAsmScanResult{
			unguarded: unguarded
			next:      else_result.next
		}
	}
	if next >= end || tokens[next].kind != .lcbr {
		return InlineAsmScanResult{
			unguarded: unguarded
			next:      next
		}
	}
	else_close := inline_asm_matching_close_brace(tokens, next, end)
	if inspect && (!known || !taken) && else_close < end {
		collect_else_consts := collect_consts && known && !taken
		else_result := p.inline_asm_scan_range(source, tokens, next + 1, else_close, target_arch, collect_else_consts)
		else_unguarded := p.inline_asm_guard_branch(resolved_condition, tokens[open].pos, false, known, else_result.unguarded, target_arch)
		if else_unguarded {
			unguarded = true
		}
	}
	return InlineAsmScanResult{
		unguarded: unguarded
		next:      if else_close < end { else_close + 1 } else { end }
	}
}

fn (mut p Parser) inline_asm_guard_branch(condition string, open_pos int, selected_then bool, known bool, unguarded bool, target_arch string) bool {
	if !unguarded || !known || !inline_asm_condition_targets_arch(condition, target_arch) {
		return unguarded
	}
	if p.eval_comptime_cond_with_target_override(condition, true) == selected_then {
		return true
	}
	p.unsupported_inline_asm_guards[open_pos] = true
	return false
}

fn inline_asm_condition_targets_arch(condition string, target_arch string) bool {
	mut i := 0
	mut quote := u8(0)
	for i < condition.len {
		c := condition[i]
		if quote != 0 {
			if c == `\\` && i + 1 < condition.len {
				i += 2
				continue
			}
			if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if c in [`'`, `"`, `\``] {
			quote = c
			i++
			continue
		}
		if c.is_letter() || c == `_` {
			start := i
			i++
			for i < condition.len && (condition[i].is_letter() || condition[i].is_digit()
				|| condition[i] == `_`) {
				i++
			}
			if comptime_flag_is_target_arch(condition[start..i], target_arch) {
				return true
			}
			continue
		}
		i++
	}
	return false
}

fn (mut p Parser) inline_asm_collect_const_decl(tokens []InlineAsmScanToken, start int, end int) int {
	mut i := start + 1
	grouped := i < end && tokens[i].kind == .lpar
	if grouped {
		i++
	}
	for i < end {
		for i < end && tokens[i].kind == .semicolon {
			i++
		}
		if i >= end || (grouped && tokens[i].kind == .rpar) {
			return if i < end { i + 1 } else { i }
		}
		if tokens[i].kind != .name {
			return i
		}
		mut name := tokens[i].lit
		i++
		if i + 1 < end && tokens[i].kind == .dot && is_plain_capitalized_ident(name) {
			name = flat.encode_type_constant_name(name, tokens[i + 1].lit)
			i += 2
		}
		if i >= end || tokens[i].kind != .assign {
			return i
		}
		i++
		value_start := i
		mut paren_depth := 0
		mut bracket_depth := 0
		mut brace_depth := 0
		for i < end {
			kind := tokens[i].kind
			if kind == .semicolon && paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 {
				break
			}
			if kind == .rpar && paren_depth == 0 && bracket_depth == 0 && brace_depth == 0
				&& grouped {
				break
			}
			if kind == .lpar {
				paren_depth++
			} else if kind == .rpar && paren_depth > 0 {
				paren_depth--
			} else if kind == .lsbr {
				bracket_depth++
			} else if kind == .rsbr && bracket_depth > 0 {
				bracket_depth--
			} else if kind == .lcbr {
				brace_depth++
			} else if kind == .rcbr && brace_depth > 0 {
				brace_depth--
			}
			i++
		}
		if value := p.inline_asm_const_value(tokens[value_start..i]) {
			p.comptime_const_values[comptime_const_value_key(p.cur_module, name)] = value
		}
		if !grouped || i >= end {
			return if i < end { i + 1 } else { i }
		}
		if tokens[i].kind == .rpar {
			return i + 1
		}
		i++
	}
	return i
}

fn (p &Parser) inline_asm_const_value(tokens []InlineAsmScanToken) ?string {
	mut start := 0
	mut end := tokens.len
	for end - start >= 2 && tokens[start].kind == .lpar && tokens[end - 1].kind == .rpar {
		start++
		end--
	}
	if end - start != 1 {
		return none
	}
	t := tokens[start]
	return match t.kind {
		.number {
			t.lit
		}
		.key_true {
			'true'
		}
		.key_false {
			'false'
		}
		.char {
			'`${t.lit}`'
		}
		.string {
			comptime_cond_quoted_string(strip_quotes(t.lit))
		}
		.name {
			p.comptime_value(t.lit)
		}
		else {
			none
		}
	}
}

fn (mut p Parser) inline_asm_comptime_condition(condition string) (string, bool, bool) {
	cond := p.resolve_comptime_const_values(p.resolve_comptime_at_values(condition.trim_space()))
	if p.comptime_cond_needs_loop_var(cond) || comptime_cond_has_type_test(cond)
		|| comptime_cond_has_type_metadata(cond) || comptime_cond_has_builtin_threads(cond) {
		return cond, false, false
	}
	return cond, true, p.eval_comptime_cond(cond)
}

fn inline_asm_tokens_match_target(tokens []InlineAsmScanToken, start int, end int, target_arch string) bool {
	mut i := start + 1
	if i < end && tokens[i].kind == .key_volatile {
		i++
	}
	if i >= end {
		return false
	}
	mut asm_arch := tokens[i].lit
	if asm_arch == 'ia' && i + 2 < end && tokens[i + 1].kind == .minus
		&& tokens[i + 2].kind == .number && tokens[i + 2].lit == '32' {
		asm_arch = 'ia-32'
		i += 2
	}
	if !comptime_flag_is_target_arch(asm_arch, target_arch) {
		return false
	}
	i++
	for i < end && tokens[i].kind == .name && tokens[i].lit in ['raw', 'intel'] {
		i++
	}
	return i < end && tokens[i].kind == .lcbr
}

fn inline_asm_comptime_open_brace(tokens []InlineAsmScanToken, start int, end int) int {
	for i in start .. end {
		if tokens[i].kind == .lcbr {
			return i
		}
	}
	return end
}

fn inline_asm_matching_close_brace(tokens []InlineAsmScanToken, open int, end int) int {
	mut depth := 0
	for i in open .. end {
		if tokens[i].kind == .lcbr {
			depth++
		} else if tokens[i].kind == .rcbr {
			depth--
			if depth == 0 {
				return i
			}
		}
	}
	return end
}

fn inline_asm_skip_semicolons(tokens []InlineAsmScanToken, start int, end int) int {
	mut i := start
	for i < end && tokens[i].kind == .semicolon {
		i++
	}
	return i
}

@[inline]
fn inline_asm_ident_start(c u8) bool {
	return c.is_letter() || c == `_`
}

@[inline]
fn inline_asm_ident_char(c u8) bool {
	return c.is_letter() || c.is_digit() || c == `_`
}

fn inline_asm_skip_quoted(source string, start int, quote u8, raw bool) int {
	mut offset := start + 1
	for offset < source.len {
		c := source[offset]
		if !raw && c == `\\` {
			if offset + 1 >= source.len {
				return source.len
			}
			offset += 2
			continue
		}
		if c == quote {
			return offset + 1
		}
		offset++
	}
	return source.len
}

fn inline_asm_skip_comment(source string, start int) int {
	if source[start + 1] == `/` {
		mut offset := start + 2
		for offset < source.len && source[offset] != `\n` {
			offset++
		}
		return offset
	}
	mut offset := start + 2
	mut depth := 1
	for offset < source.len {
		if offset + 1 < source.len && source[offset] == `/` && source[offset + 1] == `*` {
			depth++
			offset += 2
			continue
		}
		if offset + 1 < source.len && source[offset] == `*` && source[offset + 1] == `/` {
			depth--
			offset += 2
			if depth == 0 {
				return offset
			}
			continue
		}
		offset++
	}
	return source.len
}

fn comptime_flag_is_target_arch(name string, target_arch string) bool {
	return match target_arch {
		'amd64' { name in ['amd64', 'x64', 'x86_64'] }
		'arm64' { name in ['arm64', 'aarch64'] }
		'x86' { name in ['x86', 'i386', 'i486', 'i586', 'i686', 'x86_32', 'ia-32', 'ia32'] }
		'riscv32' { name in ['riscv32', 'rv32'] }
		'riscv64' { name in ['riscv64', 'rv64'] }
		else { name == target_arch }
	}
}

fn (p &Parser) resolve_comptime_const_values(cond string) string {
	clean := comptime_cond_strip_outer_parens(cond.trim_space())
	if clean != cond.trim_space() {
		return '(${p.resolve_comptime_const_values(clean)})'
	}
	if clean.starts_with('!') {
		return '!${p.resolve_comptime_const_values(clean[1..])}'
	}
	for op in ['||', '&&'] {
		left, right, has_op := comptime_cond_split_top_level(clean, op)
		if has_op {
			return '${p.resolve_comptime_const_values(left)} ${op} ${p.resolve_comptime_const_values(right)}'
		}
	}
	for op in [' !is ', ' is '] {
		_, _, has_op := comptime_cond_split_top_level(clean, op)
		if has_op {
			// An immutable local can be folded to its value in ordinary comptime
			// expressions, but an `is` operand asks for that local's type.
			return p.resolve_comptime_cached_values_mode(clean, true, true)
		}
	}
	resolved := p.resolve_comptime_cached_values(clean, true)
	return p.fold_comptime_scalar_condition(resolved) or { resolved }
}

fn (p &Parser) resolve_comptime_cached_values(cond string, preserve_flags bool) string {
	return p.resolve_comptime_cached_values_mode(cond, preserve_flags, false)
}

fn (p &Parser) resolve_comptime_cached_values_mode(cond string, preserve_flags bool, preserve_locals bool) string {
	mut out := strings.new_builder(cond.len)
	mut i := 0
	mut quote := u8(0)
	for i < cond.len {
		c := cond[i]
		if quote != 0 {
			out.write_u8(c)
			if c == `\\` && i + 1 < cond.len {
				i++
				out.write_u8(cond[i])
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if c in [`'`, `"`, `\``] {
			quote = c
			out.write_u8(c)
			i++
			continue
		}
		if c.is_letter() || c == `_` {
			start := i
			for i < cond.len && (cond[i].is_letter() || cond[i].is_digit() || cond[i] == `_`) {
				i++
			}
			name := cond[start..i]
			mut prev := start
			for prev > 0 && cond[prev - 1].is_space() {
				prev--
			}
			is_protected_name := prev > 0 && (cond[prev - 1] == `.` || cond[prev - 1] == `$`)
			is_comptime_flag := preserve_flags && p.comptime_cond_name_is_flag(cond, name, i)
			if !is_protected_name && !is_comptime_flag && name !in p.comptime_for_vars
				&& !(preserve_locals && p.is_local_binding(name)) {
				if value := p.comptime_value(name) {
					out.write_string(value)
					continue
				}
				// `$if c_std == 'c11'` reads the effective C standard, which
				// combines `-std` with `-c-extensions`. Quoting keeps it a scalar
				// for the checker and transform passes that re-evaluate a deferred
				// condition.
				if name == 'c_std' {
					out.write_string("'${pref.c_effective_standard(p.prefs.c_std, p.prefs.c_extensions)}'")
					continue
				}
			}
			out.write_string(name)
			continue
		}
		out.write_u8(c)
		i++
	}
	return out.str()
}

fn (p &Parser) comptime_cond_name_is_flag(cond string, name string, end int) bool {
	mut next := end
	for next < cond.len && cond[next].is_space() {
		next++
	}
	if next < cond.len && cond[next] == `?` {
		return true
	}
	match name {
		'macos', 'darwin', 'mac', 'ios', 'linux', 'windows', 'freebsd', 'openbsd', 'netbsd',
		'dragonfly', 'android', 'termux', 'solaris', 'wasm32_emscripten', 'posix', 'unix', 'bsd',
		'x64', 'x32', 'amd64', 'i386', 'x86', 'arm64', 'aarch64', 'arm32', 'rv32', 'riscv32', 'rv64',
		'riscv64', 's390x', 'ppc', 'ppc64', 'ppc64le', 'loongarch64', 'mips64', 'mips64el',
		'mips64le', 'sparc64', 'wasm32',
		'little_endian', 'big_endian', 'debug', 'test', 'native',
		'builtin_write_buf_to_fd_should_use_c_write', 'tinyc', 'no_backtrace', 'gcboehm', 'gcc',
		'clang', 'mingw', 'msvc', 'cplusplus', 'gcboehm_opt', 'prealloc', 'autofree',
		'no_bounds_checking', 'freestanding', 'nofloat', 'threads' {
			return true
		}
		else {}
	}

	for define in p.prefs.user_defines {
		if define == name || define.starts_with('${name}=') {
			return true
		}
	}
	return false
}

fn (p &Parser) comptime_value(name string) ?string {
	if value := p.comptime_local_values[name] {
		return value
	}
	if p.is_local_binding(name) {
		return none
	}
	if value := p.comptime_const_values[comptime_const_value_key(p.cur_module, name)] {
		return value
	}
	if p.cur_module != 'builtin' {
		if value := p.comptime_const_values[comptime_const_value_key('builtin', name)] {
			return value
		}
	}
	return none
}

fn comptime_const_value_key(module_name string, name string) string {
	return '${module_name}\n${name}'
}

fn (p &Parser) comptime_node_value(id flat.NodeId) ?string {
	return p.comptime_node_value_depth(id, 0)
}

fn (p &Parser) comptime_node_value_depth(id flat.NodeId, depth int) ?string {
	// Static-value probing must preserve parser recovery for oversized expressions.
	if depth > max_expr_depth || int(id) < 0 || int(id) >= p.a.nodes.len {
		return none
	}
	node := p.a.nodes[int(id)]
	return match node.kind {
		.int_literal, .float_literal, .bool_literal {
			node.value
		}
		.char_literal {
			'`${node.value}`'
		}
		.string_literal {
			if node.children_count == 0 { comptime_cond_quoted_string(node.value) } else { none }
		}
		.ident {
			p.comptime_value(node.value)
		}
		.selector {
			p.comptime_selector_value(node, depth)
		}
		.paren {
			if node.children_count == 1 {
				p.comptime_node_value_depth(p.a.children[int(node.children_start)], depth + 1)
			} else {
				none
			}
		}
		.infix {
			p.comptime_infix_value(node, depth)
		}
		.call {
			p.comptime_call_value(node, depth)
		}
		.index {
			p.comptime_string_slice_value(node, depth)
		}
		.in_expr {
			p.comptime_string_in_value(node, depth)
		}
		.prefix {
			p.comptime_bool_not_value(node, depth)
		}
		else {
			none
		}
	}
}

fn (p &Parser) comptime_selector_value(node flat.Node, depth int) ?string {
	if node.children_count != 1 {
		return none
	}
	base := p.a.child_node(&node, 0)
	if node.value == 'len' {
		value := p.comptime_node_value_depth(p.a.child(&node, 0), depth + 1)?
		if comptime_value_is_string(value) { return comptime_cond_value(value).len.str() }
	}
	if base.kind == .ident {
		if p.is_local_binding(base.value) { return none }
		module_name := p.comptime_string_imports[base.value] or { base.value }
		if value := p.comptime_const_values[comptime_const_value_key(module_name, node.value)] {
			return value
		}
	}
	if base.kind == .ident && base.value == 'os' {
		return match node.value {
			'path_separator' { comptime_cond_quoted_string(os.path_separator) }
			'path_delimiter' { comptime_cond_quoted_string(os.path_delimiter) }
			else { none }
		}
	}
	return none
}

fn (p &Parser) comptime_call_value(node flat.Node, depth int) ?string {
	if value := p.comptime_string_call_value(node, depth) { return value }
	return p.comptime_join_path_value(node, depth)
}

fn (p &Parser) comptime_bool_not_value(node flat.Node, depth int) ?string {
	if node.op != .not || node.children_count != 1 { return none }
	value := p.comptime_node_value_depth(p.a.child(&node, 0), depth + 1)?
	if value !in ['true', 'false'] { return none }
	return (value == 'false').str()
}

fn (p &Parser) comptime_string_in_value(node flat.Node, depth int) ?string {
	if node.children_count != 2 { return none }
	needle := p.comptime_node_value_depth(p.a.child(&node, 0), depth + 1)?
	if !comptime_value_is_string(needle) { return none }
	right := p.a.child_node(&node, 1)
	if right.kind == .array_literal {
		mut found := false
		for child in p.a.children_of(right) {
			value := p.comptime_node_value_depth(child, depth + 1)?
			if !comptime_value_is_string(value) { return none }
			found = found || comptime_cond_value(value) == comptime_cond_value(needle)
		}
		return found.str()
	}
	value := p.comptime_node_value_depth(p.a.child(&node, 1), depth + 1)?
	if !comptime_value_is_string(value) { return none }
	return comptime_cond_value(value).contains(comptime_cond_value(needle)).str()
}

fn comptime_value_is_string(value string) bool {
	return value.len >= 2 && value[0] in [`'`, `"`] && value[value.len - 1] == value[0]
}

// comptime_infix_value evaluates operations with proven literal operands.
fn (p &Parser) comptime_infix_value(node flat.Node, depth int) ?string {
	if node.children_count != 2 { return none }
	left := p.comptime_node_value_depth(p.a.child(&node, 0), depth + 1)?
	right := p.comptime_node_value_depth(p.a.child(&node, 1), depth + 1)?
	if node.op == .plus {
		return comptime_cond_quoted_string(comptime_cond_value(left) + comptime_cond_value(right))
	}
	if node.op in [.logical_and, .logical_or] {
		if left !in ['true', 'false'] || right !in ['true', 'false'] { return none }
		return if node.op == .logical_and {
			(left == 'true' && right == 'true').str()
		} else {
			(left == 'true' || right == 'true').str()
		}
	}
	if comptime_value_is_string(left) && comptime_value_is_string(right) {
		a := comptime_cond_value(left)
		b := comptime_cond_value(right)
		return match node.op {
			.eq { (a == b).str() }
			.ne { (a != b).str() }
			.lt { (a < b).str() }
			.le { (a <= b).str() }
			.gt { (a > b).str() }
			.ge { (a >= b).str() }
			else { none }
		}
	}
	if left in ['true', 'false'] && right in ['true', 'false'] {
		return match node.op {
			.eq { (left == right).str() }
			.ne { (left != right).str() }
			else { none }
		}
	}
	a := comptime_int_literal_value(left) or { return none }
	b := comptime_int_literal_value(right) or { return none }
	return match node.op {
		.eq { (a == b).str() }
		.ne { (a != b).str() }
		.lt { (a < b).str() }
		.le { (a <= b).str() }
		.gt { (a > b).str() }
		.ge { (a >= b).str() }
		else { none }
	}
}

// comptime_int_literal_value parses an integer literal of a comptime condition. Without a
// `0b`, `0o` or `0x` prefix it is decimal, as in V, so `010` is 10 and not octal 8.
fn comptime_int_literal_value(text string) ?i64 {
	base := util.v_literal_parse_base(text)
	digits := if base == 10 && text.contains('_') { text.replace('_', '') } else { text }
	return strconv.parse_int(digits, base, 64) or { return none }
}

fn (p &Parser) comptime_string_call_value(node flat.Node, depth int) ?string {
	if node.children_count == 0 { return none }
	callee := p.a.child_node(&node, 0)
	if callee.kind != .selector || callee.children_count != 1 { return none }
	receiver := p.comptime_node_value_depth(p.a.child(callee, 0), depth + 1)?
	if !comptime_value_is_string(receiver) { return none }
	mut args := []string{}
	for i in 1 .. node.children_count {
		arg := p.comptime_node_value_depth(p.a.child(&node, i), depth + 1)?
		if !comptime_value_is_string(arg) { return none }
		args << comptime_cond_value(arg)
	}
	result := util.comptime_string_scalar(comptime_cond_value(receiver), callee.value, args)?
	return if result.typ == flat.source_type_string {
		comptime_cond_quoted_string(result.value)
	} else {
		result.value
	}
}

fn (p &Parser) comptime_string_slice_value(node flat.Node, depth int) ?string {
	if node.value != 'range' || node.children_count !in [2, 3] { return none }
	base := p.comptime_node_value_depth(p.a.child(&node, 0), depth + 1)?
	if !comptime_value_is_string(base) { return none }
	value := comptime_cond_value(base)
	low := p.comptime_node_value_depth(p.a.child(&node, 1), depth + 1)?
	start := util.comptime_string_bound(low)?
	mut high := value.len
	if node.children_count == 3 {
		bound := p.comptime_node_value_depth(p.a.child(&node, 2), depth + 1)?
		high = util.comptime_string_bound(bound)?
	}
	if start < 0 || high < start || high > value.len { return none }
	return comptime_cond_quoted_string(value[int(start)..high])
}

// Fold known string and integer ordering conditions before collecting declarations in their selected branch.
// Unknown operands stay deferred; the probe neither executes calls nor mutates the source AST.
fn (p &Parser) fold_comptime_scalar_condition(cond string) ?string {
	if !comptime_cond_has_string_operation(cond) && !cond.contains('<') && !cond.contains('>') {
		return none
	}
	return p.comptime_scalar_condition_literal(cond)
}

fn (p &Parser) comptime_scalar_condition_literal(cond string) ?string {
	mut probe := Parser.new(p.prefs)
	probe.cur_module = p.cur_module
	probe.comptime_const_values = p.comptime_const_values.clone()
	probe.comptime_local_values = p.comptime_local_values.clone()
	probe.local_binding_counts = p.local_binding_counts.clone()
	probe.comptime_string_imports = p.comptime_string_imports.clone()
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file('<comptime string condition>', cond.len)
	file.index_line_starts(cond)
	probe.a.source_buffers << cond
	probe.s.init(file, cond)
	probe.next()
	id := probe.expr(.lowest)
	if probe.diagnostics.len > 0 || probe.tok !in [.eof, .semicolon] { return none }
	value := probe.comptime_node_value(id)?
	return if value in ['true', 'false'] { value } else { none }
}

// comptime_join_path_value evaluates a compile-time `os.join_path(...)` /
// `os.join_path_single(...)` call so composed path constants using them resolve like
// v1's template path resolver. Returns none for any other call or non-const argument.
fn (p &Parser) comptime_join_path_value(node flat.Node, depth int) ?string {
	if node.children_count < 2 {
		return none
	}
	callee := p.a.nodes[int(p.a.children[int(node.children_start)])]
	if callee.kind != .selector || callee.value !in ['join_path', 'join_path_single'] || callee.children_count < 1 {
		return none
	}
	base := p.a.nodes[int(p.a.children[int(callee.children_start)])]
	if base.kind != .ident || base.value != 'os' {
		return none
	}
	mut parts := []string{}
	for i in 1 .. int(node.children_count) {
		arg_value := p.comptime_node_value_depth(p.a.children[int(node.children_start) + i], depth + 1)?
		parts << comptime_cond_value(arg_value)
	}
	if parts.len == 0 {
		return none
	}
	joined := if callee.value == 'join_path_single' {
		if parts.len != 2 {
			return none
		}
		os.join_path_single(parts[0], parts[1])
	} else if parts.len == 1 {
		parts[0]
	} else {
		os.join_path(parts[0], ...parts[1..])
	}
	return comptime_cond_quoted_string(joined)
}

fn (mut p Parser) begin_comptime_value_scope() {
	p.comptime_value_scopes << p.comptime_value_undos.len
}

// begin_local_binding_scope opens a variable scope; end_local_binding_scope removes the
// bindings declared within it. A name is an in-scope local while its count stays above 0.
fn (mut p Parser) begin_local_binding_scope() {
	p.local_binding_scopes << p.local_binding_undos.len
}

fn (mut p Parser) end_local_binding_scope() {
	if p.local_binding_scopes.len == 0 {
		return
	}
	start := p.local_binding_scopes.pop()
	for i := p.local_binding_undos.len - 1; i >= start; i-- {
		name := p.local_binding_undos[i].name
		count := p.local_binding_counts[name] or { 0 }
		if count <= 1 {
			p.local_binding_counts.delete(name)
		} else {
			p.local_binding_counts[name] = count - 1
		}
	}
	p.local_binding_undos.trim(start)
}

// declare_local_binding records `name` as an in-scope variable/parameter for the current
// local scope, so template closures can tell it apart from a module/top-level function.
// Callers keep the name in AST/source storage until the scope ends.
fn (mut p Parser) declare_local_binding(name string) {
	if name.len == 0 || name == '_' || p.local_binding_scopes.len == 0 {
		return
	}
	$if autofree ? {
		p.local_binding_undos << LocalBindingUndo{
			name: name.clone()
		}
	} $else {
		p.local_binding_undos << LocalBindingUndo{
			name: name
		}
	}
	p.local_binding_counts[name] = (p.local_binding_counts[name] or { 0 }) + 1
}

// is_local_binding reports whether `name` currently names an in-scope local variable or
// parameter (as opposed to a module/top-level function or an unknown name).
fn (p &Parser) is_local_binding(name string) bool {
	return (p.local_binding_counts[name] or { 0 }) > 0
}

// declare_local_binding_node records the identifier `id` (a declaration's left-hand side)
// as an in-scope local binding; non-identifier nodes are ignored.
fn (mut p Parser) declare_local_binding_node(id flat.NodeId) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	if node.kind == .ident {
		p.declare_local_binding(node.value)
	}
}

fn (mut p Parser) end_comptime_value_scope() {
	if p.comptime_value_scopes.len == 0 {
		return
	}
	start := p.comptime_value_scopes.pop()
	for i := p.comptime_value_undos.len - 1; i >= start; i-- {
		undo := p.comptime_value_undos[i]
		if undo.had_value {
			p.comptime_local_values[undo.name] = undo.old_value
		} else {
			p.comptime_local_values.delete(undo.name)
		}
	}
	p.comptime_value_undos.trim(start)
}

fn (mut p Parser) set_comptime_local_value(name string, value string) {
	if name.len == 0 || p.comptime_value_scopes.len == 0 {
		return
	}
	had_value := name in p.comptime_local_values
	old_value := p.comptime_local_values[name]
	p.comptime_value_undos << ComptimeValueUndo{
		name:      name
		old_value: old_value
		had_value: had_value
	}
	p.comptime_local_values[name] = value
}

fn (mut p Parser) forget_comptime_local_value(name string) {
	if name.len == 0 || p.comptime_value_scopes.len == 0 {
		return
	}
	had_value := name in p.comptime_local_values
	old_value := p.comptime_local_values[name]
	if !had_value {
		return
	}
	p.comptime_value_undos << ComptimeValueUndo{
		name:      name
		old_value: old_value
		had_value: true
	}
	p.comptime_local_values.delete(name)
}

fn (mut p Parser) remember_comptime_decl_value(lhs flat.NodeId, rhs flat.NodeId) {
	if int(lhs) < 0 || int(lhs) >= p.a.nodes.len {
		return
	}
	lhs_node := p.a.nodes[int(lhs)]
	if lhs_node.kind != .ident {
		return
	}
	if lhs_node.is_mut {
		p.forget_comptime_local_value(lhs_node.value)
		return
	}
	if value := p.comptime_node_value(rhs) {
		p.set_comptime_local_value(lhs_node.value, value)
	} else {
		p.forget_comptime_local_value(lhs_node.value)
	}
}

fn (mut p Parser) forget_comptime_lhs_value(lhs flat.NodeId) {
	if int(lhs) < 0 || int(lhs) >= p.a.nodes.len {
		return
	}
	lhs_node := p.a.nodes[int(lhs)]
	if lhs_node.kind == .ident {
		p.forget_comptime_local_value(lhs_node.value)
	}
}

fn comptime_cond_value(value string) string {
	clean := value.trim_space()
	if clean.len >= 2 && ((clean[0] == `'` && clean[clean.len - 1] == `'`)
		|| (clean[0] == `"` && clean[clean.len - 1] == `"`)) {
		return unescape_string(clean[1..clean.len - 1])
	}
	if clean.len >= 2 && clean[0] == `\`` && clean[clean.len - 1] == `\`` {
		return unescape_string(clean[1..clean.len - 1])
	}
	return clean
}

// eval_comptime_define_cond evaluates the boolean form of `$d('name', default)`. A builtin
// comptime flag (notably `test`) is intentionally not a `-d` define, so an absent user define
// still uses the supplied default.
fn eval_comptime_define_cond(prefs &pref.Preferences, cond string) ?bool {
	clean := cond.replace(' ', '')
	if !clean.starts_with('\$d(') || !clean.ends_with(')') {
		return none
	}
	inner := clean[3..clean.len - 1]
	comma := inner.index_u8(`,`)
	if comma <= 0 || comma + 1 >= inner.len {
		return none
	}
	name := inner[..comma].trim('\'"')
	if value := prefs.compile_values[name] {
		lower := value.to_lower()
		return lower !in ['', '0', 'false']
	}
	default_value := inner[comma + 1..].to_lower()
	if default_value == 'true' {
		return true
	}
	if default_value == 'false' {
		return false
	}
	return none
}

fn comptime_cond_strip_outer_parens(cond string) string {
	mut c := cond
	for c.len >= 2 && c[0] == `(` && c[c.len - 1] == `)` {
		mut depth := 0
		mut quote := u8(0)
		mut escaped := false
		mut wraps := true
		for i in 0 .. c.len {
			ch := c[i]
			if quote != 0 {
				if escaped {
					escaped = false
					continue
				}
				if ch == `\\` {
					escaped = true
					continue
				}
				if ch == quote {
					quote = 0
				}
				continue
			}
			if ch in [`'`, `"`, `\``] {
				quote = ch
				continue
			}
			if ch == `(` {
				depth++
			} else if ch == `)` {
				depth--
				if depth == 0 && i != c.len - 1 {
					wraps = false
					break
				}
			}
		}
		if !wraps {
			break
		}
		c = c[1..c.len - 1].trim_space()
	}
	return c
}

fn comptime_cond_split_top_level(cond string, op string) (string, string, bool) {
	mut depth := 0
	mut quote := u8(0)
	mut i := 0
	for i < cond.len {
		ch := cond[i]
		if quote != 0 {
			if ch == `\\` && i + 1 < cond.len {
				i += 2
				continue
			}
			if ch == quote {
				quote = 0
			}
			i++
			continue
		}
		if ch in [`'`, `"`, `\``] {
			quote = ch
			i++
			continue
		}
		if ch == `(` {
			depth++
		} else if ch == `)` && depth > 0 {
			depth--
		}
		// Compare in place once the remaining bytes can hold the operator.
		if depth == 0 && op.len <= cond.len - i
			&& unsafe { vmemcmp(cond.str + i, op.str, op.len) } == 0 {
			return cond[..i], cond[i + op.len..], true
		}
		i++
	}
	return '', '', false
}

// pkgconfig_probe_timeout_ms bounds the `pkg-config --exists` probe. The probe
// runs while the parallel parser pool is live, i.e. it starts a child process
// from a multi threaded process; bounding it keeps a child that can never make
// progress a diagnosable error, instead of a compiler that hangs forever.
const pkgconfig_probe_timeout_ms = i64(30000)

fn eval_pkgconfig_cond(cond string) bool {
	name := pkgconfig_name_from_cond(cond)
	if !is_safe_pkgconfig_name(name) {
		return false
	}
	// The module cache keys a source only by the answers its conditions asked for.
	pref.note_pkgconfig_condition(name)
	result := cmdexec.run_with_timeout('pkg-config', ['--exists', name], pkgconfig_probe_timeout_ms)
	return result.exit_code == 0
}

fn is_safe_pkgconfig_name(name string) bool {
	if name.len == 0 || !pkgconfig_name_char_is_alnum(name[0]) {
		return false
	}
	for ch in name {
		if pkgconfig_name_char_is_alnum(ch) || ch == `_` || ch == `-` || ch == `.` || ch == `+` {
			continue
		}
		return false
	}
	return true
}

fn pkgconfig_name_char_is_alnum(ch u8) bool {
	return (ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`) || (ch >= `0` && ch <= `9`)
}

fn pkgconfig_name_from_cond(cond string) string {
	quote1 := cond.index_u8(`'`)
	if quote1 >= 0 {
		rest := cond[quote1 + 1..]
		end := rest.index_u8(`'`)
		if end >= 0 {
			return rest[..end]
		}
	}
	quote2 := cond.index_u8(`"`)
	if quote2 >= 0 {
		rest := cond[quote2 + 1..]
		end := rest.index_u8(`"`)
		if end >= 0 {
			return rest[..end]
		}
	}
	open := cond.index_u8(`(`)
	close := cond.last_index_u8(`)`)
	if open < 0 || close < 0 {
		return ''
	}
	if close <= open {
		return ''
	}
	return cond[open + 1..close].trim_space().trim('\'"')
}

fn (mut p Parser) skip_block() {
	if p.tok != .lcbr {
		return
	}
	start := p.tok_pos
	mut depth := 1
	p.next()
	for depth > 0 && p.tok != .eof {
		if p.tok == .lcbr {
			depth++
		} else if p.tok == .rcbr {
			depth--
		}
		p.next()
	}
	p.accept_skipped_line_directives(start)
}

// skip_block_recording_decl_names skips a block like skip_block, recording each
// name it spells as a possible use of a function or a constant.
fn (mut p Parser) skip_block_recording_decl_names() {
	start := p.tok_pos
	mut depth := 1
	mut scan := p.new_skipped_decl_name_scan()
	p.next()
	for depth > 0 && p.tok != .eof {
		p.record_skipped_decl_name(mut scan)
		if p.tok == .lcbr {
			depth++
		} else if p.tok == .rcbr {
			depth--
		}
		p.next()
	}
	p.accept_skipped_line_directives(start)
}

// SkippedDeclNameScan remembers the tokens before the current one in a skipped
// `$if` branch, so record_skipped_decl_name can tell a member after a dot from a
// bare name.
struct SkippedDeclNameScan {
	own_module string
mut:
	prev_tok  token.Token
	prev_name string
	qualifier string
	// The previous name followed a dot, so it is a member rather than a module.
	prev_name_is_member bool
}

fn (p &Parser) new_skipped_decl_name_scan() SkippedDeclNameScan {
	return SkippedDeclNameScan{
		own_module: if p.cur_module.len > 0 { p.cur_module } else { 'main' }
		prev_tok:   p.tok
	}
}

// record_skipped_decl_name records the current token of a skipped `$if` branch
// when it can name a free function or a constant of this module. It must see
// every token of the branch once, before the parser moves past it.
// Keyword-named calls such as `select()` or `lock()` are scanned as keyword
// tokens, so their spelling is recorded the way keyword_ident_expr reads it.
// A name after a dot is a field, a method or another module's member, and the
// unused checks report none of those; only the module's own qualifier, as in
// `main.helper()`, still names one of its declarations.
fn (mut p Parser) record_skipped_decl_name(mut scan SkippedDeclNameScan) {
	// A name before a dot can be an import alias; the unused-import check reads it.
	if p.tok == .dot && scan.prev_tok == .name && scan.prev_name.len > 0 && !scan.prev_name_is_member {
		p.a.comptime_skipped_qualifiers[flat.comptime_skipped_decl_key(p.cur_file, scan.prev_name)] = true
	}
	if scan.prev_tok != .dot || scan.qualifier == scan.own_module {
		if p.tok == .name {
			p.a.comptime_skipped_decl_names[flat.comptime_skipped_decl_key(p.cur_file, p.lit)] = true
		} else if p.keyword_token_is_ident_expr() {
			p.a.comptime_skipped_decl_names[flat.comptime_skipped_decl_key(p.cur_file, p.tok.str())] = true
		}
	}
	scan.qualifier = if p.tok == .dot { scan.prev_name } else { '' }
	scan.prev_name = if p.tok == .name { p.lit } else { '' }
	scan.prev_name_is_member = p.tok == .name && scan.prev_tok == .dot
	scan.prev_tok = p.tok
}

fn skipped_pipe_starts_lambda(prev_tok token.Token) bool {
	return prev_tok !in [.name, .key_module, .key_shared, .key_type, .number, .string, .char,
		.key_true, .key_false, .key_nil, .key_none, .rpar, .rsbr, .rcbr, .not, .question, .inc,
		.dec]
}

fn skipped_token_can_start_map_type(prev_tok token.Token) bool {
	return prev_tok.is_assignment() || prev_tok.is_infix()
		|| prev_tok in [.lcbr, .semicolon, .comma, .colon, .lpar, .lsbr, .key_return]
}

fn (mut p Parser) skipped_lambda_scope_ends(scope SkippedComptimeLambdaScope, tok token.Token, prev_tok token.Token, paren_depth int, bracket_depth int, brace_depth int) bool {
	if scope.block_depth >= 0 {
		return tok == .rcbr && brace_depth == scope.block_depth
	}
	if paren_depth != scope.paren_depth || bracket_depth != scope.bracket_depth
		|| brace_depth != scope.brace_depth {
		return false
	}
	if tok == .semicolon && p.current_token_is_newline_semicolon() {
		next_tok := p.peek()
		if next_tok == .dot {
			return false
		}
		if next_tok == .lpar && (prev_tok == .name || prev_tok.is_keyword())
			&& p.line_indent_for_pos(p.peek_pos) > p.line_indent_for_pos(scope.body_pos) {
			return false
		}
		if (token_is_infix(next_tok) || next_tok == .key_as) && next_tok != .mul
			&& next_tok != .amp && next_tok != .arrow {
			if next_tok !in [.plus, .minus]
				|| p.line_indent_for_pos(p.peek_pos) > p.line_indent_for_pos(scope.body_pos) {
				return false
			}
		}
	}
	return tok in [.comma, .colon, .semicolon, .rpar, .rsbr, .rcbr]
}

// skip_comptime_block skips the body of a `$if` branch or a `$match` arm this
// build does not take, recording the names it spells. The body is never parsed,
// so without this nothing tells the unused-declaration checks that a parameter,
// a variable, a function or a constant is used there, and they report it on
// every other target.
// Reading them off the token stream is what keeps strings, comments,
// interpolations and operators right. Only tokens the expression parser can
// turn into identifiers are recorded; selector members follow a dot, while
// struct-field and named-argument labels precede a colon, so neither is a local
// reference. Map keys and interpolation expressions can also precede a colon;
// their enclosing brace identifies them as expressions. Only names bound in the
// current lexical scope can refer to a local.
// A plain assignment target is an identifier occurrence, but not a read. Goto
// operands are recorded only in the label namespace, while break and continue
// label operands are not local references. Assembly template symbols are not V
// names; only expressions in its input/output sections are local uses. Function
// literal parameter lists are declarations rather than reads of outer locals.
fn (mut p Parser) skip_comptime_block() {
	if p.tok != .lcbr {
		p.skip_block()
		return
	}
	if p.cur_fn_offset < 0 {
		// A branch outside any function body cannot hide the use of a local,
		// but a const initializer or a declaration there can still use a
		// function or a constant.
		p.skip_block_recording_decl_names()
		return
	}
	prefix := '${p.cur_file}:${p.cur_fn_offset}|'
	mut depth := 1
	mut paren_depth := 0
	mut bracket_depth := 0
	mut prev_tok := p.tok
	mut in_lambda_params := false
	mut lambda_params := []string{}
	mut lambda_scopes := []SkippedComptimeLambdaScope{}
	mut fn_literal := SkippedComptimeFnLiteralState{}
	mut shadowed_names := p.active_lambda_param_counts.clone()
	mut pending_comma_lhs_reads := []string{}
	mut pending_comma_lhs_depth := -1
	mut in_asm_header := false
	mut asm_body_depth := -1
	mut asm_base_paren_depth := 0
	mut asm_section := 0
	mut asm_is_goto := false
	mut expression_colon_braces := [false]
	mut next_lcbr_is_lambda_body := false
	mut map_type_depth := -1
	mut map_type_paren_depth := -1
	mut map_type_bracket_depth := -1
	mut decl_name_scan := p.new_skipped_decl_name_scan()
	start := p.tok_pos
	p.next()
	for depth > 0 && p.tok != .eof {
		p.record_skipped_decl_name(mut decl_name_scan)
		if map_type_depth >= 0 && depth == map_type_depth
			&& paren_depth == map_type_paren_depth && bracket_depth == map_type_bracket_depth
			&& p.tok in [.comma, .semicolon] {
			map_type_depth = -1
		}
		if !in_lambda_params && map_type_depth < 0 && p.tok == .name && p.lit == 'map'
			&& p.peek() == .lsbr
			&& skipped_token_can_start_map_type(prev_tok) {
			map_type_depth = depth
			map_type_paren_depth = paren_depth
			map_type_bracket_depth = bracket_depth
		}
		if pending_comma_lhs_reads.len > 0
			&& (depth != pending_comma_lhs_depth || p.tok in [.semicolon, .rcbr]) {
			for key in pending_comma_lhs_reads {
				p.a.comptime_skipped_read_names[key] = true
			}
			pending_comma_lhs_reads.clear()
		}
		mut skip_asm_token := false
		if asm_body_depth >= 0 {
			skip_asm_token = true
			if asm_section in [1, 2] && paren_depth > asm_base_paren_depth {
				skip_asm_token = false
			}
			if depth == asm_body_depth {
				if asm_is_goto && asm_section == 4 && p.tok == .name {
					p.a.comptime_skipped_goto_labels[prefix + p.lit] = true
				}
				if p.tok == .semicolon && p.tok_pos >= 0 && p.tok_pos < p.s.src.len
					&& p.s.src[p.tok_pos] == `;` {
					asm_section++
				}
				if p.tok == .rcbr {
					asm_body_depth = -1
				}
			}
		} else if in_asm_header {
			skip_asm_token = true
			if p.tok == .key_goto {
				asm_is_goto = true
			} else if p.tok == .lcbr {
				in_asm_header = false
				asm_body_depth = depth + 1
				asm_base_paren_depth = paren_depth
				asm_section = 0
			} else if p.tok in [.semicolon, .rcbr] {
				in_asm_header = false
			}
		} else if p.tok == .key_asm {
			skip_asm_token = true
			in_asm_header = true
			asm_is_goto = false
		}
		for lambda_scopes.len > 0
			&& p.skipped_lambda_scope_ends(lambda_scopes.last(), p.tok, prev_tok, paren_depth, bracket_depth, depth) {
			for name in lambda_scopes.last().names {
				shadowed_names[name]--
			}
			lambda_scopes.delete_last()
		}
		if skip_asm_token {
			// Assembly-only symbols were handled by the section state above.
		} else if fn_literal.in_params {
			if p.tok == .rpar && paren_depth == fn_literal.param_paren_depth {
				fn_literal = SkippedComptimeFnLiteralState{}
			}
		} else if fn_literal.awaiting_params
			&& paren_depth == fn_literal.base_paren_depth
			&& bracket_depth == fn_literal.base_bracket_depth && depth == fn_literal.base_brace_depth
			&& p.tok == .lpar {
			fn_literal.awaiting_params = false
			fn_literal.in_params = true
			fn_literal.param_paren_depth = paren_depth + 1
		} else if fn_literal.awaiting_params
			&& paren_depth == fn_literal.base_paren_depth
			&& bracket_depth == fn_literal.base_bracket_depth && depth == fn_literal.base_brace_depth
			&& p.tok in [.comma, .semicolon, .rcbr] {
			fn_literal = SkippedComptimeFnLiteralState{}
		} else if p.tok == .key_fn && p.peek() in [.lpar, .lsbr] {
			fn_literal = SkippedComptimeFnLiteralState{
				awaiting_params:    true
				base_paren_depth:   paren_depth
				base_bracket_depth: bracket_depth
				base_brace_depth:   depth
			}
		} else if in_lambda_params {
			if p.tok == .pipe {
				in_lambda_params = false
				body_tok := p.peek()
				next_lcbr_is_lambda_body = body_tok == .lcbr
				block_depth := if body_tok == .lcbr { depth + 1 } else { -1 }
				lambda_scopes << SkippedComptimeLambdaScope{
					names:         lambda_params.clone()
					paren_depth:   paren_depth
					bracket_depth: bracket_depth
					brace_depth:   depth
					block_depth:   block_depth
					body_pos:      p.peek_pos
				}
				for name in lambda_params {
					shadowed_names[name]++
				}
			} else if p.tok != .key_mut && p.tok_can_be_decl_name() {
				lambda_params << p.lit
			}
		} else if p.tok == .pipe && skipped_pipe_starts_lambda(prev_tok) {
			in_lambda_params = true
			lambda_params = []string{}
		} else if p.tok == .logical_or && skipped_pipe_starts_lambda(prev_tok) {
			next_lcbr_is_lambda_body = p.peek() == .lcbr
		} else if prev_tok == .key_goto && p.tok == .name {
			p.a.comptime_skipped_goto_labels[prefix + p.lit] = true
		} else if prev_tok != .dot && prev_tok !in [.key_goto, .key_break, .key_continue]
			&& (p.tok == .name || p.keyword_token_is_ident_expr())
			&& (p.peek() != .colon || expression_colon_braces.last())
			&& shadowed_names[p.lit] == 0 && p.is_local_binding(p.lit) {
			key := prefix + p.lit
			is_direct_lhs_name := prev_tok !in [.mul, .power]
			p.a.comptime_skipped_names[key] = true
			if is_direct_lhs_name && paren_depth == 0 && bracket_depth == 0
				&& p.peek() == .comma {
				if pending_comma_lhs_reads.len == 0 {
					pending_comma_lhs_depth = depth
				}
				if depth == pending_comma_lhs_depth {
					pending_comma_lhs_reads << key
				} else {
					p.a.comptime_skipped_read_names[key] = true
				}
			} else if !(is_direct_lhs_name && paren_depth == 0 && bracket_depth == 0
				&& p.peek() == .assign) {
				p.a.comptime_skipped_read_names[key] = true
			}
		} else if p.tok == .assign && paren_depth == 0 && bracket_depth == 0
			&& depth == pending_comma_lhs_depth {
			pending_comma_lhs_reads.clear()
		}
		match p.tok {
			.lcbr {
				is_map_literal := (map_type_depth == depth
					&& map_type_paren_depth == paren_depth
					&& map_type_bracket_depth == bracket_depth) || prev_tok.is_assignment()
					|| (prev_tok.is_infix() && !next_lcbr_is_lambda_body)
					|| prev_tok in [.comma, .colon, .lpar, .lsbr, .key_return]
				expression_colon_braces << (prev_tok == .str_dollar || is_map_literal)
				next_lcbr_is_lambda_body = false
				map_type_depth = -1
				depth++
			}
			.rcbr {
				depth--
				expression_colon_braces.delete_last()
			}
			.lpar { paren_depth++ }
			.rpar { paren_depth-- }
			.lsbr { bracket_depth++ }
			.rsbr { bracket_depth-- }
			else {}
		}
		prev_tok = p.tok
		p.next()
	}
	for key in pending_comma_lhs_reads {
		p.a.comptime_skipped_read_names[key] = true
	}
	p.accept_skipped_line_directives(start)
}

fn (mut p Parser) skip_brackets() {
	if p.tok != .lsbr {
		return
	}
	mut depth := 1
	p.next()
	for depth > 0 && p.tok != .eof {
		if p.tok == .lsbr {
			depth++
		} else if p.tok == .rsbr {
			depth--
		}
		p.next()
	}
}

// named_constraints returns the constraints of a list of type parameters when
// one of them names one, and no list otherwise: the payload of a declaration
// without constraints stays as it was.
fn named_constraints(constraints []u32) []u32 {
	for constraint in constraints {
		if constraint != 0 {
			return constraints
		}
	}
	return []u32{}
}

fn (mut p Parser) parse_generic_param_names() []string {
	names, _ := p.parse_generic_params()
	return names
}

// parse_generic_params returns the names of the type parameters of `[T, U X]`,
// and the constraint each one names: a type name, qualified by its module or
// not, with type arguments or not; zero when it names none.
fn (mut p Parser) parse_generic_params() ([]string, []u32) {
	mut names := []string{}
	mut constraints := []u32{}
	if p.tok != .lsbr {
		return names, constraints
	}
	mut depth := 1
	mut expect_name := true
	p.next()
	for depth > 0 && p.tok != .eof {
		if p.tok == .lsbr {
			depth++
			expect_name = false
		} else if p.tok == .rsbr {
			depth--
			if depth == 0 {
				p.next()
				break
			}
		} else if depth == 1 {
			if p.tok == .comma {
				expect_name = true
			} else if expect_name && p.tok == .lifetime {
				p.parsed_lifetime_names << flat.source_type_id(p.lit[1..])
				if p.prefs.is_fmt {
					names << p.lit
					constraints << u32(0)
				}
				expect_name = false
			} else if expect_name && p.tok == .xor {
				p.record_diagnostic_span("lifetime parameters use apostrophes (for example 'a), not ^", p.tok_pos,
					p.tok_end)
				expect_name = false
			} else if expect_name && p.tok == .name {
				name := p.lit
				// What follows a name reported already is skipped, as it was
				// before constraints: `Hashable[K]` is one error.
				name_is_valid := name !in names && names.len < 9 && name.len == 1
					&& !(name[0] >= `a` && name[0] <= `z`)
				if !p.prefs.is_fmt && name in names {
					p.record_diagnostic_span('duplicated generic parameter `${name}`', p.tok_pos,
						p.tok_end)
				} else if !p.prefs.is_fmt && names.len >= 9 {
					p.record_diagnostic_span('cannot have more than 9 generic parameters', p.tok_pos,
						p.tok_end)
				} else if !p.prefs.is_fmt && name.len != 1 {
					p.record_diagnostic_span('generic parameter name needs to be exactly one char',
						p.tok_pos, p.tok_end)
				} else if !p.prefs.is_fmt && name[0] >= `a` && name[0] <= `z` {
					p.record_diagnostic_span('generic parameter needs to be uppercase', p.tok_pos,
						p.tok_end)
				}
				names << name
				expect_name = false
				p.next()
				if !name_is_valid {
					constraints << u32(0)
					continue
				}
				constraints << p.parse_generic_constraint()
				if p.tok != .comma && p.tok != .rsbr && p.tok != .eof {
					p.record_diagnostic_span('unexpected token `${p.s.src[p.tok_pos..p.tok_end]}`, expecting `,` or `]`',
						p.tok_pos, p.tok_end)
				}
				// The `,` or the `]` after the constraint is the loop's.
				continue
			} else {
				expect_name = false
			}
		}
		p.next()
	}
	return names, constraints
}

// parse_generic_constraint returns the constraint written after the name of a
// type parameter, `Named`, `mod.Named` or `Box[int]`, as a source spelling ID; zero
// when none is.
fn (mut p Parser) parse_generic_constraint() u32 {
	if p.tok != .name {
		return 0
	}
	start := p.tok_pos
	p.next()
	for p.tok == .dot && p.peek() == .name {
		p.next()
		p.next()
	}
	if p.tok == .lsbr {
		mut depth := 0
		for p.tok != .eof {
			if p.tok == .lsbr {
				depth++
			} else if p.tok == .rsbr {
				depth--
			}
			p.next()
			if depth == 0 {
				break
			}
		}
	}
	return flat.source_type_id(p.s.src[start..p.prev_tok_end])
}

fn (mut p Parser) skip_parens() {
	if p.tok != .lpar {
		return
	}
	mut depth := 1
	p.next()
	for depth > 0 && p.tok != .eof {
		if p.tok == .lpar {
			depth++
		} else if p.tok == .rpar {
			depth--
		}
		p.next()
	}
}

// Consume a complete literal name. Reject partial names such as 'a' + 'b'.
fn (mut p Parser) parse_comptime_literal_name(caller string) ?string {
	start := p.tok_pos
	end := p.tok_end
	if p.tok == .string {
		name := strip_quotes(p.lit)
		p.next()
		if p.current_token_is_newline_semicolon() && p.peek_is(.rpar) {
			p.next()
		}
		if p.tok in [.rpar, .comma, .eof] {
			return name
		}
	}
	p.record_diagnostic_span('`${caller}` expects a string literal name', start, end)
	p.skip_defer_result_arguments()
	return none
}

fn (mut p Parser) parse_comptime_expr() flat.NodeId {
	if p.peek() == .key_for {
		return p.parse_comptime_if()
	}
	dollar_pos := p.tok_pos
	p.next() // skip $
	if p.tok == .key_struct && p.peek() == .lpar {
		if !p.inside_type_fn && !p.prefs.is_fmt {
			p.record_diagnostic('`$struct()` requires a compile-time function returning `type`', dollar_pos)
		}
		p.next()
		return p.add_node(flat.Node{ kind: .ident, value: '$struct', pos: p.span_to(dollar_pos) })
	}
	if p.prefs.is_fmt
		&& p.tok in [.key_typeof, .key_sizeof, .key_isreftype, .key_offsetof, .key_dump] {
		return p.parse_formatter_comptime_call(dollar_pos)
	}
	match p.tok {
		.key_typeof {
			return p.typeof_expr()
		}
		.key_sizeof {
			return p.sizeof_expr()
		}
		.key_isreftype {
			return p.isreftype_expr()
		}
		.key_offsetof {
			return p.offsetof_expr()
		}
		.key_dump {
			return p.dump_expr()
		}
		else {}
	}
	if p.prefs.is_fmt && p.formatter_comptime_call_starts() {
		return p.parse_formatter_comptime_call(dollar_pos)
	}
	if p.tok == .name && p.lit == 'comptime' {
		p.next()
		mut value := flat.empty_node
		if p.tok == .lcbr {
			value = p.block_stmt()
			mut block := p.a.nodes[int(value)]
			block.value = 'comptime'
			block.pos = p.span_to(dollar_pos)
			p.a.nodes[int(value)] = block
			if p.prefs.is_fmt {
				return value
			}
			if block.children_count == 0 {
				p.record_diagnostic('`$comptime` block requires a final expression', dollar_pos)
			} else {
				last := p.a.child_node(&block, block.children_count - 1)
				if last.kind !in [.expr_stmt, .if_expr, .match_stmt] {
					p.record_diagnostic('`$comptime` block requires a final expression', last.pos.offset)
				}
			}
		} else {
			if p.tok != .lpar {
				p.record_diagnostic('expected `(` or `{` after `$comptime`', p.tok_pos)
				return flat.empty_node
			}
			p.next()
			if p.tok == .rpar {
				p.record_diagnostic('`$comptime` requires one expression', p.tok_pos)
				p.next()
				return flat.empty_node
			}
			value = p.expr(.lowest)
			if p.tok == .comma {
				p.record_diagnostic('`$comptime` accepts exactly one expression', p.tok_pos)
				for p.tok !in [.rpar, .eof] {
					p.next()
				}
			} else if p.tok != .rpar {
				p.record_diagnostic('expected `)` after compile-time expression', p.tok_pos)
			}
			p.check(.rpar)
		}
		return p.add_node(flat.Node{
			kind:           .paren
			value:          '__v_comptime'
			children_start: p.add_child(value)
			children_count: 1
			pos:            p.span_to(dollar_pos)
		})
	}
	if p.tok == .key_if || (p.tok == .name && p.lit == 'if') {
		return p.parse_comptime_if_expr_after_if(dollar_pos)
	}
	if p.tok == .key_match || (p.tok == .name && p.lit == 'match') {
		if p.prefs.is_fmt {
			return p.parse_formatter_comptime_match(dollar_pos)
		}
		return p.parse_comptime_match(false, true)
	}
	if p.tok == .name && p.lit == 'd' {
		p.next()
		if p.tok != .lpar {
			p.record_diagnostic('`$d` requires a name and a default value', dollar_pos)
			return p.add(flat.NodeKind.empty)
		}
		p.next()
		define_name := if p.tok in [.rpar, .eof] {
			''
		} else {
			p.parse_comptime_literal_name('$d') or { return p.add(flat.NodeKind.empty) }
		}
		if p.tok == .comma {
			p.next()
			if p.tok in [.rpar, .eof] {
				p.record_diagnostic('`$d` requires a name and a default value', dollar_pos)
				p.check(.rpar)
				return p.add(flat.NodeKind.empty)
			}
			mut value_expr := p.expr(.lowest)
			default := p.a.node(value_expr)
			if value := p.prefs.compile_values[define_name] {
				if default.kind in [.bool_literal, .char_literal, .float_literal, .string_literal,
					.int_literal] {
					resolved := resolve_comptime_define_literal(default, value) or {
						p.record_diagnostic(err.msg(), dollar_pos)
						*default
					}
					value_expr = p.a.add_node(resolved)
				}
			}
			for p.tok != .rpar && p.tok != .eof {
				p.next()
			}
			p.check(.rpar)
			return p.add_node(flat.Node{
				kind:           .paren
				value:          '__v_comptime_d'
				children_start: p.add_child(value_expr)
				children_count: 1
				pos:            p.span_to(dollar_pos)
			})
		}
		p.record_diagnostic('`$d` requires a name and a default value', dollar_pos)
		p.check(.rpar)
		return p.add(flat.NodeKind.empty)
	}
	if p.tok == .name && p.lit == 'res' {
		p.next()
		mut defer_index := -1
		invalid_context := p.defer_depth == 0 || !p.defer_result_allowed
		if p.tok != .lpar {
			p.record_diagnostic('expected `(` after `\$res`', p.tok_pos)
		} else {
			p.next()
			if p.tok != .rpar && p.tok != .eof {
				if p.tok == .number {
					index_pos := p.tok_pos
					index_text := p.lit
					p.next()
					if parsed_index := defer_result_index_literal(index_text) {
						defer_index = parsed_index
					} else {
						p.record_diagnostic('`res` index must be a non-negative integer literal', index_pos)
					}
					if p.tok != .rpar {
						p.record_diagnostic('expected `)` immediately after the `\$res` index', p.tok_pos)
						p.skip_defer_result_arguments()
					} else {
						p.next()
					}
				} else {
					p.record_diagnostic('`res` index must be a non-negative integer literal', p.tok_pos)
					p.skip_defer_result_arguments()
				}
			} else {
				p.check(.rpar)
			}
		}
		res_pos := p.span_to(dollar_pos)
		if p.defer_depth == 0 && !p.prefs.is_fmt {
			p.record_diagnostic_span('`res` can only be used in defer blocks', res_pos.offset, res_pos.end)
		} else if p.defer_depth > 0 && !p.defer_result_allowed && !p.prefs.is_fmt {
			p.record_diagnostic_span('`res` can only be used in function-exit defer blocks', res_pos.offset, res_pos.end)
		}
		return p.add_node(flat.Node{
			kind:  .defer_result
			value: if defer_index < 0 { '' } else { defer_index.str() }
			typ:   (if invalid_context { parser_invalid_source_type } else { u32(0) })
			pos:   res_pos
		})
	}
	if p.tok == .name && p.lit == 'env' {
		// $env('NAME') evaluates an environment variable at compile time and
		// becomes a plain string literal (empty when the variable is unset).
		p.next() // skip 'env'
		mut env_val := ''
		if p.tok == .lpar {
			p.next() // skip (
			name := p.parse_comptime_literal_name('$env') or { return p.add(flat.NodeKind.empty) }
			env_val = pref.macos_v_caller_env_value(name)
			for p.tok != .rpar && p.tok != .eof {
				p.next()
			}
			p.check(.rpar)
		}
		return p.add_val_id(5, env_val)
	}
	if p.tok == .name && p.lit == 'embed_file' {
		return p.parse_embed_file_expr(dollar_pos)
	}
	if p.tok == .name && p.lit in ['embed_dir', 'embed_files'] {
		is_glob := p.lit == 'embed_files'
		return p.parse_embed_dir_expr(dollar_pos, is_glob)
	}
	if p.tok == .name && p.lit == 'vml' {
		return p.parse_removed_vml_expr(dollar_pos)
	}
	if p.tok == .name && p.lit in ['zero', 'new'] {
		name := p.lit
		p.next()
		if p.tok != .lpar {
			return flat.empty_node
		}
		p.next()
		type_expr := p.parse_comptime_type_arg()
		p.check(.rpar)
		return p.a.add_node(flat.Node{
			kind:           .string_literal
			value:          '__v_comptime_${name}'
			typ:            flat.source_type_string
			children_start: p.add_child(type_expr)
			children_count: 1
		})
	}
	// `$tmpl('path')` renders a template to a string; `$veb.html([...])` renders
	// a veb HTML template to a `veb.Result`. Both produce a `.veb_template`
	// placeholder that `expand_veb_template_stmt` (called from parse_block_body)
	// lowers into inline builder statements at the enclosing statement.
	if p.tok == .name && p.lit == 'tmpl' {
		return p.parse_template_expr(.text)
	}
	if p.tok == .name && p.lit == 'html' {
		return p.parse_template_expr(.html)
	}
	if p.tok == .name && p.lit == 'veb' && p.peek() == .dot {
		return p.parse_template_expr(.veb)
	}
	if p.tok == .name && p.peek() in [.lpar, .lsbr, .dot] {
		return p.parse_comptime_fn_call(dollar_pos)
	}
	for p.tok != .semicolon && p.tok != .eof {
		p.next()
	}
	// Unknown comptime expression: return an empty string literal rather than
	// `empty_node`, so consumers (e.g. const initializers) never store an
	// invalid (-1) child node.
	return p.add_val_id(5, '')
}

// `$vml(path)` used to compile a VML document. VML now belongs to ui2's own
// generator; report the removal instead of letting the call fall through to the
// unknown comptime expression, which would silently produce an empty string.
fn (mut p Parser) parse_removed_vml_expr(dollar_pos int) flat.NodeId {
	p.next() // skip 'vml'
	if p.tok == .lpar {
		p.next()
		p.skip_defer_result_arguments()
	}
	pos := p.span_to(dollar_pos)
	p.record_diagnostic_span('`\$vml` has been removed; generate V from VML with `ui2 gen` instead',
		pos.offset, pos.end)
	return p.add_node(flat.Node{
		kind:  .ident
		value: '__v_removed_vml'
		typ:   flat.source_type_id('invalid')
		pos:   pos
	})
}

// parse_comptime_fn_call parses `$name(args)`, a call evaluated during
// compilation. It is the same as `$comptime(name(args))`.
fn (mut p Parser) parse_comptime_fn_call(dollar_pos int) flat.NodeId {
	if p.prefs.is_fmt {
		return p.parse_formatter_comptime_call(dollar_pos)
	}
	call := p.expr(.highest)
	return p.add_node(flat.Node{
		kind:           .paren
		value:          '__v_comptime'
		children_start: p.add_child(call)
		children_count: 1
		pos:            p.span_to(dollar_pos)
	})
}

fn (mut p Parser) formatter_comptime_call_starts() bool {
	return p.tok == .name && (p.peek() == .lpar || (p.lit == 'veb' && p.peek() == .dot))
}

fn (mut p Parser) parse_formatter_comptime_call(start int) flat.NodeId {
	mut depth := 0
	mut saw_lpar := false
	for p.tok != .eof {
		if p.tok == .lpar {
			depth++
			saw_lpar = true
		} else if p.tok == .rpar && saw_lpar {
			depth--
			p.next()
			if depth == 0 {
				break
			}
			continue
		}
		p.next()
	}
	end := clamp_source_offset(p.prev_tok_end, p.s.src.len)
	return p.a.add_node(flat.Node{
		kind:  .ident
		value: p.s.src[start..end]
		pos:   token.new_span(p.cur_file_id, start, end)
	})
}

fn (mut p Parser) parse_formatter_comptime_match(start int) flat.NodeId {
	mut depth := 0
	mut saw_body := false
	for p.tok != .eof {
		if p.tok == .lcbr {
			depth++
			saw_body = true
		} else if p.tok == .rcbr && saw_body {
			depth--
			p.next()
			if depth == 0 {
				break
			}
			continue
		}
		p.next()
	}
	// vfmt keeps the source of the match as it is, `#line` directives included.
	p.accept_skipped_line_directives(start)
	end := clamp_source_offset(p.prev_tok_end, p.s.src.len)
	source := p.s.src[start..end]
	id := p.a.add_node(flat.Node{
		kind:  .ident
		value: source
		typ:   flat.source_type_id('__v_formatter_raw')
		pos:   token.new_span(p.cur_file_id, start, end)
	})
	p.a.formatter_sources[int(id)] = source
	return id
}

fn resolve_comptime_define_literal(default &flat.Node, value string) !flat.Node {
	match default.kind {
		.bool_literal {
			if value !in ['true', 'false'] {
				return error('bool literal `true` or `false` expected, found "${value}"')
			}
		}
		.char_literal {
			if value.starts_with('\\') {
				if value.len <= 1 {
					return error('empty escape sequence found')
				}
				if !util.is_escape_sequence(value[1]) {
					return error('char literal escape sequence expected, found "${value}"')
				}
			} else if value.len != 1 {
				return error('char literal expected, found "${value}"')
			}
		}
		.float_literal {
			if value.count('.') != 1 {
				return error('f64 literal expected, found "${value}"')
			}
		}
		.int_literal {
			if !value.is_int() {
				return error('i64 literal expected, found "${value}"')
			}
		}
		.string_literal {}
		else {
			return error('expected pure literal, found "${value}"')
		}
	}
	mut resolved := *default
	resolved.value = value
	return resolved
}

fn defer_result_index_literal(value string) ?int {
	if is_float_number_literal(value) {
		return none
	}
	parsed := strconv.common_parse_int(value.replace('_', ''), util.v_literal_parse_base(value), 64, true, true) or { return none }
	if parsed < 0 || parsed > i64(max_i32) {
		return none
	}
	return int(parsed)
}

fn (mut p Parser) skip_defer_result_arguments() {
	mut nested_parens := 0
	for p.tok != .eof {
		if p.tok == .lpar {
			nested_parens++
		} else if p.tok == .rpar {
			if nested_parens == 0 {
				p.next()
				return
			}
			nested_parens--
		}
		p.next()
	}
}

fn (mut p Parser) parse_comptime_type_arg() flat.NodeId {
	if p.tok in [.question, .not, .amp, .and] {
		typ := p.parse_type_name()
		if p.tok == .lcbr && p.peek() == .rcbr {
			p.next()
			p.check(.rcbr)
		}
		return p.add_node(flat.Node{
			kind:         .ident
			source_value: typ
		})
	}
	if p.tok == .lsbr && p.peek() != .rsbr {
		typ := p.parse_type_name()
		if p.tok == .lcbr && p.peek() == .rcbr {
			p.next()
			p.check(.rcbr)
		}
		return p.add_node(flat.Node{
			kind:         .ident
			source_value: typ
		})
	}
	if p.tok == .name && p.peek() == .lsbr {
		typ := p.parse_type_name()
		if p.tok == .lcbr && p.peek() == .rcbr {
			p.next()
			p.check(.rcbr)
		}
		return p.add_node(flat.Node{
			kind:         .ident
			source_value: typ
		})
	}
	if p.tok != .lsbr || p.peek() != .rsbr {
		if p.can_start_type_name() && p.comptime_type_arg_has_empty_literal_suffix() {
			typ := p.parse_type_name()
			if p.tok == .lcbr && p.peek() == .rcbr {
				p.next()
				p.check(.rcbr)
			}
			return p.add_node(flat.Node{
				kind:         .ident
				source_value: typ
			})
		}
		id := p.expr(.lowest)
		node := p.a.node(id)
		if node.kind == .ident && is_builtin_type(node.value_text())
			&& !p.is_local_binding(node.value_text()) {
			p.a.nodes[int(id)].set_source_value_id(node.source_value_id())
		}
		return id
	}
	p.next() // skip `[` in `[]T`
	p.check(.rsbr)
	mut elem := flat.empty_node
	if p.tok in [.question, .not, .amp, .and] || (p.tok == .lsbr && p.peek() == .rsbr) {
		elem = p.parse_comptime_type_arg()
	} else if p.tok == .name {
		elem = p.add_node(flat.Node{
			kind:         .ident
			source_value: p.parse_type_name()
		})
	} else {
		elem = p.prefix_expr(false)
		for p.tok == .dot {
			elem = p.selector_or_method(elem)
		}
	}
	if p.tok == .lcbr && p.peek() == .rcbr {
		p.next()
		p.check(.rcbr)
	}
	return p.add_node(flat.Node{
		kind:           .array_init
		source_value:   flat.source_type_id('__v_comptime_type_array')
		children_start: p.add_child(elem)
		children_count: 1
	})
}

fn (mut p Parser) comptime_type_arg_has_empty_literal_suffix() bool {
	mut look := scanner.new_scanner(p.prefs, .normal)
	look.init(p.s.current_file(), p.s.src)
	look.offset = p.tok_pos
	look.pos = p.tok_pos
	mut bracket_depth := 0
	mut paren_depth := 0
	for {
		tok := look.scan()
		match tok {
			.eof {
				return false
			}
			.lsbr {
				bracket_depth++
			}
			.rsbr {
				if bracket_depth > 0 {
					bracket_depth--
				}
			}
			.lpar {
				paren_depth++
			}
			.rpar {
				if paren_depth == 0 && bracket_depth == 0 {
					return false
				}
				if paren_depth > 0 {
					paren_depth--
				}
			}
			.lcbr {
				if bracket_depth == 0 && paren_depth == 0 {
					return look.scan() == .rcbr
				}
			}
			else {}
		}
	}
	return false
}

fn (mut p Parser) parse_embed_file_expr(embed_start int) flat.NodeId {
	p.next() // skip embed_file
	if p.tok != .lpar {
		return flat.empty_node
	}
	p.next()
	mut rel_path := ''
	mut path_expr := flat.empty_node
	mut compression_type := 'none'
	if p.tok == .string {
		rel_path = strip_quotes(p.lit)
		p.next()
	} else if p.tok == .name && p.lit == '@FILE' {
		rel_path = if os.is_abs_path(p.cur_file) { p.cur_file } else { os.real_path(p.cur_file) }
		p.next()
	} else {
		path_expr = p.expr(.lowest)
		if value := p.comptime_node_value(path_expr) {
			rel_path = comptime_cond_value(value)
		}
	}
	if p.tok == .comma {
		p.next()
		if p.tok == .dot {
			p.next()
		}
		if p.tok == .name {
			compression_type = p.lit
			p.next()
		}
	}
	for p.tok != .rpar && p.tok != .eof {
		p.next()
	}
	p.check(.rpar)
	apath := p.embed_file_abs_path(rel_path)
	len := if apath.len > 0 && os.is_file(apath) { int(os.file_size(apath)) } else { 0 }
	path_value := if int(path_expr) >= 0 { path_expr } else { p.add_val_id(5, rel_path) }
	// An embedded payload is never re-read from disk, so its absolute path would
	// only leak the build machine's layout into the binary.
	needs_runtime_path := !p.embed_file_payload_is_embedded()
	mut field_ids := [
		p.embed_file_field('path', path_value),
		p.embed_file_field('apath', p.add_val_id(5, if needs_runtime_path { apath } else { '' })),
		p.embed_file_field('len', p.add_val_id(1, len.str())),
	]
	if payload := p.embed_file_payload(apath, compression_type, embed_start) {
		field_ids << p.embed_payload_fields(payload)
	}
	if compression_type !in ['none', 'zlib', 'gzip'] {
		field_ids << p.a.add_node(flat.Node{
			kind:  .directive
			value: 'embed_invalid_compression:${compression_type}'
			pos:   p.span_to(embed_start)
		})
	}
	return p.a.add_node(flat.Node{
		kind:           .struct_init
		source_value:   flat.source_type_id('embed_file.EmbedFileData')
		typ:            flat.source_type_id('embed_file.EmbedFileData')
		children_start: p.add_children(field_ids)
		children_count: flat.child_count(field_ids.len)
		pos:            p.span_to(embed_start)
	})
}

// embed_file_payload_is_embedded reports whether this build carries the embedded
// files' bytes in the binary instead of re-reading them from `apath` at runtime.
// A plain debug build reloads them, to keep rebuilds cheap. Portable `-os cross`
// output cannot do that: `apath` names a directory on the machine that generated
// the snapshot, and the snapshot is compiled and run somewhere else. That is how
// `vc/v.c` bootstraps V, so a portable snapshot always embeds the bytes.
// Freestanding programs have no runtime file reload either, so they always
// carry their payloads, including in development builds.
// A build of the compiler embeds them too. The files it embeds are the C headers
// that it copies into every program, and its source tree changes under it: after
// a `git pull`, the executable that has to rebuild V would otherwise generate C
// from the new headers.
// Android and wasm32 builds embed them too: neither can read the build
// machine's file system at run time.
fn (p &Parser) embed_file_payload_is_embedded() bool {
	mut embed := p.prefs.is_prod || p.prefs.output_cross_c || p.prefs.building_v
		|| 'freestanding' in p.prefs.user_defines
	if p.prefs.target.os == 'android' || p.prefs.target.arch == 'wasm32' {
		// An Android app or a wasm32 program cannot read the compile-time file
		// system: `path` and `apath` name locations on the machine that
		// compiled the program, and the panic in
		// `reload_from_file_at_runtime` would abort it at startup. Embed the
		// bytes, like a portable `-os cross` snapshot does.
		embed = true
	}
	return embed
}

// EmbedPayload is the compile time payload of one embedded file. `data` is an
// embed_payload string literal holding either the file bytes or their compressed
// form when `compression_type` is not 'none'.
struct EmbedPayload {
	data             flat.NodeId
	compression_type string
	compressed_len   int
	// hash is the FNV-1a hash of the uncompressed contents.
	hash u64
}

// embed_file_uncompressed_data materializes the embedded file's bytes into the
// AST, without compression. Development builds, which reload the file from disk,
// get none. It is the plain entry point used by parser tests; the embed
// expressions call embed_file_payload instead.
fn (mut p Parser) embed_file_uncompressed_data(apath string, source_start int) ?flat.NodeId {
	payload := p.embed_file_payload(apath, 'none', source_start) or { return none }
	return payload.data
}

// embed_file_payload materializes an embedded file for this build. When the
// caller asked for compression and the compressed form is smaller, the payload
// holds the compressed bytes and the runtime decoder expands them on first use.
fn (mut p Parser) embed_file_payload(apath string, compression_type string, source_start int) ?EmbedPayload {
	if !p.embed_file_payload_is_embedded() {
		return none
	}
	if apath.len > 0 {
		// The payload has no runtime apath. Reuse the template input marker, so that dependency
		// lists and file watchers still track the source file, also while it is missing.
		p.add_node(flat.veb_template_input_node(apath))
	}
	if apath.len == 0 || !os.is_file(apath) {
		p.record_diagnostic_span('cannot embed file "${apath}": not a regular file', source_start, p.prev_tok_end)
		return none
	}
	mut bytes := os.read_bytes(apath) or {
		p.record_diagnostic_span('cannot embed file "${apath}": ${err.msg()}', source_start, p.prev_tok_end)
		return none
	}
	mut payload_bytes := bytes
	mut stored_compression := 'none'
	mut compressed := []u8{}
	if compression_type == 'zlib' {
		compressed = zlib.compress(bytes) or { []u8{} }
	} else if compression_type == 'gzip' {
		compressed = gzip.compress(bytes) or { []u8{} }
	}
	if compressed.len > 0 && compressed.len < bytes.len {
		payload_bytes = compressed.clone()
		stored_compression = compression_type
	}
	// Flagged, so that the literal table skips it: only the embed codegen reads
	// this node, and an interned copy would repeat the payload verbatim.
	return EmbedPayload{
		data:             p.add_node(flat.Node{
			kind:  .string_literal
			value: payload_bytes.bytestr().clone()
			flags: flat.node_flag_embed_payload
		})
		compression_type: stored_compression
		compressed_len:   if stored_compression == 'none' { 0 } else { payload_bytes.len }
		hash:             fnv1a.sum64(bytes)
	}
}

// embed_payload_fields builds the EmbedFileData fields that carry `payload`.
fn (mut p Parser) embed_payload_fields(payload EmbedPayload) []flat.NodeId {
	if payload.compression_type == 'none' {
		return [
			p.embed_file_field('uncompressed', p.embed_file_payload_cast(payload.data,
				flat.source_type_id('&u8'))),
		]
	}
	return [
		p.embed_file_field('compression_type', p.add_val_id(5, payload.compression_type)),
		p.embed_file_field('compressed_len', p.add_val_id(1, payload.compressed_len.str())),
		p.embed_file_field('compressed', p.embed_file_payload_cast(payload.data,
			flat.source_type_id('&u8'))),
	]
}

// embed_file_payload_cast points the payload field at `payload`. The backend
// decides how the bytes are actually spelled; it only ever produces a `&u8`.
fn (mut p Parser) embed_file_payload_cast(payload flat.NodeId, typ_id u32) flat.NodeId {
	return p.add_node(flat.Node{
		kind:           .cast_expr
		source_value:   typ_id
		typ:            typ_id
		is_mut:         true // marks this compiler-generated trusted embed buffer cast
		children_start: p.add_child(payload)
		children_count: 1
	})
}

fn (mut p Parser) embed_file_field(name string, val flat.NodeId) flat.NodeId {
	return p.add_node(flat.Node{
		kind:           .field_init
		value:          name
		children_start: p.add_child(val)
		children_count: 1
	})
}

fn (p &Parser) embed_file_abs_path(path string) string {
	if path.len == 0 {
		return ''
	}
	mut full_path := path
	if full_path.starts_with('@VEXEROOT/') {
		full_path = os.join_path_single(p.prefs.vroot, full_path['@VEXEROOT/'.len..])
	} else if full_path == '@VEXEROOT' {
		full_path = p.prefs.vroot
	} else if full_path.starts_with('@VMODROOT/') {
		full_path = os.join_path_single(vmod_root_for_file(p.cur_file), full_path['@VMODROOT/'.len..])
	} else if full_path == '@VMODROOT' {
		full_path = vmod_root_for_file(p.cur_file)
	} else if !os.is_abs_path(full_path) {
		full_path = os.join_path_single(os.dir(p.cur_file), full_path)
	}
	if os.exists(full_path) {
		return os.real_path(full_path)
	}
	return full_path
}

fn (mut p Parser) parse_comptime_if_expr() flat.NodeId {
	dollar_start := p.span_start()
	p.next() // skip $
	if p.tok != .key_if && !(p.tok == .name && p.lit == 'if') {
		return flat.empty_node
	}
	return p.parse_comptime_if_expr_after_if(dollar_start)
}

fn (mut p Parser) parse_comptime_if_expr_after_if(dollar_start int) flat.NodeId {
	p.next() // skip if
	mut cond := p.parse_comptime_cond()
	if p.prefs.preserve_comptime_conditionals {
		then_expr := p.parse_comptime_expr_block()
		else_expr := p.parse_comptime_else_expr()
		return p.comptime_if_node_at(cond, then_expr, else_expr, dollar_start)
	}
	cond = p.resolve_comptime_const_values(p.resolve_comptime_at_values(cond))
	// A `$if` *expression* stays resolved here even for portable output. Its
	// branches can have different types (`closure_thunk` is a differently sized
	// fixed array per architecture), which no preprocessor guard around an
	// expression can express. This matches what the bootstrap snapshot has always
	// contained.
	// Whether `threads` is enabled depends on spawn expressions in the completed AST,
	// so expression branches must be retained for the checker/transformer to select.
	if comptime_cond_has_type_test(cond) || comptime_cond_has_type_metadata(cond)
		|| comptime_cond_has_builtin_threads(cond)
		|| p.comptime_cond_needs_loop_var(cond)
		|| p.comptime_cond_references_unresolved_local(cond) {
		cond = p.simplify_deferred_comptime_cond(cond)
		if comptime_cond_has_type_test(cond) || comptime_cond_has_type_metadata(cond)
			|| comptime_cond_has_builtin_threads(cond)
			|| p.comptime_cond_needs_loop_var(cond)
			|| p.comptime_cond_references_unresolved_local(cond) {
			then_expr := p.parse_comptime_expr_block()
			else_expr := p.parse_comptime_else_expr()
			return p.comptime_if_node_at(cond, then_expr, else_expr, dollar_start)
		}
	}
	taken := p.eval_comptime_cond(cond)
	result := if taken {
		selected := p.parse_comptime_expr_block()
		p.skip_comptime_else()
		selected
	} else {
		p.skip_comptime_block()
		p.parse_comptime_else_expr()
	}
	if result == flat.empty_node {
		p.record_diagnostic_span('`$if` expression needs a value in the selected branch or an `$else` fallback', dollar_start, dollar_start + 3)
		return p.add(flat.NodeKind.empty)
	}
	return result
}

fn (mut p Parser) parse_comptime_else_expr() flat.NodeId {
	if p.tok == .semicolon && p.peek() == .dollar {
		p.next()
	}
	if p.tok != .dollar || p.peek() != .key_else {
		return flat.empty_node
	}
	p.next() // skip $
	p.next() // skip else
	if p.tok == .semicolon && p.peek() == .dollar {
		p.next()
	}
	if p.tok == .dollar {
		return p.parse_comptime_if_expr()
	}
	return p.parse_comptime_expr_block()
}

fn (mut p Parser) parse_comptime_expr_block() flat.NodeId {
	if p.tok != .lcbr {
		return flat.empty_node
	}
	block_start := p.span_start()
	ids := p.parse_block_body()
	if p.prefs.is_fmt {
		start := p.add_children(ids)
		return p.a.add_node(flat.Node{
			kind:           .block
			children_start: start
			children_count: flat.child_count(ids.len)
			pos:            p.span_to(block_start)
		})
	}
	if ids.len == 0 {
		return flat.empty_node
	}
	if ids.len > 1 {
		start := p.add_children(ids)
		return p.a.add_node(flat.Node{
			kind:           .block
			children_start: start
			children_count: flat.child_count(ids.len)
		})
	}
	last_id := ids.last()
	last := p.a.nodes[int(last_id)]
	if last.kind == .expr_stmt && last.children_count == 1 {
		return p.a.children[int(last.children_start)]
	}
	return last_id
}

// ==================== statements ====================

// report_fn_decl_inside_fn reports a function declaration in another function's
// body. V has no nested named functions, so this is where a `}` went missing. Only
// the first one is reported: every later declaration in the file is nested too. An
// earlier error in the enclosing function usually already shows where the brace
// went missing (e.g. an unclosed `match`), so it is not repeated then.
fn (mut p Parser) report_fn_decl_inside_fn(start int, end int) {
	if p.unclosed_fn_offset == p.cur_fn_offset {
		return
	}
	p.unclosed_fn_offset = p.cur_fn_offset
	if p.diagnostics.any(it.file == p.cur_file && it.severity !in ['warning:', 'notice:']
		&& int(it.pos.offset) >= p.cur_fn_offset) {
		return
	}
	p.record_diagnostic_span('unexpected function declaration, expecting `}` to close function `${p.cur_fn}`',
		start, end)
}

// method_decl_follows reports whether the `fn (` at the current token starts a
// method declaration, `fn (r T) name(`, `fn (r T) name[U](` or `fn (r T) + (`,
// rather than an anonymous function like `fn (x int) int {`,
// `fn (x int) Box[int] {` or `fn (x int) thread (int, int) {`.
fn (mut p Parser) method_decl_follows() bool {
	if p.peek() != .lpar {
		return false
	}
	mut lookahead := p.s
	// A receiver is never empty, so `fn () ...` is always an anonymous function.
	first := lookahead.scan()
	if first in [.rpar, .lpar] || !scan_past_closing(mut lookahead, .lpar, .rpar) {
		return false
	}
	name := lookahead.scan()
	// No return type starts with an operator, so `fn (a T) + (` is an operator overload.
	if name.is_overloadable() {
		return lookahead.scan() == .lpar
	}
	// `thread` is the one type name that takes a parenthesized operand, so it is
	// an anonymous function's return type there, not a method name.
	if name != .name || lookahead.lit == 'thread' {
		return false
	}
	mut next := lookahead.scan()
	if next == .lsbr {
		if !scan_past_closing(mut lookahead, .lsbr, .rsbr) {
			return false
		}
		next = lookahead.scan()
	}
	return next == .lpar
}

// scan_past_closing advances `s`, positioned just after an `opening` token, past
// its matching `closing` token.
fn scan_past_closing(mut s scanner.Scanner, opening token.Token, closing token.Token) bool {
	mut depth := 1
	for depth > 0 {
		tok := s.scan()
		if tok == .eof {
			return false
		}
		if tok == opening {
			depth++
		} else if tok == closing {
			depth--
		}
	}
	return true
}

fn (mut p Parser) recover_unexpected_rpar() {
	p.record_diagnostic_span('invalid expression: unexpected token `)`', p.tok_pos, p.tok_end)
	for p.tok !in [.semicolon, .rcbr, .eof] {
		p.next()
	}
}

fn (mut p Parser) stmt() flat.NodeId {
	match p.tok {
		.rpar {
			p.recover_unexpected_rpar()
			return flat.empty_node
		}
		.key_return {
			return p.return_stmt()
		}
		.key_if {
			if_id := p.if_stmt()
			if token_is_infix(p.tok) || p.tok in [.key_as, .dot, .lpar, .lsbr]
				|| token_is_postfix(p.tok) || p.tok == .not || p.tok == .key_or
				|| (p.current_token_is_newline_semicolon() && p.peek() == .key_or) {
				expr_id := p.expr_with_lhs(if_id, .lowest)
				if p.tok == .semicolon {
					p.next()
				}
				estart := p.add_child(expr_id)
				return p.add_node_from(flat.Node{
					kind:           .expr_stmt
					children_start: estart
					children_count: 1
				}, expr_id)
			}
			return if_id
		}
		.key_for {
			return p.for_stmt()
		}
		.key_fn {
			next := p.peek()
			if next == .decl_assign {
				return p.recover_keyword_variable_decl()
			}
			if next in [.lpar, .lsbr] {
				if p.cur_fn != '' && p.method_decl_follows() {
					p.report_fn_decl_inside_fn(p.tok_pos, p.tok_end)
					return p.fn_decl()
				}
				return p.assign_or_expr_stmt()
			}
			if p.cur_fn != '' {
				p.report_fn_decl_inside_fn(p.tok_pos, p.tok_end)
			}
			return p.fn_decl()
		}
		.key_struct, .key_union {
			if p.tok == .key_union && p.peek() == .lcbr {
				return p.assign_or_expr_stmt()
			}
			return p.struct_decl()
		}
		.key_const {
			return p.const_decl()
		}
		.key_match {
			next := p.peek()
			if next == .decl_assign {
				return p.recover_keyword_variable_decl()
			}
			if p.keyword_token_is_ident_expr() {
				return p.assign_or_expr_stmt()
			}
			return p.match_stmt(false)
		}
		.key_break {
			kw_pos := p.tok_pos
			p.next()
			mut label := ''
			if p.tok == .name {
				label = p.lit
				p.next()
			}
			if p.tok == .semicolon {
				p.next()
			}
			// Span the statement itself, as `return` does: the parser's current position is
			// already past the `}` of an inline block (`x := f() or { break } // note`), and the
			// formatter would then move the note inside the braces and comment the `}` out.
			return p.add_node(flat.Node{
				kind:  .break_stmt
				value: label
			}.with_pos(p.span_to(kw_pos)))
		}
		.key_continue {
			kw_pos := p.tok_pos
			p.next()
			mut label := ''
			if p.tok == .name {
				label = p.lit
				p.next()
			}
			if p.tok == .semicolon {
				p.next()
			}
			// Span the statement itself, as `return` does: the parser's current position is
			// already past the `}` of an inline block (`x := f() or { continue } // note`), and the
			// formatter would then move the note inside the braces and comment the `}` out.
			return p.add_node(flat.Node{
				kind:  .continue_stmt
				value: label
			}.with_pos(p.span_to(kw_pos)))
		}
		.key_mut {
			mut_start := p.tok_pos
			mut_end := p.tok_end
			p.next()
			if p.tok == .name && p.lit == '_' && !p.prefs.is_fmt {
				p.record_diagnostic_span('cannot use `mut` on `_`', mut_start, mut_end)
			}
			if p.tok == .key_static {
				stmt_id := p.static_decl_stmt()
				p.mark_node_mut(stmt_id)
				return stmt_id
			}
			is_volatile := p.tok == .key_volatile
			if is_volatile {
				p.next()
			}
			stmt_id := p.assign_or_expr_stmt()
			p.mark_node_mut(stmt_id)
			if is_volatile {
				p.mark_node_volatile(stmt_id)
			}
			return stmt_id
		}
		.key_volatile {
			p.next()
			stmt_id := p.assign_or_expr_stmt()
			p.mark_node_volatile(stmt_id)
			return stmt_id
		}
		.key_shared {
			if p.shared_token_is_identifier(false) {
				return p.assign_or_expr_stmt()
			}
			shared_start := p.tok_pos
			shared_end := p.tok_end
			p.next()
			if p.tok == .name && p.lit == '_' && !p.prefs.is_fmt {
				p.record_diagnostic_span('cannot use `shared` on `_`', shared_start, shared_end)
			}
			stmt_id := p.assign_or_expr_stmt()
			p.mark_node_shared(stmt_id)
			return stmt_id
		}
		.key_atomic {
			atomic_start := p.tok_pos
			atomic_end := p.tok_end
			p.next()
			if p.tok == .name && p.lit == '_' && !p.prefs.is_fmt {
				p.record_diagnostic_span('cannot use `atomic` on `_`', atomic_start, atomic_end)
			}
			stmt_id := p.assign_or_expr_stmt()
			p.mark_node_atomic(stmt_id)
			return stmt_id
		}
		.key_static {
			return p.static_decl_stmt()
		}
		.key_pub {
			pub_pos := p.tok_pos
			p.next()
			if p.tok == .key_fn {
				if p.cur_fn != '' {
					p.report_fn_decl_inside_fn(pub_pos, p.tok_end)
				}
				return p.fn_decl()
			}
			if p.tok == .key_struct || p.tok == .key_union {
				return p.struct_decl()
			}
			return p.assign_or_expr_stmt()
		}
		.attribute {
			p.skip_attrs()
			return p.stmt()
		}
		.key_unsafe {
			unsafe_start := p.span_start()
			p.next()
			unsafe_id := p.unsafe_block_stmt(unsafe_start)
			expr_id := p.expr_with_lhs(unsafe_id, .lowest)
			if expr_id == unsafe_id {
				return unsafe_id
			}
			if p.tok == .semicolon {
				p.next()
			}
			return p.add_node(flat.Node{
				kind:           .expr_stmt
				children_start: p.add_child(expr_id)
				children_count: 1
			})
		}
		.key_defer {
			return p.defer_stmt()
		}
		.key_assert {
			return p.assert_stmt()
		}
		.key_goto {
			return p.goto_stmt()
		}
		.key_go, .key_spawn {
			if p.peek() == .decl_assign {
				return p.recover_keyword_variable_decl()
			}
			keyword := if p.tok == .key_go { 'go' } else { 'spawn' }
			spawn_pos := p.span_start()
			p.next()
			inner := p.expr(.lowest)
			// Capture the span before the terminating semicolon is consumed, so that the
			// node covers exactly `spawn <call>`. Nodes left without a position inherit the
			// *next* token's span (see add_node), which shifts every source-gap lookup that
			// the formatter does for blank lines and comments by one statement.
			spawn_span := p.span_to(spawn_pos)
			if p.tok == .semicolon {
				p.next()
			}
			spawn_start := p.add_child(inner)
			spawn_expr := p.add_node(flat.Node{
				kind:           .spawn_expr
				value:          keyword
				pos:            spawn_span
				children_start: spawn_start
				children_count: 1
			})
			sstart := p.add_child(spawn_expr)
			return p.add_node(flat.Node{
				kind:           .expr_stmt
				pos:            spawn_span
				children_start: sstart
				children_count: 1
			})
		}
		.key_asm {
			return p.asm_stmt()
		}
		.dollar {
			pk := p.peek()
			if pk == .key_if || pk == .key_for || pk == .key_match || (pk == .name
				&& p.peek_lit in ['if', 'for', 'match', 'compile_error', 'compile_warn',
					'compile_notice']) {
				return p.parse_comptime_if()
			}
			if pk == .name && p.peek_lit == 'dbg' {
				return p.debugger_stmt()
			}
			return p.assign_or_expr_stmt()
		}
		.hash {
			return p.directive()
		}
		.lcbr {
			if p.current_lcbr_looks_map_literal() {
				return p.assign_or_expr_stmt()
			}
			return p.block_stmt()
		}
		.semicolon {
			p.next()
			return flat.empty_node
		}
		.name {
			// label: name followed by ':'
			if p.peek() == .colon {
				label_start := p.span_start()
				label_name := p.lit
				p.next() // skip name
				p.next() // skip :
				label_pos := p.span_to(label_start)
				if p.tok == .semicolon {
					p.next()
				}
				return p.a.add_node(flat.Node{
					kind:  .label_stmt
					value: label_name
					pos:   label_pos
				})
			}
			return p.assign_or_expr_stmt()
		}
		else {
			return p.assign_or_expr_stmt()
		}
	}
}

// recover_keyword_variable_decl reports a keyword name and parses its declaration for recovery.
fn (mut p Parser) recover_keyword_variable_decl() flat.NodeId {
	name := p.tok.str()
	p.record_diagnostic_span('cannot use keyword `${name}` as a variable name', p.tok_pos,
		p.tok_end)
	// Recover as a declaration so its initializer does not become a keyword operand.
	p.tok = .name
	p.lit = name
	return p.assign_or_expr_stmt()
}

fn (mut p Parser) debugger_stmt() flat.NodeId {
	start := p.span_start()
	p.next() // skip $
	p.next() // skip dbg
	if p.tok == .semicolon {
		p.next()
	}
	p.a.debugger_stmts++
	return p.a.add_node(flat.Node{
		kind: .debugger_stmt
		pos:  p.span_to(start)
	})
}

fn (mut p Parser) current_lcbr_looks_map_literal() bool {
	if p.tok != .lcbr {
		return false
	}
	mut look := scanner.new_scanner(p.prefs, .normal)
	look.init(p.s.current_file(), p.s.src)
	look.offset = p.tok_pos
	look.pos = p.tok_pos
	if look.scan() != .lcbr {
		return false
	}
	mut paren_depth := 0
	mut bracket_depth := 0
	mut brace_depth := 0
	mut saw_key_token := false
	mut first_key_token := token.Token.eof
	mut key_token_count := 0
	for {
		tok := look.scan()
		at_key_level := paren_depth == 0 && bracket_depth == 0 && brace_depth == 0
		if at_key_level && tok !in [.colon, .comma, .semicolon] {
			if !saw_key_token {
				first_key_token = tok
			}
			saw_key_token = true
			key_token_count++
		}
		match tok {
			.lpar {
				paren_depth++
			}
			.rpar {
				if paren_depth == 0 {
					return false
				}
				paren_depth--
			}
			.lsbr {
				bracket_depth++
			}
			.rsbr {
				if bracket_depth == 0 {
					return false
				}
				bracket_depth--
			}
			.lcbr {
				brace_depth++
			}
			.rcbr {
				if brace_depth == 0 {
					return false
				}
				brace_depth--
			}
			.colon {
				if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 {
					return first_key_token != .name || key_token_count != 1
				}
			}
			.comma, .semicolon {
				if at_key_level && saw_key_token {
					return false
				}
			}
			.eof {
				return false
			}
			else {}
		}
	}
	return false
}

fn (mut p Parser) mark_node_mut(id flat.NodeId) {
	p.a.set_node_is_mut(id, true)
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	if node.kind == .decl_assign {
		p.forget_comptime_decl_lhs_values(node)
	}
}

fn (mut p Parser) forget_comptime_decl_lhs_values(node flat.Node) {
	lhs_count_value := node.value.int()
	lhs_count := if lhs_count_value > 0 { lhs_count_value } else { 1 }
	rhs_count := int(node.children_count) - lhs_count
	mut child_offset := 0
	for i in 0 .. lhs_count {
		if child_offset >= int(node.children_count) {
			break
		}
		p.forget_comptime_lhs_value(p.a.children[int(node.children_start) + child_offset])
		child_offset++
		if i < rhs_count {
			child_offset++
		}
	}
}

fn (mut p Parser) mark_node_shared(id flat.NodeId) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	if node.kind != .decl_assign {
		return
	}
	p.forget_comptime_decl_lhs_values(node)
	unsafe {
		mut node_ptr := &p.a.nodes[int(id)]
		node_ptr.value = if node_ptr.value.len == 0 { 'shared' } else { 'shared:${node_ptr.value}' }
	}
}

fn (mut p Parser) mark_node_atomic(id flat.NodeId) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	if node.kind != .decl_assign {
		return
	}
	p.forget_comptime_decl_lhs_values(node)
	unsafe {
		mut node_ptr := &p.a.nodes[int(id)]
		node_ptr.is_mut = true
		node_ptr.value = if node_ptr.value.len == 0 { 'atomic' } else { 'atomic:${node_ptr.value}' }
	}
}

fn (mut p Parser) mark_node_volatile(id flat.NodeId) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	unsafe {
		mut node := &p.a.nodes[int(id)]
		node.value = if node.value.len == 0 { 'volatile' } else { 'volatile:${node.value}' }
	}
}

fn (mut p Parser) static_decl_stmt() flat.NodeId {
	p.next() // skip `static`
	mut is_mut := false
	if p.tok == .key_mut {
		is_mut = true
		p.next()
	}
	lhs := p.expr(.lowest)
	if p.tok == .decl_assign {
		p.next()
		rhs := p.expr(.lowest)
		if p.tok == .semicolon {
			p.next()
		}
		istart := p.add_children2(lhs, rhs)
		return p.add_node(flat.Node{
			kind:           .decl_assign
			op:             .assign
			value:          'static'
			is_mut:         is_mut
			children_start: istart
			children_count: 2
		})
	}
	if p.tok == .semicolon {
		p.next()
	}
	estart := p.add_child(lhs)
	return p.add_node(flat.Node{
		kind:           .expr_stmt
		children_start: estart
		children_count: 1
	})
}

fn (mut p Parser) return_stmt() flat.NodeId {
	return_pos := p.tok_pos
	if p.defer_depth > 0 && !p.prefs.is_fmt {
		p.record_diagnostic_span('`return` not allowed inside `defer` block', p.tok_pos, p.tok_end)
	}
	p.next() // skip 'return'
	mut ids := []flat.NodeId{}
	// vfmt wraps long return expressions after the keyword. The following token
	// remains part of the return only when it is indented beyond `return` itself;
	// an ordinary next statement stays at the same block indentation. Only a
	// newline inserted by the scanner can continue the expression; `return;`
	// always ends the statement.
	if p.tok == .semicolon && p.tok_pos >= 0 && p.tok_pos < p.s.src.len
		&& p.s.src[p.tok_pos] == `\n` {
		_ = p.peek()
		if p.peek_tok !in [.eof, .rcbr] && p.column_for_pos(p.peek_pos) > p.column_for_pos(return_pos) {
			p.next()
		}
	}
	if p.inside_type_fn && p.tok == .key_struct && p.peek() == .lcbr {
		start := p.tok_pos
		typ := p.parse_anonymous_aggregate_type(false, p.public_type_fn)
		ids << p.add_node(flat.Node{ kind: .typeof_expr, source_value: typ, pos: p.span_to(start) })
	} else if p.tok != .semicolon && p.tok != .rcbr && p.tok != .eof {
		ids << p.expr(.lowest)
		for p.tok == .comma {
			p.next()
			ids << p.expr(.lowest)
		}
	}
	if p.tok == .semicolon {
		p.next()
	}
	start := p.add_children(ids)
	// Span the statement from `return` to the last token it consumed. Left to `add_node` it
	// would take the parser's current position, which for a bare `return` closing an inline
	// block (`x := f() or { return } // note`) is already past that block's `}` — the formatter
	// then reads the note as directly following the `return` and moves it inside the braces,
	// leaving the `}` commented out and the file unparseable.
	return p.add_node(flat.Node{
		kind:           .return_stmt
		children_start: start
		children_count: flat.child_count(ids.len)
	}.with_pos(p.span_to(return_pos)))
}

fn (mut p Parser) if_stmt() flat.NodeId {
	if_start := p.span_start()
	p.next() // skip 'if'
	if p.tok == .key_match && !p.prefs.is_fmt {
		p.record_diagnostic_span('cannot use `match` with `if` statements', p.tok_pos, p.tok_end)
	} else if p.tok == .key_if && !p.is_translated {
		p.record_diagnostic_span('the condition of an `if` should be a boolean expression, not another `if` statement; did you write `if` twice by mistake?',
			p.tok_pos, p.tok_end)
		p.next()
	} else if p.tok == .lpar && !p.is_translated {
		p.check_parenthesized_if_condition()
	} else if !p.prefs.is_fmt && p.tok == .name && p.lit in p.cur_fn_generic_params
		&& p.peek() == .key_is {
		p.record_diagnostic_span('use `$if` instead of `if`', if_start, if_start + 2)
	}
	cond := p.control_header_expr(.lowest)
	p.reject_range_condition_expr(cond)

	// if-guard: if a, b := expr { ... } or if val := expr { ... }
	mut guard_cond := cond
	mut guard_lhs_ids := []flat.NodeId{}
	if p.tok == .comma || p.tok == .decl_assign {
		// Simple if-guard; treat as regular condition for flat AST
		if p.tok == .decl_assign {
			assign_end := p.tok_end
			p.next()
			rhs := p.control_header_expr(.lowest)
			p.validate_if_guard_rhs(rhs, assign_end)
			guard_lhs_ids << guard_cond
			istart := p.add_children2(guard_cond, rhs)
			guard_cond = p.add_node(flat.Node{
				kind:           .decl_assign
				op:             .assign
				children_start: istart
				children_count: 2
			})
		} else {
			// comma case: if a, b := expr
			mut lhs_ids := []flat.NodeId{}
			lhs_ids << guard_cond
			for p.tok == .comma {
				p.next()
				lhs_ids << p.expr(.lowest)
			}
			if p.tok == .decl_assign {
				assign_end := p.tok_end
				p.next()
				rhs := p.expr(.lowest)
				p.validate_if_guard_rhs(rhs, assign_end)
				mut all_ids := []flat.NodeId{cap: lhs_ids.len + 1}
				all_ids << lhs_ids[0]
				all_ids << rhs
				for i in 1 .. lhs_ids.len {
					all_ids << lhs_ids[i]
				}
				istart := p.add_children(all_ids)
				guard_cond = p.add_node(flat.Node{
					kind:           .decl_assign
					op:             .assign
					value:          '${lhs_ids.len}'
					children_start: istart
					children_count: flat.child_count(all_ids.len)
				})
				for lid in lhs_ids {
					guard_lhs_ids << lid
				}
			}
		}
	}

	// skip auto-semicolon before {
	if p.tok == .semicolon && p.peek() == .lcbr {
		p.next()
	}
	for lid in guard_lhs_ids {
		lhs := p.a.node(lid)
		if !p.prefs.is_fmt && lhs.kind == .ident && p.is_local_binding(lhs.value) {
			p.record_diagnostic_span('redefinition of `${lhs.value}`', lhs.pos.offset, lhs.pos.end)
		}
	}
	// The if-guard binding(s) are in scope only inside the guarded block; register them so
	// a conditionally inlined template that calls one (e.g. `@{render(row)}` after
	// `if render := maybe_render()`) captures it in the nested template IIFE.
	p.begin_local_binding_scope()
	for lid in guard_lhs_ids {
		p.declare_local_binding_node(lid)
	}
	body := p.block_stmt()
	p.end_local_binding_scope()
	mut ids := []flat.NodeId{}
	ids << guard_cond
	ids << body

	// skip auto-semicolon between } and else
	if p.tok == .semicolon && p.peek() == .key_else {
		p.next()
	}
	if p.tok == .key_else {
		p.next()
		if p.tok == .key_if {
			ids << p.if_stmt()
		} else {
			ids << p.block_stmt()
		}
	}
	start := p.add_children(ids)
	return p.add_node(flat.Node{
		kind:           .if_expr
		children_start: start
		children_count: flat.child_count(ids.len)
		pos:            p.span_to(if_start)
	})
}

// check_parenthesized_if_condition rejects an `if` condition that starts with another `if`
// behind one or more opening parentheses, e.g. `if (if a { b } else { c }) {`. The parentheses
// would otherwise hide the nested `if` from the `if if` check in if_stmt.
fn (mut p Parser) check_parenthesized_if_condition() {
	mut next := p.peek()
	mut start := p.peek_pos
	mut end := p.peek_end
	if next == .lpar {
		mut lookahead := p.s
		for next == .lpar {
			next = lookahead.scan()
			start = lookahead.pos
			end = lookahead.offset
		}
	}
	if next == .key_if {
		p.record_diagnostic_span('the condition of an `if` cannot start with a parenthesized `if` expression; assign it to a variable first',
			start, end)
	}
}

fn (mut p Parser) validate_if_guard_rhs(rhs_id flat.NodeId, assign_end int) {
	if p.prefs.is_fmt {
		return
	}
	if int(rhs_id) < 0 || int(rhs_id) >= p.a.nodes.len {
		return
	}
	mut core_id := rhs_id
	mut parenthesized := false
	for p.a.nodes[int(core_id)].kind == .paren && p.a.nodes[int(core_id)].children_count == 1 {
		parenthesized = true
		core_id = p.a.child(&p.a.nodes[int(core_id)], 0)
	}
	rhs := p.a.nodes[int(core_id)]
	// Field selectors and optional dereferences retain their guard shape through parentheses.
	parenthesized_guard := rhs.kind == .selector || (rhs.kind == .prefix && rhs.op == .mul)
	if rhs.kind !in [.call, .index, .prefix, .selector, .ident]
		|| (parenthesized && !parenthesized_guard) {
		mut start := assign_end
		mut end := p.a.nodes[int(rhs_id)].pos.end
		source := p.s.src
		start = int_max(0, int_min(start, source.len))
		end = int_max(start, int_min(end, source.len))
		for start < end && source[start] in [`:`, `=`, ` `, `\t`] {
			start++
		}
		for end > start && source[end - 1] in [` `, `\t`, `{`] {
			end--
		}
		line_start := if index := source[..start].last_index('\n') { index + 1 } else { 0 }
		start = int_min(end, start + source[line_start..start].count('\t') * 3)
		p.record_diagnostic_span('if guard condition expression is illegal, it should return an Option',
			start, end)
	}
}

fn (mut p Parser) for_stmt() flat.NodeId {
	for_start := p.span_start()
	p.next() // skip 'for'
	if p.tok == .key_match {
		condition := p.match_stmt(false)
		init_empty := p.add(flat.NodeKind.empty)
		post_empty := p.add(flat.NodeKind.empty)
		start := p.add_children([init_empty, condition, post_empty])
		return p.record_formatter_for_span(p.add_node(flat.Node{
			kind:           .for_stmt
			children_start: start
			children_count: 3
		}), for_start)
	}
	if p.tok == .lcbr {
		// infinite loop: for { ... }
		body_ids := p.parse_block_body()
		empty1 := p.add(flat.NodeKind.empty)
		empty2 := p.add(flat.NodeKind.empty)
		empty3 := p.add(flat.NodeKind.empty)
		mut ids := []flat.NodeId{}
		ids << empty1
		ids << empty2
		ids << empty3
		for id in body_ids {
			ids << id
		}
		start := p.add_children(ids)
		return p.record_formatter_for_span(p.add_node(flat.Node{
			kind:           .for_stmt
			children_start: start
			children_count: flat.child_count(ids.len)
		}), for_start)
	}

	// Check for for-in: `for x in ...` or `for mut x in ...`.
	// A comma after the first name is ambiguous with C-style multi-init
	// (`for h, t := ...`), so handle it after parsing the first expression.
	if p.tok_can_be_decl_name() && p.peek() == .key_in {
		first_expr := p.expr(.sum)
		return p.record_formatter_for_span(p.for_in(first_expr, false), for_start)
	}
	if p.tok == .key_mut {
		p.next()
		mut first_expr := flat.empty_node
		if p.tok_can_be_decl_name() {
			name_pos := p.tok_pos
			ident := p.a.add_node(flat.Node{
				kind:  .ident
				value: p.expect_name_or_keyword()
				pos:   p.span_to(name_pos)
			})
			if p.tok == .key_in || p.tok == .comma {
				first_expr = ident
			} else {
				first_expr = p.expr_with_lhs(ident, .lowest)
			}
		} else {
			first_expr = p.expr(.lowest)
		}
		if p.tok == .key_in {
			return p.record_formatter_for_span(p.for_in(first_expr, true), for_start)
		}
		if p.tok == .comma {
			return p.record_formatter_for_span(p.for_comma_header(first_expr, true), for_start)
		}
		if p.tok == .lcbr {
			p.reject_range_condition_expr(first_expr)
			body_ids := p.parse_block_body()
			init_empty := p.add(flat.NodeKind.empty)
			post_empty := p.add(flat.NodeKind.empty)
			mut ids := []flat.NodeId{}
			ids << init_empty
			ids << first_expr
			ids << post_empty
			for id in body_ids {
				ids << id
			}
			start := p.add_children(ids)
			return p.record_formatter_for_span(p.add_node(flat.Node{
				kind:           .for_stmt
				children_start: start
				children_count: flat.child_count(ids.len)
			}), for_start)
		}
	}

	if p.tok == .semicolon {
		p.next()
		cond := if p.tok == .semicolon {
			p.add(flat.NodeKind.empty)
		} else {
			p.expr(.lowest)
		}
		p.reject_range_condition_expr(cond)
		if p.tok == .semicolon {
			p.next()
		}
		post := if p.tok != .lcbr && p.tok != .eof {
			p.for_post_clause()
		} else {
			p.add(flat.NodeKind.empty)
		}
		body_ids := p.parse_block_body()
		mut ids := []flat.NodeId{}
		ids << p.add(flat.NodeKind.empty)
		ids << cond
		ids << post
		for id in body_ids {
			ids << id
		}
		start := p.add_children(ids)
		return p.record_formatter_for_span(p.add_node(flat.Node{
			kind:           .for_stmt
			value:          'c_style'
			children_start: start
			children_count: flat.child_count(ids.len)
		}), for_start)
	}

	first_expr := p.expr(.lowest)

	// for-in: `for x in expr`
	if p.tok == .key_in {
		return p.record_formatter_for_span(p.for_in(first_expr, false), for_start)
	}
	if p.tok == .comma {
		return p.record_formatter_for_span(p.for_comma_header(first_expr, false), for_start)
	}

	// C-style: `for i := 0; ...`
	if p.tok == .decl_assign || token_is_assignment(p.tok) {
		return p.record_formatter_for_span(p.for_c_style(first_expr), for_start)
	}

	if p.tok == .semicolon {
		// could be C-style with expression init, or just a separator
		// peek to check
		pk := p.peek()
		if pk == .semicolon || pk == .lcbr {
			// condition-only: `for cond { }`
			// fall through
		} else if pk != .rcbr && pk != .eof {
			// might be C-style: `for expr; cond; post`
			p.next() // skip ;
			cond := p.expr(.lowest)
			p.reject_range_condition_expr(cond)
			if p.tok == .semicolon {
				p.next()
			}
			post := if p.tok != .lcbr && p.tok != .eof {
				p.for_post_clause()
			} else {
				p.add(flat.NodeKind.empty)
			}
			body_ids := p.parse_block_body()
			// first_expr becomes init as expr_stmt
			init_start := p.add_child(first_expr)
			init_id := p.add_node(flat.Node{
				kind:           .expr_stmt
				children_start: init_start
				children_count: 1
			})
			mut ids := []flat.NodeId{}
			ids << init_id
			ids << cond
			ids << post
			for id in body_ids {
				ids << id
			}
			start := p.add_children(ids)
			return p.record_formatter_for_span(p.add_node(flat.Node{
				kind:           .for_stmt
				value:          'c_style'
				children_start: start
				children_count: flat.child_count(ids.len)
			}), for_start)
		}
	}

	// condition-only: `for cond { ... }`
	if p.tok == .lcbr {
		p.reject_range_condition_expr(first_expr)
		body_ids := p.parse_block_body()
		init_empty := p.add(flat.NodeKind.empty)
		post_empty := p.add(flat.NodeKind.empty)
		mut ids := []flat.NodeId{}
		ids << init_empty
		ids << first_expr
		ids << post_empty
		for id in body_ids {
			ids << id
		}
		start := p.add_children(ids)
		return p.record_formatter_for_span(p.add_node(flat.Node{
			kind:           .for_stmt
			children_start: start
			children_count: flat.child_count(ids.len)
		}), for_start)
	}

	return flat.empty_node
}

// reject_range_condition_expr reports a range written where a condition is expected.
fn (mut p Parser) reject_range_condition_expr(expr_id flat.NodeId) {
	if p.prefs.is_fmt || int(expr_id) < 0 {
		return
	}
	mut node := p.a.node(expr_id)
	for node.kind == .paren && node.children_count > 0 {
		child_id := p.a.child(node, 0)
		if int(child_id) < 0 {
			return
		}
		node = p.a.node(child_id)
	}
	if node.kind != .range || node.children_count < 2 {
		return
	}
	low := p.a.child_node(node, 0)
	high := p.a.child_node(node, 1)
	low_text := p.range_condition_bound_text(low, 'low')
	high_text := p.range_condition_bound_text(high, 'high')
	p.record_diagnostic_span('range cannot be used as a condition, iterate with `for i in ${low_text} .. ${high_text}` instead',
		low.pos.offset, high.pos.end)
}

// range_condition_bound_text returns the source text of a range bound for use
// in diagnostics, falling back to `fallback` when the span is unavailable.
fn (p &Parser) range_condition_bound_text(node &flat.Node, fallback string) string {
	if node.pos.is_valid() && node.pos.offset >= 0 && node.pos.end <= p.s.src.len
		&& node.pos.offset < node.pos.end {
		text := p.s.src[node.pos.offset..node.pos.end].trim_space()
		if text.len > 0 {
			return text
		}
	}
	return fallback
}

fn (mut p Parser) record_formatter_for_span(id flat.NodeId, start int) flat.NodeId {
	if p.prefs.is_fmt && int(id) >= 0 {
		p.a.nodes[int(id)].pos = p.span_to(start)
	}
	return id
}

fn (mut p Parser) for_comma_header(first_expr flat.NodeId, first_is_mut bool) flat.NodeId {
	mut lhs_ids := []flat.NodeId{}
	lhs_ids << first_expr
	mut val_id := flat.empty_node
	mut second_is_mut := false
	for p.tok == .comma {
		p.next()
		if p.tok == .key_mut {
			p.next()
			second_is_mut = true
		}
		next_lhs := p.expr(.sum)
		lhs_ids << next_lhs
		if lhs_ids.len == 2 {
			val_id = next_lhs
		}
	}
	if p.tok == .key_in {
		if lhs_ids.len != 2 {
			return flat.empty_node
		}
		for_id := p.for_in_parts(first_expr, val_id, first_is_mut, second_is_mut)
		p.record_formatter_for_in_mutability(for_id, first_is_mut, second_is_mut)
		if !p.for_in_var_is_ident(first_expr) || !p.for_in_var_is_ident(val_id) {
			return p.invalid_for_in_header(for_id)
		}
		return for_id
	}
	if p.tok == .decl_assign || token_is_assignment(p.tok) {
		return p.for_c_style_multi(lhs_ids)
	}
	return flat.empty_node
}

fn (mut p Parser) for_in_var_is_ident(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	return p.a.nodes[int(id)].kind == .ident
}

fn (mut p Parser) invalid_for_in_header(for_id flat.NodeId) flat.NodeId {
	lhs := p.add(flat.NodeKind.empty)
	rhs := p.add(flat.NodeKind.empty)
	marker_start := p.add_children2(lhs, rhs)
	marker_id := p.add_node(flat.Node{
		kind:           .assign
		value:          'for init assignment mismatch: invalid for-in header: expected identifiers before `in`'
		op:             .assign
		children_start: marker_start
		children_count: 2
	})
	block_start := p.add_children2(marker_id, for_id)
	return p.add_node(flat.Node{
		kind:           .block
		children_start: block_start
		children_count: 2
	})
}

fn (mut p Parser) for_c_style_multi(lhs_ids []flat.NodeId) flat.NodeId {
	is_decl := p.tok == .decl_assign
	formatter_op := p.formatter_assignment_op()
	op_id := int(p.tok)
	p.next()
	mut rhs_ids := []flat.NodeId{}
	rhs_ids << p.expr(.lowest)
	for p.tok == .comma {
		p.next()
		rhs_ids << p.expr(.lowest)
	}
	mut all_ids := []flat.NodeId{cap: lhs_ids.len * 2}
	for i in 0 .. lhs_ids.len {
		all_ids << lhs_ids[i]
		if i < rhs_ids.len {
			all_ids << rhs_ids[i]
		}
	}
	arity_msg := if lhs_ids.len == rhs_ids.len {
		''
	} else {
		'for init assignment mismatch: ${lhs_ids.len} variables but ${rhs_ids.len} values'
	}
	init_start := p.add_children(all_ids)
	init_id := p.add_node(flat.Node{
		kind:           if is_decl { flat.NodeKind.decl_assign } else { flat.NodeKind.assign }
		value:          if arity_msg.len > 0 { arity_msg } else { '${lhs_ids.len}' }
		op:             if is_decl { .assign } else { token_id_to_op(op_id) }
		is_mut:         is_decl
		children_start: init_start
		children_count: flat.child_count(all_ids.len)
	})
	p.record_formatter_assignment_op(init_id, formatter_op)
	// The `:=` init bindings (`for h, t := head, tail; …`) are in scope for the loop's
	// condition, post clause and body; register them so a conditionally inlined template in
	// the body captures a loop-local function value instead of treating it as a top helper.
	p.begin_local_binding_scope()
	if is_decl {
		for lid in lhs_ids {
			p.declare_local_binding_node(lid)
		}
	}
	if p.tok == .semicolon {
		p.next()
	}
	cond := if p.tok == .semicolon {
		p.add(flat.NodeKind.empty)
	} else {
		p.expr(.lowest)
	}
	if p.tok == .semicolon {
		p.next()
	}
	post := if p.tok != .lcbr && p.tok != .eof {
		p.for_post_clause()
	} else {
		p.add(flat.NodeKind.empty)
	}
	body_ids := p.parse_block_body()
	p.end_local_binding_scope()
	mut for_ids := []flat.NodeId{}
	for_ids << p.add(flat.NodeKind.empty)
	for_ids << cond
	for_ids << post
	for id in body_ids {
		for_ids << id
	}
	for_start := p.add_children(for_ids)
	for_id := p.add_node(flat.Node{
		kind:           .for_stmt
		value:          'c_style'
		children_start: for_start
		children_count: flat.child_count(for_ids.len)
	})
	block_start := p.add_children2(init_id, for_id)
	return p.add_node(flat.Node{
		kind:           .block
		value:          'for_c_style_multi'
		children_start: block_start
		children_count: 2
	})
}

fn (mut p Parser) for_c_style(lhs_expr flat.NodeId) flat.NodeId {
	formatter_op := p.formatter_assignment_op()
	op_id := int(p.tok)
	p.next()
	rhs := p.expr(.lowest)

	is_decl := op_id == 12
	mut init_id := flat.empty_node
	if is_decl {
		istart := p.add_children2(lhs_expr, rhs)
		init_id = p.add_node(flat.Node{
			kind:           .decl_assign
			op:             .assign
			is_mut:         true
			children_start: istart
			children_count: 2
		})
	} else {
		istart := p.add_children2(lhs_expr, rhs)
		init_id = p.add_node(flat.Node{
			kind:           .assign
			op:             token_id_to_op(op_id)
			children_start: istart
			children_count: 2
		})
	}
	p.record_formatter_assignment_op(init_id, formatter_op)

	// A `:=` init binding (`for render := get_render(); …`) is in scope for the loop's
	// condition, post clause and body. Register it so a conditionally inlined template in
	// the body can tell the loop-local from a top-level helper and capture it.
	p.begin_local_binding_scope()
	if is_decl {
		p.declare_local_binding_node(lhs_expr)
	}

	if p.tok == .semicolon {
		p.next()
	}

	cond := p.expr(.lowest)
	if p.tok == .semicolon {
		p.next()
	}

	post := if p.tok != .lcbr && p.tok != .eof {
		p.for_post_clause()
	} else {
		p.add(flat.NodeKind.empty)
	}

	body_ids := p.parse_block_body()
	p.end_local_binding_scope()

	mut ids := []flat.NodeId{}
	ids << init_id
	ids << cond
	ids << post
	for id in body_ids {
		ids << id
	}
	start := p.add_children(ids)
	return p.add_node(flat.Node{
		kind:           .for_stmt
		value:          'c_style'
		children_start: start
		children_count: flat.child_count(ids.len)
	})
}

fn (mut p Parser) for_in(first_expr flat.NodeId, first_is_mut bool) flat.NodeId {
	// first_expr is either the key var or the only var
	mut key_id := first_expr
	mut val_id := flat.empty_node
	mut second_is_mut := false

	if p.tok == .comma {
		p.next()
		// second variable
		if p.tok == .key_mut {
			p.next()
			second_is_mut = true
		}
		val_id = p.add_val(.ident, p.expect_name())
	}

	for_id := p.for_in_parts(key_id, val_id, first_is_mut, second_is_mut)
	p.record_formatter_for_in_mutability(for_id, first_is_mut, second_is_mut)
	return for_id
}

fn (mut p Parser) record_formatter_for_in_mutability(id flat.NodeId, first_is_mut bool, second_is_mut bool) {
	if !p.prefs.is_fmt {
		return
	}
	mut mutability := u8(0)
	if first_is_mut {
		mutability |= 1
	}
	if second_is_mut {
		mutability |= 2
	}
	if mutability > 0 {
		p.a.formatter_for_in_mut[int(id)] = mutability
	}
}

fn (mut p Parser) for_in_parts(key_id flat.NodeId, val_id flat.NodeId, first_is_mut bool, second_is_mut bool) flat.NodeId {
	p.check(.key_in)
	was_in_for_container := p.in_for_container
	p.in_for_container = true
	container := p.expr(.lowest)
	p.in_for_container = was_in_for_container

	// optional range: `for i in 0 .. n`
	mut range_end := flat.empty_node
	is_inclusive := p.tok == .ellipsis
	if p.tok == .dotdot {
		p.next()
		range_end = p.expr(.lowest)
	} else if p.tok == .ellipsis {
		if !p.prefs.is_fmt {
			p.record_diagnostic_span('for loop only supports exclusive (`..`) ranges, not inclusive (`...`)', p.tok_pos, p.tok_end)
		}
		p.next()
		range_end = p.expr(.lowest)
	}

	is_range := int(range_end) >= 0 || p.a.node(container).kind == .range
	if is_range {
		if first_is_mut {
			p.record_for_mut_diagnostic(key_id, 'variable in range `for` cannot be mut')
		} else if second_is_mut {
			p.record_for_mut_diagnostic(val_id, 'variable in range `for` cannot be mut')
		} else if int(val_id) >= 0 && !p.prefs.is_fmt {
			key := p.a.node(key_id)
			p.record_diagnostic_span('cannot declare index variable with range `for`', key.pos.offset,
				key.pos.end)
		}
	} else if int(val_id) >= 0 && first_is_mut {
		p.record_for_mut_diagnostic(key_id, 'index of array or key of map cannot be mutated')
	}
	if int(val_id) < 0 {
		key := p.a.node(key_id)
		if !p.prefs.is_fmt && key.kind == .ident && key.value != '_'
			&& p.is_local_binding(key.value) {
			p.record_diagnostic_span('redefinition of value iteration variable `${key.value}`, use `for (${key.value} in array) {` if you want to check for a condition instead',
				key.pos.offset, key.pos.end)
		}
	}

	if p.current_token_is_newline_semicolon() && p.peek() == .lcbr {
		p.next()
	}
	// The key/value loop variables are locals scoped to the loop body.
	p.begin_local_binding_scope()
	p.declare_local_binding_node(key_id)
	p.declare_local_binding_node(val_id)
	body_ids := p.parse_block_body()
	p.end_local_binding_scope()

	mut ids := []flat.NodeId{cap: 4 + body_ids.len}
	ids << key_id
	ids << val_id
	ids << container
	if int(range_end) >= 0 {
		ids << range_end
	}
	for id in body_ids {
		ids << id
	}
	start := p.add_children(ids)
	id := p.add_node(flat.Node{
		kind:           .for_in_stmt
		children_start: start
		children_count: flat.child_count(ids.len)
		// value field stores the count of header elements (key, val, container, [range_end])
		// so gen knows where body starts
		value:          if int(range_end) >= 0 { '4' } else { '3' }
		op:             if first_is_mut || second_is_mut { .amp } else { .none }
	})
	if p.prefs.is_fmt && is_inclusive {
		p.a.formatter_sources[int(id)] = '...'
	}
	return id
}

fn (mut p Parser) record_for_mut_diagnostic(id flat.NodeId, message string) {
	if p.prefs.is_fmt {
		return
	}
	variable := p.a.node(id)
	mut word_end := variable.pos.offset
	mut i := word_end - 1
	for i >= 0 && p.s.src[i] in [` `, `\t`, `\n`, `\r`] {
		i--
	}
	word_end = i + 1
	for i >= 0 && p.s.src[i] >= `a` && p.s.src[i] <= `z` {
		i--
	}
	word_start := i + 1
	if word_start < word_end && p.s.src[word_start..word_end] == 'mut' {
		p.record_diagnostic_span(message, word_start, word_end)
		return
	}
	p.record_diagnostic_span(message, variable.pos.offset, variable.pos.end)
}

fn (mut p Parser) match_stmt(stop_at_struct_field bool) flat.NodeId {
	match_start := p.span_start()
	p.next() // skip 'match'
	if p.tok == .name && p.lit == 'sql' && !p.prefs.is_fmt {
		p.record_diagnostic_span('unexpected keyword `sql`, expecting name', p.tok_pos, p.tok_end)
	}
	match_expr := p.control_header_expr(.lowest)
	p.reject_range_condition_expr(match_expr)
	if p.tok == .semicolon && p.peek() == .lcbr {
		p.next()
	}
	p.check(.lcbr)

	mut ids := []flat.NodeId{cap: 8}
	ids << match_expr

	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		ids << p.match_branch()
	}
	p.check(.rcbr)

	start := p.add_children(ids)
	match_id := p.add_node(flat.Node{
		kind:           .match_stmt
		children_start: start
		children_count: flat.child_count(ids.len)
		pos:            p.span_to(match_start)
	})
	// A field named `or` after a default is separate from the match expression.
	if !stop_at_struct_field && p.current_token_is_newline_semicolon() && p.peek() == .key_or {
		p.next()
	}
	if p.tok == .key_or {
		p.next()
		or_body := p.or_block_stmt()
		ostart := p.add_children2(match_id, or_body)
		return p.add_node(flat.Node{
			kind:           .or_expr
			children_start: ostart
			children_count: 2
		})
	}
	return match_id
}

fn (mut p Parser) control_header_expr(min_bp token.BindingPower) flat.NodeId {
	was_in_for_container := p.in_for_container
	p.in_for_container = true
	expr := p.expr(min_bp)
	p.in_for_container = was_in_for_container
	return expr
}

fn (mut p Parser) match_branch_cond() flat.NodeId {
	is_reference_type := p.tok in [.amp, .and] && p.isreftype_prefix_arg_starts_type()
	if p.tok == .question || is_reference_type {
		name := p.parse_type_name()
		return p.match_type_pattern_node(name)
	}
	if p.tok == .lsbr && p.peek() == .rsbr {
		typ := p.parse_type_name()
		elem_type := if flat.source_type_shape(typ).has(.array_type) {
			flat.source_type_syntax(typ).raw_base()
		} else {
			typ
		}
		return p.add_node(flat.Node{
			kind:         .array_init
			source_value: elem_type
			typ:          typ
		})
	}
	if p.tok == .lsbr && p.current_lbr_starts_fixed_array_type() {
		// A fixed array variant pattern, e.g. `match v { [3]f64 { ... } }`.
		// Without this the `[3]f64` is parsed as an array literal, and the whole
		// match degrades into a value match against it.
		typ := p.parse_type_name()
		return p.match_type_pattern_node(typ)
	}
	if p.tok == .name && p.lit == 'map' && p.peek() == .lsbr {
		typ := p.parse_type_name()
		return p.add_node(flat.Node{ kind: .ident, source_value: typ })
	}
	if p.tok == .name && p.peek() == .dot {
		pattern_start := p.span_start()
		mod_name := p.lit
		p.next()
		p.next()
		if p.tok == .name && p.lit.len > 0
			&& ((p.lit[0] >= `A` && p.lit[0] <= `Z`)
				|| p.imported_named_variant_pattern_starts_here(mod_name)) {
			type_name := flat.source_type_id(mod_name + '.' + p.named_variant_pattern_type_name_bytes())
			if p.match_branch_cast_follows(type_name) {
				return p.match_branch_cast_value(type_name)
			}
			if pattern := p.named_variant_match_pattern(type_name, pattern_start) {
				return pattern
			}
			return p.match_type_pattern_node(type_name)
		}
		field_name := p.expect_name_or_keyword()
		if field_name.len > 0 && field_name[0] >= `A` && field_name[0] <= `Z` {
			mod_id := p.add_val(.ident, mod_name)
			start := p.add_child(mod_id)
			return p.add_node(flat.Node{
				kind:           .selector
				value:          field_name
				children_start: start
				children_count: 1
			})
		}
		base_id := p.add_val(.ident, mod_name)
		start := p.add_child(base_id)
		sel := p.add_node(flat.Node{
			kind:           .selector
			value:          field_name
			children_start: start
			children_count: 1
		})
		p.mark_formatter_local_selector(sel, base_id)
		if p.tok != .lcbr && p.tok != .comma {
			return p.expr_with_lhs(sel, .lowest)
		}
		return sel
	}
	// An unqualified `GLenum(0x84fe) {` is a cast value, not a type pattern; only
	// `Sum.Variant(x)` binds a payload. Parse it below as an ordinary expression.
	if p.tok == .name && p.lit.len > 0 && p.peek() != .lpar
		&& ((p.lit[0] >= `A` && p.lit[0] <= `Z`) || p.is_generated_type_name(p.lit)) {
		pattern_start := p.span_start()
		name := p.named_variant_pattern_type_name()
		if pattern := p.named_variant_match_pattern(name, pattern_start) {
			return pattern
		}
		return p.match_type_pattern_node(name)
	}
	if p.tok == .key_fn {
		name := p.parse_type_name()
		return p.match_type_pattern_node(name)
	}
	if p.tok == .name && is_builtin_type(p.lit) && p.peek() == .lcbr {
		name := p.lit
		p.next()
		return p.add_node(flat.Node{
			kind:         .ident
			source_value: flat.source_type_id(name)
		})
	}
	p.in_match_branch_condition++
	cond := p.expr(.lowest)
	p.in_match_branch_condition--
	cond_node := p.a.node(cond)
	if cond_node.kind == .range && cond_node.children_count == 2 {
		if !p.prefs.is_fmt {
			low := p.a.child_node(cond_node, 0)
			high := p.a.child_node(cond_node, 1)
			op_start := clamp_source_offset(low.pos.end, p.s.src.len)
			op_end := int_min(clamp_source_offset(high.pos.offset, p.s.src.len), op_start + 2)
			p.record_diagnostic_span('match only supports inclusive (`...`) ranges, not exclusive (`..`) ',
				op_start, op_end)
		}
		return cond
	}
	if p.tok == .ellipsis {
		p.next()
		rhs := p.expr(.lowest)
		rstart := p.add_children2(cond, rhs)
		// Span the range from its low bound to its high bound. Left to `add_node` the node
		// would take the parser's current position, which is already past the branch's `{`,
		// and the formatter would then read a comment written after that brace as directly
		// following the pattern and pull it above the brace.
		return p.add_node_from(flat.Node{
			kind:           .range
			value:          if p.prefs.is_fmt { '...' } else { '' }
			children_start: rstart
			children_count: 2
		}, cond)
	}
	return cond
}

fn (mut p Parser) match_type_pattern_node(type_name_id u32) flat.NodeId {
	syntax := flat.source_type_syntax(type_name_id)
	if syntax.top_level_dot_valid() {
		base := flat.source_type_name(syntax.top_level_dot_prefix())
		name := flat.source_type_name(syntax.top_level_dot_suffix())
		base_id := p.add_val(.ident, base)
		start := p.add_child(base_id)
		return p.add_node(flat.Node{
			kind:           .selector
			value:          name
			children_start: start
			children_count: 1
		})
	}
	return p.add_node(flat.Node{ kind: .ident, source_value: type_name_id })
}

// match_branch_cast_follows reports whether `mod.Type` followed by `(` starts a cast value,
// e.g. `webgl.GLenum(0x84fe) {`, instead of a sum type variant pattern with a payload binding.
fn (mut p Parser) match_branch_cast_follows(type_name_id u32) bool {
	syntax := flat.source_type_syntax(type_name_id)
	if p.tok != .lpar || p.prefs.is_fmt || syntax.qualifier_prefixes().len != 1 {
		return false
	}
	if _ := p.named_variant_pattern_type(type_name_id) {
		return false
	}
	module_name := flat.source_type_name(syntax.first_dot_prefix())
	return module_name in p.imported_module_names && !p.is_local_binding(module_name)
}

fn (mut p Parser) match_branch_cast_value(type_name_id u32) flat.NodeId {
	p.in_match_branch_condition++
	cond := p.expr_with_lhs(p.match_type_pattern_node(type_name_id), .lowest)
	p.in_match_branch_condition--
	return cond
}

fn (mut p Parser) match_branch() flat.NodeId {
	branch_start := p.span_start()
	mut branch_ids := []flat.NodeId{}
	mut is_else := false
	mut n_conds := 0

	if p.tok == .key_else {
		is_else = true
		p.next()
	} else {
		// A `$tmpl()` / `$veb.html()` in a branch condition value is evaluated in place
		// (conditionally, like a short-circuit operand), so lower it to an inline closure
		// here — the whole-statement expansion descends only into the match subject and
		// would otherwise leave the placeholder in the condition.
		first_cond := p.match_branch_cond()
		p.inline_templates_as_closures(first_cond)
		branch_ids << first_cond
		n_conds = 1
		for p.tok == .comma {
			p.next()
			if p.prefs.is_fmt {
				for p.tok == .comma {
					p.next()
				}
				if p.tok == .lcbr {
					break
				}
			}
			cond := p.match_branch_cond()
			p.inline_templates_as_closures(cond)
			branch_ids << cond
			n_conds++
		}
		if n_conds > 1 {
			p.check_named_variant_bindings_in_multi_pattern_branch(branch_ids)
		}
	}

	if p.tok == .semicolon && p.peek() == .lcbr {
		p.next()
	}
	branch_block_start := p.tok_pos
	p.check(.lcbr)
	p.nested_block_depth++
	block_scope := p.block_local_type_scope(branch_block_start)
	p.push_local_type_scope(block_scope)
	p.begin_comptime_value_scope()
	p.begin_local_binding_scope()
	p.declare_named_variant_bindings(branch_ids)
	p.predeclare_local_type_names_in_block(branch_block_start)
	for p.tok != .rcbr && p.tok != .eof {
		if p.looks_like_match_branch_start() {
			break
		}
		id := p.stmt()
		// Expand a `$tmpl()` / `$veb.html()` used inside a match branch (including as
		// the branch's trailing value expression), keeping its builder in the branch's
		// scope, so `return match ... { $tmpl(...) }` renders like v1.
		if expansion := p.expand_veb_template_stmt(id) {
			branch_ids << expansion
			continue
		}
		if int(id) >= 0 {
			branch_ids << id
		}
	}
	p.check(.rcbr)
	p.end_local_binding_scope()
	p.end_comptime_value_scope()
	if block_scope.len > 0 {
		p.pop_local_type_scope()
	}
	p.nested_block_depth--

	bstart := p.add_children(branch_ids)
	return p.add_node(flat.Node{
		kind:           .match_branch
		value:          if is_else { 'else' } else { '${n_conds}' }
		children_start: bstart
		children_count: flat.child_count(branch_ids.len)
		pos:            p.span_to(branch_start)
	})
}

fn (p &Parser) looks_like_match_branch_start() bool {
	if p.tok == .key_else {
		return true
	}
	return false
}

fn (mut p Parser) block_stmt() flat.NodeId {
	block_start := p.span_start()
	ids := p.parse_block_body()
	start := p.add_children(ids)
	return p.add_node(flat.Node{
		kind:           .block
		children_start: start
		children_count: flat.child_count(ids.len)
		pos:            p.span_to(block_start)
	})
}

fn (mut p Parser) or_block_stmt() flat.NodeId {
	p.begin_local_binding_scope()
	p.declare_local_binding('err')
	block := p.block_stmt()
	p.end_local_binding_scope()
	return block
}

fn (mut p Parser) unsafe_block_stmt(unsafe_start int) flat.NodeId {
	// A `defer` body stays inside the `unsafe` blocks around it, but may still open its own.
	was_nested := p.unsafe_depth > p.defer_unsafe_depth
	p.unsafe_depth++
	id := p.block_stmt()
	p.unsafe_depth--
	if was_nested && !p.prefs.is_fmt && !p.unsafe_block_has_nil_tail(id) {
		p.record_diagnostic_span('already inside `unsafe` block', unsafe_start, unsafe_start + 6)
	}
	if int(id) >= 0 && int(id) < p.a.nodes.len {
		mut node := p.a.nodes[int(id)].with_pos(token.new_span(p.cur_file_id, unsafe_start, int_max(unsafe_start, p.a.nodes[int(id)].pos.end - 1)))
		node.value = 'unsafe'
		p.a.nodes[int(id)] = node
	}
	return id
}

fn (p &Parser) unsafe_block_has_nil_tail(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return false
	}
	block := p.a.nodes[int(id)]
	if block.kind != .block || block.children_count == 0 {
		return false
	}
	mut tail := p.a.nodes[int(p.a.child(&block, block.children_count - 1))]
	if tail.kind == .expr_stmt && tail.children_count == 1 {
		tail = p.a.nodes[int(p.a.child(&tail, 0))]
	}
	return tail.kind == .nil_literal
}

fn (mut p Parser) parse_block_body() []flat.NodeId {
	block_start := p.tok_pos
	p.check(.lcbr)
	p.nested_block_depth++
	block_scope := p.block_local_type_scope(block_start)
	p.push_local_type_scope(block_scope)
	p.begin_comptime_value_scope()
	p.begin_local_binding_scope()
	p.predeclare_local_type_names_in_block(block_start)
	mut ids := []flat.NodeId{}
	for p.tok != .rcbr && p.tok != .eof {
		id := p.stmt()
		if expansion := p.expand_veb_template_stmt(id) {
			ids << expansion
			continue
		}
		if int(id) >= 0 {
			ids << id
		}
	}
	p.check(.rcbr)
	p.end_local_binding_scope()
	p.end_comptime_value_scope()
	if block_scope.len > 0 {
		p.pop_local_type_scope()
	}
	p.nested_block_depth--
	return ids
}

fn (mut p Parser) assign_or_expr_stmt() flat.NodeId {
	lhs := p.stmt_expr()
	if p.tok == .name && p.lit.len > 0 {
		line_end := p.s.src.index_after('\n', p.tok_pos) or { p.s.src.len }
		lhs_node := p.a.node(lhs)
		if lhs_node.kind == .ident && lhs_node.value.len > 0
			&& p.s.src[p.tok_pos..line_end].contains(':=') {
			p.record_diagnostic_span('unexpected name `${lhs_node.value}`', lhs_node.pos.offset, lhs_node.pos.end)
			for p.tok == .name {
				p.next()
			}
			if p.tok == .decl_assign {
				p.next()
				rhs := p.expr(.lowest)
				for p.tok == .comma {
					p.next()
					_ = p.expr(.lowest)
				}
				if p.tok == .semicolon {
					p.next()
				}
				start := p.add_child(rhs)
				return p.add_node(flat.Node{
					kind:           .expr_stmt
					children_start: start
					children_count: 1
				})
			}
		}
	}

	// multi-assign: a, b := expr1, expr2
	if p.tok == .comma {
		mut lhs_ids := []flat.NodeId{}
		lhs_ids << lhs
		for p.tok == .comma {
			p.next()
			mut lhs_is_mut := false
			if p.tok == .key_mut {
				lhs_is_mut = true
				p.next()
			}
			lhs_id := p.expr(.lowest)
			if lhs_is_mut {
				p.mark_node_mut(lhs_id)
			}
			lhs_ids << lhs_id
		}
		if p.tok == .decl_assign || token_is_assignment(p.tok) {
			if p.tok !in [.decl_assign, .assign] {
				p.record_diagnostic_span('unexpected ${p.tok}, expecting := or = or comma', p.tok_pos,
					p.tok_end)
			}
			formatter_op := p.formatter_assignment_op()
			op_start := p.tok_pos
			op_end := p.tok_end
			op_id := int(p.tok)
			p.next()
			mut rhs_ids := []flat.NodeId{}
			rhs_ids << p.expr(.lowest)
			for p.tok == .comma {
				p.next()
				rhs_ids << p.expr(.lowest)
			}
			if rhs_ids.len > lhs_ids.len {
				p.record_diagnostic_span('assignment mismatch: ${lhs_ids.len} variables ${rhs_ids.len} values',
					op_start, op_end)
			}
			mut all_ids := []flat.NodeId{cap: lhs_ids.len * 2}
			for i in 0 .. lhs_ids.len {
				all_ids << lhs_ids[i]
				// `:=` (op_id 12) introduces each left-hand side as a new local binding.
				if op_id == 12 {
					p.declare_local_binding_node(lhs_ids[i])
				}
				if i < rhs_ids.len {
					all_ids << rhs_ids[i]
					if op_id == 12 {
						p.remember_comptime_decl_value(lhs_ids[i], rhs_ids[i])
					} else {
						p.forget_comptime_lhs_value(lhs_ids[i])
					}
				} else {
					p.forget_comptime_lhs_value(lhs_ids[i])
				}
			}
			istart := p.add_children(all_ids)
			id := p.add_node(flat.Node{
				kind:           if op_id == 12 {
					flat.NodeKind.decl_assign
				} else {
					flat.NodeKind.assign
				}
				op:             token_id_to_op(op_id)
				value:          '${lhs_ids.len}'
				children_start: istart
				children_count: flat.child_count(all_ids.len)
			})
			p.record_formatter_assignment_op(id, formatter_op)
			return p.finish_assignment_stmt(id)
		}
		if p.tok == .semicolon {
			p.next()
		}
		mut stmt_ids := []flat.NodeId{cap: lhs_ids.len}
		for expr_id in lhs_ids {
			estart := p.add_child(expr_id)
			stmt_ids << p.add_node(flat.Node{
				kind:           .expr_stmt
				children_start: estart
				children_count: 1
			})
		}
		bstart := p.add_children(stmt_ids)
		// Preserve comma grouping so match tails do not absorb preceding statements.
		return p.add_node(flat.Node{
			kind:           .block
			value:          'comma_exprs'
			children_start: bstart
			children_count: flat.child_count(stmt_ids.len)
		})
	}

	if p.tok == .decl_assign {
		assign_start := p.tok_pos
		assign_end := p.tok_end
		p.next()
		// The compiler only treats `x := { ... }` as an ORM dynamic-where literal when a `sql`
		// block in the same file uses `x`. The formatter has no such luxury: the shape check
		// alone already rules out map literals (a top level `:` disqualifies), and reading one
		// as a map instead turns its conditions into keys with empty values.
		rhs_first_node := p.a.nodes.len
		outer_in_assign_rhs := p.in_assign_rhs
		p.in_assign_rhs = true
		rhs := if p.prefs.is_fmt && p.tok == .name && p.lit == 'sql' && p.peek() == .lcbr {
			// Keep standalone query-data assignments together without treating `sql`
			// in a control header as the start of a database expression.
			sql_start := p.tok_pos
			p.next()
			p.sql_expr(sql_start)
		} else if p.tok == .lcbr && (p.lhs_is_dynamic_sql_expr_alias(lhs) || p.prefs.is_fmt)
			&& p.current_lcbr_looks_query_data_literal() {
			p.sql_query_data_literal_expr()
		} else {
			p.expr(.lowest)
		}
		p.in_assign_rhs = outer_in_assign_rhs
		// An expression that deep is made of more nodes than that, all of them parsed
		// just now: nearly every declaration is known to be shallow without a walk.
		if !p.prefs.is_fmt && p.a.nodes.len - rhs_first_node > max_expr_depth
			&& p.expression_depth_exceeds(rhs, max_expr_depth) {
			p.record_diagnostic_span('expr level > ${max_expr_depth}', assign_start,
				assign_end)
		}
		mut rhs_ids := [rhs]
		for p.tok == .comma {
			p.next()
			rhs_ids << p.expr(.lowest)
		}
		p.remember_comptime_decl_value(lhs, rhs)
		p.declare_local_binding_node(lhs)
		mut all_ids := []flat.NodeId{cap: rhs_ids.len + 1}
		all_ids << lhs
		all_ids << rhs_ids
		istart := p.add_children(all_ids)
		id := p.add_node(flat.Node{
			kind:           .decl_assign
			op:             .assign
			value:          if rhs_ids.len > 1 { '1' } else { '' }
			children_start: istart
			children_count: flat.child_count(all_ids.len)
		})
		return p.finish_assignment_stmt(id)
	}

	if token_is_assignment(p.tok) {
		formatter_op := p.formatter_assignment_op()
		op_id := int(p.tok)
		p.next()
		rhs := p.expr(.lowest)
		p.forget_comptime_lhs_value(lhs)
		lhs_node := p.a.nodes[int(lhs)]
		if lhs_node.kind in [.array_literal, .array_init] && !p.prefs.is_fmt {
			p.record_diagnostic_span('cannot assign to an array literal', lhs_node.pos.offset,
				lhs_node.pos.end)
		}
		kind := if lhs_node.kind == .selector {
			flat.NodeKind.selector_assign
		} else if lhs_node.kind == .index {
			flat.NodeKind.index_assign
		} else {
			flat.NodeKind.assign
		}
		istart := p.add_children2(lhs, rhs)
		id := p.add_node(flat.Node{
			kind:           kind
			op:             token_id_to_op(op_id)
			children_start: istart
			children_count: 2
		})
		p.record_formatter_assignment_op(id, formatter_op)
		return p.finish_assignment_stmt(id)
	}

	if p.tok == .rpar {
		p.recover_unexpected_rpar()
	}
	if p.tok == .semicolon {
		p.next()
	}

	estart := p.add_child(lhs)
	return p.add_node(flat.Node{
		kind:           .expr_stmt
		children_start: estart
		children_count: 1
	})
}

fn (mut p Parser) finish_assignment_stmt(id flat.NodeId) flat.NodeId {
	if token_is_assignment(p.tok) {
		p.record_diagnostic_span('invalid expression: unexpected token `${p.tok.str()}`', p.tok_pos,
			p.tok_end)
		for p.tok != .semicolon && p.tok != .rcbr && p.tok != .eof {
			p.next()
		}
	}
	if p.tok == .attribute && p.prev_tok_end > 0
		&& p.line_nr_for_pos(p.prev_tok_end - 1) == p.line_nr_for_pos(p.tok_pos) {
		attr_start := clamp_source_offset(p.tok_pos, p.s.src.len)
		parsed := p.parse_single_field_attr_group()
		if parsed.attrs.len != 1 {
			if !p.prefs.is_fmt {
				p.record_diagnostic_span('assignment attributes support at most one argument', attr_start, clamp_source_offset(p.prev_tok_end, p.s.src.len))
			}
		} else {
			attr := parsed.attrs[0].trim_space()
			if attr == 'freed' && int(id) >= 0 && int(id) < p.a.nodes.len {
				p.a.nodes[int(id)].set_freed_assignment(true)
			} else if attr.starts_with('freed:') && !p.prefs.is_fmt {
				p.record_diagnostic_span('assignment attribute `freed` does not accept an argument', attr_start, clamp_source_offset(p.prev_tok_end, p.s.src.len))
			}
		}
		attr_end := clamp_source_offset(p.prev_tok_end, p.s.src.len)
		if p.prefs.is_fmt && attr_end >= attr_start {
			p.a.formatter_sources[int(id)] = p.s.src[attr_start..attr_end].clone()
		}
	}
	if p.tok == .semicolon {
		p.next()
	}
	return id
}

fn (p &Parser) expression_depth_exceeds(root flat.NodeId, max_depth int) bool {
	mut ids := [root]
	mut depths := [1]
	for ids.len > 0 {
		id := ids.pop()
		depth := depths.pop()
		if depth > max_depth {
			return true
		}
		if int(id) < 0 || int(id) >= p.a.nodes.len {
			continue
		}
		node := p.a.nodes[int(id)]
		for i in 0 .. node.children_count {
			ids << p.a.child(&node, i)
			depths << depth + 1
		}
	}
	return false
}

fn (p &Parser) lhs_is_dynamic_sql_expr_alias(lhs flat.NodeId) bool {
	if int(lhs) < 0 || int(lhs) >= p.a.nodes.len {
		return false
	}
	node := p.a.nodes[int(lhs)]
	return node.kind == .ident && node.value in p.sql_query_data_aliases
}

// source_may_have_dynamic_sql reports whether `src` can hold a `dynamic` query,
// which collect_sql_query_data_aliases looks for by scanning the whole file. Such
// a query is the word `dynamic` inside a block after the word `sql`. Words in
// comments and strings count as well, so it can answer yes without a query, but
// never no with one.
fn source_may_have_dynamic_sql(src string) bool {
	sql_at := source_sql_word_index(src)
	return sql_at >= 0 && source_word_index(src, 'dynamic', sql_at + 1) >= 0
}

// source_sql_word_index returns what source_word_index(src, 'sql', 0) does. Nearly
// no source holds the word, so it looks for its `q`, a byte that few of them hold
// at all, instead of comparing the word at each byte.
@[direct_array_access]
fn source_sql_word_index(src string) int {
	mut q := 1
	for {
		q = source_index_u8(src, `q`, q)
		if q < 0 {
			return -1
		}
		at := q - 1
		end := at + 3
		if end <= src.len && src[at] == `s` && src[q + 1] == `l` {
			starts_token := at == 0 || !(src[at - 1].is_letter() || src[at - 1] == `_`)
			ends_token := end >= src.len || !(src[end].is_alnum() || src[end] == `_`)
			if starts_token && ends_token {
				return at
			}
		}
		q++
	}
	return -1
}

// source_has_struct_or_union reports whether `src` holds `struct` or `union`
// anywhere, as `src.contains('struct') || src.contains('union')` does. Both words
// hold a `u`, which is far rarer than their first byte, so one scan for it serves
// the two of them.
@[direct_array_access]
fn source_has_struct_or_union(src string) bool {
	mut u := 0
	for {
		u = source_index_u8(src, `u`, u)
		if u < 0 {
			return false
		}
		if u >= 3 && u + 2 < src.len && src[u - 3] == `s` && src[u - 2] == `t`
			&& src[u - 1] == `r` && src[u + 1] == `c` && src[u + 2] == `t` {
			return true
		}
		if u + 4 < src.len && src[u + 1] == `n` && src[u + 2] == `i` && src[u + 3] == `o`
			&& src[u + 4] == `n` {
			return true
		}
		u++
	}
	return false
}

// source_word_index returns the first index from `start` where `word` can be a
// whole token: no letter or `_` right before it (a digit can end a number), and
// no identifier byte right after it. It returns -1 without one.
fn source_word_index(src string, word string, start int) int {
	mut from := start
	for {
		at := src.index_after_(word, from)
		if at < 0 {
			return -1
		}
		end := at + word.len
		starts_token := at == 0 || !(src[at - 1].is_letter() || src[at - 1] == `_`)
		ends_token := end >= src.len || !(src[end].is_alnum() || src[end] == `_`)
		if starts_token && ends_token {
			return at
		}
		from = at + 1
	}
	return -1
}

fn (mut p Parser) collect_sql_query_data_aliases() {
	saved_s := p.s
	saved_tok := p.tok
	saved_lit := p.lit
	saved_tok_pos := p.tok_pos
	saved_tok_end := p.tok_end
	saved_peek_tok := p.peek_tok
	saved_peek_lit := p.peek_lit
	saved_peek_pos := p.peek_pos
	saved_peek_end := p.peek_end
	saved_has_peek := p.has_peek
	p.has_peek = false
	p.next()
	for p.tok != .eof {
		if p.tok == .name && p.lit == 'sql' {
			p.next()
			if p.advance_to_sql_block_lcbr() {
				p.collect_sql_query_data_aliases_from_tokens(p.sql_block_tokens())
				continue
			}
			continue
		}
		p.next()
	}
	p.s = saved_s
	p.tok = saved_tok
	p.lit = saved_lit
	p.tok_pos = saved_tok_pos
	p.tok_end = saved_tok_end
	p.peek_tok = saved_peek_tok
	p.peek_lit = saved_peek_lit
	p.peek_pos = saved_peek_pos
	p.peek_end = saved_peek_end
	p.has_peek = saved_has_peek
}

fn (mut p Parser) advance_to_sql_block_lcbr() bool {
	if p.tok != .name {
		return false
	}
	p.next()
	for p.tok == .dot {
		p.next()
		if p.tok != .name && !p.tok.is_keyword() {
			return false
		}
		p.next()
	}
	return p.tok == .lcbr
}

fn (mut p Parser) collect_sql_query_data_aliases_from_tokens(tokens []string) {
	mut i := 0
	for i < tokens.len {
		if tokens[i] == 'dynamic' && i + 1 < tokens.len {
			stmt_start := i + 1
			stmt_end := sql_next_statement_start(tokens, stmt_start + 1)
			match tokens[stmt_start] {
				'select' {
					p.collect_dynamic_sql_where_aliases(tokens[stmt_start + 1..stmt_end])
				}
				'update' {
					p.collect_dynamic_sql_update_aliases(tokens[stmt_start + 1..stmt_end])
				}
				else {}
			}

			i = stmt_end
			continue
		}
		i++
	}
}

fn (mut p Parser) collect_dynamic_sql_update_aliases(tokens []string) {
	mut i := 0
	for i < tokens.len {
		if tokens[i] == 'set' {
			end := sql_dynamic_update_set_clause_end(tokens, i + 1)
			p.collect_sql_query_data_alias(tokens[i + 1..end])
			i = end
			continue
		}
		if tokens[i] == 'where' {
			end := sql_dynamic_where_clause_end(tokens, i + 1)
			p.collect_sql_query_data_alias(tokens[i + 1..end])
			i = end
			continue
		}
		i++
	}
}

fn (mut p Parser) collect_dynamic_sql_where_aliases(tokens []string) {
	mut i := 0
	for i < tokens.len {
		if tokens[i] == 'where' {
			end := sql_dynamic_where_clause_end(tokens, i + 1)
			p.collect_sql_query_data_alias(tokens[i + 1..end])
			i = end
			continue
		}
		i++
	}
}

fn (mut p Parser) collect_sql_query_data_alias(tokens []string) {
	if tokens.len == 1 && sql_query_data_alias_token(tokens[0]) {
		p.sql_query_data_aliases[tokens[0]] = true
	}
}

fn sql_next_statement_start(tokens []string, start int) int {
	mut depth := 0
	for i in start .. tokens.len {
		tok := tokens[i]
		if tok in ['{', '(', '['] {
			depth++
		} else if tok in ['}', ')', ']'] {
			if depth > 0 {
				depth--
			}
		}
		if depth == 0 && sql_token_starts_statement(tokens, i) {
			if i > 0 && tokens[i - 1] == 'dynamic' && sql_token_starts_statement(tokens, i - 1) {
				continue
			}
			return i
		}
	}
	return tokens.len
}

fn sql_dynamic_where_clause_end(tokens []string, start int) int {
	return sql_dynamic_clause_end(tokens, start, ['order', 'limit', 'offset'])
}

fn sql_dynamic_update_set_clause_end(tokens []string, start int) int {
	return sql_dynamic_clause_end(tokens, start, ['where'])
}

fn sql_dynamic_clause_end(tokens []string, start int, stop_tokens []string) int {
	mut depth := 0
	for i in start .. tokens.len {
		tok := tokens[i]
		if tok in ['{', '(', '['] {
			depth++
		} else if tok in ['}', ')', ']'] {
			if depth > 0 {
				depth--
			}
		}
		if depth == 0 && tok in stop_tokens {
			return i
		}
	}
	return tokens.len
}

fn sql_query_data_alias_token(name string) bool {
	if name.len == 0 || name[0].is_digit() || name in sql_query_data_alias_reserved_tokens {
		return false
	}
	for ch in name.bytes() {
		if !((ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`)
			|| (ch >= `0` && ch <= `9`) || ch == `_`) {
			return false
		}
	}
	return true
}

fn (mut p Parser) current_lcbr_looks_query_data_literal() bool {
	if p.tok != .lcbr {
		return false
	}
	saved_s := p.s
	saved_tok := p.tok
	saved_lit := p.lit
	saved_tok_pos := p.tok_pos
	saved_tok_end := p.tok_end
	saved_peek_tok := p.peek_tok
	saved_peek_lit := p.peek_lit
	saved_peek_pos := p.peek_pos
	saved_peek_end := p.peek_end
	saved_has_peek := p.has_peek
	p.next()
	mut depth := 1
	mut looks_query_data := false
	for depth > 0 && p.tok != .eof {
		if p.tok == .lcbr {
			depth++
			p.next()
			continue
		}
		if p.tok == .rcbr {
			depth--
			if depth == 0 {
				break
			}
			p.next()
			continue
		}
		if depth == 1 {
			if p.tok == .colon {
				looks_query_data = false
				break
			}
			if p.tok in [.assign, .eq, .ne, .lt, .le, .gt, .ge, .key_in, .not_in, .key_is, .not_is,
				.key_if]
				|| (p.tok == .name && p.lit in ['like', 'ilike']) {
				looks_query_data = true
			}
		}
		p.next()
	}
	p.s = saved_s
	p.tok = saved_tok
	p.lit = saved_lit
	p.tok_pos = saved_tok_pos
	p.tok_end = saved_tok_end
	p.peek_tok = saved_peek_tok
	p.peek_lit = saved_peek_lit
	p.peek_pos = saved_peek_pos
	p.peek_end = saved_peek_end
	p.has_peek = saved_has_peek
	return looks_query_data
}

fn (mut p Parser) assign_or_expr_inline() flat.NodeId {
	lhs := p.expr(.lowest)

	if token_is_assignment(p.tok) {
		formatter_op := p.formatter_assignment_op()
		op_id := int(p.tok)
		p.next()
		rhs := p.expr(.lowest)
		lhs_node := p.a.nodes[int(lhs)]
		kind := if lhs_node.kind == .selector {
			flat.NodeKind.selector_assign
		} else if lhs_node.kind == .index {
			flat.NodeKind.index_assign
		} else {
			flat.NodeKind.assign
		}
		istart := p.add_children2(lhs, rhs)
		id := p.add_node(flat.Node{
			kind:           kind
			op:             token_id_to_op(op_id)
			children_start: istart
			children_count: 2
		})
		return p.record_formatter_assignment_op(id, formatter_op)
	}

	estart := p.add_child(lhs)
	return p.add_node(flat.Node{
		kind:           .expr_stmt
		children_start: estart
		children_count: 1
	})
}

fn (mut p Parser) for_post_clause() flat.NodeId {
	mut exprs := []flat.NodeId{}
	// Capture each expression's end token as it is parsed; a comma-separated post
	// clause is only wrapped after all of them are consumed, when prev_tok_end no
	// longer reflects the individual expressions.
	mut ends := []int{}
	exprs << p.expr(.lowest)
	ends << p.prev_tok_end
	if p.tok == .decl_assign && !p.prefs.is_fmt {
		p.record_diagnostic_span('for loop post statement cannot be a variable declaration', p.tok_pos, p.tok_end)
	}
	if p.tok == .comma {
		for p.tok == .comma {
			p.next()
			exprs << p.expr(.lowest)
			ends << p.prev_tok_end
			if token_is_assignment(p.tok) {
				break
			}
		}
		if token_is_assignment(p.tok) {
			return p.for_post_multi_assign(exprs)
		}
		return p.for_post_block_from_exprs(exprs, ends)
	}
	if token_is_assignment(p.tok) {
		return p.for_post_assign(exprs[0])
	}
	return p.for_post_expr_stmt(exprs[0])
}

fn (mut p Parser) for_post_multi_assign(lhs_ids []flat.NodeId) flat.NodeId {
	formatter_op := p.formatter_assignment_op()
	op_id := int(p.tok)
	p.next()
	mut rhs_ids := []flat.NodeId{}
	rhs_ids << p.expr(.lowest)
	for p.tok == .comma {
		p.next()
		rhs_ids << p.expr(.lowest)
	}
	mut all_ids := []flat.NodeId{cap: lhs_ids.len * 2}
	for i in 0 .. lhs_ids.len {
		all_ids << lhs_ids[i]
		if i < rhs_ids.len {
			all_ids << rhs_ids[i]
		}
	}
	arity_msg := if lhs_ids.len == rhs_ids.len || rhs_ids.len == 1 {
		''
	} else {
		'for post assignment mismatch: ${lhs_ids.len} variables but ${rhs_ids.len} values'
	}
	start := p.add_children(all_ids)
	anchor := if all_ids.len > 0 { all_ids[0] } else { flat.empty_node }
	id := p.add_node_from(flat.Node{
		kind:           .assign
		value:          if arity_msg.len > 0 { arity_msg } else { '${lhs_ids.len}' }
		op:             token_id_to_op(op_id)
		children_start: start
		children_count: flat.child_count(all_ids.len)
	}, anchor)
	return p.record_formatter_assignment_op(id, formatter_op)
}

fn (mut p Parser) for_post_assign(lhs flat.NodeId) flat.NodeId {
	formatter_op := p.formatter_assignment_op()
	op_id := int(p.tok)
	p.next()
	mut rhs_ids := []flat.NodeId{}
	rhs_ids << p.expr(.lowest)
	for p.tok == .comma {
		p.next()
		rhs_ids << p.expr(.lowest)
	}
	lhs_node := p.a.nodes[int(lhs)]
	kind := if lhs_node.kind == .selector {
		flat.NodeKind.selector_assign
	} else if lhs_node.kind == .index {
		flat.NodeKind.index_assign
	} else {
		flat.NodeKind.assign
	}
	start := p.add_children2(lhs, rhs_ids[0])
	id := p.add_node_from(flat.Node{
		kind:           kind
		value:          if rhs_ids.len == 1 {
			''
		} else {
			'for post assignment mismatch: 1 variables but ${rhs_ids.len} values'
		}
		op:             token_id_to_op(op_id)
		children_start: start
		children_count: 2
	}, lhs)
	return p.record_formatter_assignment_op(id, formatter_op)
}

fn (mut p Parser) for_post_expr_stmt(expr flat.NodeId) flat.NodeId {
	start := p.add_child(expr)
	return p.add_node_from(flat.Node{
		kind:           .expr_stmt
		children_start: start
		children_count: 1
	}, expr)
}

// for_post_expr_stmt_ending wraps a post-clause expression whose end token is no
// longer current (the following comma-separated expressions have been parsed), so
// the wrapper spans just this expression rather than the whole clause.
fn (mut p Parser) for_post_expr_stmt_ending(expr flat.NodeId, end int) flat.NodeId {
	start := p.add_child(expr)
	mut start_off := p.node_start(expr)
	if start_off < 0 {
		start_off = end
	}
	span := token.new_span(p.cur_file_id, clamp_source_offset(start_off, p.s.src.len), clamp_source_offset(end, p.s.src.len))
	return p.a.add_node(flat.Node{
		kind:           .expr_stmt
		children_start: start
		children_count: 1
		pos:            span
	})
}

fn (mut p Parser) for_post_block_from_exprs(exprs []flat.NodeId, ends []int) flat.NodeId {
	mut stmts := []flat.NodeId{cap: exprs.len}
	for i, expr in exprs {
		stmts << p.for_post_expr_stmt_ending(expr, ends[i])
	}
	start := p.add_children(stmts)
	anchor := if stmts.len > 0 { stmts[0] } else { flat.empty_node }
	return p.add_node_from(flat.Node{
		kind:           .block
		children_start: start
		children_count: flat.child_count(stmts.len)
	}, anchor)
}

fn (mut p Parser) defer_stmt() flat.NodeId {
	defer_start := p.span_start()
	if p.defer_depth > 0 && !p.prefs.is_fmt {
		p.record_diagnostic_span('`defer` blocks cannot be nested', p.tok_pos, p.tok_end)
	}
	p.next() // skip 'defer'
	mut mode := ''
	if p.tok == .lpar {
		p.next()
		if p.tok == .key_fn {
			mode = 'function'
			p.next()
		} else if p.tok == .name {
			mode = 'invalid:' + p.lit
			p.next()
		}
		p.check(.rpar)
		for p.tok == .semicolon {
			p.next()
		}
	}
	outer_defer_result_allowed := p.defer_result_allowed
	p.defer_result_allowed = outer_defer_result_allowed || mode == 'function'
		|| (p.defer_depth == 0 && p.nested_block_depth == 0)
	p.defer_depth++
	outer_defer_unsafe_depth := p.defer_unsafe_depth
	p.defer_unsafe_depth = p.unsafe_depth
	body := p.block_stmt()
	p.defer_unsafe_depth = outer_defer_unsafe_depth
	p.defer_depth--
	p.defer_result_allowed = outer_defer_result_allowed
	dstart := p.add_child(body)
	return p.add_node(flat.Node{
		kind:           .defer_stmt
		children_start: dstart
		children_count: 1
		value:          mode
		pos:            p.span_to(defer_start)
	})
}

fn (mut p Parser) assert_stmt() flat.NodeId {
	assert_start := p.span_start()
	p.next() // skip 'assert'
	cond := p.expr(.lowest)
	p.reject_range_condition_expr(cond)
	mark := p.pending_children.len
	defer {
		p.pending_children.trim(mark)
	}
	p.pending_children << cond
	// optional message: assert cond, 'message'
	if p.tok == .comma {
		p.next()
		p.pending_children << p.expr(.lowest)
	} else if p.tok !in [.semicolon, .rcbr, .eof, .key_return, .key_break, .key_continue] {
		literal := if p.tok == .string && p.lit.len >= 2 { p.lit[1..p.lit.len - 1] } else { p.lit }
		got := if literal == '' { '`${p.tok.str()}`' } else { '${p.tok.str()} `${literal}`' }
		p.record_diagnostic_span('unexpected ${got}, expecting `,`', p.tok_pos, p.tok_end)
		for p.tok !in [.semicolon, .rcbr, .eof] {
			p.next()
		}
	}
	if p.tok == .semicolon {
		p.next()
	}

	astart := p.copy_pending_children(mark)
	return p.add_node(flat.Node{
		kind:           .assert_stmt
		children_start: astart
		children_count: flat.child_count(p.pending_children.len - mark)
		pos:            p.span_to(assert_start)
	})
}

fn (mut p Parser) goto_stmt() flat.NodeId {
	p.next() // skip 'goto'
	label_pos := p.current_pos()
	label := p.expect_name()
	if p.tok == .semicolon {
		p.next()
	}
	return p.a.add_node(flat.Node{
		kind:  .goto_stmt
		value: label
		pos:   label_pos
	})
}

fn (mut p Parser) track_inline_asm_mnemonic(state InlineAsmMnemonicState, is_x86 bool, is_amd64 bool) InlineAsmMnemonicState {
	if p.current_token_is_newline_semicolon() {
		return .expect_mnemonic
	}
	mut current_state := if p.inline_asm_source_gap_has_newline(p.prev_tok_end, p.tok_pos) {
		InlineAsmMnemonicState.expect_mnemonic
	} else {
		state
	}
	if current_state == .encoding_prefix && p.tok != .dot {
		current_state = .expect_mnemonic
	}
	match current_state {
		.expect_mnemonic {
			if p.tok == .dot {
				return .after_dot
			}
			if is_x86 && p.tok == .key_lock {
				if p.inline_asm_token_is_same_line_label() {
					return .maybe_label
				}
				p.validate_inline_asm_lock_instruction()
				return .expect_mnemonic
			}
			if is_amd64 && p.lit in inline_asm_encoding_prefixes_before_mnemonic {
				if p.inline_asm_token_is_same_line_label() {
					return .maybe_label
				}
				return .encoding_prefix
			}
			if is_x86 && p.lit in inline_asm_prefixes_before_mnemonic {
				if p.inline_asm_token_is_same_line_label() {
					return .maybe_label
				}
				return .expect_mnemonic
			}
			return .maybe_label
		}
		.after_dot {
			return .maybe_label
		}
		.encoding_prefix {
			return .encoding_prefix_dot
		}
		.encoding_prefix_dot {
			return .encoding_prefix
		}
		.maybe_label {
			return if p.tok == .colon { .expect_mnemonic } else { .operands }
		}
		.operands {
			return .operands
		}
	}
}

fn (mut p Parser) inline_asm_token_is_same_line_label() bool {
	return p.peek() == .colon
		&& !p.inline_asm_source_gap_has_newline(p.tok_end, p.peek_pos)
}

fn (p &Parser) inline_asm_source_gap_has_newline(start int, end int) bool {
	if start < 0 || start >= end || end > p.s.src.len {
		return false
	}
	for i := start; i < end; i++ {
		if p.s.src[i] == `\n` {
			return true
		}
	}
	return false
}

fn (mut p Parser) validate_inline_asm_lock_instruction() {
	if p.prefs.is_fmt {
		return
	}
	p.peek()
	if p.peek_tok == .eof {
		p.record_diagnostic('The lock prefix cannot be used on this instruction', p.s.src.len)
		return
	}
	has_suffix := p.peek_lit.len > 0
		&& p.peek_lit[p.peek_lit.len - 1] in [`b`, `w`, `l`, `q`]
	if p.inline_asm_source_gap_has_newline(p.tok_end, p.peek_pos)
		|| !(p.peek_lit in inline_asm_allowed_lock_instructions
			|| (has_suffix
				&& p.peek_lit[..p.peek_lit.len - 1] in inline_asm_allowed_lock_instructions)) {
		p.record_diagnostic_span('The lock prefix cannot be used on this instruction', p.peek_pos, p.peek_end)
	}
}

fn (mut p Parser) asm_stmt() flat.NodeId {
	asm_pos := p.tok_pos
	p.next() // skip 'asm'
	mut is_goto := false
	if p.tok == .key_goto {
		is_goto = true
		p.next()
	}
	// consume optional volatile keyword
	if p.tok == .key_volatile || (p.tok == .name && p.lit == 'volatile') {
		p.next()
	}
	// V assembly blocks name their instruction set before `{` (`asm arm64 { ... }`), then
	// optionally the `raw` and `intel` template modifiers (`asm amd64 raw intel { ... }`).
	mut asm_arch := ''
	mut is_raw := false
	mut is_intel := false
	if p.tok == .name {
		asm_arch = p.lit
		p.next()
		if asm_arch == 'ia' && p.tok == .minus && p.peek() == .number && p.peek_lit == '32' {
			asm_arch = 'ia-32'
			p.next()
			p.next()
		}
	}
	for p.tok == .name {
		modifier_pos := p.tok_pos
		match p.lit {
			'raw' {
				if is_raw && !p.prefs.is_fmt {
					p.record_diagnostic('duplicate `raw` assembly modifier', modifier_pos)
				}
				is_raw = true
			}
			'intel' {
				if is_intel && !p.prefs.is_fmt {
					p.record_diagnostic('duplicate `intel` assembly modifier', modifier_pos)
				}
				is_intel = true
			}
			else {}
		}
		p.next()
	}
	if !p.prefs.is_fmt {
		if is_goto && p.prefs.backend != 'c' {
			p.record_diagnostic('`asm goto` is only supported by the C backend', asm_pos)
		}
		if is_intel && pref.normalized_arch(asm_arch) !in ['amd64', 'x86'] {
			p.record_diagnostic('the `intel` assembly modifier is only supported for i386 and amd64', asm_pos)
		}
		if p.prefs.backend != 'c' {
			if is_raw {
				p.record_diagnostic('the `raw` assembly modifier is only supported by the C backend', asm_pos)
			}
			if is_intel {
				p.record_diagnostic('the `intel` assembly modifier is only supported by the C backend', asm_pos)
			}
		}
	}
	// Consume the asm block while retaining its exact source. Inline assembly uses
	// a line-sensitive syntax that cannot be reconstructed from the normal token
	// stream after comments and automatic semicolons have been discarded.
	mut has_memory_clobber := false
	mut has_unsupported_content := false
	mut section := 0
	mut io_exprs := []flat.NodeId{}
	mut mnemonic_state := InlineAsmMnemonicState.expect_mnemonic
	normalized_asm_arch := pref.normalized_arch(asm_arch)
	is_x86_asm := normalized_asm_arch in ['amd64', 'x86']
	is_amd64_asm := normalized_asm_arch == 'amd64'
	if p.tok == .lcbr {
		mut depth := 1
		p.next()
		for depth > 0 && p.tok != .eof {
			if depth == 1 && section == 0 {
				mnemonic_state = p.track_inline_asm_mnemonic(mnemonic_state, is_x86_asm, is_amd64_asm)
			}
			if p.tok == .lcbr {
				depth++
			} else if p.tok == .rcbr {
				depth--
				if depth == 0 {
					p.next()
					break
				}
			} else if depth == 1 && p.tok == .semicolon && p.tok_pos >= 0 && p.tok_pos < p.s.src.len
				&& p.s.src[p.tok_pos] == `;` {
				section++
				p.next()
				continue
			} else if depth == 1 && section in [1, 2] && p.tok == .lpar {
				has_unsupported_content = true
				p.next()
				if p.tok != .rpar && p.tok != .eof {
					io_exprs << p.expr(.lowest)
				}
				p.check(.rpar)
				continue
			} else if depth == 1 && p.tok != .semicolon {
				if is_raw && section == 0 && !p.prefs.is_fmt {
					if p.tok != .string {
						p.record_diagnostic('raw assembly templates must contain only double-quoted string literals', p.tok_pos)
					} else if !p.lit.starts_with('"') {
						p.record_diagnostic('raw assembly templates must use double-quoted string literals', p.tok_pos)
					}
				}
				if p.tok == .name && p.lit == 'memory' {
					has_memory_clobber = true
				} else {
					has_unsupported_content = true
				}
			}
			p.next()
		}
	}
	if p.tok == .semicolon {
		p.next()
	}
	asm_end := clamp_source_offset(p.prev_tok_end, p.s.src.len)
	raw_source := if asm_pos >= 0 && asm_pos < asm_end { p.s.src[asm_pos..asm_end] } else { '' }
	if !p.prefs.is_fmt && normalized_asm_arch == 'ppc' && !is_raw
		&& (p.prefs.backend != 'c' || has_unsupported_content) {
		p.record_diagnostic('PowerPC inline assembly requires the `raw` modifier', asm_pos)
	}
	// An empty template with only a memory clobber is architecture independent;
	// it lowers to a compiler barrier even when the block names another ISA.
	can_lower := (!has_unsupported_content && has_memory_clobber)
		|| (p.supports_c_inline_asm_lowering()
			&& comptime_flag_is_target_arch(asm_arch, p.prefs.target.arch))
		|| (p.supports_native_inline_asm_lowering()
			&& comptime_flag_is_target_arch(asm_arch, p.prefs.target.arch))
		|| (p.prefs.backend == 'c' && p.cross_asm_arch != ''
			&& normalized_asm_arch == p.cross_asm_arch)
	if !p.prefs.is_fmt && !p.prefs.supports_inline_asm && !can_lower
		&& (has_memory_clobber || has_unsupported_content) {
		p.record_diagnostic(p.unsupported_inline_asm_message(asm_arch), asm_pos)
	}
	id := p.add_node(flat.Node{
		kind:           .asm_stmt
		value:          raw_source
		children_start: p.add_children(io_exprs)
		children_count: flat.child_count(io_exprs.len)
		pos:            p.span_to(asm_pos)
	})
	// Portable C resolves top-level declaration guards on the host. Keep the
	// ISA guard on the instruction itself so an implicit else cannot leak it
	// into the generated code for a third architecture.
	if p.cross_asm_pair && p.cross_asm_arch in ['amd64', 'arm64']
		&& normalized_asm_arch == p.cross_asm_arch && has_unsupported_content {
		return p.comptime_if_node(p.cross_asm_arch, id, flat.empty_node)
	}
	if p.prefs.is_fmt {
		end := int_min(p.a.node(id).pos.end, p.s.src.len)
		p.a.formatter_sources[int(id)] = p.s.src[asm_pos..end]
	}
	return id
}

// inline_asm_c_lowering_arches are the architectures whose inline assembly the C backend
// lowers to GNU `asm()`.
const inline_asm_c_lowering_arches = ['amd64', 'arm64', 'x86', 'riscv64', 'riscv32', 'ppc', 'arm32',
	'ppc64', 'ppc64le', 's390x', 'loongarch64', 'sparc64']

fn (p &Parser) supports_c_inline_asm_lowering() bool {
	return p.prefs.backend == 'c' && p.prefs.target.arch in inline_asm_c_lowering_arches
}

// supports_native_inline_asm_lowering reports whether the SSA native backend lowers
// an inline assembly block for its own target architecture. A block for another
// architecture is declined, which keeps a `$if` guard for it effective.
fn (p &Parser) supports_native_inline_asm_lowering() bool {
	return (p.prefs.backend in ['amd64', 'x64'] && p.prefs.target.arch == 'amd64')
		|| (p.prefs.backend == 'arm64' && p.prefs.target.arch == 'arm64')
}

// inline_asm_comptime_flag returns the `$if` flag that is true only in a build for the
// canonical architecture `arch`. The block header accepts more spellings than `$if` does
// (`x86_64`, `i686`, `riscv64`), and `$if x64` tests the pointer width rather than the
// architecture, so a hint cannot echo the spelling the block used.
fn inline_asm_comptime_flag(arch string) string {
	return match arch {
		'x86' { 'i386' }
		'riscv64' { 'rv64' }
		'riscv32' { 'rv32' }
		else { arch }
	}
}

// unsupported_inline_asm_message explains why an inline assembly block cannot be lowered.
// The C backend lowers a block for the build's own architecture, so a block for another
// architecture is a mismatch with the target, not a missing feature; the message names the
// `$if` guard and, where the C backend can lower that architecture, the `-arch` flag that
// fixes it. Other backends do not lower inline assembly.
fn (p &Parser) unsupported_inline_asm_message(asm_arch string) string {
	target := p.prefs.target.arch
	// `asm raw {` names a modifier where the architecture belongs.
	named := asm_arch !in ['', 'raw', 'intel']
	arch := pref.normalized_arch(asm_arch)
	if named && !pref.is_supported_arch(arch) {
		return 'unknown inline assembly architecture `${asm_arch}`'
	}
	// A guard only helps when it is false in this build.
	guard := if named && arch != target {
		'; guard the block with `\$if ${inline_asm_comptime_flag(arch)} {}`'
	} else {
		''
	}
	if !p.supports_c_inline_asm_lowering() {
		if p.prefs.backend == 'c' {
			return 'inline assembly is not supported by the C backend for the `${target}` target${guard}'
		}
		return 'inline assembly is not supported by the `${p.prefs.backend}` backend${guard}'
	}
	if !named {
		return 'inline assembly must name its architecture, for example `asm ${target} { ... }`'
	}
	// `asm x32` names the x86 target by a spelling the block header does not accept.
	accepted := comptime_flag_is_target_arch(asm_arch, arch)
	if arch == target {
		return '`asm ${asm_arch}` does not name the `${target}` target; write `asm ${target} { ... }`'
	}
	mut hint := guard
	if arch in inline_asm_c_lowering_arches {
		hint += if accepted {
			' or build with `-arch ${arch}`'
		} else {
			', or write `asm ${arch} { ... }` and build with `-arch ${arch}`'
		}
	}
	return '`asm ${asm_arch}` block in a build for the `${target}` target${hint}'
}

// ==================== expressions (Pratt parser) ====================

fn (mut p Parser) expr(min_bp token.BindingPower) flat.NodeId {
	return p.expr_with_context(min_bp, false)
}

// A field boundary follows only this expression's unary and infix operands.
// Delimited expressions and nested function bodies start with a fresh context.
fn (mut p Parser) expr_with_context(min_bp token.BindingPower, stop_at_struct_field bool) flat.NodeId {
	lhs := p.prefix_expr(stop_at_struct_field)
	return p.expr_with_lhs_context(lhs, min_bp, false, false, false, stop_at_struct_field)
}

fn (mut p Parser) array_element_expr() flat.NodeId {
	lhs := p.prefix_expr(false)
	return p.expr_with_lhs_context(lhs, .lowest, false, false, true, false)
}

fn (mut p Parser) expr_with_lhs(first flat.NodeId, min_bp token.BindingPower) flat.NodeId {
	return p.expr_with_lhs_context(first, min_bp, false, false, false, false)
}

// A statement starting with an identifier treats `<<` as append, whose right
// side is the whole expression. In a value branch only the final statement
// yields a value, so it uses ordinary shift precedence. Earlier appends, and
// branches of statement-form if/match/unsafe, retain their statement grammar.
fn (mut p Parser) value_branch(id flat.NodeId) flat.NodeId {
	if int(id) < 0 {
		return id
	}
	node := p.a.node(id)
	match node.kind {
		.if_expr, .match_stmt {
			for i in 1 .. node.children_count {
				p.value_branch(p.a.child(node, i))
			}
		}
		.block, .match_branch, .expr_stmt {
			if node.children_count > 0 {
				p.value_branch(p.a.child(node, node.children_count - 1))
			}
		}
		.infix {
			if node.op == .left_shift {
				p.restore_shift_precedence(id)
			}
		}
		else {}
	}
	return id
}

// Rotate a << (b op c) to (a << b) op c down the unparenthesized left
// spine. Only exponentiation binds more tightly than shift. Reuse both
// nodes so each child still precedes its parent in the flat tree.
fn (mut p Parser) restore_shift_precedence(id flat.NodeId) {
	mut shift_id := id
	for {
		shift := p.a.node(shift_id)
		rhs_id := p.a.child(shift, 1)
		rhs := p.a.node(rhs_id)
		if rhs.kind != .infix || rhs.op == .power || rhs.children_count != 2 {
			break
		}
		lhs := p.a.child(shift, 0)
		middle := p.a.child(rhs, 0)
		p.a.nodes[int(shift_id)].op = rhs.op
		p.a.children[shift.children_start] = rhs_id
		p.a.children[shift.children_start + 1] = p.a.child(rhs, 1)
		p.a.nodes[int(rhs_id)].op = .left_shift
		p.a.nodes[int(rhs_id)].pos = token.new_span(shift.pos.id, shift.pos.offset, p.a.node(middle).pos.end)
		p.a.children[rhs.children_start] = lhs
		p.a.children[rhs.children_start + 1] = middle
		shift_id = rhs_id
	}
}

fn (mut p Parser) stmt_expr() flat.NodeId {
	is_stmt_ident := p.tok_can_be_decl_name()
	lhs := p.prefix_expr(false)
	return p.expr_with_lhs_context(lhs, .lowest, is_stmt_ident, false, false, false)
}

fn (mut p Parser) expr_with_lhs_context(first flat.NodeId, min_bp token.BindingPower, is_stmt_ident bool, stop_before_or bool, stop_at_array_element bool, stop_at_struct_field bool) flat.NodeId {
	nodes_before := p.a.nodes.len
	mut lhs := first
	for {
		// C translations can start a dereference assignment immediately after a
		// postfix increment. Keep the next line out of the previous expression.
		if p.is_translated && p.prev_tok_end >= 2
			&& p.s.src[p.prev_tok_end - 2..p.prev_tok_end] in ['++', '--']
			&& p.line_nr_for_pos(p.prev_tok_end - 1) < p.line_nr_for_pos(p.tok_pos)
			&& p.translated_postfix_line_starts_deref_assignment() {
			break
		}
		if p.in_struct_init_value > 0 && (p.tok == .name || p.tok.is_keyword())
			&& p.peek() == .colon {
			break
		}
		// In an enum, a keyword after the newline names the next field (`a = 1`, then `in = 2`),
		// so it must not continue the value as `in`/`is`/`as`/`or`.
		if p.in_enum_field_value > 0 && p.tok == .semicolon && p.peek().is_keyword() {
			break
		}
		// A newline (scanned as `;`) directly followed by `.` continues the
		// expression: `expr or { ... }` / `expr` on one line, `.method()` on
		// the next. Inside a map literal, however, `.member:` can begin the next
		// enum-keyed entry, so leave that semicolon for the map parser.
		if p.tok == .semicolon && p.peek() == .dot {
			if p.in_map_value > 0 && p.newline_dot_starts_map_entry() {
				break
			}
			p.next()
			continue
		}
		if min_bp == .lowest && p.tok == .semicolon && p.peek() == .lpar
			&& p.expr_can_continue_with_newline_call(lhs) {
			p.next()
			continue
		}
		// V1 allowed an `or {}` handler to start on the line after the
		// option/result expression. Ignore only scanner-inserted newline
		// semicolons here; an explicit `;` still terminates the expression.
		// Const/global initializers and struct field defaults end at a newline: `or`
		// on the next line starts a new declaration, not an `or` handler.
		if !p.in_const_value && !stop_at_struct_field && p.current_token_is_newline_semicolon() && p.peek() == .key_or {
			p.next()
			continue
		}
		// Bind an option/result handler to the expression immediately before it,
		// including when that expression is the right operand of an infix operator.
		if p.tok == .key_or {
			if stop_before_or {
				break
			}
			p.next()
			or_body := p.or_block_stmt()
			ostart := p.add_children2(lhs, or_body)
			lhs = p.add_node_from(flat.Node{
				kind:           .or_expr
				children_start: ostart
				children_count: 2
			}, lhs)
			continue
		}
		// selector / method call
		if p.tok == .dot {
			if p.in_array_literal > 0 && p.spaced_dot_starts_array_enum_value(lhs) {
				break
			}
			lhs = p.selector_or_method(lhs)
			continue
		}
		if p.current_token_is_newline_semicolon() && p.peek() == .lcbr
			&& !p.in_for_container && p.in_select_branch_condition == 0 {
			lhs_node := p.a.nodes[int(lhs)]
			if lhs_node.kind in [.ident, .selector, .index] {
				type_id := p.resolve_local_type_id(p.type_expr_name(lhs))
				if type_name_can_init_id(type_id) && !p.is_local_binding(flat.source_type_name(flat.source_type_syntax(type_id).first_dot_prefix()))
					&& (lhs_node.kind != .index || p.generic_type_target_has_static_path(lhs)) {
					p.next()
					lhs = p.struct_init(type_id)
					continue
				}
			}
		}
		// module-qualified struct init: module.Type{} or module.Type{field: val, ...}
		if p.tok == .lcbr && (p.in_select_branch_condition == 0 || p.current_lcbr_is_attached()
			|| p.select_condition_has_qualified_struct_type(lhs))
			&& (!p.in_for_container || p.current_lcbr_is_attached()) {
			lhs_node := p.a.nodes[int(lhs)]
			if p.peek() == .rcbr && p.is_comptime_type_accessor(lhs) {
				p.next() // skip `{`
				p.check(.rcbr)
				lhs = p.add_node_from(flat.Node{
					kind:           .string_literal
					value:          '__v_comptime_zero'
					typ:            flat.source_type_string
					children_start: p.add_child(lhs)
					children_count: 1
				}, lhs)
				continue
			}
			if lhs_node.kind == .index {
				if full_name := p.generic_struct_init_type_name(lhs) {
					lhs = p.struct_init(full_name)
					continue
				}
			}
			if lhs_node.kind == .selector && lhs_node.value.len > 0 {
				full_name_id := p.type_expr_name(lhs)
				full_syntax := flat.source_type_syntax(full_name_id)
				is_c_struct := full_syntax.c_qualified()
					&& (!is_all_upper_ident(lhs_node.value) || p.current_lcbr_looks_struct_init())
				// Generated modules may import types whose names start in lower case.
				is_unknown_qualified_struct := (p.in_struct_init_value > 0 || p.is_generated)
					&& p.imported_module_names[flat.source_type_name(full_syntax.first_dot_prefix())]
					&& p.current_lcbr_looks_struct_init()
				is_v_struct := !full_syntax.c_qualified()
					&& (type_name_can_init_id(full_name_id) || is_unknown_qualified_struct)
				if is_c_struct || is_v_struct {
					lhs = p.struct_init(full_name_id)
					continue
				}
			}
		}
		// function call
		if p.tok == .lpar {
			lhs = p.paren_generic_callee_base(lhs)
			mut lhs_node := p.a.nodes[int(lhs)]
			// On the C backend vfmt writes `'text'.str()` as `c'text'()`.
			// Restore the semantic receiver/method shape before checking; formatter
			// parses keep the compact source form so they can emit it unchanged.
			if !p.prefs.is_fmt && lhs_node.kind == .char_literal
				&& lhs_node.value.starts_with('c:') {
				p.a.nodes[int(lhs)].kind = .string_literal
				p.a.nodes[int(lhs)].value = unescape_string(lhs_node.value[2..])
				p.a.nodes[int(lhs)].set_type_text('')
				selector_start := p.add_child(lhs)
				lhs = p.add_node_from(flat.Node{
					kind:           .selector
					value:          'str'
					children_start: selector_start
					children_count: 1
				}, lhs)
				lhs = p.call_args(lhs)
				continue
			}
			if lhs_node.kind == .postfix && lhs_node.op in [.inc, .dec] && p.prev_tok_end > 0
				&& p.line_nr_for_pos(p.prev_tok_end - 1) < p.line_nr_for_pos(p.tok_pos) {
				break
			}
			if lhs_node.kind == .index {
				if full_name := p.generic_struct_init_type_name(lhs) {
					cast_type_start := int(lhs_node.pos.offset)
					cast_type_end := p.tok_pos
					p.next()
					inner := p.cast_value_expr()
					p.check(.rpar)
					lhs = p.add_node(flat.Node{
						kind:           .cast_expr
						source_value:   full_name
						children_start: p.add_child(inner)
						children_count: 1
					})
					p.record_type_span_pos(lhs, token.new_span(p.cur_file_id, cast_type_start,
						cast_type_end))
					continue
				}
			}
			if lhs_node.kind == .selector && lhs_node.children_count > 0 && lhs_node.value.len > 0
				&& lhs_node.value[0] >= `A` && lhs_node.value[0] <= `Z` {
				base := p.a.child_node(&lhs_node, 0)
				if base.kind == .ident && base.value != 'C' {
					full_name := '${base.value}.${lhs_node.value}'
					cast_type_start := int(lhs_node.pos.offset)
					cast_type_end := p.tok_pos
					p.next() // skip (
					inner := p.cast_value_expr()
					p.check(.rpar)
					cstart := p.add_child(inner)
					lhs = p.add_node(flat.Node{
						kind:           .cast_expr
						source_value:   flat.source_type_id(full_name)
						children_start: cstart
						children_count: 1
					})
					p.record_type_span_pos(lhs, token.new_span(p.cur_file_id, cast_type_start,
						cast_type_end))
					continue
				}
			}
			lhs = p.call_args(lhs)
			continue
		}
		// index / generic
		if p.tok == .lsbr {
			lhs_node := p.a.nodes[int(lhs)]
			if lhs_node.kind == .postfix && lhs_node.op in [.inc, .dec] && p.prev_tok_end > 0
				&& p.line_nr_for_pos(p.prev_tok_end - 1) < p.line_nr_for_pos(p.tok_pos) {
				break
			}
			base_type_id := p.resolve_local_type_id(p.type_expr_name(lhs))
			base_syntax := flat.source_type_syntax(base_type_id)
			// Imported generated types can start with a lowercase letter or underscore.
			// A static import path followed by type arguments and `{` is a type literal;
			// local values and container expressions retain their indexing interpretation.
			is_imported_type := base_syntax.qualifier_prefixes().len == 1
				&& p.imported_module_names[flat.source_type_name(base_syntax.first_dot_prefix())]
				&& !p.is_local_binding(flat.source_type_name(base_syntax.first_dot_prefix()))
			if !p.in_for_container && (type_name_can_init_id(base_type_id)
				|| p.is_generated_type_id(base_type_id) || is_imported_type)
				&& p.current_generic_struct_init_suffix_followed_by_lcbr() {
				before_suffix_offset := p.s.offset
				suffix := p.parse_type_generic_suffix()
				if p.current_token_is_newline_semicolon() && p.peek() == .lcbr {
					p.next()
				}
				if p.s.offset != before_suffix_offset && p.tok == .lcbr {
					lhs = p.struct_init(p.resolve_local_type_id(flat.source_type_composition_two(.concat, base_type_id, flat.source_type_id(suffix))))
					continue
				}
			}
			lhs = p.index_expr(lhs)
			continue
		}
		// postfix: ++ -- ? !
		if token_is_postfix(p.tok) {
			op_id := int(p.tok)
			p.next()
			pstart := p.add_child(lhs)
			lhs = p.add_node_from(flat.Node{
				kind:           .postfix
				op:             token_id_to_op(op_id)
				children_start: pstart
				children_count: 1
			}, lhs)
			continue
		}
		// postfix `!` error propagation: expr!
		if p.tok == .not {
			left := p.a.node(lhs)
			if left.kind == .postfix && left.op == .not && p.a.child_node(left, 0).kind == .array_literal {
				p.record_diagnostic_span('unexpected `!` after fixed array literal', p.tok_pos, p.tok_end)
				p.next()
				continue
			}
			prop_start := p.span_start()
			if p.defer_depth > 0 && !p.prefs.is_fmt {
				p.record_diagnostic_span('error propagation not allowed inside `defer` blocks',
					p.tok_pos, p.tok_end)
			}
			p.next()
			fallback := p.add_node(flat.Node{
				kind: .empty
				pos:  p.span_to(prop_start)
			})
			ostart := p.add_children2(lhs, fallback)
			lhs = p.add_node_from(flat.Node{
				kind:           .or_expr
				value:          '!'
				children_start: ostart
				children_count: 2
			}, lhs)
			continue
		}
		// postfix `?` optional propagation: expr?
		if p.tok == .question {
			prop_start := p.span_start()
			lhs_node := p.a.node(lhs)
			if lhs_node.kind == .ident && p.peek() == .lpar {
				p.record_diagnostic_span('unexpected name `${lhs_node.value}`', lhs_node.pos.offset,
					lhs_node.pos.end)
				p.next()
				p.next()
				return lhs
			} else if lhs_node.kind == .index && !p.prefs.is_fmt {
				p.record_diagnostic_span('`?` for propagating errors from index expressions is no longer supported, use `!` instead of `?`',
					p.tok_pos, p.tok_end)
			}
			if p.defer_depth > 0 && !p.prefs.is_fmt {
				p.record_diagnostic_span('error propagation not allowed inside `defer` blocks',
					p.tok_pos, p.tok_end)
			}
			p.next()
			fallback := p.add_node(flat.Node{
				kind: .empty
				pos:  p.span_to(prop_start)
			})
			ostart := p.add_children2(lhs, fallback)
			lhs = p.add_node_from(flat.Node{
				kind:           .or_expr
				value:          '?'
				children_start: ostart
				children_count: 2
			}, lhs)
			continue
		}
		// `as` cast: expr as Type
		if p.tok == .key_as {
			p.next()
			type_name := p.parse_type_name_bytes()
			type_span := p.last_type_span
			astart := p.add_child(lhs)
			lhs = p.add_node(flat.Node{
				kind:           .as_expr
				source_value:   flat.source_type_id(type_name)
				children_start: astart
				children_count: 1
			})
			p.record_type_span_pos(lhs, type_span)
			continue
		}
		// range: expr .. expr
		if p.tok == .dotdot {
			if int(min_bp) > int(token.BindingPower.lowest) {
				break
			}
			p.next()
			rhs := p.expr_with_context(.lowest, stop_at_struct_field)
			rstart := p.add_children2(lhs, rhs)
			lhs = p.add_node(flat.Node{
				kind:           .range
				children_start: rstart
				children_count: 2
			})
			continue
		}
		// `is` / `!is` / `not_is` type check
		if p.tok == .key_is || p.tok == .not_is {
			bp := token.BindingPower.compare
			if int(bp) < int(min_bp) {
				break
			}
			is_negated := p.tok == .not_is
			p.next()
			type_start := p.tok_pos
			type_name := p.is_expr_type_name(is_negated)
			type_span := token.new_span(p.cur_file_id, type_start, p.prev_tok_end)
			istart := p.add_child(lhs)
			// Span operand..type like `in_expr` does. A default (point) span would sit on the
			// *next* token, which for `if x is T { // c` is the `{`, and the formatter would
			// then hoist the block's trailing comment in front of the brace.
			is_node := p.add_node_from(flat.Node{
				kind:           .is_expr
				source_value:   type_name
				children_start: istart
				children_count: 1
			}, lhs)
			p.record_type_span_pos(is_node, type_span)
			if is_negated {
				nstart := p.add_child(is_node)
				lhs = p.add_node_from(flat.Node{
					kind:           .prefix
					op:             .not
					children_start: nstart
					children_count: 1
				}, is_node)
			} else {
				lhs = is_node
			}
			continue
		}
		if p.tok == .not && p.peek() == .key_is {
			bp := token.BindingPower.compare
			if int(bp) < int(min_bp) {
				break
			}
			p.next() // skip !
			p.next() // skip is
			type_start := p.tok_pos
			type_name := p.is_expr_type_name(true)
			type_span := token.new_span(p.cur_file_id, type_start, p.prev_tok_end)
			istart := p.add_child(lhs)
			is_node := p.add_node_from(flat.Node{
				kind:           .is_expr
				source_value:   type_name
				children_start: istart
				children_count: 1
			}, lhs)
			p.record_type_span_pos(is_node, type_span)
			nstart := p.add_child(is_node)
			lhs = p.add_node_from(flat.Node{
				kind:           .prefix
				op:             .not
				children_start: nstart
				children_count: 1
			}, is_node)
			continue
		}
		// `in` / `!in` / `not_in`
		if p.tok == .key_in || p.tok == .not_in {
			is_negated := p.tok == .not_in
			bp := token.BindingPower.compare
			if int(bp) < int(min_bp) {
				break
			}
			p.next()
			mut rhs := p.expr_with_context(token.BindingPower.sum, stop_at_struct_field)
			if p.tok == .dotdot {
				p.next()
				range_rhs := p.expr_with_context(.sum, stop_at_struct_field)
				range_lhs := rhs
				rstart := p.add_children2(range_lhs, range_rhs)
				rhs = p.add_node_from(flat.Node{
					kind:           .range
					children_start: rstart
					children_count: 2
				}, range_lhs)
			}
			istart := p.add_children2(lhs, rhs)
			in_node := p.add_node_from(flat.Node{
				kind:           .in_expr
				children_start: istart
				children_count: 2
			}, lhs)
			if is_negated {
				nstart := p.add_child(in_node)
				lhs = p.add_node_from(flat.Node{
					kind:           .prefix
					op:             .not
					children_start: nstart
					children_count: 1
				}, in_node)
			} else {
				lhs = in_node
			}
			continue
		}
		if p.tok == .not && p.peek() == .key_in {
			bp := token.BindingPower.compare
			if int(bp) < int(min_bp) {
				break
			}
			p.next() // skip !
			p.next() // skip in
			mut rhs := p.expr_with_context(token.BindingPower.sum, stop_at_struct_field)
			if p.tok == .dotdot {
				p.next()
				range_rhs := p.expr_with_context(.sum, stop_at_struct_field)
				range_lhs := rhs
				rstart := p.add_children2(range_lhs, range_rhs)
				rhs = p.add_node_from(flat.Node{
					kind:           .range
					children_start: rstart
					children_count: 2
				}, range_lhs)
			}
			istart := p.add_children2(lhs, rhs)
			in_node := p.add_node_from(flat.Node{
				kind:           .in_expr
				children_start: istart
				children_count: 2
			}, lhs)
			nstart := p.add_child(in_node)
			lhs = p.add_node_from(flat.Node{
				kind:           .prefix
				op:             .not
				children_start: nstart
				children_count: 1
			}, in_node)
			continue
		}
		// skip auto-semicolons before infix operators (multi-line expressions)
		if p.tok == .semicolon {
			// Const/global initializers and struct field defaults end at a newline
			// when a keyword (`in`, `is`, `as`) follows a value. Other operators
			// still continue multiline initializers (`&&`, trailing `+`, ...).
			if (p.in_const_value || stop_at_struct_field) && p.peek().is_keyword() {
				break
			}
			peek_tok := p.peek()
			if (token_is_infix(peek_tok) || peek_tok == .key_as) && peek_tok != .mul
				&& peek_tok != .amp && peek_tok != .arrow {
				// At the same indentation, a leading `+`/`-` starts the next
				// expression (commonly the value expression in an `or` block).
				// More deeply indented operators continue a multiline infix.
				if peek_tok in [.plus, .minus]
					&& p.line_indent_for_pos(p.peek_pos) <= p.line_indent_for_pos(p.a.nodes[int(lhs)].pos.offset) {
					break
				}
				p.next()
				continue
			}
		}
		// In comma-less array literals, an attached prefix operator starts the next
		// element when it is separated from the preceding expression: `[1 -2]`.
		// Keep operators with whitespace on both sides infix: `[1 - 2]`.
		if stop_at_array_element && p.tok in [.minus, .mul, .amp]
			&& p.tok_pos > p.prev_tok_end {
			p.peek()
			if p.tok_end == p.peek_pos {
				break
			}
		}
		if token_is_assignment(p.tok) {
			break
		}
		// A missing binary literal followed immediately by `**` is one malformed
		// token sequence, not an exponentiation with a missing right operand. The
		// scanner already reports the useful radix diagnostic; consume the stars so
		// expression recovery leaves the enclosing call and block balanced.
		if p.tok == .power && p.tok_pos == p.prev_tok_end {
			left := p.a.node(lhs)
			if left.kind == .int_literal && left.value.to_lower_ascii() == '0b' {
				p.next()
				break
			}
		}
		// At the start of an identifier statement, `<<` is array append syntax.
		// Its right side is the whole remaining expression, matching V's parser:
		// `values << value & mask` appends `value & mask`, rather than shifting
		// the array and then applying `&`.
		if p.tok == .left_shift && is_stmt_ident && p.a.node(lhs).kind !in [.call, .cast_expr] {
			op_id := int(p.tok)
			p.next()
			rhs := p.expr_with_context(.lowest, stop_at_struct_field)
			istart := p.add_children2(lhs, rhs)
			lhs = p.add_node_from(flat.Node{
				kind:           .infix
				op:             token_id_to_op(op_id)
				children_start: istart
				children_count: 2
			}, lhs)
			continue
		}
		// infix operators
		if !token_is_infix(p.tok) {
			break
		}
		op_id := int(p.tok)
		bp := token_id_left_binding_power(op_id)
		if int(bp) < int(min_bp) {
			break
		}
		is_minus := p.tok == .minus
		p.next()
		rhs_op_pos := p.tok_pos
		rhs_op_end := p.tok_end
		rhs := p.expr_with_context(token_id_right_binding_power(op_id), stop_at_struct_field)
		// Like V 0.5.2, reject a doubled minus only when it negates a literal again:
		// `5 - - -5` and `5 - -(3)`, but not `5 - -3` or `a - -b`.
		if is_minus && !p.is_translated && p.is_negated_signed_literal(rhs) {
			p.record_diagnostic_span('invalid expression: unexpected token `-`', rhs_op_pos,
				rhs_op_end)
		}
		istart := p.add_children2(lhs, rhs)
		lhs = p.add_node_from(flat.Node{
			kind:           .infix
			op:             token_id_to_op(op_id)
			children_start: istart
			children_count: 2
		}, lhs)
	}
	// A whole expression is complete here. Left-associative chains nest their
	// operand, so the tree depth grows with the term count even though this loop
	// is iterative; deep trees overflow the stack of later recursive passes.
	if min_bp == .lowest && !p.prefs.is_fmt && !p.in_assign_rhs
		&& p.a.nodes.len - nodes_before > max_expr_depth
		&& p.expression_depth_exceeds(lhs, max_expr_depth) {
		node := p.a.nodes[int(lhs)]
		p.record_diagnostic_span('expr level > ${max_expr_depth}', node.pos.offset, node.pos.end)
	}

	return lhs
}

// is_negated_signed_literal reports whether `id` is a prefix `-` applied to a literal that
// is parenthesized or already signed, such as `-(3)` or `- -5`. V 0.5.2 parses `-3` itself
// as a literal, so a `-` directly before a number is not a negation here.
fn (p &Parser) is_negated_signed_literal(id flat.NodeId) bool {
	node := p.a.node(id)
	if node.kind != .prefix || node.op != .minus || node.children_count != 1 {
		return false
	}
	mut operand := p.a.node(p.a.child(node, 0))
	if operand.kind in [.int_literal, .float_literal] {
		return false
	}
	for operand.kind == .paren && operand.children_count == 1 {
		operand = p.a.node(p.a.child(operand, 0))
	}
	if operand.kind in [.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal] {
		return true
	}
	if operand.kind == .prefix && operand.op == .minus && operand.children_count == 1 {
		return p.a.node(p.a.child(operand, 0)).kind in [.int_literal, .float_literal]
	}
	return false
}

fn (mut p Parser) translated_postfix_line_starts_deref_assignment() bool {
	if p.tok != .mul || p.peek() !in [.name, .lpar, .mul] {
		return false
	}
	mut scan := p.s
	mut next := p.peek_tok
	mut closing := []token.Token{}
	for p.line_nr_for_pos(scan.pos) == p.line_nr_for_pos(p.tok_pos) {
		if closing.len == 0 && token_is_assignment(next) {
			return true
		}
		match next {
			.eof, .semicolon, .lcbr, .rcbr { return false }
			.lpar { closing << .rpar }
			.lsbr { closing << .rsbr }
			.rpar, .rsbr {
				if closing.len == 0 || closing.last() != next {
					return false
				}
				closing.delete_last()
			}
			else {
				if closing.len == 0 && next !in [.name, .dot, .mul, .inc, .dec] {
					return false
				}
			}
		}
		next = scan.scan()
	}
	return false
}

fn (p &Parser) is_comptime_type_accessor(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return false
	}
	node := p.a.nodes[int(id)]
	if node.kind == .typeof_expr {
		return true
	}
	if node.kind != .selector || node.children_count == 0
		|| node.value !in ['typ', 'unaliased_typ', 'payload_type', 'pointee_type', 'element_type',
			'key_type', 'value_type'] {
		return false
	}
	return p.is_comptime_type_accessor(p.a.child(&node, 0))
}

fn (p &Parser) expr_can_continue_with_newline_call(id flat.NodeId) bool {
	if p.tok_pos < 0 || p.tok_pos >= p.s.src.len || p.s.src[p.tok_pos] != `\n` {
		return false
	}
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return false
	}
	node := p.a.nodes[int(id)]
	if node.kind !in [.ident, .selector] {
		return false
	}
	return p.line_indent_for_pos(p.peek_pos) > p.line_indent_for_pos(node.pos.offset)
}

fn (p &Parser) spaced_dot_starts_array_enum_value(id flat.NodeId) bool {
	if p.tok != .dot || p.tok_pos <= p.prev_tok_end || p.tok_pos > p.s.src.len || int(id) < 0
		|| int(id) >= p.a.nodes.len {
		return false
	}
	if !p.s.src[p.tok_pos - 1].is_space() {
		return false
	}
	node := p.a.nodes[int(id)]
	if node.kind == .enum_val {
		return true
	}
	if node.kind != .selector || node.children_count == 0 {
		return false
	}
	base := p.a.child_node(&node, 0)
	type_part := if base.kind == .selector {
		base.value_text()
	} else if base.kind == .ident {
		base.value_text()
	} else {
		''
	}
	return type_part.len > 0 && type_part[0] >= `A` && type_part[0] <= `Z`
}

fn (mut p Parser) newline_dot_starts_map_entry() bool {
	saved_s := p.s
	saved_tok := p.tok
	saved_lit := p.lit
	saved_tok_pos := p.tok_pos
	saved_tok_end := p.tok_end
	saved_peek_tok := p.peek_tok
	saved_peek_lit := p.peek_lit
	saved_peek_pos := p.peek_pos
	saved_peek_end := p.peek_end
	saved_has_peek := p.has_peek
	p.next() // semicolon -> dot
	p.next() // dot -> member
	if !p.tok_can_be_decl_name() {
		p.s = saved_s
		p.tok = saved_tok
		p.lit = saved_lit
		p.tok_pos = saved_tok_pos
		p.tok_end = saved_tok_end
		p.peek_tok = saved_peek_tok
		p.peek_lit = saved_peek_lit
		p.peek_pos = saved_peek_pos
		p.peek_end = saved_peek_end
		p.has_peek = saved_has_peek
		return false
	}
	p.next()
	is_entry := p.tok == .colon
	p.s = saved_s
	p.tok = saved_tok
	p.lit = saved_lit
	p.tok_pos = saved_tok_pos
	p.tok_end = saved_tok_end
	p.peek_tok = saved_peek_tok
	p.peek_lit = saved_peek_lit
	p.peek_pos = saved_peek_pos
	p.peek_end = saved_peek_end
	p.has_peek = saved_has_peek
	return is_entry
}

fn (mut p Parser) sql_expr(sql_pos int) flat.NodeId {
	db_expr := if p.tok == .name && p.lit == '_' && p.peek() == .lcbr {
		p.next()
		flat.empty_node
	} else if p.tok != .lcbr && p.tok != .eof {
		p.expr(.lowest)
	} else {
		flat.empty_node
	}
	tokens := p.sql_block_tokens()
	typ := sql_result_type(tokens)
	mut children_start := 0
	mut children_count := 0
	if int(db_expr) >= 0 {
		children_start = p.add_child(db_expr)
		children_count = 1
	}
	id := p.add_node(flat.Node{
		kind:           .sql_expr
		value:          tokens.join(' ')
		typ:            typ
		children_start: children_start
		children_count: flat.child_count(children_count)
		pos:            p.span_to(sql_pos)
	})
	if p.prefs.is_fmt {
		end := int_min(p.a.node(id).pos.end, p.s.src.len)
		p.a.formatter_sources[int(id)] = p.s.src[sql_pos..end]
	}
	return id
}

fn (mut p Parser) sql_query_data_literal_expr() flat.NodeId {
	start := p.span_start()
	tokens := p.sql_block_tokens()
	id := p.add_node(flat.Node{
		kind:  .sql_expr
		value: 'querydata ${tokens.join(' ')}'
		typ:   flat.source_type_id('orm.QueryData')
		pos:   p.span_to(start)
	})
	if p.prefs.is_fmt {
		// The literal is a bare `{ ... }` block whose contents are not a general expression
		// tree, so keep the original text: rebuilding it from `tokens` would drop the body.
		end := int_min(p.a.node(id).pos.end, p.s.src.len)
		if end > start {
			p.a.formatter_sources[int(id)] = p.s.src[start..end]
		}
	}
	return id
}

fn (mut p Parser) starts_sql_expr() bool {
	if p.tok != .name {
		return false
	}
	saved_s := p.s
	saved_tok := p.tok
	saved_lit := p.lit
	saved_tok_pos := p.tok_pos
	saved_tok_end := p.tok_end
	saved_peek_tok := p.peek_tok
	saved_peek_lit := p.peek_lit
	saved_peek_pos := p.peek_pos
	saved_peek_end := p.peek_end
	saved_has_peek := p.has_peek
	p.next()
	for p.tok == .dot {
		p.next()
		if p.tok != .name && !p.tok.is_keyword() {
			break
		}
		p.next()
	}
	ok := p.tok == .lcbr
	p.s = saved_s
	p.tok = saved_tok
	p.lit = saved_lit
	p.tok_pos = saved_tok_pos
	p.tok_end = saved_tok_end
	p.peek_tok = saved_peek_tok
	p.peek_lit = saved_peek_lit
	p.peek_pos = saved_peek_pos
	p.peek_end = saved_peek_end
	p.has_peek = saved_has_peek
	return ok
}

fn (mut p Parser) sql_block_tokens() []string {
	mut tokens := []string{}
	if p.tok != .lcbr {
		return tokens
	}
	mut depth := 1
	p.next()
	for depth > 0 && p.tok != .eof {
		if p.tok == .lcbr {
			depth++
		} else if p.tok == .rcbr {
			depth--
			if depth == 0 {
				p.next()
				break
			}
		}
		if depth > 0 {
			if p.tok == .string && p.peek() == .str_dollar {
				text := p.sql_interpolated_string_token_text()
				if text.len > 0 {
					tokens << text
				}
				continue
			}
			if p.tok == .amp {
				p.record_diagnostic_span('unexpected `&` in SQL expression; use `&&` for logical conjunction', p.tok_pos, p.tok_end)
			}
			text := p.sql_token_text()
			if text.len > 0 {
				tokens << text
			}
			p.next()
		}
	}
	return tokens
}

fn (mut p Parser) sql_interpolated_string_token_text() string {
	lit := p.lit
	mut quote := u8(`'`)
	if lit.len > 0 {
		if lit[0] == `r` && lit.len > 1 {
			quote = lit[1]
		} else if lit[0] == `'` || lit[0] == `"` {
			quote = lit[0]
		}
	}
	mut value := strip_interp_start_quotes(lit)
	p.next()
	for p.tok == .str_dollar {
		p.next()
		p.check(.lcbr)
		mut expr_tokens := []string{}
		mut depth := 1
		for depth > 0 && p.tok != .eof {
			if p.tok == .lcbr {
				depth++
			} else if p.tok == .rcbr {
				depth--
				if depth == 0 {
					break
				}
			}
			text := p.sql_token_text()
			if text.len > 0 {
				expr_tokens << text
			}
			p.next()
		}
		value += '\${' + sql_clean_interp_tokens(expr_tokens).join(' ') + '}'
		p.check(.rcbr)
		if p.tok == .string {
			value += strip_interp_quotes(p.lit, quote)
			p.next()
		}
	}
	return quote.ascii_str() + value + quote.ascii_str()
}

fn sql_clean_interp_tokens(tokens []string) []string {
	mut clean := []string{cap: tokens.len}
	mut i := 0
	for i < tokens.len {
		if tokens[i] == '.' && clean.len > 0 && i + 1 < tokens.len {
			clean[clean.len - 1] += '.${tokens[i + 1]}'
			i += 2
			continue
		}
		clean << tokens[i]
		i++
	}
	return clean
}

fn (p &Parser) sql_token_text() string {
	if p.tok == .string {
		if (p.lit.starts_with("'") && p.lit.ends_with("'"))
			|| (p.lit.starts_with('"') && p.lit.ends_with('"')) {
			return p.lit
		}
		return "'${p.lit}'"
	}
	if p.lit.len > 0 {
		return p.lit
	}
	return match p.tok {
		.key_select { 'select' }
		.key_in { 'in' }
		.not_in { '!in' }
		.key_is { 'is' }
		.not_is { '!is' }
		.key_or { 'or' }
		.key_as { 'as' }
		.key_nil { 'nil' }
		.key_none { 'none' }
		.key_true { 'true' }
		.key_false { 'false' }
		.comma { ',' }
		.dot { '.' }
		.assign { '=' }
		.decl_assign { ':=' }
		.eq { '==' }
		.ne { '!=' }
		.lt { '<' }
		.le { '<=' }
		.gt { '>' }
		.ge { '>=' }
		.plus { '+' }
		.minus { '-' }
		.mul { '*' }
		.div { '/' }
		.mod { '%' }
		.power { '**' }
		.and { '&&' }
		.logical_or { '||' }
		.lpar { '(' }
		.rpar { ')' }
		.lcbr { '{' }
		.rcbr { '}' }
		.lsbr { '[' }
		.rsbr { ']' }
		else { '' }
	}
}

fn sql_result_type(tokens []string) u32 {
	if tokens.len == 0 {
		return flat.source_type_id('!void')
	}
	// A leading `with c as (select ... from Item) select ... from c` names a
	// CTE alias (`c`) in the final FROM, which is not a model struct. Mirror the
	// transform's model resolution: borrow the row type from the first table a
	// CTE selects from, so `rows.map(it.field)` type-checks on the result.
	if tokens[0] == 'with' {
		last_tokens := tokens[sql_last_statement_start(tokens)..]
		if last_tokens.len > 1 && last_tokens[0] == 'select' {
			mut select_start := 1
			if last_tokens.len > select_start && last_tokens[select_start] == 'distinct' {
				select_start++
			}
			if last_tokens.len > select_start && last_tokens[select_start] == 'count' {
				return flat.source_type_id('!int')
			}
		}
		for i, tok in tokens {
			if tok == 'from' && i + 1 < tokens.len {
				table := sql_table_type_name_from(tokens, i + 1)
				if table.len > 0 {
					return flat.source_type_id('![]${table}')
				}
			}
		}
	}
	return sql_statement_result_type(tokens[sql_last_statement_start(tokens)..])
}

fn sql_last_statement_start(tokens []string) int {
	mut start := 0
	mut depth := 0
	for i, tok in tokens {
		if tok in ['{', '(', '['] {
			depth++
		} else if tok in ['}', ')', ']'] {
			if depth > 0 {
				depth--
			}
		}
		if depth == 0 && sql_token_starts_statement(tokens, i) {
			if i > 0 && tokens[i - 1] == 'dynamic' && sql_token_starts_statement(tokens, i - 1) {
				continue
			}
			start = i
		}
	}
	return start
}

fn sql_token_starts_statement(tokens []string, idx int) bool {
	if idx < 0 || idx >= tokens.len {
		return false
	}
	if tokens[idx] == 'dynamic' {
		return idx + 1 < tokens.len && sql_token_starts_statement(tokens, idx + 1)
	}
	match tokens[idx] {
		'create', 'drop' {
			return idx + 1 < tokens.len && tokens[idx + 1] == 'table'
		}
		'insert', 'upsert' {
			return idx + 2 < tokens.len && tokens[idx + 2] == 'into'
		}
		'update' {
			return sql_statement_has_top_level_token(tokens, idx + 1, 'set')
		}
		'delete' {
			return idx + 1 < tokens.len && tokens[idx + 1] == 'from'
		}
		'select' {
			// A set operation continues the left-hand SELECT (see sql_token_follows_set_op).
			if idx > 0 && (tokens[idx - 1] in ['union', 'intersect', 'except']
				|| (idx >= 2 && tokens[idx - 1] == 'all' && tokens[idx - 2] == 'union')) {
				return false
			}
			return sql_statement_has_top_level_token(tokens, idx + 1, 'from')
		}
		else {
			return false
		}
	}
}

fn sql_statement_has_top_level_token(tokens []string, start int, needle string) bool {
	mut depth := 0
	for i := start; i < tokens.len; i++ {
		tok := tokens[i]
		if tok in ['{', '(', '['] {
			depth++
			continue
		}
		if tok in ['}', ')', ']'] {
			if depth > 0 {
				depth--
			}
			continue
		}
		if depth == 0 && tok == needle {
			return true
		}
		if depth == 0 && i > start && sql_token_starts_statement(tokens, i) {
			return false
		}
	}
	return false
}

fn sql_statement_result_type(tokens []string) u32 {
	if tokens.len == 0 {
		return flat.source_type_id('!void')
	}
	mut start := 0
	if tokens[0] == 'dynamic' {
		start = 1
		if tokens.len <= start {
			return flat.source_type_id('!void')
		}
	}
	if tokens[start] in ['insert', 'upsert', 'update', 'delete'] {
		return flat.source_type_id('!int')
	}
	if tokens[start] in ['create', 'drop'] {
		return flat.source_type_id('!int')
	}
	if tokens[start] != 'select' {
		return flat.source_type_id('!void')
	}
	mut select_start := start + 1
	if tokens.len > select_start && tokens[select_start] == 'distinct' {
		select_start++
	}
	if tokens.len > select_start && tokens[select_start] == 'count' {
		return flat.source_type_id('!int')
	}
	if tokens.len > select_start && tokens[select_start] in ['sum', 'avg', 'min', 'max'] {
		return flat.source_type_id('!orm.AggregateValue')
	}
	for i, tok in tokens {
		if tok == 'from' && i + 1 < tokens.len {
			table := sql_table_type_name_from(tokens, i + 1)
			if table.len > 0 {
				return flat.source_type_id('![]${table}')
			}
		}
	}
	return flat.source_type_id('![]int')
}

fn sql_table_type_name_from(tokens []string, start int) string {
	if start < 0 || start >= tokens.len {
		return ''
	}
	mut table := sql_type_name(tokens[start])
	if table.len == 0 {
		return ''
	}
	mut end := start
	for end + 2 < tokens.len && tokens[end + 1] == '.' {
		part := sql_type_name(tokens[end + 2])
		if part.len == 0 {
			break
		}
		table += '.${part}'
		end += 2
	}
	if end + 1 < tokens.len && tokens[end + 1] == '[' {
		close_idx := sql_type_matching_pair(tokens, end + 1, '[', ']') or { return table }
		if close_idx <= end + 2 {
			return table
		}
		args := sql_type_name_tokens(tokens[end + 2..close_idx])
		if args.len > 0 {
			return '${table}[${args}]'
		}
	}
	return table
}

fn sql_type_matching_pair(tokens []string, open_idx int, open string, close string) ?int {
	if open_idx < 0 || open_idx >= tokens.len || tokens[open_idx] != open {
		return none
	}
	mut depth := 0
	for i in open_idx .. tokens.len {
		if tokens[i] == open {
			depth++
		} else if tokens[i] == close {
			depth--
			if depth == 0 {
				return i
			}
		}
	}
	return none
}

fn sql_type_name_tokens(tokens []string) string {
	mut out := strings.new_builder(tokens.len * 4)
	for token in tokens {
		out.write_string(sql_type_name(token))
	}
	return out.str()
}

fn (mut p Parser) keyword_ident_expr() flat.NodeId {
	name_pos := p.tok_pos
	name := p.tok.str()
	p.next()
	return p.a.add_node(flat.Node{
		kind:  .ident
		value: name
		pos:   p.span_to(name_pos)
	})
}

fn (mut p Parser) keyword_token_is_ident_expr() bool {
	return match p.tok {
		.key_module, .key_type { true }
		.key_shared { p.shared_token_is_identifier(false) }
		// `lock (items)[0] {` locks a parenthesized expression; only `lock(` or `lock[`
		// right after the keyword calls a function named `lock`.
		.key_lock, .key_rlock { p.peek() in [.lpar, .lsbr] && p.peek_pos == p.tok_end }
		.key_select { p.peek() in [.lpar, .lsbr] }
		// `match (x) | y {` and `match [x, y] {` start match subjects. Only an
		// adjacent `match(` or `match[` calls or specializes a function named `match`,
		// matching V1's rule without scanning the subject twice.
		.key_match { p.peek() in [.lpar, .lsbr] && p.peek_pos == p.tok_end }
		else { false }
	}
}

fn sql_type_name(raw string) string {
	mut out := strings.new_builder(raw.len)
	for ch in raw {
		if (ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`)
			|| (ch >= `0` && ch <= `9`) || ch == `_` || ch == `.` || ch == `[`
			|| ch == `]` || ch == `,` {
			out.write_u8(ch)
		} else {
			break
		}
	}
	return out.str()
}

fn is_float_number_literal(val string) bool {
	if val.len > 2 && val[0] == `0` {
		second := val[1]
		if second == `x` || second == `X` || second == `b` || second == `B` || second == `o`
			|| second == `O` {
			return false
		}
	}
	return val.contains('.') || val.contains('e') || val.contains('E')
}

// pseudo_variable_expr returns the string literal that the pseudo variable `name`
// (`@FILE`, `@LINE`, `@FN`, ...) at `name_pos` stands for, or none when `name` is not
// one of them. The token is already consumed.
fn (mut p Parser) pseudo_variable_expr(name string, name_pos int) ?flat.NodeId {
	if name == '@FILE' {
		return p.add_val_id(5, p.pseudo_file(name_pos))
	}
	if name == '@DIR' {
		return p.add_val_id(5, os.real_path(os.dir(p.cur_file)))
	}
	if name == '@VMODROOT' {
		return p.add_val_id(5, os.real_path(vmod_root_for_file(p.cur_file)))
	}
	if name == '@VMOD_FILE' {
		vmod_file := os.join_path_single(vmod_root_for_file(p.cur_file), 'v.mod')
		content := os.read_file(vmod_file) or {
			message := p.add_val_id(5, '@VMOD_FILE can only be used in projects that have a v.mod file')
			// name_pos was captured before @VMOD_FILE was consumed, so the
			// sentinel call is reported at the directive, not the next token.
			// prev_tok_end is the end of the just-consumed @VMOD_FILE token.
			return p.make_compile_error_call(message, name_pos, p.prev_tok_end)
		}
		return p.add_val_id(5, content.replace('\r\n', '\n'))
	}
	if name == '@VMODHASH' {
		hash := vmod_hash_for_file(p.cur_file) or {
			message := p.add_val_id(5, err.msg())
			return p.make_compile_error_call(message, name_pos, p.prev_tok_end)
		}
		return p.add_val_id(5, hash)
	}
	if name in ['@VEXEROOT', '@VROOT'] {
		return p.add_val_id(5, p.prefs.vroot)
	}
	if name == '@VEXE' {
		if p.prefs.vexe.len > 0 {
			return p.add_val_id(5, p.prefs.vexe)
		}
		return p.add_val_id(5, p.prefs.vroot + '/v')
	}
	if name == '@LINE' {
		// like V1, `@LINE` is a string literal holding the 1-based line number
		_, line := p.pseudo_location(name_pos)
		return p.add_val_id(5, line.str())
	}
	if name == '@COLUMN' {
		return p.add_val_id(5, p.column_for_pos(name_pos).str())
	}
	if name == '@FILE_LINE' {
		file, line := p.pseudo_location(name_pos)
		return p.add_val_id(5, '${os.file_name(file)}:${line}')
	}
	if name == '@MOD' {
		if p.cur_module.len == 0 {
			return p.add_val_id(5, 'main')
		}
		return p.add_val_id(5, p.cur_module)
	}
	if name == '@FN' {
		return p.add_val_id(5, p.current_source_fn_name())
	}
	if name == '@METHOD' {
		fn_name := p.current_source_fn_name()
		return p.add_val_id(5, if p.cur_struct.len > 0 {
			'${p.cur_struct}.${fn_name}'
		} else {
			fn_name
		})
	}
	if name == '@STRUCT' {
		return p.add_val_id(5, p.cur_struct)
	}
	if name == '@LOCATION' {
		module_name := if p.cur_module.len > 0 { p.cur_module } else { 'main' }
		fn_name := p.current_source_fn_name()
		mut method_name := '${module_name}.${fn_name}'
		if p.cur_struct.len > 0 {
			if p.cur_method_is_static {
				method_name = '${module_name}.${p.cur_struct}.${fn_name} (static)'
			} else {
				method_name = '${module_name}.${p.cur_struct}{}.${fn_name}'
			}
		}
		file, line := p.pseudo_location(name_pos)
		return p.add_val_id(5, '${file}:${line}, ${method_name}')
	}
	if name == '@BUILD_DATE' {
		return p.add_val_id(5, p.prefs.build_date)
	}
	if name == '@BUILD_TIME' {
		return p.add_val_id(5, p.prefs.build_time)
	}
	if name == '@BUILD_TIMESTAMP' {
		return p.add_val_id(5, p.prefs.build_timestamp)
	}
	if name == '@OS' {
		return p.add_val_id(5, p.prefs.normalized_target_os())
	}
	if name == '@CCOMPILER' {
		return p.add_val_id(5, p.prefs.ccompiler)
	}
	if name == '@BACKEND' {
		return p.add_val_id(5, p.prefs.backend)
	}
	if name == '@PLATFORM' {
		return p.add_val_id(5, p.prefs.comptime_platform())
	}
	if name == '@VCURRENTHASH' || name == '@VHASH' {
		return p.add_val_id(5, if name == '@VHASH' {
			p.prefs.vhash
		} else {
			p.prefs.vcurrent_hash
		})
	}
	return none
}

fn (mut p Parser) prefix_expr(stop_at_struct_field bool) flat.NodeId {
	// Capture the leading token's span before consuming it so leaf literals keep
	// their own location and prefix operators can span from here to the operand.
	start_pos := p.current_pos()
	op_start := p.span_start()
	if p.tok in [.key_atomic, .key_mut, .key_shared, .key_static, .key_volatile]
		&& !(p.tok == .key_shared && p.shared_token_is_identifier(false))
		&& p.peek() !in [.name, .key_type] {
		modifier := p.tok.str()
		p.record_diagnostic_span('the `${modifier}` keyword is invalid here', p.tok_pos,
			p.tok_end)
		p.next()
		return p.prefix_expr(stop_at_struct_field)
	}
	tok_id := int(p.tok)
	if p.tok == .dec {
		operator_end := p.tok_end
		p.next()
		if p.tok in [.eof, .rcbr, .semicolon] {
			p.record_diagnostic_span('token `--` must be on the same line as the previous token',
				op_start, operator_end)
			return p.add(flat.NodeKind.empty)
		}
		operand := p.expr_with_context(.power, stop_at_struct_field)
		expr_end := clamp_source_offset(p.prev_tok_end, p.s.src.len)
		operand_text := p.s.src[operator_end..expr_end].trim_space().replace('"', "'")
		p.record_diagnostic_span('prefix `--${operand_text}` is unsupported, use suffix form `${operand_text}--`',
			op_start, expr_end)
		return operand
	}
	if p.tok == .plus {
		p.next()
		operand := p.expr_with_context(.power, stop_at_struct_field)
		return p.a.add_node(flat.Node{
			kind:           .prefix
			op:             .plus
			children_start: p.add_child(operand)
			children_count: 1
			pos:            p.span_to(op_start)
		})
	}
	if tok_id == 92 {
		val := p.lit
		p.next()
		kind_id := if is_float_number_literal(val) {
			2
		} else {
			1
		}
		return p.add_val_id_at(kind_id, val, start_pos)
	}
	if tok_id == 107 {
		return p.string_literal()
	}
	if tok_id == 7 {
		val := decode_multibyte_char_literal(p.lit)
		p.next()
		return p.add_val_id_at(4, val, start_pos)
	}
	if tok_id == 66 {
		p.next()
		return p.add_val_id_at(3, 'true', start_pos)
	}
	if tok_id == 36 {
		p.next()
		return p.add_val_id_at(3, 'false', start_pos)
	}
	if tok_id == 53 {
		p.next()
		return p.add_id_at(28, start_pos)
	}
	if tok_id == 54 {
		p.next()
		return p.add_id_at(29, start_pos)
	}
	if tok_id == 3 {
		p.next()
		operand := p.prefix_expr(stop_at_struct_field)
		inner := p.expr_with_lhs_context(operand, .highest, false, true, false, stop_at_struct_field)
		return p.channel_receive_expr(inner, op_start)
	}
	if tok_id == 6 || tok_id == 81 || tok_id == 85 || tok_id == 89 {
		p.next()
		mut operand := p.expr_with_context(.power, stop_at_struct_field)
		// A trailing `or {}` binds to the operand, not to the prefix operator:
		// `!f() or {}` means `!(f() or {})`. The main expression loop only
		// attaches `or` at lowest binding power (below the prefix), so it would
		// otherwise wrap the whole prefix expression, which is not an
		// Option/Result. Consume it here so the unwrap happens before the prefix.
		if p.tok == .key_or {
			p.next()
			or_body := p.or_block_stmt()
			ostart := p.add_children2(operand, or_body)
			operand = p.a.add_node(flat.Node{
				kind:           .or_expr
				children_start: ostart
				children_count: 2
			})
		}
		pstart := p.add_child(operand)
		return p.a.add_node(flat.Node{
			kind:           .prefix
			op:             token_id_to_op(tok_id)
			children_start: pstart
			children_count: 1
			pos:            p.span_to(op_start)
		})
	}
	match p.tok {
		.number {
			val := p.lit
			p.next()
			kind_id := if is_float_number_literal(val) {
				2
			} else {
				1
			}
			return p.add_val_id_at(kind_id, val, start_pos)
		}
		.string {
			return p.string_literal()
		}
		.char {
			val := decode_multibyte_char_literal(p.lit)
			p.next()
			return p.add_val_id_at(4, val, start_pos)
		}
		.key_true {
			p.next()
			return p.add_val_id_at(3, 'true', start_pos)
		}
		.key_false {
			p.next()
			return p.add_val_id_at(3, 'false', start_pos)
		}
		.key_nil {
			p.next()
			return p.add_id_at(28, start_pos)
		}
		.key_none {
			p.next()
			return p.add_id_at(29, start_pos)
		}
		.arrow {
			p.next()
			operand := p.prefix_expr(stop_at_struct_field)
			inner := p.expr_with_lhs_context(operand, .highest, false, true, false, stop_at_struct_field)
			return p.channel_receive_expr(inner, op_start)
		}
		.logical_or {
			return p.lambda_expr_no_args()
		}
		.pipe {
			return p.pipe_lambda_expr()
		}
		.key_mut {
			p.next()
			id := p.prefix_expr(stop_at_struct_field)
			p.mark_node_mut(id)
			return id
		}
		.key_shared {
			if p.keyword_token_is_ident_expr() {
				name_pos := p.tok_pos
				name_end := p.tok_end
				p.next()
				return p.add_node(flat.Node{
					kind:  .ident
					value: 'shared'
					pos:   token.new_span(p.cur_file_id, name_pos, name_end)
				})
			}
			p.next()
			return p.prefix_expr(stop_at_struct_field)
		}
		.name, .key_module {
			name_pos := p.tok_pos
			name_end := p.tok_end
			name := p.lit
			if p.peek() == .string && name !in ['c', 'r', 'js'] && !p.s.src[name_end..p.peek_pos].contains('\n') {
				p.record_diagnostic_span('only `c`, `r`, `js` are recognized string prefixes, but you tried to use `${name}`', name_pos, name_end)
			}
			p.next()
			if p.prefs.is_fmt && name.starts_with('@') {
				return p.a.add_node(flat.Node{
					kind:  .ident
					value: name
					pos:   token.new_span(p.cur_file_id, name_pos, name_end)
				})
			}
			// A fixed integer's precision is already known here. Keep the call
			// intact for vfmt, and leave ordinary uses of bitsof alone.
			if name == 'bitsof' && !p.prefs.is_fmt && p.tok == .lpar && p.peek() == .name
				&& !p.is_local_binding(p.peek_lit) {
				width := flat.integer_width(p.peek_lit)
				if width != 0 {
					p.next()
					p.next()
					p.check(.rpar)
					return p.add_val_id_at(1, int(width).str(), p.span_to(name_pos))
				}
			}
			if name == 'sql' && p.starts_sql_expr() {
				return p.sql_expr(name_pos)
			}
			// Only a pseudo variable is spelled with a leading `@`: every other name skips
			// the comparisons with each of them.
			if name.len > 1 && name[0] == `@` {
				if id := p.pseudo_variable_expr(name, name_pos) {
					return id
				}
			}
			if name == 'chan' && p.tok == .lcbr {
				id := p.struct_init(flat.source_type_id('chan'))
				if !p.prefs.is_fmt {
					p.record_diagnostic_span('`chan` has no type specified. Use `chan Type{}` instead of `chan{}`',
						name_pos, p.prev_tok_end)
				}
				return id
			}
			if name == 'chan' && p.can_start_type_name() {
				if p.tok == .not && !p.prefs.is_fmt {
					p.record_diagnostic_span('cannot use chan with Result type', p.tok_pos, p.tok_pos + 1)
				}
				elem_type := p.parse_fixed_array_literal_type_name()
				chan_type := 'chan ${elem_type}'
				if p.tok == .lcbr {
					return p.struct_init(flat.source_type_id(chan_type))
				}
				// Span the whole type, so vfmt does not read the following token as its source.
				return p.add_node(flat.Node{
					kind:         .ident
					source_value: flat.source_type_id(chan_type)
					pos:          token.new_span(p.cur_file_id, name_pos, p.prev_tok_end)
				})
			}
			// map init: map[K]V{} or map[K]V{k1: v1, ...}
			if name == 'map' && p.tok == .lsbr {
				key_type := p.parse_map_key_type()
				p.diagnose_map_second_key(key_type)
				if !p.can_start_type_name() {
					p.record_diagnostic('map value type is missing: use `map[KeyType]ValueType`',
						p.tok_pos)
				}
				val_type := p.parse_type_name_bytes()
				map_type_span := token.new_span(p.cur_file_id, name_pos, p.prev_tok_end)
				map_type := 'map[${key_type}]${val_type}'
				if p.tok == .lcbr {
					init_id := p.map_init_after_type(flat.source_type_id(map_type), name_pos)
					p.record_type_span_pos(init_id, map_type_span)
					return init_id
				}
				// type cast: map[K]V(expr), as `?map[K]V(expr)` and `[]T(expr)`
				if p.tok == .lpar {
					cast_type_end := p.tok_pos
					p.next() // skip (
					inner := p.cast_value_expr()
					p.check(.rpar)
					cstart := p.add_child(inner)
					cast_id := p.add_node(flat.Node{
						kind:           .cast_expr
						source_value:   flat.source_type_id(map_type)
						children_start: cstart
						children_count: 1
						pos:            p.span_to(name_pos)
					})
					p.record_type_span_pos(cast_id, token.new_span(p.cur_file_id, name_pos,
						cast_type_end))
					return cast_id
				}
				init_id := p.a.add_node(flat.Node{
					kind:         .map_init
					source_value: flat.source_type_id(map_type)
					pos:          p.span_to(name_pos)
				})
				p.record_type_span_pos(init_id, map_type_span)
				return init_id
			}
			if name == 'map' && p.tok == .lcbr && !p.internal_collection_types_allowed() {
				p.record_diagnostic_span("deprecated map syntax, use syntax like `{'age': 20}`",
					name_pos, name_end)
				return p.map_literal()
			}
			mut local_type_name := p.resolve_local_type_name(name)
			// struct init: Name{...}; vlib/builtin also uses concrete lowercase
			// runtime structs like array{} and string{}.
			if p.tok == .lcbr && local_type_name.len > 0
				&& (!p.in_for_container || p.current_lcbr_is_attached())
				&& ((local_type_name[0] >= `A` && local_type_name[0] <= `Z`)
					|| name in ['any', 'array', 'string', 'map', 'mapnode', '_result', '_option']
					|| p.lowercase_type_name_starts_struct_init(name)) {
				return p.struct_init(flat.source_type_id(local_type_name))
			}
			// type cast: TypeName(expr) or builtin_type(expr)
			if p.tok == .lpar && local_type_name.len > 0
				&& ((local_type_name[0] >= `A` && local_type_name[0] <= `Z`)
					|| (is_builtin_type(name) && !p.is_local_binding(name))
					|| p.is_generated_type_name(name)) {
				local_type_name = p.canonical_integer_type(local_type_name, name_pos, name_end)
				cast_type_end := p.tok_pos
				p.next() // skip (
				if !p.prefs.is_fmt && p.tok == .rpar && (local_type_name in p.cur_fn_generic_params
					|| p.is_receiver_generic_param(local_type_name)) {
					// The checker leaves generic bodies to their instances, which do not
					// check casts, so `T()` is reported here.
					p.record_diagnostic_span('type cast `${local_type_name}()` is missing its argument, use e.g. `${local_type_name}(x)`',
						name_pos, p.tok_end)
				}
				inner := p.cast_value_expr()
				p.check(.rpar)
				cstart := p.add_child(inner)
				cast_id := p.add_node(flat.Node{
					kind:           .cast_expr
					source_value:   flat.source_type_id(local_type_name)
					children_start: cstart
					children_count: 1
					pos:            p.span_to(name_pos)
				})
				p.record_type_span_pos(cast_id, token.new_span(p.cur_file_id, name_pos,
					cast_type_end))
				return cast_id
			}
			// name_pos was captured before the name token was consumed, so the
			// identifier spans the name itself rather than the following token.
			return p.a.add_node(flat.Node{
				kind:  .ident
				value: name
				pos:   p.span_to(name_pos)
			})
		}
		.lpar {
			paren_start := p.span_start()
			p.next()
			inner := p.expr(.lowest)
			// A newline before `)` does not terminate the grouped expression.
			if p.current_token_is_newline_semicolon() && p.peek() == .rpar {
				p.next()
			}
			p.check(.rpar)
			pstart := p.add_child(inner)
			return p.a.add_node(flat.Node{
				kind:           .paren
				children_start: pstart
				children_count: 1
				pos:            p.span_to(paren_start)
			})
		}
		.lcbr {
			if p.in_match_branch_condition > 0 {
				p.record_diagnostic_span('invalid expression: unexpected token `{`', p.tok_pos,
					p.tok_end)
				return p.add(flat.NodeKind.empty)
			}
			return p.map_literal()
		}
		.amp {
			amp_start := p.span_start() // start offset of the leading `&`
			p.next()
			if p.tok == .amp {
				p.next()
				if p.tok == .name && p.peek() == .dot {
					if cast := p.pointer_cast_expr_from_current_depth(2, amp_start) {
						return cast
					}
				}
				if p.tok == .name && p.name_can_start_pointer_type(p.lit) {
					base_name := p.pointer_type_base_name(p.lit)
					type_name := parser_pointer_type_name(2, base_name)
					p.next()
					if p.tok == .lpar {
						cast_type_end := p.tok_pos
						p.next()
						inner := p.cast_value_expr()
						p.check(.rpar)
						cstart := p.add_child(inner)
						cast_id := p.add_node(flat.Node{
							kind:           .cast_expr
							source_value:   flat.source_type_id(type_name)
							children_start: cstart
							children_count: 1
							pos:            p.span_to(amp_start)
						})
						p.record_type_span_pos(cast_id, token.new_span(p.cur_file_id, amp_start,
							cast_type_end))
						return cast_id
					}
					id := p.add_node(flat.Node{
						kind:         .ident
						source_value: flat.source_type_id(base_name)
					})
					first := p.add_node(flat.Node{
						kind:           .prefix
						op:             .amp
						children_start: p.add_child(id)
						children_count: 1
						pos:            p.span_to(amp_start)
					})
					return p.add_node(flat.Node{
						kind:           .prefix
						op:             .amp
						children_start: p.add_child(first)
						children_count: 1
						pos:            p.span_to(amp_start)
					})
				}
			} else if p.tok == .name && p.peek() == .dot {
				if cast := p.pointer_cast_expr_from_current_depth(1, amp_start) {
					return cast
				}
			} else if p.tok == .name && p.name_can_start_pointer_type(p.lit)
				&& !(p.lit == 'map' && p.peek() == .lsbr) {
				saved_s := p.s
				saved_tok := p.tok
				saved_lit := p.lit
				saved_tok_pos := p.tok_pos
				saved_tok_end := p.tok_end
				saved_peek_tok := p.peek_tok
				saved_peek_lit := p.peek_lit
				saved_peek_pos := p.peek_pos
				saved_peek_end := p.peek_end
				saved_has_peek := p.has_peek
				name_id := p.pointer_type_base_id(flat.source_type_id(p.lit))
				p.next()
				if p.tok == .lsbr && p.current_generic_struct_init_suffix_followed_by_lcbr() {
					suffix := p.parse_type_generic_suffix()
					full_name := p.resolve_local_type_id(flat.source_type_composition_two(.concat, name_id, flat.source_type_id(suffix)))
					if p.tok == .lcbr {
						inner := p.struct_init(full_name)
						return p.a.add_node(flat.Node{
							kind:           .prefix
							op:             .amp
							typ:            flat.source_type_composition_one(.pointer, full_name)
							children_start: p.add_child(inner)
							children_count: 1
							pos:            p.span_to(amp_start)
						})
					}
				}
				type_name := flat.source_type_composition_one(.pointer, name_id)
				if p.tok == .lpar {
					cast_type_end := p.tok_pos
					p.next()
					inner := p.cast_value_expr()
					p.check(.rpar)
					cstart := p.add_child(inner)
					cast_id := p.add_node(flat.Node{
						kind:           .cast_expr
						source_value:   type_name
						children_start: cstart
						children_count: 1
						pos:            p.span_to(amp_start)
					})
					p.record_type_span_pos(cast_id, token.new_span(p.cur_file_id, amp_start,
						cast_type_end))
					return cast_id
				}
				if p.tok == .semicolon && p.peek() == .lcbr {
					p.next()
				}
				if p.tok == .lcbr {
					inner := p.struct_init(name_id)
					return p.add_node(flat.Node{
						kind:           .prefix
						op:             .amp
						children_start: p.add_child(inner)
						children_count: 1
						pos:            p.span_to(amp_start)
					})
				}
				p.s = saved_s
				p.tok = saved_tok
				p.lit = saved_lit
				p.tok_pos = saved_tok_pos
				p.tok_end = saved_tok_end
				p.peek_tok = saved_peek_tok
				p.peek_lit = saved_peek_lit
				p.peek_pos = saved_peek_pos
				p.peek_end = saved_peek_end
				p.has_peek = saved_has_peek
			} else if p.tok == .name && p.peek() == .dot {
				if cast := p.pointer_cast_expr_from_current_depth(1, amp_start) {
					return cast
				}
			} else if p.tok == .name && p.lit.len > 0 && p.lit[0] >= `A` && p.lit[0] <= `Z` {
				saved_s := p.s
				saved_tok := p.tok
				saved_lit := p.lit
				saved_tok_pos := p.tok_pos
				saved_peek_tok := p.peek_tok
				saved_peek_lit := p.peek_lit
				saved_peek_pos := p.peek_pos
				saved_has_peek := p.has_peek
				local_type_name := p.resolve_local_type_id(flat.source_type_id(p.lit))
				p.next()
				if p.tok == .lsbr && local_type_name != 0 && type_name_can_init_id(local_type_name)
					&& p.current_generic_struct_init_suffix_followed_by_lcbr() {
					before_suffix_offset := p.s.offset
					suffix := p.parse_type_generic_suffix()
					if p.s.offset != before_suffix_offset && p.tok == .lcbr {
						inner := p.struct_init(p.resolve_local_type_id(flat.source_type_composition_two(.concat, local_type_name, flat.source_type_id(suffix))))
						return p.a.add_node(flat.Node{
							kind:           .prefix
							op:             .amp
							children_start: p.add_child(inner)
							children_count: 1
							pos:            p.span_to(amp_start)
						})
					}
				}
				if p.tok == .lpar && local_type_name != 0 {
					cast_type_end := p.tok_pos
					p.next()
					inner := p.cast_value_expr()
					p.check(.rpar)
					cstart := p.add_child(inner)
					cast_id := p.add_node(flat.Node{
						kind:           .cast_expr
						source_value:   flat.source_type_composition_one(.pointer, local_type_name)
						children_start: cstart
						children_count: 1
						pos:            p.span_to(amp_start)
					})
					p.record_type_span_pos(cast_id, token.new_span(p.cur_file_id, amp_start,
						cast_type_end))
					return cast_id
				}
				if p.tok == .semicolon && p.peek() == .lcbr {
					p.next()
				}
				if p.tok == .lcbr && local_type_name != 0 {
					inner := p.struct_init(local_type_name)
					return p.a.add_node(flat.Node{
						kind:           .prefix
						op:             .amp
						children_start: p.add_child(inner)
						children_count: 1
						pos:            p.span_to(amp_start)
					})
				}
				p.s = saved_s
				p.tok = saved_tok
				p.lit = saved_lit
				p.tok_pos = saved_tok_pos
				p.peek_tok = saved_peek_tok
				p.peek_lit = saved_peek_lit
				p.peek_pos = saved_peek_pos
				p.has_peek = saved_has_peek
			} else if p.tok == .lsbr && p.peek() == .rsbr {
				arr_start := p.span_start() // start offset of `[` in `[]T`
				base_type := p.parse_type_name()
				type_name := flat.source_type_composition_one(.pointer, base_type)
				if p.tok == .lpar {
					cast_type_end := p.tok_pos
					p.next()
					inner := p.cast_value_expr()
					p.check(.rpar)
					cstart := p.add_child(inner)
					cast_id := p.add_node(flat.Node{
						kind:           .cast_expr
						source_value:   type_name
						children_start: cstart
						children_count: 1
						pos:            p.span_to(amp_start)
					})
					p.record_type_span_pos(cast_id, token.new_span(p.cur_file_id, amp_start,
						cast_type_end))
					return cast_id
				}
				if p.tok == .lcbr && flat.source_type_shape(base_type).has(.array_type) {
					type_span := token.new_span(p.cur_file_id, arr_start, p.prev_tok_end)
					inner := p.array_init_after_element_type(flat.source_type_syntax(base_type).raw_base(), arr_start)
					p.record_type_span_pos(inner, type_span)
					return p.a.add_node(flat.Node{
						kind:           .prefix
						op:             .amp
						typ:            type_name
						children_start: p.add_child(inner)
						children_count: 1
						pos:            p.span_to(amp_start)
					})
				}
				if p.tok in [.comma, .rpar] {
					return p.add_node(flat.Node{
						kind:         .ident
						source_value: type_name
						typ:          type_name
						pos:          p.span_to(amp_start)
					})
				}
			}
			if p.tok in [.eof, .rpar, .rsbr, .rcbr, .comma, .semicolon] {
				p.record_diagnostic_span('expected expression after `&`', amp_start, p.span_start())
				empty := p.add(.empty)
				return p.a.add_node(flat.Node{
					kind:           .prefix
					op:             .amp
					children_start: p.add_child(empty)
					children_count: 1
					pos:            p.span_to(amp_start)
				})
			}
			operand := p.expr_with_context(.highest, stop_at_struct_field)
			operand_node := p.a.node(operand)
			if operand_node.kind == .or_expr && operand_node.value !in ['?', '!'] && operand_node.children_count == 2 {
				source := p.a.child(operand_node, 0)
				fallback := p.a.child(operand_node, 1)
				address := p.add_node(flat.Node{
					kind:           .prefix
					op:             .amp
					children_start: p.add_child(source)
					children_count: 1
					pos:            p.span_to(amp_start)
				})
				return p.add_node(flat.Node{
					kind:           .or_expr
					children_start: p.add_children2(address, fallback)
					children_count: 2
					pos:            p.span_to(amp_start)
				})
			}
			pstart := p.add_child(operand)
			return p.a.add_node(flat.Node{
				kind:           .prefix
				op:             .amp
				children_start: pstart
				children_count: 1
				pos:            p.span_to(amp_start)
			})
		}
		.and {
			p.next()
			mut depth := 2
			for p.tok == .amp || p.tok == .and {
				if p.tok == .and {
					depth += 2
				} else {
					depth++
				}
				p.next()
			}
			if p.tok == .name && p.peek() == .dot {
				if cast := p.pointer_cast_expr_from_current_depth(depth, op_start) {
					return cast
				}
			}
			if p.tok == .name && p.name_can_start_pointer_type(p.lit) && p.peek() == .lpar {
				type_name := parser_pointer_type_name(depth, p.pointer_type_base_name(p.lit))
				cast_type_end := p.peek_pos
				p.next()
				p.next()
				inner := p.cast_value_expr()
				p.check(.rpar)
				cstart := p.add_child(inner)
				cast_id := p.add_node(flat.Node{
					kind:           .cast_expr
					source_value:   flat.source_type_id(type_name)
					children_start: cstart
					children_count: 1
					pos:            p.span_to(op_start)
				})
				p.record_type_span_pos(cast_id, token.new_span(p.cur_file_id, op_start,
					cast_type_end))
				return cast_id
			}
			mut operand := p.expr_with_context(.power, stop_at_struct_field)
			end := p.span_to(op_start).end
			for i in 0 .. depth {
				amp_offset := op_start + depth - i - 1
				operand = p.a.add_node(flat.Node{
					kind:           .prefix
					op:             .amp
					children_start: p.add_child(operand)
					children_count: 1
					pos:            token.new_span(p.cur_file_id, amp_offset, end)
				})
			}
			return operand
		}
		.minus {
			op_id := int(p.tok)
			p.next()
			operand := p.expr_with_context(.power, stop_at_struct_field)
			pstart := p.add_child(operand)
			return p.a.add_node(flat.Node{
				kind:           .prefix
				op:             token_id_to_op(op_id)
				children_start: pstart
				children_count: 1
			})
		}
		.not, .bit_not, .mul {
			op_id := int(p.tok)
			p.next()
			operand := p.expr_with_context(.power, stop_at_struct_field)
			pstart := p.add_child(operand)
			return p.add_node(flat.Node{
				kind:           .prefix
				op:             token_id_to_op(op_id)
				children_start: pstart
				children_count: 1
			})
		}
		.power {
			// At prefix position `**p` is two pointer dereferences. The scanner
			// combines the adjacent stars into the infix power token, so split it
			// back into nested prefix nodes here; after a left operand the normal
			// expression loop still treats the same token as exponentiation.
			p.next()
			operand := p.expr_with_context(.power, stop_at_struct_field)
			inner := p.add_node(flat.Node{
				kind:           .prefix
				op:             .mul
				children_start: p.add_child(operand)
				children_count: 1
			})
			return p.add_node(flat.Node{
				kind:           .prefix
				op:             .mul
				children_start: p.add_child(inner)
				children_count: 1
			})
		}
		.question {
			option_start := p.span_start()
			p.next()
			inner_type := p.parse_type_name_bytes()
			if inner_type.len == 0 {
				p.record_diagnostic_span('unexpected token `?`', option_start, option_start + 1)
				return p.add(flat.NodeKind.empty)
			}
			type_name := '?${inner_type}'
			if p.tok == .lpar {
				cast_type_end := p.tok_pos
				p.next()
				inner := p.cast_value_expr()
				p.check(.rpar)
				cstart := p.add_child(inner)
				cast_id := p.add_node(flat.Node{
					kind:           .cast_expr
					source_value:   flat.source_type_id(type_name)
					children_start: cstart
					children_count: 1
					pos:            p.span_to(option_start)
				})
				p.record_type_span_pos(cast_id, token.new_span(p.cur_file_id, option_start,
					cast_type_end))
				return cast_id
			}
			if p.tok == .lcbr {
				if inner_type.starts_with('map[') {
					init_id := p.empty_map_init_after_type(flat.source_type_id(type_name), option_start)
					p.record_type_span_pos(init_id, token.new_span(p.cur_file_id, option_start,
						p.prev_tok_end))
					return init_id
				}
				return p.struct_init(flat.source_type_id(type_name))
			}
			return p.add(flat.NodeKind.empty)
		}
		.key_if {
			return p.value_branch(p.if_stmt())
		}
		.key_match {
			if p.keyword_token_is_ident_expr() {
				return p.keyword_ident_expr()
			}
			return p.value_branch(p.match_stmt(stop_at_struct_field))
		}
		.key_fn {
			return p.fn_literal()
		}
		.key_struct, .key_union {
			is_union := p.tok == .key_union
			p.next()
			mut init_id := p.struct_init(flat.source_type_id(if is_union {
				'union'
			} else {
				'struct'
			}))
			init := p.a.nodes[int(init_id)]
			if is_union {
				if name_id := p.anonymous_union_type_for_literal(init) {
					p.a.nodes[int(init_id)].set_source_value_id(name_id)
					p.a.nodes[int(init_id)].typ = name_id
				}
			} else {
				if name_id := p.anonymous_struct_type_for_literal(init) {
					p.a.nodes[int(init_id)].set_source_value_id(name_id)
					p.a.nodes[int(init_id)].typ = name_id
				} else if name_id := p.create_anonymous_struct_type_for_literal(init) {
					p.a.nodes[int(init_id)].set_source_value_id(name_id)
					p.a.nodes[int(init_id)].typ = name_id
				} else if name_id := p.create_anonymous_struct_type_from_type_init(init) {
					if p.tok == .lcbr {
						init_id = p.struct_init(name_id)
					} else {
						p.a.nodes[int(init_id)].set_source_value_id(name_id)
						p.a.nodes[int(init_id)].typ = name_id
					}
				}
			}
			if p.prefs.is_fmt {
				start := clamp_source_offset(op_start, p.s.src.len)
				end := clamp_source_offset(p.prev_tok_end, p.s.src.len)
				if end >= start {
					p.a.formatter_sources[int(init_id)] = p.s.src[start..end].clone()
				}
			}
			return init_id
		}
		.key_go, .key_spawn {
			keyword := if p.tok == .key_go { 'go' } else { 'spawn' }
			spawn_pos := p.span_start()
			p.next()
			inner := p.expr_with_context(.lowest, stop_at_struct_field)
			sstart := p.add_child(inner)
			return p.add_node(flat.Node{
				kind:           .spawn_expr
				value:          keyword
				pos:            p.span_to(spawn_pos)
				children_start: sstart
				children_count: 1
			})
		}
		.key_lock, .key_rlock {
			if p.keyword_token_is_ident_expr() {
				return p.keyword_ident_expr()
			}
			return p.lock_expr()
		}
		.key_select {
			if p.keyword_token_is_ident_expr() {
				return p.keyword_ident_expr()
			}
			return p.select_expr()
		}
		.key_sizeof {
			return p.sizeof_expr()
		}
		.key_typeof {
			return p.typeof_expr()
		}
		.key_offsetof {
			return p.offsetof_expr()
		}
		.key_dump {
			return p.dump_expr()
		}
		.key_likely, .key_unlikely {
			paren_start := p.span_start()
			hint := p.tok.str()
			p.next()
			p.check(.lpar)
			inner := p.expr(.lowest)
			p.check(.rpar)
			pstart := p.add_child(inner)
			return p.a.add_node(flat.Node{
				kind:           .paren
				value:          hint
				children_start: pstart
				children_count: 1
				pos:            p.span_to(paren_start)
			})
		}
		.key_isreftype {
			return p.isreftype_expr()
		}
		.key_type {
			// `type` used as a plain identifier (loop variable, local, or reference),
			// e.g. `for type in [...] { ... ${type} ... }`. Type declarations
			// (`type Foo = Bar`) are handled at statement level before expression
			// parsing, so an atom-position `type` is always the identifier. Matches v1,
			// which does not reserve `type` as a C name.
			return p.keyword_ident_expr()
		}
		.dot {
			// enum value: .member
			dot_start := p.span_start()
			p.next()
			member := p.expect_name_or_keyword()
			return p.a.add_node(flat.Node{
				kind:  .enum_val
				value: member
				pos:   p.span_to(dot_start)
			})
		}
		.lsbr {
			return p.array_literal()
		}
		.key_unsafe {
			unsafe_start := p.span_start()
			p.next()
			return p.value_branch(p.unsafe_block_stmt(unsafe_start))
		}
		.ellipsis {
			// spread: ...expr
			spread_start := p.span_start()
			p.next()
			inner := p.expr_with_context(.lowest, stop_at_struct_field)
			pstart := p.add_child(inner)
			return p.add_node(flat.Node{
				kind:           .prefix
				op:             .none
				value:          '...'
				pos:            p.span_to(spread_start)
				children_start: pstart
				children_count: 1
			})
		}
		.dollar {
			return p.parse_comptime_expr()
		}
		.rcbr {
			p.record_diagnostic_span('invalid expression: unexpected token `}`', p.tok_pos,
				p.tok_end)
			return p.add(flat.NodeKind.empty)
		}
		else {
			if p.tok.is_keyword() {
				p.record_diagnostic_span('invalid expression: unexpected keyword `${p.tok.str()}`',
					p.tok_pos, p.tok_end)
			} else if p.tok == .comma || (p.in_map_value > 0 && p.tok in [.rpar, .rsbr])
				|| (p.in_match_branch_condition > 0 && p.tok in [.eq, .ne, .lt, .le, .gt, .ge])
				|| (!p.is_translated && p.diagnostics.len == 0 && p.tok in [.assign, .decl_assign,
					.colon, .eq, .rsbr, .rpar]) {
				// Diagnose the missing operand before recovery consumes the token.
				p.record_diagnostic_span('invalid expression: unexpected token `${p.tok.str()}`',
					p.tok_pos, p.tok_end)
			}
			p.next()
			return p.add(flat.NodeKind.empty)
		}
	}
}

fn (mut p Parser) parse_map_key_type() string {
	p.next() // skip [
	if p.tok == .rsbr {
		p.record_diagnostic_span('map key type is missing: use `map[KeyType]ValueType`',
			p.tok_pos, p.tok_end)
		p.next()
		return ''
	}
	key := p.parse_type_name_bytes()
	p.check(.rsbr)
	return key
}

fn (mut p Parser) map_literal() flat.NodeId {
	map_start := p.span_start()
	p.next()
	return p.map_init_body(0, map_start)
}

fn (mut p Parser) map_init_body(map_type_id u32, map_start int) flat.NodeId {
	mark := p.pending_children.len
	defer {
		p.pending_children.trim(mark)
	}
	// The checker leaves the bodies of generic functions and methods to their instances, and
	// the bodies of `$for` loops to their iterations. Neither reports an entry without a value.
	mut is_map := map_type_id != 0 || p.prefs.is_fmt || p.cur_fn_generic_params.len > 0
		|| p.cur_struct.contains('[') || p.comptime_for_vars.len > 0
	mut missing_colons := []int{}
	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .semicolon || p.tok == .comma {
			p.next()
			continue
		}
		k := p.expr(.lowest)
		key := p.a.node(k)
		if key.kind == .prefix && key.value == '...' {
			is_map = true
			p.pending_children << k
			p.pending_children << p.a.add_node(flat.Node{ kind: .empty })
			if p.tok == .comma || p.tok == .semicolon {
				p.next()
			}
			continue
		}
		if p.tok == .colon {
			is_map = true
			p.next()
		} else if p.current_token_is_newline_semicolon() {
			// The entry ends with its line, so its value is empty. Without a `:` in any
			// entry the braces can be another construct written in the wrong place, as in
			// `items: {`. Only the checker knows that, and it reports the empty value.
			missing_colons << p.tok_pos
			p.pending_children << k
			p.pending_children << p.a.add_node(flat.Node{ kind: .empty })
			p.next()
			continue
		} else {
			// Leave the value in place so recovery can parse the next entry.
			p.record_diagnostic_span('expected `:` after map key', p.tok_pos, p.tok_end)
		}
		p.in_map_value++
		v := p.expr(.lowest)
		p.in_map_value--
		p.pending_children << k
		p.pending_children << v
		if p.tok == .comma || p.tok == .semicolon {
			p.next()
		}
	}
	if is_map {
		for pos in missing_colons {
			p.record_diagnostic_span('expected `:` after map key', pos, pos + 1)
		}
	}
	p.check(.rcbr)

	start := p.copy_pending_children(mark)
	return p.add_node(flat.Node{
		kind:           .map_init
		source_value:   map_type_id
		children_start: start
		children_count: flat.child_count(p.pending_children.len - mark)
		pos:            p.span_to(map_start)
	})
}

fn (mut p Parser) map_init_after_type(map_type_id u32, start int) flat.NodeId {
	p.next() // skip {
	// `map[K]V{cap: n}` is the removed map-capacity parameter form. Keep its
	// dedicated diagnostic while allowing ordinary typed key/value literals.
	if p.tok == .name && p.lit == 'cap' && p.peek() == .colon {
		p.record_diagnostic_span('`}` expected; explicit `map` initialization does not support parameters',
			p.tok_pos, p.tok_end)
	}
	return p.map_init_body(map_type_id, start)
}

fn (mut p Parser) channel_receive_expr(inner flat.NodeId, op_start int) flat.NodeId {
	inner_node := p.a.node(inner)
	// `<-ch?` and `<-ch!` propagate the receive, not the channel operand.
	if inner_node.kind == .or_expr && inner_node.value in ['?', '!'] && inner_node.children_count >= 2 {
		source := p.a.child(inner_node, 0)
		fallback := p.a.child(inner_node, 1)
		receive := p.a.add_node(flat.Node{
			kind:           .prefix
			op:             .arrow
			children_start: p.add_child(source)
			children_count: 1
			pos:            p.span_to(op_start)
		})
		return p.a.add_node(flat.Node{
			kind:           .or_expr
			value:          inner_node.value
			children_start: p.add_children2(receive, fallback)
			children_count: 2
			pos:            p.span_to(op_start)
		})
	}
	return p.a.add_node(flat.Node{
		kind:           .prefix
		op:             .arrow
		children_start: p.add_child(inner)
		children_count: 1
		pos:            p.span_to(op_start)
	})
}

fn (mut p Parser) empty_map_init_after_type(map_type_id u32, start int) flat.NodeId {
	p.next() // skip {
	if p.tok != .rcbr {
		p.record_diagnostic_span('`}` expected; explicit `map` initialization does not support parameters', p.tok_pos,
			p.tok_end)
	}
	return p.map_init_body(map_type_id, start)
}

fn (mut p Parser) pointer_cast_expr_from_current_depth(depth int, start int) ?flat.NodeId {
	saved_diagnostics_len := p.diagnostics.len
	saved_diagnostic_limit_reached := p.diagnostic_limit_reached
	saved_s := p.s
	saved_tok := p.tok
	saved_lit := p.lit
	saved_tok_pos := p.tok_pos
	saved_tok_end := p.tok_end
	saved_peek_tok := p.peek_tok
	saved_peek_lit := p.peek_lit
	saved_peek_pos := p.peek_pos
	saved_peek_end := p.peek_end
	saved_has_peek := p.has_peek
	base_type := p.parse_type_name_bytes()
	type_name := parser_pointer_type_name(depth, base_type)
	short_type := base_type.all_after_last('.')
	type_like := base_type.starts_with('C.') || parser_name_can_start_pointer_type(short_type)
	if type_like && type_name.len > depth && p.tok == .lpar {
		cast_type_end := p.tok_pos
		p.next()
		inner := p.cast_value_expr()
		p.check(.rpar)
		cstart := p.add_child(inner)
		cast_id := p.add_node(flat.Node{
			kind:           .cast_expr
			source_value:   flat.source_type_id(type_name)
			children_start: cstart
			children_count: 1
			pos:            p.span_to(start)
		})
		p.record_type_span_pos(cast_id, token.new_span(p.cur_file_id, start, cast_type_end))
		return cast_id
	}
	p.diagnostics.trim(saved_diagnostics_len)
	p.diagnostic_limit_reached = saved_diagnostic_limit_reached
	p.s = saved_s
	p.tok = saved_tok
	p.lit = saved_lit
	p.tok_pos = saved_tok_pos
	p.tok_end = saved_tok_end
	p.peek_tok = saved_peek_tok
	p.peek_lit = saved_peek_lit
	p.peek_pos = saved_peek_pos
	p.peek_end = saved_peek_end
	p.has_peek = saved_has_peek
	return none
}

// paren_generic_callee_base drops the parentheses around the callee of an explicit generic
// call, so `(kind[int])()` and `(h.names[int])(1)` are the same tree as the unparenthesized
// forms. Other indexed callees, such as `(table[i])(x)`, keep their parentheses: the later
// passes read a direct `table[name](x)` as a generic call when `table` is not a local value.
fn (mut p Parser) paren_generic_callee_base(callee flat.NodeId) flat.NodeId {
	if p.prefs.is_fmt || int(callee) < 0 || p.a.nodes[int(callee)].kind != .paren {
		return callee
	}
	mut base := callee
	for {
		node := p.a.node(base)
		if node.kind != .paren || node.children_count != 1 || node.value_text().len > 0 {
			break
		}
		base = p.a.child(node, 0)
	}
	base_node := p.a.nodes[int(base)]
	if base == callee || !p.index_is_generic_instantiation(base_node) {
		return callee
	}
	// index_expr canonicalizes type arguments only when a call follows the `]`.
	for i in 1 .. int(base_node.children_count) {
		type_arg := p.generic_call_type_arg_id(p.a.child(&base_node, i))
		p.a.children[int(base_node.children_start) + i] = type_arg
	}
	start_pos := p.a.nodes[int(callee)].pos
	p.a.nodes[int(base)].pos = token.new_span(start_pos.id, start_pos.offset, base_node.pos.end)
	mut paren := callee
	for paren != base {
		inner := p.a.child(p.a.node(paren), 0)
		p.a.nodes[int(paren)] = flat.Node{
			kind: .empty
			pos:  p.a.nodes[int(paren)].pos
		}
		paren = inner
	}
	return base
}

// index_is_generic_instantiation reports whether `index` is `base[A, B]` with type arguments.
// It is false whenever `index` may be a value: a local value, constant or global is no generic
// function, and every argument must be spelled as a type.
fn (mut p Parser) index_is_generic_instantiation(index flat.Node) bool {
	if index.kind != .index || index.op == .gated_index || index.children_count < 2
		|| index.value == 'range' {
		return false
	}
	target := p.a.child_node(&index, 0)
	if target.kind == .ident && p.is_local_binding(target.value) {
		return false
	}
	for i in 1 .. int(index.children_count) {
		if !p.index_arg_is_spelled_as_type(p.a.child(&index, i)) {
			return false
		}
	}
	// Reading the declarations of the module is left to the rare calls that get here.
	if target.kind == .ident {
		return !p.module_declares_value(target.value)
	}
	for i in 1 .. int(index.children_count) {
		mut arg := p.a.child_node(&index, i)
		for arg.kind in [.index, .prefix] {
			arg = p.a.child_node(arg, 0)
		}
		if arg.kind == .ident && arg.typ == 0 && p.module_declares_value(arg.value) {
			return false
		}
		// The fixed array value `[2]int{}` can be a map key. vfmt also writes the type
		// arguments of `(f[[]int])()` with braces, but a dynamic array is never a key.
		if arg.kind == .array_init && arg.typ == arg.source_value_id()
			&& (arg.pos.end < 1 || arg.pos.end > p.s.src.len || p.s.src[arg.pos.end - 1] == `}`) {
			return false
		}
	}
	return true
}

// module_declares_value reports whether the current module has a constant or global `name`.
fn (mut p Parser) module_declares_value(name string) bool {
	p.scan_translated_sizeof_declarations()
	key := p.translated_sizeof_declaration_key(name)
	return p.translated_sizeof_const_names[key] || p.translated_sizeof_global_names[key]
}

// index_arg_is_spelled_as_type reports whether the index argument `id` reads as a type. An
// identifier can still name a constant, see module_declares_value: translated modules have
// capitalized ones, and some builtin type names are not reserved.
fn (mut p Parser) index_arg_is_spelled_as_type(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := p.a.nodes[int(id)]
	match node.kind {
		.ident {
			// index_part_expr gives `&T`, `?T` and `fn (T) U` their type.
			name_id := node.source_value_id()
			return node.typ != 0 || flat.source_type_syntax(name_id).first_capital()
				|| p.type_expr_is_lifetime_arg(id)
				|| (is_builtin_type_id(name_id) && !p.is_local_binding(node.value))
				|| p.is_generated_type_id(name_id)
		}
		.selector {
			// The constants of an imported module are not known here. A name in capitals, as in
			// `mod.LIMIT`, is likely one of a translated module.
			if node.children_count != 1 || node.value.len == 0 || !node.value[0].is_capital()
				|| is_all_upper_ident(node.value) {
				return false
			}
			base := p.a.child_node(&node, 0)
			return base.kind == .ident && p.imported_module_names[base.value]
				&& !p.is_local_binding(base.value)
		}
		.index {
			return node.children_count > 1 && p.index_arg_is_spelled_as_type(p.a.child(&node, 0))
		}
		.prefix {
			return node.op == .amp && node.children_count == 1
				&& p.index_arg_is_spelled_as_type(p.a.child(&node, 0))
		}
		.array_init {
			return true
		}
		.map_init {
			return node.source_value_id() != 0
		}
		else {
			return false
		}
	}
}

// selector_base returns the base of `receiver.name`: `receiver` without the parentheses around
// a name such as `mod` or `mod.Type`. The later passes look for a module, a type or a variable
// in an identifier there, so `(mod).name` must be the same tree as `mod.name`.
fn (mut p Parser) selector_base(receiver flat.NodeId) flat.NodeId {
	if p.prefs.is_fmt || int(receiver) < 0 || p.a.nodes[int(receiver)].kind != .paren {
		return receiver
	}
	mut base := receiver
	for {
		node := p.a.node(base)
		if node.kind != .paren || node.children_count != 1 || node.value_text().len > 0 {
			break
		}
		base = p.a.child(node, 0)
	}
	mut root := p.a.node(base)
	for root.kind == .selector && root.children_count == 1 {
		root = p.a.child_node(root, 0)
	}
	if root.kind != .ident {
		return receiver
	}
	// The dropped nodes must not stay parents of the name.
	mut paren := receiver
	for paren != base {
		inner := p.a.child(p.a.node(paren), 0)
		p.a.nodes[int(paren)] = flat.Node{
			kind: .empty
			pos:  p.a.nodes[int(paren)].pos
		}
		paren = inner
	}
	return base
}

fn (mut p Parser) selector_or_method(receiver flat.NodeId) flat.NodeId {
	lhs := p.selector_base(receiver)
	p.next() // skip '.'
	if p.tok != .name && !p.tok.is_keyword() && p.tok != .dollar {
		p.record_diagnostic_span('unexpected token `${p.tok}`, expecting name', p.tok_pos,
			p.tok_end)
		return lhs
	}
	if p.tok == .dollar {
		// Compile-time field selector `receiver.$(field.name)`: the field name is resolved when
		// the enclosing `$for` loop is unrolled. `receiver.$method()` binds its identifier to the
		// innermost methods loop. Valid selectors use marker `$`; unresolved shorthand keeps its
		// spelling in the marker so the checker reports it instead of deferring it to cgen.
		p.next() // skip $
		mut selector_value := '\$'
		mut formatter_shorthand := ''
		inner := if p.tok == .lpar {
			p.next()
			name_expr := p.expr(.lowest)
			p.check(.rpar)
			name_expr
		} else {
			name := p.expect_name_or_keyword()
			if p.prefs.is_fmt {
				formatter_shorthand = '\$${name}'
			}
			valid_method_name := p.comptime_method_var.len > 0
				&& name in ['method', p.comptime_method_var]
			if !valid_method_name {
				selector_value = '\$${name}'
			}
			resolved_name := if name == 'method' && valid_method_name {
				p.comptime_method_var
			} else {
				name
			}
			p.a.add_val(.ident, resolved_name)
		}
		sel_start := p.add_children2(lhs, inner)
		sel := p.add_node_from(flat.Node{
			kind:           .selector
			value:          selector_value
			children_start: sel_start
			children_count: 2
		}, receiver)
		if formatter_shorthand.len > 0 {
			p.a.formatter_sources[int(sel)] = formatter_shorthand
		}
		p.mark_formatter_local_selector(sel, lhs)
		if p.tok == .lpar {
			return p.call_args(sel)
		}
		return sel
	}
	field_name := p.expect_name_or_keyword()
	if sum := p.named_variant_owner(lhs, field_name) {
		if p.tok == .lpar {
			return p.named_variant_constructor(sum, field_name, receiver)
		}
		return p.named_variant_value(sum, field_name, receiver)
	}
	sel_start := p.add_child(lhs)
	// Anchor the selector at its receiver so it spans `recv.field` rather
	// than the `(`/`[` that follows; call/index nodes built on it inherit this.
	sel := p.add_node_from(flat.Node{
		kind:           .selector
		value:          field_name
		children_start: sel_start
		children_count: 1
	}, receiver)
	p.mark_formatter_local_selector(sel, lhs)
	if p.tok == .lpar {
		if field_name.starts_with('@') {
			if p.prefs.is_fmt {
				p.a.formatter_sources[int(sel)] = field_name
			}
			p.a.nodes[int(sel)].value = field_name[1..]
		}
		lhs_node := p.a.nodes[int(lhs)]
		// `(value).Name(arg)` calls a field, which can have such a name in a C struct. Only with
		// the name of a module in the parentheses it is a cast.
		may_be_cast := lhs == receiver || (p.imported_module_names[lhs_node.value]
			&& !p.is_local_binding(lhs_node.value))
		if may_be_cast && lhs_node.kind == .ident && lhs_node.value != 'C' && field_name.len > 0
			&& field_name[0] >= `A` && field_name[0] <= `Z` {
			full_name := '${lhs_node.value}.${field_name}'
			p.next() // skip (
			inner := p.cast_value_expr()
			p.check(.rpar)
			cstart := p.add_child(inner)
			return p.add_node_from(flat.Node{
				kind:           .cast_expr
				source_value:   flat.source_type_id(full_name)
				children_start: cstart
				children_count: 1
			}, receiver)
		}
		return p.call_args(sel)
	}
	return sel
}

fn (mut p Parser) mark_formatter_local_selector(selector flat.NodeId, lhs flat.NodeId) {
	if !p.prefs.is_fmt || int(lhs) < 0 || int(lhs) >= p.a.nodes.len {
		return
	}
	receiver := p.a.nodes[int(lhs)]
	if receiver.kind == .ident && p.is_local_binding(receiver.value) {
		p.a.formatter_local_sels[int(selector)] = true
	}
}

fn (mut p Parser) call_args(fn_expr flat.NodeId) flat.NodeId {
	args_start := p.tok_pos
	p.check(.lpar)
	args_start_on_new_line := p.tok != .rpar
		&& p.line_nr_for_pos(p.tok_pos) > p.line_nr_for_pos(args_start)
	mark := p.pending_children.len
	defer {
		p.pending_children.trim(mark)
	}
	p.pending_children << fn_expr
	mut trailing_comma := false
	mut last_comma_pos := -1
	mut missing_comma_start := -1
	mut missing_comma_end := -1
	for p.tok != .rpar && p.tok != .eof {
		if p.current_token_is_newline_semicolon() {
			p.next()
			continue
		}
		trailing_comma = false
		prev_offset := p.s.offset
		prev_tok := p.tok
		if p.tok_can_be_decl_name() && p.peek() == .colon {
			p.module_features |= association_feature
			if int(fn_expr) >= 0 && p.a.node(fn_expr).kind == .selector {
				p.module_features |= qualified_feature
			}
			fname_start := p.span_start()
			fname := p.expect_name_or_keyword()
			p.check(.colon)
			val := p.expr(.lowest)
			p.pending_children << p.a.add_node(flat.Node{
				kind:           .field_init
				value:          fname
				children_start: p.add_child(val)
				children_count: 1
				pos:            p.span_to(fname_start)
			})
			if p.tok == .semicolon {
				p.next()
			}
			if p.tok == .comma {
				trailing_comma = true
				p.next()
			}
			if p.s.offset == prev_offset && p.tok == prev_tok {
				p.next()
			}
			continue
		}
		mut arg_is_shared := false
		mut arg_is_mut := false
		shared_address_arg := p.tok == .key_shared && p.peek() == .amp
			&& !p.is_local_binding('shared') && !p.translated_sizeof_name_is_global('shared')
		if p.tok == .key_shared
			&& (shared_address_arg || !p.shared_token_is_identifier(true)) {
			arg_is_shared = true
			if shared_address_arg && !p.prefs.is_fmt {
				p.record_diagnostic_span('shared address arguments are not supported; remove `&` from the shared parameter type and argument', p.tok_pos, p.peek_end)
			}
			p.next()
		} else if p.tok == .key_mut {
			arg_is_mut = true
			p.next()
		}
		// vararg spread: ...expr
		if p.tok == .ellipsis {
			spread_start := p.span_start()
			p.next()
			inner := p.expr(.lowest)
			sstart := p.add_child(inner)
			p.pending_children << p.add_node(flat.Node{
				kind:           .prefix
				op:             .none
				value:          '...'
				pos:            p.span_to(spread_start)
				children_start: sstart
				children_count: 1
			})
		} else if p.tok == .logical_or {
			// lambda no args: || expr
			p.pending_children << p.lambda_expr_no_args()
		} else if p.tok == .pipe {
			// lambda with args: |a, b| expr
			p.pending_children << p.pipe_lambda_expr()
		} else {
			mut arg := p.expr(.lowest)
			if p.tok == .name && p.lit in ['like', 'ilike'] {
				p.record_diagnostic_span('unexpected name `${p.lit}`, expecting `)`', p.tok_pos, p.tok_end)
				for p.tok != .rpar && p.tok != .eof {
					p.next()
				}
			}
			if arg_is_mut {
				p.a.set_node_is_mut(arg, true)
			}
			if arg_is_shared {
				arg = p.add_node(flat.Node{
					kind:           .prefix
					value:          'shared'
					children_start: p.add_child(arg)
					children_count: 1
				})
			}
			// struct config syntax: name: value
			if p.tok == .colon {
				p.module_features |= association_feature
				if int(fn_expr) >= 0 && p.a.node(fn_expr).kind == .selector {
					p.module_features |= qualified_feature
				}
				p.next()
				val := p.expr(.lowest)
				arg_node := p.a.nodes[int(arg)]
				vstart := p.add_child(val)
				p.pending_children << p.add_node(flat.Node{
					kind:           .field_init
					value:          arg_node.value
					children_start: vstart
					children_count: 1
				})
				if p.tok == .semicolon {
					p.next()
				}
			} else {
				p.pending_children << arg
			}
		}
		if p.tok == .comma {
			trailing_comma = true
			last_comma_pos = p.tok_pos
			p.next()
		} else if missing_comma_start < 0 && p.tok != .rpar && p.tok != .eof
			&& !p.current_token_is_newline_semicolon() {
			missing_comma_start = p.prev_tok_end
			missing_comma_end = p.tok_end
		}
		if p.s.offset == prev_offset && p.tok == prev_tok {
			p.next()
		}
	}
	if p.tok == .eof {
		mut message := 'unexpected eof, expecting `)`'
		mut start := int_max(0, p.prev_tok_end - 1)
		mut end := p.prev_tok_end
		if expected := p.declared_call_param_count(fn_expr) {
			if p.pending_children.len - mark - 1 < expected {
				message = 'unexpected eof, expecting `,`'
			}
		}
		if missing_comma_start >= 0 {
			start = missing_comma_start
			end = missing_comma_end
		} else if last_comma_pos >= 0 {
			start = last_comma_pos
			end = p.prev_tok_end
		}
		if !p.diagnostics.any(it.file == p.cur_file && it.severity != 'warning:') {
			p.record_diagnostic_span(message, start, end)
		}
	}
	p.check(.rpar)

	args_end := p.prev_tok_end
	fn_node := p.a.nodes[int(fn_expr)]
	if !p.prefs.is_fmt && fn_node.kind == .ident
		&& fn_node.value in ['print', 'println', 'eprint', 'eprintln'] {
		for i in mark + 1 .. p.pending_children.len {
			arg_id := p.pending_children[i]
			arg := p.a.nodes[int(arg_id)]
			if arg.kind == .defer_result && arg.typ == parser_invalid_source_type {
				p.record_diagnostic_span('`${fn_node.value}` can not print void expressions', fn_node.pos.offset, p.prev_tok_end)
				break
			}
		}
	}
	p.annotate_short_struct_call_arg(mark)
	cstart := p.copy_pending_children(mark)
	// Anchor the completed call at its callee (fn_expr) so unknown-function and
	// argument diagnostics point at the call, not the token after `)`.
	id := p.add_node_from(flat.Node{
		kind:           .call
		children_start: cstart
		children_count: flat.child_count(p.pending_children.len - mark)
	}, fn_expr)
	if p.prefs.is_fmt && args_start >= 0 && args_end >= args_start && args_end <= p.s.src.len {
		p.a.formatter_sources[int(id)] = p.s.src[args_start..args_end].clone()
		p.a.formatter_node_ends[int(id)] = args_end
		if args_start_on_new_line && trailing_comma {
			p.a.formatter_expanded_calls[int(id)] = true
		}
	}
	return id
}

fn (p &Parser) declared_call_param_count(fn_expr flat.NodeId) ?int {
	fn_node := p.a.node(fn_expr)
	if fn_node.kind != .ident || fn_node.value.len == 0 {
		return none
	}
	for candidate in p.a.nodes {
		if candidate.kind != .fn_decl || candidate.value != fn_node.value {
			continue
		}
		mut count := 0
		for i in 0 .. candidate.children_count {
			param := p.a.child_node(candidate, i)
			if param.kind == .param && param.op != .dot {
				count++
			}
		}
		return count
	}
	return none
}

// annotate_short_struct_call_arg records the aggregate type of a trailing
// `field: value` call argument on its first field. The flat call shape keeps the
// fields as separate children for contextual struct parameters; a bare generic
// parameter still needs the single anonymous aggregate type that V assigns to
// the short struct literal.
fn (mut p Parser) annotate_short_struct_call_arg(mark int) {
	mut first_field := -1
	mut field_names := []string{}
	mut field_types := []u32{}
	mut field_positions := []token.Pos{}
	for i in mark + 1 .. p.pending_children.len {
		field := p.a.node(p.pending_children[i])
		if field.kind != .field_init {
			if first_field >= 0 {
				return
			}
			continue
		}
		if first_field < 0 {
			first_field = i
		}
		if field.value.len == 0 || field.value in field_names || field.children_count != 1 {
			return
		}
		value_id := p.a.child(field, 0)
		field_type := p.anonymous_struct_literal_field_type(value_id) or { return }
		field_names << field.value
		field_types << field_type
		field_positions << field.pos
	}
	if first_field < 0 {
		return
	}
	aggregate := p.register_anonymous_struct_type(field_names, field_types, field_positions, false) or {
		return
	}
	p.a.nodes[int(p.pending_children[first_field])].typ = aggregate
}

fn (mut p Parser) lambda_expr_no_args() flat.NodeId {
	op_start := p.span_start()
	p.next()
	lambda_body := p.lambda_body_expr()
	lstart := p.add_child(lambda_body)
	return p.a.add_node(flat.Node{
		kind:           .lambda_expr
		children_start: lstart
		children_count: 1
		pos:            p.span_to(op_start)
	})
}

fn (mut p Parser) pipe_lambda_expr() flat.NodeId {
	op_start := p.span_start()
	p.next()
	mut lambda_params := []flat.NodeId{}
	if p.tok != .pipe && p.tok != .eof {
		lambda_params << p.lambda_param_ident()
		for p.tok == .comma {
			p.next()
			lambda_params << p.lambda_param_ident()
		}
	}
	p.check(.pipe)
	p.begin_comptime_value_scope()
	p.begin_local_binding_scope()
	for param_id in lambda_params {
		name := p.a.nodes[int(param_id)].value
		p.declare_local_binding(name)
		p.forget_comptime_local_value(name)
		p.active_lambda_param_counts[name] = (p.active_lambda_param_counts[name] or { 0 }) + 1
	}
	lambda_body := p.lambda_body_expr()
	for param_id in lambda_params {
		name := p.a.nodes[int(param_id)].value
		count := p.active_lambda_param_counts[name] or { 0 }
		if count <= 1 {
			p.active_lambda_param_counts.delete(name)
		} else {
			p.active_lambda_param_counts[name] = count - 1
		}
	}
	p.end_local_binding_scope()
	p.end_comptime_value_scope()
	mut ids := lambda_params.clone()
	ids << lambda_body
	lstart := p.add_children(ids)
	return p.a.add_node(flat.Node{
		kind:           .lambda_expr
		children_start: lstart
		children_count: flat.child_count(ids.len)
		pos:            p.span_to(op_start)
	})
}

fn (mut p Parser) lambda_body_expr() flat.NodeId {
	outer_defer_depth := p.defer_depth
	outer_defer_result_allowed := p.defer_result_allowed
	outer_nested_block_depth := p.nested_block_depth
	p.defer_depth = 0
	p.defer_result_allowed = false
	p.nested_block_depth = 0
	body := if p.tok == .lcbr {
		p.block_stmt()
	} else {
		p.expr(.lowest)
	}
	p.defer_depth = outer_defer_depth
	p.defer_result_allowed = outer_defer_result_allowed
	p.nested_block_depth = outer_nested_block_depth
	return body
}

fn (mut p Parser) lambda_param_ident() flat.NodeId {
	mut is_mut := false
	if p.tok == .key_mut {
		is_mut = true
		p.next()
	}
	name_pos := p.current_pos()
	name := p.expect_name()
	id := p.a.add_node(flat.Node{
		kind:  .ident
		value: name
		pos:   name_pos
	})
	if is_mut {
		p.a.set_node_is_mut(id, true)
	}
	return id
}

fn (mut p Parser) index_expr(lhs flat.NodeId) flat.NodeId {
	// `a#[..]` gated slice: clamped, non-panicking (lowers to slice_ni/substr_ni)
	gated_op := if p.lit == '#' { flat.Op.gated_index } else { flat.Op.none }
	p.check(.lsbr)
	if p.tok == .rsbr {
		lhs_node := p.a.node(lhs)
		if lhs_node.kind == .array_init && flat.source_type_shape(lhs_node.typ).has(.array_type) {
			p.discard_generic_type_array_init_warnings(lhs_node.pos)
			p.record_warning_span('use `x := []Type{}` instead of `x := []Type`', lhs_node.pos.offset, p.tok_pos)
		}
		p.record_diagnostic('invalid expression: unexpected token `]`', p.tok_pos)
		p.next()
		for p.tok == .lsbr && p.peek() == .rsbr {
			p.next()
			p.next()
		}
		istart := p.add_children2(lhs, flat.empty_node)
		return p.add_node_from(flat.Node{
			kind:           .index
			op:             gated_op
			children_start: istart
			children_count: 2
		}, lhs)
	}
	first := p.index_part_expr()
	lhs_node := p.a.node(lhs)
	first_node := p.a.node(first)
	if p.tok == .comma && lhs_node.kind == .ident && type_name_can_init(lhs_node.value)
		&& first_node.kind == .ident
		&& !generic_struct_init_suffix_arg_can_be_type(first_node.value_text()) {
		p.record_diagnostic('unexpected token `,`, expecting `]`', p.tok_pos)
		for p.tok != .rsbr && p.tok != .eof {
			p.next()
		}
		p.check(.rsbr)
		istart := p.add_children2(lhs, first)
		return p.add_node_from(flat.Node{
			kind:           .index
			op:             gated_op
			children_start: istart
			children_count: 2
		}, lhs)
	}
	if p.tok == .rsbr {
		p.next()
		if p.a.nodes[int(first)].kind == .range {
			return p.index_range_expr(lhs, first, gated_op)
		}
		type_arg := if p.tok == .lpar { p.generic_call_type_arg_id(first) } else { first }
		istart := p.add_children2(lhs, type_arg)
		return p.add_node_from(flat.Node{
			kind:           .index
			op:             gated_op
			children_start: istart
			children_count: 2
		}, lhs)
	}
	mut ids := []flat.NodeId{}
	ids << lhs
	ids << first
	for p.tok == .comma {
		p.next()
		if p.tok == .rsbr || p.tok == .eof {
			break
		}
		ids << p.index_part_expr()
	}
	p.check(.rsbr)
	if p.tok == .lpar {
		for i in 1 .. ids.len {
			if p.a.nodes[int(ids[i])].kind != .range {
				ids[i] = p.generic_call_type_arg_id(ids[i])
			}
		}
	}
	istart := p.add_children(ids)
	return p.add_node_from(flat.Node{
		kind:           .index
		op:             gated_op
		children_start: istart
		children_count: flat.child_count(ids.len)
	}, lhs)
}

fn (mut p Parser) index_part_expr() flat.NodeId {
	if p.tok == .lifetime {
		start := p.span_start()
		name := p.lit
		p.next()
		return p.add_node(flat.Node{
			kind:         .ident
			source_value: flat.source_type_id(name)
			pos:          p.span_to(start)
		})
	}
	// A generic call is initially parsed through the same bracket path as an index.
	// Preserve type-only heads as a single type expression so `f[fn (int) int]()`
	// does not turn the function signature into a body-less anonymous function.
	is_type_only_head := p.tok in [.question, .not, .amp, .and, .key_fn, .key_shared, .key_atomic]
	shared_starts_type := p.tok != .key_shared || !p.shared_token_is_identifier(false)
	reference_starts_type := p.tok !in [.not, .amp, .and] || p.isreftype_prefix_arg_starts_type()
	if is_type_only_head && shared_starts_type && reference_starts_type {
		start := p.span_start()
		type_name := p.parse_type_name()
		return p.add_node(flat.Node{
			kind:         .ident
			source_value: type_name
			typ:          type_name
			pos:          p.span_to(start)
		})
	}
	if p.tok == .dotdot {
		// open-low range (`..high` / `..`): `low` is synthetic and has no span,
		// so anchor the range at the `..` token to cover `..2` / `..`.
		dotdot_start := p.span_start()
		p.next()
		low := p.a.add(flat.NodeKind.empty)
		high := if p.tok != .comma && p.tok != .rsbr && p.tok != .eof {
			p.expr(.lowest)
		} else {
			flat.empty_node
		}
		return p.make_index_range_part(low, high, dotdot_start)
	}
	mut low := p.expr(.logical_or)
	// An option/result handler before the closing bracket belongs to the index
	// expression (`a[f() or { 0 }]`), not to the completed `a[f()]` node. Resume
	// only for `or`; parsing the whole part at `.lowest` would consume `..` and
	// prevent the slice-specific representation below.
	if p.tok == .key_or {
		low = p.expr_with_lhs(low, .lowest)
	}
	if p.tok == .dotdot {
		low_start := p.node_start(low)
		start := if low_start >= 0 { low_start } else { p.span_start() }
		p.next()
		high := if p.tok != .comma && p.tok != .rsbr && p.tok != .eof {
			p.expr(.lowest)
		} else {
			flat.empty_node
		}
		return p.make_index_range_part(low, high, start)
	}
	return low
}

// make_index_range_part builds the `.range` node for a slice bound. `start` is
// the offset the range should span from: the low bound's start for `low..high`,
// or the `..` token for an open-low range whose `low` is synthetic.
fn (mut p Parser) make_index_range_part(low flat.NodeId, high flat.NodeId, start int) flat.NodeId {
	mut ids := []flat.NodeId{}
	ids << low
	if int(high) >= 0 {
		ids << high
	}
	cstart := p.add_children(ids)
	return p.a.add_node(flat.Node{
		kind:           .range
		children_start: cstart
		children_count: flat.child_count(ids.len)
		pos:            p.span_to(start)
	})
}

fn (mut p Parser) index_range_expr(lhs flat.NodeId, range_id flat.NodeId, gated_op flat.Op) flat.NodeId {
	range_node := p.a.nodes[int(range_id)]
	mut ids := []flat.NodeId{}
	ids << lhs
	if range_node.children_count > 0 {
		ids << p.a.child(&range_node, 0)
	}
	if range_node.children_count > 1 {
		ids << p.a.child(&range_node, 1)
	}
	istart := p.add_children(ids)
	return p.add_node_from(flat.Node{
		kind:           .index
		op:             gated_op
		value:          'range'
		children_start: istart
		children_count: flat.child_count(ids.len)
	}, lhs)
}

fn (mut p Parser) generic_call_type_arg_id(id flat.NodeId) flat.NodeId {
	node := p.a.node(id)
	p.discard_generic_type_array_init_warnings(node.pos)
	if p.prefs.is_fmt {
		if node.pos.is_valid() && node.pos.end <= p.s.src.len {
			source := p.s.src[node.pos.offset..node.pos.end].trim_space()
			if source.len > 0 {
				return p.add_node(flat.Node{
					kind:         .ident
					source_value: flat.source_type_id(source)
					typ:          flat.source_type_id(source)
					pos:          node.pos
				})
			}
		}
	}
	canonical_id := if node.kind in [.index, .prefix] {
		p.canonical_generic_type_arg(id)
	} else {
		id
	}
	name_id := p.type_expr_name(canonical_id)
	resolved_id := p.resolve_local_type_id(name_id)
	resolved := p.canonical_integer_type_id(resolved_id, node.pos.offset, node.pos.end)
	if name_id == 0 || (resolved == name_id && canonical_id == id) {
		if node.kind == .ident && is_builtin_type_id(name_id) && !p.is_local_binding(flat.source_type_name(name_id)) {
			p.a.nodes[int(id)].set_source_value_id(node.source_value_id())
		}
		return canonical_id
	}
	return p.add_node(flat.Node{
		kind:         .ident
		source_value: resolved
	})
}

fn (mut p Parser) discard_generic_type_array_init_warnings(pos token.Pos) {
	if !pos.is_valid() {
		return
	}
	p.diagnostics = p.diagnostics.filter(!(it.severity == 'warning:' && it.pos.id == pos.id
		&& it.pos.offset >= pos.offset && it.pos.end <= pos.end
		&& (it.message.starts_with('use `x := []Type{}`')
			|| it.message.starts_with('use e.g. `x := [1]Type{}`'))))
}

fn (p &Parser) generic_struct_init_type_name(id flat.NodeId) ?u32 {
	if !p.generic_type_target_has_static_path(id) {
		return none
	}
	type_name_id := p.resolve_local_type_id(p.type_expr_name(id))
	if !generic_type_name_can_init_id(type_name_id) {
		if p.index_expr_is_lifetime_erased_type_name(id) && type_name_can_init_id(type_name_id) {
			return type_name_id
		}
		return none
	}
	return type_name_id
}

// generic_type_target_has_static_path distinguishes `Type[T]` from a generic
// call on a runtime receiver. The latter can otherwise look like a type after
// type_expr_name reconstructs `Type[T]{}.method[U]` through its selectors.
fn (p &Parser) generic_type_target_has_static_path(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	target := p.a.nodes[int(id)]
	if target.kind != .index || target.children_count < 2 || target.value == 'range' {
		return false
	}
	mut path_id := p.a.child(&target, 0)
	for _ in 0 .. 64 {
		if int(path_id) < 0 {
			return false
		}
		path := p.a.nodes[int(path_id)]
		match path.kind {
			.ident {
				return true
			}
			.selector {
				if path.children_count != 1 {
					return false
				}
				path_id = p.a.child(&path, 0)
			}
			else {
				return false
			}
		}
	}
	return false
}

fn (p &Parser) index_expr_is_lifetime_erased_type_name(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := p.a.nodes[int(id)]
	if node.kind != .index || node.children_count < 2 || node.value == 'range' {
		return false
	}
	mut saw_lifetime_arg := false
	for i in 1 .. node.children_count {
		child := p.a.child(&node, i)
		if p.type_expr_is_lifetime_arg(child) {
			saw_lifetime_arg = true
			continue
		}
		if p.type_expr_name(child) != 0 {
			return false
		}
	}
	return saw_lifetime_arg
}

fn (p &Parser) type_expr_is_lifetime_arg(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := p.a.nodes[int(id)]
	return node.kind == .ident && is_named_lifetime_spelling(node.value_text())
}

fn (p &Parser) type_expr_name(id flat.NodeId) u32 {
	if int(id) >= 0 && int(id) < p.a.nodes.len {
		node := p.a.nodes[int(id)]
		if node.kind in [.ident, .struct_init] {
			return node.source_value_id()
		}
	}
	return flat.source_type_id(p.type_expr_name_bytes(id))
}

fn generic_type_name_can_init_id(type_name u32) bool {
	return flat.source_type_shape(type_name).has(.bracketed)
		&& type_name_can_init_id(flat.source_type_syntax(type_name).generic_base())
}

fn type_name_can_init(type_name string) bool {
	return type_name_can_init_id(flat.source_type_id(type_name))
}

fn type_name_can_init_id(type_name u32) bool {
	base := if flat.source_type_shape(type_name).has(.bracketed) {
		flat.source_type_syntax(type_name).generic_base()
	} else {
		type_name
	}
	short := if flat.source_type_shape(base).has(.dotted) {
		flat.source_type_syntax(base).unqualified()
	} else {
		base
	}
	return flat.source_type_syntax(short).first_capital()
}

// struct_init_name_start returns the source offset where the type expression in front of the
// `{` of a struct initializer begins. The resolved `name` is not always spelled the way the
// source spells it (a type declared inside a function gets a qualified name), so subtracting
// its length can reach back past the type and give the node a span that starts in the middle
// of the preceding expression. Fall back to walking the source backwards in that case.
fn (p &Parser) struct_init_name_start(name string) int {
	lcbr := clamp_source_offset(p.tok_pos, p.s.src.len)
	// `struct {` separates the name from its brace.
	mut name_end := lcbr
	for name_end > 0 && p.s.src[name_end - 1] in [` `, `\t`] {
		name_end--
	}
	guess := name_end - name.len
	if guess >= 0 && p.s.src[guess..name_end] == name {
		return guess
	}
	mut start := name_end
	for start > 0 {
		c := p.s.src[start - 1]
		if c == `]` {
			mut depth := 0
			mut i := start - 1
			for i >= 0 {
				if p.s.src[i] == `]` {
					depth++
				} else if p.s.src[i] == `[` {
					depth--
					if depth == 0 {
						break
					}
				}
				i--
			}
			if i < 0 {
				break
			}
			start = i
			continue
		}
		if !(c.is_letter() || c.is_digit() || c == `_` || c == `.`) {
			break
		}
		start--
	}
	if start == name_end {
		return int_max(0, guess)
	}
	return start
}

fn (mut p Parser) struct_init(name_id u32) flat.NodeId {
	name := flat.source_type_name(name_id)
	init_start := p.struct_init_name_start(name)
	mut type_end := p.tok_pos
	for type_end > init_start && p.s.src[type_end - 1] in [` `, `\t`] {
		type_end--
	}
	struct_type_span := token.new_span(p.cur_file_id, init_start, type_end)
	p.check(.lcbr)
	mark := p.pending_children.len
	defer {
		p.pending_children.trim(mark)
	}
	// assoc syntax: Type{...base, field: val}
	if p.tok == .ellipsis {
		p.next()
		base_expr := p.expr(.lowest)
		if p.tok == .comma || p.tok == .semicolon {
			p.next()
		}
		p.pending_children << base_expr
		for p.tok != .rcbr && p.tok != .eof {
			if p.tok == .comma {
				p.next()
			}
			fname_pos := p.current_pos()
			fname := p.expect_name_or_keyword()
			p.check(.colon)
			p.in_struct_init_value++
			val := p.expr(.lowest)
			p.in_struct_init_value--
			vstart := p.add_child(val)
			p.pending_children << p.add_node(flat.Node{
				kind:           .field_init
				value:          fname
				children_start: vstart
				children_count: 1
				// Editor queries need the key token; preserve ordinary diagnostic spans.
				pos:            if p.prefs.is_fmt { fname_pos } else { p.current_pos() }
			})
			if p.tok == .semicolon {
				p.next()
			}
		}
		p.check(.rcbr)

		start := p.copy_pending_children(mark)
		assoc_id := p.add_node(flat.Node{
			kind:           .assoc
			source_value:   name_id
			children_start: start
			children_count: flat.child_count(p.pending_children.len - mark)
			pos:            p.span_to(init_start)
		})
		p.record_type_span_pos(assoc_id, struct_type_span)
		return assoc_id
	}
	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		if p.tok in [.rsbr, .rpar] {
			// A closer of an enclosing expression cannot start a field. Without
			// this the empty positional value was silently dropped and the
			// misplaced token was never reported.
			p.record_diagnostic_span('invalid expression: unexpected token `${p.tok.str()}`',
				p.tok_pos, p.tok_end)
			p.next()
			continue
		}
		if p.tok == .ellipsis {
			p.record_diagnostic_span('unexpected token `...`, expecting name', p.tok_pos,
				p.tok_end)
		}
		// named field: name: expr
		if (p.tok == .name || p.tok.is_keyword()) && p.peek() == .colon {
			fname_pos := p.current_pos()
			fname := p.expect_name_or_keyword()
			p.check(.colon)
			p.in_struct_init_value++
			val := p.expr(.lowest)
			p.in_struct_init_value--
			vstart := p.add_child(val)
			p.pending_children << p.add_node(flat.Node{
				kind:           .field_init
				value:          fname
				children_start: vstart
				children_count: 1
				pos:            if p.prefs.is_fmt { fname_pos } else { p.current_pos() }
			})
		} else {
			// positional value (unnamed)
			val := p.expr(.lowest)
			if p.tok == .colon {
				p.record_diagnostic_span('invalid expression: unexpected token `:`', p.tok_pos,
					p.tok_end)
				p.next()
				_ = p.expr(.lowest)
			}
			vstart := p.add_child(val)
			p.pending_children << p.add_node(flat.Node{
				kind:           .field_init
				children_start: vstart
				children_count: 1
			})
		}
		if p.tok == .comma {
			p.next()
		}
		if p.tok == .semicolon {
			p.next()
		}
	}
	p.check(.rcbr)

	start := p.copy_pending_children(mark)
	init_id := p.add_node(flat.Node{
		kind:           .struct_init
		source_value:   name_id
		children_start: start
		children_count: flat.child_count(p.pending_children.len - mark)
		pos:            p.span_to(init_start)
	})
	p.record_type_span_pos(init_id, struct_type_span)
	return init_id
}

fn (mut p Parser) string_literal() flat.NodeId {
	start_pos := p.current_pos()
	mut q := u8(`'`)
	lit := p.lit
	if lit.len > 0 {
		if lit.len > 2 && lit.starts_with('js') {
			q = lit[2]
		} else if lit[0] == `r` && lit.len > 1 {
			q = p.lit[1]
		} else if lit[0] == `'` || lit[0] == `"` {
			q = lit[0]
		}
	}
	p.next()
	if p.tok != .str_dollar {
		if p.tok == .string && !p.is_translated && !p.prefs.is_fmt {
			first_adjacent_pos := p.tok_pos
			mut last_adjacent_end := p.tok_end
			for p.tok == .string {
				last_adjacent_end = p.tok_end
				p.next()
			}
			p.record_diagnostic_span("adjacent string literals are not concatenated, use `+` to join strings, e.g. 'a' + 'b'", first_adjacent_pos, last_adjacent_end)
		}
		val := strip_quotes(lit)
		return p.add_node(flat.Node{
			kind:  .string_literal
			value: val
			flags: string_literal_flags(val)
			typ:   (if lit.len > 2 && lit.starts_with('js') {
				flat.source_type_id('js:${lit[2].ascii_str()}')
			} else if lit.len > 1 && lit[0] == `r` {
				flat.source_type_id('raw:${lit[1].ascii_str()}')
			} else {
				u32(0)
			})
			pos:   start_pos
		})
	}
	// string interpolation
	val := strip_interp_start_quotes(lit)
	id := p.string_interp(val, q, start_pos, string_literal_flags(val))
	if lit.len > 2 && lit.starts_with('js') {
		p.a.nodes[int(id)].set_type_text('js:${lit[2].ascii_str()}')
	}
	return id
}

// string_interp supports string interp handling for Parser.
fn (mut p Parser) string_interp(first_part string, quote u8, start_pos token.Pos, first_part_flags u8) flat.NodeId {
	mark := p.pending_children.len
	defer {
		p.pending_children.trim(mark)
	}
	if first_part.len > 0 {
		p.pending_children << p.add_node(flat.Node{
			kind:  .string_literal
			value: first_part
			flags: first_part_flags
		})
	}
	mut recovered_missing_rcbr := false
	for p.tok == .str_dollar {
		p.next() // skip $
		p.check(.lcbr) // skip {
		expr_id := p.expr(.lowest)
		if p.tok == .string && p.s.in_str_inter {
			p.record_diagnostic('expected `}` to close string interpolation', p.tok_pos)
			p.pending_children << expr_id
			relative_line_end := p.s.src[p.tok_pos..].index_u8(`\n`)
			line_end := if relative_line_end >= 0 {
				relative_line_end
			} else {
				p.s.src.len - p.tok_pos
			}
			p.s.offset = p.tok_pos + line_end
			p.s.in_str_incomplete = false
			p.s.in_str_inter = false
			p.s.in_str_inter_format = false
			p.s.str_inter_cbr_depth = 0
			p.s.str_parent_quotes.clear()
			p.s.str_parent_depths.clear()
			p.has_peek = false
			p.next()
			recovered_missing_rcbr = true
			break
		}
		mut part_id := expr_id
		// format spec: :fmt
		if p.tok == .colon {
			old_format := p.s.in_str_inter_format
			p.s.in_str_inter_format = true
			p.next()
			format_start := p.span_start()
			mut fmt := ''
			for p.tok != .rcbr && p.tok != .eof {
				fmt += if p.lit.len > 0 { p.lit } else { p.tok.str() }
				p.next()
			}
			p.s.in_str_inter_format = old_format
			if fmt.len > 0 {
				start := p.add_child(expr_id)
				part_id = p.add_node(flat.Node{
					kind:           .directive
					value:          'string_interp_format'
					typ:            flat.source_type_id(fmt)
					children_start: start
					children_count: 1
					pos:            p.span_to(format_start)
				})
			}
		}
		p.pending_children << part_id
		p.check(.rcbr) // skip }
		if p.tok == .string {
			part_lit := p.lit
			part := strip_interp_quotes(part_lit, quote)
			p.next()
			if part.len > 0 {
				p.pending_children << p.add_node(flat.Node{
					kind:  .string_literal
					value: part
					flags: string_literal_flags(part)
				})
			}
			// check for more interpolation after this string part
		}
	}

	if !recovered_missing_rcbr && p.tok == .string && !p.is_translated && !p.prefs.is_fmt {
		first_adjacent_pos := p.tok_pos
		mut last_adjacent_end := p.tok_end
		for p.tok == .string {
			last_adjacent_end = p.tok_end
			p.next()
		}
		p.record_diagnostic_span("adjacent string literals are not concatenated, use `+` to join strings, e.g. 'a' + 'b'", first_adjacent_pos, last_adjacent_end)
	}

	start := p.copy_pending_children(mark)
	return p.add_node(flat.Node{
		kind:           .string_interp
		pos:            token.new_span(start_pos.id, start_pos.offset, p.prev_tok_end)
		children_start: start
		children_count: flat.child_count(p.pending_children.len - mark)
	})
}

// array_literal supports array literal handling for Parser.
fn (mut p Parser) array_literal() flat.NodeId {
	// Inside `[...]` a `{` cannot be the for-loop body, so struct inits stay
	// unambiguous even when this literal is a for-in container expression.
	was_in_for_container := p.in_for_container
	p.in_for_container = false
	defer {
		p.in_for_container = was_in_for_container
	}
	bracket_start := p.span_start() // start offset of the opening '['
	p.next() // skip '['
	p.in_array_literal++
	defer {
		p.in_array_literal--
	}
	// inferred-size fixed array literal: [..]u32[0x1, 0x2, ...]
	if p.tok == .dotdot && p.peek() == .rsbr {
		p.next()
		p.next()
		mut dimensions := 1
		for p.tok == .lsbr && p.peek() == .dotdot {
			p.next()
			p.next()
			p.check(.rsbr)
			dimensions++
		}
		if p.tok == .not && !p.prefs.is_fmt {
			p.record_diagnostic_span('fixed arrays do not support storing Result values',
				p.tok_pos, p.tok_end)
		}
		elem_type := p.parse_fixed_array_literal_type_name()
		lit, _ := p.inferred_fixed_array_literal_values(flat.source_type_id(elem_type), dimensions, bracket_start)
		return lit
	}
	// empty array or fixed array type: []Type{} or [N]Type{}
	if p.tok == .rsbr {
		p.next()
		if !p.can_start_type_name() || p.amp_after_array_brackets_is_infix() {
			return p.a.add_node(flat.Node{
				kind: .array_literal
				pos:  p.span_to(bracket_start)
			})
		}
		was_inside_array_init_type_expr := p.inside_array_init_type_expr
		p.inside_array_init_type_expr = true
		if p.tok == .not && !p.prefs.is_fmt {
			p.record_diagnostic_span('arrays do not support storing Result values', p.tok_pos,
				p.tok_end)
		}
		elem_type := p.parse_type_name()
		p.inside_array_init_type_expr = was_inside_array_init_type_expr
		if p.tok == .lpar {
			p.next()
			inner := p.cast_value_expr()
			p.check(.rpar)
			cstart := p.add_child(inner)
			return p.add_node(flat.Node{
				kind:           .cast_expr
				source_value:   flat.source_type_composition_one(.array, elem_type)
				children_start: cstart
				children_count: 1
				pos:            p.span_to(bracket_start)
			})
		}
		// array init: []Type{len: n, cap: c, init: v}
		if elem_type != 0 && p.tok == .lcbr {
			type_span := token.new_span(p.cur_file_id, bracket_start, p.prev_tok_end)
			init_id := p.array_init_after_element_type(elem_type, bracket_start)
			p.record_type_span_pos(init_id, type_span)
			return init_id
		}
		if !p.prefs.is_fmt {
			p.record_warning_span('use `x := []Type{}` instead of `x := []Type`', bracket_start,
				p.prev_tok_end)
		}
		type_span := token.new_span(p.cur_file_id, bracket_start, p.prev_tok_end)
		init_id := p.add_node(flat.Node{
			kind:         .array_init
			source_value: elem_type
			typ:          (if flat.source_type_syntax(elem_type).typeof_prefix() {
				u32(0)
			} else {
				flat.source_type_composition_one(.array, elem_type)
			})
			pos:          p.span_to(bracket_start)
		})
		p.record_type_span_pos(init_id, type_span)
		return init_id
	}
	// array literal: [1, 2, 3]
	// or fixed array type: [3]int
	mark := p.pending_children.len
	defer {
		p.pending_children.trim(mark)
	}
	size_start := p.tok_pos
	p.pending_children << p.array_element_expr()
	// check if it's [N]Type (fixed array type)
	if p.tok == .rsbr {
		size_end := p.tok_pos
		p.next()
		// A `!` that is detached from what follows marks a fixed array literal, it does not
		// start an element type: `x == [1]! && y`.
		if p.tok == .name || (p.tok in [.amp, .and] && !p.amp_after_array_brackets_is_infix())
			|| p.tok == .question
			|| (p.tok == .not && token_can_start_type_name(p.peek()) && p.tok_end == p.peek_pos)
			|| (p.tok == .lsbr && p.current_lbr_starts_array_type()) {
			// fixed array type: [N]Type. Use the literal node value for a plain integer
			// size, but recover the full source text for a const expression (e.g.
			// `[segs + 1]f32`) — an infix node has no `.value`, which would otherwise
			// collapse the type to a dynamic `[]f32`.
			size_str := p.fixed_array_size_text(p.pending_children[mark], size_start, size_end)
			if p.tok == .not && !p.prefs.is_fmt {
				p.record_diagnostic_span('fixed arrays do not support storing Result values',
					p.tok_pos, p.tok_end)
			}
			elem_type := p.parse_fixed_array_literal_type_name()
			fixed_type := '[${size_str}]${elem_type}'
			if p.tok == .lpar {
				p.next()
				inner := p.cast_value_expr()
				p.check(.rpar)
				cstart := p.add_child(inner)
				return p.a.add_node(flat.Node{
					kind:           .cast_expr
					source_value:   flat.source_type_id(fixed_type)
					children_start: cstart
					children_count: 1
					pos:            p.span_to(bracket_start)
				})
			}
			if p.tok == .lsbr {
				return p.fixed_array_value_literal(flat.source_type_id(fixed_type), bracket_start)
			}
			if p.tok == .lcbr {
				type_span := token.new_span(p.cur_file_id, bracket_start, p.prev_tok_end)
				if packed := p.packed_array_init(size_str, elem_type, bracket_start) {
					p.record_type_span_pos(packed, type_span)
					return packed
				}
				init_id := p.fixed_array_init_after_type(flat.source_type_id(fixed_type), bracket_start)
				p.record_type_span_pos(init_id, type_span)
				return init_id
			}
			if !p.prefs.is_fmt {
				p.record_warning_span('use e.g. `x := [1]Type{}` instead of `x := [1]Type`',
					bracket_start, p.prev_tok_end)
			}
			type_span := token.new_span(p.cur_file_id, bracket_start, p.prev_tok_end)
			init_id := p.add_node(flat.Node{
				kind:         .array_init
				source_value: flat.source_type_id(fixed_type)
				typ:          flat.source_type_id(fixed_type)
				pos:          p.span_to(bracket_start)
			})
			p.record_type_span_pos(init_id, type_span)
			return init_id
		}
		// single-element array: [expr]
		if p.tok == .not {
			// The literal spans up to `]`; capture it before consuming `!`, which
			// belongs to the postfix parent.
			lit_pos := p.span_to(bracket_start)
			p.next()
			start := p.add_child(p.pending_children[mark])
			lit := p.add_node(flat.Node{
				kind:           .array_literal
				children_start: start
				children_count: 1
				pos:            lit_pos
			})
			pstart := p.add_child(lit)
			return p.add_node(flat.Node{
				kind:           .postfix
				op:             .not
				children_start: pstart
				children_count: 1
				pos:            p.span_to(bracket_start)
			})
		}

		start := p.copy_pending_children(mark)
		return p.add_node(flat.Node{
			kind:           .array_literal
			children_start: start
			children_count: flat.child_count(p.pending_children.len - mark)
			pos:            p.span_to(bracket_start)
		})
	}
	// Multi-element arrays accept commas, newlines, or whitespace between
	// elements. This preserves V's comma-less literal syntax, e.g. `[1 2 3]`.
	for p.tok != .rsbr && p.tok != .eof {
		if p.tok == .comma {
			p.next()
		}
		// Newlines/blank lines between elements are just whitespace.
		for p.tok == .semicolon {
			p.next()
		}
		// A second comma with no element in between is not a separator.
		if p.tok == .rsbr || p.tok == .rcbr || p.tok == .eof || p.tok == .comma {
			break
		}
		p.pending_children << p.array_element_expr()
	}
	// Keep recovery local to the literal. Diagnose a doubled comma before
	// discarding the malformed tail.
	if p.tok != .rsbr {
		unexpected := if p.lit.len > 0 { p.lit } else { p.tok.str() }
		p.record_diagnostic('unexpected token `${unexpected}`, expecting `]`', p.tok_pos)
	}
	for p.tok != .rsbr && p.tok != .eof {
		p.next()
	}
	p.check(.rsbr)
	// The literal spans up to `]`; capture it before a postfix `!` is consumed so
	// the `!` is owned by the postfix parent, not the literal.
	lit_pos := p.span_to(bracket_start)
	// check for `!` (fixed array with values)
	mut is_fixed_literal := false
	if p.tok == .not {
		p.next()
		is_fixed_literal = true
	}

	start := p.copy_pending_children(mark)
	lit := p.add_node(flat.Node{
		kind:           .array_literal
		children_start: start
		children_count: flat.child_count(p.pending_children.len - mark)
		pos:            lit_pos
	})
	if is_fixed_literal {
		pstart := p.add_child(lit)
		return p.add_node(flat.Node{
			kind:           .postfix
			op:             .not
			children_start: pstart
			children_count: 1
			pos:            p.span_to(bracket_start)
		})
	}
	return lit
}

// amp_after_array_brackets_is_infix reports whether the `&`/`&&` after the `]` of `[]` or
// `[N]` is a binary operator (`a == [] && b == []`, `x == [1] & mask`), and not the
// reference prefix of an element type (`[]&Foo{}`, `[3]&&Foo{}`). Token separators tell
// the two apart, like it does for `[1 - 2]` and `[1 -2]`.
// `&&` is the logical operator unless it is attached on both sides: after an array literal
// it is far more common than a pointer to a pointer.
// `&` is an operator only when it is detached on both sides: `[] &Foo{}` stays an array init.
fn (p &Parser) amp_after_array_brackets_is_infix() bool {
	if p.tok !in [.amp, .and] {
		return false
	}
	detached_left := p.tok_pos > p.prev_tok_end
	detached_right := (p.tok_end < p.s.src.len && p.s.src[p.tok_end] in [` `, `\t`, `\r`, `\n`])
		|| (p.tok_end + 1 < p.s.src.len && p.s.src[p.tok_end] == `/`
			&& p.s.src[p.tok_end + 1] in [`/`, `*`])
	if p.tok == .and {
		return detached_left || detached_right
	}
	return detached_left && detached_right
}

fn (mut p Parser) fixed_array_size_text(size_node flat.NodeId, size_start int, size_end int) string {
	node := p.a.nodes[int(size_node)]
	if node.kind in [.ident, .selector] && node.value.len > 0 && node.value[0].is_capital() {
		p.module_features |= association_feature
		if node.kind == .selector { p.module_features |= qualified_feature }
	}
	if node.kind in [.int_literal, .ident] && node.value_text().len > 0 {
		return node.value_text()
	}
	if node.kind == .selector && node.children_count == 1 {
		// Use the parsed name instead of source text, which can include comments.
		if base := p.fixed_array_const_name(p.a.child_node(&node, 0)) {
			return '${base}.${node.value_text()}'
		}
	}
	if node.kind == .paren && node.value_text() == '__v_comptime_d' && node.children_count > 0 {
		resolved := p.a.child_node(&node, 0)
		if resolved.kind == .int_literal && resolved.value.len > 0 {
			return resolved.value
		}
	}
	if size_start >= 0 && size_end > size_start && size_end <= p.s.src.len {
		// Comptime replacement nodes can have no span. Keep their original bound
		// so the checker can still reject unsupported comptime size quantifiers.
		end := if node.pos.end > size_start && node.pos.end <= size_end {
			node.pos.end
		} else {
			size_end
		}
		if p.prefs.is_fmt {
			return p.s.src[size_start..end].trim_space()
		}
		mut size := ''
		mut copied := size_start
		for selector in p.fixed_array_size_selectors(size_node) {
			pos := p.a.nodes[int(selector)].pos
			name := p.fixed_array_const_name(p.a.node(selector)) or { continue }
			if pos.offset < copied || pos.end > end || p.s.src[pos.offset..pos.end] == name {
				continue
			}
			size += p.s.src[copied..pos.offset] + name
			copied = pos.end
		}
		return (size + p.s.src[copied..end]).trim_space()
	}
	return node.value_text()
}

// fixed_array_size_selectors returns the names like `mod.name` in a size expression in source
// order. The later passes read the size from its text, so a spelling such as `(mod).name + 1`,
// whose parentheses are not in the tree, must have the text `mod.name + 1`.
fn (p &Parser) fixed_array_size_selectors(id flat.NodeId) []flat.NodeId {
	if int(id) < 0 {
		return []
	}
	node := p.a.node(id)
	if node.kind == .selector && p.fixed_array_const_name(node) != none {
		return [id]
	}
	mut selectors := []flat.NodeId{}
	for i in 0 .. node.children_count {
		selectors << p.fixed_array_size_selectors(p.a.child(node, i))
	}
	return selectors
}

fn (p &Parser) fixed_array_const_name(node &flat.Node) ?string {
	if node.kind == .ident {
		return node.value_text()
	}
	if node.kind == .selector && node.children_count == 1 {
		base := p.fixed_array_const_name(p.a.child_node(node, 0))?
		return '${base}.${node.value_text()}'
	}
	return none
}

fn (mut p Parser) parse_fixed_array_literal_type_name() string {
	lifetime := p.consume_lifetime_type_param()
	if lifetime.len > 0 {
		typ := p.parse_fixed_array_literal_type_name()
		return if p.prefs.is_fmt { lifetime_type_text(lifetime, typ) } else { typ }
	}
	if p.tok == .question {
		p.next()
		return '?' + p.parse_fixed_array_literal_type_name()
	}
	if p.tok == .not {
		p.next()
		return '!' + p.parse_fixed_array_literal_type_name()
	}
	if p.tok == .amp {
		p.next()
		return '&' + p.parse_fixed_array_literal_type_name()
	}
	if p.tok == .and {
		p.next()
		return '&&' + p.parse_fixed_array_literal_type_name()
	}
	if p.tok == .ellipsis {
		p.next()
		return '...' + p.parse_fixed_array_literal_type_name()
	}
	if p.tok == .lsbr {
		p.next()
		if p.tok == .rsbr {
			p.next()
			return '[]' + p.parse_fixed_array_literal_type_name()
		}
		size_start := p.tok_pos
		size_node := p.expr(.lowest)
		size_end := p.tok_pos
		p.check(.rsbr)
		size_str := p.fixed_array_size_text(size_node, size_start, size_end)
		return '[${size_str}]' + p.parse_fixed_array_literal_type_name()
	}
	if p.tok == .name {
		name_start := p.tok_pos
		name_end := p.tok_end
		mut name := p.lit
		p.next()
		if name == 'map' {
			if p.tok == .lsbr {
				key := p.parse_map_key_type()
				val := p.parse_fixed_array_literal_type_name()
				return 'map[${key}]${val}'
			}
			if !p.prefs.is_fmt {
				p.record_diagnostic_span('cannot use the map type without key and value definition',
					name_start, name_end)
			}
		}
		if name == 'chan' {
			if p.tok == .name || p.tok == .amp || p.tok == .lsbr || p.tok == .question
				|| p.tok == .not || p.tok == .key_mut {
				return 'chan ${p.parse_fixed_array_literal_type_name()}'
			}
			return 'chan'
		}
		if name == 'thread' {
			if p.tok == .name || p.tok == .amp || p.tok == .lsbr || p.tok == .question
				|| p.tok == .lpar || p.tok == .not || p.tok == .key_fn {
				return 'thread ${p.parse_fixed_array_literal_type_name()}'
			}
			return 'thread'
		}
		if p.tok == .dot {
			p.next()
			if p.tok == .name {
				if p.prefs.is_fmt || p.lit != 'typ' {
					name += '.' + p.lit
				}
				p.next()
			}
		}
		if !is_builtin_type(name) {
			name += p.parse_type_generic_suffix()
		}
		name = p.canonical_integer_type(name, name_start, name_end)
		return p.resolve_local_type_name(name)
	}
	return p.parse_type_name_bytes()
}

// fixed_array_init_after_type reads the attributes after an explicit fixed-array type.
fn (mut p Parser) fixed_array_init_after_type(fixed_type_id u32, start int) flat.NodeId {
	p.module_features |= association_feature
	if flat.source_type_name(fixed_type_id).all_before(']').contains('.') {
		p.module_features |= qualified_feature
	}
	p.next()
	init_mark := p.pending_children.len
	defer { p.pending_children.trim(init_mark) }
	mut has_positional_error := false
	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		if p.tok == .name && p.peek() == .colon {
			fname_start := p.span_start()
			fname_end := p.tok_end
			fname := p.expect_name()
			if fname == 'packed' {
				p.invalid_packed_field(fname_start, fname_end, false)
			}
			if fname in ['len', 'cap'] && !p.prefs.is_fmt {
				p.record_diagnostic_span('`len` and `cap` are invalid attributes for fixed array dimension',
					fname_start, fname_end)
			}
			p.check(.colon)
			val := p.expr(.lowest)
			vstart := p.add_child(val)
			p.pending_children << p.a.add_node(flat.Node{
				kind:           .field_init
				value:          fname
				children_start: vstart
				children_count: 1
				pos:            p.span_to(fname_start)
			})
		} else {
			element_start := p.span_start()
			p.pending_children << p.expr(.lowest)
			if !has_positional_error {
				p.record_diagnostic_span('array initializer elements must use square brackets',
					element_start, p.prev_tok_end)
				has_positional_error = true
			}
		}
		if p.tok == .comma {
			p.next()
		}
	}
	p.check(.rcbr)

	children_start := p.copy_pending_children(init_mark)
	return p.add_node(flat.Node{
		kind:           .array_init
		source_value:   fixed_type_id
		typ:            fixed_type_id
		children_start: children_start
		children_count: flat.child_count(p.pending_children.len - init_mark)
		pos:            p.span_to(start)
	})
}

// fixed_array_value_literal parses the value list of an explicit fixed-array
// value literal (`[N]T[...]`). `start` is the outer opening `[` of the `[N]T`
// prefix, so the resulting node spans the whole expression, not just the value
// list — the `[N]T` prefix has already been consumed by the caller.
fn (mut p Parser) fixed_array_value_literal(fixed_type_id u32, start int) flat.NodeId {
	prefix_end := p.tok_pos
	p.check(.lsbr)
	mut vals := []flat.NodeId{}
	for p.tok != .rsbr && p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		vals << p.array_element_expr()
		if p.tok == .comma {
			p.next()
		}
	}
	p.check(.rsbr)
	cstart := p.add_children(vals)
	id := p.a.add_node(flat.Node{
		kind:           .array_literal
		typ:            fixed_type_id
		children_start: cstart
		children_count: flat.child_count(vals.len)
		pos:            p.span_to(start)
	})
	if p.prefs.is_fmt && prefix_end > start {
		p.a.formatter_sources[int(id)] = p.s.src[start..prefix_end]
	}
	return id
}

// array_init_after_element_type parses a dynamic-array initializer (`[]T{...}`).
// `start` is the outer opening `[` of the `[]T` prefix, which the caller has
// already consumed, so the `.array_init` node spans the whole expression rather
// than just the `{...}` initializer.
fn (mut p Parser) array_init_after_element_type(elem_type_id u32, start int) flat.NodeId {
	if p.tok == .lcbr && p.peek() == .name && p.peek_lit in ['len', 'packed'] {
		if packed := p.packed_array_init('', flat.source_type_name(elem_type_id), start) {
			return packed
		}
	}
	p.check(.lcbr)
	mark := p.pending_children.len
	defer {
		p.pending_children.trim(mark)
	}
	mut has_len := false
	mut init_start := -1
	mut init_end := -1
	mut has_positional_error := false
	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		if p.tok == .name && p.peek() == .colon {
			fname_start := p.span_start()
			fname_end := p.tok_end
			fname := p.expect_name()
			if fname == 'packed' { p.invalid_packed_field(fname_start, fname_end, true) }
			if fname == 'len' {
				has_len = true
			} else if fname == 'init' {
				init_start = fname_start
				init_end = fname_end
			}
			p.check(.colon)
			val := p.expr(.lowest)
			p.pending_children << p.a.add_node(flat.Node{
				kind:           .field_init
				value:          fname
				children_start: p.add_child(val)
				children_count: 1
				pos:            p.span_to(fname_start)
			})
		} else {
			element_start := p.span_start()
			p.pending_children << p.expr(.lowest)
			if !has_positional_error {
				p.record_diagnostic_span('array initializer elements must use square brackets',
					element_start, p.prev_tok_end)
				has_positional_error = true
			}
		}
		if p.tok == .comma {
			p.next()
		}
	}
	p.check(.rcbr)
	if init_start >= 0 && !has_len && !p.prefs.is_fmt {
		p.record_diagnostic_span('cannot use `init` attribute unless `len` attribute is also provided',
			init_start, init_end)
	}
	return p.a.add_node(flat.Node{
		kind:           .array_init
		source_value:   elem_type_id
		typ:            (if flat.source_type_syntax(elem_type_id).typeof_prefix() {
			u32(0)
		} else {
			flat.source_type_composition_one(.array, elem_type_id)
		})
		children_start: p.copy_pending_children(mark)
		children_count: flat.child_count(p.pending_children.len - mark)
		pos:            p.span_to(start)
	})
}

// inferred_fixed_array_literal_values parses the value list of an inferred-size
// fixed array (`[..]T[...]`). `start` is the offset the resulting nodes should
// span from: the outer opening `[` for the top-level literal, and each row's own
// opening `[` for the recursively-parsed inner dimensions.
fn (mut p Parser) inferred_fixed_array_literal_values(base_elem_type_id u32, dimensions int, start int) (flat.NodeId, u32) {
	prefix_end := p.tok_pos
	p.check(.lsbr)
	mut vals := []flat.NodeId{}
	mut elem_type := base_elem_type_id
	mut has_ragged_rows := false
	mut has_inferred_row_type := false
	for p.tok != .rsbr && p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		if dimensions > 1 {
			if p.tok == .lsbr {
				row_start := p.span_start()
				val, nested_type := p.inferred_fixed_array_literal_values(base_elem_type_id, dimensions - 1, row_start)
				vals << val
				if vals.len == 1 {
					elem_type = nested_type
				} else if nested_type != elem_type {
					has_ragged_rows = true
				}
			} else {
				// The inner inferred dimensions can come from an expression's type,
				// e.g. `[..][..]int[row1, row2]`. Leave the literal untyped so the
				// checker derives the nested fixed-array type from the first value.
				vals << p.array_element_expr()
				has_inferred_row_type = true
			}
		} else {
			vals << p.array_element_expr()
		}
		if p.tok == .comma {
			p.next()
		}
	}
	p.check(.rsbr)
	fixed_type := if has_inferred_row_type {
		u32(0)
	} else {
		flat.source_type_fixed_array(vals.len, '', elem_type, false)
	}
	cstart := p.add_children(vals)
	lit := p.a.add_node(flat.Node{
		kind:           .array_literal
		typ:            fixed_type
		children_start: cstart
		children_count: flat.child_count(vals.len)
		pos:            p.span_to(start)
	})
	if p.prefs.is_fmt && prefix_end > start {
		p.a.formatter_sources[int(lit)] = p.s.src[start..prefix_end]
	}
	pstart := p.add_child(lit)
	return p.a.add_node(flat.Node{
		kind:           .postfix
		op:             .not
		value:          if has_ragged_rows { 'ragged_inferred_fixed_array' } else { '' }
		typ:            fixed_type
		children_start: pstart
		children_count: 1
		pos:            p.span_to(start)
	}), fixed_type
}

// fn_literal supports fn literal handling for Parser.
fn (mut p Parser) fn_literal() flat.NodeId {
	fn_start := p.tok_pos
	p.next() // skip 'fn'
	// capture list: fn [a, b] (params) ret { }
	mut capture_ids := []flat.NodeId{}
	if p.tok == .lsbr {
		p.next()
		for p.tok != .rsbr && p.tok != .eof {
			mut is_mut_capture := false
			mut capture_modifier := ''
			if p.tok == .key_mut {
				is_mut_capture = true
				p.next()
			}
			if (p.tok == .key_shared && !p.shared_token_is_identifier(true)) || p.tok == .key_atomic {
				capture_modifier = p.lit
				p.next()
			}
			capture_pos := p.current_pos()
			capture_name := p.expect_name()
			capture_id := p.a.add_node(flat.Node{
				kind:  .ident
				value: capture_name
				pos:   capture_pos
			})
			if is_mut_capture {
				p.a.set_node_is_mut(capture_id, true)
			}
			if capture_modifier.len > 0 {
				p.a.nodes[int(capture_id)].set_type_text(capture_modifier)
			}
			capture_ids << capture_id
			if p.tok == .comma {
				p.next()
			}
		}
		p.check(.rsbr)
	}
	mut generic_params := []string{}
	if capture_ids.len > 0 && p.tok == .lpar {
		mut first_list_is_generic := true
		for capture_id in capture_ids {
			capture := p.a.nodes[int(capture_id)]
			if capture.is_mut || capture.typ != 0 || capture.value.len == 0
				|| capture.value[0] < `A` || capture.value[0] > `Z` {
				first_list_is_generic = false
				break
			}
		}
		if first_list_is_generic {
			for capture_id in capture_ids {
				generic_params << p.a.nodes[int(capture_id)].value
			}
			capture_ids = []flat.NodeId{}
		}
	} else if capture_ids.len > 0 && p.tok == .lsbr {
		generic_params = p.parse_generic_param_names()
	}
	for capture_id in capture_ids {
		capture := p.a.node(capture_id)
		if !p.prefs.is_fmt && capture.value.len > 0 && !p.global_names[capture.value]
			&& !p.is_local_binding(capture.value) {
			p.record_diagnostic_span('undefined ident: `${capture.value}`', capture.pos.offset,
				capture.pos.end)
		}
	}
	// params
	p.check(.lpar)
	mut param_ids := []flat.NodeId{}
	for p.tok != .rpar && p.tok != .eof {
		if p.prefs.is_fmt && p.tok == .semicolon {
			p.next()
			continue
		}
		start_offset := p.s.offset
		parsed_params := p.parse_param_group(false)
		if parsed_params.len == 1 {
			param_id := parsed_params[0]
			param := p.a.nodes[int(param_id)]
			if param.value.len > 0 && param.typ == 0 {
				p.a.nodes[int(param_id)].set_type_text(param.value)
				p.a.nodes[int(param_id)].value = ''
			}
		}
		param_ids << parsed_params
		if p.s.offset == start_offset && p.tok != .rpar && p.tok != .eof {
			p.next()
		}
	}
	param_list_end := p.tok_pos
	mut capture_names := map[string]bool{}
	for capture_id in capture_ids {
		capture := p.a.node(capture_id)
		if !p.prefs.is_fmt && capture.value in capture_names {
			message := if capture_names[capture.value] != capture.is_mut {
				'cannot capture `${capture.value}` as both mutable and immutable'
			} else {
				'duplicate capture variable `${capture.value}`'
			}
			p.record_diagnostic_span(message, capture.pos.offset, capture.pos.end)
		}
		capture_names[capture.value] = capture.is_mut
	}
	for param_id in param_ids {
		param := p.a.node(param_id)
		if !p.prefs.is_fmt && param.kind == .param && param.value in capture_names {
			p.record_diagnostic_span('the parameter name `${param.value}` conflicts with the captured value name',
				param.pos.offset, param.pos.offset + param.value.len)
		}
	}
	p.check(.rpar)
	// return type
	mut ret_type := flat.source_type_void
	ret_type_start := p.tok_pos
	mut ret_type_span := token.Pos{}
	if p.tok != .lcbr && p.tok != .semicolon && p.tok != .eof {
		if p.tok == .name || p.tok == .amp || p.tok == .question || p.tok == .not || p.tok == .lsbr
			|| p.tok == .lpar || p.tok == .key_fn || p.tok == .key_typeof {
			ret_type = p.parse_type_name()
			ret_type_span = p.last_type_span
			p.record_inline_sum_return_type_diagnostic(flat.source_type_name(ret_type), ret_type_start)
		} else {
			description := if p.tok == .string {
				'string `${p.lit.trim('"')}`'
			} else {
				'`${p.tok.str()}`'
			}
			p.record_diagnostic_span('expected return type, not ${description} for anonymous function',
				p.tok_pos, p.tok_end)
		}
	}
	// body
	mut body_ids := []flat.NodeId{}
	if p.tok == .semicolon && p.peek() == .lcbr {
		p.next()
	}
	has_body := p.tok == .lcbr
	if has_body {
		prev_fn_offset := p.cur_fn_offset
		outer_defer_depth := p.defer_depth
		outer_defer_result_allowed := p.defer_result_allowed
		outer_nested_block_depth := p.nested_block_depth
		outer_active_lambda_param_counts := p.active_lambda_param_counts.clone()
		outer_local_binding_counts := p.local_binding_counts
		// Skipped compile-time bodies in this literal belong to its node, not to
		// the enclosing named function or literal.
		p.cur_fn_offset = fn_start
		p.defer_depth = 0
		p.defer_result_allowed = false
		p.nested_block_depth = 0
		p.active_lambda_param_counts.clear()
		// Only parameters and explicit captures enter an anonymous function's local scope.
		// Uncaptured enclosing locals must not shadow names declared in its body.
		p.local_binding_counts = map[string]int{}
		body_start := p.tok_pos
		p.push_local_type_scope(p.fn_literal_local_type_scope(fn_start))
		p.begin_comptime_value_scope()
		p.begin_local_binding_scope()
		for pid in param_ids {
			pnode := p.a.nodes[int(pid)]
			if pnode.kind == .param {
				p.declare_local_binding(pnode.value)
				p.forget_comptime_local_value(pnode.value)
			}
		}
		// The explicit `[captures]` are in scope in the closure body just like parameters,
		// so register them too: a template subexpression that calls a captured function
		// (e.g. `@{render(row)}` inside `fn [render] (...) {}`) must treat that callee as a
		// local binding and capture it in the nested template IIFE.
		for cid in capture_ids {
			p.declare_local_binding_node(cid)
		}
		p.check(.lcbr)
		p.predeclare_local_type_names_in_block(body_start)
		for p.tok != .rcbr && p.tok != .eof {
			id := p.stmt()
			// Lower `$tmpl()` / `$veb.html()` inside an anon fn body too, so a
			// `return $tmpl(...)` in a closure renders like it does in a named fn.
			if expansion := p.expand_veb_template_stmt(id) {
				body_ids << expansion
				continue
			}
			if int(id) >= 0 {
				body_ids << id
			}
		}
		p.check(.rcbr)
		p.end_local_binding_scope()
		p.local_binding_counts = outer_local_binding_counts
		p.end_comptime_value_scope()
		p.pop_local_type_scope()
		p.cur_fn_offset = prev_fn_offset
		p.defer_depth = outer_defer_depth
		p.defer_result_allowed = outer_defer_result_allowed
		p.nested_block_depth = outer_nested_block_depth
		p.active_lambda_param_counts = outer_active_lambda_param_counts
	}
	mut all_ids := []flat.NodeId{cap: capture_ids.len + param_ids.len + body_ids.len}
	for id in capture_ids {
		all_ids << id
	}
	for id in param_ids {
		all_ids << id
	}
	for id in body_ids {
		all_ids << id
	}
	start := p.add_children(all_ids)
	id := p.add_node(flat.Node{
		kind:           .fn_literal
		value:          if has_body { '' } else { 'missing_body' }
		typ:            ret_type
		children_start: start
		children_count: flat.child_count(all_ids.len)
		pos:            p.span_to(fn_start)
	})
	p.a.nodes[int(id)].payload = flat.node_payload(generic_params)
	p.record_formatter_param_list_end(id, param_list_end)
	p.record_type_span_pos(id, ret_type_span)
	return id
}

// lock_expr supports lock expr handling for Parser.
fn (mut p Parser) lock_expr() flat.NodeId {
	lock_start := p.span_start()
	is_rlock := p.tok == .key_rlock
	p.next() // skip 'lock' or 'rlock'
	if p.tok == .decl_assign || token_is_assignment(p.tok) {
		p.record_diagnostic_span('unexpected token `${p.tok}`, expecting one or more shared variable names',
			p.tok_pos, p.tok_end)
		p.next()
	}
	mut obj_ids := []flat.NodeId{}
	mut modes := []u8{}
	// lock objects
	if p.tok != .lcbr {
		was_in_for_container := p.in_for_container
		p.in_for_container = true
		mut current_is_rlock := is_rlock
		for {
			obj_ids << p.expr(.lowest)
			modes << if current_is_rlock { u8(`r`) } else { u8(`w`) }
			for p.tok == .comma {
				p.next()
				obj_ids << p.expr(.lowest)
				modes << if current_is_rlock { u8(`r`) } else { u8(`w`) }
			}
			if p.tok != .semicolon || p.peek() !in [.key_lock, .key_rlock] {
				break
			}
			p.next()
			current_is_rlock = p.tok == .key_rlock
			p.next()
			if p.tok == .lcbr {
				break
			}
		}
		p.in_for_container = was_in_for_container
	}
	body := p.block_stmt()
	mut ids := obj_ids.clone()
	ids << body
	lstart := p.add_children(ids)
	lock_value := if modes.len > 0 && (modes.any(it == u8(`w`)) && modes.any(it == u8(`r`))) {
		'lock_modes:' + modes.bytestr()
	} else {
		if is_rlock { 'rlock' } else { 'lock' }
	}
	return p.add_node(flat.Node{
		kind:           .lock_expr
		value:          lock_value
		children_start: lstart
		children_count: flat.child_count(ids.len)
		pos:            p.span_to(lock_start)
	})
}

// select_expr resolves select expr information for parser.
fn (mut p Parser) select_expr() flat.NodeId {
	select_start := p.span_start()
	p.next() // skip 'select'
	p.check(.lcbr)
	mut ids := []flat.NodeId{}
	mut has_else := false
	mut has_timeout := false
	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		branch_key_start := p.tok_pos
		branch_key_end := p.tok_end
		mut has_deprecated_timeout_prefix := false
		if p.tok == .gt {
			has_deprecated_timeout_prefix = true
			p.record_notice_span('`>` is deprecated and will soon be forbidden - just state the timeout in nanoseconds',
				p.tok_pos, p.tok_end)
			p.next()
		}
		branch_id := p.select_branch()
		branch := p.a.node(branch_id)
		if branch.value == 'else' {
			if !p.prefs.is_fmt {
				if has_timeout {
					p.record_diagnostic_span('timeout `> t` and `else` are mutually exclusive `select` keys',
						branch_key_start, branch_key_end)
				} else if has_else {
					p.record_diagnostic_span('at most one `else` branch allowed in `select` block',
						branch_key_start, branch_key_end)
				}
			}
			has_else = true
		} else if branch.value in ['recv', 'recv_assign']
			|| branch.value.starts_with('recv_compound:') {
			if !p.prefs.is_fmt && branch.children_count >= 2 {
				rhs := p.a.child_node(branch, 1)
				if rhs.kind != .prefix {
					p.record_diagnostic_span('select key: receive expression expected',
						int(rhs.pos.offset), int(rhs.pos.end))
				} else if rhs.op != .arrow {
					p.record_diagnostic_span('select key: `<-` operator expected', int(rhs.pos.offset),
						int(rhs.pos.offset) + 1)
				}
			}
		} else if p.select_branch_is_timeout(branch) {
			if !p.prefs.is_fmt {
				condition := p.a.child_node(branch, 0)
				if has_deprecated_timeout_prefix && condition.kind == .infix
					&& condition.op == .arrow {
					p.record_diagnostic_span('send expression cannot be used as timeout',
						int(condition.pos.offset), int(condition.pos.end))
				} else if has_else {
					p.record_diagnostic_span('`else` and timeout value are mutually exclusive `select` keys',
						int(condition.pos.offset), int(condition.pos.end))
				} else if has_timeout {
					p.record_diagnostic_span('at most one timeout branch allowed in `select` block',
						int(condition.pos.offset), int(condition.pos.end))
				}
			}
			has_timeout = true
		}
		ids << branch_id
	}
	p.check(.rcbr)
	start := p.add_children(ids)
	return p.add_node(flat.Node{
		kind:           .select_stmt
		children_start: start
		children_count: flat.child_count(ids.len)
		pos:            p.span_to(select_start)
	})
}

fn (p &Parser) select_branch_is_timeout(branch &flat.Node) bool {
	if branch.kind != .select_branch || branch.value == 'else' || branch.children_count == 0
		|| branch.value in ['recv', 'recv_assign'] || branch.value.starts_with('recv_compound:') {
		return false
	}
	first := p.a.child_node(branch, 0)
	return !((first.kind == .infix && first.op == .arrow)
		|| (first.kind == .prefix && first.op == .arrow))
}

// select_branch resolves select branch information for parser.
fn (mut p Parser) select_branch() flat.NodeId {
	branch_start := p.span_start()
	mut is_else := false
	mut is_recv_decl := false
	mut is_recv_assign := false
	mut recv_compound_op := ''
	mut cond_ids := []flat.NodeId{}
	if p.tok == .key_else {
		is_else = true
		p.next()
	} else {
		cond_ids << p.select_branch_expr()
		// could be assignment: ch <- val, val := <-ch, or val = <-ch
		if token_is_assignment(p.tok) || p.tok == .decl_assign {
			op := p.tok
			// Preserve receive declaration/assignment shape even though the parser
			// stores the lvalue and receive expression as separate branch children.
			if op == .decl_assign {
				is_recv_decl = true
			} else if op == .assign {
				is_recv_assign = true
			} else {
				recv_compound_op = op.str()
			}
			p.next()
			cond_ids << p.select_branch_expr()
		}
	}
	mut body_ids := []flat.NodeId{}
	if p.tok == .lcbr {
		p.begin_local_binding_scope()
		if is_recv_decl && cond_ids.len > 0 {
			p.declare_local_binding_node(cond_ids[0])
		}
		body_ids = p.parse_block_body()
		p.end_local_binding_scope()
	}
	mut all_ids := cond_ids.clone()
	for id in body_ids {
		all_ids << id
	}
	start := p.add_children(all_ids)
	branch_value := if is_else {
		'else'
	} else if is_recv_decl {
		'recv'
	} else if is_recv_assign {
		'recv_assign'
	} else if recv_compound_op.len > 0 {
		'recv_compound:${recv_compound_op}'
	} else {
		''
	}
	return p.add_node(flat.Node{
		kind:           .select_branch
		value:          branch_value
		children_start: start
		children_count: flat.child_count(all_ids.len)
		pos:            p.span_to(branch_start)
	})
}

fn (mut p Parser) select_branch_expr() flat.NodeId {
	p.in_select_branch_condition++
	id := p.expr(.lowest)
	p.in_select_branch_condition--
	return id
}

fn (mut p Parser) check_sizeof_rpar() {
	if p.tok == .rsbr {
		p.record_diagnostic('expected `)` after `sizeof` argument', p.tok_pos)
	}
	p.check(.rpar)
}

// sizeof_expr supports sizeof expr handling for Parser.
fn (mut p Parser) sizeof_expr() flat.NodeId {
	sizeof_start := p.span_start()
	p.next() // skip 'sizeof'
	if p.tok == .lsbr {
		p.next()
		type_name := p.parse_type_name_bytes()
		p.check(.rsbr)
		if p.tok == .lpar {
			p.next()
			p.check_sizeof_rpar()
		}
		size_id := p.a.add_node(flat.Node{
			kind:         .sizeof_expr
			source_value: flat.source_type_id(type_name)
			pos:          p.span_to(sizeof_start)
		})
		p.record_type_span_pos(size_id, token.new_span(p.cur_file_id, sizeof_start,
			p.prev_tok_end))
		return size_id
	}
	p.check(.lpar)
	if p.is_translated && p.tok == .name && !p.is_local_binding(p.lit)
		&& (p.translated_sizeof_name_is_ambiguous(p.lit)
			|| (p.peek() == .dot
				&& (p.imported_module_names[p.lit] || p.translated_sizeof_name_is_type(p.lit))
				&& !p.translated_sizeof_name_is_global(p.lit))) {
		// Imports, type members and deferred branches are resolved after parsing.
		// Preserve both interpretations until the selected declaration is known.
		inner := p.expr(.lowest)
		name_id := p.type_expr_name(inner)
		p.check_sizeof_rpar()
		size_id := p.a.add_node(flat.Node{
			kind:           .sizeof_expr
			source_value:   name_id
			children_start: p.add_child(inner)
			children_count: 1
			pos:            p.span_to(sizeof_start)
		})
		p.record_type_span_pos(size_id, p.span_to(sizeof_start))
		return size_id
	}
	if !p.can_start_type_name()
		|| (!p.is_translated && p.tok == .name && p.peek() != .rpar && p.is_local_binding(p.lit)
			&& p.resolve_local_type_name(p.lit) == p.lit)
		|| (p.tok == .name && !type_name_can_init(p.lit)
			&& p.translated_sizeof_name_is_const(p.lit))
		|| (p.is_translated && p.tok == .name
			&& (p.is_local_binding(p.lit)
				|| p.translated_sizeof_name_is_global(p.lit)
				|| p.translated_sizeof_name_is_const(p.lit)
				|| (!isreftype_name_can_start_type(p.lit)
					&& !p.translated_sizeof_name_is_type(p.lit) && p.peek() != .dot)
				|| (p.peek() == .lsbr && !type_name_can_init(p.lit)
					&& !p.translated_sizeof_name_is_type(p.lit)))) {
		inner := p.expr(.lowest)
		p.check_sizeof_rpar()
		return p.a.add_node(flat.Node{
			kind:           .sizeof_expr
			children_start: p.add_child(inner)
			children_count: 1
			pos:            p.span_to(sizeof_start)
		})
	}
	if p.prefs.is_fmt && !p.can_start_type_name() {
		mut depth := 1
		for depth > 0 && p.tok != .eof {
			if p.tok == .lpar {
				depth++
			} else if p.tok == .rpar {
				depth--
			}
			p.next()
		}
		id := p.add_node(flat.Node{
			kind: .sizeof_expr
			pos:  p.span_to(sizeof_start)
		})
		p.a.formatter_sources[int(id)] = p.s.src[sizeof_start..p.prev_tok_end]
		return id
	}
	operand_start := p.tok_pos
	type_id := flat.source_type_id(p.parse_type_name_bytes())
	type_span := p.last_type_span
	if p.tok == .lcbr && flat.source_type_syntax(type_id).fixed_array_query_length() != 0 {
		initializer := p.fixed_array_init_after_type(type_id, operand_start)
		p.check_sizeof_rpar()
		size_id := p.a.add_node(flat.Node{
			kind:           .sizeof_expr
			children_start: p.add_child(initializer)
			children_count: 1
			pos:            p.span_to(sizeof_start)
		})
		p.record_type_span_pos(size_id, type_span)
		return size_id
	}
	p.check_sizeof_rpar()
	size_id := p.a.add_node(flat.Node{
		kind:         .sizeof_expr
		source_value: type_id
		pos:          p.span_to(sizeof_start)
	})
	p.record_type_span_pos(size_id, type_span)
	return size_id
}

fn (mut p Parser) reset_translated_sizeof_declarations() {
	p.translated_sizeof_type_names.clear()
	p.translated_sizeof_const_names.clear()
	p.translated_sizeof_global_names.clear()
	p.translated_sizeof_scanned_modules.clear()
}

fn (p &Parser) translated_sizeof_declaration_key(name string) string {
	return '${os.dir(p.cur_file)}\x00${p.cur_module}\x00${name}'
}

// parser_type_declaration_key keeps context identities separate from type spellings.
fn parser_type_declaration_key(context_id u32, name_id u32) u64 {
	return (u64(context_id) << 32) | u64(name_id)
}

fn (mut p Parser) translated_sizeof_type_key(name_id u32) u64 {
	if p.type_declaration_context == 0 || p.type_declaration_context_file != p.cur_file
		|| p.type_declaration_context_module != p.cur_module {
		p.type_declaration_context_file = p.cur_file
		p.type_declaration_context_module = p.cur_module
		p.type_declaration_context = flat.source_type_id('${os.dir(p.cur_file)}\x00${p.cur_module}')
	}
	return parser_type_declaration_key(p.type_declaration_context, name_id)
}

fn (mut p Parser) translated_sizeof_has_type(name string) bool {
	name_id := flat.source_type_existing_id(name) or { return false }
	return p.translated_sizeof_type_names[p.translated_sizeof_type_key(name_id)]
}

fn (mut p Parser) translated_sizeof_name_is_type(name string) bool {
	if p.resolve_local_type_name(name) != name {
		return true
	}
	p.scan_translated_sizeof_declarations()
	return p.translated_sizeof_has_type(name)
		|| p.has_prior_type_declaration(name)
}

fn (mut p Parser) translated_sizeof_name_is_const(name string) bool {
	// Ordinary V reserves these type names, so they cannot select a const operand.
	// Avoid indexing every sibling file for common calls such as sizeof(int).
	if !p.is_translated && name.len > 0 && name[0].is_capital() {
		return false
	}
	if !p.is_translated && name in ['bool', 'char', 'i8', 'i16', 'i32', 'int', 'i64', 'u8', 'u16',
		'u32', 'u64', 'f32', 'f64', 'string', 'rune', 'uint', 'usize', 'isize', 'voidptr'] {
		return false
	}
	// `builtin` declares the other builtin types, such as `array`, so none of its
	// consts has the name of one. Its directory is the largest to index, and every
	// program parses it.
	if !p.is_translated && p.cur_module == 'builtin' && is_builtin_type(name) {
		return false
	}
	if p.resolve_local_type_name(name) != name {
		return false
	}
	// A visible local or parameter cannot select a module constant.
	if !p.is_translated && p.is_local_binding(name) {
		return false
	}
	// An imported module name followed by `.` selects a qualified member: a
	// const of that name would conflict with the import. Reading it as a const
	// operand would index every sibling file of a module that only measures
	// another module's types, such as sizeof(flat.Node).
	if !p.is_translated && p.tok == .name && p.lit == name && p.peek() == .dot
		&& p.imported_module_names[name] {
		return false
	}
	// A type that this module already declared is never read as a const operand,
	// whatever its other files declare, so no other module is indexed for one of
	// its own types either.
	if p.parsed_module_declares_type(name) {
		return false
	}
	p.scan_translated_sizeof_declarations()
	key := p.translated_sizeof_declaration_key(name)
	// Deferred branches can declare both candidates. Retain the existing named
	// type form when a type is possible; later phases resolve the bare spelling.
	return p.translated_sizeof_const_names[key] && !p.translated_sizeof_has_type(name)
}

// parsed_module_declares_type reports whether a file of the current module that
// this parser already parsed, or the part of the current file it did, declares
// the type `name` at the top level. It reads each node once: every call resumes
// after the nodes that the one before it saw.
@[direct_array_access]
fn (mut p Parser) parsed_module_declares_type(name string) bool {
	for i in p.parsed_type_decls_end .. p.a.nodes.len {
		node := &p.a.nodes[i]
		match node.kind {
			.file {
				p.parsed_type_decls_dir = os.dir(node.value)
				p.parsed_type_decls_module = ''
				p.parsed_type_decls_context = 0
			}
			.module_decl {
				p.parsed_type_decls_module = node.value
				p.parsed_type_decls_context = 0
			}
			.struct_decl, .type_decl, .interface_decl, .enum_decl {
				if p.parsed_type_decls_context == 0 {
					p.parsed_type_decls_context = flat.source_type_id('${p.parsed_type_decls_dir}\x00${p.parsed_type_decls_module}')
				}
				p.parsed_type_decls[parser_type_declaration_key(p.parsed_type_decls_context,
					flat.source_type_id(node.value))] = true
			}
			else {}
		}
	}
	p.parsed_type_decls_end = p.a.nodes.len
	name_id := flat.source_type_existing_id(name) or { return false }
	return p.parsed_type_decls[p.translated_sizeof_type_key(name_id)]
}

fn (mut p Parser) translated_sizeof_name_is_global(name string) bool {
	if p.resolve_local_type_name(name) != name {
		return false
	}
	p.scan_translated_sizeof_declarations()
	return p.translated_sizeof_global_names[p.translated_sizeof_declaration_key(name)]
}

fn (mut p Parser) translated_sizeof_name_is_ambiguous(name string) bool {
	if p.resolve_local_type_name(name) != name {
		return false
	}
	p.scan_translated_sizeof_declarations()
	key := p.translated_sizeof_declaration_key(name)
	return (p.translated_sizeof_const_names[key] || p.translated_sizeof_global_names[key])
		&& p.translated_sizeof_has_type(name)
}

fn (mut p Parser) scan_translated_sizeof_declarations() {
	key := p.translated_sizeof_declaration_key('')
	if p.translated_sizeof_scanned_modules[key] {
		return
	}
	p.translated_sizeof_scanned_modules[key] = true
	p.scan_translated_sizeof_source(p.s.src)
	// Each worker indexes a module once for the full batch, including files
	// assigned to other workers. Never inspect siblings excluded from the build.
	mut paths := p.parsed_v_file_paths.clone()
	paths << p.parse_batch_paths
	mut scanned := map[string]bool{}
	mut siblings := []string{}
	for path in paths {
		if path == p.cur_file || os.dir(path) != os.dir(p.cur_file) || scanned[path] {
			continue
		}
		scanned[path] = true
		siblings << path
	}
	// The tables are unions, so the order of the files does not matter. Workers
	// that index the same directory start at different files and take over the
	// ones the others already published.
	first := if siblings.len > 0 { p.translated_sizeof_worker % siblings.len } else { 0 }
	for k in 0 .. siblings.len {
		p.scan_translated_sizeof_sibling(siblings[(first + k) % siblings.len])
	}
}

// TranslatedSizeofShared holds, for the workers of one parse batch, the names
// each sibling file adds to the sizeof declaration tables. Indexing a directory
// reads and scans all of its files; shared, the workers that need the same
// directory split that work instead of each doing all of it.
@[heap]
pub struct TranslatedSizeofShared {
mut:
	mu    &sync.Mutex = sync.new_mutex()
	files map[string]&TranslatedSizeofFile
}

// TranslatedSizeofFile is what one file adds to the tables; `ready` once known.
@[heap]
struct TranslatedSizeofFile {
mut:
	ready   bool
	types   []u64
	consts  []string
	globals []string
}

pub fn TranslatedSizeofShared.new() &TranslatedSizeofShared {
	return &TranslatedSizeofShared{}
}

fn (mut p Parser) scan_translated_sizeof_sibling(path string) {
	if isnil(p.translated_sizeof_shared) {
		source := p.sibling_source(path) or { return }
		p.scan_translated_sizeof_source(source)
		return
	}
	mut shared_files := p.translated_sizeof_shared
	file_key := '${path}\x00${p.cur_module}'
	shared_files.mu.lock()
	if entry := shared_files.files[file_key] {
		if entry.ready {
			shared_files.mu.unlock()
			for key in entry.types {
				p.translated_sizeof_type_names[key] = true
			}
			for key in entry.consts {
				p.translated_sizeof_const_names[key] = true
			}
			for key in entry.globals {
				p.translated_sizeof_global_names[key] = true
			}
			return
		}
		// Another worker scans it right now, or its result depended on that
		// worker's comptime state: scan it here as well.
		shared_files.mu.unlock()
		source := p.sibling_source(path) or { return }
		p.scan_translated_sizeof_source(source)
		return
	}
	mut entry := &TranslatedSizeofFile{}
	shared_files.files[file_key] = entry
	shared_files.mu.unlock()
	source := p.sibling_source(path) or { return }
	// Scan into empty tables to learn what this file adds, then merge.
	types := p.translated_sizeof_type_names.move()
	consts := p.translated_sizeof_const_names.move()
	globals := p.translated_sizeof_global_names.move()
	evals := p.translated_sizeof_branch_evals
	p.scan_translated_sizeof_source(source)
	if p.translated_sizeof_branch_evals != evals {
		// Branches can read declarations from earlier siblings. Discard this
		// context-free scan and repeat it with the accumulated tables visible.
		p.translated_sizeof_type_names = types
		p.translated_sizeof_const_names = consts
		p.translated_sizeof_global_names = globals
		p.scan_translated_sizeof_source(source)
		return
	}
	file_types := p.translated_sizeof_type_names.keys()
	file_consts := p.translated_sizeof_const_names.keys()
	file_globals := p.translated_sizeof_global_names.keys()
	p.translated_sizeof_type_names = types
	p.translated_sizeof_const_names = consts
	p.translated_sizeof_global_names = globals
	for key in file_types {
		p.translated_sizeof_type_names[key] = true
	}
	for key in file_consts {
		p.translated_sizeof_const_names[key] = true
	}
	for key in file_globals {
		p.translated_sizeof_global_names[key] = true
	}
	shared_files.mu.lock()
	entry.types = file_types
	entry.consts = file_consts
	entry.globals = file_globals
	entry.ready = true
	shared_files.mu.unlock()
}

// sibling_source returns the source of the sibling file `path`: from the
// sources the parse batch already read when it is one of them.
fn (p &Parser) sibling_source(path string) ?string {
	if !isnil(p.batch_sources) {
		if source := p.batch_sources.source_of(path) {
			return source
		}
	}
	return p.read_source_file(path) or { return none }
}

fn (mut p Parser) scan_translated_sizeof_source(source string) {
	if !source.contains('const') && !source.contains('type') && !source.contains('struct')
		&& !source.contains('enum') && !source.contains('interface') && !source.contains('union')
		&& !source.contains('__global') {
		return
	}
	mut saved_consts := p.comptime_const_values.clone()
	// Index every source in one reused token buffer: growing a fresh one token
	// by token copied the tokens of each large source over and over.
	if !p.sizeof_scan_busy {
		p.sizeof_scan_busy = true
		p.sizeof_scan_tokens.clear()
		sizeof_declaration_tokens(p.prefs, p.s.current_file(), source, true, mut p.sizeof_scan_tokens)
		p.scan_translated_sizeof_range(source, p.sizeof_scan_tokens, 0, p.sizeof_scan_tokens.len)
		p.sizeof_scan_busy = false
	} else {
		mut tokens := []InlineAsmScanToken{}
		sizeof_declaration_tokens(p.prefs, p.s.current_file(), source, true, mut tokens)
		p.scan_translated_sizeof_range(source, tokens, 0, tokens.len)
	}
	p.comptime_const_values = saved_consts.move()
}

// sizeof_declaration_tokens appends the tokens of `source` that
// scan_translated_sizeof_range reads. That scan steps over every block it meets
// at its own level, enters only the branches of `$if`/`$else`/`$match`, and
// walks the blocks inside const and global values only to count their brackets.
// With `collapse`, a block that is no such branch, and whose brackets balance
// inside of it, is left as its two braces: every part of the scan reads such a
// pair exactly like the whole block, and skimming the block's bytes costs much
// less than tokenizing them. Any other block keeps all of its tokens.
fn sizeof_declaration_tokens(prefs &pref.Preferences, file &token.File, source string, collapse bool, mut tokens []InlineAsmScanToken) {
	mut scan := scanner.new_scanner(prefs, .skip_interpolation)
	scan.init(file, source)
	// For every open block that keeps its tokens: whether it is a `$match` body,
	// whose own blocks are its arms.
	mut match_bodies := []bool{}
	// The first block after a `$` is the branch of a comptime `$if`, `$else` or
	// `$match` (the token after the `$` tells which).
	mut after_dollar := false
	mut dollar_kind := token.Token.unknown
	for {
		kind := scan.scan()
		if kind == .eof {
			break
		}
		if kind == .lcbr {
			is_branch := after_dollar || (match_bodies.len > 0 && match_bodies.last())
			open_lit := scan.lit
			open_pos := scan.pos
			open_end := scan.offset
			if collapse && !is_branch {
				if close := skip_sizeof_block(mut scan) {
					tokens << InlineAsmScanToken{
						kind: kind
						lit:  open_lit
						pos:  open_pos
						end:  open_end
					}
					tokens << close
					continue
				}
			}
			match_bodies << (after_dollar && dollar_kind == .key_match)
			after_dollar = false
		} else if kind == .rcbr {
			if match_bodies.len > 0 {
				match_bodies.delete_last()
			}
		} else if kind == .dollar {
			// A `$` in the subject of a `$match` (`$match $int {`) starts no
			// construct of its own: the next block is still the match body.
			if !(after_dollar && dollar_kind == .key_match) {
				after_dollar = true
				dollar_kind = .unknown
			}
		} else if after_dollar && dollar_kind == .unknown {
			dollar_kind = kind
		}
		tokens << InlineAsmScanToken{
			kind: kind
			lit:  scan.lit
			pos:  scan.pos
			end:  scan.offset
		}
	}
}

// skip_sizeof_block skims the contents of the block whose `{` the scanner `s`
// just returned, up to its matching `}`, and returns that token. It gives up,
// and leaves `s` where it was, when a `(` or `[` in the block is unbalanced, or
// at an attribute (`@[` is no `[` token): the bracket counts of a const value
// would read such contents differently from the bare braces. Only bytes that can
// start a literal, a comment or a directive go through the scanner; identifiers
// are skipped whole, so that only the scanner reads `r`, `c` and `js` literals.
@[direct_array_access]
fn skip_sizeof_block(mut s scanner.Scanner) ?InlineAsmScanToken {
	saved := s
	src := s.src
	mut off := s.offset
	mut depth := 1
	mut parens := 0
	mut brackets := 0
	for {
		for off < src.len {
			c := src[off]
			class := decl_block_skim_classes[c]
			if class == 0 {
				off++
				continue
			}
			if class & skim_word != 0 {
				start := off
				off++
				for off < src.len && decl_block_skim_classes[src[off]] & skim_word_tail != 0 {
					off++
				}
				if off < src.len && (src[off] == `'` || src[off] == `"`) {
					// Only a raw, C or JS string prefix touches a quote in valid code;
					// the scanner reads such a literal from the prefix. Leave anything
					// else to the full tokenization.
					len := off - start
					if (len == 1 && (src[start] == `r` || src[start] == `c`))
						|| (len == 2 && src[start] == `j` && src[start + 1] == `s`) {
						off = start
						break
					}
					s = saved
					return none
				}
				if off - start == 1 && c == `@` && off < src.len && src[off] == `[` {
					s = saved
					return none
				}
				continue
			}
			if class == skim_stop {
				break
			}
			// A bracket byte outside of literals and comments is a bracket token.
			if c == `{` {
				depth++
			} else if c == `}` {
				if depth == 1 {
					// The scanner returns the closing brace itself.
					break
				}
				depth--
			} else if c == `(` {
				parens++
			} else if c == `)` {
				if parens == 0 {
					s = saved
					return none
				}
				parens--
			} else if c == `[` {
				brackets++
			} else if c == `]` {
				if brackets == 0 {
					s = saved
					return none
				}
				brackets--
			}
			off++
		}
		if off >= src.len {
			s = saved
			return none
		}
		s.offset = off
		kind := s.scan()
		match kind {
			.eof, .attribute {
				s = saved
				return none
			}
			.lcbr {
				depth++
			}
			.rcbr {
				depth--
				if depth == 0 {
					if parens != 0 || brackets != 0 {
						s = saved
						return none
					}
					return InlineAsmScanToken{
						kind: kind
						lit:  s.lit
						pos:  s.pos
						end:  s.offset
					}
				}
			}
			.lpar {
				parens++
			}
			.rpar {
				if parens == 0 {
					s = saved
					return none
				}
				parens--
			}
			.lsbr {
				brackets++
			}
			.rsbr {
				if brackets == 0 {
					s = saved
					return none
				}
				brackets--
			}
			else {}
		}
		off = s.offset
	}
	return none
}

fn (mut p Parser) scan_translated_sizeof_range(source string, tokens []InlineAsmScanToken, start int, end int) {
	mut i := start
	mut skip_decl := false
	for i < end {
		kind := tokens[i].kind
		if kind == .attribute {
			mut close := i + 1
			mut depth := 1
			for close < end && depth > 0 {
				if tokens[close].kind in [.lsbr, .attribute] { depth++ }
				if tokens[close].kind == .rsbr { depth-- }
				if depth > 0 { close++ }
			}
			if close < end && i + 1 < close && tokens[i + 1].kind == .key_if {
				condition := source[tokens[i + 1].end..tokens[close].pos]
				p.translated_sizeof_branch_evals++
				skip_decl = skip_decl || !p.eval_attribute_comptime_cond(condition)
			}
			i = close + 1
			continue
		}
		if kind == .key_module && i + 1 < end && tokens[i + 1].lit != p.cur_module {
			return
		}
		if kind == .dollar && i + 1 < end && tokens[i + 1].kind == .key_if {
			i = p.scan_translated_sizeof_comptime_if(source, tokens, i, end, true)
			continue
		}
		if kind == .dollar && i + 1 < end && tokens[i + 1].kind == .key_match {
			i = p.scan_translated_sizeof_comptime_match(source, tokens, i, end)
			continue
		}
		if kind == .lcbr {
			i = inline_asm_matching_close_brace(tokens, i, end) + 1
			continue
		}
		if kind in [.key_type, .key_struct, .key_enum, .key_interface, .key_union]
			&& i + 1 < end && tokens[i + 1].kind == .name {
			if !skip_decl {
				p.translated_sizeof_type_names[p.translated_sizeof_type_key(flat.source_type_id(tokens[i + 1].lit))] = true
			}
			skip_decl = false
		}
		if kind == .key_global {
			i = p.scan_translated_sizeof_values(tokens, i, end, !skip_decl)
			skip_decl = false
			continue
		}
		if kind == .key_fn {
			skip_decl = false
		}
		if kind == .key_const {
			mut saved_consts := if skip_decl {
				p.comptime_const_values.clone()
			} else {
				map[string]string{}
			}
			p.inline_asm_collect_const_decl(tokens, i, end)
			if skip_decl {
				p.comptime_const_values = saved_consts.move()
			}
			i = p.scan_translated_sizeof_values(tokens, i, end, !skip_decl)
			skip_decl = false
			continue
		}
		i++
	}
}

fn (mut p Parser) scan_translated_sizeof_values(tokens []InlineAsmScanToken, start int, end int, inspect bool) int {
	is_const := tokens[start].kind == .key_const
	mut i := start + 1
	grouped := i < end && tokens[i].kind == .lpar
	if grouped { i++ }
	mut depth := 0
	mut at_name := true
	for i < end {
		kind := tokens[i].kind
		if depth == 0 {
			if kind == .rpar && grouped { return i + 1 }
			if kind == .rcbr { return i }
			if kind == .semicolon {
				if !grouped { return i + 1 }
				at_name = true
				i++
				continue
			}
			if at_name {
				if kind in [.key_pub, .key_mut, .key_const, .key_volatile] {
					i++
					continue
				}
				if inspect && (kind == .name || kind.is_keyword()) {
					key := p.translated_sizeof_declaration_key(tokens[i].lit)
					if is_const {
						p.translated_sizeof_const_names[key] = true
					} else {
						p.translated_sizeof_global_names[key] = true
					}
				}
				at_name = false
			}
		}
		match kind {
			.lpar, .lsbr, .lcbr { depth++ }
			.rpar, .rsbr, .rcbr { depth-- }
			else {}
		}
		i++
	}
	return i
}

fn (mut p Parser) scan_translated_sizeof_comptime_if(source string, tokens []InlineAsmScanToken, start int, end int, inspect bool) int {
	p.translated_sizeof_branch_evals++
	open := inline_asm_comptime_open_brace(tokens, start + 2, end)
	if open >= end { return end }
	close := inline_asm_matching_close_brace(tokens, open, end)
	if close >= end { return end }
	condition := source[tokens[start + 1].end..tokens[open].pos]
	mut known := false
	mut taken := false
	mut needs_context := false
	for t in tokens[start + 2..open] {
		// A deferred branch can introduce a constant used by a following
		// condition. Its missing value must not select that condition's else arm.
		if translated_sizeof_pseudo_needs_source_context(t)
			|| (t.kind == .name
				&& p.translated_sizeof_const_names[p.translated_sizeof_declaration_key(t.lit)]
				&& p.comptime_value(t.lit) == none) {
			needs_context = true
			break
		}
	}
	if !needs_context {
		_, condition_known, condition_taken := p.inline_asm_comptime_condition(condition)
		known = condition_known
		taken = condition_taken
	}
	mut saved_consts := if !known { p.comptime_const_values.clone() } else { map[string]string{} }
	defer {
		if !known { p.comptime_const_values = saved_consts.move() }
	}
	if inspect && (!known || taken) {
		p.scan_translated_sizeof_range(source, tokens, open + 1, close)
	}
	if !known { p.comptime_const_values = saved_consts.clone() }
	mut next := inline_asm_skip_semicolons(tokens, close + 1, end)
	if next + 1 >= end || tokens[next].kind != .dollar || tokens[next + 1].kind != .key_else {
		return close + 1
	}
	next = inline_asm_skip_semicolons(tokens, next + 2, end)
	inspect_else := inspect && (!known || !taken)
	if next + 1 < end && tokens[next].kind == .dollar && tokens[next + 1].kind == .key_if {
		return p.scan_translated_sizeof_comptime_if(source, tokens, next, end, inspect_else)
	}
	if next >= end || tokens[next].kind != .lcbr { return next }
	else_close := inline_asm_matching_close_brace(tokens, next, end)
	if inspect_else && else_close < end {
		p.scan_translated_sizeof_range(source, tokens, next + 1, else_close)
	}
	return if else_close < end { else_close + 1 } else { end }
}

fn translated_sizeof_pseudo_needs_source_context(t InlineAsmScanToken) bool {
	return t.kind == .name && t.lit.starts_with('@')
		&& t.lit !in ['@OS', '@CCOMPILER', '@BACKEND', '@PLATFORM', '@VEXE', '@VEXEROOT', '@VROOT',
			'@VHASH', '@VCURRENTHASH', '@BUILD_DATE', '@BUILD_TIME', '@BUILD_TIMESTAMP']
}

fn (mut p Parser) scan_translated_sizeof_comptime_match(source string, tokens []InlineAsmScanToken, start int, end int) int {
	p.translated_sizeof_branch_evals++
	open := inline_asm_comptime_open_brace(tokens, start + 2, end)
	if open >= end || start + 2 >= open { return end }
	close := inline_asm_matching_close_brace(tokens, open, end)
	if close >= end { return end }
	mut subject_end := open
	for subject_end > start + 2 && tokens[subject_end - 1].kind == .semicolon { subject_end-- }
	if subject_end <= start + 2 { return close + 1 }
	subject := source[tokens[start + 2].pos..tokens[subject_end - 1].end].trim_space()
	// A sibling source is indexed while another file or function is active.
	// Leave location-sensitive matches to normal parsing in their own context.
	mut needs_source_context := false
	mut header_pos := start + 2
	for header_pos < close {
		if header_pos != open && tokens[header_pos].kind == .lcbr {
			header_pos = inline_asm_matching_close_brace(tokens, header_pos, close) + 1
			continue
		}
		if translated_sizeof_pseudo_needs_source_context(tokens[header_pos]) {
			needs_source_context = true
			break
		}
		header_pos++
	}
	mut known := !needs_source_context
		&& tokens[start + 2].kind in [.string, .char, .number, .key_true, .key_false]
	mut value := subject
	if !needs_source_context {
		if subject.starts_with('@') {
			known = true
			value = p.resolve_comptime_at_values_at(subject, tokens[start + 2].pos)
		} else if constant := p.comptime_value(subject) {
			known = true
			value = constant
		}
	}
	mut saved_consts := if !known { p.comptime_const_values.clone() } else { map[string]string{} }
	defer {
		if !known { p.comptime_const_values = saved_consts.move() }
	}
	mut matched := false
	mut i := open + 1
	for i < close {
		i = inline_asm_skip_semicolons(tokens, i, close)
		if i >= close { break }
		branch_open := inline_asm_comptime_open_brace(tokens, i, close)
		if branch_open <= i || branch_open >= close { break }
		branch_close := inline_asm_matching_close_brace(tokens, branch_open, close)
		if branch_close >= close { break }
		mut matches := tokens[i].kind == .key_else
			|| (tokens[i].kind == .dollar && i + 1 < branch_open && tokens[i + 1].kind == .key_else)
		if known && !matched && !matches {
			mut pattern_start := i
			mut depth := 0
			for j := i; j <= branch_open; j++ {
				kind := tokens[j].kind
				if j == branch_open || (kind == .comma && depth == 0) {
					pattern := source[tokens[pattern_start].pos..tokens[j - 1].end].trim_space()
					pattern_value := p.comptime_value(pattern) or {
						p.resolve_comptime_at_values_at(pattern, tokens[pattern_start].pos)
					}
					matches = matches || comptime_cond_value(pattern_value) == comptime_cond_value(value)
					pattern_start = j + 1
				}
				if kind in [.lpar, .lsbr] { depth++ }
				if kind in [.rpar, .rsbr] { depth-- }
			}
		}
		if !known {
			// Deferred arms contribute candidates, but none supplies known values
			// to another arm or to declarations following the match.
			p.comptime_const_values = saved_consts.clone()
		}
		if !known || (!matched && matches) {
			p.scan_translated_sizeof_range(source, tokens, branch_open + 1, branch_close)
		}
		matched = matched || matches
		i = branch_close + 1
	}
	return close + 1
}

fn (mut p Parser) isreftype_expr() flat.NodeId {
	iref_start := p.span_start() // start offset of `isreftype`
	p.next() // skip 'isreftype'
	mut arg := flat.empty_node
	// The compiler lowers type arguments to sizeof nodes. Retain which source form
	// the formatter must reconstruct without changing the compiler-facing callee.
	mut formatter_form := 'expr'
	if p.tok == .lsbr {
		formatter_form = 'bracket'
		p.next()
		type_name := p.parse_type_name_bytes()
		p.check(.rsbr)
		if p.tok == .lpar {
			p.next()
			p.check(.rpar)
		}
		arg = p.a.add_val(.sizeof_expr, type_name)
	} else {
		p.check(.lpar)
		if p.isreftype_paren_arg_starts_type() {
			formatter_form = 'type'
			type_name := p.parse_type_name_bytes()
			arg = p.a.add_val(.sizeof_expr, type_name)
		} else {
			arg = p.expr(.lowest)
		}
		p.check(.rpar)
	}
	callee := p.a.add_val(.ident, '__v_isreftype')
	start := p.add_children([callee, arg])
	return p.a.add_node(flat.Node{
		kind:           .call
		value:          if p.prefs.is_fmt {
			'__v_formatter_isreftype:${formatter_form}'
		} else {
			''
		}
		children_start: start
		children_count: 2
		typ:            flat.source_type_bool
		pos:            p.span_to(iref_start)
	})
}

fn (mut p Parser) isreftype_paren_arg_starts_type() bool {
	match p.tok {
		.name {
			return p.isreftype_current_name_can_start_type()
		}
		.amp, .and, .question, .not {
			return p.isreftype_prefix_arg_starts_type()
		}
		.lsbr {
			return p.current_lbr_starts_array_type()
		}
		.key_shared {
			return !p.shared_token_is_identifier(false)
		}
		.key_fn, .ellipsis, .key_mut, .key_atomic, .key_struct, .key_union {
			return true
		}
		else {
			return false
		}
	}
}

fn isreftype_name_can_start_type(name string) bool {
	return is_builtin_type(name) || name in ['chan', 'thread']
		|| (name.len > 0 && name[0] >= `A` && name[0] <= `Z`)
}

fn (mut p Parser) isreftype_current_name_can_start_type() bool {
	if p.tok != .name {
		return false
	}
	if isreftype_name_can_start_type(p.lit) {
		return true
	}
	return p.isreftype_current_name_starts_qualified_type()
}

fn (mut p Parser) isreftype_current_name_starts_qualified_type() bool {
	if p.peek() != .dot {
		return false
	}
	saved_s := p.s
	saved_tok := p.tok
	saved_lit := p.lit
	saved_tok_pos := p.tok_pos
	saved_peek_tok := p.peek_tok
	saved_peek_lit := p.peek_lit
	saved_peek_pos := p.peek_pos
	saved_has_peek := p.has_peek
	p.next()
	if p.tok == .dot {
		p.next()
	}
	result := p.tok == .name && isreftype_name_can_start_type(p.lit)
	p.s = saved_s
	p.tok = saved_tok
	p.lit = saved_lit
	p.tok_pos = saved_tok_pos
	p.peek_tok = saved_peek_tok
	p.peek_lit = saved_peek_lit
	p.peek_pos = saved_peek_pos
	p.has_peek = saved_has_peek
	return result
}

fn (mut p Parser) isreftype_peek_name_can_start_type() bool {
	saved_s := p.s
	saved_tok := p.tok
	saved_lit := p.lit
	saved_tok_pos := p.tok_pos
	saved_peek_tok := p.peek_tok
	saved_peek_lit := p.peek_lit
	saved_peek_pos := p.peek_pos
	saved_has_peek := p.has_peek
	p.next()
	result := p.isreftype_current_name_can_start_type()
	p.s = saved_s
	p.tok = saved_tok
	p.lit = saved_lit
	p.tok_pos = saved_tok_pos
	p.peek_tok = saved_peek_tok
	p.peek_lit = saved_peek_lit
	p.peek_pos = saved_peek_pos
	p.has_peek = saved_has_peek
	return result
}

fn (mut p Parser) isreftype_prefix_arg_starts_type() bool {
	pk := p.peek()
	if pk == .name {
		return p.isreftype_peek_name_can_start_type()
	}
	if pk == .lsbr {
		return p.peek_lbr_starts_array_type_after_prefix()
	}
	return pk in [.amp, .and, .question, .not, .key_fn, .ellipsis, .key_mut, .key_shared, .key_atomic,
		.key_struct, .key_union]
}

fn (mut p Parser) peek_lbr_starts_array_type_after_prefix() bool {
	saved_s := p.s
	saved_tok := p.tok
	saved_lit := p.lit
	saved_tok_pos := p.tok_pos
	saved_peek_tok := p.peek_tok
	saved_peek_lit := p.peek_lit
	saved_peek_pos := p.peek_pos
	saved_has_peek := p.has_peek
	p.next()
	result := p.current_lbr_starts_array_type()
	p.s = saved_s
	p.tok = saved_tok
	p.lit = saved_lit
	p.tok_pos = saved_tok_pos
	p.peek_tok = saved_peek_tok
	p.peek_lit = saved_peek_lit
	p.peek_pos = saved_peek_pos
	p.has_peek = saved_has_peek
	return result
}

// typeof_expr supports typeof expr handling for Parser.
fn (mut p Parser) typeof_expr() flat.NodeId {
	start := p.span_start()
	p.next() // skip 'typeof'
	if p.tok == .lsbr {
		p.next()
		type_name := p.parse_type_name_bytes()
		p.check(.rsbr)
		if p.tok == .lpar {
			p.next()
			p.check(.rpar)
		}
		return p.add_node(flat.Node{
			kind:         .typeof_expr
			source_value: flat.source_type_id(type_name)
			pos:          p.span_to(start)
		})
	}
	p.check(.lpar)
	inner := p.expr(.lowest)
	p.check(.rpar)
	if p.unsafe_depth == 0 && !p.inside_type_fn && !p.inside_array_init_type_expr && p.tok != .dot
		&& (start == 0 || p.s.src[start - 1] != `$`)
		&& p.line_nr_for_pos(start) == p.line_nr_for_pos(p.tok_pos) {
		p.record_warning_span('use e.g. `typeof(expr).name` or `sum_type_instance.type_name()` instead', start, start + 'typeof'.len)
	}
	tstart := p.add_child(inner)
	return p.add_node(flat.Node{
		kind:           .typeof_expr
		children_start: tstart
		children_count: 1
		pos:            p.span_to(start)
	})
}

// dump_expr updates dump expr state for Parser.
fn (mut p Parser) dump_expr() flat.NodeId {
	start := p.span_start()
	p.next() // skip 'dump'
	p.check(.lpar)
	inner := if p.tok == .rpar {
		p.record_diagnostic_span('`dump` requires an argument', p.tok_pos, p.tok_end)
		p.add(flat.NodeKind.empty)
	} else {
		p.expr(.lowest)
	}
	p.skip_trailing_comma()
	if p.current_token_is_newline_semicolon() && p.peek_is(.rpar) {
		p.next()
	}
	p.check(.rpar)
	inner_node := p.a.node(inner)
	value := if inner_node.pos.is_valid() && inner_node.pos.offset >= 0
		&& inner_node.pos.end <= p.s.src.len && inner_node.pos.offset < inner_node.pos.end {
		p.s.src[inner_node.pos.offset..inner_node.pos.end].trim_space()
	} else {
		''
	}
	dstart := p.add_child(inner)
	return p.a.add_node(flat.Node{
		kind:           .dump_expr
		children_start: dstart
		children_count: 1
		value:          value
		pos:            p.span_to(start)
	})
}

// offsetof_expr supports offsetof expr handling for Parser.
fn (mut p Parser) offsetof_expr() flat.NodeId {
	p.next() // skip '__offsetof'
	p.check(.lpar)
	type_name := p.parse_type_name_bytes()
	p.check(.comma)
	field_pos := p.current_pos()
	field_name := p.expect_name()
	p.check(.rpar)
	return p.add_node(flat.Node{
		pos:          field_pos
		kind:         .offsetof_expr
		source_value: flat.source_type_id(type_name)
		typ:          flat.source_type_id(field_name)
	})
}

// ==================== types ====================

// parse_type_name_progress reads parse type name progress input for parser.
fn (mut p Parser) parse_type_name_progress() string {
	start_offset := p.s.offset
	typ := p.parse_type_name_bytes()
	if p.s.offset == start_offset && p.tok != .eof {
		p.next()
	}
	return typ
}

// peek_lbr_starts_array_type supports peek lbr starts array type handling for Parser.
fn (mut p Parser) peek_lbr_starts_array_type() bool {
	if p.peek() != .lsbr {
		return false
	}
	return p.lbr_starts_array_type_from_offset(p.s.offset)
}

// current_lbr_starts_array_type reports whether the current `[` starts a nested
// array type, not an index expression.
fn (mut p Parser) current_lbr_starts_array_type() bool {
	if p.tok != .lsbr {
		return false
	}
	return p.lbr_starts_array_type_from_offset(p.s.offset)
}

// current_lbr_starts_fixed_array_type reports whether the current `[` starts a
// fixed array type like `[3]f64`, rather than an array literal. It scans from the
// `[` token itself instead of the scanner offset, so that it stays correct after
// the caller has already peeked past the `[`. A `!` right after the closing `]`
// marks a fixed array *literal* (`[1, 2]!`), never a type.
fn (mut p Parser) current_lbr_starts_fixed_array_type() bool {
	if p.tok != .lsbr || p.char_after_matching_rsbr(p.tok_pos + 1) == `!` {
		return false
	}
	return p.lbr_starts_array_type_from_offset(p.tok_pos + 1)
}

// char_after_matching_rsbr returns the first non blank character after the `]`
// that closes the `[` whose contents start at `offset`, or 0 when there is none.
fn (p &Parser) char_after_matching_rsbr(offset int) u8 {
	mut idx := offset
	mut depth := 1
	for idx < p.s.src.len {
		c := p.s.src[idx]
		if c == `[` {
			depth++
		} else if c == `]` {
			depth--
			if depth == 0 {
				idx++
				for idx < p.s.src.len && (p.s.src[idx] == ` ` || p.s.src[idx] == `\t`) {
					idx++
				}
				return if idx < p.s.src.len { p.s.src[idx] } else { u8(0) }
			}
		}
		idx++
	}
	return 0
}

fn (mut p Parser) current_generic_struct_init_suffix_followed_by_lcbr() bool {
	args := p.current_generic_suffix_args_followed_by_lcbr() or { return false }
	if args.len == 0 {
		return false
	}
	for arg in args {
		if !generic_struct_init_suffix_arg_can_be_type(arg) {
			return false
		}
	}
	return true
}

fn (mut p Parser) current_lcbr_looks_struct_init() bool {
	if p.tok != .lcbr {
		return false
	}
	saved_s := p.s
	saved_tok := p.tok
	saved_lit := p.lit
	saved_tok_pos := p.tok_pos
	saved_peek_tok := p.peek_tok
	saved_peek_lit := p.peek_lit
	saved_peek_pos := p.peek_pos
	saved_has_peek := p.has_peek
	mut looks_struct_init := p.peek() == .rcbr
	mut brace_depth := 0
	mut bracket_depth := 0
	mut paren_depth := 0
	for p.tok != .eof {
		match p.tok {
			.lcbr {
				brace_depth++
			}
			.rcbr {
				brace_depth--
				if brace_depth == 0 {
					break
				}
			}
			.lsbr {
				bracket_depth++
			}
			.rsbr {
				if bracket_depth > 0 {
					bracket_depth--
				}
			}
			.lpar {
				paren_depth++
			}
			.rpar {
				if paren_depth > 0 {
					paren_depth--
				}
			}
			.colon {
				if brace_depth == 1 && bracket_depth == 0 && paren_depth == 0 {
					looks_struct_init = true
					break
				}
			}
			else {}
		}

		p.next()
	}
	p.s = saved_s
	p.tok = saved_tok
	p.lit = saved_lit
	p.tok_pos = saved_tok_pos
	p.peek_tok = saved_peek_tok
	p.peek_lit = saved_peek_lit
	p.peek_pos = saved_peek_pos
	p.has_peek = saved_has_peek
	return looks_struct_init
}

fn (p &Parser) current_lcbr_is_attached() bool {
	return p.tok == .lcbr && p.tok_pos > 0 && p.tok_pos <= p.s.src.len
		&& !p.s.src[p.tok_pos - 1].is_space()
}

fn (p &Parser) select_condition_has_qualified_struct_type(lhs flat.NodeId) bool {
	base := flat.source_type_syntax(p.type_expr_name(lhs)).generic_base()
	if !flat.source_type_shape(base).has(.dotted) {
		return false
	}
	syntax := flat.source_type_syntax(base)
	return p.imported_module_names[flat.source_type_name(syntax.first_dot_prefix())]
		&& flat.source_type_syntax(syntax.unqualified()).first_capital()
}

fn (mut p Parser) current_generic_suffix_args_followed_by_lcbr() ?[]string {
	if p.tok != .lsbr {
		return none
	}
	mut idx := p.s.offset
	mut arg_start := idx
	mut bracket_depth := 1
	mut paren_depth := 0
	mut args := []string{}
	for idx < p.s.src.len {
		c := p.s.src[idx]
		if c == `[` {
			bracket_depth++
		} else if c == `]` {
			bracket_depth--
			if bracket_depth == 0 {
				args << p.s.src[arg_start..idx].trim_space()
				idx++
				for idx < p.s.src.len && (p.s.src[idx] == ` ` || p.s.src[idx] == `\t`
					|| p.s.src[idx] == `\n` || p.s.src[idx] == `\r`) {
					idx++
				}
				if idx < p.s.src.len && p.s.src[idx] == `{` {
					return args
				}
				return none
			}
		} else if c == `(` {
			paren_depth++
		} else if c == `)` {
			if paren_depth > 0 {
				paren_depth--
			}
		} else if c == `,` && bracket_depth == 1 && paren_depth == 0 {
			args << p.s.src[arg_start..idx].trim_space()
			arg_start = idx + 1
		}
		idx++
	}
	return none
}

fn generic_struct_init_suffix_arg_can_be_type(arg string) bool {
	clean := arg.trim_space()
	if clean.len == 0 {
		return false
	}
	first := clean[0]
	if is_named_lifetime_spelling(clean) {
		return true
	}
	if (first >= `A` && first <= `Z`) || first == `&` || first == `?` || first == `!`
		|| first == `[` || first == `(` {
		return true
	}
	if clean == 'fn' || clean.starts_with('fn ') || clean.starts_with('fn(') {
		return true
	}
	first_ident := generic_suffix_first_ident(clean)
	if first_ident in ['map', 'chan', 'thread', 'shared', 'atomic', 'mut', 'struct', 'none', 'nil'] {
		return true
	}
	if is_builtin_type(first_ident) {
		return true
	}
	dot_idx := clean.last_index_u8(`.`)
	if dot_idx >= 0 {
		after_dot := clean[dot_idx + 1..]
		return after_dot.len > 0 && after_dot[0] >= `A` && after_dot[0] <= `Z`
	}
	return false
}

fn is_named_lifetime_spelling(name string) bool {
	return name.len > 1 && name[0] == `\'` && (name[1].is_letter() || name[1] == `_`)
		&& generic_suffix_first_ident(name[1..]).len == name.len - 1
}

fn generic_suffix_first_ident(s string) string {
	mut idx := 0
	for idx < s.len {
		c := s[idx]
		if !((c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`) || c == `_`) {
			break
		}
		idx++
	}
	return s[..idx]
}

fn (mut p Parser) lbr_starts_array_type_from_offset(offset int) bool {
	mut idx := offset
	for idx < p.s.src.len && (p.s.src[idx] == ` ` || p.s.src[idx] == `\t`
		|| p.s.src[idx] == `\n` || p.s.src[idx] == `\r`) {
		idx++
	}
	mut depth := 1
	for idx < p.s.src.len {
		c := p.s.src[idx]
		if c == `[` {
			depth++
		} else if c == `]` {
			depth--
			if depth == 0 {
				idx++
				for idx < p.s.src.len && (p.s.src[idx] == ` ` || p.s.src[idx] == `\t`) {
					idx++
				}
				if idx >= p.s.src.len {
					return false
				}
				if p.s.src[idx] == `\n` || p.s.src[idx] == `\r` || p.s.src[idx] == `;` {
					return false
				}
				next := p.s.src[idx]
				if (next >= `a` && next <= `z`) || (next >= `A` && next <= `Z`) || next == `_` {
					mut end := idx + 1
					for end < p.s.src.len {
						ch := p.s.src[end]
						if !((ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`)
							|| (ch >= `0` && ch <= `9`) || ch == `_`) {
							break
						}
						end++
					}
					if p.s.src[idx..end] == 'or' {
						return false
					}
				}
				return (next >= `a` && next <= `z`) || (next >= `A` && next <= `Z`)
					|| next == `_` || next == `&` || next == `?` || next == `!`
					|| next == `[` || next == `(`
			}
		}
		idx++
	}
	return false
}

// can_start_type_name reports whether can start type name applies in parser.
fn (p &Parser) can_start_type_name() bool {
	return token_can_start_type_name(p.tok)
}

fn (mut p Parser) shared_token_is_identifier(allow_multiline_modifier bool) bool {
	next := p.peek()
	if !allow_multiline_modifier && p.shared_token_gap_has_line_boundary() {
		return true
	}
	if next.is_keyword() && next !in [.key_or, .key_in, .key_as, .key_is] {
		return false
	}
	if !token_can_start_type_name(next) && next != .key_union {
		return true
	}
	if next == .amp {
		return true
	}
	// Calls and indexes attach directly to an identifier. A shared modifier is
	// separated from the value it qualifies (`shared value`).
	return p.tok_end == p.peek_pos && next in [.lpar, .lsbr, .question, .not]
}

fn (mut p Parser) shared_parameter_token_is_identifier() bool {
	if p.tok != .key_shared {
		return false
	}
	first := p.peek()
	if first == .comma {
		return true
	}
	if first in [.semicolon, .rpar, .eof] {
		return false
	}
	start := p.peek_pos
	mut end := p.peek_end
	mut lookahead := p.s
	mut tok := first
	mut paren_depth := 0
	mut bracket_depth := 0
	mut brace_depth := 0
	for tok != .eof {
		if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0
			&& tok in [.comma, .semicolon, .rpar] {
			break
		}
		end = if tok == first { p.peek_end } else { lookahead.offset }
		match tok {
			.lpar {
				paren_depth++
			}
			.rpar {
				if paren_depth > 0 {
					paren_depth--
				}
			}
			.lsbr {
				bracket_depth++
			}
			.rsbr {
				if bracket_depth > 0 {
					bracket_depth--
				}
			}
			.lcbr {
				brace_depth++
			}
			.rcbr {
				if brace_depth > 0 {
					brace_depth--
				}
			}
			else {}
		}
		tok = lookahead.scan()
	}
	if start < 0 || end <= start || end > p.s.src.len {
		return false
	}
	return generic_struct_init_suffix_arg_can_be_type(p.s.src[start..end])
}

fn (p &Parser) shared_token_gap_has_line_boundary() bool {
	mut offset := p.tok_end
	for offset < p.peek_pos {
		if p.s.src[offset] in [`\r`, `\n`] {
			return true
		}
		if offset + 1 >= p.peek_pos || p.s.src[offset] != `/` {
			offset++
			continue
		}
		if p.s.src[offset + 1] == `/` {
			return true
		}
		if p.s.src[offset + 1] != `*` {
			offset++
			continue
		}
		offset += 2
		mut depth := 1
		for offset + 1 < p.peek_pos && depth > 0 {
			if p.s.src[offset] == `/` && p.s.src[offset + 1] == `*`
				&& (offset + 2 >= p.peek_pos || p.s.src[offset + 2] != `/`) {
				depth++
				offset += 2
				continue
			}
			if p.s.src[offset] == `*` && p.s.src[offset + 1] == `/` {
				depth--
				offset += 2
				continue
			}
			offset++
		}
	}
	return false
}

fn token_can_start_type_name(tok token.Token) bool {
	return tok == .name || tok == .amp || tok == .and || tok == .question || tok == .not || tok == .lsbr
		|| tok == .lifetime
		|| tok == .lpar || tok == .key_fn || tok == .key_struct || tok == .ellipsis
		|| tok == .key_mut || tok == .key_shared || tok == .key_atomic || tok == .key_typeof
}

fn interface_param_token_continues_type(tok token.Token, lit string, next token.Token) bool {
	match tok {
		.key_fn {
			return next == .lpar
		}
		.key_typeof {
			return next in [.lpar, .lsbr]
		}
		.key_struct, .key_union {
			return next == .lcbr
		}
		.key_atomic, .key_shared {
			return token_can_start_type_name(next) || next == .key_union
		}
		.name {
			if lit == 'map' {
				return next == .lsbr
			}
			if lit == 'chan' {
				return next in [.name, .amp, .lsbr, .question, .not, .key_mut]
			}
			if lit == 'thread' {
				return next in [.name, .amp, .lsbr, .lpar, .question, .not, .key_fn]
			}
		}
		else {}
	}
	return false
}

// fn_type_param_with_mut supports fn type param with mut handling for parser.
fn fn_type_param_with_mut(typ string, is_mut bool) string {
	if !is_mut || typ.len == 0 {
		return typ
	}
	return 'mut ' + typ
}

// parse_fn_type_param reads parse fn type param input for parser.
fn (mut p Parser) parse_fn_type_param() string {
	mut is_mut := false
	if p.tok == .key_mut {
		is_mut = true
		p.next()
	}
	first := p.parse_type_name_progress()
	if first.len == 0 {
		return first
	}
	if is_mut && first.starts_with('...') {
		p.record_variadic_modifier_diagnostic(first, p.prev_tok_end)
	}
	if p.tok != .comma && p.tok != .rpar && p.tok != .eof && p.can_start_type_name() {
		second := p.parse_type_name_progress()
		if second.len > 0 {
			return fn_type_param_with_mut('${first} ${second}', is_mut)
		}
	}
	return fn_type_param_with_mut(first, is_mut)
}

fn (mut p Parser) record_variadic_modifier_diagnostic(typ string, end int) {
	if p.prefs.is_fmt {
		return
	}
	element_type := typ.trim_string_left('...')
	start := int_max(0, end - element_type.len)
	p.record_diagnostic_span('variadic arguments cannot be `mut`, `shared` or `atomic`', start,
		end)
}

fn (mut p Parser) consume_lifetime_type_param() string {
	if p.tok != .lifetime {
		return ''
	}
	lifetime := p.lit
	p.next()
	p.parsed_lifetime_names << flat.source_type_id(lifetime[1..])
	return lifetime
}

fn (p &Parser) parsed_lifetimes_since(start int) u32 {
	if start == p.parsed_lifetime_names.len {
		return 0
	}
	if start + 1 == p.parsed_lifetime_names.len {
		return p.parsed_lifetime_names[start]
	}
	return flat.source_type_id(p.parsed_lifetime_names[start..].map(flat.source_type_name(it)).join(','))
}

fn lifetime_type_text(lifetime string, typ string) string {
	return if typ.len > 0 { '${lifetime} ${typ}' } else { lifetime }
}

fn (mut p Parser) parse_type_generic_suffix() string {
	if p.tok != .lsbr {
		return ''
	}
	if p.prefs.is_fmt && p.parsing_struct_field_type && p.tok_pos > p.prev_tok_end {
		// In a struct field, a spaced legacy `[attr]` belongs to the field rather
		// than to the preceding type. Attached generic arguments remain type syntax.
		return ''
	}
	if p.parsing_inferred_fixed_array_type {
		// This is the root type suffix immediately before the required literal.
		// Consume a genuine `Foo[T]` suffix only when its matching `]` is followed
		// by another `[`. Otherwise this bracket is the literal itself (`int[[1,
		// 2], [3, 4]]`), not a generic application on `int`.
		p.parsing_inferred_fixed_array_type = false
		if !p.type_suffix_is_followed_by_array_literal() {
			return ''
		}
	}
	pk := p.peek()
	if !token_can_start_type_name(pk) && pk !in [.and, .lifetime] {
		return ''
	}
	p.next() // skip [
	mut params := []string{}
	for p.tok != .rsbr && p.tok != .eof {
		lifetime := p.consume_lifetime_type_param()
		if lifetime.len > 0 {
			if p.prefs.is_fmt {
				params << lifetime
			}
		} else {
			param := p.parse_type_name_bytes()
			if param.len > 0 {
				params << param
			}
		}
		if p.tok == .lcbr {
			mut depth := 1
			p.next()
			for depth > 0 && p.tok != .eof {
				if p.tok == .lcbr {
					depth++
				} else if p.tok == .rcbr {
					depth--
					if depth == 0 {
						p.record_diagnostic_span('unexpected token `}`, expecting `)`', p.tok_pos,
							p.tok_end)
					}
				}
				p.next()
			}
		}
		if p.tok == .comma {
			p.next()
			continue
		}
		break
	}
	p.check(.rsbr)
	if params.len == 0 {
		return ''
	}
	return '[' + params.join(', ') + ']'
}

fn (mut p Parser) parse_struct_field_type() u32 {
	was_parsing := p.parsing_struct_field_type
	p.parsing_struct_field_type = true
	defer {
		p.parsing_struct_field_type = was_parsing
	}
	start := p.span_start()
	mutable_type := p.tok == .key_mut
	if mutable_type {
		if !p.prefs.is_fmt {
			p.record_diagnostic_span('cannot use `mut` on struct field type', p.tok_pos, p.tok_end)
		}
		p.next()
	}
	typ := p.parse_type_name_bytes()
	p.record_inline_sum_type_deprecation(start, p.prev_tok_end)
	return flat.source_type_id(if p.prefs.is_fmt && mutable_type { 'mut ${typ}' } else { typ })
}

fn (mut p Parser) record_inline_sum_type_deprecation(start int, end int) {
	if p.tok != .pipe || p.diagnostics.any(it.message == inline_sum_type_deprecation) {
		return
	}
	p.record_diagnostic_span(inline_sum_type_deprecation, start, end)
}

fn (mut p Parser) record_inline_sum_return_type_diagnostic(typ string, start int) {
	if p.tok != .pipe {
		return
	}
	if typ.starts_with('(') {
		p.record_diagnostic_span('invalid expression: unexpected token `|`', p.tok_pos,
			p.tok_end)
		return
	}
	type_start := if typ.starts_with('?') || typ.starts_with('!') { start + 1 } else { start }
	p.record_inline_sum_type_deprecation(type_start, p.prev_tok_end)
}

fn (p &Parser) type_suffix_is_followed_by_array_literal() bool {
	if p.tok != .lsbr || p.tok_pos < 0 || p.tok_pos >= p.s.src.len {
		return false
	}
	mut look := scanner.new_scanner(p.prefs, .normal)
	look.init(p.s.current_file(), p.s.src)
	look.offset = p.tok_pos
	look.pos = p.tok_pos
	mut depth := 0
	for {
		tok := look.scan()
		if tok == .eof {
			return false
		}
		if tok == .lsbr {
			depth++
		} else if tok == .rsbr {
			depth--
			if depth == 0 {
				mut next := look.scan()
				for next == .semicolon {
					next = look.scan()
				}
				return next == .lsbr
			}
		}
	}
	return false
}

// parse_type_name reads parse type name input for parser.
fn (mut p Parser) parse_type_name() u32 {
	return flat.source_type_id(p.parse_type_name_bytes())
}

fn (mut p Parser) starts_comptime_type() bool {
	if p.tok != .dollar || p.peek() != .name {
		return false
	}
	return p.peek_lit == 'comptime' || p.peek_starts_comptime_fn_call()
}

// peek_starts_comptime_fn_call reports whether the peeked name, after `$`,
// starts a compile-time function call `$name(...)`, `$name[T](...)` or
// `$mod.name(...)`.
fn (mut p Parser) peek_starts_comptime_fn_call() bool {
	if p.peek() != .name || p.peek_lit in comptime_builtin_call_names {
		return false
	}
	mut i := p.peek_end
	for i < p.s.src.len && p.s.src[i] in [` `, `\t`] {
		i++
	}
	return i < p.s.src.len && p.s.src[i] in [`(`, `[`, `.`]
}

// comptime_builtin_call_names are the `$name(...)` forms built into the
// language; any other `$name(...)` calls a compile-time function.
const comptime_builtin_call_names = ['comptime', 'd', 'res', 'env', 'embed_file', 'embed_dir',
	'embed_files', 'vml', 'zero', 'new', 'tmpl', 'html', 'veb', 'if', 'for', 'match', 'compile_error',
	'compile_warn', 'compile_notice', 'dbg', 'pkgconfig', 'struct', 'else']

fn (mut p Parser) parse_type_name_bytes() string {
	start := p.span_start()
	typ := p.parse_type_name_bytes_inner()
	if p.prefs.is_fmt && start >= 0 {
		end := if p.prev_tok_end > start { p.prev_tok_end } else { start }
		p.last_type_span = token.new_span(p.cur_file_id, start, end)
	}
	return typ
}

// record_type_span attaches the last parsed type annotation's source span to `id`.
fn (mut p Parser) record_type_span(id flat.NodeId) {
	if p.prefs.is_fmt && p.last_type_span.is_valid() {
		mut spans := p.a.formatter_type_spans[int(id)] or { []token.Pos{} }
		spans << p.last_type_span
		p.a.formatter_type_spans[int(id)] = spans
	}
}

// record_type_span_pos attaches an explicit type annotation span to `id`.
fn (mut p Parser) record_type_span_pos(id flat.NodeId, span token.Pos) {
	if p.prefs.is_fmt && span.is_valid() {
		mut spans := p.a.formatter_type_spans[int(id)] or { []token.Pos{} }
		spans << span
		p.a.formatter_type_spans[int(id)] = spans
	}
}

// record_name_span_pos retains a declaration's name span when it differs from the
// node's own position.
fn (mut p Parser) record_name_span_pos(id flat.NodeId, span token.Pos) {
	if p.prefs.is_fmt && span.is_valid() {
		p.a.formatter_name_spans[int(id)] = span
	}
}

fn (mut p Parser) parse_type_name_bytes_inner() string {
	if p.starts_comptime_type() {
		start := p.tok_pos
		id := p.parse_comptime_expr()
		if p.prefs.is_fmt {
			return p.s.src[start..p.prev_tok_end]
		}
		if id == flat.empty_node {
			return ''
		}
		// Reuse the inferred-type witness so parallel parsing relocates the
		// expression id together with its enclosing type annotation.
		p.a.nodes[int(id)].value = '__v_comptime_type'
		return 'typeof(__expr_${int(id)})'
	}
	// Lifetime annotation `'a` has no runtime representation. Compiler parsing erases it;
	// formatter parsing retains it while consuming the same tokens.
	lifetime := p.consume_lifetime_type_param()
	if lifetime.len > 0 {
		typ := p.parse_type_name_bytes()
		return if p.prefs.is_fmt { lifetime_type_text(lifetime, typ) } else { typ }
	}
	if p.tok == .name && p.lit == '&' {
		p.next()
		return '&' + p.parse_type_name_bytes()
	}
	if p.tok == .key_mut {
		p.next()
		return fn_type_param_with_mut(p.parse_type_name_bytes(), true)
	}
	// option ?T
	if p.tok == .question {
		p.next()
		inner := p.parse_type_name_bytes()
		if inner.len > 0 {
			return '?' + inner
		}
		return '?'
	}
	// result !T
	if p.tok == .not {
		p.next()
		inner := p.parse_type_name_bytes()
		if inner.len > 0 {
			return '!' + inner
		}
		return '!'
	}
	// pointer &T
	if p.tok == .amp {
		p.next()
		$if !ownership ? {
			if p.parsing_struct_field_type && p.tok == .lsbr && p.peek() == .rsbr && !p.prefs.is_fmt {
				p.record_diagnostic_span('V arrays are already references behind the scenes,\nthere is no need to use a reference to an array (e.g. use `[]string` instead of `&[]string`).\nIf you need to modify an array in a function, use a mutable argument instead: `fn foo(mut s []string) {}`.',
					p.tok_pos, p.tok_end)
			}
		}
		return '&' + p.parse_type_name_bytes()
	}
	if p.tok == .and {
		p.next()
		return '&&' + p.parse_type_name_bytes()
	}
	// variadic ...T
	if p.tok == .ellipsis {
		p.next()
		return '...' + p.parse_type_name_bytes()
	}
	if p.tok == .key_typeof {
		start := p.tok_pos
		saved_type_context := p.inside_array_init_type_expr
		p.inside_array_init_type_expr = true
		typeof_id := p.typeof_expr()
		p.inside_array_init_type_expr = saved_type_context
		if p.tok == .dot && p.peek() == .name && p.peek_lit in ['element_type', 'key_type',
			'payload_type', 'pointee_type', 'return_type', 'value_type'] {
			p.next()
			p.next()
		} else if !p.prefs.is_fmt {
			// `typeof(expr)` used as a type names the type of `expr`, resolved in the
			// lexical scope the type is written in (like C++ `decltype`): code
			// generators can declare closures and containers of inferred types.
			// vfmt keeps the source spelling, and `typeof(Type)` keeps naming a type.
			typeof_node := p.a.node(typeof_id)
			if typeof_node.children_count == 1 {
				inner_id := p.a.child(typeof_node, 0)
				inner := p.a.node(inner_id)
				if inner.kind != .ident || !parser_name_can_start_pointer_type(inner.value) {
					return 'typeof(__expr_' + int(inner_id).str() + ')'
				}
			}
		}
		if p.tok_pos > start && p.tok_pos <= p.s.src.len {
			return p.s.src[start..p.tok_pos].trim_space()
		}
		return 'typeof'
	}
	// array []T or fixed [N]T
	if p.tok == .lsbr {
		array_start := p.span_start()
		p.next()
		if p.tok == .rsbr {
			p.next()
			elem := p.parse_type_name_bytes()
			if packed := p.packed_array_type('', elem, array_start) { return packed }
			return '[]' + elem
		}
		// fixed array [N]T — the size may be a const expression (`[segs + 1]f32`),
		// not just a single token, so parse the whole expression and recover its
		// source text when it is not a plain literal (mirrors the array-literal path).
		size_start := p.tok_pos
		size_node := p.expr(.lowest)
		size_end := p.tok_pos
		if p.parsing_struct_field_type && p.tok !in [.rsbr, .eof] {
			p.record_diagnostic('expected `]` after fixed array size', size_end)
		}
		p.check(.rsbr)
		size_str := p.fixed_array_size_text(size_node, size_start, size_end)
		elem := p.parse_type_name_bytes()
		if packed := p.packed_array_type(size_str, elem, array_start) { return packed }
		return '[${size_str}]' + elem
	}
	// multi-return (T, U)
	if p.tok == .lpar {
		p.next()
		mut type_list := []string{}
		type_list << p.parse_type_name_bytes()
		for p.tok == .comma {
			p.next()
			type_list << p.parse_type_name_bytes()
		}
		// Generic lookahead can also reach this branch for a parenthesized array size.
		// A closing brace cannot continue either a type or a size expression.
		if p.tok == .rcbr {
			p.record_diagnostic('expected `)` after parenthesized type', p.tok_pos)
		}
		p.check(.rpar)
		// A single type in parentheses is a grouped type, not a one-element
		// multi-return: `?([]u64)` means `?[]u64`. Keeping the parentheses in the
		// type text made the checker look for a type literally named `([]u64)`,
		// so the option unwrapped to something with no `len` and no index.
		if type_list.len == 1 && type_list[0].len > 0 {
			return type_list[0]
		}
		return '(' + type_list.join(', ') + ')'
	}
	// function type fn(T) U
	if p.tok == .key_fn {
		p.next()
		if p.tok != .lpar {
			return 'fn'
		}
		p.next()
		mut ptypes := []string{}
		for p.tok != .rpar && p.tok != .eof {
			typ := p.parse_fn_type_param()
			if typ.len > 0 {
				ptypes << typ
			}
			// V has no default parameter values: diagnose `=` here instead
			// of silently dropping the default from the type.
			if p.tok == .assign {
				p.record_diagnostic_span('default parameter values are not supported', p.tok_pos,
					p.tok_end)
				p.next()
				if p.tok !in [.comma, .rpar, .eof] {
					p.expr(.lowest)
				}
			}
			if p.tok == .comma {
				p.next()
			}
		}
		p.check(.rpar)
		mut ret := ''
		if p.can_start_type_name() {
			ret = p.parse_type_name_bytes()
		}
		if ret.len > 0 {
			return 'fn(${ptypes.join(', ')}) ${ret}'
		}
		return 'fn(${ptypes.join(', ')})'
	}
	// atomic / shared modifier
	if p.tok == .key_atomic || p.tok == .key_shared {
		modifier := p.lit
		p.next()
		return '${modifier} ' + p.parse_type_name_bytes()
	}
	// nil type
	if p.tok == .key_nil {
		p.next()
		return 'nil'
	}
	// none type
	if p.tok == .key_none {
		p.next()
		return 'none'
	}
	// struct type (inline/anonymous)
	if p.tok == .key_struct {
		return p.parse_anonymous_struct_type()
	}
	if p.tok == .key_union {
		return p.parse_anonymous_union_type()
	}
	// name
	mut name := ''
	if p.tok == .name {
		name_start := p.tok_pos
		name_end := p.tok_end
		name = p.lit
		p.next()
		// map[K]V
		if name == 'map' {
			if p.tok == .lsbr {
				key := p.parse_map_key_type()
				if !p.can_start_type_name() {
					p.record_diagnostic('expecting type declaration', p.tok_pos)
				}
				val := p.parse_type_name_bytes()
				return 'map[${key}]${val}'
			}
			if !p.prefs.is_fmt && !p.internal_collection_types_allowed() {
				p.record_diagnostic_span('cannot use the map type without key and value definition',
					name_start, name_end)
			}
		}
		if name == 'array' && !p.prefs.is_fmt && !p.internal_collection_types_allowed() {
			p.record_diagnostic_span('`array` is an internal type, it cannot be used directly. Use `[]int`, `[]Foo` etc',
				name_start, name_end)
		}
		// chan T
		if name == 'chan' {
			if p.tok == .name || p.tok == .amp || p.tok == .lsbr || p.tok == .question
				|| p.tok == .not || p.tok == .key_mut {
				elem := p.parse_type_name_bytes()
				return 'chan ${elem}'
			}
			if !p.prefs.is_fmt {
				p.record_diagnostic_span('`chan` has no type specified. Use `chan Type` instead of `chan`',
					name_start, name_end)
			}
			return 'chan'
		}
		// thread T
		if name == 'thread' {
			if p.tok == .name || p.tok == .amp || p.tok == .lsbr || p.tok == .lpar
				|| p.tok == .question || p.tok == .not || p.tok == .key_fn {
				elem := p.parse_type_name_bytes()
				return 'thread ${elem}'
			}
			return 'thread'
		}
		// qualified: mod.Type or invalid full module paths such as mod.submod.Type.
		// Preserve every segment so the checker can point at the complete module qualifier.
		for p.tok == .dot {
			p.next()
			if p.tok == .name {
				if p.prefs.is_fmt || p.lit != 'typ' {
					name += '.' + p.lit
				}
				p.next()
			} else {
				break
			}
		}
		// generic: Type[T, U]
		name = p.canonical_integer_type(name, name_start, name_end)
		name += p.parse_type_generic_suffix()
		name = p.resolve_local_type_name(name)
	}
	return name
}

fn (p &Parser) internal_collection_types_allowed() bool {
	return p.cur_module in ['builtin', 'os', 'strconv', 'sync']
}

fn (mut p Parser) diagnose_map_second_key(key string) {
	if p.tok != .lsbr {
		return
	}
	second_open := p.tok_pos
	second_close := p.s.src.index_after(']', second_open) or { -1 }
	mut after_second := second_close + 1
	for after_second > 0 && after_second < p.s.src.len
		&& p.s.src[after_second] in [` `, `\t`] {
		after_second++
	}
	if second_close <= second_open + 1 || after_second >= p.s.src.len
		|| p.s.src[after_second] != `{` {
		return
	}
	mut key_start := second_open + 1
	for key_start < second_close && p.s.src[key_start] in [` `, `\t`] {
		key_start++
	}
	second_key := p.s.src[key_start..second_close].trim_space()
	p.record_diagnostic_span('maps can only have a single key. To declare a map use `map[${key}]${second_key}{}` instead',
		key_start, key_start + second_key.len)
}

// A literal supplies only the active member; contextual checking may later replace
// this inferred shape with the full anonymous union declared by its field or parameter.
fn (mut p Parser) anonymous_union_type_for_literal(init flat.Node) ?u32 {
	mut field_names := []string{cap: int(init.children_count)}
	mut field_types := []u32{cap: int(init.children_count)}
	mut field_positions := []token.Pos{cap: int(init.children_count)}
	for i in 0 .. init.children_count {
		field := p.a.child_node(&init, i)
		if field.kind != .field_init || field.value.len == 0 || field.children_count != 1 {
			return none
		}
		value := p.a.child_node(field, 0)
		typ := p.infer_anonymous_struct_literal_type(value) or { return none }
		field_names << field.value
		field_types << typ
		field_positions << field.pos
	}
	// An empty literal needs the complete type from its context, when one exists.
	if init.children_count == 0 { return none }
	if candidates := p.anonymous_union_types.typed_candidates(field_names, field_types) {
		for candidate in candidates {
			if p.a.contextual_anon_struct_types[candidate]
				&& flat.source_type_query(candidate).has(.anon_union_prefix) {
				return candidate
			}
		}
	}
	mut fields := []flat.NodeId{cap: field_names.len}
	for i, name in field_names {
		fields << p.a.add_node(flat.Node{
			kind:  .field_decl
			value: name
			typ:   field_types[i]
			pos:   field_positions[i]
		})
	}
	return p.register_anonymous_aggregate_type(fields, field_names, field_types, true, true, -1, false)
}

fn (mut p Parser) anonymous_struct_type_for_literal(init flat.Node) ?u32 {
	mut field_names := []string{cap: int(init.children_count)}
	mut field_types := []u32{cap: int(init.children_count)}
	mut can_infer_types := true
	for i in 0 .. init.children_count {
		field := p.a.child_node(&init, i)
		if field.kind != .field_init || field.value.len == 0 || field.children_count == 0 {
			return none
		}
		value := p.a.child_node(field, 0)
		field_type := p.infer_anonymous_struct_literal_type(value) or {
			can_infer_types = false
			u32(0)
		}
		field_names << field.value
		field_types << field_type
	}
	if can_infer_types {
		if candidates := p.anonymous_struct_types.typed_candidates(field_names, field_types) {
			if candidates.len == 1 {
				if declared_candidates := p.anonymous_struct_types.name_candidates(field_names) {
					if declared_candidates.len > 1 && candidates[0] in declared_candidates {
						return none
					}
				}
				return candidates[0]
			}
			return none
		}
		if _ := p.anonymous_struct_types.name_candidates(field_names) {
			return none
		}
		mut ids := []flat.NodeId{cap: field_names.len}
		for i, field_name in field_names {
			ids << p.a.add_node(flat.Node{
				kind:  .field_decl
				value: field_name
				typ:   field_types[i]
			})
		}
		return p.register_anonymous_aggregate_type(ids, field_names, field_types, true, false, -1, false)
	}
	if candidates := p.anonymous_struct_types.name_candidates(field_names) {
		if candidates.len == 1
			&& p.anonymous_struct_literal_matches_candidate(init, field_names, candidates[0]) {
			return candidates[0]
		}
		return none
	}
	return none
}

fn (mut p Parser) create_anonymous_struct_type_for_literal(init flat.Node) ?u32 {
	mut field_names := []string{cap: int(init.children_count)}
	mut field_types := []u32{cap: int(init.children_count)}
	mut field_positions := []token.Pos{cap: int(init.children_count)}
	for i in 0 .. init.children_count {
		field := p.a.child_node(&init, i)
		if field.kind != .field_init || field.value.len == 0 || field.children_count == 0 {
			return none
		}
		value := p.a.child_node(field, 0)
		field_type := p.infer_anonymous_struct_literal_type(value) or { return none }
		field_names << field.value
		field_types << field_type
		field_positions << field.pos
	}
	if p.anonymous_struct_literal_has_contextual_candidate(init, field_names) {
		return none
	}
	return p.register_anonymous_struct_type(field_names, field_types, field_positions, false)
}

fn (p &Parser) anonymous_struct_literal_has_contextual_candidate(init flat.Node, field_names []string) bool {
	candidates := p.anonymous_struct_types.name_candidates(field_names) or {
		return false
	}
	if candidates.len <= 1 {
		return false
	}
	for candidate in candidates {
		if p.anonymous_struct_literal_matches_candidate(init, field_names, candidate) {
			return true
		}
	}
	return false
}

fn (p &Parser) anonymous_struct_literal_matches_candidate(init flat.Node, field_names []string, candidate_id u32) bool {
	field_types := p.anonymous_struct_candidate_field_types(candidate_id, field_names) or {
		return false
	}
	for i in 0 .. init.children_count {
		field := p.a.child_node(&init, i)
		if field.children_count == 0 || i >= field_types.len {
			return false
		}
		value := p.a.child_node(field, 0)
		expected := field_types[i]
		if anonymous_struct_untyped_numeric_literal_matches(value, expected) {
			continue
		}
		actual := p.infer_anonymous_struct_literal_type(value) or { continue }
		if actual != expected {
			return false
		}
	}
	return true
}

fn (p &Parser) anonymous_struct_candidate_field_types(candidate_id u32, field_names []string) ?[]u32 {
	candidate := flat.source_type_name(candidate_id)
	for node in p.a.nodes {
		if node.kind != .struct_decl || node.value != candidate {
			continue
		}
		mut types_by_name := map[string]u32{}
		for i in 0 .. node.children_count {
			field := p.a.child_node(&node, i)
			if field.kind == .field_decl && field.value.len > 0 {
				types_by_name[field.value] = field.typ
			}
		}
		mut field_types := []u32{cap: field_names.len}
		for name in field_names {
			field_types << types_by_name[name] or { return none }
		}
		return field_types
	}
	return none
}

fn anonymous_struct_untyped_numeric_literal_matches(value flat.Node, expected u32) bool {
	if value.kind == .int_literal {
		return expected in [flat.source_type_int, flat.source_type_i8, flat.source_type_i16,
			flat.source_type_i32, flat.source_type_i64, flat.source_type_isize, flat.source_type_u8,
			flat.source_type_u16, flat.source_type_u32, flat.source_type_u64, flat.source_type_uint,
			flat.source_type_usize, flat.source_type_f32, flat.source_type_f64]
	}
	if value.kind == .float_literal {
		return expected in [flat.source_type_f32, flat.source_type_f64]
	}
	return false
}

fn (mut p Parser) create_anonymous_struct_type_from_type_init(init flat.Node) ?u32 {
	if init.children_count == 0 || int(init.children_count) % 2 != 0 {
		return none
	}
	mut field_names := []string{cap: int(init.children_count) / 2}
	mut field_types := []u32{cap: int(init.children_count) / 2}
	mut field_positions := []token.Pos{cap: int(init.children_count) / 2}
	mut i := 0
	for i < init.children_count {
		field_name_node := p.anonymous_type_init_positional_ident(init, i) or { return none }
		field_type_node := p.anonymous_type_init_positional_ident(init, i + 1) or { return none }
		field_names << field_name_node.value
		field_types << p.resolve_local_type_id(field_type_node.source_value_id())
		field_positions << field_name_node.pos
		i += 2
	}
	return p.register_anonymous_struct_type(field_names, field_types, field_positions, true)
}

fn (p &Parser) anonymous_type_init_positional_ident(init flat.Node, idx int) ?flat.Node {
	field := p.a.child_node(&init, idx)
	if field.kind != .field_init || field.value.len != 0 || field.children_count != 1 {
		return none
	}
	child := p.a.child_node(field, 0)
	if child.kind != .ident || child.source_value_id() == 0 {
		return none
	}
	return *child
}

fn (mut p Parser) register_anonymous_struct_type(field_names []string, field_types []u32, field_positions []token.Pos, allow_name_shape bool) ?u32 {
	if field_names.len == 0 || field_names.len != field_types.len
		|| field_names.len != field_positions.len {
		return none
	}
	for name in field_names {
		if name.len == 0 {
			return none
		}
	}
	if candidates := p.anonymous_struct_types.typed_candidates(field_names, field_types) {
		if candidates.len == 1 {
			return candidates[0]
		}
	}
	mut ids := []flat.NodeId{cap: field_names.len}
	for i, field_name in field_names {
		field_id := p.a.add_node(flat.Node{
			kind:  .field_decl
			value: field_name
			typ:   field_types[i]
			pos:   field_positions[i]
		})
		p.apply_field_meta(field_id, true, false, false, false, []string{}, false)
		ids << field_id
	}
	return p.register_anonymous_aggregate_type(ids, field_names, field_types, !allow_name_shape, false, -1, false)
}

fn (p &Parser) infer_anonymous_struct_literal_type(node flat.Node) ?u32 {
	if node.typ != 0 {
		return node.typ
	}
	match node.kind {
		.string_literal {
			return flat.source_type_string
		}
		.int_literal {
			return flat.source_type_int
		}
		.float_literal {
			return flat.source_type_f64
		}
		.bool_literal {
			return flat.source_type_bool
		}
		.char_literal {
			return if node.value.starts_with('c:') {
				flat.source_type_id('&u8')
			} else {
				flat.source_type_rune
			}
		}
		.struct_init {
			if node.source_value_id() != 0
				&& node.source_value_id() !in [flat.source_type_id('struct'),
					flat.source_type_id('union')] {
				return node.source_value_id()
			}
		}
		.array_literal {
			if node.children_count == 0 {
				return flat.source_type_id('[]void')
			}
			elem := p.infer_anonymous_struct_literal_type(p.a.child_node(&node, 0)) or {
				return none
			}
			return flat.source_type_composition_one(.array, elem)
		}
		.prefix {
			if node.op == .amp && node.children_count == 1 {
				inner := p.infer_anonymous_struct_literal_type(p.a.child_node(&node, 0)) or {
					return none
				}
				return flat.source_type_composition_one(.pointer, inner)
			}
		}
		.none_expr {
			return flat.source_type_id('?void')
		}
		else {}
	}

	return none
}

fn (p &Parser) anonymous_struct_literal_field_type(value_id flat.NodeId) ?u32 {
	if int(value_id) < 0 || int(value_id) >= p.a.nodes.len {
		return none
	}
	node := p.a.nodes[int(value_id)]
	match node.kind {
		.int_literal {
			return flat.source_type_int
		}
		.float_literal {
			return flat.source_type_f64
		}
		.bool_literal {
			return flat.source_type_bool
		}
		.char_literal {
			return if node.value.starts_with('c:') {
				flat.source_type_id('&u8')
			} else {
				flat.source_type_rune
			}
		}
		.string_literal {
			return flat.source_type_string
		}
		.struct_init, .array_init, .map_init, .cast_expr {
			if node.source_value_id() != 0 {
				return node.source_value_id()
			}
			if node.typ != 0 {
				return node.typ
			}
		}
		.paren {
			if node.children_count == 1 {
				return p.anonymous_struct_literal_field_type(p.a.child(&node, 0))
			}
		}
		else {}
	}

	return none
}

fn (mut p Parser) parse_anonymous_struct_type() string {
	return flat.source_type_name(p.parse_anonymous_aggregate_type(false, false))
}

fn (mut p Parser) parse_anonymous_union_type() string {
	return flat.source_type_name(p.parse_anonymous_aggregate_type(true, false))
}

fn (mut p Parser) parse_anonymous_aggregate_type(is_union bool, is_pub bool) u32 {
	aggregate_start := p.span_start()
	p.next() // skip `struct`
	if p.tok != .lcbr {
		return flat.source_type_id(if is_union { 'union' } else { 'struct' })
	}
	p.next()
	mut ids := []flat.NodeId{}
	mut field_names := []string{}
	mut field_types := []u32{}
	mut sect_is_pub := false
	mut sect_is_mut := false
	mut sect_is_global := false
	for p.tok != .rcbr && p.tok != .eof {
		if p.tok == .semicolon || p.tok == .comma {
			p.next()
			continue
		}
		if p.tok == .key_pub && p.peek() in [.colon, .key_mut] {
			p.next()
			sect_is_pub = true
			sect_is_mut = false
			sect_is_global = false
			if p.tok == .key_mut {
				sect_is_mut = true
				p.next()
			}
			if p.tok == .colon {
				p.next()
			}
			continue
		}
		if p.tok == .key_mut && p.peek() == .colon {
			p.next()
			p.next()
			sect_is_pub = false
			sect_is_mut = true
			sect_is_global = false
			continue
		}
		if p.tok == .key_global && p.peek() == .colon {
			p.next()
			p.next()
			sect_is_pub = true
			sect_is_mut = true
			sect_is_global = true
			continue
		}
		mut field_is_volatile := false
		if p.tok == .key_volatile {
			saved_s := p.s
			saved_tok := p.tok
			saved_lit := p.lit
			saved_tok_pos := p.tok_pos
			saved_peek_tok := p.peek_tok
			saved_peek_lit := p.peek_lit
			saved_peek_pos := p.peek_pos
			saved_peek_end := p.peek_end
			saved_has_peek := p.has_peek
			p.next()
			volatile_is_field_name := p.peek() in [.semicolon, .rcbr, .assign, .attribute]
			p.s = saved_s
			p.tok = saved_tok
			p.lit = saved_lit
			p.tok_pos = saved_tok_pos
			p.peek_tok = saved_peek_tok
			p.peek_lit = saved_peek_lit
			p.peek_pos = saved_peek_pos
			p.peek_end = saved_peek_end
			p.has_peek = saved_has_peek
			if !volatile_is_field_name {
				field_is_volatile = true
				p.next()
			}
		}
		if p.tok != .name && !p.tok.is_keyword() {
			p.next()
			continue
		}
		field_start := p.span_start()
		field_name := p.expect_name_or_keyword()
		// Grouped fields use one trailing type for every preceding name:
		// `struct { x, y int }`.
		if p.tok == .comma {
			mut names := []string{cap: 2}
			mut name_starts := []int{cap: 2}
			names << field_name
			name_starts << field_start
			for p.tok == .comma {
				p.next()
				name_starts << p.span_start()
				names << p.expect_name_or_keyword()
			}
			field_type := p.parse_type_name()
			field_type_span := p.last_type_span
			mut attrs := []string{}
			mut attr_kinds := []int{}
			if p.tok == .attribute || p.tok == .lsbr {
				parsed := p.parse_field_attrs_with_kinds()
				attrs << parsed.attrs
				attr_kinds << parsed.kinds
			}
			if field_is_volatile {
				attrs << '__v_volatile_field'
				attr_kinds << 0
			}
			for index, name in names {
				fid := p.add_node(flat.Node{
					kind:  .field_decl
					value: name
					typ:   field_type
					pos:   p.span_to(name_starts[index])
				})
				p.record_type_span_pos(fid, field_type_span)
				p.apply_field_meta_with_kinds(fid, sect_is_mut || !is_union, sect_is_pub, sect_is_global,
					false, attrs, attr_kinds, false)
				ids << fid
				field_names << name
				field_types << field_type
			}
			if p.tok == .semicolon || p.tok == .comma {
				p.next()
			}
			continue
		}
		field_type := p.parse_type_name()
		field_type_span := p.last_type_span
		mut default_id := flat.empty_node
		if p.tok == .assign {
			p.next()
			default_id = p.expr_with_context(.lowest, true)
		}
		mut children_start := 0
		mut children_count := 0
		if int(default_id) >= 0 {
			children_start = p.add_child(default_id)
			children_count = 1
		}
		fid := p.add_node(flat.Node{
			kind:           .field_decl
			value:          field_name
			typ:            field_type
			pos:            p.span_to(field_start)
			children_start: children_start
			children_count: flat.child_count(children_count)
		})
		p.record_type_span_pos(fid, field_type_span)
		if p.tok == .attribute || p.tok == .lsbr {
			parsed := p.parse_field_attrs_with_kinds()
			mut attrs := parsed.attrs.clone()
			mut attr_kinds := parsed.kinds.clone()
			if field_is_volatile {
				attrs << '__v_volatile_field'
				attr_kinds << 0
			}
			p.apply_field_meta_with_kinds(fid, sect_is_mut || !is_union, sect_is_pub, sect_is_global,
				false, attrs, attr_kinds, false)
		} else {
			p.apply_field_meta(fid, sect_is_mut || !is_union, sect_is_pub, sect_is_global, false, if field_is_volatile {
				[
					'__v_volatile_field',
				]
			} else {
				[]string{}
			}, false)
		}
		ids << fid
		field_names << field_name
		field_types << field_type
		if p.tok == .semicolon || p.tok == .comma {
			p.next()
		}
	}
	p.check(.rcbr)
	return p.register_anonymous_aggregate_type(ids, field_names, field_types, false, is_union, aggregate_start, is_pub)
}

fn (mut p Parser) register_anonymous_aggregate_type(ids []flat.NodeId, field_names []string, field_types []u32, inferred bool, is_union bool, aggregate_start int, is_pub bool) u32 {
	p.anonymous_struct_count++
	name_prefix := if is_union { 'AnonUnion' } else { 'AnonStruct' }
	name := '${name_prefix}_${p.anonymous_aggregate_file_scope()}_${p.anonymous_struct_count}'
	name_id := flat.source_type_id(name)
	p.a.synthesized_anon_struct_types[name_id] = true
	if inferred {
		// Synthesized to type a `struct { ... }` literal, not to declare a field. The
		// literal's type is whatever the context expects, so this name only stands in for
		// it; the checker uses that to tell such an initializer apart from an attempt to
		// name another module's anonymous declaration outright.
		p.a.contextual_anon_struct_types[name_id] = true
	}
	// Capture only parameters used by this layout, in declaration order.
	// A reference to the anonymous type is then a normal generic application.
	mut params := []string{}
	mut instance_id := name_id
	if p.inside_type_fn && !p.prefs.is_fmt && p.cur_fn_generic_params.len > 0 && !inferred {
		mut parts := [name_id]
		for param in p.cur_fn_generic_params {
			param_id := flat.source_type_id(param)
			if field_types.any(flat.source_type_contains_word(it, param_id)) {
				params << param
				parts << param_id
			}
		}
		if params.len > 0 {
			instance_id = flat.source_type_composition(.generic, parts)
			p.a.synthesized_anon_struct_types[instance_id] = true
		}
	}
	start := p.add_children(ids)
	decl_id := p.add_node(flat.Node{
		kind:           .struct_decl
		payload:        flat.node_payload(params)
		op:             if is_pub { .arrow } else { .none }
		value:          name
		typ:            (if p.parsing_c_struct_fields {
			if is_union {
				flat.source_type_id('union,c_anon')
			} else {
				flat.source_type_id('c_anon')
			}
		} else if is_union {
			flat.source_type_id('union')
		} else {
			u32(0)
		})
		pos:            if aggregate_start >= 0 {
			p.span_to(aggregate_start)
		} else {
			p.current_pos()
		}
		children_start: start
		children_count: flat.child_count(ids.len)
	})
	if p.prefs.is_fmt && aggregate_start >= 0 {
		source_start := clamp_source_offset(aggregate_start, p.s.src.len)
		source_end := clamp_source_offset(p.prev_tok_end, p.s.src.len)
		if source_end >= source_start {
			p.a.formatter_sources[int(decl_id)] = p.s.src[source_start..source_end].clone()
		}
	}
	// The file-wide literal lookup cannot reuse unbound function parameters.
	if instance_id != name_id {
		return instance_id
	}
	if is_union {
		p.anonymous_union_types.append_typed(field_names, field_types, name_id)
		if !inferred {
			p.anonymous_union_types.append_declared(field_names, name_id)
		}
	} else {
		p.anonymous_struct_types.append_typed(field_names, field_types, name_id)
		if !inferred {
			p.anonymous_struct_types.append_declared(field_names, name_id)
		}
	}
	return name_id
}

// anonymous_aggregate_file_scope returns the part of the generated names of the current file's
// anonymous structs and unions that tells them apart from those of other files. It is the
// file's path relative to the V root, the project root or the module search path that
// contains it, so the generated C does not depend on where the sources are checked out. A
// module's files share one directory, so its names stay unique; the C names add the module.
fn (mut p Parser) anonymous_aggregate_file_scope() string {
	if p.anonymous_aggregate_scope_file == p.cur_file && p.anonymous_aggregate_scope.len > 0 {
		return p.anonymous_aggregate_scope
	}
	p.anonymous_aggregate_scope_file = p.cur_file
	p.anonymous_aggregate_scope = local_type_scope_part(anonymous_aggregate_relative_path(p.cur_file,
		p.prefs))
	return p.anonymous_aggregate_scope
}

// anonymous_aggregate_relative_path returns `path` relative to the first root of `prefs`
// that contains it, with `/` separators. A file under no root gets its file name and a
// hash of its full path, as files of one module can be in different directories.
fn anonymous_aggregate_relative_path(path string, prefs &pref.Preferences) string {
	if path.len == 0 {
		return path
	}
	real := os.real_path(path).replace('\\', '/')
	mut roots := []string{cap: prefs.module_search_paths.len + 2}
	roots << prefs.vroot
	roots << prefs.module_resolution_root
	roots << prefs.module_search_paths
	for root in roots {
		if root.len == 0 {
			continue
		}
		clean_root := os.real_path(root).replace('\\', '/').trim_right('/')
		if clean_root.len > 0 && real.len > clean_root.len + 1 && real.starts_with(clean_root)
			&& real[clean_root.len] == `/` {
			return real[clean_root.len + 1..]
		}
	}
	mut hash := u32(2166136261)
	for ch in real {
		hash = (hash ^ u32(ch)) * 16777619
	}
	return '${os.file_name(real)}_${hash:08x}'
}

fn (p &Parser) current_local_type_scope() string {
	if p.local_type_scopes.len == 0 {
		return ''
	}
	return p.local_type_scopes[p.local_type_scopes.len - 1].name
}

fn (mut p Parser) push_local_type_scope(scope string) {
	if scope.len > 0 {
		$if autofree ? {
			p.local_type_scopes << LocalTypeScope{ name: scope.clone() }
		} $else {
			p.local_type_scopes << LocalTypeScope{ name: scope }
		}
	}
}

fn (mut p Parser) pop_local_type_scope() {
	if p.local_type_scopes.len > 0 {
		p.local_type_scopes.delete_last()
	}
}

fn (p &Parser) fn_literal_local_type_scope(fn_start int) string {
	mut base := p.current_local_type_scope()
	if base.len == 0 {
		base = p.cur_fn
	}
	if base.len == 0 {
		base = 'fn_literal'
	}
	return '${base}__fn_literal_${fn_start}'
}

fn (p &Parser) block_local_type_scope(block_start int) string {
	base := p.current_local_type_scope()
	if base.len == 0 {
		return ''
	}
	return '${base}__block_${block_start}'
}

fn (p &Parser) local_type_key_for_scope(scope string, name string) string {
	if scope.len == 0 || name.len == 0 {
		return ''
	}
	return '${p.cur_file}\n${p.cur_module}\n${scope}\n${name}'
}

fn (mut p Parser) declare_local_type_name(name string, scope string) string {
	if scope.len == 0 || name.len == 0 || name.contains('.') {
		return name
	}
	key := p.local_type_key_for_scope(scope, name)
	if mapped := p.local_type_names.get(key) {
		return mapped
	}
	local_name := local_type_decl_name_for_scope(name, scope)
	p.local_type_names.set(key, local_name)
	return local_name
}

fn local_type_decl_name_for_scope(name string, scope string) string {
	return '${name}@local@${local_type_scope_part(scope)}'
}

fn (mut p Parser) predeclare_local_type_names_in_block(open_brace_pos int) {
	if !p.may_have_local_types {
		return
	}
	scope := p.current_local_type_scope()
	if scope.len == 0 || open_brace_pos < 0 || open_brace_pos >= p.s.src.len {
		return
	}
	if !p.local_type_decls_indexed {
		p.index_local_type_declarations()
	}
	for name in p.local_type_decls_by_block[open_brace_pos] {
		p.declare_local_type_name(name, scope)
	}
}

// Index raw lexical blocks once. Forward declarations in a block must not see
// names from its nested blocks, and the scanner owns string/comment boundaries.
@[direct_array_access]
fn (mut p Parser) index_local_type_declarations() {
	p.local_type_decls_indexed = true
	mut s := scanner.new_scanner(p.prefs, .normal)
	s.init(p.s.current_file(), p.s.src)
	mut blocks := []int{}
	mut expecting_name := false
	mut name := ''
	mut block := -1
	for {
		if !expecting_name && name.len == 0 && !s.in_str_incomplete && !s.in_str_inter {
			// Only braces and declaration keywords matter here. Skip ordinary
			// expressions without asking the scanner to classify every token.
			src := s.src
			src_len := src.len
			mut off := s.offset
			for off < src_len {
				class := local_type_skim_classes[src[off]]
				if class == 0 {
					off++
					continue
				}
				if class == skim_stop {
					break
				}
				if class == skim_quote_prefix {
					if off + 1 < src_len && (src[off + 1] == `'` || src[off + 1] == `"`) {
						break
					}
				} else if (class == skim_struct_start && off + 6 <= src_len && src[off + 1] == `t`
					&& src[off + 2] == `r` && src[off + 3] == `u` && src[off + 4] == `c`
					&& src[off + 5] == `t`) || (class == skim_union_start && off + 5 <= src_len
					&& src[off + 1] == `n` && src[off + 2] == `i` && src[off + 3] == `o`
					&& src[off + 4] == `n`) {
					prev := if off > 0 { src[off - 1] } else { u8(0) }
					if !prev.is_alnum() && prev != `_` && prev < 128 {
						break
					}
				}
				off++
			}
			s.offset = off
		}
		tok := s.scan()
		if name.len > 0 {
			if tok != .dot {
				p.local_type_decls_by_block[block] << name
			}
			name = ''
		}
		if expecting_name {
			if tok == .name {
				name = s.lit
			}
			expecting_name = false
		}
		if tok == .eof {
			return
		}
		if tok == .lcbr {
			blocks << s.pos
		} else if tok == .rcbr {
			if blocks.len > 0 {
				blocks.delete_last()
			}
		} else if tok in [.key_struct, .key_union] && blocks.len > 0 {
			block = blocks.last()
			expecting_name = true
		}
	}
}

// resolve_local_type_id retains known type identities across local alias resolution.
fn (p &Parser) resolve_local_type_id(name_id u32) u32 {
	if p.local_type_names.ids.len == 0 || p.local_type_scopes.len == 0 || name_id == 0 {
		return name_id
	}
	syntax := flat.source_type_syntax(name_id)
	base := syntax.generic_base()
	if flat.source_type_shape(base).has(.dotted) {
		return name_id
	}
	for i := p.local_type_scopes.len - 1; i >= 0; i-- {
		scope := p.local_type_scopes[i].name
		if mapped := p.local_type_names.type_id(p.local_type_key_for_scope(scope, flat.source_type_name(base))) {
			if !flat.source_type_shape(name_id).has(.bracketed) {
				return mapped
			}
			if mapped == base {
				return name_id
			}
			return flat.source_type_composition_two(.concat, mapped, syntax.bracket_from())
		}
	}
	return name_id
}

fn (p &Parser) resolve_local_type_name(name string) string {
	if p.local_type_names.ids.len == 0 || p.local_type_scopes.len == 0 || name.len == 0 {
		return name
	}
	return flat.source_type_name(p.resolve_local_type_id(flat.source_type_id(name)))
}

fn local_type_scope_part(name string) string {
	mut out := strings.new_builder(name.len)
	for ch in name {
		if (ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`) || (ch >= `0` && ch <= `9`) {
			out.write_rune(ch)
		} else if ch == `_` {
			out.write_string('_u')
		} else {
			out.write_string('_x')
			out.write_string(int(ch).hex())
			out.write_u8(`_`)
		}
	}
	return out.str()
}

// ==================== helpers ====================

// strip_quotes supports strip quotes handling for parser.
fn strip_quotes(s string) string {
	mut raw := s
	is_raw := s.len >= 3 && s[0] == `r`
	is_js := s.len >= 4 && s.starts_with('js')
	if is_raw {
		raw = s[1..]
	} else if is_js {
		raw = s[2..]
	}
	if raw.len >= 2 && ((raw[0] == `'` && raw[raw.len - 1] == `'`)
		|| (raw[0] == `"` && raw[raw.len - 1] == `"`)) {
		raw = raw[1..raw.len - 1]
	} else if raw.len >= 1 && (raw[0] == `'` || raw[0] == `"`) {
		raw = raw[1..]
	}
	if is_raw {
		return raw
	}
	return unescape_string(raw)
}

fn string_literal_flags(value string) u8 {
	return if value.contains(r'${') { flat.node_flag_literal_interpolation_text } else { 0 }
}

fn strip_interp_start_quotes(s string) string {
	mut raw := s
	is_raw := s.len >= 3 && s[0] == `r`
	is_js := s.len >= 4 && s.starts_with('js')
	if is_raw {
		raw = s[1..]
	} else if is_js {
		raw = s[2..]
	}
	if raw.len >= 1 && (raw[0] == `'` || raw[0] == `"`) {
		raw = raw[1..]
	}
	if is_raw {
		return raw
	}
	return unescape_string(raw)
}

fn strip_interp_quotes(s string, quote u8) string {
	mut raw := s
	mut trailing_backslashes := 0
	mut i := raw.len - 2
	for i >= 0 && raw[i] == `\\` {
		trailing_backslashes++
		i--
	}
	if raw.len >= 1 && raw[raw.len - 1] == quote && trailing_backslashes % 2 == 0 {
		raw = raw[..raw.len - 1]
	}
	return unescape_string(raw)
}

fn unescape_string(s string) string {
	if !s.contains('\\') {
		return s
	}
	mut buf := unsafe { malloc(s.len + 1) }
	mut j := 0
	mut i := 0
	for i < s.len {
		if s[i] == `\\` && i + 1 < s.len {
			if s[i + 1] == `\n` {
				i += 2
				for i < s.len && (s[i] == ` ` || s[i] == `\t` || s[i] == `\r`) {
					i++
				}
				continue
			}
			if s[i + 1] == `\r` && i + 2 < s.len && s[i + 2] == `\n` {
				i += 3
				for i < s.len && (s[i] == ` ` || s[i] == `\t`) {
					i++
				}
				continue
			}
			if s[i + 1] == `x` && i + 3 < s.len {
				if code := parse_fixed_hex(s, i + 2, 2) {
					unsafe {
						buf[j] = u8(code)
					}
					j++
					i += 4
					continue
				}
			}
			if s[i + 1] == `u` && i + 5 < s.len {
				if code := parse_fixed_hex(s, i + 2, 4) {
					j = write_utf8_codepoint(buf, j, u32(code))
					i += 6
					continue
				}
			}
			if s[i + 1] == `U` && i + 9 < s.len {
				if code := parse_fixed_hex(s, i + 2, 8) {
					j = write_utf8_codepoint(buf, j, u32(code))
					i += 10
					continue
				}
			}
			if i + 3 < s.len && s[i + 1] >= `0` && s[i + 1] <= `7` && s[i + 2] >= `0`
				&& s[i + 2] <= `7` && s[i + 3] >= `0` && s[i + 3] <= `7` {
				octal := u8(int(s[i + 1] - `0`) * 64 + int(s[i + 2] - `0`) * 8 + int(s[i + 3] - `0`))
				unsafe {
					buf[j] = octal
				}
				j++
				i += 4
				continue
			}
			c := match s[i + 1] {
				`n` { u8(`\n`) }
				`t` { u8(`\t`) }
				`r` { u8(`\r`) }
				`\\` { u8(`\\`) }
				`'` { u8(`'`) }
				`"` { u8(`"`) }
				`$` { u8(`$`) }
				`0` { u8(0) }
				`a` { u8(7) }
				`b` { u8(8) }
				`f` { u8(12) }
				`v` { u8(11) }
				else { u8(0xff) }
			}

			if c != 0xff {
				unsafe {
					buf[j] = c
				}
				j++
			} else {
				unsafe {
					buf[j] = s[i]
					buf[j + 1] = s[i + 1]
				}
				j += 2
			}
			i += 2
		} else {
			unsafe {
				buf[j] = s[i]
			}
			j++
			i++
		}
	}
	unsafe {
		buf[j] = 0
		return tos(buf, j)
	}
}

fn decode_multibyte_char_literal(value string) string {
	if value.starts_with('c:') || !value.contains('\\') {
		return value
	}
	decoded := unescape_string(value)
	if decoded.len > 1 && decoded.runes().len == 1 {
		return decoded
	}
	return value
}

fn parse_fixed_hex(s string, start int, len int) ?u32 {
	mut code := u32(0)
	for i in 0 .. len {
		if start + i >= s.len {
			return none
		}
		n := hex_digit_value(s[start + i]) or { return none }
		code = (code << 4) | u32(n)
	}
	return code
}

fn hex_digit_value(c u8) ?int {
	if c >= `0` && c <= `9` {
		return int(c - `0`)
	}
	if c >= `a` && c <= `f` {
		return int(c - `a`) + 10
	}
	if c >= `A` && c <= `F` {
		return int(c - `A`) + 10
	}
	return none
}

fn write_utf8_codepoint(buf &u8, j int, code u32) int {
	unsafe {
		if code <= 0x7f {
			buf[j] = u8(code)
			return j + 1
		}
		if code <= 0x7ff {
			buf[j] = u8(0xc0 | (code >> 6))
			buf[j + 1] = u8(0x80 | (code & 0x3f))
			return j + 2
		}
		if code <= 0xffff {
			buf[j] = u8(0xe0 | (code >> 12))
			buf[j + 1] = u8(0x80 | ((code >> 6) & 0x3f))
			buf[j + 2] = u8(0x80 | (code & 0x3f))
			return j + 3
		}
		buf[j] = u8(0xf0 | (code >> 18))
		buf[j + 1] = u8(0x80 | ((code >> 12) & 0x3f))
		buf[j + 2] = u8(0x80 | ((code >> 6) & 0x3f))
		buf[j + 3] = u8(0x80 | (code & 0x3f))
		return j + 4
	}
}

fn is_builtin_type(name string) bool {
	return flat.is_custom_integer_name(name) || name in ['int', 'i8', 'i16', 'i32', 'i64', 'i128',
		'u8', 'u16', 'u32', 'u64', 'u128', 'f32', 'f64', 'bool', 'string', 'rune', 'char', 'voidptr',
		'charptr', 'byteptr', 'uint', 'usize', 'isize', 'array', 'map', 'mapnode', '_result', '_option',
		'any']
}

const parser_builtin_type_ids = [flat.source_type_int, flat.source_type_i8, flat.source_type_i16,
	flat.source_type_i32, flat.source_type_i64, flat.source_type_id('i128'), flat.source_type_u8,
	flat.source_type_u16, flat.source_type_u32, flat.source_type_u64, flat.source_type_id('u128'),
	flat.source_type_f32, flat.source_type_f64, flat.source_type_bool, flat.source_type_string,
	flat.source_type_rune, flat.source_type_char, flat.source_type_voidptr, flat.source_type_charptr,
	flat.source_type_byteptr, flat.source_type_uint, flat.source_type_usize, flat.source_type_isize,
	flat.source_type_id('array'), flat.source_type_id('map'), flat.source_type_id('mapnode'),
	flat.source_type_id('_result'), flat.source_type_id('_option'), flat.source_type_id('any')]

fn is_builtin_type_id(name u32) bool {
	return name in parser_builtin_type_ids || flat.source_type_shape(name).has(.builtin_alias)
}

fn parser_name_can_start_pointer_type(name string) bool {
	return is_builtin_type(name) || (name.len > 0 && name[0] >= `A` && name[0] <= `Z`)
}

fn (mut p Parser) name_can_start_pointer_type(name string) bool {
	return parser_name_can_start_pointer_type(name) || p.is_generated_type_name(name)
}

fn (p &Parser) pointer_type_base_id(name_id u32) u32 {
	resolved := p.resolve_local_type_id(name_id)
	return if resolved != 0 { resolved } else { name_id }
}

fn (p &Parser) pointer_type_base_name(name string) string {
	return flat.source_type_name(p.pointer_type_base_id(flat.source_type_id(name)))
}

fn parser_pointer_type_name(depth int, base string) string {
	mut out := ''
	for _ in 0 .. depth {
		out += '&'
	}
	return out + base
}

fn is_c_anon_simple_type_name(name string) bool {
	if name.len == 0 {
		return false
	}
	if name.ends_with('_t') {
		return true
	}
	return name[0] >= `A` && name[0] <= `Z`
}

fn is_all_upper_ident(s string) bool {
	if s.len == 0 {
		return false
	}
	mut has_letter := false
	for ch in s {
		if ch >= `a` && ch <= `z` {
			return false
		}
		if ch >= `A` && ch <= `Z` {
			has_letter = true
		}
	}
	return has_letter
}

fn token_to_op(tok token.Token) flat.Op {
	return match tok {
		.plus { .plus }
		.minus { .minus }
		.mul { .mul }
		.power { .power }
		.div { .div }
		.mod { .mod }
		.eq { .eq }
		.ne { .ne }
		.lt { .lt }
		.gt { .gt }
		.le { .le }
		.ge { .ge }
		.amp { .amp }
		.pipe { .pipe }
		.xor { .xor }
		.left_shift { .left_shift }
		.right_shift { .right_shift }
		.right_shift_unsigned { .right_shift_unsigned }
		.and { .logical_and }
		.logical_or { .logical_or }
		.not { .not }
		.bit_not { .bit_not }
		.assign, .decl_assign { .assign }
		.plus_assign { .plus_assign }
		.minus_assign { .minus_assign }
		.mul_assign { .mul_assign }
		.power_assign { .power_assign }
		.div_assign { .div_assign }
		.mod_assign { .mod_assign }
		.and_assign { .amp_assign }
		.or_assign { .pipe_assign }
		.xor_assign { .xor_assign }
		.left_shift_assign { .left_shift_assign }
		.right_shift_assign { .right_shift_assign }
		.right_shift_unsigned_assign { .right_shift_unsigned_assign }
		.inc { .inc }
		.dec { .dec }
		.dot { .dot }
		.arrow { .arrow }
		else { .none }
	}
}

fn overload_token_name(tok token.Token) string {
	if tok.is_overloadable() {
		return tok.str()
	}
	return ''
}

// rejected_operator_method_message returns the error for an operator that is
// parsed as an operator method name but cannot be overloaded. The declaration
// is still parsed as an operator method, so the rest of the file parses.
fn rejected_operator_method_message(tok token.Token) ?string {
	// No overload of `|` or `^` is lowered; V 0.5.2 rejects them the same way.
	if tok in [.pipe, .xor] {
		return 'expecting method name'
	}
	if tok in [.ne, .gt, .le, .ge] {
		return 'cannot overload `!=`, `>`, `<=` and `>=` as they are auto generated from `==` and `<`'
	}
	return none
}

fn comptime_cond_has_string_operation(cond string) bool {
	for op in [' !in', ' in'] {
		_, _, has_op := comptime_cond_split_top_level(cond, op)
		if has_op { return true }
	}
	// Bare names defer through lexical/constant lookup; unknown names keep flag semantics.
	for op in ['==', '!='] {
		left, right, has_op := comptime_cond_split_top_level(cond, op)
		if has_op {
			l := comptime_cond_strip_outer_parens(left.trim_space())
			r := comptime_cond_strip_outer_parens(right.trim_space())
			if l.len > 0 && r.len > 0
				&& ((l[0].is_letter() && l.contains('.') && r[0] in [`\'`, `"`])
					|| (r[0].is_letter() && r.contains('.') && l[0] in [`\'`, `"`])) {
				return true
			}
		}
	}
	mut i := 0
	for i < cond.len {
		if cond[i] in [`\'`, `"`, `\``] {
			quote := cond[i]
			i++
			for i < cond.len {
				if cond[i] == `\\` {
					i += 2
				} else if cond[i] == quote {
					i++
					break
				} else {
					i++
				}
			}
			continue
		}
		if cond[i] == `[` && cond[i..].contains('..') {
			return true
		}
		if cond[i] == `.` && i + 1 < cond.len && cond[i + 1].is_letter() {
			start := i + 1
			i = start
			for i < cond.len && (cond[i].is_letter() || cond[i] == `_`) {
				i++
			}
			name := cond[start..i]
			for i < cond.len && cond[i].is_space() {
				i++
			}
			if name == 'len' || (i < cond.len && cond[i] == `(`)
				|| (start > 1 && cond[..start - 1].trim_space().bytes().all(it.is_letter() || it.is_digit() || it == `_`) && i == cond.len) {
				return true
			}
			continue
		}
		i++
	}
	return false
}

// resolve_comptime_string_declarations resolves static declaration guards once imported constants are parsed.
// It runs before declaration collection and does not fold unknown values or function-local bindings.
// It returns imports whose scalar guards still need a dependency's constants.
pub fn (mut p Parser) resolve_comptime_string_declarations() map[int]bool {
	if p.prefs.is_fmt || p.prefs.preserve_comptime_conditionals { return map[int]bool{} }
	saved_module := p.cur_module
	saved_file := p.cur_file
	saved_locals := p.comptime_local_values
	saved_bindings := p.local_binding_counts
	saved_imports := p.comptime_string_imports
	defer {
		p.cur_module = saved_module
		p.cur_file = saved_file
		p.comptime_local_values = saved_locals
		p.local_binding_counts = saved_bindings
		p.comptime_string_imports = saved_imports
	}
	p.comptime_local_values = map[string]string{}
	p.local_binding_counts = map[string]int{}
	mut file_ids := p.a.file_node_ids.clone()
	if file_ids.len == 0 || p.a.file_index_incomplete {
		file_ids = []i32{}
		for i, node in p.a.nodes {
			if node.kind == .file {
				file_ids << i
			}
		}
	}
	// Files are parsed before their imports. Revisit consumers when a dependency
	// publishes a constant from a newly selected declaration branch.
	for {
		mut changed := false
		for file_id in file_ids {
			node := p.a.nodes[file_id]
			if node.kind != .file || node.children_count == 0 { continue }
			p.cur_file = node.value
			p.cur_module = 'main'
			p.comptime_string_imports = map[string]string{}
			for child in p.a.children_of(&node) {
				decl := p.a.nodes[int(child)]
				if decl.kind == .module_decl { p.cur_module = decl.value }
				p.collect_comptime_string_import_aliases(child)
			}
			for child in p.a.children_of(&node) {
				values_changed, guards_changed := p.resolve_comptime_string_declaration(child)
				changed = changed || values_changed || guards_changed
			}
		}
		if !changed { break }
	}
	mut deferred_imports := map[int]bool{}
	for file_id in file_ids {
		node := p.a.nodes[file_id]
		if node.kind != .file || node.children_count == 0 { continue }
		for child in p.a.children_of(&node) {
			p.collect_deferred_comptime_string_imports(child, mut deferred_imports)
		}
	}
	return deferred_imports
}

fn (mut p Parser) collect_comptime_string_import_aliases(id flat.NodeId) {
	if int(id) < 0 { return }
	node := p.a.nodes[int(id)]
	if node.kind == .import_decl {
		alias := if node.typ != 0 {
			node.typ_text()
		} else {
			node.value.all_after_last('.')
		}
		p.comptime_string_imports[alias] = node.value
	} else if node.kind == .block {
		for child in p.a.children_of(&node) {
			p.collect_comptime_string_import_aliases(child)
		}
	}
}

fn (p &Parser) collect_deferred_comptime_string_imports(id flat.NodeId, mut imports map[int]bool) {
	if int(id) < 0 { return }
	node := p.a.nodes[int(id)]
	if node.kind == .comptime_if && !comptime_cond_has_type_test(node.value)
		&& !comptime_cond_has_type_metadata(node.value)
		&& !comptime_cond_has_builtin_threads(node.value) {
		p.collect_comptime_branch_imports(id, mut imports)
	} else if node.kind in [.block, .comptime_if] {
		for child in p.a.children_of(&node) {
			p.collect_deferred_comptime_string_imports(child, mut imports)
		}
	}
}

fn (p &Parser) collect_comptime_branch_imports(id flat.NodeId, mut imports map[int]bool) {
	if int(id) < 0 { return }
	node := p.a.nodes[int(id)]
	if node.kind == .import_decl {
		imports[int(id)] = true
	} else if node.kind in [.comptime_if, .block] {
		for child in p.a.children_of(&node) {
			p.collect_comptime_branch_imports(child, mut imports)
		}
	}
}

fn (mut p Parser) resolve_comptime_string_declaration(id flat.NodeId) (bool, bool) {
	if int(id) < 0 { return false, false }
	mut values_changed := false
	mut guards_changed := false
	mut node := p.a.nodes[int(id)]
	if node.kind == .const_decl {
		for child in p.a.children_of(&node) {
			field := p.a.nodes[int(child)]
			if field.kind == .const_field && field.children_count > 0 {
				if value := p.comptime_node_value(p.a.child(&field, 0)) {
					key := comptime_const_value_key(p.cur_module, field.value)
					if key !in p.comptime_const_values { values_changed = true }
					p.comptime_const_values[key] = value
				}
			}
		}
	}
	if node.kind == .comptime_if {
		condition := p.resolve_comptime_const_values(node.value)
		if resolved := p.comptime_scalar_condition_literal(condition) {
			active := if resolved == 'true' { 0 } else { 1 }
			for i in 0 .. node.children_count {
				if i != active { p.discard_comptime_branch(p.a.child(&node, i)) }
			}
			node = if active < node.children_count {
				*p.a.child_node(&node, active)
			} else {
				flat.Node{}
			}
			p.a.nodes[int(id)] = node
			guards_changed = true
		} else {
			// Retained type/reflection/thread guards still contain scalar guards.
			// Resolve each branch in its own constant/import scope so undecided
			// declarations cannot publish values into the surrounding file.
			for child in p.a.children_of(&node) {
				if p.resolve_comptime_string_declaration_scope(child) { guards_changed = true }
			}
		}
	}
	if node.kind == .block {
		for child in p.a.children_of(&node) {
			child_values_changed, child_guards_changed := p.resolve_comptime_string_declaration(child)
			values_changed = values_changed || child_values_changed
			guards_changed = guards_changed || child_guards_changed
		}
	}
	return values_changed, guards_changed
}

fn (mut p Parser) resolve_comptime_string_declaration_scope(id flat.NodeId) bool {
	saved_values := p.comptime_const_values
	saved_imports := p.comptime_string_imports
	p.comptime_const_values = saved_values.clone()
	p.comptime_string_imports = saved_imports.clone()
	defer {
		p.comptime_const_values = saved_values
		p.comptime_string_imports = saved_imports
	}
	mut changed := false
	for {
		p.collect_comptime_string_import_aliases(id)
		values_changed, guards_changed := p.resolve_comptime_string_declaration(id)
		changed = changed || guards_changed
		if !values_changed && !guards_changed { break }
	}
	return changed
}

fn (p &Parser) type_expr_name_bytes(id flat.NodeId) string {
	if int(id) < 0 {
		return ''
	}
	node := p.a.nodes[int(id)]
	match node.kind {
		.ident {
			return node.value_text()
		}
		.selector {
			if node.children_count == 0 {
				return node.value_text()
			}
			base := p.type_expr_name_bytes(p.a.child(&node, 0))
			if base.len == 0 {
				return node.value_text()
			}
			return '${base}.${node.value_text()}'
		}
		.index {
			if node.children_count < 2 || node.value_text() == 'range' {
				return ''
			}
			base := p.type_expr_name_bytes(p.a.child(&node, 0))
			if base.len == 0 {
				return ''
			}
			mut args := []string{}
			for i in 1 .. node.children_count {
				child_id := p.a.child(&node, i)
				if p.type_expr_is_lifetime_arg(child_id) {
					if p.prefs.is_fmt {
						args << p.a.node(child_id).value_text()
					}
					continue
				}
				arg := p.resolve_local_type_name(p.type_expr_name_bytes(child_id))
				if arg.len == 0 {
					return ''
				}
				args << arg
			}
			if args.len == 0 {
				return base
			}
			return '${base}[${args.join(', ')}]'
		}
		.struct_init {
			return node.value_text()
		}
		.array_init {
			if node.value_text().len == 0 {
				return ''
			}
			name := p.resolve_local_type_name(node.value_text())
			// A fixed array stores its whole type, a dynamic array only the type of its elements.
			return if node.typ == node.source_value_id() { name } else { '[]${name}' }
		}
		.map_init {
			// A literal without a type, as `{'a': 1}`, has no name.
			return p.resolve_local_type_name(node.value_text())
		}
		.prefix {
			if node.children_count == 0 {
				return ''
			}
			child := p.resolve_local_type_name(p.type_expr_name_bytes(p.a.child(&node, 0)))
			if child.len == 0 {
				return ''
			}
			if node.op == .amp {
				return '&${child}'
			}
			return child
		}
		else {
			return ''
		}
	}
}

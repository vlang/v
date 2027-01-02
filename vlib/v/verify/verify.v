// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module verify

import v.flat
import v.parser
import v.pref
import v.scanner
import v.token

// Input maps a function parameter or modular call result to its SMT identifier.
pub struct Input {
pub:
	name      string
	symbol    string
	type_name string
}

// ObligationKind distinguishes validity proofs from precondition feasibility checks.
pub enum ObligationKind {
	proof
	precondition_satisfiable
}

// Obligation is a standalone query with its required interpretation and dependencies.
// A proof requires UNSAT; precondition satisfiability requires SAT.
pub struct Obligation {
pub:
	kind             ObligationKind
	open_hole        bool
	candidate        string     @[skip]
	edit             SourceEdit @[skip]
	replay_module    string     @[skip]
	replay_reference string     @[skip]
	function_name    string
	file             string
	line             int
	column           int
	description      string
	path_condition   string
	known            []string
	condition        string
	// The complete query, or only what follows `definitions`: see `query`.
	smtlib string
	inputs []Input
	// dependencies must all have proved obligations before this result is usable.
	dependencies []string
mut:
	// The path condition and the expression of a safety goal.
	safety_path string  @[skip]
	safety_node voidptr @[skip]
	// Whether the goal is about numbers that are not known: see `open_goal`.
	for_all bool @[skip]
	// The logic and the definitions that `smtlib` starts with. Goals of one function share
	// the memory of the definitions, whose number grows with every goal.
	logic         string   @[skip]
	literal_ranks string   @[skip]
	definitions   []string @[skip]
}

// query returns the SMT-LIB text whose unsatisfiability proves an obligation.
pub fn (obligation &Obligation) query() string {
	if obligation.logic == '' { return obligation.smtlib }
	return '(set-logic ${obligation.logic})\n' + obligation.literal_ranks +
		obligation.definitions.join('\n') + obligation.smtlib
}

// Program contains proof conditions and explicit coverage gaps for selected source snapshots.
pub struct Program {
pub:
	functions        int
	checked_names    []string
	abstract_callers []string
	// selected_functions excludes callees loaded only as dependencies.
	selected_functions int
	requires_coverage  bool
	obligations        []&Obligation
	skipped            []SkippedFunction
	contracts          []SourceEdit
}

enum Scalar {
	boolean
	integer
	unsigned
	signed8
	signed16
	signed32
	signed64
	unsigned8
	unsigned16
	unsigned64
	native_unsigned
	size_integer
	float32
	float64
	type_parameter
	array
	text
	record
	reference
	channel
	worker
	dictionary
	// An opaque value has a type outside the model. It can be passed on to
	// another opaque parameter, but any read rejects the enclosing function.
	opaque
	void
}

struct ArrayRange {
	bounds string
	length string
}

struct Value {
	// Results of a comma expression in a value branch, in assignment order.
	slots []Value
	// Declared element constraint, independent of facts about current contents.
	element_bounds string
	target         string
	head           string
	capacity       string
	joined         string
	completion     string
	interface_name string
	// Set only while transferring a fallible call or lookup to its handler.
	present         string
	entries         []MapEntry
	key_type        Scalar
	record_name     string
	fields          map[string]string
	term            string
	typ             Scalar
	is_literal      bool
	literal_integer i64
	// A typed integer expression that C can fold before conversion to f32.
	// It still follows typed integer arithmetic, unlike an untyped literal.
	typed_integer_constant bool
	// An assert temporary has already rounded this operand to f32.
	captured_f32 bool
	// The type that a comparison literal takes beside unstored f64 arithmetic.
	comparison_type Scalar = .void
	// A literal whose storage in C is not modeled. Its value is not known.
	unknown_literal bool
	literal_atom    bool
	// A rune literal is an untyped C character constant that V types as `rune`.
	rune_literal bool
	// An enum value keeps its enum, which resolves `.member` beside it.
	enum_name string
	// An opaque value keeps its declared type, which resolves its methods.
	type_name string
	// An opaque value declared as a pointer, such as `&u8` or `voidptr`. Its
	// comparisons and arithmetic run no code.
	pointer bool
	// The declared type of a function-typed parameter, as `fn (int) bool`,
	// through which calls are abstract calls.
	fn_type string
	// The module whose names `fn_type` uses.
	fn_module string
	// The builtin scalar type a `&T` pointer points to, such as `u8` for
	// `s.str`; empty for other pointers.
	pointee string
	// The alias an array was declared with, such as `strings.Builder`, whose
	// methods take the place of the builtin array methods.
	alias_name string
	// Narrow C `|`, `&`, `^` and unary `+` are promoted until a storage or cast boundary.
	promoted bool
	// Condition under which an unsafe header write can leave a nonempty array with nil data.
	nil_data_when string = 'false'
	// A nested literal can have array elements without a known row type.
	inferred_rows bool
	element_type  Scalar
	length        string
	fixed_length  int = -1
	text_parts    int
}

struct ArrayFieldLength {
	name   string
	length string
}

struct Binding {
	array_lengths []ArrayFieldLength
	array_epoch   int
	value         Value
	is_mut        bool
	// The declaration determines dispatch even after reassignment. A clone
	// can retain the source layout while having the plain array type.
	array_alias_decl ArrayAliasDecl
}

struct State {
mut:
	bindings map[string]Binding
	path     string = 'true'
}

struct Generator {
	a         &flat.FlatAst
	word_bits int
mut:
	version         VersionTrace
	policies        map[string][]string
	reference       string
	implementation  string
	expected_result string
	with_context    bool
	source_facts    map[string]string
	loop_repairs    map[string]SourceEdit
	conjunctions    map[string][]string
	file            string
	source          string
	node_files      map[int]string
	translated      map[string]bool
	sources         map[string]string
	modules         map[string]string
	c_builtins      map[string]map[string]bool
	override_groups map[string][]string
	loop_frames     []LoopFrame
	structs         map[string]map[string]StructField
	method_targets  map[int]string
	// Direct overloads keyed by the start of the operator node's child list.
	operator_targets map[int]string
	// Declared types of struct elements in array literals, keyed by element node.
	literal_elements map[int]string
	enums            map[string]EnumInfo
	// Enums with a member whose value is computed, as from a C constant.
	computed_enums map[string]bool
	// Declarations of functions that can run before the constants of their module
	// are initialized.
	early_functions map[int]bool
	// The modules other than `builtin` that declare a function or method of a name.
	method_modules map[string][]string
	// Tells the type parameters of an expanded call from those of its caller.
	comptime_scope string
	// Functions with an attribute such as `@[if trace ?]`.
	conditional_functions map[string]bool
	// The declaration of the function that is being checked.
	current_node flat.NodeId = flat.empty_node
	// Type aliases by qualified name, to the target type as written.
	aliases map[string]string
	// The declaration of each alias; its target is resolved in that module.
	alias_nodes map[string]flat.NodeId
	// The transformer preserves aliases carrying calling convention metadata.
	callconv_aliases map[string]bool
	// Array elements that can hold an entire array as one value. Sums and
	// empty interfaces keep their declaration, ambiguous types use empty_node.
	boxed_types map[string]flat.NodeId
	// Append lowering can compare an interface with an alias by its short name.
	alias_short_names map[string]bool
	// Every struct declaration that is not declared twice, by qualified name.
	struct_nodes map[string]flat.NodeId
	// The same for unions, whose fields are never read.
	// Structs declared inside a top-level `$if`.
	nested_structs map[string]bool
	// A struct has a field `len` or `cap` that is no number.
	redefines_length bool
	// Structs with several declarations, or with ones that are not modeled.
	ambiguous_structs map[string]bool
	union_nodes       map[string]flat.NodeId
	// Import aliases of each file, to qualify names such as `time.Time`.
	file_imports map[string]map[string]string
	// Type prefixes by module for declarations without a file context.
	// Missing or conflicting imports resolve to unresolved_type.
	module_type_imports map[string]map[string]string
	// Modules reached from main by direct or transitive unconditional imports.
	main_imports map[string]bool
	// Locals whose memory an abstract call received, by address or buffer.
	escaped         map[string]bool
	escaped_headers map[string]bool
	// Whether the function being checked can write memory shared with its
	// caller, and that summary for every checked function.
	current_writes_shared bool
	writes_shared         map[string]bool
	// Whether the function being checked calls code whose body is not seen,
	// which can write through pointers kept by earlier calls, and whether a
	// local of it escapes; both summaries for every checked function.
	current_calls_unseen bool
	calls_unseen         map[string]bool
	escapes              map[string]bool
	// Terms of call results that can share memory with escaped locals.
	escaped_terms map[string]bool
	array_ranges  map[string]ArrayRange
	array_copies  map[string]ArrayCopy
	// Map array terms to their original allocation. A missing entry can
	// alias any buffer, even if its current contents have a fresh term.
	array_buffers map[string]string
	// Unused slots in a local owner's buffer, when known for this array term.
	array_spare    map[string]int
	array_choices  map[string]ArrayChoice
	array_searches map[string]ArraySearch
	array_cells    []ArrayCell
	// Immutable struct array snapshots, keyed by local and original buffer.
	record_arrays map[string]RecordArray
	// Flattened string fields keep only the term and length. Remember which
	// terms are byte lookup functions and their expansion cost.
	text_function_parts map[string]int
	// Literal terms keep their decoded bytes, even across different spellings.
	text_literals     map[string]string
	literal_classes   map[string]int
	literal_ranks     string
	mixed_comparisons int
	text_reads        []TextRead
	text_comparisons  []TextComparison
	text_classes      map[string]TextClass
	text_links        map[string]int
	// Every statement and call starts a new epoch: memory that the proof does
	// not model can only change between epochs. Snapshots of unmodeled arrays
	// are shared by all reads in one epoch.
	memory_epoch int
	// Set while translating an abstract call into `builtin`, which is trusted
	// not to write string bytes.
	unseen_builtin bool
	// Type parameters of the generic function being checked, which never
	// name a type.
	current_generics []string
	// Bare names of functions called without explicit type arguments.
	inferred_calls map[string]bool
	// Counts the writes and calls translated so far.
	memory_writes int
	// What evaluating the receiver of the current method call established; its
	// arguments are checked without it.
	receiver_path string
	// The state after the value of the last unmodeled write was evaluated.
	written_value OrderMark
	// The outer `err` of each failure handler being translated.
	err_scopes []ErrScope
	// Smart-cast arms around the current statement.
	jump_scopes []JumpScope
	// The labels of loops, by the address of the loop.
	loop_labels map[u64]string
	// Fallible callees whose body could not be expanded at some call.
	unexpandable map[string]bool
	// shares_targets caches `can_share_target` for every function.
	shares_targets map[string]bool
	// read_scope separates the names of a callee, or `it`, from the same names
	// of the code around it in the keys of `snapshots`.
	read_scope string
	it_scope   string
	it_names   []string
	// The function has a map whose writes the model cannot hold, and is checked once more
	// without modeling its maps.
	map_overflow bool
	goto_frames  []GotoFrame
	opaque_maps  bool
	// What an expression that runs for every element gave in the last iteration.
	element_value Value
	// Set once a call result can share memory with a local that the function
	// can write directly. Such a write then refreshes shared results.
	shares_locals bool
	// aliases_memory reports that a local array or a parameter can name memory
	// that other values name too, so every direct write acts like unseen code.
	aliases_memory bool
	// outcome_call is the callee of a call whose failure is handled, as in `f()!`.
	outcome_call int = -1
	// mut_place_id is the argument `mut a[i]` or `mut b[n..]` being evaluated.
	mut_place_id int = -1
	// refreshes_memory is set while such a write refreshes the values.
	refreshes_memory bool
	// writes_scalar is set while the write is one of an array element.
	writes_scalar bool
	// Set for the outermost `or` of a statement, whose payload is not used.
	discards_payload bool
	// Counts the unseen effects, which can change memory outside the model.
	memory_effects int
	snapshots      map[string]Value
	snapshot_roots map[string]bool
	// Mutable locals whose initializers supplied array field lengths.
	mutable_array_roots map[string]bool
	// The array that the innermost `for x in array` loop iterates.
	loop_array_owner string
	// Arms of a match used directly as a loop iterable.
	loop_match_arms []flat.NodeId
	// Expansion limits keyed by the selected length, independent of buffer writes.
	sequence_bounds map[string]int
	// Source and offset of the innermost checked slice loop.
	loop_slice SliceLoop
	// The operands captured by the innermost loop over a concatenation.
	loop_join StringJoinLoop
	// The range that the loop being checked makes smaller.
	narrowed Narrowing
	// The array whose `.len` bounds the innermost range loop being expanded.
	loop_bound_owner string
	// The number of `unsafe` blocks around the current statement.
	unsafe_depth int
	// The variable that the next iteration steps, if its caller already bound it.
	loop_step string
	// The enum that a `.member` expression resolves against, if any.
	expected_enum string
	return_enum   string
	// The declared payload type of a `!T` or `?T` function.
	return_payload   string
	signatures       map[string]Signature
	abstract_targets map[string]bool
	// Operators that some type of the program overloads.
	overloads map[string]bool
	// Functions known to only read, or not to, see `readers.v`.
	readers map[string]bool
	// All functions and methods by the last part of their name.
	signature_names map[string][]string
	// Names of fields, constants, globals and interface methods.
	held_names map[string]bool
	// Method calls whose receiver type is known only during translation.
	abstract_methods map[int]string
	in_induction     bool
	uses_floats      bool
	uses_reals       bool
	generic_types    map[string][]Scalar
	interfaces       map[string]map[string]Scalar
	uses_arrays      bool
	constants        map[string]flat.NodeId
	constant_scopes  map[string]map[string]flat.NodeId
	// Names imported as `import m { Foo }`, per importing module: the module
	// they come from, or '' when the selection is ambiguous or conditional.
	selective_imports map[string]map[string]string
	// The qualified names selected in each file, or '' for an unresolved selection.
	file_selections map[string]map[string]string
	// Constants of every module, for `mod.NAME` of an imported module.
	module_constants map[string]map[string]flat.NodeId
	// Numeric types from signature-only builtin files.
	builtin_constant_types map[string]ConstantType
	// Declared module names of selected files for generated tests.
	replay_modules map[string]string
	// `__global` declarations by module and name.
	global_decls map[string]map[string]flat.NodeId
	// Functions whose signature names a type of a file that this build leaves out.
	hidden_functions map[string]bool
	flag_enums       map[string]bool
	// The bindings of the loops `for mut x in items` whose bodies assign to `x`.
	element_names map[string]int
	// How many operands with calls are being evaluated again for their goals.
	rechecks int
	// The number of results that a destructured call must have.
	outputs_wanted  int
	constant_values map[string]Value
	constant_leaks  &ConstantLeaks = unsafe { nil }
	constant_stack  []string
	function_name   string
	return_mode     string
	return_type     Scalar
	return_element  Scalar
	return_fixed    int = -1
	return_bindings []ReturnBinding
	// Branch tails that supply the slots of a named return.
	return_arms   []flat.NodeId
	return_record string
	inline_exit   InlineExit
	// in_literal is set while the body of a function literal is checked.
	in_literal        bool
	inline_steps_left int
	inputs            []Input
	definitions       []string
	next_symbol       int
	obligations       []&Obligation
	functions         map[string]Function
	order             []string
	dependencies      []string
	ensures           []flat.NodeId
	entry_bindings    map[string]Binding
	in_contract       bool
	assume_safety     bool
	range_steps_left  int
	// Passes over loop bodies that one function can still use.
	loop_passes_left int
	// Set while translating one arbitrary iteration of a loop.
	in_arbitrary bool
	// Set while translating a loop again whose expansion left no passes for the loops in it.
	avoids_expansion bool
	// Set while expanding a call that its signature can describe instead.
	describes_calls bool
	// Set for the next abstract call when its receiver, evaluated by the
	// caller, can carry a pointer.
	receiver_carries_pointers bool
	// Set while an abstract call is destructured, as `a, b := f()`; the call
	// leaves one fresh value per result in `abstract_outputs`.
	abstract_outputs_wanted bool
	// The number of results that `a, b := x.f()` of an unknown method assigns.
	named_wanted int
	// Locals checked with `x is T` in the current function, which V can
	// smart-cast to a variant with methods of its own.
	smart_cast_roots map[string]bool
	abstract_outputs []Value
	// Whether a destructured call of a `!(A, B)` or `?(A, B)` function
	// succeeded; empty for other calls.
	abstract_present     string
	deferred             []DeferredBlock
	in_defer             bool
	validating_defer     bool
	validation_constants []DeferredConstant
}

// generate translates contracts, assertions and safety checks into SMT-LIB queries.
// word_bits is the target width of V's int, either 32 or 64. Unsupported syntax,
// including syntax in unreachable branches, is an error. No solver is run here.
// Callers must also use V's checker and enforce every obligation's dependencies before
// claiming verification. Direct recursion requires a decreasing integer parameter.
pub fn generate(file string, source string, word_bits int) !Program {
	if word_bits !in [32, 64] {
		return error('verification requires a 32-bit or 64-bit int target')
	}
	mut prefs := pref.new_preferences()
	prefs.preserve_comptime_conditionals = true
	prefs.preserve_fn_contracts = true
	preflight(file, source, prefs)!
	mut p := parser.Parser.new(prefs)
	a := p.parse_text(file, source)
	for diagnostic in p.diagnostics {
		if diagnostic.severity !in ['warning:', 'notice:'] {
			return error('${file}:${diagnostic.line}:${diagnostic.column}: ${diagnostic.message}')
		}
	}
	mut g := Generator{
		a:         a
		file:      file
		source:    source
		word_bits: word_bits
	}
	g.collect_structs(true, map[int][]string{})!
	c_decls := g.standard_c_decls()
	for raw_id in a.file_node_ids {
		file_node := a.node(flat.NodeId(raw_id))
		for id in a.children_of(file_node) {
			node := a.node(id)
			match node.kind {
				.module_decl, .struct_decl, .interface_decl {}
				.c_fn_decl {
					builtin := c_decls[int(id)] or {
						return g.failure(node, 'unsupported C declaration')
					}
					g.c_builtins[''][builtin] = true
				}
				.fn_decl {
					if node.value in g.functions {
						return g.failure(node, 'duplicate function `${node.value}`')
					}
					g.functions[node.value] = g.collect_function(id)!
				}
				else {
					return g.failure(node, 'unsupported top-level construct `${node.kind}`')
				}
			}
		}
	}
	if g.functions.len == 0 {
		return error('${file}: no functions to verify')
	}
	for name in g.functions.keys() {
		g.resolve_calls(name)!
	}
	mut colors := map[string]int{}
	for name in g.functions.keys() {
		g.order_function(name, mut colors)!
	}
	g.collect_generic_types()
	g.collect_early_functions()
	for name in g.order {
		g.function(g.functions[name])!
	}
	return Program{
		checked_names:      g.order
		functions:          g.functions.len
		selected_functions: g.functions.len
		obligations:        g.obligations
	}
}

// Reject constructs the parser can expand, omit, or normalize before inspecting
// the AST. In particular, an attribute can turn a function into an empty stub.
// is_compile_time_name reports whether a scanned name is a compile-time
// pseudo-variable such as `@FN` or `@VEXE`. An `@` before a lowercase name,
// as in `@union` or `@type`, only escapes a keyword and names an identifier.
// Pseudo variables that the parser replaces with a string literal. Their text
// depends on paths, names and the build, so they read as strings of unknown
// bytes.
const string_pseudo_variables = ['@FN', '@METHOD', '@MOD', '@STRUCT', '@FILE', '@LINE', '@COLUMN',
	'@FILE_LINE', '@LOCATION', '@DIR', '@OS', '@CCOMPILER', '@VHASH', '@VCURRENTHASH', '@VEXE',
	'@VEXEROOT', '@VMODROOT', '@VMODHASH', '@VMOD_FILE', '@BUILD_DATE', '@BUILD_TIME',
	'@BUILD_TIMESTAMP', '@PLATFORM']

fn is_compile_time_name(lit string) bool {
	// `@BACKEND` is decided in `$if` conditions; other uses fail translation.
	if lit == '@BACKEND' || lit in string_pseudo_variables { return false }
	return lit.starts_with('@') && !(lit.len > 1 && (lit[1] == `_` || lit[1].is_letter() && lit[1] >= `a`))
}

fn preflight(file string, source string, prefs &pref.Preferences) ! {
	mut s := scanner.new_scanner(prefs, .normal)
	s.init(&token.File{
		name: file
		size: source.len
	}, source)
	mut parentheses := 0
	mut braces := 0
	mut in_function := false
	mut previous := token.Token.eof
	for {
		tok := s.scan()
		if tok == .eof {
			break
		}
		legacy_attribute := (tok == .lsbr && parentheses == 0 && braces == 0 && !in_function)
			|| (previous == .lsbr && tok == .key_if)
		if legacy_attribute || tok in [.dollar, .attribute, .hash, .key_unsafe, .key_static,
			.key_shared, .key_atomic, .key_volatile] || (tok == .name && is_compile_time_name(s.lit)) {
			line, column := source_position(source, s.pos)
			return error('${file}:${line}:${column}: unsupported verification syntax `${if tok == .name {
				s.lit
			} else {
				tok.str()
			}}`')
		}
		match tok {
			.key_fn { in_function = true }
			.lpar { parentheses++ }
			.rpar { parentheses-- }
			.lcbr { braces++ }
			.rcbr {
				braces--
				if braces == 0 { in_function = false }
			}
			else {}
		}
		previous = tok
	}
	for diagnostic in s.diagnostics {
		if diagnostic.severity !in ['warning:', 'notice:'] {
			line, column := source_position(source, diagnostic.offset)
			return error('${file}:${line}:${column}: ${diagnostic.message}')
		}
	}
}

fn source_position(source string, offset int) (int, int) {
	mut line := 1
	mut column := 1
	end := if offset < 0 {
		0
	} else if offset > source.len {
		source.len
	} else {
		offset
	}
	for i in 0 .. end {
		if source[i] == `\n` {
			line++
			column = 1
		} else {
			column++
		}
	}
	return line, column
}

fn (g &Generator) failure(node &flat.Node, message string) IError {
	file, source := g.node_source(node)
	line, column := source_position(source, node.pos.offset)
	return error('${file}:${line}:${column}: ${message}')
}

fn (g &Generator) node_source(node &flat.Node) (string, string) {
	file := g.node_files[int(node.pos.id)] or { g.file }
	return file, g.sources[file] or { g.source }
}

fn (g &Generator) scalar(node &flat.Node, name string) !Scalar {
	if g.current_generics.len > 0 && type_names(name).any(it in g.current_generics) {
		return g.failure(node, 'type parameters are not modeled')
	}
	return match name {
		'bool' { Scalar.boolean }
		'f32' { Scalar.float32 }
		'f64' { Scalar.float64 }
		'int' { Scalar.integer }
		// The C backend stores `rune` as `u32`.
		'u32', 'rune' { Scalar.unsigned }
		'i8' { Scalar.signed8 }
		'i16' { Scalar.signed16 }
		'i32' { Scalar.signed32 }
		'i64' { Scalar.signed64 }
		'u8' { Scalar.unsigned8 }
		'u16' { Scalar.unsigned16 }
		'u64' { Scalar.unsigned64 }
		'uint', 'usize' { Scalar.native_unsigned }
		'isize' { Scalar.size_integer }
		'string' { Scalar.text }
		'void' { Scalar.void }
		else {
			if info := g.enum_info(node, name) { return info.base }
			if target, context := g.alias_resolution(node, name) {
				if target != 'string' && !target.starts_with('[') {
					return g.scalar(g.a.node(context), target)
				}
			}
			return g.failure(node, 'unsupported verification type `${name}`')
		}
	}
}

fn (g &Generator) sort(typ Scalar) string {
	// Opaque array elements are never read; a one-bit placeholder keeps the
	// array term well-sorted.
	if typ == .opaque { return '(_ BitVec 1)' }
	if typ.is_float() { return '(_ FloatingPoint ${typ.fp_format()})' }
	return if typ == .boolean { 'Bool' } else { '(_ BitVec ${g.width(typ)})' }
}

fn (g &Generator) width(typ Scalar) int {
	return match typ {
		.signed8, .unsigned8 { 8 }
		.signed16, .unsigned16 { 16 }
		.signed32, .unsigned, .float32 { 32 }
		.signed64, .unsigned64, .float64 { 64 }
		else { g.word_bits }
	}
}

fn (mut g Generator) define(term string, typ Scalar) Value {
	symbol := 's${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(define-fun ${symbol} () ${g.sort(typ)} ${term})'
	return Value{
		term: symbol
		typ:  typ
	}
}

fn (mut g Generator) statements(ids []flat.NodeId, mut state State) ! {
	count := g.deferred.len
	g.block_statements(ids, mut state)!
	g.finish_block(count, mut state)!
}

// block_statements translates the statements of a block and registers its defers.
fn (mut g Generator) block_statements(ids []flat.NodeId, mut state State) ! {
	count := g.deferred.len
	labels := g.goto_frames.len
	g.open_labels(ids)
	defer { g.goto_frames = g.goto_frames[..labels].clone() }
	for index, id in ids {
		if int(id) >= 0 && int(id) < g.a.nodes.len && g.a.node(id).kind == .defer_stmt {
			g.nested_defer(g.a.node(id), mut state) or {
				g.deferred = g.deferred[..count].clone()
				return err
			}
			continue
		}
		if g.labels_loop(ids, index) {
			g.reach_label(g.a.node(id), mut state)!
			continue
		}
		g.statement(id, mut state) or {
			g.deferred = g.deferred[..count].clone()
			return err
		}
	}
}

// finish_block runs the defers of a block, which are those after the first `count`.
fn (mut g Generator) finish_block(count int, mut state State) ! {
	if g.deferred.len == count { return }
	// The end of a block runs its defers; a `return` inside it ran them all.
	if state.path != 'false' {
		after := g.run_defers_from(count, state) or {
			g.deferred = g.deferred[..count].clone()
			return err
		}
		state.bindings = after.bindings.clone()
		state.path = after.path
	}
	g.deferred = g.deferred[..count].clone()
}

fn (mut g Generator) statement(id flat.NodeId, mut state State) ! {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return error('${g.file}: missing or invalid verification statement')
	}
	node := g.a.node(id)
	before := g.memory_epoch
	previous := if node.kind in [.index_assign, .expr_stmt] && g.shares_locals && g.array_copies.len > 0 {
		g.written_array_term(node, state)
	} else {
		''
	}
	mut store := ArrayStore{}
	g.translate_statement(id, node, mut state, mut store)!
	if g.memory_epoch == before + 2 && g.snapshots.len > 0 {
		g.keep_byte_pop_tail(node, before, state)
	}
	if before != g.memory_epoch && g.mutable_array_roots.len > 0 {
		g.keep_array_lengths_after_call(node, before, mut state)
	}
	for name, uses in g.element_names {
		if uses > 0 && node.kind in [.assign, .postfix] && g.assigns_name(id, name) {
			g.unseen_effect(node, true, mut state)!
		}
	}
	if g.shares_locals && !store.ignored && g.writes_local_memory(node, state) {
		updated := g.written_array_term(node, state)
		// Only an append known to fit keeps the old views tied to the owner.
		in_place := node.kind == .index_assign || updated in g.array_spare
		g.refresh_after_write(node, if in_place { previous } else { '' }, updated, mut state)!
		// A mutable alias still invalidates every other exposed value.
		for saved in store.shared {
			binding := state.bindings[saved.name]
			state.bindings[saved.name] = Binding{
				...binding
				value: Value{ ...binding.value, term: saved.term }
			}
		}
	}
}

// Carry only lengths valid on entry to the statement, and only when the
// call cannot reach the local record's array headers.
// The new memory epoch still invalidates every element snapshot.
fn (g &Generator) keep_array_lengths_after_call(node &flat.Node, before int, mut state State) {
	if node.kind in [.decl_assign, .assign] && node.children_count == 2 {
		lhs := g.a.child_node(node, 0)
		if lhs.kind != .ident || (node.kind == .assign && lhs.value != '_') { return }
	} else if node.kind != .expr_stmt || node.children_count != 1 {
		return
	}
	expr := g.a.child_node(node, node.children_count - 1)
	call := if expr.kind == .index {
		g.array_field_index_call(expr, state) or { return }
	} else {
		expr
	}
	g.keep_lengths_across_call(call, before, g.memory_epoch, mut state)
}

// Indexed stores also advance the memory epoch at the end of the statement.
fn (g &Generator) keep_lengths_across_call(call &flat.Node, before int, after int, mut state State) {
	target := g.simple_array_call(call, state) or { return }
	args := g.a.children_of(call)[1..]
	for name, _ in g.mutable_array_roots {
		binding := state.bindings[name] or { continue }
		if !binding.is_mut || binding.array_lengths.len == 0 || binding.array_epoch != before
			|| g.escaped[name] || g.escaped_headers[name]
			|| !g.call_preserves_record(target, args, name, binding.value) {
			continue
		}
		state.bindings[name] = Binding{
			...binding
			array_epoch: after
		}
	}
}

// For a scalar read such as page.ids[f(mut other)], only the index
// can run code. Check the call separately for each local record.
fn (g &Generator) array_field_index_call(node &flat.Node, state State) ?&flat.Node {
	if g.unsafe_depth > 0 || g.shares_locals || node.kind != .index || node.value != ''
		|| node.op != .none || node.children_count != 2 {
		return none
	}
	call := g.a.child_node(node, 1)
	if call.kind != .call { return none }
	field := g.a.child(node, 0)
	if !g.tracks_array_field(field, state) { return none }
	owner := g.opaque_operand(field, state) or { return none }
	text := container_text(owner.type_name)
	if !text.starts_with('[]') || text[2..] !in snapshot_element_names { return none }
	return call
}

// A direct call with simple arguments can be checked for access to
// each record separately, including when the result is stored in a field.
fn (g &Generator) simple_array_call(call &flat.Node, state State) ?string {
	if call.kind != .call || call.children_count == 0 { return none }
	callee := g.a.child_node(call, 0)
	if callee.kind != .ident || callee.value in state.bindings || !g.is_function_name(callee) {
		return none
	}
	// Restrict this to simple arguments and built-in scalar reads. A
	// user-defined method could expose a field even when it returns a scalar.
	args := g.a.children_of(call)[1..]
	for i, id in args {
		arg := g.a.node(id)
		if arg.kind in [.selector, .index, .call] && g.copies_array_field_scalar(callee.value, args, i, state) {
			continue
		}
		if arg.kind !in [.ident, .int_literal, .float_literal, .bool_literal, .char_literal,
			.string_literal] || arg.children_count != 0 || runs_type_defaults(arg) {
			return none
		}
	}
	return callee.value
}

fn (g &Generator) tracks_array_field(field flat.NodeId, state State) bool {
	path := g.field_key(field) or { return false }
	root := g.cache_root(field) or { return false }
	binding := state.bindings[root] or { return false }
	return binding.array_lengths.any(it.name == path)
}

// Index evaluation has already generated its safety checks. Only carry
// lengths across the call if the index itself cannot change the array.
fn (g &Generator) is_plain_array_index(id flat.NodeId, state State) bool {
	node := g.a.node(id)
	return match node.kind {
		.int_literal { node.children_count == 0 }
		.ident {
			local := state.bindings[node.value] or { return false }
			node.children_count == 0 && local.value.typ.is_integer()
		}
		.selector {
			// A call hidden behind .len can replace a field.
			if node.value != 'len' || node.children_count != 1 { return false }
			owner := g.a.child(node, 0)
			base := g.a.node(owner)
			if base.kind == .ident && base.children_count == 0 {
				local := state.bindings[base.value] or { return false }
				return local.value.typ == .array
			}
			g.tracks_array_field(owner, state)
		}
		.paren, .prefix {
			node.children_count == 1 && (node.kind == .paren || node.op in [.plus, .minus])
				&& g.is_plain_array_index(g.a.child(node, 0), state)
		}
		.infix {
			node.children_count == 2 && node.op in [.plus, .minus, .mul, .div, .mod]
				&& !g.numbers_overload(node.op)
				&& g.a.children_of(node).all(g.is_plain_array_index(it, state))
		}
		else { false }
	}
}

// A length or scalar element can be copied without exposing the field.
// Check the signature too, since V can pass an argument by address.
fn (g &Generator) copies_array_field_scalar(target string, args []flat.NodeId, index int, state State) bool {
	arg := g.a.node(args[index])
	if arg.is_mut { return false }
	signature := g.signatures[target] or { return false }
	if signature.ambiguous || signature.parameters.len != args.len || target in g.override_groups
		|| g.conditional_functions[target] {
		return false
	}
	parameter := signature.parameters[index]
	if parameter.is_mut { return false }
	scalar_type := g.array_field_scalar_type(arg, state, true) or { return false }
	// The built-in print functions convert a copied scalar to a string.
	return parameter.typ == scalar_type || signature.builtin_print
}

// A scalar read on the right of a store cannot resize the destination,
// even when the source field has no saved length (e.g. a parameter).
fn (g &Generator) array_field_scalar_type(arg &flat.Node, state State, tracked_only bool) ?string {
	if arg.kind == .call { return g.scalar_field_endpoint_type(arg, state) }
	if arg.kind == .index {
		if arg.value != '' || arg.op != .none || arg.children_count != 2 { return none }
		if !g.is_plain_array_index(g.a.child(arg, 1), state) { return none }
	} else if arg.value != 'len' || arg.children_count != 1 {
		return none
	}
	field := g.a.child(arg, 0)
	if tracked_only {
		if !g.tracks_array_field(field, state) { return none }
		if arg.kind == .selector { return 'int' }
	} else if g.field_key(field) == none {
		return none
	}
	owner := g.opaque_operand(field, state) or { return none }
	text := container_text(owner.type_name)
	if !text.starts_with('[]') { return none }
	if arg.kind == .selector { return 'int' }
	if text[2..] !in snapshot_element_names { return none }
	return text[2..]
}

// Check every occurrence, including a second argument that may be mutable.
fn (g &Generator) call_preserves_record(target string, args []flat.NodeId, name string, value Value) bool {
	for i, id in args {
		arg := g.a.node(id)
		if arg.kind != .ident || arg.value != name { continue }
		function := g.functions[target] or { return false }
		if target in g.override_groups || target in g.abstract_targets
			|| g.conditional_functions[target] || function.parameters.len != args.len
			|| !g.copies_record_argument(arg, function.parameters[i], value) {
			return false
		}
	}
	return true
}

fn (mut g Generator) translate_statement(id flat.NodeId, node &flat.Node, mut state State, mut store ArrayStore) ! {
	// Only writes and calls change memory, so a guard such as
	// `if b.buf.len < 1 { return }` and the next statement share an epoch.
	defer {
		if g.may_write(id) && !g.reads_field_endpoint(node, state) { g.memory_write() }
	}
	match node.kind {
		.goto_stmt { g.jump_to_label(node, mut state)! }
		.label_stmt { g.reach_label(node, mut state)! }
		.index_assign {
			if g.assigns_map_element(node, state) {
				g.map_assignment(node, mut state)!
			} else {
				g.write_element(node, mut state, mut store)!
			}
		}
		.decl_assign, .assign, .selector_assign {
			g.assignment(id, mut state)!
		}
		.assert_stmt {
			if node.children_count !in [1, 2] {
				return g.failure(node, 'unsupported assertion')
			}
			condition := g.assertion_condition(g.a.child(node, 0), mut state)!
			if condition.typ != .boolean {
				return g.failure(node, 'assertion condition must have type bool')
			}
			g.assertion(node, condition.term, state.path)
			if g.loop_repairs.len > 0 {
				g.suggest_counter_edit(g.a.child_node(node, 0), state)
			}
			if node.children_count == 2 {
				// The message is only evaluated when the assertion fails, which
				// ends the program.
				mut failed := State{
					bindings: state.bindings.clone()
					path:     g.path_and(state.path, negate(condition.term))
				}
				g.forget_value(g.a.child(node, 1), mut failed)!
			}
			g.record_fact(condition.term, g.a.child_node(node, 0))
			// Execution only continues when a preceding assertion succeeded. Its
			// obligation was emitted before adding this assumption.
			state.path = g.path_and(state.path, condition.term)
		}
		.if_expr {
			g.branch(node, mut state)!
		}
		.match_stmt {
			g.scalar_match(node, false, mut state)!
		}
		.comptime_if {
			if is_proof_block(node) {
				g.proof_block(node, state)!
			} else {
				g.comptime_branch(node, mut state)!
			}
		}
		.for_stmt {
			g.loop_within_budget(id, mut state)!
		}
		.comptime_for {
			g.metadata_loop(node, mut state)!
		}
		.break_stmt, .continue_stmt {
			g.loop_jump(node, mut state)!
		}
		.asm_stmt {
			g.inline_asm(node, mut state)!
		}
		.for_in_stmt {
			g.loop_within_budget(id, mut state)!
		}
		.block {
			depth := g.unsafe_depth
			if node.value == 'unsafe' { g.unsafe_depth++ }
			defer { g.unsafe_depth = depth }
			// An `unsafe` block of supported statements is checked like a plain
			// block. V drops bounds checks inside it, so an out-of-bounds index is
			// undefined behavior there; the in-bounds obligations still apply, and
			// pointer operations it permits are still rejected by the translation.
			// `for a, b := 0, n; a < b; {` is a block of the declaration and the loop.
			if node.value !in ['', 'unsafe', 'for_c_style_multi', flat.fn_contract_runtime_marker] {
				return g.failure(node, 'unsupported block `${node.value}`')
			}
			outer_names := state.bindings.keys()
			g.statements(g.a.children_of(node), mut state)!
			for name in state.bindings.keys() {
				if name !in outer_names {
					state.bindings.delete(name)
				}
			}
		}
		.return_stmt {
			if g.in_defer {
				return g.failure(node, 'return inside a defer block is unsupported')
			}
			if g.return_mode != '' {
				g.fallible_return(node, mut state)!
				state.path = 'false'
				return
			}
			if g.return_bindings.len > 0 {
				g.check_named_return(node, mut state)!
				state.path = 'false'
				return
			}
			mut returned := Value{ typ: .void }
			if g.return_type == .void {
				if node.children_count != 0 {
					return g.failure(node, 'void function cannot return a value')
				}
			} else {
				if g.returns_several() {
					g.return_several(node, mut state)!
					state.path = 'false'
					return
				}
				if node.children_count != 1 {
					return g.failure(node, 'return requires one value')
				}
				returned_expr := g.a.child_node(node, 0)
				mut value := if g.is_worker_wait(returned_expr, state) {
					g.wait_worker(g.a.child_node(returned_expr, 0), mut state)!
				} else if g.return_type == .opaque {
					g.forwarded_opaque(g.a.child(node, 0), state) or {
						g.expression(g.a.child(node, 0), mut state)!
					}
				} else if g.return_type.is_float() {
					g.expression_for_storage(g.a.child(node, 0), g.return_type, mut state)!
				} else {
					g.expecting_enum(g.a.child(node, 0), g.return_enum, mut state)!
				}
				if g.return_type == .array && g.return_fixed >= 0 && value.typ == .array
					&& value.fixed_length < 0 && !g.in_contract
					&& g.a.node(g.unwrap_value(g.a.child(node, 0))).kind == .array_literal {
					// V gives `return [1.5, 2.5]` the fixed type of the result.
					value = if value.element_type == g.return_element {
						Value{ ...value, fixed_length: g.return_fixed }
					} else {
						Value{ typ: .opaque }
					}
				}
				// The caller receives the array or the reference itself.
				if g.return_type == .opaque { g.escape_value(value, state) }
				value = g.adopt_shape(node, value, g.return_type, g.return_record, g.return_element,
					g.return_fixed, '', state)!
				returned = g.convert_value(node, value, g.return_type, g.return_record)!
				if g.return_type == .array && (returned.element_type != g.return_element
					|| returned.fixed_length != g.return_fixed) {
					return g.failure(node, 'returned array shape does not match the result type')
				}
			}
			g.check_return(node, returned, state)!
			state.path = 'false'
		}
		.expr_stmt {
			if node.children_count == 1 {
				expr := g.a.child_node(node, 0)
				if expr.kind == .empty { return }
				if expr.kind == .infix && expr.op == .arrow {
					g.channel_send(expr, mut state)!
					return
				}
				if is_append(expr) {
					g.append_element(expr, mut state)!
					return
				}
				if expr.kind == .spawn_expr {
					g.spawn_statement(expr, mut state)!
					return
				}
				if expr.kind == .select_stmt {
					g.select_statement(expr, mut state)!
					return
				}
				if expr.kind == .comptime_if {
					g.statement(g.a.child(node, 0), mut state)!
					return
				}
				if expr.kind == .dump_expr {
					g.expression(g.a.child(node, 0), mut state)!
					return
				}
				if expr.kind == .lock_expr {
					g.lock_block(expr, mut state)!
					return
				}
				if expr.kind == .postfix && expr.op in [.inc, .dec] {
					g.increment(expr, mut state)!
					return
				}
				if expr.kind == .or_expr {
					// `f()!` and `f() or { ... }` statements discard the payload.
					g.discards_payload = true
					defer { g.discards_payload = false }
					g.expression(g.a.child(node, 0), mut state)!
					return
				}
			}
			if node.children_count != 1 || g.a.child_node(node, 0).kind != .call {
				if node.children_count == 1 {
					return g.failure(node,
						'unsupported expression statement `${g.a.child_node(node, 0).kind}`')
				}
				return g.failure(node, 'unsupported expression statement')
			}
			call := g.a.child_node(node, 0)
			if call.value == '__v_compile_error' {
				// The build fails where this branch is selected.
				state.path = 'false'
				return
			}
			if g.is_worker_wait(call, state) {
				g.wait_worker(g.a.child_node(call, 0), mut state)!
				return
			}
			if g.is_builtin_panic(call, 'panic' in state.bindings) {
				g.builtin_panic(call, mut state)!
				return
			}
			if g.is_builtin_exit(call, 'exit' in state.bindings) {
				// The program ends without running defers or postconditions.
				code := g.expression(g.a.child(call, 1), mut state)!
				if !code.typ.is_integer() && code.typ != .opaque {
					return g.failure(call, 'exit requires an integer code')
				}
				state.path = 'false'
				return
			}
			g.expression(g.a.child(node, 0), mut state)!
		}
		else {
			return g.failure(node, 'unsupported verification statement `${node.kind}`')
		}
	}
}

// lock_block translates `lock x { ... }` and `rlock x { ... }`. The shared
// objects are not modeled, and other threads can have changed them, and what
// they point to, before the lock was taken.
fn (mut g Generator) lock_block(node &flat.Node, mut state State) ! {
	if node.children_count < 1 { return g.failure(node, 'unsupported lock block') }
	children := g.a.children_of(node)
	for id in children[..children.len - 1] {
		g.opaque_operand(id, state) or {
			return g.failure(node, 'a lock requires an unmodeled shared object')
		}
	}
	body := children.last()
	if g.a.node(body).kind != .block { return g.failure(node, 'unsupported lock block') }
	g.unseen_effect(node, true, mut state)!
	g.statement(body, mut state)!
	g.memory_write()
}

// lock_value translates `x := rlock s { s.n }`. Other threads can write the object before
// the lock is taken and after it is released.
fn (mut g Generator) lock_value(node &flat.Node, mut state State) !Value {
	if node.children_count < 1 || g.in_contract || g.constant_stack.len > 0 {
		return g.failure(node, 'unsupported lock expression')
	}
	children := g.a.children_of(node)
	for id in children[..children.len - 1] {
		g.opaque_operand(id, state) or {
			return g.failure(node, 'a lock requires an unmodeled shared object')
		}
	}
	g.unseen_effect(node, true, mut state)!
	names := state.bindings.keys()
	value := g.value_branch(children.last(), mut state)!
	for name in state.bindings.keys() {
		if name !in names { state.bindings.delete(name) }
	}
	if value.typ in [.dictionary, .channel, .worker, .void] {
		return g.failure(node, 'unsupported value of a lock expression')
	}
	g.escape_value(value, state)
	g.unseen_effect(node, true, mut state)!
	return g.rewritten_buffers(value)
}

// lasting_variable translates `mut static x := v`, which keeps its value between calls, and
// `shared x := v`, which other threads can change. Every use reads an unknown value.
fn (mut g Generator) lasting_variable(node &flat.Node, mut state State) ! {
	name := g.a.child_node(node, 0)
	if node.children_count != 2 || name.kind != .ident || name.value == '_' || g.in_contract
		|| g.declares_checked_types() {
		return g.failure(node, 'unsupported static or shared variable')
	}
	if name.value in state.bindings {
		return g.failure(name, 'variable `${name.value}` is already declared')
	}
	g.forget_value(g.a.child(node, 1), mut state)!
	state.bindings[name.value] = Binding{
		value:  Value{ typ: .opaque }
		is_mut: true
	}
}

fn (mut g Generator) assignment(assignment_id flat.NodeId, mut state State) ! {
	node := g.a.node(assignment_id)
	count := node.value.int()
	if node.kind == .decl_assign && count >= 2 && node.value == count.str()
		&& node.children_count == count + 1 && g.a.child_node(node, 1).kind == .call {
		g.destructure_named_call(node, count, mut state)!
		return
	}
	if count >= 2 && node.value == count.str() && node.op == .assign
		&& node.kind in [.decl_assign, .assign] {
		g.multi_assignment(node, count, mut state)!
		return
	}
	if node.kind == .decl_assign && node.value in ['static', 'shared', 'volatile'] {
		g.lasting_variable(node, mut state)!
		return
	}
	if node.children_count != 2 || node.value != '' {
		return g.failure(node, 'only single-variable assignments are supported')
	}
	lhs := g.a.child_node(node, 0)
	if node.kind != .decl_assign && g.is_global_target(g.a.child(node, 0), state) {
		if lhs.kind == .ident {
			file, _ := g.node_source(lhs)
			id := g.global_decls[g.modules[file]][lhs.value]
			declaration := if id == flat.empty_node { flat.Node{} } else { *g.a.node(id) }
			if (id == flat.empty_node && g.declares_checked_types()) || g.checked_type(g.modules[file], declaration.typ_text(), true) {
				return g.failure(node, 'writes to a global of a checked type are unsupported')
			}
		}
		if node.op == .assign {
			g.unmodeled_write(node, mut state)!
		} else {
			g.unmodeled_update(node, mut state)!
		}
		return
	}
	if is_dynamic_field(lhs) && node.kind != .decl_assign {
		g.dynamic_field(lhs, mut state)!
		if node.op != .assign {
			g.unmodeled_update(node, mut state)!
			return
		}
		g.unmodeled_write(node, mut state)!
		return
	}
	if node.kind == .selector_assign && lhs.kind == .selector && lhs.children_count == 1 {
		if g.is_unknown_place(g.a.child(node, 0), state) {
			g.write_place(node, mut state)!
			return
		}
		if g.writes_unmodeled_memory(g.a.child(node, 0), state) {
			// `p.x += 1` would also need the arithmetic checks of the update.
			if node.op != .assign {
				g.unmodeled_update(node, mut state)!
				return
			}
			g.unmodeled_write(node, mut state)!
			return
		}
		if g.selects_element(g.a.child(lhs, 0)) {
			g.assign_element_field(node, g.a.child(lhs, 0), mut state)!
			return
		}
		g.assign_field(node, lhs, mut state)!
		return
	}
	if lhs.kind == .ident && lhs.value == '_' && lhs.children_count == 0 && node.op == .assign {
		// `_ = x` or `_ := f()` evaluates the value and drops it.
		rhs := g.a.child(node, 1)
		if _ := g.opaque_operand(rhs, state) {
		} else {
			g.expression(rhs, mut state)!
		}
		return
	}
	if lhs.kind == .prefix && lhs.op == .mul && lhs.children_count == 1 && node.op == .assign {
		if pointer := g.opaque_operand(g.a.child(lhs, 0), state) {
			if pointer.pointer {
				g.unmodeled_write(node, mut state)!
				return
			}
		}
	}
	if lhs.kind == .prefix && lhs.op == .mul && lhs.children_count == 1 && node.op == .assign
		&& node.kind == .assign && !g.declares_checked_types() {
		inner := g.a.child_node(lhs, 0)
		if inner.kind == .ident && inner.children_count == 0 {
			target := state.bindings[inner.value] or { Binding{} }
			if target.is_mut && target.value.typ == .record && target.value.interface_name == '' {
				// `*m = x` of a `mut m` struct parameter stores a whole struct.
				g.check_local_effect(node)!
				value := g.expression(g.a.child(node, 1), mut state)!
				if value.typ == .opaque && !value.pointer {
					state.bindings[inner.value] = Binding{
						is_mut: true
						value:  g.symbolic_record(target.value.record_name, inner.value)
					}
					return
				}
				if value.typ != .record || value.record_name != target.value.record_name {
					return g.failure(node, 'expected assignment of the same struct type')
				}
				state.bindings[inner.value] = Binding{ value: value, is_mut: true }
				return
			}
		}
	}
	if lhs.kind == .prefix && lhs.op == .mul && lhs.children_count == 1 && node.op == .assign
		&& !g.moves_target(g.a.child(lhs, 0)) && !g.declares_checked_types()
		&& node.kind == .assign {
		// `*p = x` writes the target of a reference or any other memory.
		g.check_local_effect(node)!
		pointer := g.forgotten_value(g.a.child(lhs, 0), mut state)!
		if pointer.typ !in [.reference, .opaque] {
			return g.failure(lhs, 'assignment requires a local variable')
		}
		g.forget_value(g.a.child(node, 1), mut state)!
		g.unseen_effect(node, true, mut state)!
		return
	}
	if lhs.kind != .ident || lhs.value == '_' {
		return g.failure(lhs, 'assignment requires a local variable')
	}
	saved_enum := g.expected_enum
	g.expected_enum = if node.kind != .decl_assign {
		state.bindings[lhs.value].value.enum_name
	} else {
		''
	}
	active := node.op != .assign && g.can_change(g.a.child(node, 1))
	mark := g.order_mark(active, state)
	wide := if node.kind == .assign && node.op !in [.left_shift_assign, .right_shift_assign,
		.right_shift_unsigned_assign] {
		// `mask &= 0xffffffff`
		g.wide_literal(g.a.child(node, 1), state.bindings[lhs.value].value.typ) or { Value{} }
	} else {
		Value{}
	}
	mut array_lengths := []ArrayFieldLength{}
	mut value := if wide.term != '' {
		wide
	} else {
		g.assignment_value(node, mut state, mut array_lengths) or {
			g.expected_enum = saved_enum
			return err
		}
	}
	g.expected_enum = saved_enum
	if value.typ == .void { return g.failure(node, 'cannot assign a void expression') }
	if node.kind == .decl_assign {
		if lhs.value == 'err' && 'err' in state.bindings && g.err_scopes.len > 0
			&& !g.in_contract && !node.is_mut && !lhs.is_mut
			&& value.typ !in [.dictionary, .channel, .worker] {
			// `err := f()` hides the `err` of the handler around it, which later code of
			// the handler can read again: neither is known from here on.
			g.escape_value(value, state)
			state.bindings['err'] = Binding{ value: Value{ typ: .opaque } }
			return
		}
		if lhs.value in state.bindings {
			return g.failure(lhs, 'variable `${lhs.value}` is already declared')
		}
		if value.typ in [.channel, .worker] && (node.is_mut || lhs.is_mut) {
			return g.failure(node, 'channel and thread handles require immutable bindings')
		}
		if (value.interface_name != '' || value.record_name in g.interfaces) && (node.is_mut || lhs.is_mut) {
			return g.failure(lhs, 'mutable interface bindings are unsupported')
		}
		if value.typ == .dictionary && !g.in_contract
			&& !g.declares_checked_types() && g.a.child_node(node, 1).kind == .map_init {
			function := g.functions[g.function_name] or { Function{} }
			if function.body.any(g.passes_map(it, lhs.value)) {
				// Unseen code can change the map.
				literal := g.a.child_node(node, 1)
				file, _ := g.node_source(literal)
				declared := literal.value_text()
				value = Value{
					typ:       .opaque
					type_name: if declared.starts_with('map[') {
						g.type_name_in(g.modules[file], declared)
					} else {
						'map[]'
					}
				}
			}
		}
		if value.typ == .dictionary && g.a.child_node(node, 1).kind != .map_init {
			return g.failure(node, 'map aliases are unsupported')
		}
		if value.typ == .array && value.fixed_length < 0 {
			g.check_array_source(g.a.child(node, 1), value, node.is_mut || lhs.is_mut, state)!
		}
		mut stored := g.stored_value(value)
		if value.typ == .reference && (node.is_mut || lhs.is_mut)
			&& g.is_reassigned(g.a.node(g.current_node), lhs.value) {
			stored = g.pointer_value(value, state) or { stored }
		}
		// translate_statement advances the epoch after a write, including
		// a declaration that reuses a previous snapshot root's name.
		array_epoch := if array_lengths.len > 0 && g.may_write(assignment_id) {
			g.memory_epoch + 1
		} else {
			g.memory_epoch
		}
		if array_lengths.len > 0 && (node.is_mut || lhs.is_mut) {
			g.mutable_array_roots[lhs.value] = true
		}
		state.bindings[lhs.value] = Binding{
			array_lengths:    array_lengths
			array_epoch:      array_epoch
			value:            stored
			is_mut:           node.is_mut || lhs.is_mut
			array_alias_decl: g.array_alias_declaration(g.a.child_node(node, 1), value)
		}
		return
	}
	previous := state.bindings[lhs.value] or {
		return g.failure(lhs, 'unknown variable `${lhs.value}`')
	}
	if !previous.is_mut && ((!previous.value.typ.is_scalar() && previous.value.typ != .opaque)
		|| g.unsafe_depth == 0 || g.steps_loop(lhs.value)) {
		// V lets `unsafe` code assign to any variable.
		return g.failure(lhs, 'cannot assign to immutable variable `${lhs.value}`')
	}
	if previous.value.typ == .reference {
		return g.failure(node, 'reference rebinding is unsupported')
	}
	if previous.value.typ == .dictionary {
		return g.failure(node, 'whole map assignment is unsupported')
	}
	if node.op == .plus_assign && previous.value.typ == .text && value.typ == .opaque
		&& !value.pointer && value.present == '' && value.type_name in ['', 'string']
		&& previous.value.alias_name == '' && !g.in_contract {
		// V accepted the operator, so both operands are strings.
		value = g.unknown_text(node, state)!
	}
	if node.op == .assign && value.typ == .opaque && !value.pointer
		&& previous.value.typ in [.array, .text] {
		value = g.adopt_shape(node, value, previous.value.typ, '', previous.value.element_type,
			previous.value.fixed_length, previous.value.type_name, state)!
	}
	if previous.value.typ == .array {
		if node.op == .assign && value.typ == .array && value.element_type == .opaque
			&& previous.value.element_type != .opaque && value.fixed_length < 0
			&& previous.value.fixed_length < 0
			&& g.a.node(g.unwrap_value(g.a.child(node, 1))).kind == .array_literal {
			// `a = []`, or a literal of numbers whose values are not known.
			value = Value{
				...value
				element_type: previous.value.element_type
				term:         g.fresh_array(previous.value.element_type)
				type_name:    previous.value.type_name
			}
		}
		if node.op == .assign && value.typ == .array && value.element_type == .opaque
			&& previous.value.element_type != .opaque && value.fixed_length >= 0
			&& value.fixed_length == previous.value.fixed_length {
			// Copies of numbers whose values are not known.
			value = g.adopt_shape(node, Value{ typ: .opaque }, .array, '', previous.value.element_type,
				previous.value.fixed_length, previous.value.type_name, state)!
		}
		if node.op != .assign || value.typ != .array || value.element_type != previous.value.element_type
			|| value.fixed_length != previous.value.fixed_length {
			return g.failure(node, 'array assignment requires matching element types and shape')
		}
		if value.fixed_length < 0 { g.check_array_source(g.a.child(node, 1), value, true, state)! }
		bounds := previous.value.element_bounds
		g.check_range_elements(node, bounds, value, 'assigned', bounds, mut state)
		state.bindings[lhs.value] = Binding{
			...previous
			value: previous.value.reassigned_array(value)
		}
		return
	}
	if previous.value.typ == .record {
		if node.op == .assign && value.typ == .opaque && !value.pointer
			&& previous.value.interface_name == ''
			&& previous.value.record_name !in g.interfaces
			&& !g.record_holds_invariant(previous.value.record_name, 0) {
			// V accepted the value, so it is some struct of this type.
			state.bindings[lhs.value] = Binding{
				value:  g.symbolic_record(previous.value.record_name, lhs.value)
				is_mut: true
			}
			return
		}
		if node.op != .assign && previous.value.interface_name == '' && !g.in_contract
			&& previous.value.record_name !in g.interfaces
			&& (value.typ == .opaque || (value.typ == .record
				&& value.record_name == previous.value.record_name))
			&& !g.record_holds_invariant(previous.value.record_name, 0) {
			// `v += w` calls the overload of `+`.
			g.escape_value(value, state)
			result := g.operator_overload(node, infix_operator(node.op), previous.value, value, mut state)!
			state.bindings[lhs.value] = Binding{
				is_mut: true
				value:  if result.typ == .record
					&& result.record_name == previous.value.record_name {
					result
				} else {
					g.symbolic_record(previous.value.record_name, lhs.value)
				}
			}
			return
		}
		if node.op != .assign || value.record_name != previous.value.record_name {
			return g.failure(node, 'expected assignment of the same struct type')
		}
		state.bindings[lhs.value] = Binding{ value: value, is_mut: true }
		return
	}
	if previous.value.typ == .opaque && node.op == .assign && value.typ != .opaque
		&& previous.value.fn_type == '' && value.typ !in [.dictionary, .channel, .worker]
		&& value.interface_name == '' {
		// The value, which can point to a local, is no longer modeled.
		g.escape_value(value, state)
		return
	}
	mut old := previous.value
	if old.typ == .opaque && node.op in [.plus_assign, .minus_assign] && old.pointer
		&& (value.typ.is_integer() || (value.typ == .opaque && !value.pointer)) {
		// `p += n` points to other unmodeled memory.
		return
	}
	if active {
		// `x += f(mut x)` can read `x` on either side of the call.
		old = g.settle_value(g.a.child(node, 0), old, false, g.effects_since(mark, state), state)!
	}
	state.bindings[lhs.value] = Binding{
		value:  g.assignment_result(node, old, value, mut state)!
		is_mut: true
	}
}

// multi_assignment translates `a, b := x, y`, `a, b = b, a` and `a, b = f()`.
// V evaluates every value before it stores any, so a swap reads the old
// values. Arrays, maps, handles, references and interfaces keep the
// single-assignment rules and are rejected here.
fn (mut g Generator) multi_assignment(node &flat.Node, count int, mut state State) ! {
	children := g.a.children_of(node)
	mut targets := []flat.NodeId{}
	mut values := []Value{}
	start := g.order_mark(children.any(g.can_change(it)), state)
	call_id := if children.len == count + 1 { g.unwrap_value(children[1]) } else { flat.empty_node }
	if children.len == count + 1 && g.a.node(call_id).kind == .call {
		// `a, b = f()` of a call with several results.
		targets << children[0]
		targets << children[2..]
		mut outputs := []Value{}
		g.outputs_wanted = count
		g.call_with_results(g.a.node(call_id), mut state, true, false, mut outputs)!
		if outputs.len != count {
			return g.failure(node, 'multiple assignment has the wrong number of values')
		}
		values = outputs.clone()
	} else if children.len == count + 1 && g.a.node(children[1]).kind == .or_expr {
		// `a, b := f()!` and `a, b := f() or { return }`.
		targets << children[0]
		targets << children[2..]
		mut outputs := []Value{}
		g.outputs_wanted = count
		g.destructure_outcome(g.a.node(children[1]), mut state, mut outputs)!
		if outputs.len != count {
			return g.failure(node, 'multiple assignment has the wrong number of values')
		}
		values = outputs.clone()
	} else if children.len == 2 * count {
		for i in 0 .. count {
			targets << children[2 * i]
		}
		for i in 0 .. count {
			lhs := g.a.node(children[2 * i])
			rhs_id := children[2 * i + 1]
			target := if node.kind == .assign && lhs.kind == .ident {
				(state.bindings[lhs.value] or { Binding{} }).value
			} else {
				Value{}
			}
			values << if target.typ == .array {
				g.array_assignment_value(rhs_id, target, mut state)!
			} else if target.enum_name != '' {
				g.expecting_enum(rhs_id, target.enum_name, mut state)!
			} else {
				g.expression(rhs_id, mut state)!
			}
		}
	} else if children.len == count + 1
		&& g.a.node(children[1]).kind in [.if_expr, .match_stmt, .comptime_if] && !g.in_contract {
		// Evaluate the branch once, before writing any destination.
		targets << children[0]
		targets << children[2..]
		result := g.expression(children[1], mut state)!
		if result.slots.len == count {
			values = result.slots.clone()
		} else {
			values = []Value{len: count, init: Value{ typ: .opaque }}
		}
	} else {
		return g.failure(node, 'unsupported multiple assignment')
	}
	mut seen := map[string]bool{}
	for i, target_id in targets {
		lhs := g.a.node(target_id)
		// A later value can run a call that writes the bytes of this one.
		value := g.reread_buffers(values[i], start, state)
		if lhs.kind != .ident || lhs.children_count != 0 {
			if node.kind == .decl_assign || lhs.kind !in [.index, .selector] {
				return g.failure(lhs, 'multiple assignment requires local variables')
			}
			for other in targets {
				target := g.a.node(other)
				if target.kind == .ident && g.mentions_ident(target_id, target.value) {
					return g.failure(lhs, 'a target of a multiple assignment depends on another one')
				}
			}
			g.store_place(lhs, target_id, value, mut state)!
			continue
		}
		if lhs.value == '_' { continue }
		if seen[lhs.value] {
			return g.failure(lhs, 'a variable can be assigned once per multiple assignment')
		}
		seen[lhs.value] = true
		if value.typ in [.dictionary, .channel, .worker, .reference, .void]
			|| value.interface_name != '' || value.record_name in g.interfaces {
			return g.failure(lhs, 'multiple assignment of this value type is unsupported')
		}
		if value.typ == .array && value.fixed_length < 0 { g.alias_array(lhs, value, state)! }
		if node.kind == .decl_assign {
			if lhs.value in state.bindings {
				return g.failure(lhs, 'variable `${lhs.value}` is already declared')
			}
			state.bindings[lhs.value] = Binding{
				value:  g.stored_value(value)
				is_mut: node.is_mut || lhs.is_mut
			}
			continue
		}
		previous := state.bindings[lhs.value] or {
			return g.failure(lhs, 'unknown variable `${lhs.value}`')
		}
		if !previous.is_mut && ((!previous.value.typ.is_scalar() && previous.value.typ != .opaque)
			|| g.steps_loop(lhs.value)) {
			// V lets `unsafe` code assign to any variable.
			return g.failure(lhs, 'cannot assign to immutable variable `${lhs.value}`')
		}
		if previous.value.typ == .array && value.typ == .array
			&& previous.value.element_type == value.element_type
			&& previous.value.fixed_length == value.fixed_length
			&& previous.value.element_bounds == '' {
			state.bindings[lhs.value] = Binding{
				...previous
				value: previous.value.reassigned_array(value)
			}
			continue
		}
		if previous.value.typ == .opaque && previous.value.fn_type == '' && value.typ != .opaque {
			g.escape_value(value, state)
			continue
		}
		if previous.value.typ == .array && value.typ == .opaque && !value.pointer
			&& previous.value.element_bounds == '' {
			adopted := g.adopt_shape(lhs, value, .array, '', previous.value.element_type,
				previous.value.fixed_length, previous.value.type_name, state)!
			// It can be another name of any array.
			if adopted.fixed_length < 0 { g.alias_array(lhs, adopted, state)! }
			state.bindings[lhs.value] = Binding{
				value:  adopted
				is_mut: true
			}
			continue
		}
		if previous.value.typ in [.array, .dictionary, .channel, .worker, .reference]
			|| previous.value.interface_name != '' || previous.value.record_name in g.interfaces {
			return g.failure(lhs, 'multiple assignment of this value type is unsupported')
		}
		stored := if value.typ == .opaque && previous.value.typ == .record
			&& !g.record_holds_invariant(previous.value.record_name, 0) {
			// V accepted the value, so it is some struct of this type.
			g.symbolic_record(previous.value.record_name, lhs.value)
		} else if value.typ == .opaque && previous.value.typ == .text {
			g.fresh_text(lhs.value)
		} else if previous.value.typ == .record || value.typ == .record {
			if value.typ != .record || value.record_name != previous.value.record_name {
				return g.failure(lhs, 'expected assignment of the same struct type')
			}
			value
		} else if previous.value.typ in [.text, .opaque] || value.typ == .text {
			if value.typ != previous.value.typ {
				return g.failure(lhs, 'expected assignment of the same type')
			}
			value
		} else {
			g.stored_value(Value{
				...g.coerce(node, value, previous.value.typ, false)!
				typ: previous.value.typ
			})
		}
		state.bindings[lhs.value] = Binding{
			value:  stored
			is_mut: true
		}
	}
}

// steps_loop reports whether a `for` loop of the function declares `name`. Writing it
// changes how often the loop runs.
fn (g &Generator) steps_loop(name string) bool {
	function := g.functions[g.function_name] or { return true }
	return function.body.any(g.declares_step(it, name))
}

fn (g &Generator) declares_step(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	children := g.a.children_of(node)
	if node.kind == .for_in_stmt && children.len > 1
		&& children[..2].any(int(it) >= 0 && g.a.node(it).value == name) {
		return true
	}
	return children.any(g.declares_step(it, name))
}

// store_place stores one value of `a[i], a[j] = a[j], a[i]` in memory that is no
// local: the index is checked, and everything the function can reach through
// the same memory gets unknown values.
fn (mut g Generator) store_place(lhs &flat.Node, id flat.NodeId, value Value, mut state State) ! {
	if value.typ in [.dictionary, .channel, .worker, .void] || !g.is_steady_place(id, state)
		|| g.declares_checked_types() {
		return g.failure(lhs, 'multiple assignment requires local variables')
	}
	// V stores to a map without looking the key up.
	owner := g.opaque_operand(g.a.child(lhs, 0), state) or { Value{} }
	if lhs.kind == .index && container_kind(owner.type_name) == 'map' {
		g.forget_value(g.a.child(lhs, 1), mut state)!
	} else {
		g.forget_value(id, mut state)!
	}
	g.escape_value(value, state)
	g.expose_place(lhs, id, state)!
	g.unseen_effect(lhs, true, mut state)!
}

fn (mut g Generator) assignment_result(node &flat.Node, previous Value, rhs Value, mut state State) !Value {
	if node.op != .assign && previous.typ == .float32 && rhs.typ == .opaque {
		// An `f64` operand widens the operation before the result is stored.
		return g.fresh_scalar(g.source_text(node), previous.typ)
	}
	mut value := rhs
	if node.op != .assign && node.children_count == 2 && previous.typ != .opaque {
		value = g.adopt_shift(g.a.child(node, 1), infix_operator(node.op), value, previous.typ)
	}
	// `x *= n` with a float `x` converts an integer `n` as `x * n` does.
	converts := previous.typ.is_float() && value.typ.is_integer() && !value.is_literal
		&& node.op in [.plus_assign, .minus_assign, .mul_assign, .div_assign]
	if !converts
		&& node.op !in [.left_shift_assign, .right_shift_assign, .right_shift_unsigned_assign] {
		compound := node.op != .assign
		value = g.coerce(node, value, previous.typ, compound) or {
			if !compound || g.in_contract || g.constant_stack.len > 0 { return err }
			operator := infix_operator(node.op)
			if value.typ == .opaque || previous.typ == .opaque {
				if previous.pointer || (previous.typ != .opaque && !previous.typ.is_integer()
					&& !previous.typ.is_float()) {
					return err
				}
				// `|`, `&` and `^` cannot be overloaded and always fit.
				if operator !in [.amp, .pipe, .xor] {
					g.unknown_operator(node, operator, previous, value, mut state) or { return err }
					g.open_goal(node, 'the result fits its type', '${g.source_text(node)} fits', mut
						state)
				}
			} else {
				// C computes in another type than V, before it stores the result.
				g.mixed_operands(node, operator, previous, value, mut state)!
			}
			if previous.typ == .opaque {
				return Value{ typ: .opaque, type_name: previous.type_name }
			}
			return g.fresh_scalar(g.source_text(node), previous.typ)
		}
	}
	mut result := value
	if node.op != .assign {
		op := infix_operator(node.op)
		if op == .none {
			return g.failure(node, 'unsupported assignment operator `${node.op}`')
		}
		result = g.binary(node, op, previous, value, mut state)!
	}
	return g.stored_value(Value{ ...result, typ: previous.typ })
}

// infix_operator returns the operator that a compound assignment applies.
fn infix_operator(op flat.Op) flat.Op {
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
		else { flat.Op.none }
	}
}

// guard_results evaluates `a, b := f()` of an `if` and gives the condition that the call
// succeeded, and the variables of the branch where it did.
fn (mut g Generator) guard_results(guard &flat.Node, count int, mut state State) !(string, map[string]Binding) {
	mut outputs := []Value{}
	g.abstract_present = ''
	g.outputs_wanted = count
	g.call_with_results(g.a.child_node(guard, 1), mut state, true, false, mut outputs)!
	mut present := g.abstract_present
	g.abstract_present = ''
	if outputs.len != count {
		return g.failure(guard, 'named return destructuring has the wrong number of bindings')
	}
	if present == '' { present = g.fresh_scalar('the call succeeded', .boolean).term }
	mut bindings := map[string]Binding{}
	for i, value in outputs {
		lhs := g.a.child_node(guard, if i == 0 { 0 } else { i + 1 })
		if lhs.kind != .ident || lhs.value in state.bindings || lhs.value in bindings {
			return g.failure(guard, 'expected fresh guard bindings')
		}
		if lhs.value == '_' { continue }
		g.check_guard_payload(guard, lhs, value, state)!
		bindings[lhs.value] = Binding{ value: value, is_mut: guard.is_mut || lhs.is_mut }
	}
	return present, bindings
}

fn (mut g Generator) branch(node &flat.Node, mut state State) ! {
	if node.children_count !in [2, 3] {
		return g.failure(node, 'unsupported conditional')
	}
	guard := g.a.child_node(node, 0)
	mut name := ''
	mut payload := Value{}
	mut condition := Value{}
	count := guard.value.int()
	mut results := map[string]Binding{}
	is_multiple := guard.kind == .decl_assign && count >= 2 && guard.value == count.str()
		&& guard.children_count == count + 1 && g.a.child_node(guard, 1).kind == .call
	if is_multiple {
		// `if a, b := f() { ... }`
		name = '_'
		term, bindings := g.guard_results(guard, count, mut state)!
		condition = Value{ typ: .boolean, term: term }
		results = bindings.clone()
	} else if guard.kind == .decl_assign && guard.children_count == 2 && guard.value == '' {
		lhs := g.a.child_node(guard, 0)
		name = lhs.value
		if lhs.kind != .ident || name in state.bindings || name == '' {
			return g.failure(guard, 'expected one fresh guard binding')
		}
		outcome := g.outcome(g.a.child(guard, 1), mut state)!
		g.check_guard_payload(guard, lhs, outcome, state)!
		condition = Value{ typ: .boolean, term: outcome.present }
		payload = Value{ ...outcome, present: '' }
	} else {
		condition = g.known_condition(node, g.expression(g.a.child(node, 0), mut state)!)
	}
	if condition.typ != .boolean {
		return g.failure(node, 'if condition must have type bool')
	}
	g.record_fact(condition.term, guard)
	mut yes := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, condition.term)
	}
	if name !in ['', '_'] {
		lhs := g.a.child_node(guard, 0)
		yes.bindings[name] = Binding{ value: payload, is_mut: guard.is_mut || lhs.is_mut }
	}
	for result, binding in results { yes.bindings[result] = binding }
	g.statement(g.a.child(node, 1), mut yes)!
	mut no := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, negate(condition.term))
	}
	if node.children_count == 3 {
		outer_err := no.bindings['err'] or { Binding{} }
		had_err := 'err' in no.bindings
		if name != '' {
			no.bindings['err'] = Binding{
				value: error_value()
			}
			g.err_scopes << ErrScope{ had: had_err, outer: outer_err, loops: g.loop_frames.len }
		}
		defer {
			if name != '' { g.err_scopes.delete_last() }
		}
		g.statement(g.a.child(node, 2), mut no)!
		if name != '' { restore_err(mut no, had_err, outer_err) }
	}
	g.merge_states(node, condition.term, yes, no, mut state)!
}

fn (mut g Generator) merge_states(node &flat.Node, condition string, yes State, no State, mut state State) ! {
	mut joined_array := false
	// Only names already in the outer scope survive a branch. SSA definitions
	// keep both branch values independent, including when one branch returns.
	for name, original in state.bindings.clone() {
		left := yes.bindings[name] or { return g.failure(node, 'lost branch binding `${name}`') }
		right := no.bindings[name] or { return g.failure(node, 'lost branch binding `${name}`') }
		value := if original.value.typ == .dictionary {
			g.merge_map(node, condition, original.value, left.value, right.value)!
		} else if original.value.typ == .channel {
			g.merge_channel(condition, left.value, right.value)
		} else if original.value.typ == .worker {
			joined := g.merge_term(condition, left.value.joined, right.value.joined, .boolean)
			Value{ ...original.value, joined: joined }
		} else if original.value.typ == .record {
			g.merge_record(condition, left.value, right.value)
		} else if left.value.term == right.value.term && left.value.length == right.value.length {
			left.value
		} else if original.value.typ in [.array, .text] {
			if original.value.typ == .array && original.is_mut { joined_array = true }
			g.merge_sequence(node, condition, left.value, right.value)!
		} else {
			Value{
				...g.define('(ite ${condition} ${left.value.term} ${right.value.term})',
					original.value.typ)
				enum_name:  original.value.enum_name
				alias_name: original.value.alias_name
			}
		}
		// A guard joins paths both at a short-circuit operator and at
		// the end of the branch. Mutable lengths require the same epoch.
		if original.array_lengths.len > 0 && (node.kind == .if_expr
			|| (node.kind == .infix && node.op in [.logical_and, .logical_or]))
			&& (!original.is_mut || original.array_epoch == g.memory_epoch)
			&& !g.escaped[name] && !g.escaped_headers[name]
			&& left.array_lengths == original.array_lengths && right.array_lengths == original.array_lengths {
			state.bindings[name] = Binding{ ...original, value: value }
			continue
		}
		state.bindings[name] = Binding{
			value:            value
			is_mut:           original.is_mut
			array_alias_decl: original.array_alias_decl
		}
	}
	// The first view of a conditional buffer may be taken after this join.
	if joined_array && g.array_buffers.len > 0 && !g.aliases_memory {
		g.merge_array_views(condition, yes, no, state)
	}
	state.path = g.path_or(yes.path, no.path)
}

fn negate(term string) string {
	return match term {
		'true' { 'false' }
		'false' { 'true' }
		else { '(not ${term})' }
	}
}

fn (mut g Generator) path_and(left string, right string) string {
	if left == 'false' || right == 'false' { return 'false' }
	if left == 'true' { return right }
	if right == 'true' || left == right { return left }
	term := g.define('(and ${left} ${right})', .boolean).term
	if g.with_context { g.conjunctions[term] = [left, right] }
	return term
}

fn (mut g Generator) path_or(left string, right string) string {
	if left == 'true' || right == 'true' { return 'true' }
	if left == 'false' { return right }
	if right == 'false' || left == right { return left }
	return g.define('(or ${left} ${right})', .boolean).term
}

fn (mut g Generator) assertion(node &flat.Node, condition string, path string) {
	g.obligation(node, 'assertion: ${g.source_text(node)}', condition, path)
	g.mark_replay('')
}

fn (g &Generator) source_text(node &flat.Node) string {
	_, source := g.node_source(node)
	mut start := int(node.pos.offset)
	mut end := int(node.pos.end)
	if node.kind in [.selector_assign, .index_assign] && node.children_count > 1 {
		// The position of an assignment is the one of its operator.
		start = int(g.a.child_node(node, 0).pos.offset)
		end = int(g.a.child_node(node, node.children_count - 1).pos.end)
	}
	return if start >= 0 && end > start && end <= source.len {
		source[start..end].trim_space()
	} else {
		node.kind.str()
	}
}

// known_definitions gives the definitions so far without a copy of them.
fn (g &Generator) known_definitions() []string {
	// Definitions are only added behind this view, and a shorter list is always a copy.
	return unsafe { g.definitions[..g.definitions.len] }
}

// known_inputs gives the inputs so far without a copy of them.
fn (g &Generator) known_inputs() []Input {
	// As for the definitions, nothing writes to the elements of the view.
	return unsafe { g.inputs[..g.inputs.len] }
}

fn (mut g Generator) obligation(node &flat.Node, description string, condition string, path string) {
	file, source := g.node_source(node)
	line, column := source_position(source, node.pos.offset)
	logic := g.logic()
	g.obligations << &Obligation{
		function_name:  g.function_name
		file:           file
		line:           line
		column:         column
		description:    description
		path_condition: path
		known:          g.known_facts(path)
		condition:      condition
		logic:          logic
		literal_ranks:  g.known_literal_ranks()
		definitions:    g.known_definitions()
		smtlib:         '\n(assert ${path})\n(assert (not ${condition}))\n(check-sat)\n'
		inputs:         g.known_inputs()
		dependencies:   g.dependencies.clone()
	}
}

fn (mut g Generator) destructure_named_call(node &flat.Node, count int, mut state State) ! {
	mut outputs := []Value{}
	g.outputs_wanted = count
	g.call_with_results(g.a.child_node(node, 1), mut state, true, false, mut outputs)!
	if outputs.len != count {
		return g.failure(node, 'named return destructuring has the wrong number of bindings')
	}
	for i, value in outputs {
		lhs := g.a.child_node(node, if i == 0 { 0 } else { i + 1 })
		if lhs.kind != .ident {
			return g.failure(lhs, 'named return destructuring requires local identifiers')
		}
		if lhs.value == '_' { continue }
		if lhs.value in state.bindings {
			return g.failure(lhs, 'variable `${lhs.value}` is already declared')
		}
		// A dynamic array result can share its buffer with another result or
		// a constant, like any call result that becomes mutable.
		if (node.is_mut || lhs.is_mut) && value.typ == .array && value.fixed_length < 0 {
			g.alias_array(lhs, value, state)!
		}
		state.bindings[lhs.value] = Binding{
			value:  value
			is_mut: node.is_mut || lhs.is_mut
		}
	}
}

// Preserve source expressions for diagnostics without using them in proofs.
// Only descend through conjunctions. Neither side of a disjunction alone is known.
fn (mut g Generator) record_fact(term string, node &flat.Node) {
	if !g.with_context || term in ['', 'true', 'false'] || term in g.source_facts { return }
	text := g.source_text(node)
	g.source_facts[term] = text
	g.source_facts[negate(term)] = '!(${text})'
}

fn (g &Generator) known_facts(path string) []string {
	if !g.with_context { return [] }
	mut stack := [path]
	mut seen := map[string]bool{}
	mut facts := []string{}
	for stack.len > 0 {
		term := stack.pop()
		if term in seen { continue }
		seen[term] = true
		if text := g.source_facts[term] {
			facts << text
		} else if children := g.conjunctions[term] {
			stack << children[1]
			stack << children[0]
		}
	}
	return facts
}

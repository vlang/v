module verify

import os
import v.flat
import v.parser
import v.pref
import v.scanner
import v.token

// SourceFile is an immutable source snapshot and its resolved import aliases.
// module_name identifies a module across files; imports maps aliases to those identities.
pub struct SourceFile {
pub:
	file        string
	source      string
	module_name string
	imports     map[string]string
	// Dependency files supply callees; only their reachable functions are checked.
	is_dependency bool
	// Signature files, such as `builtin`, only describe callees for abstract calls.
	signatures_only bool
	// A signature file of a declaration that this build leaves out, as in
	// `impl_d_flag.v`. It only describes functions no other source declares.
	is_inactive bool
	// The module has other files that are not among the sources.
	is_partial bool
	// Errors of V's type checker in this file. A function that contains one is
	// skipped, and so is what depends on its body.
	type_errors []SourceError
}

// SourceError is an error that V's type checker reports at a line of a file.
pub struct SourceError {
pub:
	line    int
	message string
}

// SkippedFunction describes a function for which no proof is claimed.
pub struct SkippedFunction {
pub:
	function_name string
	file          string
	line          int
	column        int
	reason        string
}

// SourceImport records an import spelling and its local alias.
pub struct SourceImport {
pub:
	module_name string
	alias       string
	functions   []string
}

// collect_imports finds the imports of a file, also in top-level `$if` branches,
// whose functions can be checked whichever branch the target selects.
fn collect_imports(a &flat.FlatAst, id flat.NodeId, mut imports []flat.NodeId) {
	if int(id) < 0 || int(id) >= a.nodes.len { return }
	node := a.node(id)
	if node.kind == .import_decl { imports << id }
	if node.kind !in [.file, .comptime_if, .block] { return }
	for child in a.children_of(node) { collect_imports(a, child, mut imports) }
}

fn import_alias(node &flat.Node) string {
	return if node.typ_text() != '' { node.typ_text() } else { node.value.all_after_last('.') }
}

// Only a path of unconditional imports guarantees that the checker saw
// the module's constants. Other paths can include inactive $if branches.
fn unconditional_main_imports(direct map[string][]string) map[string]bool {
	mut reached := map[string]bool{}
	mut pending := ['main']
	for pending.len > 0 {
		owner := pending.pop()
		for imported in direct[owner] {
			if imported == 'main' || imported in reached { continue }
			reached[imported] = true
			pending << imported
		}
	}
	return reached
}

// source_imports reads imports without evaluating compile-time expressions.
pub fn source_imports(file string, source string) ![]SourceImport {
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	prefs.preserve_comptime_conditionals = true
	prefs.preserve_fn_contracts = true
	mut p := parser.Parser.new(prefs)
	a := p.parse_text(file, source)
	check_parse_diagnostics(p)!
	mut result := []SourceImport{}
	for raw in a.file_node_ids {
		if raw < 0 || raw >= a.nodes.len { continue }
		mut imports := []flat.NodeId{}
		collect_imports(a, flat.NodeId(raw), mut imports)
		for id in imports {
			node := a.node(id)
			if node.kind == .import_decl {
				alias := import_alias(node)
				mut functions := []string{}
				for candidate in a.nodes {
					if candidate.kind != .call || candidate.children_count < 1 { continue }
					callee_id := direct_target(a, &candidate)
					if int(callee_id) < 0 || int(callee_id) >= a.nodes.len { continue }
					callee := a.node(callee_id)
					if callee.kind != .selector || callee.children_count != 1 { continue }
					owner_id := a.child(callee, 0)
					if int(owner_id) < 0 || int(owner_id) >= a.nodes.len { continue }
					owner := a.node(owner_id)
					if owner.kind == .ident && owner.value == alias && callee.value !in functions {
						functions << callee.value
					}
				}
				result << SourceImport{node.value, alias, functions}
			}
		}
	}
	return result
}

fn check_parse_diagnostics(p &parser.Parser) ! {
	for diagnostic in p.diagnostics {
		if diagnostic.severity !in ['warning:', 'notice:'] {
			return error('${diagnostic.file}:${diagnostic.line}:${diagnostic.column}: ${diagnostic.message}')
		}
	}
}

// generate_partial checks supported functions and records unsupported functions individually.
// It does not resolve imports or run the compiler or solver; use generate_sources for modules.
pub fn generate_partial(file string, source string, word_bits int) !Program {
	return generate_sources([SourceFile{ file: file, source: source, module_name: 'main' }], word_bits)
}

// generate_sources produces obligations across a resolved collection of source snapshots.
// Unsupported functions and their callers are skipped. Callers must type-check the same
// sources, enforce obligation dependencies, and report skipped functions as incomplete coverage.
pub fn generate_sources(sources []SourceFile, word_bits int) !Program {
	return generate_selected(sources, word_bits)
}

// Selection narrows proof generation and optionally compares a scalar implementation
// against a separate reference function on the same symbolic inputs.
@[params]
pub struct Selection {
pub:
	only               string
	equivalent         string
	with_context       bool
	requirements       []string
	replay             bool
	against            []SourceFile
	preserve_contracts bool
	infer_contracts    bool
}

// generate_selected verifies one exact root name and its dependencies, or all
// roots when only is empty. The compiler must still check the complete snapshot.
pub fn generate_selected(sources []SourceFile, word_bits int, selection Selection) !Program {
	if selection.against.len == 0 {
		if selection.preserve_contracts { return error('--preserve-contracts requires --against') }
		mut unused := VersionTrace{}
		return generate_snapshot(sources, word_bits, selection, mut unused)
	}
	if selection.only == '' || selection.equivalent != '' || selection.infer_contracts {
		return error('version comparison requires one --only name without --equivalent or inference')
	}
	mut old := VersionTrace{ enabled: true, contracts: selection.preserve_contracts }
	before := generate_snapshot(selection.against, word_bits, selection, mut old)!
	mut current := VersionTrace{ enabled: true, contracts: selection.preserve_contracts, next_symbol: old.next_symbol }
	after := generate_snapshot(sources, word_bits, selection, mut current)!
	goal := compare_returns(old, current)!
	mut goals := before.obligations.clone()
	goals << after.obligations
	if selection.preserve_contracts {
		goals << comparison_goal(current, goal.definitions, 'accepts all inputs allowed by ${old.file}',
			'(=> ${old.pre} ${current.pre})')
		goals << comparison_goal(current, goal.definitions, 'preserves postconditions of ${old.file}',
			'(=> (and ${old.pre} ${current.post}) ${old.post})')
	}
	goals << goal
	return Program{ ...after, obligations: goals, functions: before.functions + after.functions }
}

fn generate_snapshot(sources []SourceFile, word_bits int, selection Selection, mut trace VersionTrace) !Program {
	only := selection.only
	for policy in selection.requirements {
		if policy !in proof_attributes && policy !in effect_requirements {
			return error('unknown verification requirement `${policy}`')
		}
	}
	if word_bits !in [32, 64] {
		return error('verification requires a 32-bit or 64-bit int target')
	}
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	prefs.preserve_comptime_conditionals = true
	prefs.preserve_fn_contracts = true
	mut p := parser.Parser.new(prefs)
	mut node_files := map[int]string{}
	mut source_texts := map[string]string{}
	mut modules := map[string]string{}
	mut imports := map[string]map[string]string{}
	mut type_errors := map[string][]SourceError{}
	for input in sources {
		if input.type_errors.len > 0 { type_errors[input.file] = input.type_errors }
	}
	mut replay_modules := map[string]string{}
	mut dependency_files := map[string]bool{}
	mut signature_parser := parser.Parser.new(prefs)
	mut signature_modules := map[string]string{}
	mut inactive_parser := parser.Parser.new(prefs)
	mut inactive_modules := map[string]string{}
	for input in sources {
		if input.is_inactive {
			inactive_parser.parse_text(input.file, input.source)
			inactive_modules[input.file] = input.module_name
			continue
		}
		if input.signatures_only {
			signature_parser.parse_text(input.file, input.source)
			signature_modules[input.file] = input.module_name
			continue
		}
		if input.file in source_texts { return error('duplicate source file `${input.file}`') }
		start := p.a.nodes.len
		p.parse_text(input.file, input.source)
		for index in start .. p.a.nodes.len {
			node := p.a.nodes[index]
			if node.pos.id > 0 { node_files[int(node.pos.id)] = input.file }
		}
		source_texts[input.file] = input.source
		modules[input.file] = input.module_name
		imports[input.file] = input.imports
		dependency_files[input.file] = input.is_dependency
	}
	p.lower_modules(0)
	for file, name in modules {
		if name != '' { p.a.resolved_module_dirs[name] = os.dir(file) }
	}
	p.lower_imported_features()
	check_parse_diagnostics(p)!
	mut a := p.a
	mut functions := []flat.NodeId{}
	mut function_files := map[int]string{}
	mut declarations := map[string]flat.NodeId{}
	mut duplicate_functions := map[string]bool{}
	mut declaration_groups := map[string][]flat.NodeId{}
	mut public_functions := map[string]bool{}
	mut conditional_functions := map[string]bool{}
	mut direct_imports := map[string][]string{}
	mut constants := map[string]map[string]flat.NodeId{}
	mut globals := map[string]map[string]flat.NodeId{}
	mut skipped := []SkippedFunction{}
	attributes := declaration_attributes(a)
	mut levels := map[string]string{}
	mut covered := map[string]bool{}
	mut unsupported_files := map[string]string{}
	mut translated_files := map[string]bool{}
	mut unsupported_modules := map[string]string{}
	// Declarations inside a top-level `$if` are verified whichever branch the
	// target selects, like the declarations of a target-specific file family.
	mut conditional := map[int]bool{}
	for raw in a.file_node_ids {
		file_node := a.node(flat.NodeId(raw))
		if file_node.children_count == 0 { continue }
		file := file_node.value
		mut module_name := modules[file]
		if module_name == '' {
			module_name = 'main'
			for child in a.children_of(file_node) {
				node := a.node(child)
				if node.kind == .module_decl { module_name = node.value }
			}
			modules[file] = module_name
		}
		mut own := module_name.all_after_last('.')
		for child in a.children_of(file_node) {
			node := a.node(child)
			if node.kind == .module_decl { own = node.value }
		}
		if own != 'main' && own !in imports[file] {
			// `graphql.name` in the module `graphql` is the name of the module itself.
			mut names := imports[file].clone()
			names[own] = module_name
			imports[file] = names.clone()
		}
		if source_has_hash_directive(file, source_texts[file], prefs) {
			unsupported_modules[module_name] = 'C macro definitions or unknown compiler directives can change module semantics and are unsupported'
		}
		if execution := first_top_level_execution(a, flat.NodeId(raw)) {
			if dependency_files[file] {
				unsupported_modules[module_name] = 'module contains unchecked top-level execution'
			} else {
				node := a.node(execution)
				line, column := source_position(source_texts[file], node.pos.offset)
				skipped << SkippedFunction{
					function_name: qualified_function(module_name, '<top-level>')
					file:          file
					line:          line
					column:        column
					reason:        'top-level code is outside the supported function verification scope'
				}
			}
		}
		for child in a.children_of(file_node) {
			node := a.node(child)
			if node.kind == .import_decl {
				if imported := imports[file][import_alias(node)] {
					direct_imports[module_name] << imported
				}
			}
			if node.kind == .module_decl {
				if selection.replay && !dependency_files[file] {
					replay_modules[file] = node.value
				}
				for attr in attributes[int(child)] {
					if attribute_name(attr) == 'translated' { translated_files[file] = true }
					if attribute_name(attr) != 'verify' { continue }
					level := attr.all_after(':').trim_space().trim("'").trim('"')
					if module_name in levels && levels[module_name] != level {
						return error('conflicting verification levels for module `${module_name}`')
					}
					levels[module_name] = level
				}
			}
			if node.kind == .module_decl
				&& attributes[int(child)].any(!is_neutral_module_attribute(it)) {
				unsupported_files[file] = 'module attributes are unsupported in verification'
			}
			mut declared := []flat.NodeId{}
			if node.kind in [.fn_decl, .c_fn_decl] {
				declared << child
			} else if node.kind == .comptime_if {
				collect_conditional_functions(a, child, mut declared)
				for id in declared { conditional[int(id)] = true }
			}
			for id in declared {
				name := qualified_function(module_name, a.node(id).value)
				if name in declarations { duplicate_functions[name] = true }
				declarations[name] = id
				declaration_groups[name] << id
				public_functions[name] = a.node(id).op == .arrow
				if attributes[int(id)].any(it.starts_with('if ')) {
					conditional_functions[name] = true
				}
				functions << id
				function_files[int(id)] = file
			}
			if node.kind == .const_decl {
				mut module_constants := constants[module_name]
				collect_constants(a, child, attributes, mut module_constants)
				constants[module_name] = module_constants
			} else if node.kind == .global_decl {
				mut module_constants := constants[module_name]
				block_unresolved_values(a, child, mut module_constants)
				constants[module_name] = module_constants
				mut module_globals := globals[module_name]
				for field_id in a.children_of(node) {
					if int(field_id) < 0 { continue }
					field := a.node(field_id)
					if field.kind != .field_decl { continue }
					// A global declared twice, as in `$if` branches, stays unknown.
					module_globals[field.value] = if field.value in module_globals {
						flat.empty_node
					} else {
						field_id
					}
				}
				globals[module_name] = module_globals
			} else if node.kind == .comptime_if {
				mut module_constants := constants[module_name]
				block_unresolved_values(a, child, mut module_constants)
				constants[module_name] = module_constants
				mut module_globals := globals[module_name]
				collect_conditional_globals(a, child, mut module_globals)
				globals[module_name] = module_globals
			}
		}
	}
	mut g := Generator{
		version:        trace
		replay_modules: replay_modules
		global_decls:   globals
		with_context:   selection.with_context
		a:              a
		word_bits:      word_bits
		node_files:     node_files
		translated:     translated_files
		sources:        source_texts
		modules:        modules
	}
	g.conditional_functions = conditional_functions.clone()
	g.file_imports = imports.clone()
	g.main_imports = unconditional_main_imports(direct_imports)
	for raw in a.file_node_ids {
		file_node := a.node(flat.NodeId(raw))
		module_name := modules[file_node.value]
		mut prefixes := g.module_type_imports[module_name]
		for alias, target in imports[file_node.value] {
			if alias in prefixes && prefixes[alias] != target {
				prefixes[alias] = unresolved_type
			} else {
				prefixes[alias] = target
			}
		}
		mut import_ids := []flat.NodeId{}
		collect_imports(a, flat.NodeId(raw), mut import_ids)
		for child in import_ids {
			import_node := a.node(child)
			alias := import_alias(import_node)
			// Different $if branches can import distinct modules as the same
			// name. The loader leaves that name out of the file's imports.
			if alias !in imports[file_node.value] && import_node.value !in ['C', 'JS'] {
				prefixes[alias] = unresolved_type
			}
			if import_node.children_count == 0 { continue }
			mut symbols := g.selective_imports[module_name]
			// A conditional selection can disappear and expose a local type.
			imported := if child in a.children_of(file_node) {
				imports[file_node.value][alias] or { '' }
			} else {
				''
			}
			for symbol_id in a.children_of(import_node) {
				symbol := a.node(symbol_id).value_text()
				if symbol == '' { continue }
				target := if imported == '' { '' } else { qualified_function(imported, symbol) }
				previous := g.file_selections[file_node.value][symbol] or { target }
				g.file_selections[file_node.value][symbol] = if previous == target {
					target
				} else {
					''
				}
				symbols[symbol] = if symbol in symbols && symbols[symbol] != imported {
					''
				} else {
					imported
				}
			}
			g.selective_imports[module_name] = symbols
		}
		g.module_type_imports[module_name] = prefixes
	}
	// A bare name in an imported alias can resolve to a builtin for type
	// inference. Node IDs from the signature AST cannot be used in g.a.
	mut builtins := map[string]flat.NodeId{}
	signature_attributes := declaration_attributes(signature_parser.a)
	for raw in signature_parser.a.file_node_ids {
		root := signature_parser.a.node(flat.NodeId(raw))
		if root.children_count == 0 || signature_modules[root.value] != 'builtin' { continue }
		for child in signature_parser.a.children_of(root) {
			kind := signature_parser.a.node(child).kind
			if kind == .const_decl {
				collect_constants(signature_parser.a, child, signature_attributes, mut builtins)
			} else if kind == .comptime_if {
				block_unresolved_values(signature_parser.a, child, mut builtins)
			}
		}
	}
	for name, init in builtins {
		if name in constants['builtin'] { continue }
		constants['builtin'][name] = flat.empty_node
		if init != flat.empty_node {
			g.builtin_constant_types[name] = g.constant_type(signature_parser.a, init)
		}
	}
	// Signatures let a call to a skipped or unavailable function be abstracted.
	// They also show which aliases overload operators, before types resolve.
	collect_signatures(signature_parser.a, signature_modules, true, mut g.signatures)
	collect_signatures(a, modules, false, mut g.signatures)
	mut inactive_signatures := map[string]Signature{}
	collect_signatures(inactive_parser.a, inactive_modules, true, mut inactive_signatures)
	// Types that these files declare can carry ranges or invariants, also
	// through aliases, which are not loaded.
	inactive_types := inactive_parser.a.nodes.filter(it.kind == .type_decl
		|| (it.kind == .struct_decl
			&& inactive_parser.a.children_of(it).any(inactive_parser.a.node(it).kind == .fn_contract))).map(it.value)
	for name, signature in inactive_signatures {
		if name in g.signatures || name in declarations
			|| signature.parameters.any(type_names(it.typ).any(it.all_after_last('.') in inactive_types)) {
			g.hidden_functions[name] = true
			continue
		}
		g.signatures[name] = signature
	}
	for raw in inactive_parser.a.file_node_ids {
		file_node := inactive_parser.a.node(flat.NodeId(raw))
		module_name := inactive_modules[file_node.value]
		for id in inactive_parser.a.children_of(file_node) {
			node := inactive_parser.a.node(id)
			if node.kind != .global_decl { continue }
			for field_id in inactive_parser.a.children_of(node) {
				name := inactive_parser.a.node(field_id).value
				if name == '' || name in constants[module_name] { continue }
				// A global of a file that this build leaves out is not known.
				constants[module_name][name] = flat.empty_node
				g.global_decls[module_name][name] = flat.empty_node
			}
		}
	}
	for name, _ in g.signatures {
		symbol := name.all_after_last('.')
		if symbol != name && (symbol in overloadable_operators || symbol in ['[]', '[]=']) {
			g.overloads[symbol] = true
		}
	}
	for raw in inactive_parser.a.file_node_ids {
		file_node := inactive_parser.a.node(flat.NodeId(raw))
		for id in inactive_parser.a.children_of(file_node) {
			node := inactive_parser.a.node(id)
			if node.kind != .fn_decl || node.op != .arrow { continue }
			name := qualified_function(inactive_modules[file_node.value], node.value)
			if name in g.signatures && name !in declarations { public_functions[name] = true }
		}
	}
	g.collect_structs(false, attributes)!
	if selection.only == '' {
		// For one function, the goals of the others that write a field are not checked.
		mut partial := map[string]bool{}
		for input in sources {
			if input.is_partial { partial[modules[input.file]] = true }
		}
		g.mark_nonnegative_fields(partial)
	}
	c_decls := g.standard_c_decls()
	// The compiler accepts one declaration per target-specific file of a family,
	// such as `bits.v` and `bits.c.v`. Verify each declaration separately; a
	// call depends on all of them, so the proof holds whichever one is built.
	mut member_names := map[int]string{}
	for name, ids in declaration_groups {
		if ids.len < 2 || !ids.all(a.node(it).kind == .fn_decl) { continue }
		files := ids.map(function_files[int(it)])
		is_conditional := ids.any(conditional[int(it)])
		if !is_conditional && !is_source_override_group(files) { continue }
		duplicate_functions[name] = false
		mut members := []string{}
		for id in ids {
			mut member := '${name}@${os.file_name(function_files[int(id)])}'
			if is_conditional {
				line, _ := source_position(source_texts[function_files[int(id)]], a.node(id).pos.offset)
				member += ':${line}'
			}
			member_names[int(id)] = member
			members << member
		}
		g.override_groups[name] = members
	}
	for file, module_name in modules {
		g.constant_scopes[file] = constants[module_name]
	}
	g.module_constants = constants.clone()
	mut roots := map[string]bool{}
	mut failures := map[string]string{}
	mut function_modules := map[string]string{}
	for id in functions {
		file := function_files[int(id)]
		module_name := modules[file]
		g.file = file
		g.source = source_texts[file]
		original := a.nodes[int(id)]
		name := member_names[int(id)] or { qualified_function(module_name, original.value) }
		a.nodes[int(id)].value = name
		function_modules[name] = module_name
		if !dependency_files[file] && (only == '' || only == name || selection.equivalent == name) {
			roots[name] = true
		}
		for attr in attributes[int(id)] {
			if attribute_name(attr) in proof_attributes {
				if attr !in proof_attributes {
					return error('verification attribute `${attr}` takes no arguments')
				}
				g.policies[name] << attr
			}
		}
		if original.op == .arrow { public_functions[name] = true }
		if module_name in unsupported_modules {
			failures[name] = unsupported_modules[module_name]
			continue
		}
		if duplicate_functions[name] {
			failures[name] = 'multiple declarations require target-dependent selection or contain a duplicate'
			continue
		}
		if file in unsupported_files {
			failures[name] = unsupported_files[file]
			continue
		}
		if builtin := c_decls[int(id)] {
			if attributes[int(id)].len == 0 {
				g.c_builtins[module_name][builtin] = true
				continue
			}
		}
		if original.kind != .fn_decl || original.value.contains(':') {
			failures[name] = 'foreign function body is unavailable'
			continue
		}
		mut unsupported_attribute := ''
		for attr in attributes[int(id)] {
			if attr !in proof_attributes && !is_neutral_function_attribute(attr) {
				unsupported_attribute = attr
				break
			}
		}
		if unsupported_attribute != '' {
			failures[name] = 'unsupported function attribute `${unsupported_attribute}`'
			continue
		}
		mut end := a.formatter_node_ends[int(id)] or { int(original.pos.end) }
		if end <= int(original.pos.offset) {
			// Operator overloads such as `==` record no end; use the matching `}`.
			end = function_body_end(file, g.source, int(original.pos.offset), prefs)
		}
		first_line, _ := source_position(g.source, original.pos.offset)
		last_line, _ := source_position(g.source, end)
		invalid := type_errors[file].filter(it.line >= first_line && it.line <= last_line)
		if invalid.len > 0 {
			failures[name] = 'V type checking reports: ${invalid[0].message}'
			continue
		}
		function_preflight(file, g.source, int(original.pos.offset), end, prefs) or {
			failures[name] = err.msg()
			continue
		}
		mut locals := map[string]bool{}
		collect_local_names(a, id, mut locals)
		resolve_call_targets(mut a, id, module_name, imports[file], g.file_selections[file], declarations,
			public_functions, locals) or {
			failures[name] = err.msg()
			continue
		}
		function := g.collect_function(id) or {
			failures[name] = err.msg()
			continue
		}
		level := levels[module_name]
		if (level == 'platinum' || (level == 'gold' && public_functions[name]))
			&& original.typ_text() !in ['', 'void'] && function.ensures.len == 0 {
			failures[name] = '${level} verification requires a postcondition on this function'
			continue
		}
		g.functions[name] = Function{ ...function, file: file }
	}
	for name in g.functions.keys() {
		g.resolve_calls(name) or { failures[name] = err.msg() }
	}
	if trace.enabled {
		target := g.functions[only] or { return error('unavailable comparison function `${only}`') }
		if target.calls.len > 0 || target.measure != '' || (target.requires.len > 0 && !trace.contracts)
			|| !target.result_type.is_scalar() || target.parameters.any(it.name == '_') {
			return error('version comparison requires a scalar function without calls, recursion or preconditions')
		}
		if target.parameters.any(it.typ in [.array, .text]) && selection.requirements.any(it in effect_requirements) {
			return error('effect requirements need scalar comparison inputs')
		}
		g.policies[only] << ['total', 'no_alloc']
	}
	if selection.equivalent != '' {
		if selection.equivalent !in roots {
			return error('unknown reference function `${selection.equivalent}`')
		}
		g.prepare_reference(only, selection.equivalent)!
	}
	if only != '' {
		if only !in roots { return error('no selected function named `${only}`') }
		skipped = skipped.filter(it.function_name == only)
	}
	// A skipped body cannot establish a contract. Walk only the dependency closure
	// of selected functions, and discard every partially emitted obligation.
	mut colors := map[string]int{}
	for name in g.functions.keys() {
		if name !in failures && name in roots {
			g.order_supported_function(name, mut colors, mut failures)
		}
	}
	// Ordering can visit a dependency before discovering that its caller must
	// be skipped. Retain only dependencies of successfully ordered roots.
	// The reverse order visits each caller before its callees.
	mut reachable := map[string]bool{}
	for name in g.order.reverse() {
		function := g.functions[name]
		if name !in roots && name !in reachable { continue }
		reachable[name] = true
		for callee in function.calls { reachable[callee] = true }
	}
	g.order = g.order.filter(it in reachable)
	// Apply the request to the whole closure before checking any call.
	for name in g.order {
		for policy in selection.requirements {
			if policy !in g.policies[name] { g.policies[name] << policy }
		}
	}
	g.collect_generic_types()
	g.collect_early_functions()
	mut contracts := []SourceEdit{}
	mut checked_names := []string{}
	mut checked := 0
	mut selected_checked := 0
	for name in g.order {
		function := g.functions[name]
		mut blocked := ''
		mut abstracted := []string{}
		for callee in function.calls {
			if callee in failures {
				if g.can_abstract(callee) {
					abstracted << callee
					continue
				}
				blocked = callee
				break
			}
		}
		if blocked == '' { g.abstract_callees(name, abstracted) }
		if blocked != '' {
			failures[name] = 'depends on skipped function `${blocked}`: ${failures[blocked]}'
			continue
		}
		g.file = function.file
		g.source = source_texts[function.file]
		g.constants = constants[function_modules[name]]
		start := g.obligations.len
		g.map_overflow = false
		g.opaque_maps = false
		g.verify_policy_and_body(function) or {
			g.obligations = g.obligations[..start].clone()
			mut reason := err.msg()
			if g.map_overflow {
				g.opaque_maps = true
				g.verify_policy_and_body(function) or {
					g.obligations = g.obligations[..start].clone()
					reason = err.msg()
					failures[name] = reason
				}
				g.opaque_maps = false
			} else {
				failures[name] = reason
			}
			if name in failures { continue }
		}
		if selection.infer_contracts && name == only {
			contracts << g.infer_contract(function)!
		}
		if trace.enabled {
			trace = g.version_trace(function)!
		}
		checked_names << name
		checked++
		if name in roots {
			selected_checked++
			covered[function_modules[name]] = true
		}
	}
	for id in functions {
		node := a.node(id)
		// A C prototype has no V body to check. A call to an unmodeled one
		// skips its caller instead.
		if node.value !in failures || node.kind == .c_fn_decl { continue }
		file := function_files[int(id)]
		if node.value !in roots && (only == '' || node.value !in reachable) { continue }
		line, column := source_position(source_texts[file], node.pos.offset)
		skipped << SkippedFunction{node.value, file, line, column, failures[node.value]}
	}
	if trace.enabled && (checked != 1 || skipped.len != 0 || trace.result == '') {
		reason := if skipped.len > 0 { skipped[0].reason } else { 'missing return' }
		return error('incomplete version comparison of `${only}`: ${reason}')
	}
	mut required := selection.equivalent != '' || selection.requirements.len > 0
	for omission in skipped {
		if g.policies[omission.function_name].len > 0 { required = true }
		module_name := modules[omission.file]
		level := levels[module_name] or { continue }
		if !covered[module_name] || level in ['silver', 'gold', 'platinum']
			|| (level == 'bronze' && public_functions[omission.function_name]) {
			required = true
			break
		}
	}
	return Program{ contracts: contracts, functions: checked, selected_functions: selected_checked, obligations: g.obligations, skipped: skipped, requires_coverage: required, checked_names: checked_names, abstract_callers: checked_names.filter(g.calls_unseen[it]) }
}

// is_source_override_group mirrors the compiler's acceptance of one declaration
// per file of a family: files that differ only by a backend or architecture
// suffix, or that do once the OS qualifier of the one `.c.v` file among them is
// cut (`bits_windows.c.v` beside `bits.v`).
fn is_source_override_group(files []string) bool {
	mut family := ''
	mut os_family := ''
	mut same_family := true
	mut same_os_family := true
	mut c_files := 0
	mut specialized := false
	mut seen := map[string]bool{}
	for file in files {
		if seen[file] || !file.ends_with('.v') { return false }
		stem := file[..file.len - 2]
		dot := stem.last_index_u8(`.`)
		mut base := stem
		if dot >= 0 && stem[dot + 1..] in source_override_suffixes {
			base = stem[..dot]
			specialized = true
		}
		mut os_base := base
		if file.ends_with('.c.v') {
			os_base = source_override_base_without_os(base)
			c_files++
		}
		if seen.len == 0 {
			family = base
			os_family = os_base
		} else {
			same_family = same_family && base == family
			same_os_family = same_os_family && os_base == os_family
			if !same_family && !same_os_family { return false }
		}
		seen[file] = true
	}
	return specialized && (same_family || (same_os_family && c_files == 1))
}

// source_override_os_qualifiers lists the OS qualifiers a `.c.v` file name may
// end with, the longer of two that share an ending first, as the compiler does.
const source_override_os_qualifiers = ['_android_outside_termux', '_wasm32_emscripten', '_dragonfly',
	'_serenity', '_freebsd', '_openbsd', '_solaris', '_windows', '_default', '_android', '_termux',
	'_netbsd', '_darwin', '_linux', '_macos', '_haiku', '_vinix', '_nix', '_bsd', '_ios', '_qnx']

// source_override_base_without_os returns the family of a `.c.v` file whose
// `.c.v` is already cut off. Everything after `_d_`/`_notd_` names a define.
fn source_override_base_without_os(base string) string {
	name := base.all_after_last('/').all_after_last('\\')
	if name.contains('_d_') || name.contains('_notd_') { return base }
	for qualifier in source_override_os_qualifiers {
		if name.len > qualifier.len && name.ends_with(qualifier) {
			return base[..base.len - qualifier.len]
		}
	}
	return base
}

const source_override_suffixes = ['c', 'js', 'native', 'wasm', 'amd64', 'x64', 'x86_64', 'arm64',
	'aarch64', 'x86', 'i386', 'i486', 'i586', 'i686', 'x32', 'x86_32', 'ia-32', 'ia32', 'arm32',
	'aarch32', 'arm', 'armv7', 'armv7l', 'rv32', 'risc-v32', 'riscv32', 'rv64', 'risc-v64', 'risc-v',
	'riscv', 'riscv64', 'ppc', 'ppc32', 'powerpc', 'ppc64', 'ppc64le', 's390x', 'loongarch64',
	'sparc64', 'wasm32']

fn qualified_function(module_name string, name string) string {
	return if module_name in ['', 'main'] { name } else { '${module_name}.${name}' }
}

// Script statements remain file children in the formatter AST. The compiler
// creates their implicit entry point later, so checking named functions alone
// must not claim complete coverage of those statements or conditional branches.
fn first_top_level_execution(a &flat.FlatAst, id flat.NodeId) ?flat.NodeId {
	if int(id) < 0 || int(id) >= a.nodes.len { return none }
	node := a.node(id)
	match node.kind {
		.empty, .fn_decl, .c_fn_decl, .struct_decl, .field_decl, .global_decl, .const_decl,
		.const_field, .enum_decl, .enum_field, .type_decl, .interface_decl, .interface_field,
		.import_decl, .module_decl, .directive, .param {
			return none
		}
		.file, .block, .comptime_if {
			for child in a.children_of(node) {
				if execution := first_top_level_execution(a, child) { return execution }
			}
			return none
		}
		.expr_stmt {
			// Formatter mode preserves these diagnostic-only compile-time calls.
			if node.children_count == 1 {
				child := a.child_node(node, 0)
				if child.kind == .call && child.children_count > 0 {
					callee := a.child_node(child, 0)
					if callee.kind == .ident && child.value in ['__v_compile_warn', '__v_compile_notice',
						'__v_compile_error']
						&& callee.value in [r'$compile_warn', r'$compile_notice', r'$compile_error'] {
						return none
					}
				}
			}
			return id
		}
		else { return id }
	}
}

fn declaration_attributes(a &flat.FlatAst) map[int][]string {
	mut attributes := map[int][]string{}
	for node in a.nodes {
		if node.kind == .directive && node.value.starts_with('@attributes:') {
			// The parser stores attribute strings in the directive payload.
			attributes[node.value.all_after(':').int()] = unsafe { flat.node_payload_at(node.payload) }.generic_params
		}
	}
	return attributes
}

fn collect_constants(a &flat.FlatAst, id flat.NodeId, attributes map[int][]string, mut constants map[string]flat.NodeId) {
	for value_id in a.children_of(a.node(id)) {
		if int(value_id) < 0 { continue }
		value := a.node(value_id)
		// `markused` only keeps a declaration through dead-code elimination.
		if value.value in constants || attributes[int(id)].any(it != 'markused')
			|| attributes[int(value_id)].any(it != 'markused') {
			constants[value.value] = flat.empty_node
		} else if value.children_count == 1 {
			constants[value.value] = a.child(value, 0)
		}
	}
}

fn block_unresolved_values(a &flat.FlatAst, id flat.NodeId, mut constants map[string]flat.NodeId) {
	if int(id) < 0 || int(id) >= a.nodes.len { return }
	node := a.node(id)
	if node.kind in [.const_decl, .global_decl] {
		for child in a.children_of(node) {
			if int(child) < 0 { continue }
			constants[a.node(child).value] = flat.empty_node
		}
		return
	}
	for child in a.children_of(node) { block_unresolved_values(a, child, mut constants) }
}

fn (mut g Generator) order_supported_function(name string, mut colors map[string]int, mut failures map[string]string) bool {
	if name in failures { return false }
	if colors[name] == 2 { return true }
	if colors[name] == 1 {
		failures[name] = 'recursive calls require a termination proof and are unsupported'
		return false
	}
	function := g.functions[name] or {
		failures[name] = 'function body is unsupported or unavailable'
		return false
	}
	colors[name] = 1
	mut abstracted := []string{}
	for callee in function.calls {
		if colors[callee] == 1 && g.can_abstract(callee) {
			// Recursion without a measure. The call uses the signature of the callee
			// only, and the proof claims nothing about termination.
			abstracted << callee
			continue
		}
		if g.is_unknown_function(callee) {
			abstracted << callee
			continue
		}
		if !g.order_supported_function(callee, mut colors, mut failures) {
			if g.can_abstract(callee) {
				abstracted << callee
				continue
			}
			failures[name] = 'depends on skipped or unavailable function `${callee}`: ${failures[callee]}'
		}
	}
	colors[name] = 2
	if name in failures { return false }
	g.abstract_callees(name, abstracted)
	g.order << name
	return true
}

// abstract_callees turns calls from `name` to skipped functions into
// abstract calls. The caller's proof then no longer depends on them.
fn (mut g Generator) abstract_callees(name string, callees []string) {
	if callees.len == 0 { return }
	for callee in callees { g.abstract_targets[callee] = true }
	function := g.functions[name]
	g.functions[name] = Function{
		...function
		calls: function.calls.filter(it !in callees)
	}
}

fn collect_local_names(a &flat.FlatAst, id flat.NodeId, mut names map[string]bool) {
	// Optional syntax (for example an omitted loop condition) uses empty_node.
	if int(id) < 0 || int(id) >= a.nodes.len { return }
	node := a.node(id)
	if node.kind == .param { names[node.value] = true }
	if node.kind == .select_branch && node.value == 'recv' && node.children_count > 1 {
		names[a.child_node(node, 0).value] = true
	}
	if node.kind == .decl_assign && node.children_count > 0 {
		lhs_id := a.child(node, 0)
		if int(lhs_id) >= 0 && int(lhs_id) < a.nodes.len {
			lhs := a.node(lhs_id)
			if lhs.kind == .ident { names[lhs.value] = true }
		}
		count := node.value.int()
		if count >= 2 && node.value == count.str() && node.children_count == count + 1 {
			for index in 2 .. count + 1 {
				binding := a.child_node(node, index)
				if binding.kind == .ident { names[binding.value] = true }
			}
		}
	}
	for child in a.children_of(node) { collect_local_names(a, child, mut names) }
}

// Both import discovery and qualification need the name below a type argument.
fn direct_target(a &flat.FlatAst, call &flat.Node) flat.NodeId {
	id := a.child(call, 0)
	if int(id) < 0 || int(id) >= a.nodes.len { return id }
	target := a.node(id)
	if target.kind == .index && target.children_count == 2 { return a.child(target, 0) }
	return id
}

fn resolve_call_targets(mut a flat.FlatAst, id flat.NodeId, module_name string, imports map[string]string, selected map[string]string, declarations map[string]flat.NodeId, public_functions map[string]bool, locals map[string]bool) ! {
	if id == flat.empty_node { return }
	if int(id) < 0 || int(id) >= a.nodes.len { return error('invalid syntax node in function') }
	node := a.nodes[int(id)]
	if node.kind == .call && node.children_count > 0 {
		callee_id := direct_target(a, &node)
		if int(callee_id) < 0 || int(callee_id) >= a.nodes.len {
			return error('unavailable call target')
		}
		callee := a.nodes[int(callee_id)]
		if callee.kind == .ident && callee.value !in locals {
			name := qualified_function(module_name, callee.value)
			// `import m { f }` names `m.f`. A name that the module also declares, or
			// that two imports give, stays unresolved.
			target := selected[callee.value] or { '' }
			if name in declarations {
				if callee.value in selected {
					return error('`${callee.value}` is both declared and imported')
				}
				a.nodes[int(callee_id)].value = name
			} else if target != '' && (target in declarations || target in public_functions) {
				if !public_functions[target] {
					return error('imported function `${target}` is not public')
				}
				a.nodes[int(callee_id)].value = target
			}
		} else if callee.kind == .selector && callee.children_count == 1 {
			owner_id := a.child(&callee, 0)
			if int(owner_id) < 0 || int(owner_id) >= a.nodes.len {
				return error('unavailable call receiver')
			}
			owner := a.node(owner_id)
			if owner.kind == .ident && owner.value in imports && owner.value !in locals {
				name := qualified_function(imports[owner.value], callee.value)
				if name !in declarations && name !in public_functions {
					return error('unavailable imported function `${name}`')
				}
				if !public_functions[name] && imports[owner.value] != module_name {
					return error('imported function `${name}` is not public')
				}
				a.nodes[int(callee_id)] = flat.Node{ ...callee, kind: .ident, value: name, children_count: 0 }
			} else if owner.children_count <= 1 {
				// `Matrix.identity()` and `svg.Matrix.identity()` call a static method.
				name := static_method_name(a, owner, callee.value, module_name, imports, locals)
				if name in declarations
					&& (name.starts_with(qualified_function(module_name, owner.value))
						|| public_functions[name]) {
					a.nodes[int(callee_id)] = flat.Node{ ...callee, kind: .ident, value: name, children_count: 0 }
				}
			}
		}
	}
	if node.kind == .for_in_stmt && node.value in ['3', '4'] {
		header := node.value.int()
		children := a.children_of(&node)
		if children.len >= header {
			// Range bindings are visible only in the body, not in the
			// bounds or in statements before or after the loop.
			mut body_locals := locals.clone()
			for binding_id in children[..2] {
				if int(binding_id) >= 0 && int(binding_id) < a.nodes.len {
					binding := a.node(binding_id)
					if binding.kind == .ident && binding.value != '_' {
						body_locals[binding.value] = true
					}
				}
			}
			for child in children[2..header] {
				resolve_call_targets(mut a, child, module_name, imports, selected, declarations,
					public_functions, locals)!
			}
			for child in children[header..] {
				resolve_call_targets(mut a, child, module_name, imports, selected, declarations,
					public_functions, body_locals)!
			}
			return
		}
	}
	for child in a.children_of(&node) {
		resolve_call_targets(mut a, child, module_name, imports, selected, declarations, public_functions, locals)!
	}
}

// static_method_name names the function that `Type.method` or `module.Type.method`
// calls if the owner is a type.
fn static_method_name(a &flat.FlatAst, owner &flat.Node, method string, module_name string, imports map[string]string, locals map[string]bool) string {
	marker := flat.static_type_method_name_marker
	if owner.kind == .ident && owner.children_count == 0 && owner.value !in locals {
		return qualified_function(module_name, '${owner.value}${marker}${method}')
	}
	if owner.kind == .selector && owner.children_count == 1 {
		root := a.child_node(owner, 0)
		if root.kind == .ident && root.value in imports && root.value !in locals {
			return qualified_function(imports[root.value], '${owner.value}${marker}${method}')
		}
	}
	return ''
}

// collect_conditional_functions finds the function declarations in every branch
// of a top-level `$if` chain, including nested chains.
fn collect_conditional_functions(a &flat.FlatAst, id flat.NodeId, mut functions []flat.NodeId) {
	if int(id) < 0 || int(id) >= a.nodes.len { return }
	node := a.node(id)
	if node.kind in [.fn_decl, .c_fn_decl] {
		functions << id
		return
	}
	for child in a.children_of(node) {
		collect_conditional_functions(a, child, mut functions)
	}
}

// function_body_end returns the offset after the `}` that closes the body of
// the function declared at `start`, or -1 when the body cannot be found.
fn function_body_end(file string, source string, start int, prefs &pref.Preferences) int {
	if start < 0 || start >= source.len { return -1 }
	mut s := scanner.new_scanner(prefs, .normal)
	s.init(&token.File{ name: file, size: source.len - start }, source[start..])
	mut braces := 0
	for {
		tok := s.scan()
		match tok {
			.eof { return -1 }
			.lcbr { braces++ }
			.rcbr {
				braces--
				if braces == 0 { return start + s.offset }
				if braces < 0 { return -1 }
			}
			else {}
		}
	}
	return -1
}

// comptime_names lists the names that translation supports after `$`: the kinds
// of types in `T is $int`, and calls. `x.$name` stays unsupported.
const comptime_names = ['int', 'float', 'array', 'array_fixed', 'array_dynamic', 'map', 'option',
	'pointer', 'string', 'alias', 'function', 'sumtype', 'd', 'zero', 'new', 'compile_error', 'method',
	'embed_file']

// collect_conditional_globals adds the globals declared below a top-level `$if`. Which
// declaration a target selects is not known.
fn collect_conditional_globals(a &flat.FlatAst, id flat.NodeId, mut names map[string]flat.NodeId) {
	if int(id) < 0 || int(id) >= a.nodes.len { return }
	node := a.node(id)
	if node.kind == .global_decl {
		for field_id in a.children_of(node) {
			if int(field_id) >= 0 && a.node(field_id).kind == .field_decl {
				names[a.node(field_id).value] = flat.empty_node
			}
		}
		return
	}
	if node.kind !in [.comptime_if, .block] { return }
	for child in a.children_of(node) { collect_conditional_globals(a, child, mut names) }
}

fn function_preflight(file string, source string, start int, end int, prefs &pref.Preferences) ! {
	if start < 0 || end <= start || end > source.len {
		return error('function has no reliable source span')
	}
	mut s := scanner.new_scanner(prefs, .normal)
	s.init(&token.File{ name: file, size: end - start }, source[start..end])
	mut previous := token.Token.eof
	mut shared_word := false
	mut declares_shared := false
	for {
		tok := s.scan()
		if tok == .eof { break }
		// Statement `$if` chains are preserved and evaluated for the host target.
		if previous == .dollar && tok !in [.key_shared, .key_if, .key_else, .key_for, .key_struct,
			.key_interface, .key_enum, .lpar] && !(tok == .name && s.lit in comptime_names) {
			return error('unsupported verification syntax `$${if tok == .name {
				s.lit
			} else {
				tok.str()
			}}`')
		}
		// `unsafe` blocks are preserved; translation accepts only bit reinterpretation.
		if tok == .key_shared && previous != .dollar {
			shared_word = true
			previous = tok
			continue
		}
		if shared_word {
			shared_word = false
			// `shared x := v` declares a variable, and `shared` can also be the name of one.
			if tok == .name {
				declares_shared = true
				previous = tok
				continue
			}
			if tok in [.key_mut, .and, .lsbr, .question, .not] {
				return error('unsupported verification syntax `shared`')
			}
		}
		if declares_shared {
			declares_shared = false
			if tok != .decl_assign { return error('unsupported verification syntax `shared`') }
		}
		// `mut volatile x := v`: only this function writes the local.
		if tok == .key_volatile && previous in [.key_asm, .key_mut] {
			previous = tok
			continue
		}
		if tok in [.attribute, .hash, .key_atomic, .key_volatile] || (tok == .name && is_compile_time_name(s.lit)) {
			return error('unsupported verification syntax `${if tok == .name {
				s.lit
			} else {
				tok.str()
			}}`')
		}
		previous = tok
	}
	if previous == .dollar { return error('unsupported verification syntax `$`') }
}

fn source_has_hash_directive(file string, source string, prefs &pref.Preferences) bool {
	mut s := scanner.new_scanner(prefs, .normal)
	s.init(&token.File{ name: file, size: source.len }, source)
	mut directives := []string{}
	mut c_functions := map[string]bool{}
	mut recent := []token.Token{}
	mut recent_names := []string{}
	for {
		tok := s.scan()
		if tok == .eof { break }
		if tok == .hash { directives << s.lit }
		// Remember `fn C.name` prototypes, which V code calls as `C.name(...)`.
		if tok == .name && recent.len == 3 && recent[0] == .key_fn && recent[1] == .name
			&& recent_names[1] == 'C' && recent[2] == .dot {
			c_functions[s.lit] = true
		}
		recent << tok
		recent_names << s.lit
		if recent.len > 3 {
			recent.delete(0)
			recent_names.delete(0)
		}
	}
	module_name := os.base(os.dir(file))
	return directives.any(directive_changes_v_semantics(it, module_name, c_functions))
}

// attribute_name returns the name of a `name` or `name: value` attribute.
fn attribute_name(attr string) string {
	return attr.all_before(':').trim_space()
}

// is_neutral_module_attribute reports whether a module attribute leaves the
// meaning of the module's function bodies unchanged. Globals stay unsupported
// at their uses, so `has_globals` alone does not affect global-free functions.
fn is_neutral_module_attribute(attr string) bool {
	return attribute_name(attr) in ['verify', 'profile', 'has_globals', 'generated', 'manualfree',
		'deprecated', 'deprecated_after']
}

// is_neutral_function_attribute reports whether a function attribute leaves the
// function's V semantics unchanged. Bounds and overflow goals stay in force for
// `direct_array_access` and `ignore_overflow`. A call to a `noreturn` function
// is still treated as one that can return, which only adds paths. A build can
// leave out the calls of a conditional (`if flag ?`) function, see
// `conditional_call`. Export and calling-convention attributes remain unsupported.
fn is_neutral_function_attribute(attr string) bool {
	return attr.starts_with('if ') || attribute_name(attr) in ['inline', 'noinline',
		'direct_array_access', 'ignore_overflow', 'manualfree', 'markused', 'unsafe', 'must_use',
		'deprecated', 'deprecated_after', 'no_profile', 'no_trace', 'reused', 'noreturn', 'export']
}

// directive_changes_v_semantics reports whether a `#` directive can change the C
// meaning of V-generated code. Headers, inserted C, link flags and pkg-config
// inputs belong to the trusted C toolchain, like the default preamble headers.
// Raw C conditionals, `#error` and `#warning` stay in the directive section.
// Macro definitions and `-D`/`-U` flags are accepted when they cannot rename
// identifiers emitted for V code, see `harmless_macro_name`. Other macros,
// forced includes, `#pragma` and unknown directives are rejected.
fn directive_changes_v_semantics(directive string, module_name string, c_functions map[string]bool) bool {
	name := directive.all_before(' ').all_before('\t')
	if name in ['include', 'preinclude', 'postinclude', 'insert', 'pkgconfig'] {
		return false
	}
	// V emits these into the C directive section, where they guard only other
	// directives, not generated function bodies. `#pragma` is rejected: it can
	// change floating-point or optimization semantics.
	if name in ['if', 'ifdef', 'ifndef', 'elif', 'else', 'endif', 'error', 'warning'] {
		return false
	}
	if name in ['define', 'undef'] {
		fields := directive.fields()
		if fields.len < 2 { return true }
		macro := fields[1].all_before('(')
		// A shim macro for a `fn C.name` prototype is only reached as `C.name(...)`.
		return !harmless_macro_name(macro) && !c_functions[macro]
			&& !(name == 'define' && is_module_macro(fields[1], module_name))
	}
	if name != 'flag' {
		return true
	}
	for arg in directive.fields()[1..] {
		if arg.starts_with('-include') || arg.starts_with('-imacros') {
			return true
		}
		if arg.starts_with('-D') || arg.starts_with('-U') {
			macro := arg[2..].all_before('=')
			// `_mm_pause` and the like name x86 intrinsics, which only C code calls.
			if !harmless_macro_name(macro) && !is_module_macro(macro, module_name)
				&& !macro.starts_with('_mm_') {
				return true
			}
		}
	}
	return false
}

// Modules whose name begins macros of the generated C, such as `V_TIME_TICKS_SCOPE`.
const runtime_macro_modules = ['os', 'time', 'thread', 'parallel', 'android', 'int', 'null', 'stage',
	'wy', 'crt', 'legacy', 'manual', 'commit', 'builtin']

// is_module_macro reports whether a C macro is named `V_<MODULE>_NAME`, which only the C
// code of that module uses.
fn is_module_macro(macro string, module_name string) bool {
	return module_name !in runtime_macro_modules && module_name != ''
		&& macro.starts_with('V_${module_name.to_upper()}_')
		&& macro.bytes().all(it.is_capital() || it.is_digit() || it == `_`)
}

// harmless_macro_name reports whether a C macro cannot rename an identifier
// emitted for V code. V emits lowercase locals and module-prefixed names, and
// `CUSTOM_DEFINE_` macros carry `-d` flags, which `$if flag ?` already treats
// as undecided.
fn harmless_macro_name(macro string) bool {
	if macro == '' { return false }
	if macro.starts_with('CUSTOM_DEFINE_') { return true }
	// The generated C defines macros such as `VNORETURN` or `V_COMMIT_HASH`
	// behind `#ifndef` guards, and relies on the C limit macros.
	if macro.starts_with('V') || macro.starts_with('_V') || macro in c_limit_macros
		|| macro.ends_with('_MAX') || macro.ends_with('_MIN') {
		return false
	}
	return !macro.bytes().any(it.is_letter() && it >= `a`)
}

const c_limit_macros = ['NULL', 'EOF', 'CHAR_BIT', 'TRUE', 'FALSE', 'BOOL']

fn (mut g Generator) precondition_feasibility(node &flat.Node, path string) {
	line, column := source_position(g.source, node.pos.offset)
	logic := g.logic()
	g.obligations << &Obligation{
		kind:          .precondition_satisfiable
		function_name: g.function_name
		file:          g.file
		line:          line
		column:        column
		description:   'preconditions are satisfiable'
		condition:     path
		logic:         logic
		literal_ranks: g.known_literal_ranks()
		definitions:   g.known_definitions()
		smtlib:        '\n(assert ${path})\n(check-sat)\n'
		inputs:        g.known_inputs()
	}
}

module types

import os
import v.flat

// A check and a build check the body of a generic function whose type
// parameters all have a constraint as the body of any other function: with
// each type parameter as a type that its constraint admits, the interface
// itself, as any type that implements it, or each type of a set in turn. What
// is wrong with one of them is wrong with the function: `e = x` for `x T` with
// `T Number` and `e int`, as `f64` is not an `int`. The body of a generic
// function with a type parameter without a constraint is left to its
// instances, as before: V checks those. Only what it uses of another module
// that is private there is reported for the function itself, in the program's
// own files (check_generic_fn_body_visibility).

// check_generic_fn_body checks the body of the generic function `node`, whose
// type parameters are `params`, when they all have a constraint. The body is
// checked by forks of the checker, as workers of the parallel check with no
// range of their own: all they learn stays in their private caches, and only
// their errors come back. The checks against the constraints report what a
// member or an operator of a type parameter does wrong
// (checker_generic_constraints.v): a statement with one of those errors gets
// no other. With a type parameter without a constraint, only the uses of what
// is private to another module are reported.
fn (mut tc TypeChecker) check_generic_fn_body(node flat.Node, fn_idx int, params map[u32]bool) {
	if params.len == 0 {
		return
	}
	// Direct checker clients can bypass check_semantics_opt. Warm the parent
	// before making body forks, whose private scan results do not flow back.
	tc.comptime_methods_loop_exists()
	constraints := tc.generic_constraints_of(node)
	for name, _ in params {
		if name !in constraints {
			// As the check of its instances, for the program's own functions: a
			// library function that the program reaches costs it no check here.
			if tc.diagnostic_files.len == 0 || tc.cur_file in tc.diagnostic_files {
				tc.check_generic_fn_body_visibility(node, fn_idx, params)
			}
			return
		}
	}
	// Fixture mode defers constrained-body diagnostics, but module privacy also applies there.
	if !tc.check_generic_bodies {
		return
	}
	// With its type parameters open, the checker says of a statement that does
	// not depend on them what it says in every instance.
	open := tc.check_generic_fn_body_as(node, fn_idx, map[u32]u32{})
	dependent := tc.type_param_dependent_names(node, params)
	mut statements := map[int]bool{}
	for notice in open.notices {
		if !tc.diagnostic_depends_on_type_params(notice.node, fn_idx, dependent, params, mut
			statements)
		{
			tc.notices << notice
		}
	}
	texts := tc.type_param_instance_texts(node, params, constraints) or {
		// A constraint that gives no type to check the body with: its
		// statements that do not depend on the type parameters are what can be
		// told.
		for open_error in open.errors {
			if !tc.diagnostic_depends_on_type_params(open_error.node, fn_idx, dependent,
				params, mut statements)
			{
				tc.errors << open_error
			}
		}
		return
	}
	// Opt-in diagnostics for constrained branches whose expected witness is absent.
	// This changes neither the checked instances nor the errors returned to callers.
	trace_name := os.getenv('V3_GENERIC_BODY_TRACE')
	trace_body := trace_name != '' && (trace_name == '1' || node.value.contains(trace_name))
	if trace_body {
		classes := tc.type_param_branch_classes(node, texts, constraints)
		for name, options in texts {
			mut group_texts := []string{}
			for group in classes[name] {
				group_texts << group.map(flat.source_type_name(it)).join('|')
			}
			name_text := flat.source_type_name(name)
			option_texts := options.map(flat.source_type_name(it))
			condition_texts := tc.comptime_conditions_on(node, name, texts.keys())
			eprintln('generic-body ${node.value} ${name_text}')
			eprintln('  options: ${option_texts}; groups: ${group_texts}')
			eprintln('  conditions: ${condition_texts}')
		}
	}
	reported := tc.statements_with_errors(fn_idx)
	mut independent := map[string]bool{}
	for err in open.errors {
		independent[type_error_key(err)] = true
	}
	// The first error at each place, and the types that each type parameter had
	// in every check that found it there.
	mut at_position := map[string]int{}
	mut found := []GenericBodyError{}
	combinations := tc.generic_body_combinations(node, texts, constraints)
	if trace_body {
		eprintln('generic-body ${node.value}: ${combinations.len} selected combinations')
	}
	for combination in combinations {
		instance := tc.check_generic_fn_body_as(node, fn_idx, closed_type_param_texts(combination))
		if trace_body {
			mut chosen := []string{}
			mut all_float := true
			for name in texts.keys() {
				actual := flat.source_type_name(combination[name])
				chosen << '${flat.source_type_name(name)}=${actual}'
				if actual !in ['f32', 'f64'] {
					all_float = false
				}
			}
			if all_float {
				eprintln('generic-body ${node.value}: ${chosen.join(', ')} errors=${instance.errors.len}')
				for err in instance.errors {
					eprintln('generic-body diagnostic: ${err.msg}')
				}
			}
		}
		for err in instance.errors {
			statement := tc.enclosing_body_statement(err.node, fn_idx) or { continue }
			if reported[int(statement)] {
				continue
			}
			position := '${err.pos.id}:${err.pos.offset}:${err.pos.end}'
			if i := at_position[position] {
				if found[i].err.msg == err.msg {
					found[i].add_types(combination)
				}
				continue
			}
			at_position[position] = found.len
			mut first := GenericBodyError{
				err: err
			}
			first.add_types(combination)
			found << first
		}
	}
	for f in found {
		if type_error_key(f.err) in independent {
			tc.errors << f.err
			continue
		}
		msg := fold_type_param_expansions(f.err.msg, constraints)
		reason := type_param_occurrence_reason(f.types, texts, constraints)
		tc.errors << TypeError{
			...f.err
			msg: if reason == '' { msg } else { '${msg}: ${reason}' }
		}
	}
}

// check_generic_fn_body_visibility checks the body of the generic function
// `node`, which has a type parameter without a constraint, for what it uses of
// another module that is private there: a field, a method, a function, a
// constant or a type. Whether a name is private does not depend on the type
// parameters, so the body is checked once with them open, as the body of any
// other function of its module, and only those errors are reported: `s.priv = 1`
// for `s lib.S` is as wrong in `fn f[T](mut s lib.S, x T)` as in a function
// without type parameters. A member reached through a type parameter has no
// type in that check, and is left to the instances with the rest of the body.
// An undeclared name is wrong in every instance too, so the check also reports
// an unknown identifier of a statement that does not depend on the type
// parameters: `arr` in `new_len := arr.len * n` is undefined whether `T` is
// `int` or `string`.
// Return arity is fixed by the declaration too. Concrete return types can be
// checked here when the returned expression does not depend on a type parameter.
// As in check_concrete_instance_members, calls and locals with unresolved
// initializers can have provisional types. Defer them so the original method
// or initializer diagnostic is preserved.
fn (mut tc TypeChecker) check_generic_fn_body_visibility(node flat.Node, fn_idx int, params map[u32]bool) {
	open := tc.check_generic_fn_body_as(node, fn_idx, map[u32]u32{})
	dependent := tc.type_param_dependent_names(node, params)
	mut statements := map[int]bool{}
	for err in open.errors {
		if err.kind == .return_mismatch && tc.generic_return_in_comptime_scope(err.node, fn_idx) {
			continue
		}
		if is_visibility_error(err.msg)
			|| is_generic_return_arity_error(err)
			|| is_generic_fixed_array_bound_error(err)
			|| (err.kind == .unknown_type && tc.valid_node_id(err.node)
				&& tc.a.node(err.node).kind == .comptime_if
				&& comptime_cond_has_type_test(tc.a.node(err.node).value))
			|| (is_concrete_return_error(err) && !type_id_names_any(node.typ, params)
				&& tc.operand_is_plain(err.node)
				&& !tc.value_is_type_tested(err.node, fn_idx)
				&& tc.locals_have_plain_initializers(err.node, fn_idx, 0)
				&& !tc.diagnostic_depends_on_type_params(err.node, fn_idx, dependent, params, mut
					statements))
			|| (err.kind == .unknown_ident
				&& (tc.is_comptime_selector_operand(err.node)
					|| tc.is_generic_return_operand(err.node, fn_idx, dependent)
					|| !tc.diagnostic_depends_on_type_params(err.node, fn_idx, dependent, params, mut
						statements))) {
			tc.errors << err
		}
	}
}

// In return a + missing, the type of a cannot supply a declaration for missing.
// Follow only arithmetic and parentheses so implicit callback scopes stay deferred.
fn (tc &TypeChecker) is_generic_return_operand(id flat.NodeId, fn_idx int, dependent map[string]bool) bool {
	node := tc.checked_node(id) or { return false }
	if node.kind != .ident || node.value in dependent {
		return false
	}
	mut parent_id := tc.direct_parent_id(id)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .return_stmt {
			return !tc.generic_return_in_comptime_scope(parent_id, fn_idx)
		}
		if parent.kind != .paren && !(parent.kind == .infix && parent.op in [.plus, .minus, .mul,
			.div, .mod]) {
			return false
		}
		parent_id = tc.direct_parent_id(parent_id)
	}
	return false
}

// The receiver may depend on T, but a bare name in obj.$(name) must resolve independently.
fn (tc &TypeChecker) is_comptime_selector_operand(id flat.NodeId) bool {
	node := tc.checked_node(id) or { return false }
	if node.kind != .ident {
		return false
	}
	parent := tc.checked_node(tc.direct_parent_id(id)) or { return false }
	return parent.kind == .selector && parent.value == '\$' && parent.children_count == 2
		&& tc.a.child(parent, 1) == id
}

// A return inside a reflected loop or conditional may never be selected.
// Leave those statements to the specialized body.
fn (tc &TypeChecker) generic_return_in_comptime_scope(id flat.NodeId, fn_idx int) bool {
	mut current := id
	for _ in 0 .. 4096 {
		if int(current) == fn_idx {
			return false
		}
		node := tc.checked_node(current) or { return true }
		if node.kind in [.comptime_for, .comptime_if] {
			return true
		}
		current = tc.direct_parent_id(current)
	}
	return true
}

fn is_generic_return_arity_error(err TypeError) bool {
	if err.kind != .return_mismatch {
		return false
	}
	return err.msg == 'unexpected argument, current function does not return anything'
		|| (err.msg.starts_with('expected ')
			&& (err.msg.ends_with(' argument') || err.msg.ends_with(' arguments')
				|| err.msg.contains(' argument, but got ') || err.msg.contains(' arguments, but got ')))
}

fn is_generic_fixed_array_bound_error(err TypeError) bool {
	if err.kind != .assignment_mismatch {
		return false
	}
	return err.msg.starts_with('fixed size cannot be zero or negative')
		|| err.msg.starts_with('non-constant array bound `')
		|| err.msg == 'only integer types are allowed'
		|| err.msg == 'fixed array size cannot use non-constant value'
		|| err.msg == 'only \$d() is supported as fixed array size quantifier at compile time'
		|| err.msg.ends_with('has to be casted to integer to be used as size')
}

// is_visibility_error reports whether `msg` says that a module uses what is
// private to another one: a field, a method, a function, a constant, a global
// or a type.
fn is_visibility_error(msg string) bool {
	return msg.ends_with('` is not public') || msg.ends_with('` is private')
		|| msg.starts_with('cannot access private field `')
		|| msg.contains('` was declared as private to module `')
		|| msg.starts_with('cannot stringify private type `')
		|| msg.starts_with('cannot dump private type `')
		|| msg.contains('` cannot implement private interface `')
}

// GenericBodyError is an error that the checks of a generic body found at one
// place, with the types that each type parameter had in the checks that found
// it there with the same words.
struct GenericBodyError {
	err TypeError
mut:
	types map[u32][]u32
}

// add_types notes the types of `combination`, a check that found the error.
fn (mut e GenericBodyError) add_types(combination map[u32]u32) {
	for name, id in combination {
		mut taken := (e.types[name] or { []u32{} }).clone()
		if id !in taken {
			taken << id
			e.types[name] = taken
		}
	}
}

// GenericBodyDiagnostics are what a check of a generic body reports.
struct GenericBodyDiagnostics {
	errors  []TypeError
	notices []TypeError
}

// check_generic_fn_body_as checks the body of the generic function `node` in a
// fork of the checker, with each type parameter that `texts` names as the type
// written there, or with its type parameters open when it names none.
fn (mut tc TypeChecker) check_generic_fn_body_as(node flat.Node, fn_idx int, texts map[u32]u32) GenericBodyDiagnostics {
	w := tc.checked_generic_fn_body(node, fn_idx, texts, false)
	$if ownership ? {
		// Transform lowers clones of the template from the source nodes. The
		// fork's per-node decisions do not flow back with its diagnostics, so
		// keep them with the checker that owns the template. Only the open
		// check is merged: with the type parameters unresolved, a decision it
		// records that does not depend on them is exact, while a witness
		// check's decision may hold for that type alone.
		if texts.len == 0 {
			tc.ownership_merge_generated_index_moves(w)
		}
	}
	return GenericBodyDiagnostics{
		errors:  w.errors
		notices: w.notices
	}
}

// checked_generic_fn_body returns the fork of the checker that checked the body
// of the generic function `node` (see check_generic_fn_body_as); with
// `keep_placeholders`, it keeps the types that are a type parameter itself too
// (see placeholder_types).
fn (tc &TypeChecker) checked_generic_fn_body(node flat.Node, fn_idx int, texts map[u32]u32, keep_placeholders bool) &TypeChecker {
	// This checker waits for the fork, which reports only diagnostics and
	// types: it reads the ownership summaries in place, copying one only
	// before it records a fact there.
	mut w := tc.fork_for_parallel_check_sharing_summaries()
	w.keep_placeholder_types = keep_placeholders
	w.fn_context.node_id = fn_idx
	w.fn_context.concrete_generic_receiver_specialization =
		tc.fn_context.concrete_generic_receiver_specialization
	w.cur_fn_node_id = fn_idx
	if texts.len > 0 {
		// A function without type parameters, whose types name the ones given.
		w.type_param_texts = texts.clone()
		w.type_cache.parse_enabled = false
		w.fn_context.generic_params = []u32{}
		return_type := if !flat.source_type_shape(node.typ).has(.option_type) {
			flat.source_type_syntax(node.typ).question_trimmed()
		} else {
			node.typ
		}
		w.cur_fn_ret_type = w.parse_type(return_type)
		w.fn_context.return_type = w.cur_fn_ret_type
	} else {
		w.fn_context.generic_params = tc.fn_context.generic_params.clone()
		w.fn_context.return_type = tc.fn_context.return_type
		w.cur_fn_ret_type = tc.cur_fn_ret_type
	}
	w.prepare_local_decl_rhs_index(flat.NodeId(fn_idx))
	$if ownership ? {
		w.ownership_begin_fn(node)
	}
	w.push_scope()
	for param_id in tc.a.children_of(&node) {
		w.insert_fn_param_binding(param_id, tc.a.node(param_id))
	}
	w.insert_implicit_veb_ctx(node)
	w.check_fn_body(node)
	w.pop_scope()
	$if ownership ? {
		w.ownership_end_fn()
	}
	return w
}

// parse_type_as_instance parses `typ` in a fork that checks a generic body with
// its type parameters as types that their constraints admit (see
// check_generic_fn_body_as): each of them is its type there, and no parse comes
// from the cache or goes to it, which holds the types of other functions.
fn (tc &TypeChecker) parse_type_as_instance(typ_id u32) Type {
	mut names := []u32{cap: tc.type_param_texts.len}
	mut args := []u32{cap: tc.type_param_texts.len}
	mut name_set := map[u32]bool{}
	for name, text_id in tc.type_param_texts {
		if tc.type_params_expanding[name] {
			continue
		}
		names << name
		args << text_id
		name_set[name] = true
	}
	if names.len == 0 || !type_id_names_any(typ_id, name_set) {
		_, result := tc.intern_type(tc.parse_type_uncached(typ_id))
		return *result
	}
	// A type parameter that the texts put in still name, `T` of
	// `[T Comparable[T]]` (see closed_type_param_texts), is open inside them: `T`
	// is `Comparable[T]`, not `Comparable[Comparable[...]]`. Only this fork
	// parses with these texts, on one thread.
	mut fork := unsafe { tc }
	mut expanding := []u32{}
	for name, _ in tc.type_param_texts {
		mut one := map[u32]bool{}
		one[name] = true
		if !tc.type_params_expanding[name] && args.any(type_id_names_any(it, one)) {
			fork.type_params_expanding[name] = true
			expanding << name
		}
	}
	_, result := tc.intern_type(tc.parse_type_uncached(subst_generic_text(typ_id, args, names)))
	for name in expanding {
		fork.type_params_expanding.delete(name)
	}
	return *result
}

// instance_type_text is the type that `text` stands for in a `$if` of a generic
// body checked with types for its type parameters (see check_generic_fn_body_as):
// the type of a type parameter, and the type of a value that the `$if` tests,
// `x` in `$if x is f64`, a parameter declared with a type parameter or a local.
// Anything else is `text`.
fn (tc &TypeChecker) instance_type_text(text_id u32) u32 {
	if tc.type_param_texts.len == 0 { return text_id }
	if instance_id := tc.type_param_texts[text_id] { return instance_id }
	text := flat.source_type_name(text_id)
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if tc.valid_node_id(fn_id) {
		if param := tc.fn_param_type_param(tc.a.node(fn_id), text, tc.type_param_texts.keys()) {
			return tc.type_param_texts[param] or { text_id }
		}
	}
	if typ := tc.cur_scope.lookup_id(flat.source_type_id(text)) {
		if typ !is Unknown { return typ.source_type_id() }
	}
	return text_id
}

// ComptimeInTerm is a term `x in [int, $float]` or `T !in [f64]` of a `$if`.
struct ComptimeInTerm {
	left    string
	negated bool
	items   []string
}

// comptime_in_term reads the term `cond` of a `$if` as an `in` or a `!in` of a
// name, or none: the parser writes the list right after `in`, `T in[int]`.
fn comptime_in_term(cond string) ?ComptimeInTerm {
	if cond.len == 0 {
		return none
	}
	end := comptime_condition_name_end(cond, 0)
	if end == 0 {
		return none
	}
	mut rest := cond[end..].trim_space()
	negated := rest.starts_with('!in')
	if negated {
		rest = rest[3..]
	} else if rest.starts_with('in') {
		rest = rest[2..]
	} else {
		return none
	}
	if rest.len == 0 || rest[0] !in [` `, `\t`, `[`] {
		return none
	}
	rest = rest.trim_space()
	if !rest.starts_with('[') || !rest.ends_with(']') {
		return none
	}
	return ComptimeInTerm{
		left:    cond[..end]
		negated: negated
		items:   split_params(rest[1..rest.len - 1]).map(it.trim_space())
	}
}

// instance_comptime_in_value decides the term `term` of a `$if` in a generic
// body checked with types for its type parameters (see check_generic_fn_body_as)
// as `is` decides one: whether the type of its name is one of its list. None
// when a type of the list cannot be told apart.
fn (tc &TypeChecker) instance_comptime_in_value(term ComptimeInTerm) ?bool {
	mut matched := false
	for item in term.items {
		if tc.comptime_type_matches(flat.source_type_id(term.left), flat.source_type_id(item))? {
			matched = true
			break
		}
	}
	return if term.negated { !matched } else { matched }
}

// type_param_instance_texts gives each type parameter of `params` the texts of
// the types its constraint admits for a check of the body of `node`: the types
// of the set; or the interface, which stands for any type that implements it,
// and each type that implements it that a `$if` of the body tests the type
// parameter against, `$if x is User`, whose branch the interface does not take.
// A type may name a type parameter, its own, `[T Comparable[T]]`, or another,
// `[C Container[T], T Named]` (see closed_type_param_texts).
fn (tc &TypeChecker) type_param_instance_texts(node flat.Node, params map[u32]bool, constraints map[u32]GenericConstraint) ?map[u32][]u32 {
	mut names := []u32{}
	for name, _ in params {
		names << name
	}
	mut texts := map[u32][]u32{}
	for name, _ in params {
		constraint := constraints[name] or { return none }
		mut options := []u32{}
		if constraint.is_interface {
			options << constraint.iface.source_type_id()
			for tested in tc.comptime_tested_types(node, name, names) {
				if tested !in options
					&& tc.generic_constraint_accepts(constraint, tc.parse_type(tested)) {
					options << tested
				}
			}
		} else {
			for typ in constraint.types {
				options << typ.source_type_id()
			}
		}
		if options.len == 0 || options.any(it == 0) {
			return none
		}
		texts[name] = options
	}
	return texts
}

// comptime_tested_types returns the types that a `$if` of the body of the
// generic function `node` tests its type parameter `param` against: itself,
// `$if T is User`, or through a parameter declared with it, `$if x is User`,
// `$if x in [User, Admin]`, or through a local whose value comes from any type
// parameter, `y := x` and `$if y is User`; `!is` and `!in` too, whose `$else`
// is those types. `names` are the type parameters of `node`.
fn (tc &TypeChecker) comptime_tested_types(node flat.Node, param_id u32, names []u32) []u32 {
	mut found := []u32{}
	// The conditions are source text, with each tested value written as its
	// type parameter.
	param := flat.source_type_name(param_id)
	for cond in tc.comptime_conditions_on(node, param_id, names) {
		for alternative in cond.split('||') {
			for part in alternative.split('&&') {
				mut term := part.trim_space()
				for term.starts_with('(') && term.ends_with(')') {
					term = term[1..term.len - 1].trim_space()
				}
				if in_term := comptime_in_term(term) {
					if in_term.left == param {
						for item in in_term.items {
							if item.starts_with('$') {
								continue
							}
							item_id := flat.source_type_id(item)
							if item_id !in found {
								found << item_id
							}
						}
					}
					continue
				}
				for op in [' !is ', ' is '] {
					idx := term.index(op) or { continue }
					left := term[..idx].trim_space()
					right := term[idx + op.len..].trim_space()
					if left == param && right.len > 0 && !right.starts_with('$') {
						right_id := flat.source_type_id(right)
						if right_id !in found {
							found << right_id
						}
					}
					break
				}
			}
		}
	}
	return found
}

// comptime_conditions_on returns the conditions of the `$if`s of the body of
// the generic function `node`, each value that they test written as its type
// parameter, `$if x is User` as `$if T is User`: the one of `names`, the type
// parameters of `node`, that a parameter is declared with, and `param` for a
// local whose value comes from any of them, `y := x`.
fn (tc &TypeChecker) comptime_conditions_on(node flat.Node, param u32, names []u32) []string {
	mut name_set := map[u32]bool{}
	for name in names {
		name_set[name] = true
	}
	// The locals whose values come from the type parameters, `y := x`.
	dependent := tc.type_param_dependent_names(node, name_set)
	mut conditions := []string{}
	mut stack := tc.a.children_of(&node).clone()
	for stack.len > 0 {
		id := stack.pop()
		current := tc.checked_node(id) or { continue }
		if current.kind == .comptime_if {
			mut tested := tc.comptime_tested_params(current.value, node, names, false)
			for tested_name in comptime_condition_tested_names(current.value) {
				if tested_name !in tested && !generic_param_ids_contain_name(names, tested_name)
					&& tested_name in dependent {
					tested[tested_name] = param
				}
			}
			conditions << comptime_condition_on_type_params(current.value, tested)
		}
		stack << tc.a.children_of(current)
	}
	return conditions
}

// comptime_condition_terms returns the terms of the condition `cond` of `$if`
// that test `name`, `T is f64`, `T !is $float` or `T in [f32, f64]`, however
// the condition joins them.
fn comptime_condition_terms(cond string, name string) []string {
	mut terms := []string{}
	mut i := 0
	for i < cond.len {
		end := comptime_condition_name_end(cond, i)
		if end == i {
			i++
			continue
		}
		if cond[i..end] != name || !comptime_test_at(cond, end) {
			i = end
			continue
		}
		// What it is tested against ends at the `)`, `&&` or `||` that closes the
		// term: a list and a type argument have brackets of their own.
		mut j := end
		mut depth := 0
		for j < cond.len {
			c := cond[j]
			if c in [`[`, `(`] {
				depth++
			} else if c in [`]`, `)`] {
				if depth == 0 {
					break
				}
				depth--
			} else if depth == 0 && j + 1 < cond.len && c in [`&`, `|`] && cond[j + 1] == c {
				break
			}
			j++
		}
		terms << cond[i..j].trim_space()
		i = j
	}
	return terms
}

// type_param_branch_classes gives each type parameter of `texts` its types in
// groups, one for each way that the `$if`s of the body of `node` can go with
// it: the terms of their conditions on it, `T is f64`, `x in [f32, f64]` or
// `T !is $float`, split its types into groups that no term tells apart. A group
// for each type parameter takes a way through every `$if`, its `$else` too.
fn (tc &TypeChecker) type_param_branch_classes(node flat.Node, texts map[u32][]u32, constraints map[u32]GenericConstraint) map[u32][][]u32 {
	names := texts.keys()
	mut classes := map[u32][][]u32{}
	for name, options in texts {
		constraint := constraints[name] or {
			classes[name] = [options.clone()]
			continue
		}
		option_names := options.map(tc.parse_type(it).source_type_id())
		// The terms that each type meets, a mark for each term.
		mut marks := []string{len: options.len}
		// The conditions are source text that spells the type parameter.
		name_text := flat.source_type_name(name)
		for cond in tc.comptime_conditions_on(node, name, names) {
			for term in comptime_condition_terms(cond, name_text) {
				met := tc.constraint_condition_term_types(term, name_text, constraint) or {
					continue
				}
				for i, option_name in option_names {
					mut matches := false
					for candidate in met {
						if candidate.source_type_id() == option_name {
							matches = true
							break
						}
					}
					marks[i] += if matches { '1' } else { '0' }
				}
			}
		}
		mut group_of := map[string]int{}
		mut groups := [][]u32{}
		for i, option in options {
			if at := group_of[marks[i]] {
				groups[at] << option
			} else {
				group_of[marks[i]] = groups.len
				groups << [option]
			}
		}
		classes[name] = groups
	}
	return classes
}

// generic_body_instance_budget is how many checks of a generic body with types
// for its type parameters check_generic_fn_body makes before it stops checking
// every combination of their types (see generic_body_combinations): each check
// costs what a check of a function with that body does.
const generic_body_instance_budget = 256

// generic_body_branch_budget is how many more checks the ways that the `$if`s of
// a generic body can go take, together, when not every combination is checked
// (see type_param_way_combinations).
const generic_body_branch_budget = 4 * generic_body_instance_budget

// generic_body_combinations gives the combinations of the types of `texts` to
// check the body of `node` with: those of type_param_combinations and, when
// they are not all of them, those of each way that the `$if`s of the body can
// go (see type_param_way_combinations). A branch that `$if`s on three type
// parameters lead to needs three types at once, which the combinations of every
// two of them may not give; and in it, the other type parameters need their
// types as well.
fn (tc &TypeChecker) generic_body_combinations(node flat.Node, texts map[u32][]u32, constraints map[u32]GenericConstraint) []map[u32]u32 {
	mut combinations := type_param_combinations(texts, generic_body_instance_budget)
	mut count := 1
	for _, options in texts {
		count *= options.len
		if count > combinations.len {
			break
		}
	}
	if count <= combinations.len {
		return combinations
	}
	names := texts.keys()
	mut seen := map[u64][]int{}
	for i, combination in combinations {
		seen[type_param_combination_key(names, combination)] << i
	}
	classes := tc.type_param_branch_classes(node, texts, constraints)
	for combination in type_param_way_combinations(names, classes, generic_body_instance_budget,
		generic_body_branch_budget) {
		key := type_param_combination_key(names, combination)
		if !type_param_combination_seen(names, combination, combinations, seen[key]) {
			seen[key] << combinations.len
			combinations << combination
		}
	}
	return combinations
}

// type_param_combination_key hashes the spelling IDs of `combination` in the
// order of `names`. Bucket lookup still verifies every ID before deduplicating.
fn type_param_combination_key(names []u32, combination map[u32]u32) u64 {
	mut key := u64(14_695_981_039_346_656_037) ^ u64(names.len)
	for name in names {
		key = (key ^ u64(combination[name])) * u64(1_099_511_628_211)
	}
	return key
}

// type_param_combination_seen checks the full ordered spelling IDs in a hash
// bucket. Indices reference combinations already retained by the caller.
fn type_param_combination_seen(names []u32, combination map[u32]u32, combinations []map[u32]u32, candidates []int) bool {
	for index in candidates {
		previous := combinations[index]
		mut matches := true
		for name in names {
			if combination[name] != previous[name] {
				matches = false
				break
			}
		}
		if matches {
			return true
		}
	}
	return false
}

// type_param_way_combinations gives the combinations of the types of each way
// that the `$if`s can go, a group of `classes` for each type parameter of
// `names`: those of type_param_combinations over the groups of each way, while
// they come to at most `branch_budget` all together; else each type of each
// group one at a time, in each way. Past `budget` ways, the first type of each
// group stands for it, which takes every way but checks no other type.
fn type_param_way_combinations(names []u32, classes map[u32][][]u32, budget int, branch_budget int) []map[u32]u32 {
	mut sizes := []int{cap: names.len}
	mut ways := 1
	for name in names {
		sizes << classes[name].len
		if ways <= budget {
			ways *= classes[name].len
		}
	}
	if ways > budget {
		mut firsts := map[u32][]u32{}
		for name in names {
			first := classes[name].map(it[0])
			firsts[name] = first
		}
		return type_param_combinations(firsts, budget)
	}
	mut way_texts := []map[u32][]u32{}
	for way in all_index_rows(sizes) {
		mut texts := map[u32][]u32{}
		for i, name in names {
			texts[name] = classes[name][way[i]]
		}
		way_texts << texts
	}
	mut combinations := []map[u32]u32{}
	for texts in way_texts {
		combinations << type_param_combinations(texts, budget)
		if combinations.len > branch_budget {
			break
		}
	}
	if combinations.len <= branch_budget {
		return combinations
	}
	combinations = []map[u32]u32{}
	for texts in way_texts {
		way_sizes := names.map(texts[it].len)
		combinations << index_rows_combinations(names, texts, one_at_a_time_index_rows(way_sizes))
	}
	return combinations
}

// type_param_combinations gives each type parameter of `texts` one of its
// types, in every combination while they are at most `budget`; past it, in
// combinations where every two type parameters meet with every two of their
// types (see pairwise_index_rows), what an operation between two of them
// needs; and when even those are past it, one type parameter at a time through
// all of its types while the others keep their first.
fn type_param_combinations(texts map[u32][]u32, budget int) []map[u32]u32 {
	mut names := []u32{cap: texts.len}
	mut sizes := []int{cap: texts.len}
	mut count := 1
	for name, options in texts {
		names << name
		sizes << options.len
		if count <= budget {
			count *= options.len
		}
	}
	mut rows := [][]int{}
	if count <= budget || names.len < 2 {
		rows = all_index_rows(sizes)
	} else {
		rows = pairwise_index_rows(sizes)
		if rows.len > budget {
			rows = one_at_a_time_index_rows(sizes)
		}
	}
	return index_rows_combinations(names, texts, rows)
}

// index_rows_combinations turns each row of `rows`, an index into the types of
// each type parameter of `names` in `texts`, into a combination.
fn index_rows_combinations(names []u32, texts map[u32][]u32, rows [][]int) []map[u32]u32 {
	mut combinations := []map[u32]u32{cap: rows.len}
	for row in rows {
		mut combination := map[u32]u32{}
		for i, name in names {
			combination[name] = texts[name][row[i]]
		}
		combinations << combination
	}
	return combinations
}

// all_index_rows returns every row of indexes into lists of `sizes` values, the
// first list the slowest to change.
fn all_index_rows(sizes []int) [][]int {
	mut rows := [][]int{}
	mut row := []int{len: sizes.len}
	mut done := false
	for !done {
		rows << row.clone()
		done = true
		for i := sizes.len - 1; i >= 0; i-- {
			row[i]++
			if row[i] < sizes[i] {
				done = false
				break
			}
			row[i] = 0
		}
	}
	return rows
}

// pairwise_index_rows returns rows of indexes into two or more lists of `sizes`
// values where every two lists meet with every two of their values, in far
// fewer rows than all of them: the rows of all the pairs of the first two
// lists, to which each next list adds, row by row, the value that meets the
// most values of the others that it has yet to meet, and then rows for what it
// still has to meet (the IPO strategy of combinatorial testing).
fn pairwise_index_rows(sizes []int) [][]int {
	mut rows := [][]int{}
	for a in 0 .. sizes[0] {
		for b in 0 .. sizes[1] {
			rows << [a, b]
		}
	}
	for i in 2 .. sizes.len {
		// unmet[j][a * sizes[i] + b]: value `a` of list `j` has yet to meet
		// value `b` of list `i`.
		mut unmet := [][]bool{}
		for j in 0 .. i {
			unmet << []bool{len: sizes[j] * sizes[i], init: true}
		}
		for mut row in rows {
			mut best := 0
			mut best_count := -1
			for b in 0 .. sizes[i] {
				mut count := 0
				for j in 0 .. i {
					if unmet[j][row[j] * sizes[i] + b] {
						count++
					}
				}
				if count > best_count {
					best = b
					best_count = count
				}
			}
			row << best
			for j in 0 .. i {
				unmet[j][row[j] * sizes[i] + best] = false
			}
		}
		// A new row leaves each list open, -1, until a pair takes it.
		first_new := rows.len
		for j in 0 .. i {
			for a in 0 .. sizes[j] {
				for b in 0 .. sizes[i] {
					if !unmet[j][a * sizes[i] + b] {
						continue
					}
					mut placed := false
					for r in first_new .. rows.len {
						if rows[r][i] == b && rows[r][j] == -1 {
							rows[r][j] = a
							placed = true
							break
						}
					}
					if !placed {
						mut row := []int{len: i + 1, init: -1}
						row[j] = a
						row[i] = b
						rows << row
					}
					unmet[j][a * sizes[i] + b] = false
				}
			}
		}
		for r in first_new .. rows.len {
			for j in 0 .. i {
				if rows[r][j] == -1 {
					rows[r][j] = 0
				}
			}
		}
	}
	return rows
}

// one_at_a_time_index_rows returns the row of the first value of every list of
// `sizes` values, and a row for each other value of each list, where the others
// keep their first.
fn one_at_a_time_index_rows(sizes []int) [][]int {
	mut rows := [[]int{len: sizes.len}]
	for i, size in sizes {
		for value in 1 .. size {
			mut row := []int{len: sizes.len}
			row[i] = value
			rows << row
		}
	}
	return rows
}

// closed_type_param_texts gives each type parameter of `combination` its type
// with the types of the other type parameters put into it: `C` of
// `[C Container[T], T Named]` is `Container[Named]`. A type parameter that its
// own type reaches again, `T` of `[T Comparable[T]]`, stays in it, open (see
// parse_type_as_instance).
fn closed_type_param_texts(combination map[u32]u32) map[u32]u32 {
	mut closed := map[u32]u32{}
	for name, text in combination {
		mut path := map[u32]bool{}
		path[name] = true
		closed[name] = close_type_param_text(text, combination, mut path)
	}
	return closed
}

// close_type_param_text puts into `text` the types of the type parameters of
// `combination` that it names, but those on `path`, the ones being put in.
fn close_type_param_text(text_id u32, combination map[u32]u32, mut path map[u32]bool) u32 {
	mut names := []u32{}
	mut args := []u32{}
	for name, other in combination {
		mut one := map[u32]bool{}
		one[name] = true
		if name in path || !type_id_names_any(text_id, one) { continue }
		path[name] = true
		names << name
		args << close_type_param_text(other, combination, mut path)
		path.delete(name)
	}
	if names.len == 0 { return text_id }
	return subst_generic_text(text_id, args, names)
}

// type_param_occurrence_reason says why an error that the checks found, with
// the types `types` for each type parameter, is an error of the generic
// function: what the type parameters that decide it were. One that had every
// type of `texts`, more than one, does not decide it, and is left out; one that
// has only its interface is any type that implements it.
fn type_param_occurrence_reason(types map[u32][]u32, texts map[u32][]u32, constraints map[u32]GenericConstraint) string {
	mut parts := []string{}
	for name_id, options in texts {
		taken := types[name_id] or { continue }
		constraint := constraints[name_id] or { continue }
		name := flat.source_type_name(name_id)
		if options.len > 1 && taken.len >= options.len {
			continue
		}
		if constraint.is_interface {
			implementers := taken.filter(it != constraint.iface.source_type_id())
			if implementers.len == 0 || implementers.len < taken.len {
				parts << '`${name}` is any type that implements `${constraint.name_text()}`'
			} else {
				verb := if implementers.len == 1 { 'implements' } else { 'implement' }
				parts << 'when `${name}` is ${type_names_text(implementers, 'or')}, which ${verb} `${constraint.name_text()}`'
			}
			continue
		}
		// The shorter side: the types it had, or the ones it did not.
		missing := options.filter(it !in taken)
		what := if missing.len > 0 && missing.len < taken.len {
			if missing.len == 1 {
				'not `${flat.source_type_name(flat.source_type_syntax(missing[0]).unqualified())}`'
			} else {
				'none of ${type_names_text(missing, 'and')}'
			}
		} else {
			type_names_text(taken, 'or')
		}
		parts << 'when `${name}` is ${what}, in its constraint `${constraint.name_text()}`'
	}
	return parts.join(', and ')
}

// type_names_text writes `names`, types, as a list joined with `word` before
// the last one, `f32` or `f64`: past three, the first three and how many more.
fn type_names_text(names []u32, word string) string {
	mut shown := []string{}
	for name in names#[..3] {
		shown << '`${flat.source_type_name(flat.source_type_syntax(name).unqualified())}`'
	}
	if names.len > 3 {
		return '${shown.join(', ')} ${word} ${names.len - 3} more'
	}
	if shown.len == 1 {
		return shown[0]
	}
	return '${shown#[..-1].join(', ')} ${word} ${shown.last()}'
}

// fold_type_param_expansions writes, in the message `msg`, a type in backticks
// that nests the constraints of type parameters that name each other,
// `Wrapper[Container[Wrapper[C]]]` of `[C Container[T], T Wrapper[C]]`, as the
// type parameter that it unfolds, `T`. A type that nests none, `Comparable[T]`,
// stays.
fn fold_type_param_expansions(msg string, constraints map[u32]GenericConstraint) string {
	mut names := map[u32]bool{}
	for name, _ in constraints {
		names[name] = true
	}
	mut folds := map[string]string{}
	for name, constraint in constraints {
		if type_id_names_any(constraint.name, names) {
			folds[constraint.name_text()] = flat.source_type_name(name)
		}
	}
	if folds.len == 0 || !msg.contains('`') {
		return msg
	}
	parts := msg.split('`')
	mut out := []string{cap: parts.len}
	for i, part in parts {
		if i % 2 == 0 {
			out << part
			continue
		}
		mut text := part
		mut steps := 0
		for _ in 0 .. 32 {
			mut changed := false
			for from, to in folds {
				if text.contains(from) {
					text = text.replace(from, to)
					steps++
					changed = true
				}
			}
			if !changed {
				break
			}
		}
		out << if steps > 1 && generic_param_set_has_name(names, text) { text } else { part }
	}
	return out.join('`')
}

// type_error_key tells two errors apart by what they say and where.
fn type_error_key(err TypeError) string {
	return '${err.pos.id}:${err.pos.offset}:${err.pos.end}:${err.msg}'
}

// statements_with_errors returns the statements of the body of the function at
// `fn_idx` that an error was already reported in.
fn (tc &TypeChecker) statements_with_errors(fn_idx int) map[int]bool {
	first := tc.first_node_below(flat.NodeId(fn_idx))
	mut statements := map[int]bool{}
	for err in tc.errors {
		if int(err.node) < first || int(err.node) > fn_idx {
			continue
		}
		statement := tc.enclosing_body_statement(err.node, fn_idx) or { continue }
		statements[int(statement)] = true
	}
	return statements
}

// first_node_below returns the lowest id among `id` and the nodes below it: in
// the flat tree a node comes after the nodes below it.
fn (tc &TypeChecker) first_node_below(id flat.NodeId) int {
	mut first := int(id)
	mut stack := [id]
	for stack.len > 0 {
		current := stack.pop()
		if !tc.valid_node_id(current) {
			continue
		}
		if int(current) < first {
			first = int(current)
		}
		stack << tc.a.children_of(tc.a.node(current))
	}
	return first
}

// type_param_dependent_names returns the names whose values depend on the type
// parameters `params` of the generic function `fn_node`: the parameters
// themselves, the parameters of the function whose types name one, and the
// locals declared from a value that depends on them, as `ys := xs.filter(..)`
// for `xs []T`. V has no shadowing, so a name stands for one binding in the
// whole body.
fn (tc &TypeChecker) type_param_dependent_names(fn_node flat.Node, params map[u32]bool) map[string]bool {
	// The names of the type parameters and of the values that depend on them.
	mut names := map[string]bool{}
	for param, _ in params {
		names[flat.source_type_name(param)] = true
	}
	mut roots := []flat.NodeId{}
	for child_id in tc.a.children_of(&fn_node) {
		child := tc.a.node(child_id)
		if child.kind == .param {
			if child.value.len > 0 && type_id_names_any(child.typ, params) {
				names[child.value] = true
			}
		} else {
			roots << child_id
		}
	}
	// A declaration can take its value from one that comes later in the walk,
	// in a loop: the walk goes on while it finds new names.
	for _ in 0 .. 64 {
		mut changed := false
		mut stack := roots.clone()
		for stack.len > 0 {
			id := stack.pop()
			node := tc.checked_node(id) or { continue }
			match node.kind {
				.decl_assign {
					if tc.any_child_depends(node, 0, names, params) {
						changed = tc.add_declared_names(node, 0, node.children_count, mut
							names) || changed
					}
				}
				.for_in_stmt {
					// `for k, v in xs {`: the names of the loop, then what it walks.
					if node.children_count > 2 && tc.any_child_depends(node, 2, names, params) {
						changed = tc.add_declared_names(node, 0, 2, mut names) || changed
					}
				}
				.fn_literal, .lambda_expr {
					for i in 0 .. node.children_count {
						param := tc.a.child_node(node, i)
						if param.kind == .param && param.value.len > 0 && param.value !in names
							&& type_id_names_any(param.typ, params) {
							names[param.value] = true
							changed = true
						}
					}
				}
				else {}
			}
			stack << tc.a.children_of(node)
		}
		if !changed {
			break
		}
	}
	return names
}

// any_child_depends reports whether a child of `node` from `first` on, but the
// body of a loop, depends on `names` or `params` (see
// subtree_depends_on_type_params). An `unsafe` block is a value, not a body.
fn (tc &TypeChecker) any_child_depends(node &flat.Node, first int, names map[string]bool, params map[u32]bool) bool {
	for i in first .. node.children_count {
		child_id := tc.a.child(node, i)
		child := tc.checked_node(child_id) or { continue }
		if (child.kind != .block || child.value == 'unsafe')
			&& tc.subtree_depends_on_type_params(child_id, names, params) {
			return true
		}
	}
	return false
}

// add_declared_names adds the names the children of `node` from `first` to
// `end` declare, and reports whether one was new.
fn (tc &TypeChecker) add_declared_names(node &flat.Node, first int, end int, mut names map[string]bool) bool {
	mut added := false
	for i in first .. int_min(end, node.children_count) {
		child := tc.a.child_node(node, i)
		if child.kind == .ident && child.value.len > 0 && child.value != '_'
			&& child.value !in names {
			names[child.value] = true
			added = true
		}
	}
	return added
}

// diagnostic_depends_on_type_params reports whether the diagnostic at `id`, in
// the body of the function `fn_idx`, is about a statement that depends on its
// type parameters: one that names them, or a name in `names`. A diagnostic
// outside a statement of the body depends on them too: it is not said.
fn (tc &TypeChecker) diagnostic_depends_on_type_params(id flat.NodeId, fn_idx int, names map[string]bool, params map[u32]bool, mut statements map[int]bool) bool {
	statement := tc.enclosing_body_statement(id, fn_idx) or { return true }
	if depends := statements[int(statement)] {
		return depends
	}
	depends := tc.subtree_depends_on_type_params(statement, names, params)
	statements[int(statement)] = depends
	return depends
}

// defer_open_collection_errors postpones only checks that require the concrete
// collection type. Other errors in the same statement still belong to the template.
fn (mut tc TypeChecker) defer_open_collection_errors(fn_node flat.Node, first int) {
	if tc.fn_context.generic_params.len == 0 {
		return
	}
	mut params := map[u32]bool{}
	for param in tc.fn_context.generic_params {
		params[param] = true
	}
	dependent := tc.type_param_dependent_names(fn_node, params)
	mut kept := first
	for i in first .. tc.errors.len {
		err := tc.errors[i]
		if !tc.open_collection_error(err, dependent, params) {
			tc.errors[kept] = err
			kept++
		}
	}
	tc.errors.trim(kept)
}

fn (tc &TypeChecker) open_collection_error(err TypeError, names map[string]bool, params map[u32]bool) bool {
	if !tc.valid_node_id(err.node) {
		return false
	}
	if err.kind == .cannot_index && err.msg.starts_with('non-integer index `')
		&& err.msg.ends_with('(array type `unknown`)') {
		index := tc.checked_node(tc.direct_parent_id(err.node)) or { return false }
		return index.kind == .index && index.children_count == 2
			&& tc.subtree_depends_on_type_params(tc.a.child(index, 0), names, params)
	}
	name := tc.a.node(err.node).value
	if err.kind != .unknown_ident || name !in ['it', 'a', 'b'] {
		return false
	}
	// The implicit iterator or comparator names exist only inside the argument
	// of an array method whose receiver depends on a type parameter.
	mut current := err.node
	for _ in 0 .. 128 {
		parent := tc.direct_parent_id(current)
		node := tc.checked_node(parent) or { return false }
		if node.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			break
		}
		if node.kind == .call && node.children_count > 1 && current != tc.a.child(node, 0) {
			dsl := tc.unresolved_array_dsl_call_name(*node)
			if dsl != '' && (name != 'it') == is_array_sort_dsl_call_name(dsl) {
				callee := tc.a.child_node(node, 0)
				return tc.subtree_depends_on_type_params(tc.a.child(callee, 0), names, params)
			}
		}
		current = parent
	}
	return false
}

// enclosing_body_statement returns the statement of the body of the function
// `fn_idx`, or of a block in it, that holds `id`.
fn (tc &TypeChecker) enclosing_body_statement(id flat.NodeId, fn_idx int) ?flat.NodeId {
	mut current := id
	for _ in 0 .. 4096 {
		if !tc.valid_node_id(current) || int(current) == fn_idx {
			return none
		}
		parent := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent) {
			return none
		}
		if int(parent) == fn_idx {
			// A parameter is not a statement of the body.
			if tc.a.node(current).kind == .param {
				return none
			}
			return current
		}
		if tc.a.node(parent).kind == .block {
			return current
		}
		current = parent
	}
	return none
}

// subtree_depends_on_type_params reports whether the node `id`, or a node below
// it, names a type parameter of `params` or a name of `names`: an identifier,
// or the text of a type, `T{}`, `[]T{}`, `x as T`, `$if T is f64 {`.
fn (tc &TypeChecker) subtree_depends_on_type_params(id flat.NodeId, names map[string]bool, params map[u32]bool) bool {
	mut stack := [id]
	for stack.len > 0 {
		current := stack.pop()
		node := tc.checked_node(current) or { continue }
		if (node.kind == .ident && node.value in names) || type_id_names_any(node.typ, params) {
			return true
		}
		if node.kind !in [.string_literal, .char_literal, .int_literal, .float_literal]
			&& node_value_names_any(node, params) {
			return true
		}
		stack << tc.a.children_of(node)
	}
	return false
}

// type_id_names_any reports whether the source type names any of `names`.
fn type_id_names_any(type_id u32, names map[u32]bool) bool {
	words := flat.source_type_syntax(type_id).words()
	for name, _ in names {
		if name in words {
			return true
		}
	}
	return false
}

// source_words_contain_name reports whether `name` is one of `words`, the
// interned words of a spelling. A name that was never interned is none of them,
// so the probe must follow the parse that interned `words`.
@[inline]
fn source_words_contain_name(words []u32, name string) bool {
	name_id := flat.source_type_existing_id(name) or { return false }
	return name_id in words
}

// source_type_id_is_name reports whether the interned spelling `id` is `name`,
// without interning a name that no spelling has yet.
@[inline]
fn source_type_id_is_name(id u32, name string) bool {
	name_id := flat.source_type_existing_id(name) or { return false }
	return name_id == id
}

// node_value_names_any includes explicit generic call arguments when the node has
// no separate operand spelling, matching the value_text rendering boundary.
fn node_value_names_any(node &flat.Node, names map[u32]bool) bool {
	value_id := node.source_value_id()
	if value_id != 0 || node.kind != .call {
		return type_id_names_any(value_id, names)
	}
	return node.call_type_args().any(type_id_names_any(it, names))
}

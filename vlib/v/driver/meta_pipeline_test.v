module driver

import v.flat
import v.parser
import v.pref
import v.types

fn test_meta_selects_the_whole_constant_expression() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_text('meta_pipeline.v', '
@[comptime]
fn fail_int() int { panic("unselected integer branch") }
@[comptime]
fn fail_bool() bool { panic("unselected boolean branch") }
const selected_if = if false { fail_int() } else { 42 }
const selected_and = false && fail_bool()
const selected_or = true || fail_bool()
const selected_explicit = if false { \$comptime(fail_int()) } else { 43 }
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		errors := prepare_meta_expressions(mut a, prefs)
		assert errors.len == 0, errors.str()
		// A second preparation pass must not execute diagnostic-only source children.
		prepared_len := a.nodes.len
		again := prepare_meta_expressions(mut a, prefs)
		assert again.len == 0, again.str()
		assert a.nodes.len == prepared_len
		finish_meta_expressions(mut a)
		mut values := map[string]string{}
		for node in a.nodes {
			if node.kind == .const_field {
				values[node.value] = a.child_node(&node, 0).value
			}
		}
		assert values == {
			'selected_if':       '42'
			'selected_and':      'false'
			'selected_or':       'true'
			'selected_explicit': '43'
		}
	}
}

fn test_meta_const_closure_calls_keep_their_runtime_arguments() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_text('meta_pipeline.v', '
@[comptime]
fn increment(value int) int { return value + 1 }
const callback = fn (value int) int { return increment(value) }
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		errors := prepare_meta_expressions(mut a, prefs)
		assert errors.len == 0, errors.str()
		assert a.nodes.filter(it.value == '__v3_comptime_value').len == 0
	}
}

fn test_meta_ignores_requests_detached_from_the_file_tree() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_text('meta_pipeline.v', 'const unreachable = \$comptime(panic("detached"))')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		for i, node in a.nodes {
			if node.kind == .const_decl {
				a.set_node(flat.NodeId(i), flat.Node{ ...node, children_count: 0 })
			}
		}
		errors := prepare_meta_expressions(mut a, prefs)
		assert errors.len == 0, errors.str()
	}
}

fn test_meta_nested_markers_leave_only_the_materialized_value_attached() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_text('meta_pipeline.v', 'const answer = \$comptime(2 * \$comptime(3 * 4))')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		errors := prepare_meta_expressions(mut a, prefs)
		assert errors.len == 0, errors.str()
		finish_meta_expressions(mut a)
		mut found := false
		for node in a.nodes {
			if node.kind == .const_field && node.value == 'answer' {
				value := a.child_node(&node, 0)
				assert value.kind == .int_literal
				assert value.value == '24'
				assert value.children_count == 0
				found = true
			}
		}
		assert found
		assert a.nodes.filter(it.value == '__v3_comptime').len == 0
	}
}

fn test_meta_finish_erases_only_diagnostic_source_calls() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_text('meta_pipeline.v', '
fn double(value int) int { return value * 2 }
const answer = \$comptime(double(21))
fn main() { assert double(2) == 4 }
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		errors := prepare_meta_expressions(mut a, prefs)
		assert errors.len == 0, errors.str()
		assert a.nodes.filter(it.kind == .call).len == 2
		finish_meta_expressions(mut a)
		assert a.nodes.filter(it.kind == .call).len == 1
		assert a.nodes.filter(it.kind == .fn_decl && it.value == 'double').len == 1
	}
}

fn test_meta_finish_preserves_source_nodes_shared_with_runtime_code() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_text('meta_pipeline.v', '
fn double(value int) int { return value * 2 }
fn main() { assert \$comptime(double(21)) == 42 }
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		errors := prepare_meta_expressions(mut a, prefs)
		assert errors.len == 0, errors.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		deferred := prepare_deferred_meta_expressions(mut a, prefs, &tc)
		assert deferred.len == 0, deferred.str()
		mut source := flat.empty_node
		for node in a.nodes {
			if node.value == '__v3_comptime_value' {
				source = a.child(&node, 1)
			}
		}
		assert source != flat.empty_node
		for i, node in a.nodes {
			if node.kind == .file && node.children_count > 0 {
				children := a.children_of(&node).clone()
				start := a.children.len
				for child in children {
					a.add_child(child)
				}
				a.add_child(source)
				a.set_node(flat.NodeId(i), flat.Node{
					...node
					children_start: i32(start)
					children_count: node.children_count + 1
				})
				break
			}
		}
		finish_meta_expressions(mut a)
		assert a.node(source).kind == .call
		assert a.child_node(a.node(source), 0).value == 'double'
	}
}

fn test_meta_runtime_binding_context_follows_lexical_scope() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		a := p.parse_text('meta_pipeline.v', '
const value = 100
const it = 100
struct Mapper {}
fn (m Mapper) map(value int) int { return value }
fn optional() ?int { return 1 }
fn parameter(value int) { _ := \$comptime(value + 1) }
fn declaration_order() {
	_ := \$comptime(value + 2)
	value := 7
	_ := \$comptime(value + 3)
}
fn sibling_scope() {
	if true { value := 7; _ := \$comptime(value + 4) }
	_ := \$comptime(value + 5)
}
fn loop_bindings() {
	for value in [7] { _ := \$comptime(value + 6) }
	for value := 0; value < 1; value++ { _ := \$comptime(value + 7) }
}
fn guard_binding() {
	if value := optional() { _ := \$comptime(value + 8) }
	else { _ := \$comptime(value + 9) }
}
fn closure(value int) {
	_ := fn [value]() int { return \$comptime(value + 10) }
	_ := fn (value int) int { return \$comptime(value + 11) }
}
fn method_names() {
	_ := Mapper{}.map(\$comptime(it + 12))
	_ := [1, 2].map(\$comptime(it + 13))
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut requests := []MetaRequest{}
		mut tags := map[int]int{}
		mut names := map[int]string{}
		for i, node in a.nodes {
			if node.kind == .paren && node.value == '__v3_comptime' {
				expression := a.child(&node, 0)
				requests << MetaRequest{ id: flat.NodeId(i), expression: expression }
				tags[i] = a.child_node(a.node(expression), 1).value.int()
				names[i] = a.child_node(a.node(expression), 0).value
			}
		}
		bindings := meta_request_runtime_bindings(a, requests, unsafe { nil })
		mut actual := map[int]bool{}
		for id, tag in tags {
			actual[tag] = names[id] in bindings[id]
		}
		assert actual.len == 13
		for tag in [1, 3, 4, 6, 7, 8, 10, 11, 13] {
			assert actual[tag], 'runtime binding missing for marker ${tag}'
		}
		for tag in [2, 5, 9, 12] {
			assert !actual[tag], 'runtime binding leaked into marker ${tag}'
		}
	}
}

fn test_meta_prepass_defers_type_conditional_branches() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_text('meta_pipeline.v', '
fn selected[T]() int {
	\$if T is int { return \$comptime(21 + 21) }
	\$else { return \$comptime(panic("untaken")) }
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		errors := prepare_meta_expressions(mut a, prefs)
		assert errors.len == 0, errors.str()
		assert a.nodes.filter(it.value == '__v3_comptime_value').len == 0
	}
}

fn test_meta_deferred_pass_selects_only_the_concrete_type_branch() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_text('meta_pipeline.v', '
fn selected() int {
	\$if int is int { return \$comptime(21 + 21) }
	\$else { return \$comptime(panic("untaken")) }
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		before := prepare_meta_expressions(mut a, prefs)
		assert before.len == 0, before.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		_ = tc.check_semantics_opt(false)
		assert tc.errors.len == 0, tc.errors.str()
		errors := prepare_deferred_meta_expressions(mut a, prefs, &tc)
		assert errors.len == 0, errors.str()
		assert a.nodes.filter(it.value == '__v3_comptime_value').len == 1
		finish_meta_expressions(mut a)
		assert a.nodes.filter(it.kind == .int_literal && it.value == '42').len >= 1
	}
}

fn test_meta_runtime_bindings_include_array_predicates_and_select_receives() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		a := p.parse_text('meta_pipeline.v', '
const it = 100
const value = 100
struct Predicates {}
fn (p Predicates) any(input bool) bool { return input }
fn (p Predicates) all(input bool) bool { return input }
fn (p Predicates) count(input bool) bool { return input }
fn array_predicates(values []string) {
	_ := values.any(\$comptime(it) == "")
	_ := values.all(\$comptime(it) == "")
	_ := values.count(\$comptime(it) == "")
}
fn fixed_array_predicate(values [2]string) {
	_ := values.any(\$comptime(it) == "")
}
fn custom_predicates(p Predicates) {
	_ := p.any(\$comptime(it) == 100)
	_ := p.all(\$comptime(it) == 100)
	_ := p.count(\$comptime(it) == 100)
}
fn receive_binding(ch chan string) {
	select {
		value := <-ch { _ := \$comptime(value) }
		else { _ := \$comptime(value) }
	}
	_ := \$comptime(value)
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		_ = tc.check_semantics_opt(false)
		assert tc.errors.len == 0, tc.errors.str()
		mut requests := []MetaRequest{}
		for i, node in a.nodes {
			if node.kind == .paren && node.value == '__v3_comptime' {
				requests << MetaRequest{ id: flat.NodeId(i), expression: a.child(&node, 0) }
			}
		}
		bindings := meta_request_runtime_bindings(a, requests, &tc)
		mut runtime_it := 0
		mut runtime_value := 0
		mut constant_it := 0
		mut constant_value := 0
		for request in requests {
			name := a.node(request.expression).value
			if type_id := bindings[int(request.id)][name] {
				assert flat.source_type_name(type_id) == 'string'
				if name == 'it' {
					runtime_it++
				} else {
					runtime_value++
				}
			} else if name == 'it' {
				constant_it++
			} else {
				constant_value++
			}
		}
		assert runtime_it == 4
		assert runtime_value == 1
		assert constant_it == 3
		assert constant_value == 2
	}
}

fn test_meta_deferred_branches_reuse_checked_parameter_local_and_smartcast_types() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_text('meta_pipeline.v', '
fn fail() int { panic("unselected compile-time branch") }
fn integer_parameter(value int) int {
	\$if value is int { return \$comptime(42) }
	\$else { return \$comptime(fail()) }
}
fn string_parameter(value string) int {
	\$if value is int { return \$comptime(fail()) }
	\$else { return \$comptime(43) }
}
fn local_type() int {
	value := u8(7)
	\$if value is u8 { return \$comptime(44) }
	\$else { return \$comptime(fail()) }
}
type MetaValue = int | string
fn smartcast_type(value MetaValue) int {
	if value is string {
		\$if value is string { return \$comptime(45) }
		\$else { return \$comptime(fail()) }
	}
	return 0
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		before := prepare_meta_expressions(mut a, prefs)
		assert before.len == 0, before.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		_ = tc.check_semantics_opt(false)
		assert tc.errors.len == 0, tc.errors.str()
		errors := prepare_deferred_meta_expressions(mut a, prefs, &tc)
		assert errors.len == 0, errors.str()
		mut values := []string{}
		for node in a.nodes {
			if node.kind == .paren && node.value == '__v3_comptime_value' {
				values << a.child_node(&node, 0).value
			}
		}
		values.sort()
		assert values == ['42', '43', '44', '45']
	}
}

fn test_meta_deferred_branch_without_a_checked_choice_fails_closed() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_text('meta_pipeline.v', '
fn unchecked(value int) int {
	\$if value is int { return \$comptime(42) }
	\$else { return \$comptime(panic("must not guess")) }
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		errors := prepare_deferred_meta_expressions(mut a, prefs, &tc)
		assert errors.len == 1, errors.str()
		assert errors[0].msg.contains('unresolved compile-time condition')
		assert a.nodes.filter(it.value == '__v3_comptime_value').len == 0
	}
}

fn test_meta_evaluates_markers_in_functions_with_one_letter_concrete_types() {
	$if vmeta ? {
		prefs := &pref.Preferences{}
		mut p := parser.Parser.new(prefs)
		mut a := p.parse_text('meta_pipeline.v', '
struct A { value int }
fn make_a() A { return A{value: \$comptime(21 + 21)} }
fn read_a(value A) int { return value.value + \$comptime(2 + 3) }
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		before := prepare_meta_expressions(mut a, prefs)
		assert before.len == 0, before.str()
		assert a.nodes.filter(it.value == '__v3_comptime_value').len == 0
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		errors := prepare_deferred_meta_expressions(mut a, prefs, &tc)
		assert errors.len == 0, errors.str()
		assert a.nodes.filter(it.value == '__v3_comptime_value').len == 2
	}
}

fn test_meta_symbolic_enum_fallback_requires_implicit_execution() {
	$if vmeta ? {
		for explicit in [false, true] {
			prefs := &pref.Preferences{}
			mut p := parser.Parser.new(prefs)
			call := if explicit { '$comptime(offset(41))' } else { 'offset(41)' }
			mut a := p.parse_text('meta_symbolic_enum.v', '
@[comptime]
fn offset(value int) int { return value + 1 }
enum Symbolic {
	value = C.meta_symbol + ${call}
}
')
			assert p.diagnostics.len == 0, p.diagnostics.str()
			errors := prepare_meta_expressions(mut a, prefs)
			if explicit {
				assert errors.len == 1, errors.str()
				assert errors[0].msg.contains('compile-time evaluation failed')
			} else {
				assert errors.len == 0, errors.str()
			}
			assert a.nodes.filter(it.value == '__v3_comptime_value').len == 0
		}
	}
}

fn test_meta_implicit_enum_keeps_non_c_evaluation_failures() {
	$if vmeta ? {
		for body, expected in {
			'panic("meta enum panic")':                                        'meta enum panic'
			'panic("panic mentions v.eval: unknown variable `C` in `probe`")': 'panic mentions'
			'assert false; return 1':                                          'assertion failed'
			'mut total := 0; for i in 0 .. 20 { total += i }; return total':   'exceeded 10 steps'
		} {
			prefs := &pref.Preferences{ meta_limit: 10 }
			mut p := parser.Parser.new(prefs)
			mut a := p.parse_text('meta_enum_failure.v', '
@[comptime]
fn value() int { ${body} }
enum Failed {
	value = value()
}
')
			assert p.diagnostics.len == 0, p.diagnostics.str()
			errors := prepare_meta_expressions(mut a, prefs)
			assert errors.len == 1, errors.str()
			assert errors[0].msg.contains(expected), errors.str()
			assert a.nodes.filter(it.value == '__v3_comptime_value').len == 0
		}
	}
}

fn test_meta_overflow_option_rejects_evaluation_but_allows_runtime_attributes() {
	$if vmeta ? {
		for initializer in ['', 'const answer = value(41)'] {
			prefs := &pref.Preferences{ check_overflow: true }
			mut p := parser.Parser.new(prefs)
			mut a := p.parse_text('meta_overflow.v', '
@[comptime]
fn value(n int) int { return n + 1 }
${initializer}
fn main() { assert value(41) == 42 }
')
			assert p.diagnostics.len == 0, p.diagnostics.str()
			errors := prepare_meta_expressions(mut a, prefs)
			if initializer == '' {
				assert errors.len == 0, errors.str()
			} else {
				assert errors.len == 1, errors.str()
				assert errors[0].msg.contains('compile-time evaluation does not support `-check-overflow`')
			}
		}
	}
}

module verify

import v.flat

// What the methods of `string` in builtin guarantee about lengths. Their bodies are not
// verified with a caller, so a test compares these facts with the functions themselves.

// These return a part of the string, or a copy of it. `to_lower` is not one of them: it can
// make a string longer, as for `İ`.
const shortening_text_methods = ['trim_space', 'trim_space_left', 'trim_space_right', 'trim',
	'trim_left', 'trim_right', 'trim_string_left', 'trim_string_right', 'all_before', 'all_before_last',
	'all_after', 'all_after_last', 'all_after_first', 'find_between']

// If one of these returns true, the string is at least as long as the argument.
const matching_text_methods = ['starts_with', 'ends_with']

// TextCall holds the lengths before a call of a builtin string method.
struct TextCall {
	method   string
	receiver string
	argument string
}

// text_call collects the lengths that the result of `target` depends on. It evaluates no code:
// other arguments than a literal, a constant or a local string have no known length.
fn (g &Generator) text_call(node &flat.Node, target string, receiver Value, state State) TextCall {
	if receiver.typ != .text || receiver.alias_name != '' || receiver.length == ''
		|| !target.starts_with('string.') || g.signatures[target].module_name != 'builtin'
		|| g.a.children_of(node)[1..].any(g.can_change(it)) {
		return TextCall{}
	}
	method := target['string.'.len..]
	if method in shortening_text_methods {
		return TextCall{ method: method, receiver: receiver.length }
	}
	if (method !in matching_text_methods && method != 'split') || node.children_count != 2 {
		return TextCall{}
	}
	argument := g.text_length(g.a.child(node, 1), state) or { return TextCall{} }
	return TextCall{ method: method, receiver: receiver.length, argument: argument }
}

fn (g &Generator) text_length(id flat.NodeId, state State) ?string {
	node := g.a.node(g.unwrap_value(id))
	if node.kind == .string_literal && node.children_count == 0 {
		// Only plain text has the length of its source.
		if !node.value.bytes().all(it >= ` ` && it < 127 && it != `\\`) { return none }
		return '(_ bv${node.value.len} ${g.word_bits})'
	}
	if node.kind != .ident || node.children_count != 0 { return none }
	if node.value !in state.bindings {
		// A constant of this module with a literal value.
		file, _ := g.node_source(node)
		constant := g.module_constants[g.modules[file]][node.value] or { return none }
		if int(constant) < 0 || int(constant) >= g.a.nodes.len
			|| g.a.node(constant).kind != .string_literal {
			return none
		}
		return g.text_length(constant, state)
	}
	value := (state.bindings[node.value] or { return none }).value
	return if value.typ == .text && value.length != '' { value.length } else { none }
}

fn (mut g Generator) assume_text_result(call TextCall, result Value, mut state State) {
	if call.method == '' { return }
	fact := if call.method in matching_text_methods && result.typ == .boolean {
		'(or (not ${result.term}) (bvsge ${call.receiver} ${call.argument}))'
	} else if call.method in shortening_text_methods && result.typ == .text {
		'(bvsle ${result.length} ${call.receiver})'
	} else if call.method == 'split' && result.length != '' {
		// Without a delimiter in it, the string is the only part.
		'(or (= ${call.argument} ${g.zero_term(.integer)}) (bvsgt ${result.length} ${g.zero_term(.integer)}))'
	} else {
		return
	}
	state.path = g.path_and(state.path, fact)
}

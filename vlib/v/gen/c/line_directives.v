module c

import os
import v.flat
import v.token
import v.types

// generated_code_file is the file name of the C code that the compiler generates without a
// V source position, like thread wrappers or `str()` methods, once `#line` directives are on.
const generated_code_file = '<generated>'

// line_directive_scan_limit bounds how many nodes of a statement are searched for its start.
const line_directive_scan_limit = 32

// set_race generates C for a race build (`-race`). The generated C maps every V statement
// back to its source line with `#line` directives, so the C debug info carries the V
// file:line positions that the race detector shows in its stack traces, and the few V
// constructs that read memory without the C compiler loading it do load it.
pub fn (mut g FlatGen) set_race(enabled bool) {
	g.race = enabled
	g.line_directives = enabled || g.vlines
}

// set_vlines maps generated C back to V sources for `-g`, while `-cg` keeps C positions.
// Race builds always need V positions, regardless of the selected debug flag.
pub fn (mut g FlatGen) set_vlines(enabled bool) {
	g.vlines = enabled
	g.line_directives = enabled || g.race
}

// write_fn_line_directive points the C declaration of a V function to its source line.
fn (mut g FlatGen) write_fn_line_directive(node flat.Node) {
	if !g.line_directives {
		return
	}
	g.line_directive_fn_start = if node.pos.is_valid() { int(node.pos.offset) } else { 0 }
	g.block_line_directive = ''
	g.write_line_directive(node)
}

// write_line_directive points the C line of the statement or function `node` to its V
// source line. Type declarations inside a function body generate no code there.
// Inside a statement expression, a lowered statement without a V position keeps the
// line of the V statement that contains the expression.
fn (mut g FlatGen) write_line_directive(node flat.Node) {
	if !g.line_directives || g.cur_fn_name.len == 0
		|| node.kind in [.struct_decl, .type_decl, .enum_decl, .interface_decl, .c_fn_decl] {
		return
	}
	position := g.a.source_position(g.statement_start_pos(node)) or {
		if g.block_line_directive.len > 0 {
			g.write_line_directive_text(g.block_line_directive)
		}
		return
	}
	mut path := g.line_directive_paths[position.filename] or { '' }
	if path.len == 0 {
		path = c_escape(os.real_path(position.filename).replace('\\', '/'))
		g.line_directive_paths[position.filename] = path
	}
	g.write_line_directive_text('#line ${position.line} "${path}"')
}

// statement_start_pos returns the position of the first token of the statement `node`. The
// parser positions statement nodes like `x++`, `f()`, `x := ...` or `for ... {}` where it
// finished parsing them, often on a later line, while their children keep the positions of
// their own tokens. So the start is the earliest position among the first nodes of the
// statement that lie between the start of the current function and the statement's end.
fn (g &FlatGen) statement_start_pos(node flat.Node) token.Pos {
	if !node.pos.is_valid() {
		return node.pos
	}
	mut start := node.pos
	mut pending := []flat.NodeId{cap: line_directive_scan_limit}
	for i := int(node.children_count) - 1; i >= 0; i-- {
		pending << g.a.child(&node, i)
	}
	mut scanned := 0
	for pending.len > 0 && scanned < line_directive_scan_limit {
		id := pending.pop()
		if int(id) < 0 || int(id) >= g.a.nodes.len {
			continue
		}
		child := g.a.nodes[int(id)]
		scanned++
		if child.pos.id == node.pos.id && child.pos.offset < start.offset
			&& int(child.pos.offset) >= g.line_directive_fn_start {
			start = child.pos
		}
		for i := int(child.children_count) - 1; i >= 0; i-- {
			pending << g.a.child(&child, i)
		}
	}
	return start
}

// end_fn_line_directives attributes the C code that follows a V function to the compiler
// instead of letting it continue the line numbers of that function's last statement.
fn (mut g FlatGen) end_fn_line_directives() {
	if g.line_directives {
		g.write_line_directive_text('#line 1 "${generated_code_file}"')
	}
}

// write_line_directive_text writes a preprocessor directive on a line of its own,
// unless it would repeat the directive that the C code currently ends with.
fn (mut g FlatGen) write_line_directive_text(directive string) {
	if g.sb.len == g.last_line_directive_end && directive == g.last_line_directive {
		return
	}
	if g.sb.len > 0 && g.sb[g.sb.len - 1] != `\n` {
		g.sb.write_string('\n')
	}
	g.sb.write_string(directive)
	g.sb.write_string('\n')
	g.line_start = true
	g.last_line_directive = directive
	g.last_line_directive_end = g.sb.len
}

// begin_block_line_directives makes the lowered statements of a statement expression keep
// the V line that is active where the expression starts. They can span several C lines,
// which would otherwise attribute them, and the value, to later V lines, even to lines of
// another function. It returns the previous state for end_block_line_directives.
fn (mut g FlatGen) begin_block_line_directives() string {
	previous := g.block_line_directive
	g.block_line_directive = g.last_line_directive
	return previous
}

// end_block_line_directives points the value of a statement expression to its V line,
// or to the line of the enclosing statement when it has no position of its own.
fn (mut g FlatGen) end_block_line_directives(value flat.Node, previous string) {
	g.write_line_directive(value)
	g.block_line_directive = previous
}

// Instrumenting the detector, its reporting code or synchronization internals
// can reenter the detector under its own lock.
fn (g &FlatGen) vrace_user_code() bool {
	return g.vrace && (g.tc.cur_module !in ['builtin', 'sync']
		|| g.cur_fn_source_file.ends_with('_test.v'))
}

// A write hook precedes the assignment. Only repeat a plain storage path,
// never a call, dereference or index that can have side effects.
fn (mut g FlatGen) gen_vrace_write(id flat.NodeId) {
	if !g.vrace_user_code() {
		return
	}
	mut node := g.a.nodes[int(id)]
	for node.kind in [.selector, .paren] && node.children_count > 0 {
		node = g.a.nodes[int(g.a.child(&node, 0))]
	}
	if node.kind != .ident || node.value == '_' {
		return
	}
	expr := g.expr_to_string(id)
	g.writeln('vrace_writerange((void*)&(${expr}), sizeof(${expr}));')
}

fn (mut g FlatGen) gen_race_string_read(id flat.NodeId) bool {
	if (!g.race && !g.vrace_user_code()) || types.unalias_type(g.usable_expr_type(id)) !is types.String {
		return false
	}
	return g.gen_race_header_read(id, 'string')
}

fn (mut g FlatGen) gen_race_array_read(id flat.NodeId) bool {
	if (!g.race && !g.vrace_user_code()) || types.unalias_type(g.usable_expr_type(id)) !is types.Array {
		return false
	}
	return g.gen_race_header_read(id, 'Array')
}

// gen_race_header_read records the original header before it is passed by value.
// C compiler instrumentation can miss the argument copy, while reads inside the callee
// only describe its private copy. Keep the source address in one temporary: an indexed
// array or string can have side effects in its index expression.
fn (mut g FlatGen) gen_race_header_read(id flat.NodeId, c_type string) bool {
	if !g.race_header_read_is_lvalue(id) {
		return false
	}
	if !g.race {
		// Evaluate the address once even on compilers without statement expressions.
		g.write('(*(const ${c_type}*)v_vrace_read_header(&(')
		g.gen_expr(id)
		g.write('), sizeof(${c_type})))')
		return true
	}
	pointer := g.tmp_name()
	g.write('({ const ${c_type}* ${pointer} = &(')
	g.gen_expr(id)
	g.write('); __tsan_read_range((void*)${pointer}, sizeof(*${pointer})); *${pointer}; })')
	return true
}

// Calls, map lookups, and overloaded indexes may produce C temporaries. Only take
// the address of storage that the normal expression path already reads as an lvalue.
fn (mut g FlatGen) race_header_read_is_lvalue(id flat.NodeId) bool {
	node := g.a.nodes[int(id)]
	return match node.kind {
		.ident {
			// Enum cases, C macros, constants and function symbols can be
			// names without storage. Only instrument variables under vrace.
			g.race || g.ident_is_local_binding(node.value)
				|| g.global_type_for_ident(node.value) != none
		}
		.prefix { node.op == .mul }
		.selector, .paren {
			node.children_count > 0 && g.race_header_read_is_lvalue(g.a.child(&node, 0))
		}
		.index {
			if node.value == 'range' || node.children_count == 0 {
				return false
			}
			base_id := g.a.child(&node, 0)
			mut base_type := *g.usable_expr_type(base_id)
			if storage_type := g.const_storage_type_from_node(g.a.nodes[int(base_id)]) {
				base_type = storage_type
			}
			// Match both index-call paths before treating an array alias as storage.
			if _ := g.tc.index_overload_call_info(base_type, false) {
				return false
			}
			if node.children_count == 2 {
				if info := g.tc.index_operator_call_info(g.usable_expr_type(base_id), '[]') {
					if info.params.len >= 2 {
						return false
					}
				}
			}
			concrete_type := concrete_receiver_type(base_type)
			(concrete_type is types.Array || concrete_type is types.ArrayFixed)
				&& g.race_header_read_is_lvalue(base_id)
		}
		else { false }
	}
}

// gen_race_blank_read generates `_ = expr` in a race build. Like Go, V reads the value of
// `expr`, but the C compiler does not load a struct for `(void)(expr)`, and drops a value
// that is computed without side effects, like `c.n + 1`: a race on what `expr` reads would
// go unreported. Copying the value to a volatile variable keeps it, and its loads.
fn (mut g FlatGen) gen_race_blank_read(rhs_id flat.NodeId) bool {
	if !g.race && !g.vrace_user_code() {
		return false
	}
	// The V-native detector takes the same shape of hook as ThreadSanitizer.
	read_hook := if g.race { '__tsan_read_range' } else { 'vrace_readrange' }
	rhs := g.a.nodes[int(rhs_id)]
	mut typ := *g.usable_expr_type(rhs_id)
	// The value of a `mut` parameter, also in parentheses, is behind the pointer that C passes.
	mut inner := rhs
	for inner.kind == .paren && inner.children_count > 0 {
		inner = g.a.nodes[int(g.a.child(&inner, 0))]
	}
	mut deref := ''
	if inner.kind == .ident && g.current_param_is_mut(inner.value) {
		if param_type := g.current_param_type(inner.value) {
			if param_type is types.Pointer {
				typ = param_type.base_type
				deref = '*'
			}
		}
	}
	if fixed := array_fixed_type(typ) {
		// A C array cannot be copied, and `(void)(array)` only takes its address: tell the
		// race detector that all its elements are read. The size comes from the V type,
		// as a fixed array parameter is a pointer in C.
		elem_c_type, dims := g.fixed_array_decl_parts(fixed)
		if inner.kind in [.ident, .selector, .index, .prefix] {
			g.write('${read_hook}((void*)(${deref}')
			g.gen_expr(rhs_id)
			g.writeln('), sizeof(${elem_c_type}${dims}));')
			return true
		}
		// Any other array, like `[c.n, 0]!` or a call result, is a value that an optimized
		// build would drop with its loads: copy it into an array that the race detector reads.
		g.write('{ ${elem_c_type} __race_blank_read${dims}; memmove(__race_blank_read, ')
		g.gen_fixed_array_copy_source(rhs_id, typ)
		g.writeln(', sizeof(__race_blank_read)); ${read_hook}((void*)__race_blank_read, sizeof(__race_blank_read)); }')
		return true
	}
	if g.tc.c_type(typ) in ['', 'void'] {
		return false
	}
	// Race builds need clang or gcc, which both deduce the type with `__auto_type`. The copy
	// is volatile, as an optimized build (`-prod`) would drop an unused copy, and its load.
	// The V-native detector also runs under MSVC, which has no `__auto_type`.
	if g.race {
		g.write('{ volatile __auto_type __race_blank_read = ${deref}(')
		g.gen_expr(rhs_id)
		g.writeln('); (void)__race_blank_read; }')
	} else if g.race_header_read_is_lvalue(rhs_id) {
		// The V-native detector has to see the original storage: the C compiler
		// instruments the load of the initializer in a TSan build, but vrace
		// only knows the addresses it is given. Taking the address once also
		// evaluates a side-effecting index only once.
		// sizeof does not evaluate the operand and also works for function pointers.
		expr := g.expr_to_string(rhs_id)
		g.writeln('${read_hook}((void*)&(${deref}(${expr})), sizeof(${deref}(${expr})));')
	} else {
		// A temporary has no original storage to report. Emit the usual discard.
		return false
	}
	return true
}

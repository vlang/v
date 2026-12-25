module verify

import v.flat
import v.pref

const comptime_os_flags = ['macos', 'darwin', 'mac', 'ios', 'linux', 'windows', 'freebsd', 'openbsd',
	'netbsd', 'dragonfly', 'android', 'termux', 'solaris', 'qnx', 'haiku', 'serenity', 'vinix',
	'wasm32_emscripten', 'posix', 'unix', 'bsd', 'little_endian', 'big_endian']

const comptime_arch_flags = ['amd64', 'arm64', 'aarch64', 'arm32', 'i386', 'x86', 'rv64', 'riscv64',
	'rv32', 'riscv32', 's390x', 'ppc', 'ppc64', 'ppc64le', 'loongarch64', 'sparc64', 'wasm32',
	'x64', 'x32']

// comptime_fact decides a compile-time flag for the host C target. The result is
// `true`, `false`, or the name of a Boolean atom for a choice outside the proof
// model, such as the C compiler or a `-d` define. Every branch the atom allows
// is verified, so the proof holds for each choice.
fn comptime_fact(name string) string {
	target := pref.host_target()
	prefs := pref.Preferences{ target: target }
	if name in comptime_os_flags {
		return pref.comptime_flag_value(prefs, name).str()
	}
	if name in comptime_arch_flags {
		// A target architecture can be disabled for an `$if` guarding inline
		// assembly the selected C compiler cannot build, but it is never enabled
		// for another architecture.
		return if pref.comptime_flag_value(prefs, name) { 'ct_${name}' } else { 'false' }
	}
	match name {
		// MSVC and MinGW only build for Windows hosts.
		'msvc', 'mingw' {
			return if target.os == 'windows' { 'ct_${name}' } else { 'false' }
		}
		// The verifier models the C backend, not the native code generators.
		'native', 'builtin_write_buf_to_fd_should_use_c_write' {
			return 'false'
		}
		else {}
	}
	return 'ct_${name}'
}

fn is_comptime_flag_name(name string) bool {
	if name.len == 0 || !(name[0].is_letter() || name[0] == `_`) {
		return false
	}
	return name.bytes().all(it.is_letter() || it.is_digit() || it == `_`)
}

fn comptime_strip_parens(text string) string {
	mut c := text.trim_space()
	for c.len >= 2 && c[0] == `(` && c[c.len - 1] == `)` {
		mut depth := 0
		mut wraps := true
		for i, ch in c {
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
		if !wraps { break }
		c = c[1..c.len - 1].trim_space()
	}
	return c
}

// Split at the first top-level occurrence of `op`, as the parser does.
fn comptime_split(text string, op string) (string, string, bool) {
	mut depth := 0
	for i := 0; i + op.len <= text.len; i++ {
		ch := text[i]
		if ch == `(` {
			depth++
		} else if ch == `)` {
			depth--
		} else if depth == 0 && text[i..i + op.len] == op {
			return text[..i], text[i + op.len..], true
		}
	}
	return text, '', false
}

// reads_metadata reports whether the text is a type or metadata path such as
// `T`, `T.unaliased_typ`, `field.typ` or `method.return_type`.
fn reads_metadata(text string) bool {
	path := text.trim_space()
	// `method.args[0].typ`
	return path != '' && path.split('.').all(fn (part string) bool {
		name := part.all_before('[')
		index := part[name.len..]
		return is_comptime_flag_name(name) && (index == '' || (index.len > 2 && index.ends_with(']')
			&& index[1..index.len - 1].bytes().all(it.is_digit())))
	})
}

// comptime_atom names the unknown answer to a question about a type or about
// metadata. The same question about a type parameter has one answer in a
// function. A variable such as the one of a `$for` can be declared again, so
// questions about it are only the same at one place, `site`.
fn comptime_atom(left string, operator string, right string, scope string, site int, mut atoms []string) string {
	path := left.trim_space()
	place := if path[0].is_capital() { '' } else { site.str() }
	// `!` cannot be part of the name of a user define.
	mut atom := 'ct_is!${scope}!${place}!'
	for ch in '${path} ${operator} ${right.trim_space()}'.bytes() {
		atom += if ch.is_letter() || ch.is_digit() { ch.ascii_str() } else { '_${ch.hex()}_' }
	}
	if atom !in atoms { atoms << atom }
	return atom
}

// comptime_condition translates a preserved `$if` condition into a Boolean
// SMT term over `ct_` atoms, folding the facts fixed by the host target.
fn comptime_condition(text string, scope string, site int, mut atoms []string) !string {
	c := comptime_strip_parens(text)
	left_or, right_or, has_or := comptime_split(c, '||')
	if has_or {
		l := comptime_condition(left_or, scope, site, mut atoms)!
		r := comptime_condition(right_or, scope, site, mut atoms)!
		if l == 'true' || r == 'true' { return 'true' }
		if l == 'false' { return r }
		if r == 'false' { return l }
		return '(or ${l} ${r})'
	}
	left_and, right_and, has_and := comptime_split(c, '&&')
	if has_and {
		l := comptime_condition(left_and, scope, site, mut atoms)!
		r := comptime_condition(right_and, scope, site, mut atoms)!
		if l == 'false' || r == 'false' { return 'false' }
		if l == 'true' { return r }
		if r == 'true' { return l }
		return '(and ${l} ${r})'
	}
	for op in ['==', '!=', '>=', '<=', '>', '<'] {
		left, right, compared := comptime_split(c, op)
		if !compared { continue }
		// The proof models the C backend, so `@BACKEND` is decided.
		value := right.trim_space()
		if left.trim_space() == '@BACKEND' && value.len >= 2 && value[0] in [`'`, `"`]
			&& value[value.len - 1] == value[0] {
			equal := value[1..value.len - 1] == 'c'
			return if equal == (op == '==') { 'true' } else { 'false' }
		}
		if !reads_metadata(left) || value == '' {
			return error('compile-time comparisons are unsupported in verification')
		}
		atom := comptime_atom(left, if op == '!=' { '==' } else { op }, value, scope, site, mut
			atoms)
		return if op == '!=' { negate(atom) } else { atom }
	}
	if c.starts_with('!') {
		return negate(comptime_condition(c[1..], scope, site, mut atoms)!)
	}
	if c in ['true', 'false'] { return c }
	// `T is int` holds for some instantiations. Both branches are checked, in
	// which `T` stays an unknown type. `scope` names an expanded call, whose `T` can
	// be another type than the one of its caller.
	for operator in [' !is ', ' !in ', ' is ', ' in '] {
		left, right, tested := comptime_split(c, operator)
		if !tested { continue }
		if !reads_metadata(left) || right.trim_space() == '' {
			return error('unsupported compile-time condition `${text}`')
		}
		atom := comptime_atom(left, operator.trim(' !'), right, scope, site, mut atoms)
		return if operator.contains('!') { negate(atom) } else { atom }
	}
	if c.contains('.') && reads_metadata(c) {
		// `field.is_option`
		return comptime_atom(c, '==', 'true', scope, site, mut atoms)
	}
	// `name?` reads a user define, which the build may or may not pass.
	name := if c.ends_with('?') { c[..c.len - 1].trim_space() } else { c }
	if !is_comptime_flag_name(name) {
		return error('unsupported compile-time condition `${text}`')
	}
	fact := if c.ends_with('?') { 'ct_${name}' } else { comptime_fact(name) }
	if fact.starts_with('ct_') && fact !in atoms { atoms << fact }
	return fact
}

// comptime_live_branches lists the branches of a statement `$if` chain that the
// host target can compile, without translating them.
fn (g &Generator) comptime_live_branches(id flat.NodeId) ![]flat.NodeId {
	node := g.a.node(id)
	if node.children_count !in [1, 2] {
		return g.failure(node, 'unsupported compile-time conditional')
	}
	mut atoms := []string{}
	condition := comptime_condition(node.value, g.comptime_scope,
		node.pos.offset, mut atoms) or { return g.failure(node, err.msg()) }
	mut live := []flat.NodeId{}
	if condition != 'false' { live << g.a.child(node, 0) }
	if condition != 'true' && node.children_count == 2 {
		other := g.a.child(node, 1)
		if g.a.node(other).kind == .comptime_if {
			live << g.comptime_live_branches(other)!
		} else {
			live << other
		}
	}
	return live
}

// comptime_branch verifies every branch of a statement `$if` that the target can
// select. Undecided choices become unconstrained Boolean atoms, which the
// solver may choose either way; the branches merge as an ordinary `if`.
fn (mut g Generator) comptime_branch(node &flat.Node, mut state State) ! {
	if node.children_count !in [1, 2] {
		return g.failure(node, 'unsupported compile-time conditional')
	}
	mut atoms := []string{}
	condition := comptime_condition(node.value, g.comptime_scope,
		node.pos.offset, mut atoms) or { return g.failure(node, err.msg()) }
	for atom in atoms {
		declaration := '(declare-fun ${atom} () Bool)'
		if declaration !in g.definitions { g.definitions << declaration }
	}
	then_id := g.a.child(node, 0)
	if condition == 'true' {
		g.statement(then_id, mut state)!
		return
	}
	if condition == 'false' {
		if node.children_count == 2 { g.comptime_else(g.a.child(node, 1), mut state)! }
		return
	}
	mut yes := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, condition)
	}
	g.statement(then_id, mut yes)!
	mut no := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, negate(condition))
	}
	if node.children_count == 2 { g.comptime_else(g.a.child(node, 1), mut no)! }
	g.merge_states(node, condition, yes, no, mut state)!
}

fn (mut g Generator) comptime_else(id flat.NodeId, mut state State) ! {
	other := g.a.node(id)
	if other.kind == .comptime_if {
		g.comptime_branch(other, mut state)!
	} else {
		g.statement(id, mut state)!
	}
}

// comptime_value translates `$if` used as an expression, whose value is the
// one of the branch that the build selects.
fn (mut g Generator) comptime_value(node &flat.Node, mut state State) !Value {
	if node.children_count != 2 {
		return g.failure(node, 'a compile-time conditional value requires an else branch')
	}
	mut atoms := []string{}
	condition := comptime_condition(node.value, g.comptime_scope,
		node.pos.offset, mut atoms) or { return g.failure(node, err.msg()) }
	then_id := g.a.child(node, 0)
	else_id := g.a.child(node, 1)
	if condition in ['true', 'false'] {
		// The other branch is not part of the program.
		outer_names := state.bindings.keys()
		value := g.value_branch(if condition == 'true' { then_id } else { else_id }, mut state)!
		for name in state.bindings.keys() {
			if name !in outer_names { state.bindings.delete(name) }
		}
		return value
	}
	for atom in atoms {
		declaration := '(declare-fun ${atom} () Bool)'
		if declaration !in g.definitions { g.definitions << declaration }
	}
	return g.join_value_branches(node, condition, then_id, else_id, true, mut state)
}

// metadata_types names the types of the variables of `$for` loops.
const metadata_types = {
	'fields':     'FieldData'
	'methods':    'FunctionData'
	'params':     'FunctionParam'
	'values':     'EnumData'
	'variants':   'VariantData'
	'attributes': 'VAttribute'
}

// metadata_field returns the type of a field of the metadata structs in builtin.
fn metadata_field(name string) ?OpaqueField {
	return match name {
		'name', 'location', 'arg' {
			OpaqueField{
				typ: .text
			}
		}
		'typ', 'unaliased_typ', 'return_type' {
			OpaqueField{
				typ: .integer
			}
		}
		'is_pub', 'is_mut', 'is_embed', 'is_shared', 'has_arg' {
			OpaqueField{
				typ: .boolean
			}
		}
		'attrs' {
			OpaqueField{
				typ:       .opaque
				type_name: '[]string'
			}
		}
		'attributes' {
			OpaqueField{
				typ:       .opaque
				type_name: '[]VAttribute'
			}
		}
		else {
			none
		}
	}
}

// jumps_out reports whether a statement contains a `break` or `continue` that
// belongs to a loop around it.
fn (g &Generator) jumps_out(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.break_stmt, .continue_stmt] { return true }
	if node.kind in [.for_stmt, .for_in_stmt, .fn_literal, .lambda_expr] { return false }
	return g.a.children_of(node).any(g.jumps_out(it))
}

// metadata_loop translates `$for field in T.fields`. The build repeats the
// body for each member of a type that the proof does not know, so one arbitrary
// iteration stands for all of them. The metadata has unknown values.
fn (mut g Generator) metadata_loop(node &flat.Node, mut state State) ! {
	name, kind := node.value.split_once('|') or {
		return g.failure(node, 'unsupported `$for` loop')
	}
	type_name := metadata_types[kind] or {
		return g.failure(node, 'unsupported `$for` loop over `${kind}`')
	}
	body := g.a.child(node, 0)
	if g.jumps_out(body) {
		return g.failure(node, 'loop jumps out of a `$for` body are unsupported')
	}
	g.arbitrary_loop(node, ArbitraryLoop{
		form:    .metadata
		body:    [body]
		element: name
		owner:   Value{
			typ:       .opaque
			type_name: if type_name in g.structs { '' } else { type_name }
		}
	}, 'a `$for` loop is unsupported here', mut state)!
}

// runs_defaults reports whether a node is `$zero(T)` or `$new(T)`, which run the
// defaults of the fields of `T`.
fn runs_type_defaults(node &flat.Node) bool {
	return node.kind == .ident && (node.value.starts_with(r'$zero') || node.value.starts_with(r'$new'))
}

// comptime_call_value translates calls such as `$d('name', 5)`, which the
// parser keeps as source text. Their values are chosen by the build.
fn (mut g Generator) comptime_call_value(node &flat.Node, mut state State) !Value {
	name := node.value[1..].all_before('(')
	if name in ['zero', 'new', 'embed_file'] {
		// The defaults of the fields of a type can run any code.
		g.unseen_effect(node, true, mut state)!
		return Value{
			typ: .opaque
		}
	}
	if name == 'd' && node.value.ends_with(')') && !node.value.contains('//')
		&& !node.value.contains('/*') {
		fallback := node.value[..node.value.len - 1].all_after_first(',').trim_space()
		// `-d name=value` replaces the literal by another one of its type.
		if fallback in ['true', 'false'] { return g.fresh_scalar(r'$d', .boolean) }
		if fallback != '' && fallback.bytes().all(it.is_digit()) {
			return g.fresh_scalar(r'$d', .integer)
		}
		if fallback.len >= 2 && fallback[0] in [`'`, `"`]
			&& fallback[fallback.len - 1] == fallback[0] {
			return g.fresh_text(r'$d')
		}
	}
	return g.failure(node, 'unsupported compile-time call `$${name}`')
}

// is_dynamic_field reports whether a node is a field access `x.$(field.name)`.
fn is_dynamic_field(node &flat.Node) bool {
	return node.kind == .selector && node.children_count == 2 && node.value == '$'
}

// dynamic_field reads `x.$(field.name)` of an unmodeled `x`: the field, and so
// its type and value, are not known.
fn (mut g Generator) dynamic_field(node &flat.Node, mut state State) !Value {
	g.opaque_operand(g.a.child(node, 0), state) or {
		if g.in_contract || g.constant_stack.len > 0
			|| g.forgotten_value(g.a.child(node, 0), mut state)!.typ != .opaque {
			return g.failure(node, 'a field named at compile time requires an unmodeled struct')
		}
		Value{}
	}
	g.forget_value(g.a.child(node, 1), mut state)!
	return Value{
		typ: .opaque
	}
}

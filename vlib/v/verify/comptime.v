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

// comptime_condition translates a preserved `$if` condition into a Boolean
// SMT term over `ct_` atoms, folding the facts fixed by the host target.
fn comptime_condition(text string, scope string, mut atoms []string) !string {
	c := comptime_strip_parens(text)
	left_or, right_or, has_or := comptime_split(c, '||')
	if has_or {
		l := comptime_condition(left_or, scope, mut atoms)!
		r := comptime_condition(right_or, scope, mut atoms)!
		if l == 'true' || r == 'true' { return 'true' }
		if l == 'false' { return r }
		if r == 'false' { return l }
		return '(or ${l} ${r})'
	}
	left_and, right_and, has_and := comptime_split(c, '&&')
	if has_and {
		l := comptime_condition(left_and, scope, mut atoms)!
		r := comptime_condition(right_and, scope, mut atoms)!
		if l == 'false' || r == 'false' { return 'false' }
		if l == 'true' { return r }
		if r == 'true' { return l }
		return '(and ${l} ${r})'
	}
	if c.contains('==') || c.contains('!=') {
		// The proof models the C backend, so `@BACKEND` is decided.
		op := if c.contains('==') { '==' } else { '!=' }
		left, right, _ := comptime_split(c, op)
		value := right.trim_space()
		if left.trim_space() == '@BACKEND' && value.len >= 2 && value[0] in [`'`, `"`]
			&& value[value.len - 1] == value[0] {
			equal := value[1..value.len - 1] == 'c'
			return if equal == (op == '==') { 'true' } else { 'false' }
		}
		return error('compile-time comparisons are unsupported in verification')
	}
	if c.starts_with('!') {
		return negate(comptime_condition(c[1..], scope, mut atoms)!)
	}
	if c in ['true', 'false'] { return c }
	// `T is int` holds for some instantiations. Both branches are checked, in
	// which `T` stays an unknown type. `scope` names an expanded call, whose `T` can
	// be another type than the one of its caller.
	for operator in [' !is ', ' is '] {
		if !c.contains(operator) { continue }
		left := c.all_before(operator).trim_space()
		right := c.all_after(operator).trim_space()
		if !is_comptime_flag_name(left) || right == '' || right.contains(' is ') { break }
		// `!` cannot be part of the name of a user define.
		mut atom := 'ct_is!${scope}!${left}!'
		for ch in right {
			atom += if ch.is_letter() || ch.is_digit() { ch.ascii_str() } else { '_${ch.hex()}_' }
		}
		if atom !in atoms { atoms << atom }
		return if operator == ' is ' { atom } else { negate(atom) }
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
	condition := comptime_condition(node.value, g.comptime_scope, mut atoms) or { return g.failure(node, err.msg()) }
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
	condition := comptime_condition(node.value, g.comptime_scope, mut atoms) or { return g.failure(node, err.msg()) }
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
	condition := comptime_condition(node.value, g.comptime_scope, mut atoms) or { return g.failure(node, err.msg()) }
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

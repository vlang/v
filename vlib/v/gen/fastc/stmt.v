module fastc

import v.flat
import v.scanner
import v.pref
import v.token

fn (mut g Parser) parse_block_body() !bool {
	local_scope_start := g.local_scope_changes.len
	g.local_scope_depth++
	outer_statement_reachable := g.statement_reachable
	deferred_line_start := g.deferred_lines.len
	deferred_block_start := g.deferred_block_starts.len
	mut terminates := false
	g.skip_semicolons()
	for g.tok != .rcbr {
		if g.tok == .eof {
			return g.unsupported('unfinished block')
		}
		if g.selfhost && g.statement_starts_label() {
			// A forward goto can reach a label after a return in translated code.
			terminates = false
		}
		g.statement_reachable = outer_statement_reachable && !terminates
		if g.selfhost && g.or_value_capture && g.local_scope_depth == g.or_value_scope_depth
			&& g.or_value_expected_type != flat.source_type_void {
			is_wrapper := g.wrapper_starts_final_block_expression()
			if is_wrapper || (g.tok == .key_if && g.if_starts_final_block_expression())
				|| (g.tok == .key_match && g.match_starts_final_block_expression()) {
				// Read the final conditional or value-producing wrapper as an expression,
				// keeping its branch values and locals in their own scope. Only the `or`
				// block's final statement is its value; a final `if`/`match` in a nested
				// loop or statement body still belongs to that body. Void-result handlers
				// only execute statements, including compile-time branches without `else`.
				// The branches produce the `or` block's value type.
				previous_expected := g.expected_expression_type
				if !is_wrapper && g.expected_expression_type == u32(0) {
					g.expected_expression_type = g.or_value_expected_type
				}
				value := if is_wrapper {
					g.read_final_block_wrapper_value()!
				} else {
					g.read_expression([token.Token.semicolon, token.Token.rcbr]) or {
						g.expected_expression_type = previous_expected
						return err
					}
				}
				g.expected_expression_type = previous_expected
				if is_wrapper && g.last_expression_type in [u32(0), flat.source_type_void] {
					// A selected wrapper may only return or panic, without a fallback value.
					g.write_line('${value};')
				} else {
					g.capture_or_value(value)
				}
				g.skip_semicolons()
				continue
			}
		}
		statement_terminates := g.parse_statement()!
		if statement_terminates {
			terminates = true
			if g.selfhost {
				for g.tok !in [.rcbr, .eof] {
					if g.statement_starts_label() {
						break
					}
					if g.tok == .lcbr {
						g.skip_balanced(.lcbr, .rcbr)!
					} else {
						g.next()
					}
				}
			}
		}
		g.skip_semicolons()
	}
	g.next()
	g.skip_semicolons()
	// A block that already terminated (via `return`, which flushed every deferred scope)
	// must not re-emit this block's defers at its natural end — that would duplicate them
	// as unreachable code and redeclare their temporaries.
	if !terminates {
		g.write_deferred_blocks_from(deferred_block_start)
		g.write_function_defer_captures(local_scope_start)
	}
	g.deferred_lines.trim(deferred_line_start)
	g.deferred_block_starts.trim(deferred_block_start)
	g.restore_local_scope(local_scope_start)
	g.local_scope_depth--
	g.statement_reachable = outer_statement_reachable
	return terminates
}

fn (g &Parser) statement_starts_label() bool {
	if g.tok != .name || !g.next_source_byte_may_be(`:`) {
		return false
	}
	mut look := g.s
	return look.scan() == .colon
}

fn (mut g Parser) set_scoped_local(name string, local FastcLocal) {
	if g.local_scope_depth > 0 {
		if previous := g.locals[name] {
			g.local_scope_changes << FastcLocalScopeChange{
				name:         name
				depth:        g.local_scope_depth
				previous:     previous
				had_previous: true
			}
		} else {
			g.local_scope_changes << FastcLocalScopeChange{
				name:  name
				depth: g.local_scope_depth
			}
		}
	}
	g.locals[name] = local
}

// set_scoped_member_smartcast narrows the member path `path` until the current block ends.
fn (mut g Parser) set_scoped_member_smartcast(path string, cast FastcMemberSmartcast) {
	if g.local_scope_depth > 0 {
		if previous := g.member_smartcasts[path] {
			g.local_scope_changes << FastcLocalScopeChange{
				name:            path
				had_previous:    true
				is_member:       true
				member_previous: previous
			}
		} else {
			g.local_scope_changes << FastcLocalScopeChange{
				name:      path
				is_member: true
			}
		}
	}
	g.member_smartcasts[path] = cast
}

fn (mut g Parser) restore_local_scope(start int) {
	for i := g.local_scope_changes.len - 1; i >= start; i-- {
		change := g.local_scope_changes[i]
		if change.is_member {
			if change.had_previous {
				g.member_smartcasts[change.name] = change.member_previous
			} else {
				g.member_smartcasts.delete(change.name)
			}
			continue
		}
		if change.had_previous {
			g.locals[change.name] = change.previous
		} else {
			g.locals.delete(change.name)
		}
	}
	g.local_scope_changes.trim(start)
}

// Disabled compile-time functions omit their arguments too. Skip before parsing
// interpolation or other expressions that exist only in a disabled debug call.
fn (mut g Parser) skip_disabled_function_statement() !bool {
	if g.tok != .name || g.lit in g.locals {
		return false
	}
	mut look := g.s
	mut function_key := g.unqualified_function_key(g.lit)
	mut tok := look.scan()
	if tok == .dot {
		module_name := g.imports[g.lit] or { return false }
		if look.scan() != .name {
			return false
		}
		function_key = fastc_function_key(module_name, look.lit)
		tok = look.scan()
	}
	if tok != .lpar {
		return false
	}
	signature := g.functions[function_key] or { return false }
	if !signature.is_disabled || signature.return_type != flat.source_type_void {
		return false
	}
	mut depth := 1
	for depth > 0 {
		tok = look.scan()
		if tok == .eof {
			return false
		}
		if tok == .lpar {
			depth++
		} else if tok == .rpar {
			depth--
		}
	}
	if look.scan() !in [.semicolon, .rcbr] {
		return false
	}
	for g.tok != .lpar {
		g.next()
	}
	g.skip_balanced(.lpar, .rpar)!
	g.consume_statement_end()
	g.write_line('${fastc_disabled_call_expression(signature.return_type)};')
	return true
}

// defer_loop_jump_stays_inside reports whether the `break`/`continue` at the current token
// targets a loop that starts inside the enclosing `defer` block.
fn (g &Parser) defer_loop_jump_stays_inside() bool {
	if g.parsing_loop_labels.len <= g.defer_loop_base {
		return false
	}
	mut look := g.s
	if look.scan() == .name {
		label := look.lit
		for i in g.defer_loop_base .. g.parsing_loop_labels.len {
			if g.parsing_loop_labels[i] == label {
				return true
			}
		}
		return false
	}
	return true
}

fn (mut g Parser) parse_statement() !bool {
	if g.skip_disabled_function_statement()! {
		return false
	}
	if g.defer_depth > 0 {
		match g.tok {
			.key_return {
				return g.unsupported('`return` not allowed inside a `defer` block')
			}
			.key_break, .key_continue {
				// A loop inside the deferred block may be left; one around it may not.
				if !g.defer_loop_jump_stays_inside() {
					return g.unsupported('`${g.tok.str()}` is not allowed in defer statements')
				}
			}
			.key_goto {
				return g.unsupported('goto is not allowed in defer statements')
			}
			.key_defer {
				return g.unsupported('`defer` blocks cannot be nested')
			}
			else {}
		}
	}
	return match g.tok {
		.key_asm {
			g.parse_asm_statement()!
		}
		.dollar {
			if g.dollar_keyword_is('for') {
				g.parse_comptime_for_statement()!
			} else if g.dollar_keyword_is('match') {
				g.parse_comptime_match_statement()!
			} else if g.dollar_keyword_is('html') {
				return g.unsupported('`\$html` templates are not supported by the FastC backend')
			} else {
				g.parse_comptime_if_statement()!
			}
		}
		.key_if {
			g.parse_if()!
		}
		.key_for {
			loop_label := g.pending_loop_label
			g.pending_loop_label = ''
			g.parsing_loop_labels << loop_label
			terminates := g.parse_for()!
			g.parsing_loop_labels.delete_last()
			if loop_label != '' {
				g.write_line('${fastc_loop_break_label(loop_label)}:;')
			}
			terminates
		}
		.key_match {
			g.parse_match_statement()!
		}
		.key_select {
			g.parse_select_statement()!
		}
		.key_return {
			g.parse_return()!
		}
		.key_break {
			g.next()
			mut target_label := ''
			if g.tok == .name {
				target_label = g.lit
				g.next()
			}
			g.consume_statement_end()
			if g.loop_defer_block_starts.len == 0 {
				return g.unsupported('`break` outside a loop')
			}
			loop_index := g.loop_index_for_label(target_label) or {
				return g.unsupported('unknown loop label `${target_label}`')
			}
			if g.statement_reachable {
				g.loop_has_breaks[loop_index] = true
			}
			g.write_deferred_blocks_from(g.loop_defer_block_starts[loop_index])
			g.write_function_defer_captures(0)
			g.write_line(if target_label == '' {
				'break;'
			} else {
				'goto ${fastc_loop_break_label(target_label)};'
			})
			true
		}
		.key_continue {
			g.next()
			mut target_label := ''
			if g.tok == .name {
				target_label = g.lit
				g.next()
			}
			g.consume_statement_end()
			if g.loop_defer_block_starts.len == 0 {
				return g.unsupported('`continue` outside a loop')
			}
			loop_index := g.loop_index_for_label(target_label) or {
				return g.unsupported('unknown loop label `${target_label}`')
			}
			g.write_deferred_blocks_from(g.loop_defer_block_starts[loop_index])
			g.write_function_defer_captures(0)
			g.write_line(if target_label == '' {
				'continue;'
			} else {
				'goto ${fastc_loop_continue_label(target_label)};'
			})
			true
		}
		.key_goto {
			g.next()
			if g.tok != .name {
				return g.unsupported('goto without a label')
			}
			label := fastc_c_identifier(g.lit)
			g.next()
			g.consume_statement_end()
			g.write_line('goto ${label};')
			false
		}
		.key_defer {
			g.parse_defer()!
			false
		}
		.key_mut {
			g.parse_mutable_declaration()!
			false
		}
		.key_static {
			g.next()
			if g.tok != .name && !(g.tok == .key_shared && g.shared_token_is_identifier(.key_static)) {
				return g.unsupported('static local declaration')
			}
			name := g.lit
			g.next()
			if g.tok != .decl_assign {
				return g.unsupported('static local without `:=`')
			}
			g.parse_declaration_after_name(name, true, true, false)!
			false
		}
		.key_unsafe {
			mut probe := g.s
			mut depth := 0
			mut following := probe.scan()
			if following == .lcbr {
				depth = 1
				for depth > 0 {
					following = probe.scan()
					if following == .eof { break }
					if following == .lcbr { depth++ }
					if following == .rcbr { depth-- }
				}
				following = probe.scan()
			}
			if following == .semicolon && probe.scan() == .dot { following = .dot }
			if following in [.dot, .lsbr, .lpar] {
				g.parse_simple_statement()!
				return false
			}
			g.next()
			g.expect(.lcbr)!
			g.write_line('{')
			g.indent++
			g.unsafe_depth += 1
			terminates := g.parse_block_body()!
			g.unsafe_depth -= 1
			g.indent--
			g.write_line('}')
			terminates
		}
		.key_lock, .key_rlock {
			g.parse_lock_statement()!
		}
		.lcbr {
			// A bare `{ … }` block introduces a nested scope (`{ mut core_fns := [...] }`).
			g.next()
			g.write_line('{')
			g.indent++
			terminates := g.parse_block_body()!
			g.indent--
			g.write_line('}')
			terminates
		}
		else {
			g.parse_simple_statement()!
			false
		}
	}
}

fn (mut g Parser) parse_select_statement() !bool {
	if !g.selfhost { return g.unsupported('select statements') }
	g.next()
	g.expect(.lcbr)!
	g.skip_semicolons()
	mut channels := []string{}
	mut directions := []string{}
	mut values := []string{}
	mut bodies := [][]string{}
	mut timeout := '9223372036854775807LL'
	mut fallback := []string{}
	for g.tok != .rcbr && g.tok != .eof {
		scope_start := g.local_scope_changes.len
		previous_capture := g.capturing_defer
		previous_lines := g.captured_defer_lines.clone()
		mut binding := ''
		mut is_fallback := false
		if g.tok == .key_else {
			g.next()
			timeout = '-1'
			is_fallback = true
		} else {
			if g.tok == .name {
				mut probe := g.s
				if probe.scan() == .decl_assign {
					binding = g.lit
					g.next()
					g.expect(.decl_assign)!
				}
			}
			is_receive := g.tok == .arrow
			if is_receive { g.next() }
			channel := g.read_expression([token.Token.arrow, token.Token.lcbr])!
			element_type := g.channel_element_type(g.last_expression)
			if !is_receive && g.tok != .arrow {
				timeout = channel
				is_fallback = true
			} else {
				if element_type == u32(0) { return g.unsupported('select channel element type') }
				channel_tmp := g.temporary_name('select_channel')
				g.write_line('chan ${channel_tmp} = (${channel});')
				value_tmp := g.temporary_name('select_value')
				mut value := '(${fastc_output_c_type(flat.source_type_name(element_type))}){0}'
				if !is_receive {
					g.next()
					previous_expected := g.expected_expression_type
					g.expected_expression_type = element_type
					raw_value := g.read_expression([token.Token.lcbr])!
					value = g.render_call_argument_expression(g.last_expression, element_type) or { raw_value }
					g.expected_expression_type = previous_expected
				}
				g.write_line('${fastc_output_c_type(flat.source_type_name(element_type))} ${value_tmp} = (${value});')
				channels << channel_tmp
				directions << if is_receive { '0' } else { '1' }
				values << '&${value_tmp}'
				if binding != '' && binding != '_' {
					g.set_scoped_local(binding, FastcLocal{ typ: element_type, c_name: value_tmp })
				}
			}
		}
		g.expect(.lcbr)!
		g.capturing_defer = true
		g.captured_defer_lines = []string{}
		_ = g.parse_block_body()!
		if is_fallback {
			fallback = g.captured_defer_lines.clone()
		} else {
			bodies << g.captured_defer_lines.clone()
		}
		g.capturing_defer = previous_capture
		g.captured_defer_lines = previous_lines
		g.restore_local_scope(scope_start)
		g.skip_semicolons()
	}
	g.expect(.rcbr)!
	g.consume_statement_end()
	select_name := g.c_function_name_for_key('sync.channel_select_lang')
	signature := g.functions['sync.channel_select_lang'] or {
		return g.unsupported('select runtime unavailable')
	}
	channel_array := g.temporary_name('select_channels')
	direction_array := g.temporary_name('select_directions')
	value_array := g.temporary_name('select_values')
	selected := g.temporary_name('selected')
	channel_type := fastc_trim_pointer_type(signature.parameter_types.ids[0])
	direction_type := signature.parameter_types.ids[1]
	value_type := fastc_trim_pointer_type(signature.parameter_types.ids[2])
	channel_init := g.dynamic_array_literal_source(channel_type, fastc_type_chan, channels)
	direction_init := g.dynamic_array_literal_source(direction_type, flat.source_type_id('sync__Direction'), directions)
	value_init := g.dynamic_array_literal_source(value_type, flat.source_type_voidptr, values)
	g.write_line('${flat.source_type_name(channel_type)} ${channel_array} = ${channel_init};')
	g.write_line('${flat.source_type_name(direction_type)} ${direction_array} = ${direction_init};')
	g.write_line('${flat.source_type_name(value_type)} ${value_array} = ${value_init};')
	g.write_line('int ${selected} = ${select_name}(&${channel_array}, ${direction_array}, &${value_array}, ${timeout});')
	for temporary in [value_array, direction_array, channel_array] {
		g.write_line('builtin__array_free((array *)&${temporary});')
	}
	for i, body in bodies {
		g.write_line('if (${selected} == ${i}) {')
		g.indent++
		for line in body { g.write_line(line) }
		g.indent--
		g.write_line('}')
	}
	if fallback.len > 0 {
		g.write_line('if (${selected} < 0) {')
		g.indent++
		for line in fallback { g.write_line(line) }
		g.indent--
		g.write_line('}')
	}
	return false
}

fn (g &Parser) open_block_contains_select_statement() bool {
	if g.tok != .lcbr || !g.source_has_select {
		return false
	}
	mut lookahead := scanner.new_scanner(g.prefs, .normal)
	lookahead.init(g.s.current_file(), g.s.src)
	lookahead.offset = g.s.offset
	mut depth := 1
	mut previous := token.Token.lcbr
	mut tok := lookahead.scan()
	for depth > 0 && tok != .eof {
		if tok == .key_select && previous != .dot {
			// A channel `select { ... }` statement is `select` immediately followed by
			// `{`. `select` used as an ORM `sql` clause keyword (`sql db { select from
			// ... }`) or as a method/field name is not one, so keep scanning past it.
			following := lookahead.scan()
			if following == .lcbr {
				return true
			}
			previous = tok
			tok = following
			continue
		}
		if tok == .lcbr {
			depth++
		} else if tok == .rcbr {
			depth--
		}
		previous = tok
		tok = lookahead.scan()
	}
	return false
}

// method_uses_undefined_receiver reports whether the upcoming `{ ... }` body (g.tok at
// the opening `{`; the receiver and parameters are already in g.locals) calls a method on
// an identifier that is provably undefined — not a receiver/parameter/body-local and not a
// known module, const, global, type or enum. Such a function is broken dead code kept only
// by FastC's conservative name-grouped reachability (a same-named method on another type is
// genuinely used, so the shared name survives pruning); skipping it mirrors the mainline
// compiler's `-skip-unused`. It cannot fire on well-formed code, where every method-call
// receiver is defined.
fn (g &Parser) method_uses_undefined_receiver() bool {
	if g.tok != .lcbr {
		return false
	}
	mut lookahead := scanner.new_scanner(g.prefs, .normal)
	lookahead.init(g.s.current_file(), g.s.src)
	lookahead.offset = g.s.offset
	// Seed identifiers that are valid receivers but are not locals: `C` (the C-interop
	// namespace, `C.func()`), and V's implicitly-bound closure/or-block names `it` and
	// `err`. Without these the scan would mistake them for undefined receivers.
	mut bound := {
		'C':   true
		'it':  true
		'err': true
	}
	mut receivers := []string{}
	// A comma-separated run of names is only a binding LHS when it ends in `:=` (a
	// declaration like `a, b := f()`), NOT when it is a call's arguments (`f(a, b)`); hold
	// such names pending until a terminating `:=`/`=` proves they are declared.
	mut pending_comma := []string{}
	mut depth := 1
	mut previous := token.Token.lcbr
	mut tok := lookahead.scan()
	mut lit := lookahead.lit
	for depth > 0 && tok != .eof {
		if tok == .key_fn {
			// A closure (`fn [caps] (params) { ... }`) introduces its own parameters, which
			// this flat pre-scan cannot track; be conservative and never skip a method whose
			// body contains one.
			return false
		}
		if tok == .lcbr {
			depth++
		} else if tok == .rcbr {
			depth--
		}
		if tok == .name {
			mut ahead := lookahead
			next := ahead.scan()
			// A binding position: `x :=` / `x =`, a `for ... in` loop variable, a name
			// introduced by `mut`/`for`, or a comma-list LHS that (together with the pending
			// run) terminates in `:=` / `=` / `in` (e.g. `for i, ch in s`).
			if next in [.decl_assign, .assign, .key_in] {
				bound[lit] = true
				for p in pending_comma {
					bound[p] = true
				}
				pending_comma = []string{}
			} else if next == .comma {
				pending_comma << lit
			} else if previous in [.key_mut, .key_for] {
				bound[lit] = true
				pending_comma = []string{}
			} else {
				// The name does not continue a binding LHS, so the pending comma-run was a
				// value list (e.g. call arguments), not a declaration.
				pending_comma = []string{}
			}
			// A receiver `R` of a method call `R.m(...)` or an indexed member `R.f[...]`
			// (`ctx.query['k']`) must be a defined value. Restricting to a trailing `(` / `[`
			// (not a bare `R.f` / `R.f < x`) avoids flagging `.sort(a.x < b.x)` comparison
			// closures. Only the base of an `a.b.c` chain is flagged (inner members have
			// `previous == .dot`).
			if previous != .dot && next == .dot
				&& lit !in bound && lit !in g.locals && lit !in g.imports {
				mut ahead2 := ahead
				if ahead2.scan() == .name {
					after := ahead2.scan()
					if after == .lpar || after == .lsbr {
						receivers << lit
					}
				}
			}
			previous = tok
			lookahead = ahead
			tok = next
			lit = lookahead.lit
			continue
		}
		previous = tok
		tok = lookahead.scan()
		lit = lookahead.lit
	}
	for r in receivers {
		if r in bound || r in g.locals || r in g.imports {
			continue
		}
		// Module-scope consts / globals are valid receivers (`long_months.index(...)`), but
		// their maps are module-qualified, so resolve `r` through the current module.
		ckey := fastc_constant_key(g.module_name, r)
		if ckey in g.constant_values || g.constant_types.contains(ckey) || ckey in g.public_constants {
			continue
		}
		builtin_key := fastc_constant_key('builtin', r)
		if builtin_key in g.constant_values || g.constant_types.contains(builtin_key)
			|| builtin_key in g.public_constants {
			continue
		}
		if fastc_global_key(g.module_name, r) in g.globals {
			continue
		}
		// A `__global` declared in ANOTHER module (`global_table` in v.ast, referenced from the
		// transformer) is still a valid receiver — globals are truly global.
		if _ := g.resolve_cross_module_global_type(r) {
			continue
		}
		if g.is_enum_type_name(r) {
			continue
		}
		if _ := g.resolve_declared_type_key(r) {
			continue
		}
		return true
	}
	return false
}

fn (mut g Parser) parse_defer() ! {
	g.next()
	mut is_function_defer := false
	if g.tok == .lpar {
		// `defer(fn)` stays active beyond the declaring lexical scope and runs only
		// when the function exits.
		g.next()
		if g.tok != .key_fn {
			return g.unsupported('unknown defer mode `${g.token_source()}`')
		}
		is_function_defer = true
		g.next()
		g.expect(.rpar)!
	}
	g.expect(.lcbr)!
	mut referenced_locals := []string{}
	if is_function_defer {
		referenced_locals = g.function_defer_referenced_locals()
	}
	previous_capture := g.capturing_defer
	previous_lines := g.captured_defer_lines.clone()
	mut saved_locals := map[string]FastcLocal{}
	if is_function_defer {
		for name in referenced_locals {
			local := g.locals[name] or { continue }
			if local.typ == 0 || flat.source_type_syntax(local.typ).c_function_pointer_hole() {
				continue
			}
			mut scope := g.local_scope_changes.len - 1
			for scope >= 0 && g.local_scope_changes[scope].name != name {
				scope--
			}
			if scope < 0 {
				// Loop headers and guards can install a binding outside the block stack.
				// Track it through the enclosing block without changing its value.
				g.set_scoped_local(name, local)
				scope = g.local_scope_changes.len - 1
			}
			// Function locals remain in scope at every exit. Nested locals need a
			// shared slot, populated only after their ordinary defers have run.
			if scope < 0 || g.local_scope_changes[scope].depth == 1 {
				continue
			}
			mut capture_name := g.local_scope_changes[scope].defer_capture
			if capture_name == '' {
				capture_name = g.temporary_name('defer_capture')
				g.function_defer_declarations << '${local.typ_text()} ${capture_name};'
				g.local_scope_changes[scope].defer_capture = capture_name
			}
			saved_locals[name] = local
			g.locals[name] = FastcLocal{
				...local
				c_name: capture_name
			}
		}
	}
	g.capturing_defer = true
	g.defer_depth++
	previous_defer_loop_base := g.defer_loop_base
	g.defer_loop_base = g.parsing_loop_labels.len
	g.captured_defer_lines = []string{}
	_ = g.parse_block_body()!
	block := g.captured_defer_lines.clone()
	g.defer_loop_base = previous_defer_loop_base
	g.defer_depth--
	g.capturing_defer = previous_capture
	g.captured_defer_lines = previous_lines.clone()
	for name, local in saved_locals {
		g.locals[name] = local
	}
	if is_function_defer {
		count := g.temporary_name('defer_count')
		g.function_defer_declarations << 'unsigned long long ${count} = 0;'
		g.write_line('${count}++;')
		g.function_defer_blocks << FastcFunctionDeferBlock{
			count: count
			lines: block
		}
		return
	}
	g.deferred_block_starts << g.deferred_lines.len
	// Locals of the deferred block (`defer { result := ... }`) get their own C scope where
	// the block is inlined, next to locals of the same name.
	g.deferred_lines << '{'
	for line in block {
		g.deferred_lines << line
	}
	g.deferred_lines << '}'
}

fn (g &Parser) function_defer_captures(start int) []string {
	mut lines := []string{}
	for change in g.local_scope_changes[start..] {
		if change.defer_capture != '' {
			local := g.locals[change.name]
			source := if local.c_name != '' {
				local.c_name
			} else {
				fastc_c_value_identifier(change.name)
			}
			lines << '${change.defer_capture} = ${source};'
		}
	}
	return lines
}

fn (mut g Parser) write_function_defer_captures(start int) {
	if g.function_defer_blocks.len > 0 {
		for line in g.function_defer_captures(start) {
			g.write_line(line)
		}
	}
}

fn (g &Parser) function_defer_referenced_locals() []string {
	mut names := []string{}
	mut seen := map[string]bool{}
	mut tok := g.tok
	mut lit := g.lit
	mut scan := g.s
	mut depth := 1
	for depth > 0 && tok != .eof {
		if tok == .lcbr {
			depth++
		} else if tok == .rcbr {
			depth--
			if depth == 0 {
				break
			}
		} else if tok == .name && lit in g.locals && !seen[lit] {
			seen[lit] = true
			names << lit
		}
		tok = scan.scan()
		lit = scan.lit
	}
	return names
}

fn (mut g Parser) write_deferred_blocks_from(first int) {
	for block_index := g.deferred_block_starts.len - 1; block_index >= first; block_index-- {
		line_start := g.deferred_block_starts[block_index]
		line_end := if block_index + 1 < g.deferred_block_starts.len {
			g.deferred_block_starts[block_index + 1]
		} else {
			g.deferred_lines.len
		}
		for line_index in line_start .. line_end {
			line := g.deferred_lines[line_index]
			if g.capturing_defer {
				// `or { return ... }` and other expression blocks are rendered into a
				// temporary line buffer. Keep the return-path cleanup in that buffer;
				// writing it straight to `out` would execute the defer before the
				// fallible expression, even when the error branch is not taken.
				g.captured_defer_lines << line
			} else {
				g.out.writeln(line)
			}
		}
	}
}

fn (mut g Parser) write_all_deferred_scopes() {
	if g.deferred_block_starts.len > 0 {
		g.write_deferred_blocks_from(0)
	}
	g.write_function_defer_captures(0)
	g.write_function_deferred_blocks()
}

fn (mut g Parser) write_function_deferred_blocks() {
	for block_index := g.function_defer_blocks.len - 1; block_index >= 0; block_index-- {
		block := g.function_defer_blocks[block_index]
		g.write_line('for (; ${block.count} > 0; ${block.count}--) {')
		for line in block.lines {
			if g.capturing_defer {
				g.captured_defer_lines << '\t' + line
			} else {
				g.out.writeln('\t' + line)
			}
		}
		g.write_line('}')
	}
}

fn (g &Parser) deferred_scopes_source() string {
	mut lines := []string{}
	for block_index := g.deferred_block_starts.len - 1; block_index >= 0; block_index-- {
		line_start := g.deferred_block_starts[block_index]
		line_end := if block_index + 1 < g.deferred_block_starts.len {
			g.deferred_block_starts[block_index + 1]
		} else {
			g.deferred_lines.len
		}
		for line_index in line_start .. line_end {
			lines << g.deferred_lines[line_index]
		}
	}
	if g.function_defer_blocks.len > 0 {
		lines << g.function_defer_captures(0)
	}
	for block_index := g.function_defer_blocks.len - 1; block_index >= 0; block_index-- {
		block := g.function_defer_blocks[block_index]
		lines << 'for (; ${block.count} > 0; ${block.count}--) {'
		lines << block.lines
		lines << '}'
	}
	return lines.join(' ')
}

fn (mut g Parser) parse_loop_block_body() !FastcLoopBlockResult {
	loop_label := if g.parsing_loop_labels.len > 0 { g.parsing_loop_labels.last() } else { '' }
	g.loop_labels << loop_label
	g.loop_defer_block_starts << g.deferred_block_starts.len
	g.loop_has_breaks << false
	terminates := g.parse_block_body()!
	has_reachable_break := g.loop_has_breaks.last()
	if g.loop_labels.len > 0 && g.loop_labels.last() != '' {
		g.write_line('${fastc_loop_continue_label(g.loop_labels.last())}:;')
	}
	g.loop_has_breaks.delete_last()
	g.loop_defer_block_starts.delete_last()
	g.loop_labels.delete_last()
	return FastcLoopBlockResult{
		terminates:          terminates
		has_reachable_break: has_reachable_break
	}
}

fn fastc_loop_break_label(label string) string {
	return '__vf_loop_${fastc_c_identifier(label)}_break'
}

fn fastc_loop_continue_label(label string) string {
	return '__vf_loop_${fastc_c_identifier(label)}_continue'
}

fn (g &Parser) loop_index_for_label(label string) ?int {
	if label == '' {
		return g.loop_labels.len - 1
	}
	for i := g.loop_labels.len - 1; i >= 0; i-- {
		if g.loop_labels[i] == label {
			return i
		}
	}
	return none
}

fn (mut g Parser) parse_match_statement() !bool {
	g.expect(.key_match)!
	// `read_expression` consumes `mut`, so retain it to keep branch smart-casts
	// bound to the boxed variant object instead of a detached value copy.
	subject_is_mut := g.tok == .key_mut
	subject := g.read_expression([token.Token.lcbr])!
	subject_type := fastc_normalize_inferred_type(g.last_expression_type)
	if subject == '' || subject_type == u32(0) {
		return g.unsupported('unverifiable match subject')
	}
	subject_tokens := g.last_expression.clone()
	smartcast_is_reference := subject_is_mut || flat.source_type_query(subject_type).has(.c_pointer_suffix)
	g.expect(.lcbr)!
	subject_name := g.temporary_name('match')
	subject_decl_type := g.declaration_c_type(subject_type, subject)
	g.write_line('${subject_decl_type} ${subject_name} = (${subject});')
	is_string := fastc_trim_pointer_type(g.underlying_alias_type(subject_type)) == flat.source_type_string
	// A sum type or interface subject dispatches on the boxed `_typ` tag; each
	// branch names a variant/implementer type. When the subject is a plain local,
	// the branch body sees it smart-cast to the matched concrete type.
	is_boxed := g.is_boxed_type(subject_type)
	boxed_access := if flat.source_type_query(subject_type).has(.c_pointer_suffix) {
		'->'
	} else {
		'.'
	}
	mut subject_local := ''
	if is_boxed && subject_tokens.len == 1 && subject_tokens[0].tok == .name && subject_tokens[0].lit in g.locals {
		subject_local = subject_tokens[0].lit
	} else if is_boxed && subject_tokens.len == 2 && subject_tokens[0].tok in [
		.key_mut,
		.amp,
	] && subject_tokens[1].tok == .name && subject_tokens[1].lit in g.locals {
		subject_local = subject_tokens[1].lit
	}
	mut subject_member_path := ''
	mut member_start := 0
	if subject_tokens.len > 0 && subject_tokens[0].tok in [.key_mut, .amp] {
		// `match mut sym.info { … }`: the leading `mut` renders as `&`/`mut`, so start
		// the member-chain scan after it.
		member_start = 1
	}
	if is_boxed && subject_local == '' {
		if path := fastc_indexed_member_chain_path(subject_tokens[member_start..]) {
			subject_member_path = path
		}
	}
	// The boxed member itself, which an assignment to the narrowed member writes.
	mut subject_member_source := ''
	mut subject_member_type := u32(0)
	if subject_member_path != '' {
		subject_member_source = g.render_member_receiver(subject_tokens[member_start..]) or { '' }
		subject_member_type = fastc_normalize_inferred_type(g.infer_expression_type(subject_tokens[member_start..]) or {
			u32(0)
		})
	}
	mut branch_index := 0
	mut all_terminate := true
	mut has_else := false
	mut handled_cases := map[string]bool{}
	g.skip_semicolons()
	for g.tok != .rcbr {
		if g.tok == .eof {
			return g.unsupported('unfinished match statement')
		}
		is_else := g.tok == .key_else
		has_else = has_else || is_else
		mut values := []string{}
		mut values_are_conditions := []bool{}
		mut variant_types := []u32{}
		if is_else {
			g.next()
		} else if is_boxed {
			for {
				variant_key := g.read_match_type_key() or {
					return g.unsupported('match type value')
				}
				variant_cname := fastc_c_declared_type_name(variant_key)
				if variant_cname in handled_cases {
					return g.unsupported('duplicate match case `${variant_cname}`')
				}
				handled_cases[variant_cname] = true
				variant_types << flat.source_type_id(variant_cname)
				values << '${subject_name}${boxed_access}_typ == __v_typeid_${variant_cname}'
				if g.tok != .comma {
					break
				}
				g.next()
			}
		} else {
			for {
				mut value := ''
				mut value_tokens := []FastcExpressionToken{}
				mut case_key := ''
				mut value_is_condition := false
				if g.tok == .dot {
					g.next()
					if g.tok != .name && !g.tok.is_keyword() {
						return g.unsupported('match enum value')
					}
					value = '${flat.source_type_name(fastc_trim_pointer_type(subject_type))}__${g.lit}'
					g.next()
				} else {
					value = g.read_expression([token.Token.comma, token.Token.lcbr, token.Token.dotdot,
						token.Token.ellipsis])!
					if value == '' {
						return g.unsupported('empty match branch value')
					}
					value_tokens = g.last_expression.clone()
					if g.tok in [.dotdot, .ellipsis] {
						start := value
						start_key := g.normalized_match_case_key(value_tokens, start)
						g.next()
						finish := g.read_expression([token.Token.comma, token.Token.lcbr])!
						finish_tokens := g.last_expression.clone()
						case_key = 'range:${start_key}..${g.normalized_match_case_key(finish_tokens, finish)}'
						value = '((${subject_name}) >= (${start}) && (${subject_name}) <= (${finish}))'
						value_is_condition = true
					}
				}
				if case_key == '' {
					case_key = g.normalized_match_case_key(value_tokens, value)
				}
				if case_key in handled_cases {
					return g.unsupported('duplicate match case `${value}`')
				}
				handled_cases[case_key] = true
				values << value
				values_are_conditions << value_is_condition
				if g.tok != .comma {
					break
				}
				g.next()
			}
		}
		g.expect(.lcbr)!
		if is_else {
			g.write_line('else {')
		} else {
			mut conditions := []string{}
			for value_index, value in values {
				if is_boxed || (value_index < values_are_conditions.len && values_are_conditions[value_index]) {
					conditions << '(${value})'
				} else if is_string {
					conditions << 'builtin__string_eq(${subject_name}, ${value})'
				} else {
					conditions << '((${subject_name}) == (${value}))'
				}
			}
			prefix := if branch_index == 0 { 'if' } else { 'else if' }
			g.write_line('${prefix} (${conditions.join(' || ')}) {')
		}
		g.indent++
		mut smartcast_saved := FastcLocal{}
		mut member_smartcast_saved := FastcMemberSmartcast{}
		mut had_member_smartcast := false
		mut member_smartcast_active := false
		common_numeric_type := fastc_match_common_numeric_variant(variant_types)
		mut array_variant_count := 0
		if variant_types.len > 1 {
			// Keep this scan within the FastC self-hosting subset used by PGO training.
			for variant_type in variant_types {
				if flat.source_type_query(variant_type).has(.c_array_prefix) {
					array_variant_count++
				}
			}
		}
		// Several struct variants in one arm (`FnTypeDecl, AliasTypeDecl { node.type_pos }`)
		// may only read fields common to all of them, which V lays out compatibly, so a
		// plain-local subject narrows through the first variant — mirroring the member-chain
		// smart-cast below.
		struct_multi_variant := variant_types.len > 1 && common_numeric_type == 0 && array_variant_count == 0
		smartcast_active := is_boxed && !is_else && (variant_types.len == 1 || common_numeric_type != 0) && subject_local != ''
		if smartcast_active {
			variant_cname := if common_numeric_type != 0 {
				flat.source_type_name(common_numeric_type)
			} else {
				flat.source_type_name(variant_types[0])
			}
			// The payload is boxed as its C output type (a V `int` is 64 bits wide); the
			// narrowed local keeps the V type.
			variant_c_type := fastc_output_c_type(variant_cname)
			smartcast_value := if smartcast_is_reference {
				'(${variant_c_type} *)${subject_name}${boxed_access}_object'
			} else if common_numeric_type != 0 {
				fastc_match_multi_variant_value(subject_name, boxed_access, variant_types, common_numeric_type)
			} else {
				'*(${variant_c_type} *)${subject_name}${boxed_access}_object'
			}
			// The narrowed value is stored in a UNIQUELY named C temporary (not a shadow of the
			// subject's own C name), so a `defer` body — rendered at function scope and emitted
			// at each return, including inside this arm — still binds the original subject.
			shadow_name := g.temporary_name('match_cast')
			shadow_type := if smartcast_is_reference {
				variant_cname + '*'
			} else {
				variant_cname
			}
			shadow_c_type := if smartcast_is_reference {
				variant_c_type + '*'
			} else {
				variant_c_type
			}
			g.write_line('${shadow_c_type} ${shadow_name} = ${smartcast_value};')
			smartcast_saved = g.locals[subject_local] or { FastcLocal{} }
			origin_source := if smartcast_saved.smartcast_origin_source != '' {
				smartcast_saved.smartcast_origin_source
			} else {
				g.local_c_name(subject_local)
			}
			g.locals[subject_local] = FastcLocal{
				is_mut:                        smartcast_saved.is_mut
				is_reference:                  smartcast_is_reference
				typ:                           flat.source_type_id(shadow_type)
				c_name:                        shadow_name
				smartcast_origin_type:         if smartcast_saved.smartcast_origin_type != u32(0) {
					smartcast_saved.smartcast_origin_type
				} else {
					smartcast_saved.typ
				}
				smartcast_origin_is_reference: smartcast_saved.original_is_reference()
				smartcast_origin_source:       origin_source
			}
		}
		// A single-variant branch narrows the member to that variant; a branch listing
		// several struct variants may only read fields common to all of them, which V lays
		// out compatibly, so reading through the first variant (or the shared `array`
		// layout for array variants) is correct.
		member_smartcast_type := flat.source_type_id(if variant_types.len == 1 {
			flat.source_type_name(variant_types[0])
		} else if variant_types.len > 1 && array_variant_count == variant_types.len {
			'array'
		} else if variant_types.len > 1 && common_numeric_type == 0 {
			flat.source_type_name(variant_types[0])
		} else if common_numeric_type != 0 {
			flat.source_type_name(common_numeric_type)
		} else {
			''
		})
		projection_path := if subject_member_path != '' {
			subject_member_path
		} else if struct_multi_variant {
			subject_local
		} else {
			''
		}
		if is_boxed && !is_else && member_smartcast_type != 0 && projection_path != '' {
			member_smartcast_name := g.temporary_name('smartcast_member')
			member_c_type := fastc_output_c_type(flat.source_type_name(member_smartcast_type))
			g.write_line('${member_c_type} *${member_smartcast_name} = (${member_c_type} *)${subject_name}${boxed_access}_object;')
			member_smartcast_saved = g.member_smartcasts[projection_path] or {
				FastcMemberSmartcast{}
			}
			had_member_smartcast = projection_path in g.member_smartcasts
			pointer := if smartcast_is_reference {
				'((${member_c_type} *)${subject_name}${boxed_access}_object)'
			} else {
				member_smartcast_name
			}
			mut view_type, mut view_source := g.narrowed_member_view(member_smartcast_type,
				u32(0), pointer)
			if common_numeric_type != 0 {
				// Numeric variants of different widths are read as their common type.
				view_type = common_numeric_type
				view_source = fastc_match_multi_variant_value(subject_name, boxed_access,
					variant_types, common_numeric_type)
			}
			g.member_smartcasts[projection_path] = FastcMemberSmartcast{
				typ:            view_type
				source:         view_source
				variants:       if struct_multi_variant {
					flat.TypeTextList{ ids: variant_types.clone() }
				} else {
					flat.TypeTextList{}
				}
				tag_source:     '${subject_name}${boxed_access}_typ'
				object_source:  '${subject_name}${boxed_access}_object'
				// A grouped arm keeps a plain local boxed: an `is` test inside it
				// inspects the local itself, not the first variant's view.
				subject_source: if subject_member_source == '' && struct_multi_variant && subject_local != '' {
					g.local_c_name(subject_local)
				} else {
					subject_member_source
				}
				subject_type:   if subject_member_source == '' && struct_multi_variant && subject_local != '' {
					fastc_normalize_inferred_type(subject_type)
				} else {
					subject_member_type
				}
			}
			member_smartcast_active = true
		}
		terminates := g.parse_block_body()!
		if smartcast_active {
			g.locals[subject_local] = smartcast_saved
		}
		if member_smartcast_active {
			if had_member_smartcast && projection_path in g.member_smartcasts {
				g.member_smartcasts[projection_path] = member_smartcast_saved
			} else {
				g.member_smartcasts.delete(projection_path)
			}
		}
		if !terminates {
			all_terminate = false
		}
		g.indent--
		g.write_line('}')
		branch_index++
	}
	g.next()
	g.skip_semicolons()
	return has_else && all_terminate
}

// read_match_type_key reads a type-name match branch value (`Dog`, `mod.Type`,
// `int`, or `[]T`) and resolves it to the type-id suffix / smart-cast C spelling
// used for sum-type / interface dispatch.
fn (mut g Parser) read_match_type_key() ?string {
	if g.tok == .lsbr {
		// `[]T` dynamic-array variant. Its boxed id and smart-cast type are the
		// composite spelling `Array_<elem>`; register it so the type gets a typedef
		// and a `__v_typeid_`.
		g.next()
		if g.tok != .rsbr {
			return none
		}
		g.next()
		element_key := g.read_match_type_key() or { return none }
		array_c := fastc_array_c_type(fastc_c_declared_type_name(element_key))
		fastc_register_composite_type(flat.source_type_id(array_c), mut g.composite_types)
		return array_c
	}
	if g.tok != .name {
		return none
	}
	first := g.lit
	g.next()
	if first == 'map' && g.tok == .lsbr {
		// `map[K]V` variant → composite `Map_<K>_<V>`, registered like `[]T`.
		g.next()
		key_key := g.read_match_type_key() or { return none }
		if g.tok != .rsbr {
			return none
		}
		g.next()
		value_key := g.read_match_type_key() or { return none }
		map_c := fastc_map_c_type(fastc_c_declared_type_name(key_key), fastc_c_declared_type_name(value_key))
		fastc_register_composite_type(flat.source_type_id(map_c), mut g.composite_types)
		return map_c
	}
	if g.tok == .dot {
		g.next()
		if g.tok != .name {
			return none
		}
		type_name := g.lit
		g.next()
		module_name := g.imports[first] or { first }
		return fastc_type_key(module_name, type_name)
	}
	if key := g.resolve_declared_type_key(first) {
		return flat.source_type_name(key)
	}
	// A primitive variant (`int`, `bool`, ...) is not a declared type; its own
	// spelling is the type-id suffix and the smart-cast C type.
	if fastc_primitive_c_type(first) != none {
		return first
	}
	return none
}

// value_lead_token returns the first token of the value at the current token after any opening
// parentheses: `.dot` for `((.member))`, `.key_if` for `(if c { .a } else { .b })`. It reads ahead
// on a copy of the scanner and leaves the parser where it was.
fn (g &Parser) value_lead_token() token.Token {
	if g.tok != .lpar {
		return g.tok
	}
	mut lookahead := g.s
	for {
		next := lookahead.scan()
		if next != .lpar {
			return next
		}
	}
	return g.tok
}

// fastc_value_lead_needs_expected_type reports whether a value led by lead (see value_lead_token)
// reads enum shorthands that only an expected type names: the shorthand itself, or an if or match
// whose branches may be shorthands.
fn fastc_value_lead_needs_expected_type(lead token.Token) bool {
	return lead in [.dot, .key_if, .key_match]
}

fn (mut g Parser) parse_return() !bool {
	previous_allows_nil := g.allows_nil_local_assignment
	g.allows_nil_local_assignment = !g.return_type_is_function && g.nil_type_is_allowed(g.return_type)
	defer { g.allows_nil_local_assignment = previous_allows_nil }

	g.next()
	if g.tok == .name && g.lit == 'sql' && 'sql' !in g.locals {
		mut lookahead := g.s
		if lookahead.scan() == .name {
			return g.parse_orm_sql_select_return()
		}
	}
	if g.tok == .dollar {
		mut lookahead := g.s
		if lookahead.scan() == .name {
			if lookahead.lit == 'veb' {
				return g.parse_veb_html_return()
			}
			if lookahead.lit == 'html' {
				return g.unsupported('`\$html` templates are not supported by the FastC backend')
			}
		}
	}
	if g.tok == .semicolon && g.return_type !in [u32(0), flat.source_type_void, fastc_type_option,
		fastc_type_result] {
		mut probe := g.s
		if probe.scan() !in [.rcbr, .eof] { g.next() }
	}
	if g.tok == .semicolon || g.tok == .rcbr {
		g.consume_statement_end()
		g.write_all_deferred_scopes()
		g.write_line(if g.in_main {
			'return 0;'
		} else if g.return_type in [fastc_type_option, fastc_type_result] {
			'return (${g.return_type_text()}){0};'
		} else {
			'return;'
		})
		return true
	}
	if g.selfhost && (fastc_trim_pointer_type(g.return_type) == fastc_type_multi_return || (g.return_type in [
		fastc_type_option,
		fastc_type_result,
	] && g.option_return_type == fastc_type_multi_return)) {
		mut values := []string{}
		mut value_types := []u32{}
		previous_expected_type_source_id := g.expected_expression_type

		for {
			g.expected_expression_type = (if values.len < g.return_types.ids.len {
				g.return_types.ids[values.len]
			} else {
				u32(0)
			})
			g.allows_nil_local_assignment = g.nil_type_is_allowed(g.expected_expression_type)
				&& !(values.len < g.return_types_are_functions.len && g.return_types_are_functions[values.len])
			value := g.read_expression([token.Token.comma, token.Token.semicolon, token.Token.rcbr])!
			if value == '' {
				return g.unsupported('empty multi-return value')
			}
			values << value
			value_types << fastc_normalize_inferred_type(g.last_expression_type)
			if g.tok != .comma {
				break
			}
			g.next()
		}
		g.expected_expression_type = previous_expected_type_source_id
		g.consume_statement_end()
		mut evaluated_values := []string{cap: values.len}
		for i, value in values {
			if !g.has_deferred_blocks() {
				evaluated_values << value
				continue
			}
			temporary := g.temporary_name('return')
			declaration_type := g.declaration_c_type(value_types[i], value)
			g.write_line('${declaration_type} ${temporary} = (${value});')
			evaluated_values << temporary
		}
		g.write_all_deferred_scopes()
		if g.return_type in [fastc_type_option, fastc_type_result] && values.len == 1 && value_types[0] == g.return_type {
			g.write_line('return ${evaluated_values[0]};')
			return true
		}
		if g.return_type == fastc_type_result && values.len == 1 && fastc_trim_pointer_type(value_types[0]) == fastc_type_ierror {
			g.write_line('return (__v_result){.err=${evaluated_values[0]}, .state=1};')
			return true
		}
		multi_value := if values.len == 1 && value_types[0] == fastc_type_multi_return {
			evaluated_values[0]
		} else {
			mut packed_values := []string{cap: values.len}
			for i, value in evaluated_values {
				packed_values << g.multi_return_component(value, value_types[i], i)
			}
			'${fastc_multi_return_literal(packed_values)}'
		}
		if g.return_type in [fastc_type_option, fastc_type_result] {
			g.write_line('return ${g.option_success_expression(g.return_type, flat.source_type_id('MultiReturn'), multi_value)};')
		} else {
			g.write_line('return ${multi_value};')
		}
		return true
	}
	previous_expected_type_source_id_2 := g.expected_expression_type

	// Outside the compiler's own sources the return type is set only for a value that may hold
	// enum shorthands (`return .member`, `return if c { .a } else { .b }`, a match, each also in
	// parentheses); other returned values keep reading without one.
	if g.selfhost || fastc_value_lead_needs_expected_type(g.value_lead_token()) {
		g.expected_expression_type = (if g.return_type in [fastc_type_option, fastc_type_result] && g.option_return_type !in [
			u32(0),
			fastc_type_multi_return,
		] {
			g.option_return_type
		} else {
			g.return_type
		})
	}
	g.allows_nil_local_assignment = !g.return_type_is_function && g.nil_type_is_allowed(g.expected_expression_type)
	mut expression := g.read_expression([token.Token.semicolon, token.Token.rcbr])!
	g.expected_expression_type = previous_expected_type_source_id_2
	mut actual_type := g.last_expression_type
	if g.selfhost && g.return_type == u32(0) {
		g.consume_statement_end()
		g.write_return_expression(expression, actual_type)
		return true
	}
	contextual_return_type := if g.return_type in [fastc_type_option, fastc_type_result] && g.option_return_type != u32(0) {
		g.option_return_type
	} else {
		g.return_type
	}
	if g.selfhost && flat.source_type_query(contextual_return_type).has(.c_pointer_suffix) && g.last_expression.len == 1
		&& g.last_expression[0].tok == .name {
		if local := g.locals[g.last_expression[0].lit] {
			storage_type := fastc_normalize_inferred_type(local.typ)
			if local.is_reference && (storage_type == contextual_return_type
				|| g.underlying_alias_type(storage_type) == g.underlying_alias_type(contextual_return_type)
				|| g.should_box_variant(fastc_trim_pointer_type(contextual_return_type), storage_type)) {
				// A mutable parameter or narrowed interface stores the borrowed object
				// by pointer. Preserve that storage when the return also expects a pointer.
				expression = g.render_call_argument_expression(g.last_expression, contextual_return_type) or {
					expression
				}
				actual_type = contextual_return_type
			}
		}
	}
	if g.selfhost && actual_type == 0 && g.last_expression.len == 2 && g.last_expression[0].tok == .dot && g.last_expression[1].tok == .name && g.declared_kinds[g.semantic_type_key(contextual_return_type)] == .enum_ {
		expression = '${flat.source_type_name(fastc_trim_pointer_type(contextual_return_type))}__${g.last_expression[1].lit}'
		actual_type = contextual_return_type
	}
	if g.selfhost && flat.source_type_query(g.underlying_alias_type(contextual_return_type)).has(.c_fixed_array_prefix)
		&& !fastc_is_pointer_type(contextual_return_type) && g.fixed_array_uses_raw_storage(g.last_expression) {
		// A struct-field/global/`__global` fixed array is stored as a raw C array, but the
		// by-value return type is the `struct { T data[N]; }` wrapper; copy the raw array into
		// its `.data` so the value can be returned.
		expression = '({ ${flat.source_type_name(contextual_return_type)} __vf_fixed_ret; memcpy(__vf_fixed_ret.data, ${expression}, sizeof(__vf_fixed_ret.data)); __vf_fixed_ret; })'
		actual_type = contextual_return_type
	}
	if g.selfhost && flat.source_type_query(actual_type).has(.c_pointer_suffix) && !flat.source_type_query(g.return_type).has(.c_pointer_suffix) && g.return_type == fastc_trim_pointer_type(actual_type) {
		// A member smart-cast (`match x { Variant { return x } }`) yields a pointer to the
		// concrete variant; a by-value return must dereference it.
		expression = '*(${expression})'
		actual_type = g.return_type
	}
	// The pointer a `?&T`/`!&T` function returns is its payload.
	wraps_payload := g.return_type in [fastc_type_option, fastc_type_result]
	returned_pointer_type := if wraps_payload { g.option_return_type } else { g.return_type }
	if g.selfhost && flat.source_type_query(returned_pointer_type).has(.c_pointer_suffix)
		&& (actual_type == returned_pointer_type || (wraps_payload && fastc_is_pointer_type(actual_type)))
		&& g.last_expression.len == 2 && g.last_expression[0].tok == .amp && g.last_expression[1].tok == .name {
		// A pointer returned from a V local escapes the function. Taking its C address
		// directly leaves a dangling stack pointer (for example `return &pool` in
		// sync.pool.new_pool_processor), so copy the local into heap-backed storage.
		local_name := g.last_expression[1].lit
		if local := g.locals[local_name] {
			if !local.is_reference {
				local_type := fastc_normalize_inferred_type(local.typ)
				temporary := g.temporary_name('return_reference')
				pointer_text := if wraps_payload {
					fastc_output_c_type(flat.source_type_name(actual_type))
				} else {
					g.return_type_text()
				}
				expression = '({ ${flat.source_type_name(local_type)} ${temporary} = (${g.local_c_name(local_name)}); (${pointer_text})v_fastc_heap_copy(&${temporary}, sizeof(${flat.source_type_name(local_type)})); })'
			}
		}
	}
	if g.selfhost && g.return_type !in [fastc_type_option, fastc_type_result, fastc_type_multi_return] && g.should_box_variant(g.return_type, actual_type) {
		// A concrete variant returned where the function's boxed sum type is expected
		// (`fn () Expr { return ArrayInit{...} }`) must be boxed, exactly as the interface
		// and assignment paths do; otherwise the variant struct is returned raw.
		expression = g.interface_value_expression(g.return_type, actual_type, expression)
		actual_type = g.return_type
	}
	if g.selfhost && g.return_type !in [fastc_type_option, fastc_type_result, fastc_type_multi_return] && g.declared_kinds[g.semantic_type_key(g.return_type)] != .interface_ && !fastc_types_share_lowering_representation(actual_type, g.return_type) && !g.selfhost_types_share_lowering_representation(actual_type, g.return_type) {
		actual_type = g.return_type
	}
	if g.selfhost && g.declared_kinds[g.semantic_type_key(g.return_type)] == .interface_ && g.declared_kinds[g.semantic_type_key(actual_type)] != .interface_ {
		expression = g.interface_value_expression(g.return_type, actual_type, expression)
		actual_type = g.return_type
	}
	if g.return_type == fastc_type_option && fastc_trim_pointer_type(actual_type) == fastc_type_ierror
		&& fastc_trim_pointer_type(g.option_return_type) != fastc_type_ierror
		&& g.declared_kinds[g.semantic_type_key(g.option_return_type)] != .interface_
		&& !g.should_box_variant(g.option_return_type, actual_type) {
		return g.unsupported('an Option cannot carry an error as its failure state')
	}
	if g.selfhost && g.return_type == fastc_type_result && fastc_trim_pointer_type(actual_type) != fastc_type_ierror
		&& g.returns_error_value(actual_type) {
		// `return MyError{}` in a `!T` function returns that error, not a `T`.
		expression = g.interface_value_expression(flat.source_type_id('IError'), actual_type, expression)
		actual_type = flat.source_type_id('IError')
	}
	if g.selfhost && g.return_type == fastc_type_result && fastc_trim_pointer_type(actual_type) == fastc_type_ierror {
		expression = '(__v_result){.err=${expression}, .state=1}'
		actual_type = g.return_type
	} else if g.selfhost && g.return_type in [fastc_type_option, fastc_type_result] && actual_type !in [
		fastc_type_option,
		fastc_type_result,
	] && fastc_typed_option_payload(actual_type) == none {
		mut payload_type := fastc_normalize_inferred_type(actual_type)
		if g.option_return_type != u32(0) && payload_type != g.option_return_type
			&& fastc_is_numeric_expression_type(payload_type)
			&& fastc_is_numeric_expression_type(g.option_return_type) {
			// `return 5` in a `!f64` function: the caller reads the payload as the declared
			// type, so it is boxed as that type, which converts the value.
			payload_type = g.option_return_type
		}
		if g.option_return_type != u32(0) && (g.should_box_variant(g.option_return_type, payload_type) || ((g.option_return_type == fastc_type_ierror || g.declared_kinds[g.semantic_type_key(g.option_return_type)] == .interface_) && g.declared_kinds[g.semantic_type_key(payload_type)] != .interface_)) {
			expression = g.interface_value_expression(g.option_return_type, payload_type, expression)
			payload_type = g.option_return_type
		}
		expression = g.option_success_expression(g.return_type, payload_type, expression)
		actual_type = g.return_type
	}
	g.consume_statement_end()
	g.write_return_expression(expression, actual_type)
	return true
}

// returns_error_value reports whether a value of `actual_type`, returned from the current
// `!T` function, is its error: a struct implementing IError (`msg` and `code`, its own or
// through an embedded `Error`) that is not assignable to the success type `T`.
fn (g &Parser) returns_error_value(actual_type u32) bool {
	value_layout := g.underlying_alias_type(fastc_normalize_inferred_type(actual_type))
	payload_layout := g.underlying_alias_type(fastc_normalize_inferred_type(g.option_return_type))
	// Preserve pointer conversions before reducing types to their method-bearing structs.
	if payload_layout == flat.source_type_voidptr && fastc_is_pointer_type(value_layout) {
		return false
	}
	value_type := fastc_trim_pointer_type(value_layout)
	if value_type == 0 || g.declared_kinds[g.semantic_type_key(value_type)] != .struct_ {
		return false
	}
	payload_type := fastc_trim_pointer_type(payload_layout)
	// IError is an intrinsic C struct rather than a source-level interface declaration.
	if payload_type == value_type || payload_type == fastc_type_ierror
		|| g.sumtype_has_variant(payload_type, value_type)
		|| g.result_payload_interface_accepts(payload_type, value_type) {
		return false
	}
	msg_key, _ := g.resolve_method(value_type, 'msg')
	code_key, _ := g.resolve_method(value_type, 'code')
	return msg_key in g.functions && code_key in g.functions
}

// result_payload_interface_accepts checks the complete interface shape before an
// IError implementer is classified as a failure instead of a successful payload.
fn (g &Parser) result_payload_interface_accepts(payload_type u32, value_type u32) bool {
	payload_key := g.semantic_type_key(payload_type)
	if g.declared_kinds[payload_key] != .interface_ {
		return false
	}
	prefix := flat.source_type_name(payload_key) + '.'
	for method_key, signature in g.functions {
		if !method_key.starts_with(prefix) || signature.parameter_types.ids.len == 0
			|| signature.parameter_types.ids[0] != payload_type {
			continue
		}
		candidate_key, _ := g.resolve_method(value_type, method_key.all_after_last('.'))
		candidate := g.functions[candidate_key] or { return false }
		if !fastc_interface_method_signatures_match(signature, candidate) {
			return false
		}
	}
	for field_key, required in g.interface_fields {
		if !field_key.starts_with(prefix) {
			continue
		}
		actual := g.interface_implementation_field(value_type, flat.source_type_name(g.semantic_type_key(value_type)),
			required.name) or { return false }
		if actual.typ != required.typ || (required.is_mutable && !actual.is_mutable) {
			return false
		}
	}
	return true
}

fn (mut g Parser) write_return_expression(expression string, expression_type_source_id u32) {
	if !g.has_deferred_blocks() {
		g.write_line('return ${expression};')
		return
	}
	temporary := g.temporary_name('return')
	declaration_type := g.declaration_c_type(expression_type_source_id, expression)
	g.write_line('${declaration_type} ${temporary} = (${expression});')
	g.write_all_deferred_scopes()
	g.write_line('return ${temporary};')
}

fn (g &Parser) has_deferred_blocks() bool {
	return g.deferred_block_starts.len > 0 || g.function_defer_blocks.len > 0
}

fn (g &Parser) interface_value_expression(interface_type_source_id u32, actual_type_source_id u32, expression string) string {
	interface_type := flat.source_type_name(interface_type_source_id)
	if flat.source_type_query(interface_type_source_id).has(.c_pointer_suffix) {
		if expression.trim_space() == 'NULL' || actual_type_source_id == flat.source_type_nil {
			return 'NULL'
		}
		if actual_type_source_id == interface_type_source_id {
			return expression
		}
		value_type := flat.source_type_syntax(interface_type_source_id).c_pointer_base()
		value := g.interface_value_expression(value_type, actual_type_source_id, expression)
		return '({ ${flat.source_type_name(value_type)} __vf_iface_ref = (${value}); (${interface_type})v_fastc_heap_copy(&__vf_iface_ref, sizeof(${flat.source_type_name(value_type)})); })'
	}
	actual_layout := g.underlying_alias_type(actual_type_source_id)
	if interface_type in g.sum_types && (actual_layout == interface_type_source_id
		|| actual_layout == g.underlying_alias_type(interface_type_source_id)) {
		// A sum value already carries its concrete variant tag and payload; an alias of a
		// sum type (`type Alias = Type`) shares its layout.
		return expression
	}
	actual_interface := fastc_trim_pointer_type(actual_layout)
	if g.declared_kinds[g.semantic_type_key(interface_type_source_id)] == .interface_
		&& g.declared_kinds[g.semantic_type_key(actual_interface)] == .interface_ {
		value := if flat.source_type_query(actual_type_source_id).has(.c_pointer_suffix) {
			'*(${expression})'
		} else {
			expression
		}
		if actual_interface == interface_type_source_id {
			return value
		}
		return '({ ${flat.source_type_name(actual_interface)} __vf_iface_value = (${value}); (${interface_type}){._object=__vf_iface_value._object, ._typ=__vf_iface_value._typ}; })'
	}
	// Normalize so a boxed primitive literal (`Any(42)`) gets a concrete C type and
	// a matching `__v_typeid_int` rather than the pseudo type `integer literal`.
	// Preserve a declared alias when it is itself a direct sum-type variant. For
	// example, `Expr(EmptyExpr(0))` must carry `__v_typeid_EmptyExpr`, not the tag
	// of EmptyExpr's underlying `u8`, or `expr is EmptyExpr` will never match.
	normalized_actual := fastc_normalize_inferred_type(actual_type_source_id)
	actual_variant := fastc_trim_pointer_type(normalized_actual)
	normalized := if flat.source_type_name(fastc_trim_pointer_type(interface_type_source_id)) in g.sum_types && g.sumtype_has_variant(interface_type_source_id, actual_variant) {
		normalized_actual
	} else {
		g.underlying_alias_type(normalized_actual)
	}
	actual_base := flat.source_type_name(fastc_trim_pointer_type(normalized))
	actual_key := g.semantic_type_key(normalized)
	object := if fastc_is_pointer_type(normalized) {
		if expression.trim_space().starts_with('&') {
			'v_fastc_interface_box((const void*)(${expression}), sizeof(${actual_base}))'
		} else {
			'(void*)(${expression})'
		}
	} else {
		fastc_box_expression(actual_base, expression)
	}
	return '(${interface_type}){._object=${object}, ._typ=__v_typeid_${fastc_c_declared_type_name(flat.source_type_name(actual_key))}}'
}

// parse_lock_statement lowers a `lock`/`rlock` statement to a plain scoped block.
// FastC performs no real locking (its `shared` fields are ordinary members), so
// the lock targets are skipped and the body runs directly.
fn (mut g Parser) parse_lock_statement() !bool {
	g.next() // consume `lock`/`rlock`
	for g.tok != .lcbr && g.tok != .eof {
		g.next()
	}
	if g.tok != .lcbr {
		return g.unsupported('`lock` without a block')
	}
	g.next() // consume `{`
	g.write_line('{')
	g.indent++
	outer_locals := g.locals.clone()
	terminates := g.parse_block_body()!
	g.locals = outer_locals.clone()
	g.indent--
	g.write_line('}')
	return terminates
}

fn (mut g Parser) parse_mutable_declaration() ! {
	g.next()
	mut is_static := false
	if g.tok == .key_static {
		is_static = true
		g.next()
	}
	mut is_volatile := false
	if g.selfhost && g.tok == .key_volatile {
		mut look := g.s
		if look.scan() == .name {
			is_volatile = true
			g.next()
		}
	}
	if g.tok != .name && !g.tok.is_keyword() {
		return g.unsupported('mutable declaration')
	}
	name := g.lit
	g.next()
	if g.selfhost && g.tok == .comma {
		if is_volatile {
			return g.unsupported('parallel volatile declarations')
		}
		g.parse_parallel_assignment([name], true, true)!
		return
	}
	if g.tok != .decl_assign {
		return g.unsupported('`mut` statement without `:=`')
	}
	g.parse_declaration_after_name(name, true, is_static, is_volatile)!
}

fn (mut g Parser) parse_simple_statement() ! {
	mut written_name := ''
	defer {
		if written_name != '' {
			g.end_indexed_member_narrowing(written_name)
		}
	}
	if g.tok == .key_assert {
		return g.parse_assert_statement()
	}
	if g.tok in [.name, .key_module, .key_type]
		|| (g.tok == .key_shared && g.shared_token_is_identifier(.unknown)) {
		name := g.lit
		global_key := if name in g.locals { '' } else { g.unqualified_global_key(name) or { '' } }
		is_global := global_key in g.globals
		statement_local := g.locals[name] or { FastcLocal{} }
		is_known_local := name in g.locals
		c_target := if is_global {
			g.globals[global_key]
		} else if local := g.locals[name] {
			if local.smartcast_origin_type != u32(0) {
				if local.original_is_reference() {
					'(*${local.smartcast_origin_source})'
				} else {
					local.smartcast_origin_source
				}
			} else if local.is_reference {
				'(*${g.local_c_name(name)})'
			} else {
				g.local_c_name(name)
			}
		} else {
			fastc_c_value_identifier(name)
		}
		g.next()
		if g.tok.is_assignment() || g.tok in [.inc, .dec] {
			written_name = name
		}
		if g.source_has_packed && name in ['print', 'println'] && g.tok == .lpar {
			mut probe := g.s
			if probe.scan() == .name {
				if array := g.packed_local(probe.lit) {
					mut end := probe
					next := end.scan()
					if next == .rpar || (next == .dot && end.scan() == .name && end.lit == 'str'
						&& end.scan() == .lpar && end.scan() == .rpar && end.scan() == .rpar) {
						base := g.packed_base(probe.lit)
						signed := flat.source_type_name(array.elem)[0] == `i`
						g.s = end
						g.next()
						g.consume_statement_end()
						g.write_line('vfp_print_array(${base}.data, ${array.len}, ${array.bits}, ${int(signed)}, ${int(name == 'println')});')
						return
					}
				}
				if info := g.packed_wide_operand(probe.lit, probe) {
					g.next()
					value, comparison := g.packed_wide_value(info)!
					g.expect(.rpar)!
					g.consume_statement_end()
					signed := flat.source_type_name(info.elem)[0] == `i`
					if comparison {
						g.write_line('fputs(${value} ? "true" : "false", stdout);')
						if name == 'println' { g.write_line('fputc(10, stdout);') }
					} else {
						g.write_line('vfp_print(${value}, ${info.bits}, ${int(signed)}, ${int(name == 'println')});')
					}
					return
				}
			}
		}
		if g.source_has_packed && is_known_local && statement_local.packed_elem != 0
			&& (g.tok in [.inc, .dec] || (g.tok.is_assignment() && g.tok != .decl_assign)) {
			return g.packed_scalar_update(c_target, statement_local)
		}
		if g.source_has_packed && g.tok == .lsbr {
			if info := g.packed_local(name) { return g.packed_update(name, c_target, info) }
		}
		if g.source_has_packed && g.tok == .dot && is_known_local {
			mut probe := g.s
			if probe.scan() == .name {
				field := probe.lit
				if info := g.packed_field(name, field) {
					if probe.scan() == .lsbr {
						g.next()
						g.next()
						return g.packed_update(name, c_target + '.' + fastc_c_value_identifier(field), info)
					}
				} else if probe.scan() == .assign && !g.selfhost {
					fields := g.struct_fields[flat.source_type_name(fastc_trim_pointer_type(statement_local.typ))] or { flat.TypeTextBindings{} }
					if fields.contains(field) && fields.values().any(it.starts_with('VfpArray_')) {
						if !statement_local.is_mut {
							return g.unsupported('assignment to an immutable record')
						}
						g.next()
						g.next()
						g.expect(.assign)!
						value := g.read_expression([token.Token.semicolon, token.Token.rcbr])!
						g.write_line('${c_target}.${fastc_c_value_identifier(field)} = ${value};')
						g.consume_statement_end()
						return
					}
				}
			}
		}
		if name == 'panic' && g.tok == .lpar {
			g.next()
			previous_expected_type_source_id := g.expected_expression_type

			g.expected_expression_type = flat.source_type_string
			argument := g.read_expression([token.Token.rpar])!
			g.expected_expression_type = previous_expected_type_source_id
			if argument == '' {
				return g.unsupported('empty panic argument')
			}
			panic_argument := g.render_call_argument_expression(g.last_expression, flat.source_type_id('string')) or {
				argument
			}
			g.expect(.rpar)!
			g.consume_statement_end()
			g.write_line('builtin__panic(${panic_argument});')
			return
		}
		if name == 'sql' && !is_known_local && !is_global && g.tok == .name {
			// `sql db { ... }` ORM statement: lower it to metadata construction plus
			// the connection method call.
			return g.parse_orm_sql_statement()
		}
		if g.tok == .colon {
			g.next()
			g.skip_semicolons()
			if g.tok == .key_for {
				g.pending_loop_label = name
			} else {
				g.write_line('${fastc_c_identifier(name)}:;')
			}
			return
		}
		if g.selfhost && g.tok == .comma {
			g.parse_parallel_assignment([name], false, false)!
			return
		}
		if g.tok == .decl_assign {
			g.parse_declaration_after_name(name, false, false, false)!
			return
		}
		if g.selfhost && g.tok == .left_shift {
			mut target_type := u32(0)
			mut target_is_mut := false
			mut c_name := ''
			if local := g.locals[name] {
				target_type = local.typ
				target_is_mut = local.is_mut
				c_name = g.local_c_name(name)
			} else if append_global_key := g.unqualified_global_key(name) {
				// A `__global` array (`codegen_files << …`) appends the same way; globals
				// are always mutable and referenced by their resolved C name.
				target_type = g.global_types.type_id(append_global_key) or { u32(0) }
				target_is_mut = true
				c_name = g.globals[append_global_key]
			} else {
				return g.unsupported('append to unknown name `${name}`')
			}
			if !target_is_mut && !(g.unsafe_depth > 0 && flat.source_type_query(target_type).has(.c_pointer_suffix)) {
				return g.unsupported('append to immutable name `${name}`')
			}
			element_type := (g.array_element_type(target_type) or {
				return g.unsupported('append to non-array `${name}` of type `${flat.source_type_name(target_type)}`')
			})
			g.next()
			value := g.read_expression([token.Token.semicolon, token.Token.rcbr])!
			value_type := fastc_normalize_inferred_type(g.last_expression_type)
			target_array_type := fastc_trim_pointer_type(g.underlying_alias_type(target_type))
			value_array_type := fastc_trim_pointer_type(g.underlying_alias_type(value_type))
			// `[]T << []T` is push-many, unless the element type is a sum type that lists
			// `[]T` as a variant (a recursive sum type such as `type Value = []Value | int`),
			// in which case the array is boxed as one element. Mirrors the main C backend's
			// `sumtype_has_variant` guard (see vlib/v/gen/c/infix.v).
			propagated_array := (g.last_expression.len > 1 && g.last_expression.last().tok == .not
				&& !fastc_trailing_not_marks_fixed_array_literal(g.last_expression))
				|| (g.last_expression.len == 1 && g.last_expression[0].has_source()
					&& g.last_expression[0].lit == '__vf_propagated')
			same_elements := g.array_types_share_elements(value_array_type, target_array_type)
			boxes_array_variant := same_elements
				&& g.sumtype_has_variant(element_type, value_array_type) && !propagated_array
			is_array_append := same_elements && !boxes_array_variant
			g.consume_statement_end()
			array_target := if flat.source_type_query(target_type).has(.c_pointer_suffix) {
				'(array *)${c_name}'
			} else {
				'(array *)&${c_name}'
			}
			value_name := g.temporary_name('push_value')
			if boxes_array_variant {
				boxed := g.render_call_argument_expression(g.last_expression, element_type) or {
					value
				}
				g.write_line('${flat.source_type_name(element_type)} ${value_name} = (${boxed});')
				g.write_line('builtin__array_push(${array_target}, &${value_name});')
			} else if is_array_append {
				value_decl_type := g.declaration_c_type(value_type, value)
				g.write_line('${value_decl_type} ${value_name} = (${value});')
				g.write_line('builtin__array_push_many(${array_target}, ${value_name}.data, ${value_name}.len);')
			} else {
				// Enum shorthand and pointer/value conversions need the target element type to lower;
				// re-render them through the argument path. Other values keep their raw streamed form
				// so contextual re-rendering never disturbs a spawn/thread or already-correct value.
				is_complex_or := value.contains('({') && (value.contains('return ')
					|| value.contains('for (') || value.contains('switch ('))
				boxes_variant := g.should_box_variant(element_type, value_type)
				copies_pointed_value := flat.source_type_query(value_type).has(.c_pointer_suffix)
					&& element_type == fastc_trim_pointer_type(value_type)
				converts_pointer_element := flat.source_type_query(element_type).has(.c_pointer_suffix)
					&& value_type in [element_type, fastc_trim_pointer_type(element_type)]
				push_value := if fastc_typed_option_payload(element_type) != none || boxes_variant || copies_pointed_value || converts_pointer_element || (g.last_expression.len == 2 && g.last_expression[0].tok == .dot && g.last_expression[1].tok == .name) || is_complex_or {
					// A `.member` enum-shorthand element, or a complex `or { return … }`-unwrap: the
					// streamed form can carry a paren imbalance and/or unresolved shorthand. A
					// smart-cast variant appended to a sum-type array also needs to be boxed back into
					// the array's element type, so re-render cleanly from the tokens.
					g.render_call_argument_expression(g.last_expression, element_type) or { value }
				} else {
					value
				}
				// TinyCC cannot `__typeof__` a statement expression that runs a `return`/`for`/
				// `switch` (an `or { return … }`-unwrap element); name the element type directly, as
				// the declaration path does. Gated on `({` so a compound-literal value is unaffected.
				push_decl_type := if boxes_variant {
					flat.source_type_name(element_type)
				} else {
					g.declaration_c_type(element_type, push_value)
				}
				g.write_line('${push_decl_type} ${value_name} = (${push_value});')
				g.write_line('builtin__array_push(${array_target}, &${value_name});')
			}
			return
		}
		if !g.selfhost && (g.tok.is_assignment() || g.tok in [.inc, .dec]) && !is_global
			&& (!is_known_local || !statement_local.is_mut)
			&& !(g.translated && is_known_local) {
			return g.unsupported('mutation of immutable or unknown name `${name}`')
		}
		g.validate_expression_name(name, .unknown)!
		if g.tok.is_assignment() {
			if !g.selfhost && !g.translated && g.tok in [.left_shift_assign, .right_shift_assign,
				.right_shift_unsigned_assign] {
				return g.unsupported('shift expressions')
			}
			if g.tok in [.div_assign, .mod_assign] && (!g.selfhost || (g.translated && !g.checked_target_division_enabled() && !g.translated_divisor_is_positive_constant())) {
				return g.unsupported('division or modulo expressions')
			}
			operator := g.tok
			expected_type := if is_global {
				g.global_types.value_id(global_key)
			} else if local := g.locals[name] {
				// Assigning to a smart-cast local widens it back to the boxed sum type (`c_target`
				// is the raw C variable, not the narrowed shadow), so expect the origin type — else
				// a variant value would be stored into the sum-type slot without the required box.
				base := if local.smartcast_origin_type != u32(0) {
					local.smartcast_origin_type
				} else {
					local.typ
				}
				if local.original_is_reference() { fastc_trim_pointer_type(base) } else { base }
			} else {
				u32(0)
			}
			// The wrapped value type of an option target. A `__global` is not a local, so it
			// keeps its payload type (`?Clipboard` -> `Clipboard`) in the global option table.
			target_option_value_type := if is_global && expected_type == fastc_type_option {
				g.global_option_types.type_id(global_key) or { u32(0) }
			} else {
				statement_local.option_value_type
			}
			g.next()
			if operator == .assign && g.tok == .name && g.lit == 'sql' && 'sql' !in g.locals {
				mut sql_lookahead := g.s
				if sql_lookahead.scan() == .name {
					// `x = sql db { select ... }` (assignment, not `:=`): lower like the
					// declaration form but assign into the existing target.
					g.parse_orm_sql_select_assignment(name)!
					return
				}
			}
			previous_expected_type_source_id_2 := g.expected_expression_type

			// Outside the compiler's own sources the target's type is set only for a value that may
			// hold enum shorthands (`x = .member`, `x = if c { .a } else { .b }`, a match, each also
			// in parentheses); other assigned values keep reading without one.
			// For an option local or global such a value names members of the option's value type.
			value_may_hold_enum_shorthand := fastc_value_lead_needs_expected_type(g.value_lead_token())
			if (g.selfhost || value_may_hold_enum_shorthand) && expected_type != 0 {
				g.expected_expression_type = if expected_type == fastc_type_option && value_may_hold_enum_shorthand && target_option_value_type != 0 {
					target_option_value_type
				} else {
					expected_type
				}
			}
			previous_nil_assignment := g.allows_nil_local_assignment
			g.allows_nil_local_assignment = !is_global && operator == .assign && g.underlying_alias_type(expected_type) == flat.source_type_voidptr && !g.fn_alias_return_types.contains(flat.source_type_name(expected_type)) && statement_local.fn_return_type == u32(0) && !g.in_generic_placeholder && g.tok == .key_nil && g.nil_ends_value(false)
			value := g.read_expression([token.Token.semicolon, token.Token.rcbr, token.Token.attribute]) or {
				g.allows_nil_local_assignment = previous_nil_assignment
				g.expected_expression_type = previous_expected_type_source_id_2
				return err
			}
			g.allows_nil_local_assignment = previous_nil_assignment
			g.expected_expression_type = previous_expected_type_source_id_2
			g.skip_statement_attributes()!
			if value.len == 0 {
				return g.unsupported('empty assignment to `${name}`')
			}
			if g.selfhost && name == '_' && operator == .assign {
				g.consume_statement_end()
				g.write_line('(void)(${value});')
				return
			}
			mut actual_type := g.last_expression_type
			if g.selfhost && actual_type == u32(0) {
				actual_type = expected_type
			}
			mut resolved_expected_type := if g.selfhost && expected_type == 0 {
				actual_type
			} else {
				expected_type
			}
			if g.selfhost && resolved_expected_type == flat.source_type_int && !fastc_is_numeric_expression_type(actual_type) && name in g.locals {
				resolved_expected_type = actual_type
				g.set_scoped_local(name, FastcLocal{
					is_mut:       statement_local.is_mut
					is_reference: statement_local.is_reference
					typ:          actual_type
				})
			}
			expected_layout_type := g.underlying_alias_type(resolved_expected_type)
			actual_layout_type := g.underlying_alias_type(actual_type)
			if g.in_generic_placeholder && expected_layout_type == flat.source_type_voidptr && operator != .assign {
				// Arithmetic on an erased type parameter is not valid C (`void * +=
				// void *`). The concrete on-demand instance is emitted separately;
				// make the placeholder parser fall back to its inert stub.
				return g.unsupported('compound assignment on an erased generic type')
			}
			if operator == .plus_assign && expected_layout_type == flat.source_type_string && actual_layout_type == flat.source_type_string {
				g.consume_statement_end()
				concatenation := if g.selfhost {
					'builtin__string_plus(${c_target},${value})'
				} else {
					'builtin__string_plus_many(2, (string[]){${c_target},${value}})'
				}
				g.write_line('${c_target}=${concatenation};')
				return
			}
			if overloaded := g.render_overloaded_assignment(c_target, value, resolved_expected_type, operator) {
				g.consume_statement_end()
				g.write_line('${overloaded};')
				return
			}
			g.consume_statement_end()
			if operator == .power_assign {
				power := g.render_power_assignment(c_target, value, resolved_expected_type) or {
					return g.unsupported('`**=` on type `${flat.source_type_name(resolved_expected_type)}`')
				}
				g.write_line('${power};')
				return
			}
			if g.checked_target_division_enabled() && operator in [.div_assign, .mod_assign] {
				g.write_line('${g.render_checked_integer_division_assignment(c_target, value, resolved_expected_type, operator)};')
				return
			}
			if operator == .right_shift_unsigned_assign {
				shift := g.render_unsigned_right_shift_assignment(c_target, value, resolved_expected_type) or {
					return g.unsupported('unsigned right shift assignment on type `${flat.source_type_name(resolved_expected_type)}`')
				}
				g.write_line('${shift};')
				return
			}
			if g.translated && operator in [.left_shift_assign, .right_shift_assign] {
				shift := g.render_guarded_shift_assignment(c_target, value, resolved_expected_type, operator) or {
					return g.unsupported('shift assignment on type `${flat.source_type_name(resolved_expected_type)}`')
				}
				g.write_line('${shift};')
				return
			}
			mut assigned_value := if g.selfhost && operator == .assign && flat.source_type_query(resolved_expected_type).has(.c_pointer_suffix) {
				g.render_call_argument_expression(g.last_expression, resolved_expected_type) or { value }
			} else {
				value
			}
			if g.selfhost && operator == .assign && resolved_expected_type in [
				fastc_type_option,
				fastc_type_result,
			] && actual_type !in [fastc_type_option, fastc_type_result] && fastc_typed_option_payload(actual_type) == none {
				if fastc_trim_pointer_type(actual_type) == fastc_type_ierror
					&& fastc_trim_pointer_type(target_option_value_type) != fastc_type_ierror {
					assigned_value = '(__v_result){.err=${value}, .state=1}'
				} else {
					payload_type := if target_option_value_type != u32(0) {
						target_option_value_type
					} else {
						fastc_normalize_inferred_type(actual_type)
					}
					payload_value := g.render_call_argument_expression(g.last_expression, payload_type) or { value }
					assigned_value = g.option_success_expression(resolved_expected_type, payload_type, payload_value)
				}
			} else if g.selfhost && operator == .assign && g.should_box_variant(resolved_expected_type, actual_type) {
				// A concrete struct assigned to an interface variable is boxed with its
				// type id so the dispatch functions can recover the receiver.
				assigned_value = g.interface_value_expression(resolved_expected_type, actual_type, value)
			} else if g.selfhost && operator == .assign && flat.source_type_query(actual_type).has(.c_pointer_suffix) && !flat.source_type_query(resolved_expected_type).has(.c_pointer_suffix) && resolved_expected_type == fastc_trim_pointer_type(actual_type) {
				// A member smart-cast (`if x.f is T { x = x.f }`) yields a pointer to the
				// concrete variant; assigning it to a by-value target dereferences it.
				assigned_value = '*(${value})'
			} else if g.selfhost && operator == .assign && resolved_expected_type == flat.source_type_voidptr && actual_type !in [
				u32(0),
				flat.source_type_voidptr,
				flat.source_type_nil,
			] && !fastc_expression_is_zero(g.last_expression) && !fastc_is_pointer_type(actual_type) {
				// An unmonomorphized imported generic stores `T` as `voidptr`. Preserve a
				// concrete value assigned through that slot by copying it into boxed storage.
				box_value := g.temporary_name('generic_box')
				assigned_value = '({ ${flat.source_type_name(actual_type)} ${box_value} = (${value}); v_fastc_interface_box(&${box_value}, sizeof(${flat.source_type_name(actual_type)})); })'
			} else if g.selfhost && operator == .assign && actual_type == flat.source_type_voidptr && !fastc_is_pointer_type(g.underlying_alias_type(resolved_expected_type))
				&& (flat.source_type_name(fastc_trim_pointer_type(resolved_expected_type)) in g.struct_fields || flat.source_type_query(fastc_trim_pointer_type(resolved_expected_type)).has(.c_array_prefix) || flat.source_type_query(fastc_trim_pointer_type(resolved_expected_type)).has(.c_map_prefix) || flat.source_type_query(fastc_trim_pointer_type(resolved_expected_type)).has(.c_fixed_array_prefix)) {
				assigned_value = '*((${flat.source_type_name(resolved_expected_type)} *)(${value}))'
			} else if g.selfhost && operator == .assign
				&& !flat.source_type_query(resolved_expected_type).has(.c_pointer_suffix)
				&& fastc_fixed_array_element_type(resolved_expected_type) != none
				&& g.fixed_array_uses_raw_storage(g.last_expression) {
				// A struct field or global keeps a fixed array as a raw C array; the local
				// holds the wrapper struct of the same layout.
				assigned_value = '*(${flat.source_type_name(resolved_expected_type)} *)(${value})'
			}
			if g.selfhost && operator == .assign && is_global
				&& !flat.source_type_query(resolved_expected_type).has(.c_pointer_suffix)
				&& fastc_fixed_array_length_id(resolved_expected_type) != none {
				// Globals use raw C arrays, which cannot be assigned as aggregate values.
				if g.fixed_array_uses_raw_storage(fastc_strip_paren_tokens(g.last_expression)) {
					g.write_line('memcpy(${c_target}, ${value}, sizeof(${c_target}));')
				} else {
					fastc_collect_referenced_fixed_array_type(resolved_expected_type, mut g.fixed_array_types)
					temporary := g.temporary_name('fixed_assignment')
					g.write_line('{ ${fastc_output_c_type(flat.source_type_name(resolved_expected_type))} ${temporary} = (${assigned_value}); memcpy(${c_target}, ${temporary}.data, sizeof(${c_target})); }')
				}
				return
			}
			g.write_line('${c_target}${operator.str()}${assigned_value};')
			if operator == .assign && statement_local.smartcast_origin_type != u32(0) {
				// Replacing the boxed value invalidates the old concrete-variant view.
				g.locals[name] = FastcLocal{
					is_mut:       statement_local.is_mut
					is_reference: statement_local.original_is_reference()
					typ:          statement_local.smartcast_origin_type
					c_name:       statement_local.smartcast_origin_source
				}
				g.member_smartcasts.delete(name)
				g.type_memo.clear()
			}
			return
		}
		expression := g.read_statement_expression_with_prefix(name, [
			token.Token.comma,
			token.Token.semicolon,
			token.Token.rcbr,
			token.Token.arrow,
			token.Token.attribute,
		])!
		g.skip_statement_attributes()!
		if g.selfhost && g.tok == .arrow {
			// A send blocks until the runtime accepts the typed value.
			channel_element := g.channel_element_type(g.last_expression)
			channel_tmp := g.temporary_name('channel')
			g.write_line('chan ${channel_tmp} = (${expression});')
			g.next()
			previous_expected := g.expected_expression_type
			g.expected_expression_type = channel_element
			raw_value := g.read_expression([token.Token.semicolon, token.Token.rcbr])!
			value := g.render_call_argument_expression(g.last_expression, channel_element) or { raw_value }
			g.expected_expression_type = previous_expected
			value_type := fastc_normalize_inferred_type(g.last_expression_type)
			g.consume_statement_end()
			element_type := fastc_output_c_type(if channel_element != u32(0) {
				flat.source_type_name(channel_element)
			} else if value_type == u32(0) {
				'int'
			} else {
				flat.source_type_name(value_type)
			})
			send_tmp := g.temporary_name('chan_send')
			g.write_line('${element_type} ${send_tmp} = (${value});')
			g.write_line('${g.channel_runtime_name('push')}(${channel_tmp}, &${send_tmp});')
			return
		}
		if g.selfhost && g.tok == .comma {
			g.parse_parallel_expression_assignment(expression, g.last_expression.clone(), g.last_expression_type)!
			return
		}
		if g.capture_final_or_value(expression) {
			g.consume_statement_end()
			return
		}
		if !g.last_expression_is_statement() {
			if g.or_value_capture {
				g.capture_or_value(expression)
				g.consume_statement_end()
				return
			}
			return g.unsupported('value-only expression statement')
		}
		g.consume_statement_end()
		if g.translated {
			g.write_line('${g.render_translated_statement_expression(g.last_expression, expression)};')
			return
		}
		g.write_line('${expression};')
		g.end_assigned_member_narrowing(g.last_expression)
		return
	}
	starts_with_spawn := g.tok in [.key_spawn, .key_go]
	expression := g.read_statement_expression([token.Token.semicolon, token.Token.rcbr,
		token.Token.attribute])!
	g.skip_statement_attributes()!
	if expression.len == 0 {
		return g.unsupported('statement `${g.token_source()}`')
	}
	// read_spawn_expression leaves the spawn in g.last_expression as one thread-typed
	// atom (an append re-renders the value from it), so the statement's first token
	// tells a spawn apart from any other thread-typed value.
	if starts_with_spawn && g.last_expression.len == 1
		&& flat.source_type_query(g.last_expression_type).has(.c_thread_prefix) {
		// Fire-and-forget `spawn f()` as a statement: the handle is discarded, so
		// detach the thread. It then releases its own resources on completion (the
		// run wrapper frees the packed arguments), rather than leaking a joinable.
		g.consume_statement_end()
		handle := g.temporary_name('thread')
		g.write_line('{ ${g.last_expression_type_text()} ${handle} = ${expression}; pthread_detach(${handle}.handle); }')
		return
	}
	if g.capture_final_or_value(expression) {
		g.consume_statement_end()
		return
	}
	if (g.selfhost || g.translated) && g.last_expression_is_statement() {
		g.consume_statement_end()
		if g.translated {
			g.write_line('${g.render_translated_statement_expression(g.last_expression, expression)};')
		} else {
			g.write_line('${expression};')
		}
		return
	}
	if g.or_value_capture {
		g.capture_or_value(expression)
		g.consume_statement_end()
		return
	}
	return g.unsupported('value-only expression statement')
}

fn (g &Parser) render_translated_statement_expression(tokens []FastcExpressionToken, expression string) string {
	mut rendered := expression
	if assignment := g.render_assignment_expression(tokens) {
		rendered = assignment.source
	}
	if method_call := g.render_method_call_expression(tokens, rendered) {
		rendered = method_call.source
	}
	if pointer_member := g.render_pointer_member_access_expression(tokens, rendered) {
		rendered = pointer_member.source
	}
	return rendered
}

fn (mut g Parser) parse_assert_statement() ! {
	assert_offset := g.s.pos + g.source_offset
	g.next()
	// A following signed/dereferenced fallback value is a new statement, not
	// an arithmetic continuation of this assertion's condition or message.
	condition := g.read_expression_with_continuation_mode('', [token.Token.comma,
		token.Token.semicolon, token.Token.rcbr], false, false, false)!
	if condition == '' {
		return g.unsupported('empty assert condition')
	}
	narrowing := if g.selfhost {
		tokens := fastc_strip_paren_tokens(g.last_expression)
		if tokens.len >= 3 && tokens[0].tok == .name && tokens[1].tok == .key_is
			&& tokens[0].lit in g.locals {
			g.conjunction_narrowing(tokens)
		} else {
			none
		}
	} else {
		none
	}
	mut message := if g.selfhost { '_S("assertion failed")' } else { '"assertion failed"' }
	if g.tok == .comma {
		g.next()
		message = g.read_expression_with_continuation_mode('', [token.Token.semicolon,
			token.Token.rcbr], false, false, false)!
		if message == '' {
			return g.unsupported('empty assert message')
		}
	}
	g.consume_statement_end()
	defer {
		if cast := narrowing {
			g.bind_fallthrough_type_test(cast.path, cast.smartcast.value_type)
		}
	}
	if g.selfhost && g.prefs.is_test {
		// A failed assert in a test build fails the running test and moves on to the next,
		// running the deferred blocks a return from here would run.
		where := '${g.path}:${fastc_source_line(g.path, assert_offset)}: ${g.current_function}: assert'
		where_literal := '"' + where.replace('\\', '\\\\').replace('"', '\\"') + '"'
		if !g.has_deferred_blocks() {
			g.protos.writeln('void v_fastc_test_assert_fail(string where, string message);')
			g.write_line('if (!(${condition})) { v_fastc_test_assert_fail(_S(${where_literal}), ${message}); }')
			return
		}
		g.protos.writeln('void v_fastc_test_assert_report(string where, string message);')
		g.protos.writeln('void v_fastc_test_fail_transfer(void);')
		g.write_line('if (!(${condition})) {')
		g.write_line('v_fastc_test_assert_report(_S(${where_literal}), ${message});')
		g.write_all_deferred_scopes()
		g.write_line('v_fastc_test_fail_transfer();')
		g.write_line('}')
		return
	}
	if g.selfhost {
		g.write_line('if (!(${condition})) { builtin__panic(${message}); }')
	} else {
		g.write_line('if (!(${condition})) { fputs(${message}, stderr); abort(); }')
	}
}

fn (mut g Parser) capture_final_or_value(expression string) bool {
	if !g.selfhost || !g.or_value_capture || g.last_expression_type in [u32(0), flat.source_type_void]
		|| g.local_scope_depth != g.or_value_scope_depth
		|| fastc_expression_tokens_contain_assignment_or_mutation(g.last_expression) {
		return false
	}
	mut probe := g.s
	mut next := g.tok
	for next == .semicolon {
		next = probe.scan()
	}
	if next != .rcbr {
		return false
	}
	// Calls and nested `or` expressions can also be standalone statements, but
	// their final value is the fallback when they end an enclosing `or` block.
	g.capture_or_value(expression)
	return true
}

// capture_or_value records a trailing bare value expression as an `or`-block's fallback
// value (see the `or_value_capture` path in expr.v). It re-renders through the argument
// pipeline when the block's expected value type is known, so enum-shorthand/boxing
// fallbacks (`or { .none }`, a variant literal, …) still type correctly.
fn (mut g Parser) capture_or_value(expression string) {
	mut value := expression
	mut contextual_rendered := false
	if g.or_value_expected_type != u32(0) && g.last_expression.len > 0 {
		if contextual := g.render_call_argument_expression(g.last_expression, g.or_value_expected_type) {
			value = contextual
			contextual_rendered = true
		}
	}
	// A compile-time `$if` wrapper's value cannot be re-rendered from its tokens; box a
	// variant it selects (`or { $if windows { A{} } $else { B{} } }`) here.
	value_type := g.last_expression_type
	if !contextual_rendered && g.selfhost && g.or_value_expected_type != u32(0)
		&& value_type !in [u32(0), fastc_type_option, fastc_type_result]
		&& fastc_normalize_inferred_type(value_type) != fastc_normalize_inferred_type(g.or_value_expected_type)
		&& g.should_box_variant(g.or_value_expected_type, value_type) {
		value = g.interface_value_expression(g.or_value_expected_type, value_type, value)
	}
	g.or_value_captured = value
}

fn (mut g Parser) parse_parallel_assignment(initial_names []string, initial_mut bool, force_declaration bool) ! {
	mut names := initial_names.clone()
	mut mutability := []bool{len: initial_names.len, init: initial_mut}
	mut member_targets := map[int]FastcRenderedExpression{}
	mut written_member_targets := [][]FastcExpressionToken{}
	for g.tok == .comma {
		g.next()
		mut is_mut := initial_mut
		if g.tok == .key_mut {
			is_mut = true
			g.next()
		}
		if g.tok != .name && !(g.tok == .key_shared && g.shared_token_is_identifier(.unknown)) {
			return g.unsupported('parallel assignment target')
		}
		target_name := g.lit
		g.next()
		if g.tok == .dot || g.tok == .lsbr {
			// A member/index lvalue target (`_, node.value = f()`): read the rest of the
			// target expression and remember its rendered form for the assignment below.
			source := g.read_statement_expression_with_prefix(target_name, [
				token.Token.comma,
				token.Token.assign,
			])!
			member_targets[names.len] = g.validate_parallel_expression_assignment_target(source, g.last_expression.clone(), g.last_expression_type)!
			if g.member_smartcasts.len > 0 {
				written_member_targets << g.last_expression.clone()
			}
			names << ''
			mutability << is_mut
			continue
		}
		names << target_name
		mutability << is_mut
	}
	is_declaration := force_declaration || g.tok == .decl_assign
	defer {
		if !is_declaration {
			for name in names {
				g.end_indexed_member_narrowing(name)
			}
			for target in written_member_targets {
				g.end_parallel_target_narrowing(target)
			}
		}
	}
	if member_targets.len > 0 {
		return g.finish_parallel_member_assignment(names, member_targets)
	}
	if g.tok !in [.decl_assign, .assign] {
		return g.unsupported('parallel assignment operator `${g.token_source()}`')
	}
	g.next()
	// `a, b := opt_tuple() or { x, y }`: an option whose value is a multi-return tuple,
	// with a TUPLE `or` fallback. The or-block's comma would otherwise trip the value
	// reader as a parallel assignment, so lower it here.
	if g.selfhost && names.len > 1 && g.parallel_rhs_is_option_tuple_or() {
		return g.parse_parallel_option_tuple(names, mutability, is_declaration)
	}
	assignment_targets := if is_declaration {
		[]FastcRenderedExpression{}
	} else {
		g.validate_parallel_assignment_targets(names)!
	}
	g.last_multi_return_types = flat.TypeTextList{ ids: ([]u32{}).clone() }
	mut values := []string{}
	mut value_types := []u32{}
	mut value_option_types := []u32{}
	previous_expected_type := g.expected_expression_type
	for {
		// Each assignment value takes its context from the corresponding target.
		g.expected_expression_type = if values.len < assignment_targets.len {
			assignment_targets[values.len].typ
		} else {
			u32(0)
		}
		item := g.read_expression([token.Token.comma, token.Token.semicolon, token.Token.rcbr])!
		if item == '' {
			return g.unsupported('empty parallel assignment')
		}
		values << g.parallel_assignment_value(item, g.last_expression_type)
		value_types << g.last_expression_type
		value_option_types << if g.last_expression_type in [fastc_type_option, fastc_type_result] {
			g.option_value_type_for_expression(g.last_expression)
		} else {
			u32(0)
		}
		if g.tok != .comma {
			break
		}
		g.next()
	}
	g.expected_expression_type = previous_expected_type
	value := values[0]
	if value == '' {
		return g.unsupported('empty parallel assignment')
	}
	g.consume_statement_end()
	if values.len > 1 {
		if values.len != names.len {
			return g.unsupported('parallel assignment with ${names.len} targets and ${values.len} values')
		}
		mut temporaries := []string{cap: values.len}
		for i, item in values {
			temporary := g.temporary_name('parallel')
			declaration_type := g.declaration_c_type(value_types[i], item)
			g.write_line('${declaration_type} ${temporary} = (${item});')
			temporaries << temporary
		}
		if is_declaration {
			for i, name in names {
				if name == '_' {
					continue
				}
				value_type := if value_types[i] == u32(0) {
					flat.source_type_int
				} else {
					fastc_normalize_inferred_type(value_types[i])
				}
				g.write_line('${flat.source_type_name(value_type)} ${fastc_c_value_identifier(name)} = ${temporaries[i]};')
				g.set_scoped_local(name, FastcLocal{
					is_mut:            mutability[i]
					typ:               value_type
					option_value_type: value_option_types[i]
				})
			}
		} else {
			for i, name in names {
				if name == '_' {
					continue
				}
				g.write_parallel_assignment_target(assignment_targets[i], temporaries[i])
			}
		}
		return
	}
	mut component_types := g.multi_return_types_for_expression(g.last_expression)
	if component_types.len == 0 {
		component_types = g.last_multi_return_types.ids.clone()
	}
	temporary := g.temporary_name('multi_return')
	g.write_line('MultiReturn ${temporary} = (${value});')
	for i, name in names {
		if name == '_' {
			continue
		}
		if is_declaration {
			component_type := if i < component_types.len {
				flat.source_type_name(component_types[i])
			} else {
				'uint'
			}
			c_name := fastc_c_value_identifier(name)
			c_type := fastc_output_c_type(component_type)
			g.write_line('${c_type} ${c_name} = (${c_type}){0};')
			g.write_line('memcpy(&${c_name}, V_FASTC_MULTI_SOURCE(${temporary}.values[${i}], sizeof(${c_name})), sizeof(${c_name}));')
			g.set_scoped_local(name, FastcLocal{
				is_mut: mutability[i]
				typ:    if i < component_types.len {
					component_types[i]
				} else {
					flat.source_type_id(component_type)
				}
			})
		} else {
			c_name := assignment_targets[i].source
			g.write_line('memcpy(&${c_name}, V_FASTC_MULTI_SOURCE(${temporary}.values[${i}], sizeof(${c_name})), sizeof(${c_name}));')
		}
	}
}

// finish_parallel_member_assignment lowers a parallel assignment that has at least
// one member/index lvalue target (`_, node.value = f()`). Such targets can only be
// assigned, never declared, so this reads the `=` RHS and assigns each rendered
// target, blanking `_` positions. `member_targets` holds the rendered lvalues by
// target index; the remaining `names` entries are plain names (or `_`).
fn (mut g Parser) finish_parallel_member_assignment(names []string, member_targets map[int]FastcRenderedExpression) ! {
	mut targets := []FastcRenderedExpression{cap: names.len}
	for i, name in names {
		if member_target := member_targets[i] {
			targets << member_target
		} else {
			rendered := g.validate_parallel_assignment_targets([name])!
			targets << rendered[0]
		}
	}
	return g.emit_parallel_expression_assignment(targets)
}

// parallel_rhs_is_option_tuple_or reports whether the RHS of a parallel `:=` (the
// scanner is positioned at its first token) has the shape `<expr> or { … , … }` — an
// option unwrapped with a comma-separated TUPLE fallback. Bounded to the current
// statement (stops at a top-level comma, a newline, or the statement end).
fn (g &Parser) parallel_rhs_is_option_tuple_or() bool {
	mut probe := g.s
	mut tok := g.tok
	mut prev_end := g.s.pos
	mut depth := 0
	for {
		match tok {
			.lpar, .lsbr, .lcbr {
				depth++
			}
			.rpar, .rsbr, .rcbr {
				if depth == 0 {
					return false
				}
				depth--
			}
			.comma {
				if depth == 0 {
					// A top-level comma before any `or` means a plain multi-value RHS.
					return false
				}
			}
			.key_or {
				if depth == 0 {
					break
				}
			}
			.semicolon, .eof {
				return false
			}
			else {}
		}
		prev_end = probe.pos
		tok = probe.scan()
		if depth == 0 && fastc_source_range_has_newline(probe.src, prev_end, probe.pos) {
			return false
		}
	}
	if probe.scan() != .lcbr {
		return false
	}
	mut block_depth := 1
	for block_depth > 0 {
		t := probe.scan()
		if t == .eof {
			return false
		}
		match t {
			.lpar, .lsbr, .lcbr {
				block_depth++
			}
			.rpar, .rsbr, .rcbr {
				block_depth--
			}
			.comma {
				if block_depth == 1 {
					return true
				}
			}
			else {}
		}
	}
	return false
}

// parse_parallel_option_tuple lowers `a, b := opt_tuple() or { x, y }`: declare each
// target, then on the option's failure state assign the fallback tuple, else unbox the
// `MultiReturn` component into each target.
fn (mut g Parser) parse_parallel_option_tuple(names []string, mutability []bool, is_declaration bool) ! {
	option_expr := g.read_expression([token.Token.key_or, token.Token.semicolon, token.Token.rcbr])!
	is_result := g.last_expression_type == fastc_type_result
	component_types := g.multi_return_types_for_expression(g.last_expression)
	if component_types.len < names.len {
		return g.unsupported('parallel option tuple with ${names.len} targets and ${component_types.len} components')
	}
	g.expect(.key_or)!
	g.expect(.lcbr)!
	previous_err := g.locals['err'] or { FastcLocal{} }
	had_err := 'err' in g.locals
	if is_result {
		g.locals['err'] = FastcLocal{ typ: flat.source_type_id('IError') }
	}
	// The `or` block may run leading statements (`has_field = false`, an `if`, …) before
	// its final comma-separated fallback values. Capture those statements so they run in
	// the error branch ahead of the fallback assignments.
	previous_capture := g.capturing_defer
	previous_lines := g.captured_defer_lines.clone()
	g.capturing_defer = true
	g.captured_defer_lines = []string{}
	mut or_terminates := false
	for g.or_block_has_statements() {
		if g.tok == .key_if && g.if_starts_final_block_expression() {
			break
		}
		if g.tok == .key_match && g.match_starts_final_block_expression() {
			break
		}
		or_terminates = g.parse_statement()! || or_terminates
		g.skip_semicolons()
	}
	or_statements := g.captured_defer_lines.clone()
	g.capturing_defer = previous_capture
	g.captured_defer_lines = previous_lines
	mut fallbacks := []string{}
	for g.tok != .rcbr && g.tok != .eof {
		g.skip_semicolons()
		if g.tok == .rcbr {
			break
		}
		fallback := g.read_expression([token.Token.comma, token.Token.semicolon, token.Token.rcbr])!
		fallbacks << fallback
		if g.tok in [.comma, .semicolon] {
			g.next()
		}
	}
	if had_err {
		g.locals['err'] = previous_err
	} else {
		g.locals.delete('err')
	}
	g.expect(.rcbr)!
	g.consume_statement_end()
	if !or_terminates && fallbacks.len != names.len {
		return g.unsupported('parallel option tuple fallback with ${fallbacks.len} values for ${names.len} targets')
	}
	mut assignment_targets := []FastcRenderedExpression{}
	if !is_declaration {
		assignment_targets = g.validate_parallel_assignment_targets(names)!
	}
	guard := g.temporary_name('opt_guard')
	multi_return := g.temporary_name('multi_return')
	if is_declaration {
		for i, name in names {
			if name == '_' {
				continue
			}
			component_type := fastc_normalize_inferred_type(component_types[i])
			c_type := fastc_output_c_type(flat.source_type_name(component_type))
			g.write_line('${c_type} ${fastc_c_value_identifier(name)} = (${c_type}){0};')
			g.set_scoped_local(name, FastcLocal{
				is_mut: mutability[i]
				typ:    component_type
			})
		}
	}
	g.write_line('${if is_result { '__v_result' } else { 'Option' }} ${guard} = (${option_expr});')
	g.write_line('if (${guard}.state) {')
	g.indent++
	if is_result {
		g.write_line('IError err = ${guard}.err;')
	}
	for line in or_statements {
		g.write_line(line)
	}
	if !or_terminates {
		for i, name in names {
			if name == '_' {
				continue
			}
			target := if is_declaration {
				fastc_c_value_identifier(name)
			} else {
				assignment_targets[i].source
			}
			g.write_line('${target} = (${fallbacks[i]});')
		}
	}
	g.indent--
	g.write_line('} else {')
	g.indent++
	g.write_line('MultiReturn ${multi_return} = ${g.option_value_expression(flat.source_type_id('MultiReturn'), guard)};')
	for i, name in names {
		if name == '_' {
			continue
		}
		target := if is_declaration {
			fastc_c_value_identifier(name)
		} else {
			assignment_targets[i].source
		}
		g.write_line('memcpy(&${target}, V_FASTC_MULTI_SOURCE(${multi_return}.values[${i}], sizeof(${target})), sizeof(${target}));')
	}
	g.indent--
	g.write_line('}')
}

fn (g &Parser) validate_parallel_assignment_targets(names []string) ![]FastcRenderedExpression {
	mut targets := []FastcRenderedExpression{cap: names.len}
	for name in names {
		if name == '_' {
			targets << FastcRenderedExpression{}
			continue
		}
		mut target := FastcRenderedExpression{}
		if local := g.locals[name] {
			if !local.is_mut {
				return g.unsupported('parallel assignment to immutable name `${name}`')
			}
			target = FastcRenderedExpression{
				source: if local.is_reference {
					'(*${g.local_c_name(name)})'
				} else {
					g.local_c_name(name)
				}
				typ:    (if local.is_reference {
					fastc_trim_pointer_type(local.typ)
				} else {
					local.typ
				})
			}
		} else {
			global_key := g.unqualified_global_key(name) or { '' }
			global_name := g.globals[global_key] or {
				return g.unsupported('parallel assignment to unknown name `${name}`')
			}
			global_type := g.global_types.value_id(global_key)
			target = FastcRenderedExpression{
				source:             global_name
				typ:                global_type
				is_raw_fixed_array: g.selfhost && fastc_is_fixed_array_value_type(global_type)
			}
		}
		targets << target
	}
	return targets
}

fn (mut g Parser) parse_parallel_expression_assignment(first_source string, first_tokens []FastcExpressionToken, first_type_source_id u32) ! {
	mut targets := []FastcRenderedExpression{}
	mut written_targets := [][]FastcExpressionToken{}
	if g.member_smartcasts.len > 0 {
		written_targets << first_tokens
	}
	defer {
		for target in written_targets {
			g.end_parallel_target_narrowing(target)
		}
	}
	targets << g.validate_parallel_expression_assignment_target(first_source, first_tokens, first_type_source_id)!
	for g.tok == .comma {
		g.next()
		target_source := g.read_expression([token.Token.comma, token.Token.assign])!
		if target_source == '' {
			return g.unsupported('empty parallel assignment target')
		}
		targets << g.validate_parallel_expression_assignment_target(target_source, g.last_expression.clone(), g.last_expression_type)!
		if g.member_smartcasts.len > 0 {
			written_targets << g.last_expression.clone()
		}
	}
	return g.emit_parallel_expression_assignment(targets)
}

fn (mut g Parser) emit_parallel_expression_assignment(targets []FastcRenderedExpression) ! {
	if g.tok != .assign {
		return g.unsupported('parallel assignment operator `${g.token_source()}`')
	}
	g.next()
	g.last_multi_return_types = flat.TypeTextList{ ids: ([]u32{}).clone() }
	mut values := []string{}
	mut value_types := []u32{}
	previous_expected_type := g.expected_expression_type
	for {
		target_type := if values.len < targets.len { targets[values.len].typ } else { u32(0) }
		option_payload := fastc_typed_option_payload(target_type) or { u32(0) }
		g.expected_expression_type = if option_payload != 0 {
			fastc_type_option
		} else {
			target_type
		}
		mut value := g.read_expression([token.Token.comma, token.Token.semicolon, token.Token.rcbr])!
		if value == '' {
			return g.unsupported('empty parallel assignment')
		}
		mut value_type := g.last_expression_type
		if option_payload != 0 && value_type !in [fastc_type_option, fastc_type_result,
			fastc_type_multi_return]
			&& fastc_typed_option_payload(value_type) == none {
			value = g.render_call_argument_expression(g.last_expression, target_type) or {
				return g.unsupported('parallel assignment to an optional value')
			}
			value_type = fastc_type_option
		}
		values << g.parallel_assignment_value(value, value_type)
		value_types << value_type
		if g.tok != .comma {
			break
		}
		g.next()
	}
	g.expected_expression_type = previous_expected_type
	g.consume_statement_end()
	if values.len > 1 {
		if values.len != targets.len {
			return g.unsupported('parallel assignment with ${targets.len} targets and ${values.len} values')
		}
		mut temporaries := []string{cap: values.len}
		for i, value in values {
			temporary := g.temporary_name('parallel')
			declaration_type := g.declaration_c_type(value_types[i], value)
			g.write_line('${declaration_type} ${temporary} = (${value});')
			temporaries << temporary
		}
		for i, target in targets {
			if target.source != '' {
				g.write_parallel_assignment_target(target, temporaries[i])
			}
		}
		return
	}
	temporary := g.temporary_name('multi_return')
	g.write_line('MultiReturn ${temporary} = (${values[0]});')
	for i, target in targets {
		if target.source == '' {
			continue
		}
		g.write_line('memcpy(&${target.source}, V_FASTC_MULTI_SOURCE(${temporary}.values[${i}], sizeof(${target.source})), sizeof(${target.source}));')
	}
}

// fastc_is_fixed_array_value_type reports whether `typ` is itself a fixed array. Pointers to
// fixed arrays, dynamic arrays and maps of them, and aliases (stored as the wrapper struct) are not.
fn fastc_is_fixed_array_value_type(typ u32) bool {
	query := flat.source_type_query(typ)
	return query.has(.c_fixed_array_prefix) && !query.has(.c_pointer_suffix)
}

// parallel_assignment_value returns the value just read in a form that can initialize a
// temporary: a raw C array (a struct field or a global) is copied into its wrapper struct.
fn (mut g Parser) parallel_assignment_value(value string, value_type u32) string {
	if !g.selfhost || !fastc_is_fixed_array_value_type(value_type)
		|| !g.fixed_array_uses_raw_storage(fastc_strip_paren_tokens(g.last_expression)) {
		return value
	}
	wrapper_type := flat.source_type_name(fastc_normalize_inferred_type(value_type))
	fastc_collect_referenced_fixed_array_types(wrapper_type, mut g.fixed_array_types)
	temporary := g.temporary_name('fixed_copy')
	return '({ ${wrapper_type} ${temporary}; memcpy(${temporary}.data, ${value}, sizeof(${temporary}.data)); ${temporary}; })'
}

fn (mut g Parser) write_parallel_assignment_target(target FastcRenderedExpression, temporary string) {
	if target.is_raw_fixed_array {
		g.write_line('memcpy(${target.source}, ${temporary}.data, sizeof(${target.source}));')
	} else {
		g.write_line('${target.source} = ${temporary};')
	}
}

fn (g &Parser) validate_parallel_expression_assignment_target(source string, tokens []FastcExpressionToken, typ_source_id u32) !FastcRenderedExpression {
	if tokens.len == 1 && tokens[0].tok == .name {
		mut names := []string{}
		names << tokens[0].lit
		targets := g.validate_parallel_assignment_targets(names)!
		return targets[0]
	}
	mut mutation_tokens := tokens.clone()
	mutation_tokens << FastcExpressionToken{
		tok: .assign
		lit: '='
	}
	g.validate_expression_mutation_lvalue(mutation_tokens)!
	mut target_type := typ_source_id
	if typ_source_id == fastc_type_option {
		payload := g.option_value_type_for_expression(tokens)
		if payload != 0 {
			target_type = flat.source_type_id(fastc_typed_option_type(payload))
		}
	}
	return FastcRenderedExpression{
		source:             source
		typ:                target_type
		is_raw_fixed_array: g.selfhost && fastc_is_fixed_array_value_type(target_type)
			&& g.fixed_array_uses_raw_storage(fastc_strip_paren_tokens(tokens))
	}
}

fn (g &Parser) multi_return_types_for_expression(tokens []FastcExpressionToken) []u32 {
	mut expression_end := tokens.len
	for expression_end > 0 && tokens[expression_end - 1].tok == .semicolon {
		expression_end--
	}
	if expression_end > 0 && tokens[expression_end - 1].tok == .not {
		expression_end--
	}
	expression_tokens := tokens[..expression_end]
	if expression_tokens.len < 3 {
		return []u32{}
	}
	if expression_tokens.len >= 5 && expression_tokens.last().tok == .rpar {
		for i := expression_tokens.len - 2; i >= 2; i-- {
			if expression_tokens[i].tok != .name || expression_tokens[i - 1].tok != .dot || expression_tokens[i + 1].tok != .lpar {
				continue
			}
			method_close := fastc_matching_rpar(expression_tokens, i + 1) or { continue }
			if method_close != expression_tokens.len - 1 {
				continue
			}
			if static_key := g.static_function_key_for_call(expression_tokens, i) {
				if signature := g.functions[static_key] {
					return signature.return_types.ids.clone()
				}
			}
			receiver_start := fastc_method_receiver_start(expression_tokens, i - 1)
			receiver_type := (g.infer_expression_type(expression_tokens[receiver_start..i - 1]) or { u32(0) })
			if receiver_type == u32(0) {
				break
			}
			method_key, _ := g.resolve_method(receiver_type, expression_tokens[i].lit)
			if signature := g.functions[method_key] {
				return signature.return_types.ids.clone()
			}
			break
		}
	}
	mut name_index := 0
	mut open_index := 1
	if expression_tokens.len >= 4 && expression_tokens[0].tok == .name && expression_tokens[1].tok == .dot && expression_tokens[2].tok == .name {
		name_index = 2
		open_index = 3
	}
	if expression_tokens[open_index].tok == .lsbr
		&& expression_tokens[name_index].lit.contains('_mono_') {
		// An explicit generic call into another module (`util.pair[int](1)`) keeps its type
		// arguments after the specialized name (`util.pair_mono_int[int](1)`).
		type_arguments_close := fastc_matching_delimiter(expression_tokens, open_index, .lsbr,
			.rsbr) or { return []u32{} }
		open_index = type_arguments_close + 1
		if open_index >= expression_tokens.len {
			return []u32{}
		}
	}
	if expression_tokens[name_index].tok !in [.name, .key_select] || expression_tokens[open_index].tok != .lpar {
		return []u32{}
	}
	close := fastc_matching_rpar(expression_tokens, open_index) or { return []u32{} }
	if close != expression_tokens.len - 1 {
		return []u32{}
	}
	function_key := if name_index == 2 && expression_tokens[0].lit !in g.imports && expression_tokens[0].lit != 'C' {
		receiver_type := (g.infer_expression_type(expression_tokens[..1]) or { return []u32{} })
		g.method_function_key(receiver_type, expression_tokens[name_index].lit)
	} else {
		g.function_key_for_call(expression_tokens, name_index)
	}
	// A generic function specialized for this file is registered with the parser.
	signature := g.functions[function_key] or {
		g.mono_functions[function_key] or { return []u32{} }
	}
	return signature.return_types.ids.clone()
}

fn (g &Parser) option_value_type_for_expression(tokens []FastcExpressionToken) u32 {
	if typ := g.infer_expression_type(tokens) {
		if payload := fastc_typed_option_payload(typ) { return payload }
	}
	if normalized := g.normalized_generic_call_tokens(tokens) {
		return g.option_value_type_for_expression(normalized)
	}
	if tokens.len >= 3 && tokens[0].tok == .lpar && tokens.last().tok == .rpar {
		if close := fastc_matching_rpar(tokens, 0) {
			if close == tokens.len - 1 {
				return g.option_value_type_for_expression(tokens[1..tokens.len - 1])
			}
		}
	}
	// A bare option variable carries its wrapped value type on the token or local.
	if tokens.len == 1 && tokens[0].tok == .name {
		if tokens[0].option_value_type != 0 {
			return tokens[0].option_value_type
		}
		if tokens[0].lit !in g.locals {
			if key := g.unqualified_global_key(tokens[0].lit) {
				return g.global_option_types.type_id(key) or { u32(0) }
			}
		}
		local := g.locals[tokens[0].lit] or { return u32(0) }
		return local.option_value_type
	}
	if tokens.len <= 1 {
		return u32(0)
	}
	if signature := g.function_alias_call_signature(tokens) {
		return signature.option_type
	}
	element_call_open := g.fastc_element_call_open(tokens)
	if element_call_open > 0 {
		if signature := g.callable_signature_for_expression(tokens[..element_call_open]) {
			if signature.callable_index_depth == 0 {
				return signature.option_type
			}
		}
	}
	// `Enum.from_string(s)` is a compiler-provided static method returning `?Enum`; its
	// wrapped value type is the enum itself, so an `or {}` recovers the parsed value.
	if tokens.len >= 4 && tokens[0].tok == .name && tokens[1].tok == .dot && tokens[2].tok == .name && tokens[2].lit == 'from_string' && tokens[3].tok == .lpar {
		if enum_key := g.resolve_declared_type_key(tokens[0].lit) {
			if g.declared_kinds[enum_key] == .enum_ {
				return flat.source_type_id(fastc_c_declared_type_name(flat.source_type_name(enum_key)))
			}
		}
	}
	// The module-qualified form, `mod.Enum.from_string(s)`.
	if tokens.len >= 6 && tokens[0].tok == .name && tokens[1].tok == .dot && tokens[2].tok == .name
		&& tokens[3].tok == .dot && tokens[4].tok == .name && tokens[4].lit == 'from_string'
		&& tokens[5].tok == .lpar {
		module_name := g.imports[tokens[0].lit] or { tokens[0].lit }
		if enum_key := flat.source_type_existing_id(fastc_type_key(module_name, tokens[2].lit)) {
			if g.declared_kinds[enum_key] == .enum_ {
				return flat.source_type_id(fastc_c_declared_type_name(flat.source_type_name(enum_key)))
			}
		}
	}
	if map_lookup := g.render_map_lookup_option_expression(tokens) {
		return map_lookup.typ
	}
	if array_lookup := g.render_array_lookup_option_expression(tokens) {
		return array_lookup.typ
	}
	if generic_type_source_id := g.erased_generic_option_value_type_for_expression(tokens) {
		mut w := unsafe { &Parser(g) }
		w.option_value_from_erased_generic = true
		return generic_type_source_id
	}
	// An explicit option cast (`?T(value)` / `?T(none)`) carries its payload type in
	// the cast even though every option shares the erased C type `Option`.
	if tokens.len >= 4 && tokens[0].tok == .question && tokens.last().tok == .rpar {
		for open in 2 .. tokens.len - 1 {
			if tokens[open].tok != .lpar {
				continue
			}
			close := fastc_matching_rpar(tokens, open) or { continue }
			if close == tokens.len - 1 {
				return g.type_from_expression_tokens(tokens[1..open]) or {
					g.fixed_array_type_from_expression_tokens(tokens[1..open]) or { u32(0) }
				}
			}
			break
		}
	}
	for open in 1 .. tokens.len - 1 {
		if tokens[open].tok != .lsbr || tokens[open - 1].tok != .name {
			continue
		}
		close := fastc_matching_delimiter(tokens, open, .lsbr, .rsbr) or { continue }
		if close + 1 >= tokens.len || tokens[close + 1].tok != .lpar {
			continue
		}
		mut normalized := tokens[..open].clone()
		normalized << tokens[close + 1..]
		return g.option_value_type_for_expression(normalized)
	}
	// A member access to an option FIELD (`if mut v := x.f {` where `f ?T`): the field's
	// erased C type is `Option`, so recover the wrapped value type recorded on the field.
	if tokens.len >= 3 && tokens.last().tok == .name && tokens[tokens.len - 2].tok == .dot {
		receiver_type := (g.infer_expression_type(tokens[..tokens.len - 2]) or { u32(0) })
		if receiver_type != u32(0) {
			if field := g.struct_field_metadata(receiver_type, tokens.last().lit) {
				if field.option_value_type != 0 { return field.option_value_type }
			}
			if payload := g.sumtype_common_option_value_type(receiver_type, tokens.last().lit) {
				return payload
			}
			receiver_layout := flat.source_type_name(fastc_trim_pointer_type(fastc_normalize_inferred_type(receiver_type)))
			field_name := tokens.last().lit
			if fields := g.struct_field_info[receiver_layout] {
				for field in fields {
					if field.name == field_name && field.option_value_type != u32(0) {
						return field.option_value_type
					}
				}
			}
		}
	}
	// A method call whose receiver spans several tokens (`qb.conn.select(...)`):
	// find the trailing `.method(args)` and resolve the receiver's type so the
	// method's option payload type is known. The single-token and module-qualified
	// forms below cannot see past the first receiver token.
	if tokens.len >= 5 && tokens.last().tok == .rpar {
		for i := tokens.len - 2; i >= 2; i-- {
			if tokens[i].tok != .name || tokens[i - 1].tok != .dot || tokens[i + 1].tok != .lpar {
				continue
			}
			method_close := fastc_matching_rpar(tokens, i + 1) or { continue }
			if method_close != tokens.len - 1 {
				continue
			}
			receiver_start := fastc_method_receiver_start(tokens, i - 1)
			receiver_type := (g.infer_expression_type(tokens[receiver_start..i - 1]) or { u32(0) })
			if receiver_type == u32(0) {
				break
			}
			if field := g.struct_field_metadata(receiver_type, tokens[i].lit) {
				if field.is_function && field.fn_option_value_type != u32(0) {
					return field.fn_option_value_type
				}
				if alias := g.functions[flat.source_type_name(fastc_trim_pointer_type(field.typ))] {
					return alias.option_type
				}
			}
			method_key, _ := g.resolve_method(receiver_type, tokens[i].lit)
			if method_key in g.functions {
				method_signature := g.functions[method_key]
				return method_signature.option_type
			}
			if specialized := g.mono_functions[method_key] {
				return specialized.option_type
			}
			break
		}
	}
	if tokens.len < 3 {
		return u32(0)
	}
	mut name_index := 0
	mut open_index := 1
	if tokens.len >= 4 && tokens[0].tok == .name && tokens[1].tok == .dot && tokens[2].tok == .name {
		name_index = 2
		open_index = 3
	}
	if tokens[name_index].tok !in [.name, .key_select] || tokens[open_index].tok != .lpar {
		return u32(0)
	}
	close := fastc_matching_rpar(tokens, open_index) or { return u32(0) }
	if close != tokens.len - 1 {
		return u32(0)
	}
	if name_index == 0 {
		// Calling an option-returning function-pointer parameter (`f(x) or {…}`).
		if local := g.locals[tokens[0].lit] {
			if local.fn_option_value_type != u32(0) {
				return local.fn_option_value_type
			}
			if alias := g.functions[flat.source_type_name(fastc_trim_pointer_type(local.typ))] {
				return alias.option_type
			}
		}
	}
	if static_key := g.static_function_key_for_call(tokens, name_index) {
		static_signature := g.functions[static_key]
		return static_signature.option_type
	}
	function_key := if name_index == 2 && tokens[0].lit !in g.imports && tokens[0].lit != 'C' {
		receiver_type := g.infer_expression_type(tokens[..1]) or { return u32(0) }
		method_key, _ := g.resolve_method(receiver_type, tokens[name_index].lit)
		method_key
	} else {
		g.function_key_for_call(tokens, name_index)
	}
	signature := if function_key in g.functions {
		g.functions[function_key]
	} else {
		g.mono_functions[function_key] or { return u32(0) }
	}
	return signature.option_type
}

fn (g &Parser) erased_generic_option_value_type_for_expression(tokens []FastcExpressionToken) ?u32 {
	if tokens.len < 5 || tokens.last().tok != .rpar {
		return none
	}
	for i := tokens.len - 2; i >= 2; i-- {
		if tokens[i].tok != .name || tokens[i - 1].tok != .dot || tokens[i + 1].tok != .lpar {
			continue
		}
		call_end := fastc_matching_rpar(tokens, i + 1) or { continue }
		if call_end != tokens.len - 1 {
			continue
		}
		receiver_start := fastc_method_receiver_start(tokens, i - 1)
		receiver_tokens := tokens[receiver_start..i - 1]
		if receiver_tokens.len < 3 || receiver_tokens.last().tok != .name || receiver_tokens[receiver_tokens.len - 2].tok != .dot {
			return none
		}
		owner_type := (g.infer_expression_type(receiver_tokens[..receiver_tokens.len - 2]) or {
			return none
		})
		field := g.struct_field_metadata(owner_type, receiver_tokens.last().lit) or { return none }
		generic_argument := if field.generic_argument_type != 0 {
			field.generic_argument_type
		} else {
			g.alias_base_types.type_id(fastc_alias_generic_argument_key(flat.source_type_name(fastc_trim_pointer_type(field.typ)))) or {
				return none
			}
		}
		receiver_type := g.infer_expression_type(receiver_tokens) or { return none }
		method_key, _ := g.resolve_method(receiver_type, tokens[i].lit)
		signature := g.functions[method_key] or { return none }
		if signature.return_type in [fastc_type_option, fastc_type_result] && signature.option_type == flat.source_type_voidptr {
			return generic_argument
		}
		return none
	}
	return none
}

fn (g &Parser) last_expression_is_statement() bool {
	return g.expression_tokens_are_statement(g.last_expression)
}

fn (g &Parser) expression_tokens_are_statement(expression_tokens []FastcExpressionToken) bool {
	tokens := if g.selfhost && expression_tokens.len > 0 && expression_tokens.last().tok == .not {
		expression_tokens[..expression_tokens.len - 1]
	} else {
		expression_tokens
	}
	if g.function_alias_call_open(tokens) >= 0 {
		return true
	}
	if g.selfhost && tokens.len > 0 && tokens.last().tok == .rpar && g.fastc_element_call_open(tokens) >= 0 {
		// `arr[i](args)` calls the function value the element holds.
		return true
	}
	for open in 1 .. tokens.len - 1 {
		if tokens[open].tok != .lsbr || tokens[open - 1].tok != .name {
			continue
		}
		close := fastc_matching_delimiter(tokens, open, .lsbr, .rsbr) or { continue }
		if close + 1 >= tokens.len || tokens[close + 1].tok != .lpar {
			continue
		}
		mut normalized := tokens[..open].clone()
		normalized << tokens[close + 1..]
		return g.expression_tokens_are_statement(normalized)
	}
	if g.selfhost {
		for item in tokens {
			if item.is_statement {
				return true
			}
		}
	}
	if (g.selfhost || g.translated) && fastc_expression_tokens_contain_assignment_or_mutation(tokens) {
		return true
	}
	if g.selfhost && fastc_expression_tokens_contain(tokens, .left_shift) {
		return true
	}
	if g.selfhost && fastc_expression_tokens_contain_statement_method(tokens) {
		return true
	}
	if tokens.len >= 4 {
		for i in 2 .. tokens.len - 1 {
			if tokens[i].tok != .name || tokens[i - 1].tok != .dot || tokens[i + 1].tok != .lpar {
				continue
			}
			call_end := fastc_matching_rpar(tokens, i + 1) or { continue }
			if call_end != tokens.len - 1 {
				continue
			}
			receiver_start := fastc_method_receiver_start(tokens, i - 1)
			receiver_type := g.infer_expression_type(tokens[receiver_start..i - 1]) or { continue }
			if tokens[i].lit == 'wait' && (flat.source_type_query(receiver_type).has(.c_thread_prefix) || (flat.source_type_query(receiver_type).has(.c_array_prefix) && flat.source_type_query(g.array_element_type(receiver_type) or { u32(0) }).has(.c_thread_prefix))) {
				// Generated thread waiters are absent from g.functions, but joining a spawn
				// (or every spawn in a `[]thread` via `.wait()`) is a valid standalone
				// statement even when the joined value is discarded.
				return true
			}
			resolved_method_key, _ := g.resolve_method(receiver_type, tokens[i].lit)
			if resolved_method_key in g.functions || resolved_method_key in g.mono_functions || g.struct_member_type(receiver_type, tokens[i].lit) != u32(0) {
				return true
			}
			if tokens[i].lit == 'free' {
				// A struct's auto-generated `free()` (no explicit method) is a valid
				// statement; FastC compiles it to a no-op under `-gc none`.
				return true
			}
		}
	}
	if tokens.len == 2 && tokens[0].tok == .name && tokens[1].tok in [.inc, .dec] {
		return true
	}
	mut name_index := 0
	mut open_index := 1
	if tokens.len >= 4 && tokens[0].tok == .name && tokens[1].tok == .dot && tokens[2].tok == .name {
		name_index = 2
		open_index = 3
	}
	if tokens.len <= open_index + 1 || tokens[name_index].tok !in [.name, .key_select] || tokens[open_index].tok != .lpar {
		return false
	}
	call_close := fastc_matching_rpar(tokens, open_index) or { return false }
	if call_close != tokens.len - 1 {
		return false
	}
	name := tokens[name_index].lit
	function_key := g.function_key_for_call(tokens, name_index)
	if name_index == 0 {
		if local := g.locals[name] {
			if fastc_callable_signature(local.typ) != none { return true }
			if local.fn_return_type != u32(0) {
				return true
			}
			// Calling a value whose type is a `type X = fn (...)` alias is a statement.
			if g.fn_alias_return_types.contains(flat.source_type_name(fastc_trim_pointer_type(local.typ))) {
				return true
			}
		} else if global_key := g.unqualified_global_key(name) {
			// So is calling a function value held by a `__global`.
			global_type := g.global_types.type_id(global_key) or { u32(0) }
			// An initializer `fn () {}` types it with its literal's `__vf_fn_type_` typedef.
			global_type_name := flat.source_type_name(fastc_trim_pointer_type(global_type))
			if global_type != u32(0) && (fastc_callable_signature(global_type) != none
				|| global_type_name.starts_with('__vf_fn_type_')
				|| g.fn_alias_return_types.contains(global_type_name)) {
				return true
			}
		}
	}
	// An on demand monomorphized call is rewritten to its instance name (`take_mono_Payload`),
	// which is registered in `mono_functions` rather than in `functions`.
	return function_key in g.functions || function_key in g.mono_functions
		|| (name_index == 0 && name in ['print', 'println'])
}

// has_constant_callables reports whether any constant stores function values. File parsers
// see a fixed constant table and cache the answer; constant parsers extend the table.
fn (g &Parser) has_constant_callables() bool {
	if g.declaration_initializer_mode {
		return g.constant_types.contains(fastc_constant_callables_present_key)
	}
	if !g.constant_callables_checked {
		mut w := unsafe { &Parser(g) }
		w.constant_callables_checked = true
		w.constant_callables_present = g.constant_types.contains(fastc_constant_callables_present_key)
	}
	return g.constant_callables_present
}

// constant_callable_signature returns the signature of a function value stored in the
// constant `module_name.name`, with the array dimensions in front of it.
fn (g &Parser) constant_callable_signature(module_name string, name string) ?FastcFunctionSignature {
	if !g.has_constant_callables() {
		return none
	}
	key := fastc_constant_key(module_name, name)
	if !g.constant_types.contains(key) {
		return none
	}
	for depth in 0 .. 4 {
		if callable_type := g.constant_types.type_id(fastc_constant_callable_key(key, depth)) {
			signature := fastc_callable_signature(callable_type) or { return none }
			return FastcFunctionSignature{
				...signature
				callable_index_depth: depth
			}
		}
	}
	return none
}

fn (g &Parser) callable_signature_for_expression(expression []FastcExpressionToken) ?FastcFunctionSignature {
	tokens := fastc_strip_paren_tokens(expression)
	array_end := if tokens.len > 0 && tokens.last().tok == .not {
		tokens.len - 1
	} else {
		tokens.len
	}
	if array_end >= 3 && tokens[0].tok == .lsbr {
		if close := fastc_matching_delimiter_before(tokens, 0, array_end, .lsbr, .rsbr) {
			if close == array_end - 1 {
				items := fastc_expression_list_items(tokens, 1, close) or { return none }
				if items.len == 0 { return none }
				first := g.callable_signature_for_expression(items[0]) or { return none }
				return FastcFunctionSignature{ ...first, callable_index_depth: first.callable_index_depth + 1 }
			}
		}
	}
	if tokens.len >= 4 && tokens.last().tok == .rsbr {
		mut depth := 0
		mut open := -1
		for index := tokens.len - 1; index >= 0; index-- {
			if tokens[index].tok == .rsbr {
				depth++
			} else if tokens[index].tok == .lsbr {
				depth--
				if depth == 0 {
					open = index
					break
				}
			}
		}
		if open > 0 {
			base_type := g.infer_expression_type(tokens[..open]) or { return none }
			if g.array_element_type(base_type) != none {
				if base := g.callable_signature_for_expression(tokens[..open]) {
					if base.callable_index_depth > 0 {
						return FastcFunctionSignature{ ...base, callable_index_depth: base.callable_index_depth - 1 }
					}
				}
				element_type := g.array_element_type(base_type) or { return none }
				return g.functions[flat.source_type_name(element_type)] or {
					g.functions[flat.source_type_name(g.semantic_type_key(element_type))] or {
						g.mono_functions[flat.source_type_name(element_type)] or { return none }
					}
				}
			}
		}
	}
	if tokens.len == 1 && tokens[0].tok == .name {
		if local := g.locals[tokens[0].lit] {
			if signature := g.mono_functions[local.fn_signature_key] {
				return signature
			}
			if signature := g.functions[local.typ_text()] {
				return signature
			}
			if signature := g.mono_functions[local.typ_text()] { return signature }

			if signature := fastc_callable_signature(local.typ) { return signature }
			if local.fn_return_type != 0 {
				return FastcFunctionSignature{ return_type: local.fn_return_type, option_type: local.fn_option_value_type }
			}
			return none
		}
		if signature := g.constant_callable_signature(g.module_name, tokens[0].lit) {
			return signature
		}
		return g.functions[g.function_key_for_call(tokens, 0)] or { return none }
	}
	if tokens.len == 3 && tokens[0].tok == .name && tokens[1].tok == .dot && tokens[2].tok == .name
		&& g.has_constant_callables() {
		if imported_module := g.imports[tokens[0].lit] {
			if signature := g.constant_callable_signature(imported_module, tokens[2].lit) {
				return signature
			}
		}
	}
	if tokens.len in [3, 5] && tokens.last().tok == .name {
		if function_key := g.static_function_key_for_call(tokens, tokens.len - 1) {
			return g.functions[function_key] or { return none }
		}
	}
	if tokens.len >= 3 && tokens[tokens.len - 2].tok == .dot && tokens.last().tok == .name {
		receiver_type := g.infer_expression_type(tokens[..tokens.len - 2]) or { return none }
		field := g.struct_field_metadata(receiver_type, tokens.last().lit) or { return none }
		if field.is_function {
			return FastcFunctionSignature{
				parameter_types: field.fn_parameter_types
				return_type:     field.fn_return_type
				option_type:     field.fn_option_value_type
			}
		}
		return g.functions[field.typ_text()] or { return none }
	}
	if tokens.len < 3 || tokens.last().tok != .rpar {
		return none
	}
	mut name_index := 0
	mut open_index := 1
	if tokens.len >= 4 && tokens[1].tok == .dot && tokens[2].tok == .name {
		name_index = 2
		open_index = 3
	}
	if tokens[name_index].tok != .name || tokens[open_index].tok != .lpar {
		return none
	}
	close := fastc_matching_rpar(tokens, open_index) or { return none }
	if close != tokens.len - 1 {
		return none
	}
	factory_key := if name_index == 2 && tokens[0].lit !in g.imports && tokens[0].lit != 'C' {
		receiver_type := g.infer_expression_type(tokens[..1]) or { return none }
		key, _ := g.resolve_method(receiver_type, tokens[2].lit)
		key
	} else {
		g.function_key_for_call(tokens, name_index)
	}
	factory := g.functions[factory_key] or {
		g.mono_functions[factory_key] or { return none }
	}
	if signature := fastc_callable_signature(factory.return_type) { return signature }
	if signature := g.functions[factory.return_type_text()] { return signature }
	if factory.return_type != flat.source_type_voidptr || factory.returned_fn_return_type == 0 {
		return none
	}
	return FastcFunctionSignature{
		parameter_types: factory.returned_fn_parameter_types
		return_type:     factory.returned_fn_return_type
		option_type:     factory.returned_fn_option_value_type
	}
}

fn (mut g Parser) parse_declaration_after_name(name string, is_mut bool, is_static bool, is_volatile bool) ! {
	if !g.selfhost && name != '_' && name in g.locals {
		return g.unsupported('redeclaration of `${name}`')
	}
	g.next()
	if g.source_has_packed && g.tok == .lsbr {
		if info := fastc_scan_packed_type(mut g.s) {
			g.packed_declaration(name, is_mut, info)
			return
		}
	}
	if g.source_has_packed && g.tok == .name {
		if info := g.packed_wide_operand(g.lit, g.s) {
			value, comparison := g.packed_wide_value(info)!
			typ := if comparison { flat.source_type_bool } else { info.elem }
			ctype := if comparison { 'bool' } else { 'VfpValue' }
			g.set_scoped_local(name, FastcLocal{ typ: typ, is_mut: is_mut })
			g.write_line('${ctype} ${fastc_c_value_identifier(name)} = ${value};')
			g.consume_statement_end()
			return
		}
	}
	if g.tok == .name && g.lit == 'sql' && 'sql' !in g.locals {
		mut lookahead := g.s
		if lookahead.scan() == .name {
			return g.parse_orm_sql_select_declaration(name, is_mut)
		}
	}
	// A bare `name := expr` has no declared target type; clear any expected type left over from
	// a previous statement so the RHS (e.g. an `or {}` block, which adopts the expected type as
	// its value type) infers its own type rather than a stale one.
	previous_declaration_expected := g.expected_expression_type
	g.expected_expression_type = 0
	mut expression := g.read_expression([token.Token.semicolon, token.Token.rcbr,
		token.Token.attribute])!
	g.expected_expression_type = previous_declaration_expected
	packed_elem := if g.source_has_packed {
		rhs := fastc_strip_paren_tokens(g.last_expression)
		if rhs.len == 1 { rhs[0].packed_elem } else { u32(0) }
	} else {
		u32(0)
	}
	if g.selfhost && g.last_expression.len == 1 && g.last_expression[0].tok == .name
		&& !g.last_expression[0].has_source() {
		if local := g.locals[g.last_expression[0].lit] {
			if local.smartcast_copy_is_boxed {
				g.last_expression_type = if local.original_is_reference() {
					flat.source_type_syntax(local.smartcast_origin_type).c_pointer_base()
				} else {
					local.smartcast_origin_type
				}
				expression = if local.original_is_reference() {
					'(*${local.smartcast_origin_source})'
				} else {
					local.smartcast_origin_source
				}
			}
		}
	}
	g.skip_statement_attributes()!
	if expression.len == 0 {
		return g.unsupported('empty declaration')
	}
	// Record whether this bool is `x is A && y is B && …`, so a later `name && x.field` narrows
	// `x`/`y` (V's smart-cast-through-a-bool-variable). Computed now while g.last_expression is the
	// just-read RHS; attached to the scoped local below.
	bool_implications := if g.selfhost {
		g.compute_bool_is_implications(g.last_expression)
	} else {
		[]FastcBoolImplication{}
	}
	option_value_type := if g.selfhost {
		if g.last_expression.len == 0 {
			g.last_option_value_type
		} else {
			g.option_value_type_for_expression(g.last_expression)
		}
	} else {
		u32(0)
	}
	g.consume_statement_end()
	if name == '_' {
		if !is_static && g.last_expression.len == 1 && g.last_expression[0].is_capturing_closure {
			temporary := g.temporary_name('discarded_closure')
			declaration_type := g.declaration_c_type(g.last_expression_type, expression)
			g.write_line('${declaration_type} ${temporary} = (${expression});')
			destroy := g.c_function_name_for_key(fastc_function_key('builtin.closure', 'closure_try_destroy'))
			g.write_line('${destroy}((voidptr)${temporary});')
		} else {
			g.write_line('(void)(${expression});')
		}
		return
	}
	// GNU typeof is unevaluated and is supported by bundled TinyCC. It lets the
	// direct path preserve V's `:=` without running any inference or type checker.
	// A self-host has already inferred the C type, so spelling that type directly
	// avoids duplicating large statement expressions in the generated source.
	// A local named like a C function it calls (`read := C.read(...)`) would shadow that
	// function in its own initializer.
	c_name := if 'C.${name}' in g.functions {
		'_v_local_${name}'
	} else {
		fastc_c_value_identifier(name)
	}
	local_c_name := if c_name.starts_with('_v_local_') { c_name } else { '' }
	normalized_type := fastc_normalize_inferred_type(g.last_expression_type)
	local_type_id := if g.selfhost && g.last_expression_type == u32(0) {
		flat.source_type_int
	} else {
		normalized_type
	}
	local_type := flat.source_type_name(local_type_id)
	if g.selfhost && flat.source_type_query(local_type_id).has(.c_fixed_array_prefix) && !flat.source_type_query(local_type_id).has(.c_pointer_suffix)
		&& g.fixed_array_uses_raw_storage(fastc_strip_paren_tokens(g.last_expression)) {
		// Struct fields and globals store fixed arrays as raw C arrays; a local
		// owns a by-value wrapper and must copy the elements into its data field.
		fastc_collect_referenced_fixed_array_types(local_type, mut g.fixed_array_types)
		temporary := g.temporary_name('fixed_copy')
		expression = '({ ${local_type} ${temporary}; memcpy(${temporary}.data, ${expression}, sizeof(${temporary}.data)); ${temporary}; })'
	}
	mut declaration_type := if g.selfhost && local_type_id != 0 && !flat.source_type_shape(local_type_id).has(.function_spaced) {
		fastc_output_c_type(local_type)
	} else {
		'__typeof__((${expression}))'
	}
	if expression.starts_with('"') {
		// C's typeof preserves the literal's array type. Decay C strings to a
		// pointer while retaining the ordinary V string runtime type.
		declaration_type = if local_type_id == flat.source_type_charptr {
			'charptr'
		} else {
			'string'
		}
	} else if normalized_type == flat.source_type_int {
		// V's platform `int` is i64 on 64-bit targets. C `__typeof__` would keep
		// integer literals and C-int expressions at 32 bits and silently truncate.
		declaration_type = fastc_platform_int_c_type
	} else if expression.starts_with('({')
		&& (expression.contains('for (') || expression.contains('switch (')
			|| expression.contains('return ')) && g.last_expression_type != u32(0) && local_type_id != 0 {
		// TinyCC cannot take `__typeof__` of a statement expression that runs a `for` loop (as an
		// array `{len:, init:}` initializer lowers to), a `switch` (as a sum-type common-field
		// read lowers to), or a `return` (an `x or { return … }` propagation), so name the known
		// result type directly instead of inferring it back from the expression.
		declaration_type = local_type
	}
	// A composite spelled here (`Map_string_Array_string` from a map literal) may be named by
	// no signature or field; register it so it gets its typedef.
	fastc_register_composite_type(flat.source_type_id(declaration_type), mut g.composite_types)
	if is_volatile {
		declaration_type = 'volatile ${declaration_type}'
	}
	// `@[heap]` promises that a struct's addresses outlive the frame that made it,
	// so a callee may store `&local` or a `mut local` argument. As in the C
	// backend, every local of such a struct lives on the heap: the C variable
	// holds the pointer and the V local is a reference to it. So does a local whose
	// struct whose address the function returns or stores (scan_escaping_address_locals).
	if g.selfhost && !is_static && !is_volatile && local_type_id != 0
		&& !fastc_is_pointer_type(local_type_id) && (local_type in g.heap_structs
		|| (name in g.escaping_address_locals
			&& g.declared_kinds[g.semantic_type_key(local_type_id)] == .struct_
			&& !local_type.starts_with('Array_') && !local_type.starts_with('FixedArray_')
			&& !local_type.starts_with('Map_'))) {
		storage_type := fastc_output_c_type(local_type)
		pointer_type := flat.source_type_composition_two(.concat, local_type_id, flat.source_type_id('*'))
		g.write_line('${storage_type} *${c_name};')
		g.write_line('${c_name} = (${storage_type} *)${fastc_heap_copy_expression(storage_type, expression)};')
		g.set_scoped_local(name, FastcLocal{
			is_mut:        is_mut
			is_reference:  true
			is_heap_value: true
			typ:           pointer_type
			c_name:        local_c_name
		})
		return
	}
	if is_static {
		// V function statics may have runtime initializers. Keep C static storage and guard
		// the assignment so later calls (including at-exit callbacks) see the retained value.
		init_guard := g.temporary_name('static_init')
		g.write_line('static ${declaration_type} ${c_name};')
		g.write_line('static bool ${init_guard};')
		g.write_line('if (!${init_guard}) { ${init_guard} = true; ${c_name} = (${expression}); }')
	} else {
		if expression.contains('({') {
			g.write_line('${declaration_type} ${c_name};')
			g.write_line('${c_name} = (${expression});')
		} else {
			g.write_line('${declaration_type} ${c_name} = (${expression});')
		}
	}
	mut function_alias := g.functions[local_type] or {
		fastc_callable_signature(local_type_id) or {
			if g.last_expression.len == 1 {
				g.mono_functions[g.last_expression[0].lit] or { FastcFunctionSignature{} }
			} else {
				FastcFunctionSignature{}
			}
		}
	}
	mut fn_signature_key := if g.last_expression.len == 1 { g.last_expression[0].lit } else { '' }
	if signature := g.callable_signature_for_expression(g.last_expression) {
		function_alias = signature
		fn_signature_key = g.callback_signature_key()
		g.mono_functions[fn_signature_key] = signature
	}
	g.set_scoped_local(name, FastcLocal{
		packed_elem:          packed_elem
		is_mut:               is_mut
		c_name:               local_c_name
		typ:                  local_type_id
		option_value_type:    option_value_type
		fn_return_type:       if function_alias.callable_index_depth == 0 {
			function_alias.return_type
		} else {
			0
		}
		fn_option_value_type: if function_alias.callable_index_depth == 0 {
			function_alias.option_type
		} else {
			0
		}
		fn_signature_key:     fn_signature_key
		bool_implications:    bool_implications
		chan_element_type:    g.channel_element_type(g.last_expression)
	})
	if !is_static && g.last_expression.len == 1 && g.last_expression[0].is_capturing_closure
		&& g.local_closure_has_only_scoped_calls(name) {
		g.add_local_closure_cleanup(name)
	}
}

fn fastc_normalize_inferred_type(typ u32) u32 {
	if typ == fastc_type_integer_literal || typ == fastc_type_negative_integer_literal {
		return flat.source_type_int
	}
	if typ == fastc_type_float_literal {
		return flat.source_type_f64
	}
	if typ == flat.source_type_nil {
		return flat.source_type_voidptr
	}
	return typ
}

fn (g &Parser) declaration_c_type(inferred_type_source_id u32, expression string) string {
	if g.selfhost && inferred_type_source_id != 0 {
		normalized := fastc_normalize_inferred_type(inferred_type_source_id)
		if !flat.source_type_shape(normalized).has(.function_spaced) {
			mut w := unsafe { &Parser(g) }
			fastc_register_composite_type(normalized, mut w.composite_types)
			return fastc_output_c_type(flat.source_type_name(normalized))
		}
	}
	return '__typeof__((${expression}))'
}

// Postfix local and assignment attributes are separate from their value expressions.
// Skipping their syntax must not set attributes for the next function or global.
fn (mut g Parser) skip_statement_attributes() ! {
	for g.tok == .attribute {
		g.tok = fastc_skip_attribute(mut g.s)!
		g.lit = g.s.lit
	}
}

fn (mut g Parser) consume_statement_end() {
	if g.tok == .semicolon {
		g.next()
	}
}

fn (g &Parser) token_source() string {
	if g.lit.len > 0 {
		return g.lit
	}
	return g.tok.str()
}

fn (mut g Parser) write_line(line string) {
	if g.capturing_defer {
		indented_line := '\t'.repeat(g.indent) + line
		g.captured_defer_lines << indented_line
		return
	}
	for _ in 0 .. g.indent {
		g.out.write_u8(`\t`)
	}
	g.out.writeln(line)
}

// parse_orm_sql_statement lowers a `sql db { ... }` ORM statement into ordinary V
// source (runtime metadata construction plus a Connection method call) and
// re-scans that source. The `sql` keyword has already been consumed, so g.tok is
// positioned at the connection expression.
fn (mut g Parser) parse_orm_sql_statement() ! {
	// The lowering references `orm.Table`/`orm.QueryData`/`orm.Primitive`, so the
	// `orm` module must be in scope for those to resolve. Files that use `sql` without
	// importing `orm` (V normally injects it for them) fall back to the diagnostic
	// until FastC injects the import in a pre-pass.
	if 'orm' !in g.imports && g.module_name != 'orm' {
		return g.unsupported('ORM `sql` statements (comptime query generation is unavailable)')
	}
	db_source, block_source, unwrap := g.capture_orm_sql_block()!
	mut trailing := unwrap
	if g.tok == .key_or {
		or_source := g.capture_orm_or_block()!
		trailing = ' or { ${or_source} }'
	}
	lowering := g.build_orm_lowering(db_source, block_source, trailing)!
	// Re-scan the generated V as ordinary source. A fresh C block scopes the
	// temporaries so several `sql` blocks in one function cannot collide.
	saved_tok := g.tok
	saved_lit := g.lit
	saved_s := g.s
	file := token.File.unindexed('orm_sql', lowering.len)
	g.s = scanner.new_scanner(g.prefs, .normal)
	g.s.init(file, lowering)
	g.next()
	g.write_line('{')
	g.indent++
	outer_locals := g.locals.clone()
	for g.tok != .eof {
		g.parse_statement()!
		g.skip_semicolons()
	}
	g.locals = outer_locals.clone()
	g.indent--
	g.write_line('}')
	g.s = saved_s
	g.tok = saved_tok
	g.lit = saved_lit
}

// capture_orm_sql_block splits `db { ... }[!]` into the connection expression
// source, the raw query-block body, and any trailing `!` propagation marker,
// consuming all of them from the main scanner.
fn (mut g Parser) capture_orm_sql_block() !(string, string, string) {
	db_start := g.s.pos
	mut depth := 0
	for g.tok != .eof {
		if g.tok == .lpar || g.tok == .lsbr {
			depth++
		} else if g.tok == .rpar || g.tok == .rsbr {
			depth--
		} else if g.tok == .lcbr && depth == 0 {
			break
		}
		g.next()
	}
	if g.tok != .lcbr {
		return g.unsupported('ORM `sql`: expected `{` after the connection')
	}
	db_source := g.s.src[db_start..g.s.pos].trim_space()
	g.next() // consume `{`
	block_start := g.s.pos
	mut block_depth := 0
	mut block_end := -1
	for g.tok != .eof {
		if g.tok == .lcbr {
			block_depth++
		} else if g.tok == .rcbr {
			if block_depth == 0 {
				block_end = g.s.pos
				break
			}
			block_depth--
		}
		g.next()
	}
	if block_end < 0 {
		return g.unsupported('ORM `sql`: unterminated query block')
	}
	block_source := g.s.src[block_start..block_end]
	g.next() // consume `}`
	mut trailing := ''
	if g.tok == .not {
		trailing = '!'
		g.next()
	}
	return db_source, block_source, trailing
}

// build_orm_lowering parses one ORM query block and returns the V source it lowers
// to. Only `insert` is handled so far; other operations report as unsupported.
fn (g &Parser) build_orm_lowering(db_source string, block_source string, trailing string) !string {
	file := token.File.unindexed('orm_query', block_source.len)
	mut s := scanner.new_scanner(g.prefs, .normal)
	s.init(file, block_source)
	mut tok := s.scan()
	if tok != .name {
		return g.unsupported('ORM `sql`: empty query block')
	}
	operation := s.lit
	if operation == 'insert' {
		// `insert <value> into <Table>`
		tok = s.scan()
		value_start := s.pos
		mut value_end := -1
		mut table_name := ''
		for tok != .eof {
			if tok == .name && s.lit == 'into' {
				value_end = s.pos
				tok = s.scan()
				if tok == .name {
					table_name = s.lit
				}
				break
			}
			tok = s.scan()
		}
		if value_end < 0 || table_name == '' {
			return g.unsupported('ORM `sql`: malformed `insert`')
		}
		value_source := block_source[value_start..value_end].trim_space()
		return g.build_orm_insert(db_source, value_source, table_name, trailing)
	}
	if operation == 'update' {
		return g.build_orm_update(db_source, block_source, trailing)
	}
	if operation == 'delete' {
		return g.build_orm_delete(db_source, block_source, trailing)
	}
	if operation == 'create' {
		return g.build_orm_create(db_source, block_source, trailing)
	}
	if operation == 'drop' {
		return g.build_orm_drop(db_source, block_source, trailing)
	}
	return g.unsupported('ORM `sql` `${operation}` (not lowered yet)')
}

// fastc_orm_where_op maps a V comparison token to the `orm.OperationKind` variant
// name for a `where` clause, or '' for an operator the update lowering cannot express.
fn fastc_orm_where_op(tok token.Token) string {
	return match tok {
		.eq { 'eq' }
		.ne { 'neq' }
		.gt { 'gt' }
		.lt { 'lt' }
		.ge { 'ge' }
		.le { 'le' }
		else { '' }
	}
}

// build_orm_update emits the V source for `update <Table> set <f> = <v>, ... where
// <f> <op> <v> [&&/|| ...]`. The `set` pairs fill the `data` QueryData (one boxed
// Primitive per assignment) and the `where` conditions fill the `where` QueryData
// (Primitive value + OperationKind + is_and joiners), then it calls the connection's
// `update`. Values are captured as source spans and boxed via `orm.Primitive(<expr>)`.
fn (g &Parser) build_orm_update(db_source string, block_source string, trailing string) !string {
	file := token.File.unindexed('orm_update', block_source.len)
	mut s := scanner.new_scanner(g.prefs, .normal)
	s.init(file, block_source)
	mut tok := s.scan()
	for tok == .semicolon {
		tok = s.scan()
	}
	if tok != .name || s.lit != 'update' {
		return g.unsupported('ORM `sql`: expected `update`')
	}
	tok = s.scan()
	if tok != .name {
		return g.unsupported('ORM `sql`: expected a row type after `update`')
	}
	table_name := s.lit
	tok = s.scan()
	if tok != .name || s.lit != 'set' {
		return g.unsupported('ORM `sql`: expected `set` in `update`')
	}
	tok = s.scan()
	mut set_fields := []string{}
	mut set_values := []string{}
	for tok != .eof {
		if tok != .name {
			return g.unsupported('ORM `sql`: expected a field name in `set`')
		}
		field_name := s.lit
		tok = s.scan()
		if tok != .assign {
			return g.unsupported('ORM `sql`: expected `=` in `set`')
		}
		tok = s.scan()
		value_start := s.pos
		mut value_end := s.offset
		mut depth := 0
		for tok != .eof {
			if tok in [.lpar, .lsbr, .lcbr] {
				depth++
			} else if tok in [.rpar, .rsbr, .rcbr] {
				depth--
			} else if depth == 0 && tok == .comma {
				break
			} else if depth == 0 && tok == .name && s.lit == 'where' {
				break
			}
			value_end = s.offset
			tok = s.scan()
		}
		set_fields << field_name
		set_values << block_source[value_start..value_end].trim_space()
		if tok == .comma {
			tok = s.scan()
			continue
		}
		break
	}
	if set_fields.len == 0 {
		return g.unsupported('ORM `sql`: `update` has no `set` assignments')
	}
	where_lines, _ := g.build_orm_where_lines(mut s, block_source, tok)!
	mut out := "mut __orm_table := orm.Table{ name: '${table_name}' }\n"
	out += 'mut __orm_data := orm.QueryData{}\n'
	for i, field_name in set_fields {
		out += "__orm_data.fields << '${field_name}'\n"
		out += '__orm_set_${i} := orm.Primitive(${set_values[i]})\n'
		out += '__orm_data.data << __orm_set_${i}\n'
	}
	out += where_lines
	out += '${db_source}.update(__orm_table, __orm_data, __orm_where)${trailing}\n'
	return out
}

// build_orm_where_lines parses an optional `where <f> <op> <v> [&&/|| ...]` clause
// (the scanner is positioned on the token where the clause would start, `first_tok`)
// and returns the V source that fills a `__orm_where` QueryData with one boxed
// Primitive, OperationKind, and is_and joiner per condition. An absent `where`
// yields an empty QueryData. Shared by `update` and `delete`.
fn (g &Parser) build_orm_where_lines(mut s scanner.Scanner, block_source string, first_tok token.Token) !(string, token.Token) {
	mut tok := first_tok
	mut where_fields := []string{}
	mut where_ops := []string{}
	mut where_values := []string{}
	mut where_is_and := []string{}
	// Parenthesized groups as [start_field_index, end_field_index] pairs, closed in
	// post-order (inner group before outer), mirroring V's ORM QueryData.parentheses.
	mut where_paren_starts := []int{}
	mut where_paren_ends := []int{}
	if tok == .name && s.lit == 'where' {
		tok = s.scan()
		// `is_and[i]` is the operator (&& true / || false) between condition i and i+1 in
		// source order; a boolean tree's explicit `(` / `)` become parentheses groups.
		mut paren_stack := []int{}
		mut pending_is_and := ''
		for tok != .eof {
			if tok == .semicolon {
				tok = s.scan()
				continue
			}
			if tok == .lpar {
				paren_stack << where_fields.len
				tok = s.scan()
				continue
			}
			if tok == .rpar {
				if paren_stack.len > 0 {
					start := paren_stack.last()
					paren_stack.delete_last()
					if where_fields.len > start {
						where_paren_starts << start
						where_paren_ends << where_fields.len - 1
					}
				}
				tok = s.scan()
				continue
			}
			if tok == .and {
				pending_is_and = 'true'
				tok = s.scan()
				continue
			}
			if tok == .logical_or {
				pending_is_and = 'false'
				tok = s.scan()
				continue
			}
			if tok == .name && s.lit in ['order', 'limit', 'offset'] {
				break
			}
			if tok != .name {
				return g.unsupported('ORM `sql`: expected a field name in `where`')
			}
			where_field := s.lit
			tok = s.scan()
			op := fastc_orm_where_op(tok)
			if op == '' {
				return g.unsupported('ORM `sql`: unsupported `where` operator')
			}
			tok = s.scan()
			value_start := s.pos
			mut value_end := s.offset
			mut depth := 0
			for tok != .eof {
				if tok in [.lpar, .lsbr, .lcbr] {
					depth++
				} else if tok in [.rpar, .rsbr, .rcbr] {
					if depth == 0 {
						// A `)` at the value's top level closes a `where` group, not a
						// sub-expression; stop without consuming it.
						break
					}
					depth--
				} else if depth == 0 && (tok == .and || tok == .logical_or || tok == .semicolon) {
					break
				} else if depth == 0 && tok == .name && s.lit in ['order', 'limit', 'offset'] {
					// A trailing `order by` / `limit` / `offset` clause ends the condition;
					// do not swallow it into the value.
					break
				}
				value_end = s.offset
				tok = s.scan()
			}
			if where_fields.len > 0 {
				where_is_and << if pending_is_and == '' { 'true' } else { pending_is_and }
			}
			where_fields << where_field
			where_ops << op
			where_values << block_source[value_start..value_end].trim_space()
			pending_is_and = ''
		}
	}
	mut out := 'mut __orm_where := orm.QueryData{}\n'
	for i, field_name in where_fields {
		out += "__orm_where.fields << '${field_name}'\n"
		out += '__orm_wval_${i} := orm.Primitive(${where_values[i]})\n'
		out += '__orm_where.data << __orm_wval_${i}\n'
		out += '__orm_where.kinds << orm.OperationKind.${where_ops[i]}\n'
	}
	for is_and in where_is_and {
		out += '__orm_where.is_and << ${is_and}\n'
	}
	for i in 0 .. where_paren_starts.len {
		out += '__orm_paren_${i} := [${where_paren_starts[i]}, ${where_paren_ends[i]}]\n'
		out += '__orm_where.parentheses << __orm_paren_${i}\n'
	}
	return out, tok
}

// build_orm_delete emits the V source for `delete from <Table> [where ...]`: it
// builds the where QueryData (shared with `update`) and calls the connection's
// `delete`.
fn (g &Parser) build_orm_delete(db_source string, block_source string, trailing string) !string {
	file := token.File.unindexed('orm_delete', block_source.len)
	mut s := scanner.new_scanner(g.prefs, .normal)
	s.init(file, block_source)
	mut tok := s.scan()
	for tok == .semicolon {
		tok = s.scan()
	}
	if tok != .name || s.lit != 'delete' {
		return g.unsupported('ORM `sql`: expected `delete`')
	}
	tok = s.scan()
	if tok != .name || s.lit != 'from' {
		return g.unsupported('ORM `sql`: expected `from` in `delete`')
	}
	tok = s.scan()
	if tok != .name {
		return g.unsupported('ORM `sql`: expected a row type after `from`')
	}
	table_name := s.lit
	tok = s.scan()
	where_lines, _ := g.build_orm_where_lines(mut s, block_source, tok)!
	mut out := "mut __orm_table := orm.Table{ name: '${table_name}' }\n"
	out += where_lines
	out += '${db_source}.delete(__orm_table, __orm_where)${trailing}\n'
	return out
}

// build_orm_insert emits the V source for `insert <value> into <Table>`: it fills
// an orm.QueryData with one boxed Primitive per row-struct field, then calls the
// connection's `insert` method.
fn (g &Parser) build_orm_insert(db_source string, value_source string, table_name string, trailing string) !string {
	type_key := g.resolve_declared_type_key(table_name) or {
		return g.unsupported('ORM `sql`: unknown row type `${table_name}`')
	}
	c_type := fastc_c_declared_type_name(flat.source_type_name(type_key))
	fields := g.struct_field_info[c_type]
	if fields.len == 0 {
		return g.unsupported('ORM `sql`: row type `${table_name}` has no fields')
	}
	mut out := "mut __orm_table := orm.Table{ name: '${table_name}' }\n"
	out += 'mut __orm_data := orm.QueryData{}\n'
	for i, field in fields {
		if field.is_skip {
			// `@[skip]` fields are not persisted, mirroring V's ORM.
			continue
		}
		out += "__orm_data.fields << '${field.name}'\n"
		// An enum field is persisted as its integer backing.
		field_value := if g.is_enum_type_name(field.typ_text()) {
			'int(${value_source}.${field.name})'
		} else {
			'${value_source}.${field.name}'
		}
		// Box the field value through an intermediate declaration: a cast on a
		// declaration's right-hand side is boxed into the `orm.Primitive` sum type,
		// whereas a cast nested directly in the `<<` append renders as a raw C cast.
		out += '__orm_value_${i} := orm.Primitive(${field_value})\n'
		out += '__orm_data.data << __orm_value_${i}\n'
	}
	out += '${db_source}.insert(__orm_table, __orm_data)${trailing}\n'
	return out
}

// fastc_orm_parse_table_op scans `<op> table <Table>` and returns the row type name.
// Shared by `create` and `drop`.
fn (g &Parser) fastc_orm_parse_table_op(block_source string, op string) !string {
	file := token.File.unindexed('orm_${op}', block_source.len)
	mut s := scanner.new_scanner(g.prefs, .normal)
	s.init(file, block_source)
	mut tok := s.scan()
	for tok == .semicolon {
		tok = s.scan()
	}
	if tok != .name || s.lit != op {
		return g.unsupported('ORM `sql`: expected `${op}`')
	}
	tok = s.scan()
	if tok != .name || s.lit != 'table' {
		return g.unsupported('ORM `sql`: expected `table` in `${op}`')
	}
	tok = s.scan()
	if tok != .name {
		return g.unsupported('ORM `sql`: expected a row type after `table`')
	}
	return s.lit
}

// build_orm_create emits the V source for `create table <Table>`: it builds an
// orm.TableField per struct field (name + orm type index; attrs are not yet recorded
// by FastC, so they are empty) and calls the connection's `create`.
fn (g &Parser) build_orm_create(db_source string, block_source string, trailing string) !string {
	table_name := g.fastc_orm_parse_table_op(block_source, 'create')!
	type_key := g.resolve_declared_type_key(table_name) or {
		return g.unsupported('ORM `sql`: unknown row type `${table_name}`')
	}
	c_type := fastc_c_declared_type_name(flat.source_type_name(type_key))
	fields := g.struct_field_info[c_type]
	if fields.len == 0 {
		return g.unsupported('ORM `sql`: row type `${table_name}` has no fields')
	}
	mut out := "mut __orm_table := orm.Table{ name: '${table_name}' }\n"
	out += 'mut __orm_fields := []orm.TableField{}\n'
	for i, field in fields {
		if field.is_skip {
			// `@[skip]` fields are not persisted (no column), mirroring V's ORM.
			continue
		}
		type_idx := fastc_builtin_type_idx(field.typ) or {
			if field.typ == fastc_type_time_time {
				// orm.time_ (-2): the ORM renders this as a DATETIME/timestamp column.
				-2
			} else if g.is_enum_type_name(field.typ_text()) {
				// Enums are stored as their integer backing → an INTEGER column (`int`).
				8
			} else {
				return g.unsupported('ORM `sql`: create field `${field.name}` of type `${field.typ_text()}` is not yet supported')
			}
		}
		out += "__orm_tf_${i} := orm.TableField{ name: '${field.name}', typ: ${type_idx} }\n"
		out += '__orm_fields << __orm_tf_${i}\n'
	}
	out += '${db_source}.create(__orm_table, __orm_fields)${trailing}\n'
	return out
}

// build_orm_drop emits the V source for `drop table <Table>`: it builds the Table and
// calls the connection's `drop`.
fn (g &Parser) build_orm_drop(db_source string, block_source string, trailing string) !string {
	table_name := g.fastc_orm_parse_table_op(block_source, 'drop')!
	mut out := "mut __orm_table := orm.Table{ name: '${table_name}' }\n"
	out += '${db_source}.drop(__orm_table)${trailing}\n'
	return out
}

// fastc_orm_field_zero returns the V zero literal for a column type the select
// row-parser can unbox from a `Primitive` (scalars, string, `time.Time`), or none for
// a type it cannot yet handle (other structs, arrays, …).
// fastc_orm_enum_v_name returns the V type name to cast an integer column value to/from
// for an enum field (enums are stored as their integer backing in V's ORM), or none if
// the field is not an enum. A C-qualified name (`mod__Enum`) is respelled `mod.Enum`.
fn (g &Parser) fastc_orm_enum_v_name(field_typ string) ?string {
	if !g.is_enum_type_name(field_typ) {
		return none
	}
	return field_typ.replace('__', '.')
}

fn fastc_orm_field_zero(c_type string) ?string {
	return fastc_orm_field_zero_id(flat.source_type_id(c_type))
}

fn fastc_orm_field_zero_id(c_type u32) ?string {
	if c_type == flat.source_type_string {
		return "''"
	}
	if c_type in [flat.source_type_f32, flat.source_type_f64] {
		return '0.0'
	}
	if c_type == flat.source_type_bool {
		return 'false'
	}
	if fastc_primitive_c_type_id(c_type) != none {
		return '0'
	}
	if c_type == flat.source_type_id('time__Time') {
		return 'time.Time{}'
	}
	return none
}

// fastc_orm_field_match_type returns the V type name to use as the `match` variant
// when unboxing a column Primitive (`time__Time` → `time.Time`; scalars/string are
// spelled the same in V and C).
fn fastc_orm_field_match_type(c_type string) string {
	return fastc_orm_field_match_type_id(flat.source_type_id(c_type))
}

fn fastc_orm_field_match_type_id(c_type u32) string {
	if c_type == flat.source_type_id('time__Time') {
		return 'time.Time'
	}
	return flat.source_type_name(c_type)
}

// build_orm_select_lowering emits the V source for `select from <Table>`: it builds
// an orm.SelectConfig, calls the connection's `select` (→ `[][]Primitive`), then
// parses each row back into a `<Table>` by unboxing every column Primitive to its
// field type via a `match`. The generated block ends with the `[]<Table>` result as
// its final statement, so the caller can wrap it as a C statement-expression value.
fn (g &Parser) build_orm_select_lowering(db_source string, block_source string, trailing string, or_source string) !(string, string) {
	if trailing != '!' && or_source == '' {
		return g.unsupported('ORM `sql`: `select` must be unwrapped with `!` or `or { ... }`')
	}
	file := token.File.unindexed('orm_select', block_source.len)
	mut s := scanner.new_scanner(g.prefs, .normal)
	s.init(file, block_source)
	mut tok := s.scan()
	for tok == .semicolon {
		tok = s.scan()
	}
	if tok == .key_select {
		tok = s.scan()
	} else {
		return g.unsupported('ORM `sql`: expected `select`')
	}
	// Optional aggregate: `select count from ...`.
	mut is_count := false
	if tok == .name && s.lit == 'count' {
		is_count = true
		tok = s.scan()
	}
	// `select [count] from <Table>` — `from` scans as a name.
	if tok != .name || s.lit != 'from' {
		return g.unsupported('ORM `sql`: expected `from` in `select`')
	}
	tok = s.scan()
	if tok != .name {
		return g.unsupported('ORM `sql`: expected a row type after `from`')
	}
	table_name := s.lit
	tok = s.scan()
	// Optional `where ...` clause (shared with update/delete).
	where_lines, after_where := g.build_orm_where_lines(mut s, block_source, tok)!
	tok = after_where
	// Optional `order by <field> [desc|asc]`.
	mut order_field := ''
	mut order_desc := false
	if tok == .name && s.lit == 'order' {
		tok = s.scan()
		if tok != .name || s.lit != 'by' {
			return g.unsupported('ORM `sql`: expected `by` after `order`')
		}
		tok = s.scan()
		if tok != .name {
			return g.unsupported('ORM `sql`: expected a field name after `order by`')
		}
		order_field = s.lit
		tok = s.scan()
		if tok == .name && s.lit == 'desc' {
			order_desc = true
			tok = s.scan()
		} else if tok == .name && s.lit == 'asc' {
			tok = s.scan()
		}
	}
	// Optional `limit <expr>` / `offset <expr>` (their values ride in the data
	// QueryData, mirroring V's ORM).
	mut limit_value := ''
	mut offset_value := ''
	if tok == .name && s.lit == 'limit' {
		tok = s.scan()
		limit_start := s.pos
		mut limit_end := s.offset
		for tok != .eof {
			if tok == .name && s.lit == 'offset' {
				break
			}
			if tok == .semicolon {
				break
			}
			limit_end = s.offset
			tok = s.scan()
		}
		limit_value = block_source[limit_start..limit_end].trim_space()
	}
	if tok == .name && s.lit == 'offset' {
		tok = s.scan()
		offset_start := s.pos
		mut offset_end := s.offset
		for tok != .eof {
			if tok == .semicolon {
				break
			}
			offset_end = s.offset
			tok = s.scan()
		}
		offset_value = block_source[offset_start..offset_end].trim_space()
	}
	for tok == .semicolon {
		tok = s.scan()
	}
	if tok != .eof {
		return g.unsupported('ORM `sql`: unsupported clause near the end of `select`')
	}
	type_key := g.resolve_declared_type_key(table_name) or {
		return g.unsupported('ORM `sql`: unknown row type `${table_name}`')
	}
	c_type := fastc_c_declared_type_name(flat.source_type_name(type_key))
	fields := g.struct_field_info[c_type]
	if fields.len == 0 {
		return g.unsupported('ORM `sql`: row type `${table_name}` has no fields')
	}
	// The SelectConfig: a row select names its columns; `count` sets the aggregate.
	mut out := where_lines
	out += 'mut __orm_config := orm.SelectConfig{\n'
	out += "\ttable:   orm.Table{ name: '${table_name}' }\n"
	if is_count {
		out += '\taggregate_kind: orm.AggregateKind.count\n'
	} else {
		for field in fields {
			if field.is_skip {
				continue
			}
			if g.is_enum_type_name(field.typ_text()) {
				continue
			}
			if fastc_orm_field_zero_id(field.typ) == none {
				return g.unsupported('ORM `sql`: select field `${field.name}` of type `${field.typ_text()}` is not yet supported')
			}
		}
		mut field_list := []string{}
		for field in fields {
			if field.is_skip {
				// `@[skip]` fields are not columns, mirroring V's ORM.
				continue
			}
			field_list << "'${field.name}'"
		}
		out += '\tfields:  [${field_list.join(', ')}]\n'
	}
	out += "\tprimary: 'id'\n"
	if order_field != '' {
		out += '\thas_order:  true\n'
		out += "\torder:      '${order_field}'\n"
		out += '\torder_type: orm.OrderType.${if order_desc { 'desc' } else { 'asc' }}\n'
	}
	if limit_value != '' {
		out += '\thas_limit:  true\n'
	}
	if offset_value != '' {
		out += '\thas_offset: true\n'
	}
	out += '}\n'
	// The result: a `[]<Table>` for a row select, or an `int` for `count`.
	result_c_type := if is_count { 'int' } else { fastc_array_c_type(c_type) }
	empty_init := if is_count { '0' } else { '[]${table_name}{}' }
	// The success-branch body that turns `__orm_rows` (`[][]Primitive`) into the result.
	mut build := ''
	if is_count {
		build += 'if __orm_rows.len > 0 {\n'
		build += '\t__orm_row0 := __orm_rows[0]\n'
		build += '\tif __orm_row0.len > 0 {\n'
		build += '\t\t__orm_cnt := __orm_row0[0]\n'
		build += '\t\t__orm_result = match __orm_cnt { int { __orm_cnt } i64 { int(__orm_cnt) } else { 0 } }\n'
		build += '\t}\n'
		build += '}\n'
	} else {
		// Unbox each column Primitive via a `match` on a plain local (the subject must
		// be a local for the smart-cast), then build the row via a struct literal so no
		// immutable field is mutated.
		build += 'for __orm_row in __orm_rows {\n'
		mut inits := []string{}
		// `col` tracks the DB column index, which counts only persisted (non-`@[skip]`)
		// fields; a skipped field consumes no column and is left at its zero value in the
		// row literal.
		mut col := 0
		for field in fields {
			if field.is_skip {
				continue
			}
			if enum_name := g.fastc_orm_enum_v_name(field.typ_text()) {
				// An enum column is stored as an integer; cast it back to the enum.
				build += '\t__orm_col_${col} := __orm_row[${col}]\n'
				build += '\t__orm_field_${col} := match __orm_col_${col} { int { ${enum_name}(__orm_col_${col}) } i64 { ${enum_name}(int(__orm_col_${col})) } else { ${enum_name}(0) } }\n'
				inits << '${field.name}: __orm_field_${col}'
				col++
				continue
			}
			zero := fastc_orm_field_zero_id(field.typ) or {
				return g.unsupported('ORM `sql`: select field `${field.name}` unsupported')
			}
			match_type := fastc_orm_field_match_type_id(field.typ)
			build += '\t__orm_col_${col} := __orm_row[${col}]\n'
			build += '\t__orm_field_${col} := match __orm_col_${col} { ${match_type} { __orm_col_${col} } else { ${zero} } }\n'
			inits << '${field.name}: __orm_field_${col}'
			col++
		}
		build += '\t__orm_item := ${table_name}{ ${inits.join(', ')} }\n'
		build += '\t__orm_result << __orm_item\n'
		build += '}\n'
	}
	out += 'mut __orm_result := ${empty_init}\n'
	// The data QueryData carries the limit/offset values (limit first), if any.
	out += 'mut __orm_select_data := orm.QueryData{}\n'
	if limit_value != '' {
		out += '__orm_limit_val := orm.Primitive(${limit_value})\n'
		out += '__orm_select_data.data << __orm_limit_val\n'
	}
	if offset_value != '' {
		out += '__orm_offset_val := orm.Primitive(${offset_value})\n'
		out += '__orm_select_data.data << __orm_offset_val\n'
	}
	if trailing == '!' {
		// `!` propagates a query error to the caller.
		out += '__orm_rows := ${db_source}.select(__orm_config, __orm_select_data, __orm_where)!\n'
		out += build
	} else {
		// `or { <expr> }` uses the fallback value when the query fails.
		out += 'if __orm_rows := ${db_source}.select(__orm_config, __orm_select_data, __orm_where) {\n'
		out += build
		out += '} else {\n'
		if fastc_orm_or_source_starts_with_exit(or_source, g.prefs) {
			// A diverging fallback belongs to the containing function/loop; emitting it
			// after an assignment (`result = return ...`) produces invalid V and C.
			out += '\t${or_source}\n'
		} else {
			out += '\t__orm_result = ${or_source}\n'
		}
		out += '}\n'
	}
	return out, result_c_type
}

fn fastc_orm_or_source_starts_with_exit(source string, prefs &pref.Preferences) bool {
	file := token.File.unindexed('orm_or', source.len)
	mut s := scanner.new_scanner(prefs, .normal)
	s.init(file, source)
	return s.scan() in [.key_return, .key_break, .key_continue]
}

// capture_orm_or_block consumes an `or { <expr> }` unwrap after a `sql { ... }` block
// (if present) and returns the block's source (the fallback value expression). An
// absent `or` returns ''. The `!` unwrap is captured separately by capture_orm_sql_block.
fn (mut g Parser) capture_orm_or_block() !string {
	if g.tok != .key_or {
		return ''
	}
	g.next() // consume `or`
	if g.tok != .lcbr {
		return g.unsupported('ORM `sql`: expected `{` after `or`')
	}
	g.next() // consume `{`
	block_start := g.s.pos
	mut depth := 0
	mut block_end := -1
	for g.tok != .eof {
		if g.tok == .lcbr {
			depth++
		} else if g.tok == .rcbr {
			if depth == 0 {
				block_end = g.s.pos
				break
			}
			depth--
		}
		g.next()
	}
	if block_end < 0 {
		return g.unsupported('ORM `sql`: unterminated `or` block')
	}
	source := g.s.src[block_start..block_end]
	g.next() // consume `}`
	return source.trim_space()
}

// emit_orm_lowering_statements re-scans generated ORM lowering V (which builds the
// query and its result into `__orm_result`) as ordinary statements, writing to the
// live `g.out`. The scanner/token state is saved and restored around the swap.
fn (mut g Parser) emit_orm_lowering_statements(lowering string) ! {
	saved_tok := g.tok
	saved_lit := g.lit
	saved_s := g.s
	outer_locals := g.locals.clone()
	file := token.File.unindexed('orm_lowering', lowering.len)
	g.s = scanner.new_scanner(g.prefs, .normal)
	g.s.init(file, lowering)
	g.next()
	for g.tok != .eof {
		g.parse_statement()!
		g.skip_semicolons()
	}
	g.locals = outer_locals.clone()
	g.s = saved_s
	g.tok = saved_tok
	g.lit = saved_lit
}

// parse_orm_sql_select_declaration lowers `<name> := sql db { select ... } <unwrap>`.
// It declares `<name>` (a `[]<Table>` or `int` for `count`), then emits the lowering
// (which builds the result into `__orm_result`) inside a fresh C block that assigns
// `__orm_result` to `<name>`.
fn (mut g Parser) parse_orm_sql_select_declaration(name string, is_mut bool) ! {
	if 'orm' !in g.imports && g.module_name != 'orm' {
		return g.unsupported('ORM `sql` expressions (comptime query generation is unavailable)')
	}
	// Consume `sql` so the scanner sits on the connection expression, matching the
	// statement path (`parse_orm_sql_statement`) that `capture_orm_sql_block` expects.
	g.next()
	db_source, block_source, trailing := g.capture_orm_sql_block()!
	or_source := g.capture_orm_or_block()!
	lowering, result_type := g.build_orm_select_lowering(db_source, block_source, trailing, or_source)!
	g.consume_statement_end()
	// The `[]<Table>` result array is often not otherwise constructed in the program,
	// so register it as a composite type to force its `Array_<Table>` typedef.
	fastc_register_composite_type(flat.source_type_id(result_type), mut g.composite_types)
	c_name := fastc_c_value_identifier(name)
	g.write_line('${result_type} ${c_name};')
	g.write_line('{')
	g.indent++
	g.emit_orm_lowering_statements(lowering)!
	g.write_line('${c_name} = __orm_result;')
	g.indent--
	g.write_line('}')
	g.set_scoped_local(name, FastcLocal{
		is_mut: is_mut
		typ:    flat.source_type_id(result_type)
	})
}

// parse_orm_sql_select_assignment lowers `<name> = sql db { select ... } <unwrap>`
// (assignment to an existing target), emitting the lowering into a fresh C block that
// assigns `__orm_result` to `<name>`.
fn (mut g Parser) parse_orm_sql_select_assignment(name string) ! {
	if 'orm' !in g.imports && g.module_name != 'orm' {
		return g.unsupported('ORM `sql` expressions (comptime query generation is unavailable)')
	}
	g.next() // consume `sql`
	db_source, block_source, trailing := g.capture_orm_sql_block()!
	or_source := g.capture_orm_or_block()!
	lowering, result_type := g.build_orm_select_lowering(db_source, block_source, trailing, or_source)!
	g.consume_statement_end()
	fastc_register_composite_type(flat.source_type_id(result_type), mut g.composite_types)
	c_name := fastc_c_value_identifier(name)
	g.write_line('{')
	g.indent++
	g.emit_orm_lowering_statements(lowering)!
	g.write_line('${c_name} = __orm_result;')
	g.indent--
	g.write_line('}')
}

// parse_orm_sql_select_return lowers `return sql db { select ... } <unwrap>`: it emits
// the lowering into a fresh C block and returns `__orm_result` from it.
fn (mut g Parser) parse_orm_sql_select_return() !bool {
	if 'orm' !in g.imports && g.module_name != 'orm' {
		return g.unsupported('ORM `sql` expressions (comptime query generation is unavailable)')
	}
	g.next() // consume `sql`
	db_source, block_source, trailing := g.capture_orm_sql_block()!
	or_source := g.capture_orm_or_block()!
	lowering, result_type := g.build_orm_select_lowering(db_source, block_source, trailing, or_source)!
	g.consume_statement_end()
	g.write_line('{')
	g.indent++
	g.emit_orm_lowering_statements(lowering)!
	g.write_all_deferred_scopes()
	return_source := if g.return_type in [fastc_type_option, fastc_type_result] {
		g.option_success_expression(g.return_type, flat.source_type_id(result_type), '__orm_result')
	} else {
		'__orm_result'
	}
	g.write_line('return ${return_source};')
	g.indent--
	g.write_line('}')
	return true
}

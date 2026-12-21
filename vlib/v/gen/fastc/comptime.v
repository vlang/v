module fastc

import v.flat
import os
import v.pref
import v.scanner
import v.token

fn fastc_scan_comptime_unary(mut scan scanner.Scanner, first token.Token, path string, prefs &pref.Preferences) !FastcComptimeCondition {
	if first == .not {
		result := fastc_scan_comptime_unary(mut scan, scan.scan(), path, prefs)!
		return FastcComptimeCondition{
			value: !result.value
			tok:   result.tok
		}
	}
	if first == .lpar {
		result := fastc_scan_comptime_or(mut scan, scan.scan(), path, prefs)!
		if result.tok != .rpar {
			return error('fastc parser does not support compile-time condition in ${path}')
		}
		return FastcComptimeCondition{
			value: result.value
			tok:   scan.scan()
		}
	}
	if first == .key_true {
		return FastcComptimeCondition{
			value: true
			tok:   scan.scan()
		}
	}
	if first == .key_false {
		return FastcComptimeCondition{
			value: false
			tok:   scan.scan()
		}
	}
	if first == .dollar {
		// `$pkgconfig('lib')`: true when pkg-config reports the library present.
		if scan.scan() != .name || scan.lit != 'pkgconfig' {
			return error('fastc parser does not support compile-time condition `${scan.lit}` in ${path}')
		}
		if scan.scan() != .lpar {
			return error('fastc parser does not support `\$pkgconfig` condition in ${path}')
		}
		if scan.scan() != .string {
			return error('fastc parser does not support `\$pkgconfig` library name in ${path}')
		}
		library := scan.lit.trim('\'"')
		if scan.scan() != .rpar {
			return error('fastc parser does not support `\$pkgconfig` condition in ${path}')
		}
		return FastcComptimeCondition{
			value: pref.comptime_pkgconfig_value(library)
			tok:   scan.scan()
		}
	}
	if first != .name {
		return error('fastc parser does not support compile-time condition `${first.str()}` in ${path}')
	}
	name := scan.lit
	mut tok := scan.scan()
	is_optional := tok == .question
	if is_optional {
		tok = scan.scan()
	}
	value := if is_optional {
		pref.comptime_optional_flag_value(prefs, name)
	} else {
		pref.comptime_flag_value(prefs, name)
	}
	return FastcComptimeCondition{
		value: value
		tok:   tok
	}
}

fn fastc_scan_comptime_and(mut scan scanner.Scanner, first token.Token, path string, prefs &pref.Preferences) !FastcComptimeCondition {
	first_result := fastc_scan_comptime_unary(mut scan, first, path, prefs)!
	mut value := first_result.value
	mut tok := first_result.tok
	for tok == .and {
		right := fastc_scan_comptime_unary(mut scan, scan.scan(), path, prefs)!
		value = value && right.value
		tok = right.tok
	}
	return FastcComptimeCondition{
		value: value
		tok:   tok
	}
}

fn fastc_scan_comptime_or(mut scan scanner.Scanner, first token.Token, path string, prefs &pref.Preferences) !FastcComptimeCondition {
	first_result := fastc_scan_comptime_and(mut scan, first, path, prefs)!
	mut value := first_result.value
	mut tok := first_result.tok
	for tok == .logical_or {
		right := fastc_scan_comptime_and(mut scan, scan.scan(), path, prefs)!
		value = value || right.value
		tok = right.tok
	}
	return FastcComptimeCondition{
		value: value
		tok:   tok
	}
}

fn fastc_scan_comptime_block(mut scan scanner.Scanner, first token.Token, path string) !FastcComptimeBlock {
	if first != .lcbr {
		return error('fastc parser does not support compile-time branch without a block in ${path}')
	}
	start := scan.offset
	mut depth := 1
	mut tok := scan.scan()
	for {
		if tok == .eof {
			return error('fastc parser does not support unfinished compile-time block in ${path}')
		}
		if tok == .lcbr {
			depth++
		} else if tok == .rcbr {
			depth--
			if depth == 0 {
				return FastcComptimeBlock{
					source: scan.src[start..scan.pos]
					tok:    scan.scan()
					offset: start
				}
			}
		}
		tok = scan.scan()
	}
	return FastcComptimeBlock{}
}

fn fastc_scan_skip_semicolons(mut scan scanner.Scanner, first token.Token) token.Token {
	mut tok := first
	for tok == .semicolon {
		tok = scan.scan()
	}
	return tok
}

fn fastc_scan_selected_comptime_branch(mut scan scanner.Scanner, first token.Token, path string, prefs &pref.Preferences) !FastcComptimeBlock {
	mut tok := first
	mut selected := ''
	mut selected_offset := 0
	mut branch_selected := false
	for {
		if tok != .key_if {
			return error('fastc parser does not support compile-time branch `${tok.str()}` in ${path}')
		}
		condition := fastc_scan_comptime_or(mut scan, scan.scan(), path, prefs)!
		block := fastc_scan_comptime_block(mut scan, condition.tok, path)!
		if condition.value && !branch_selected {
			selected = block.source
			selected_offset = block.offset
			branch_selected = true
		}
		tok = fastc_scan_skip_semicolons(mut scan, block.tok)
		if tok != .dollar {
			return FastcComptimeBlock{
				source: selected
				tok:    tok
				offset: selected_offset
			}
		}
		mut lookahead := scan
		if lookahead.scan() != .key_else {
			return FastcComptimeBlock{
				source: selected
				tok:    tok
				offset: selected_offset
			}
		}
		_ = scan.scan()
		tok = scan.scan()
		if tok == .dollar {
			tok = scan.scan()
			continue
		}
		else_block := fastc_scan_comptime_block(mut scan, tok, path)!
		if !branch_selected {
			selected = else_block.source
			selected_offset = else_block.offset
		}
		return FastcComptimeBlock{
			source: selected
			tok:    fastc_scan_skip_semicolons(mut scan, else_block.tok)
			offset: selected_offset
		}
	}
	return FastcComptimeBlock{}
}

// fastc_inactive_comptime_blocks returns the offsets just after the `{` of the compile-time
// branches in `source` that the target does not select. Text scans that find generic
// instances skip these blocks, so `$if macos { timers Heap[KqueueTimer] }` declares no
// instance on Linux, where `KqueueTimer` does not exist. A chain whose conditions the
// scanner cannot evaluate, such as `$if T is int`, keeps all of its branches.
fn fastc_inactive_comptime_blocks(source string, path string, prefs &pref.Preferences) map[int]bool {
	mut inactive := map[int]bool{}
	if !source.contains('\$if') {
		return inactive
	}
	file := token.File.unindexed(path, source.len)
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(file, source)
	mut tok := scan.scan()
	for tok != .eof {
		if tok == .dollar {
			mut look := scan
			if look.scan() == .key_if {
				starts := fastc_scan_comptime_chain_starts(mut look, path, prefs) or { []int{} }
				for start in starts {
					inactive[start] = true
				}
			}
		}
		tok = scan.scan()
	}
	return inactive
}

// fastc_scan_comptime_chain_starts reads the `$if ... $else ...` chain whose `if` the scanner
// just returned, and returns the block starts of its unselected branches.
fn fastc_scan_comptime_chain_starts(mut scan scanner.Scanner, path string, prefs &pref.Preferences) ![]int {
	mut unselected := []int{}
	mut branch_selected := false
	for {
		condition := fastc_scan_comptime_or(mut scan, scan.scan(), path, prefs)!
		block := fastc_scan_comptime_block(mut scan, condition.tok, path)!
		if condition.value && !branch_selected {
			branch_selected = true
		} else {
			unselected << block.offset
		}
		tok := fastc_scan_skip_semicolons(mut scan, block.tok)
		if tok != .dollar {
			return unselected
		}
		if scan.scan() != .key_else {
			return unselected
		}
		next := scan.scan()
		if next == .dollar {
			if scan.scan() != .key_if {
				return error('fastc parser does not support compile-time branch in ${path}')
			}
			continue
		}
		else_block := fastc_scan_comptime_block(mut scan, next, path)!
		if branch_selected {
			unselected << else_block.offset
		}
		return unselected
	}
	return unselected
}

fn fastc_collect_selected_comptime_function_signatures(source string, source_offset int, path string, header FastcSourceHeader, prefs &pref.Preferences, skips []int, declared_types map[u32]bool, declared_type_c_names flat.TypeTextBindings, params_structs map[string]bool, mut functions map[string]FastcFunctionSignature) ! {
	file := token.File.unindexed(path, source.len)
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(file, source)
	mut brace_depth := 0
	mut skip_index := 0
	mut tok := scan.scan()
	for tok != .eof {
		if brace_depth == 0 && tok == .dollar {
			mut lookahead := scan
			if lookahead.scan() == .key_if {
				selected := fastc_scan_selected_comptime_branch(mut scan, scan.scan(), path, prefs)!
				if selected.source != '' {
					collect_function_signatures_at(selected.source, source_offset + selected.offset, path, header, prefs, []int{}, declared_types, declared_type_c_names, params_structs, mut functions)!
				}
				tok = selected.tok
				continue
			}
		}
		if tok == .lcbr && brace_depth == 0 {
			skipped, next_skip := fastc_skip_recorded_body(mut scan, skips, skip_index)
			skip_index = next_skip
			if skipped {
				tok = scan.scan()
				continue
			}
		}
		if tok == .lcbr {
			brace_depth++
		} else if tok == .rcbr && brace_depth > 0 {
			brace_depth--
		}
		tok = scan.scan()
	}
}

fn (mut g Parser) parse_top_level_comptime_if() ! {
	g.expect(.dollar)!
	g.expect(.key_if)!
	condition := g.parse_comptime_or()!
	g.expect(.lcbr)!
	if condition {
		g.parse_top_level_items(true)!
	} else {
		g.skip_open_block()!
	}
	if g.tok != .dollar || !g.dollar_keyword_is('else') {
		return
	}
	g.next()
	g.expect(.key_else)!
	if g.tok == .dollar {
		if condition {
			g.skip_comptime_if_chain()!
		} else {
			g.parse_top_level_comptime_if()!
		}
		return
	}
	g.expect(.lcbr)!
	if condition {
		g.skip_open_block()!
	} else {
		g.parse_top_level_items(true)!
	}
}

fn (mut g Parser) parse_comptime_if_statement() !bool {
	g.expect(.dollar)!
	g.expect(.key_if)!
	condition := g.parse_comptime_or()!
	g.expect(.lcbr)!
	mut terminates := false
	if condition {
		terminates = g.parse_selected_comptime_block()!
	} else {
		g.skip_open_block()!
	}
	if g.tok != .dollar || !g.dollar_keyword_is('else') {
		return terminates
	}
	g.next()
	if g.tok != .key_else {
		return g.unsupported('compile-time branch after `\$if`')
	}
	g.next()
	if g.tok == .dollar {
		if condition {
			g.skip_comptime_if_chain()!
			return terminates
		}
		return g.parse_comptime_if_statement()!
	}
	g.expect(.lcbr)!
	if condition {
		g.skip_open_block()!
		return terminates
	}
	return g.parse_selected_comptime_block()!
}

// parse_comptime_match_statement selects a type branch from `$match T` or
// `$match T.unaliased_typ_text()`. Late generic instances contain a concrete type name in
// place of `T`, so only the selected branch needs to enter the ordinary statement
// parser. This is the statement form used by json2's numeric decoder.
fn (mut g Parser) parse_comptime_match_statement() !bool {
	g.expect(.dollar)!
	g.expect(.key_match)!
	if g.tok != .name && !(g.tok == .key_shared && g.shared_token_is_identifier(.key_match)) {
		return g.unsupported('compile-time `\$match` subject')
	}
	subject_name := g.lit
	mut subject_type := g.comptime_named_type(subject_name)
	g.next()
	if g.tok == .dot {
		g.next()
		if g.tok != .name || g.lit !in ['typ', 'unaliased_typ'] {
			return g.unsupported('compile-time `\$match` type member')
		}
		if g.lit == 'unaliased_typ' {
			subject_type = g.underlying_alias_type(subject_type)
		}
		g.next()
	}
	g.expect(.lcbr)!
	mut selected := false
	mut selected_terminates := false
	g.skip_semicolons()
	for g.tok != .rcbr {
		if g.tok == .eof {
			return g.unsupported('unfinished compile-time `\$match`')
		}
		mut branch_matches := false
		if g.tok == .dollar {
			g.next()
			if g.tok != .key_else {
				return g.unsupported('compile-time `\$match` branch')
			}
			g.next()
			branch_matches = !selected
		} else {
			for {
				target_type := g.parse_comptime_type_pattern()!
				branch_matches = branch_matches || g.comptime_type_matches(subject_type, target_type, false)
				if g.tok != .comma {
					break
				}
				g.next()
			}
		}
		g.expect(.lcbr)!
		if branch_matches && !selected {
			selected = true
			selected_terminates = g.parse_block_body()!
		} else {
			g.skip_open_block()!
		}
		g.skip_semicolons()
	}
	g.next()
	g.skip_semicolons()
	return selected_terminates
}

// parse_comptime_for_statement unrolls `$for <var> in <Type>.fields { body }`.
// It resolves the concrete type's fields (monomorphization has already turned a
// generic `T.fields` into a concrete `User.fields`), captures the body source,
// and re-parses it once per field with a comptime-field context so `<var>.name`,
// `<var>.typ_text()` and `t.$(<var>.name)` resolve.
fn (mut g Parser) parse_comptime_for_statement() !bool {
	g.expect(.dollar)!
	g.expect(.key_for)!
	if g.tok != .name && !(g.tok == .key_shared && g.shared_token_is_identifier(.key_for)) {
		return g.unsupported('`\$for` loop variable')
	}
	loop_var := g.lit
	g.next()
	g.expect(.key_in)!
	if g.tok != .name {
		return g.unsupported('`\$for` iterable')
	}
	first := g.lit
	g.next()
	if g.tok != .dot {
		return g.unsupported('`\$for` expects `Type.fields`')
	}
	g.next()
	if g.tok != .name {
		return g.unsupported('`\$for` iterable member')
	}
	mut c_type := ''
	mut member := g.lit
	if member in ['fields', 'values', 'attributes', 'variants', 'methods'] {
		type_key := g.resolve_declared_type_key(first) or {
			// A field type substituted by its C name (`cli__Options`).
			flat.source_type_existing_id(first.replace('__', '.')) or {
				return g.unsupported('`\$for` over unknown type `${first}`')
			}
		}
		c_type = fastc_c_declared_type_name(flat.source_type_name(type_key))
		g.next()
	} else {
		// Qualified `mod.Type.fields` / `mod.Type.values`.
		module_name := g.imports[first] or { first }
		c_type = fastc_c_declared_type_name(fastc_type_key(module_name, g.lit))
		g.next()
		g.expect(.dot)!
		if g.tok != .name || g.lit !in ['fields', 'values', 'attributes', 'variants', 'methods'] {
			return g.unsupported('`\$for` only supports `.fields`, `.values`, `.attributes`, `.variants` or `.methods`')
		}
		member = g.lit
		g.next()
	}
	g.expect(.lcbr)!
	// Capture the body source (from the first body token up to the matching `}`).
	body_start := g.s.pos
	mut depth := 0
	mut body_end := -1
	for g.tok != .eof {
		if g.tok == .lcbr {
			depth++
		} else if g.tok == .rcbr {
			if depth == 0 {
				body_end = g.s.pos
				break
			}
			depth--
		}
		g.next()
	}
	if body_end < 0 {
		return g.unsupported('unterminated `\$for` block')
	}
	body_source := FastcSourceFile{
		path:           g.path
		source:         g.s.src[body_start..body_end]
		source_offset:  g.source_offset + body_start
		source_origins: g.source_origins
	}
	g.next() // consume the closing `}`; the main scanner now continues after it
	saved_tok := g.tok
	saved_lit := g.lit
	saved_s := g.s
	saved_source_offset := g.source_offset
	saved_source_origins := g.source_origins
	defer {
		g.s = saved_s
		g.tok = saved_tok
		g.lit = saved_lit
		g.source_offset = saved_source_offset
		g.source_origins = saved_source_origins
	}
	// Build one substituted body per iteration item: a struct field for `.fields`,
	// or an enum value for `.values`.
	mut substituted_bodies := []FastcSourceFile{}
	if member == 'variants' {
		if c_type !in g.sum_types {
			return g.unsupported('`\$for` over the variants of non-sum type `${c_type}`')
		}
		for variant in g.sum_type_variant_list(flat.source_type_id(c_type)) {
			substituted_bodies << g.substitute_comptime_variant(body_source, loop_var, variant)
		}
	} else if member == 'attributes' {
		// Only enum declarations record their attributes.
		if c_type !in g.enum_field_names {
			return g.unsupported('`\$for` over the attributes of non-enum type `${c_type}`')
		}
		for attr in g.enum_attrs[c_type] or { []string{} } {
			substituted_bodies << g.substitute_comptime_attribute(body_source, loop_var, attr)
		}
	} else if member == 'values' {
		value_attrs := g.enum_field_attrs[c_type] or { [][]string{} }
		for value_index, value_name in g.enum_field_names[c_type] {
			attrs := if value_index < value_attrs.len {
				value_attrs[value_index]
			} else {
				[]string{}
			}
			substituted_bodies << g.substitute_comptime_enum_value(body_source, loop_var, c_type, value_name, attrs)
		}
	} else if member == 'methods' {
		for name, signature in g.comptime_type_methods(c_type) {
			substituted_bodies << g.substitute_comptime_method(body_source, loop_var, name,
				signature)
		}
	} else {
		for field in g.struct_field_info[c_type] {
			substituted_bodies << g.substitute_comptime_field(body_source, loop_var, field)
		}
	}
	for substituted in substituted_bodies {
		// Re-scan each unrolled body as ordinary V — no comptime awareness is needed
		// in the renderer.
		file := token.File.unindexed('comptime_for', substituted.source.len)
		g.s = scanner.new_scanner(g.prefs, .normal)
		g.s.init(file, substituted.source)
		g.source_offset = substituted.source_offset
		g.source_origins = substituted.source_origins
		g.next()
		// A fresh C block scopes any locals the body declares, so re-parsing it per
		// item does not redeclare them in the enclosing scope.
		g.write_line('{')
		g.indent++
		outer_locals := g.locals.clone()
		for g.tok != .eof {
			g.parse_statement()!
			g.skip_semicolons()
		}
		g.type_memo.clear()
		g.locals = outer_locals.clone()
		g.indent--
		g.write_line('}')
	}
	return false
}

// substitute_comptime_field rewrites one `$for` body for a single field:
// `<var>.name` becomes the field-name string literal `'field'`; a computed
// selector `x.$(<var>.name)` becomes the static access `x.field`; and a comptime
// type test `<var>.typ is <Type>` becomes the literal `true`/`false` (so the
// enclosing `$if` takes/skips the branch). Other `<var>.<member>` forms are left
// as-is (they fail to parse, flagging the unsupported comptime feature). Uses
// token positions so nothing inside strings or comments is touched.
fn fastc_comptime_loop_var_token(tok token.Token) bool {
	return tok in [.name, .key_shared]
}

fn (g &Parser) substitute_comptime_field(source_file FastcSourceFile, loop_var string, field FastcStructField) FastcSourceFile {
	body := source_file.source
	field_name := field.name
	file := token.File.unindexed('cf', body.len)
	mut s := scanner.new_scanner(g.prefs, .normal)
	s.init(file, body)
	mut edits := []FastcSourceEdit{}
	mut previous := token.Token.unknown
	mut tok := s.scan()
	for tok != .eof {
		if tok == .key_for {
			mut probe := s
			if probe.scan() == .name && probe.lit == 'attr' && probe.scan() == .key_in
				&& fastc_comptime_loop_var_token(probe.scan()) && probe.lit == loop_var
				&& probe.scan() == .dot && probe.scan() == .name && probe.lit == 'attrs'
				&& probe.scan() == .lcbr {
				loop_start := s.pos
				mut depth := 0
				mut part := s.scan()
				mut loop_end := s.offset
				for part != .eof {
					if part == .lcbr {
						depth++
					} else if part == .rcbr {
						depth--
						if depth == 0 {
							loop_end = s.offset
							break
						}
					}
					part = s.scan()
				}
				edits << FastcSourceEdit{
					start:       loop_start
					end:         loop_end
					replacement: if field.is_skip { 'is_skip = true' } else { '' }
				}
				previous = .rcbr
				tok = s.scan()
				continue
			}
		}
		if tok == .dollar && previous == .dot {
			// Potential computed selector `.$(<var>.name)`.
			dollar_pos := s.pos
			open := s.scan()
			if open == .lpar {
				name_tok := s.scan()
				if fastc_comptime_loop_var_token(name_tok) && s.lit == loop_var {
					dot_tok := s.scan()
					if dot_tok == .dot {
						member := s.scan()
						if member == .name && s.lit == 'name' {
							close := s.scan()
							if close == .rpar {
								edits << FastcSourceEdit{
									start:       dollar_pos
									end:         s.offset
									replacement: field_name
								}
								previous = .rpar
								tok = s.scan()
								continue
							}
						}
					}
				}
			}
			previous = .dollar
			tok = open
			continue
		}
		if fastc_comptime_loop_var_token(tok) && s.lit == loop_var {
			var_pos := s.pos
			after := s.scan()
			if after == .dot {
				member := s.scan()
				if member == .name && s.lit == 'name' {
					edits << FastcSourceEdit{
						start:       var_pos
						end:         s.offset
						replacement: "'${field_name}'"
					}
					previous = .name
					tok = s.scan()
					continue
				}
				if member == .name && s.lit in ['methods', 'fields', 'values', 'variants']
					&& previous == .key_in {
					// `$for m in field.methods` iterates the members of the field's type.
					value_type := if field.option_value_type != 0 {
						field.option_value_type
					} else {
						field.typ
					}
					edits << FastcSourceEdit{
						start:       var_pos
						end:         var_pos + loop_var.len
						replacement: flat.source_type_name(fastc_trim_pointer_type(value_type))
					}
					previous = member
					tok = s.scan()
					continue
				}
				if member == .name && s.lit in ['is_embed', 'is_shared'] {
					matches := if s.lit == 'is_shared' {
						field.is_shared
					} else {
						field.name.starts_with('__embedded_')
					}
					edits << FastcSourceEdit{
						start:       var_pos
						end:         s.offset
						replacement: if matches { 'true' } else { 'false' }
					}
					previous = if matches { token.Token.key_true } else { token.Token.key_false }
					tok = s.scan()
					continue
				}
				if member == .name && s.lit in fastc_comptime_field_flags {
					matches := g.comptime_field_flag(field, s.lit)
					edits << FastcSourceEdit{
						start:       var_pos
						end:         s.offset
						replacement: if matches { 'true' } else { 'false' }
					}
					previous = if matches { token.Token.key_true } else { token.Token.key_false }
					tok = s.scan()
					continue
				}
				if member == .name && s.lit == 'attributes' {
					// The typed attributes (`[]VAttribute`) of the field that FastC records:
					// `skip` and `required`, as with `attrs`.
					mut attributes := []string{}
					if field.is_skip {
						attributes << 'skip'
					}
					if field.is_required {
						attributes << 'required'
					}
					edits << FastcSourceEdit{
						start:       var_pos
						end:         s.offset
						replacement: fastc_attribute_array_literal(attributes)
					}
					previous = .rsbr
					tok = s.scan()
					continue
				}
				if member == .name && s.lit == 'attrs' {
					attrs_end := s.offset
					attrs_scan := s
					after_attrs := s.scan()
					if after_attrs == .dot {
						contains_tok := s.scan()
						contains_name := s.lit
						open_tok := s.scan()
						attr_tok := s.scan()
						attr_name := s.lit.trim('\'"')
						close_tok := s.scan()
						if contains_tok == .name && contains_name == 'contains' && open_tok == .lpar && attr_tok == .string && close_tok == .rpar {
							matches := field.is_skip && attr_name == 'skip'
							edits << FastcSourceEdit{
								start:       var_pos
								end:         s.offset
								replacement: if matches { 'true' } else { 'false' }
							}
							previous = if matches {
								token.Token.key_true
							} else {
								token.Token.key_false
							}
							tok = s.scan()
							continue
						}
					}
					edits << FastcSourceEdit{
						start:       var_pos
						end:         attrs_end
						replacement: if field.is_skip { "['skip']" } else { '[]string{}' }
					}
					s = attrs_scan
					previous = member
					tok = s.scan()
					continue
				}
				if member == .name && s.lit in ['typ', 'unaliased_typ'] {
					// `field.unaliased_typ is X` tests the field type with aliases resolved.
					unaliased := s.lit == 'unaliased_typ'
					field_type := if unaliased {
						g.underlying_alias_type(field.typ)
					} else {
						field.typ
					}
					option_value_type := if unaliased && field.option_value_type != 0 {
						g.underlying_alias_type(field.option_value_type)
					} else {
						field.option_value_type
					}
					is_tok_start := s.offset
					is_tok := s.scan()
					if is_tok == .key_is {
						type_c, type_end, next_after := g.read_comptime_is_type(mut s)
						if type_c != '' {
							matches := if type_c.starts_with('?') {
								option_value_type == flat.source_type_id(type_c[1..])
							} else if type_c.starts_with('@') {
								// An option field is only in the `$option` group.
								if option_value_type != 0 || field_type == fastc_type_option
									|| fastc_typed_option_payload(field_type) != none {
									type_c == '@option'
								} else {
									g.comptime_type_matches(field_type, flat.source_type_id(type_c[1..]),
										true)
								}
							} else {
								fastc_trim_pointer_type(field_type) == flat.source_type_id(type_c)
							}
							edits << FastcSourceEdit{
								start:       var_pos
								end:         type_end
								replacement: if matches { 'true' } else { 'false' }
							}
							previous = if matches {
								token.Token.key_true
							} else {
								token.Token.key_false
							}
							tok = next_after
							continue
						}
						previous = is_tok
						tok = next_after
						continue
					}
					if body[..var_pos].trim_right(' \t').ends_with('sizeof(') {
						// `sizeof(field.typ)` measures the field's type.
						edits << FastcSourceEdit{
							start:       var_pos
							end:         is_tok_start
							replacement: fastc_comptime_field_type_spelling(field)
						}
					}
					previous = member
					tok = is_tok
					continue
				}
				previous = member
				tok = s.scan()
				continue
			}
			previous = tok
			tok = after
			continue
		}
		previous = tok
		tok = s.scan()
	}
	return fastc_apply_mapped_source_edits(source_file, edits)
}

// fastc_comptime_field_type_spelling spells the type of a `$for` field as a V type.
fn fastc_comptime_field_type_spelling(field FastcStructField) string {
	if field.option_value_type != 0 {
		return '?' + fastc_comptime_type_spelling(field.option_value_type)
	}
	return fastc_comptime_type_spelling(field.typ)
}

fn fastc_comptime_type_spelling(typ u32) string {
	display := fastc_c_type_display_name(typ)
	// A qualified name needs its module's import; the C spelling resolves everywhere.
	return if display.contains('.') && !display.contains('[') && !display.starts_with('&') {
		flat.source_type_name(typ)
	} else {
		display
	}
}

// substitute_comptime_enum_value rewrites one `$for x in Enum.values { ... }` body
// for a single enum value: `<var>.name` becomes the value-name string literal,
// `<var>.value` becomes the enum's C constant, and `<var>.attrs` (`<var>.attributes`)
// becomes a string (`VAttribute`) array literal of the value's attributes. Other
// `<var>.<member>` forms are left as-is so they surface as unsupported when re-parsed.
fn (g &Parser) substitute_comptime_enum_value(source_file FastcSourceFile, loop_var string, enum_c_type string, value_name string, attrs []string) FastcSourceFile {
	body := source_file.source
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file('cv', body.len)
	file.index_lines_without_digest(body)
	mut s := scanner.new_scanner(g.prefs, .normal)
	s.init(file, body)
	mut edits := []FastcSourceEdit{}
	mut tok := s.scan()
	for tok != .eof {
		if fastc_comptime_loop_var_token(tok) && s.lit == loop_var {
			var_pos := s.pos
			after := s.scan()
			if after == .dot {
				member := s.scan()
				if member == .name && s.lit == 'name' {
					edits << FastcSourceEdit{
						start:       var_pos
						end:         s.offset
						replacement: "'${value_name}'"
					}
					tok = s.scan()
					continue
				}
				if member == .name && s.lit == 'value' {
					edits << FastcSourceEdit{
						start:       var_pos
						end:         s.offset
						replacement: '${enum_c_type}__${value_name}'
					}
					tok = s.scan()
					continue
				}
				if member == .name && s.lit in ['attrs', 'attributes'] {
					edits << FastcSourceEdit{
						start:       var_pos
						end:         s.offset
						replacement: if s.lit == 'attrs' {
							fastc_string_array_literal(attrs)
						} else {
							fastc_attribute_array_literal(attrs)
						}
					}
					tok = s.scan()
					continue
				}
				tok = s.scan()
				continue
			}
			tok = after
			continue
		}
		tok = s.scan()
	}
	return fastc_apply_mapped_source_edits(source_file, edits)
}

// comptime_variant_matches evaluates `variant.typ is <type_c>` for the spelling returned
// by read_comptime_is_type: `?T` for an option, `@group` for a type group, else a type.
fn (g &Parser) comptime_variant_matches(variant u32, type_c string) bool {
	if type_c.starts_with('?') {
		payload := fastc_typed_option_payload(variant) or { return false }
		return payload == flat.source_type_id(type_c[1..])
	}
	if type_c.starts_with('@') {
		return g.comptime_type_matches(variant, flat.source_type_id(type_c[1..]), true)
	}
	target := flat.source_type_id(type_c)
	if variant != target && g.declared_kinds[g.semantic_type_key(target)] == .interface_ {
		return g.type_implements_interface(variant, target)
	}
	return variant == target
}

// substitute_comptime_variant rewrites one `$for v in Sum.variants { ... }` body for a single
// variant, as the C backend does: `v.typ is T` and `typeof(v.typ).name` are evaluated (also
// through `.unaliased_typ`), `is v` and `$zero(v.typ)` name the variant type, `v.typ` is its
// runtime type id elsewhere, and a bare `v` (`T(v)`) is the variant's zero value.
fn (g &Parser) substitute_comptime_variant(source_file FastcSourceFile, loop_var string, variant u32) FastcSourceFile {
	body := source_file.source
	unaliased := g.underlying_alias_type(variant)
	file := token.File.unindexed('cvariant', body.len)
	mut s := scanner.new_scanner(g.prefs, .normal)
	s.init(file, body)
	mut edits := []FastcSourceEdit{}
	mut previous := token.Token.unknown
	mut previous_lit := ''
	mut before_previous := token.Token.unknown
	mut before_previous_lit := ''
	mut tok := s.scan()
	for tok != .eof {
		if tok == .key_typeof || (tok == .name && s.lit == 'typeof') {
			start := s.pos
			mut look := s
			if look.scan() == .lpar && fastc_comptime_loop_var_token(look.scan()) && look.lit == loop_var
				&& look.scan() == .dot && look.scan() == .name && look.lit == 'typ' {
				mut next := look.scan()
				mut typ := variant
				if next == .dot {
					if look.scan() != .name || look.lit != 'unaliased_typ' {
						previous = tok
						tok = s.scan()
						continue
					}
					typ = unaliased
					next = look.scan()
				}
				if next == .rpar && look.scan() == .dot && look.scan() == .name && look.lit == 'name' {
					edits << FastcSourceEdit{
						start:       start
						end:         look.offset
						replacement: fastc_string_literal(g.typeof_display_name(typ))
					}
					s = look
					previous = .string
					tok = s.scan()
					continue
				}
			}
		}
		if fastc_comptime_loop_var_token(tok) && s.lit == loop_var && previous != .dot {
			var_pos := s.pos
			mut look := s
			if look.scan() == .dot && look.scan() == .name && look.lit == 'typ' {
				mut typ := variant
				mut end := look.offset
				mut after := look
				mut next := after.scan()
				if next == .dot {
					mut unaliased_look := after
					if unaliased_look.scan() == .name && unaliased_look.lit == 'unaliased_typ' {
						typ = unaliased
						end = unaliased_look.offset
						after = unaliased_look
						next = after.scan()
					}
				}
				if next in [.key_is, .not_is] {
					type_c, type_end, next_after := g.read_comptime_is_type(mut after)
					if type_c != '' {
						matches := g.comptime_variant_matches(typ, type_c) == (next == .key_is)
						edits << FastcSourceEdit{
							start:       var_pos
							end:         type_end
							replacement: if matches { 'true' } else { 'false' }
						}
						s = after
						previous = if matches {
							token.Token.key_true
						} else {
							token.Token.key_false
						}
						tok = next_after
						continue
					}
				}
				in_zero := previous == .lpar && before_previous == .name && before_previous_lit == 'zero'
				edits << FastcSourceEdit{
					start:       var_pos
					end:         end
					replacement: if in_zero {
						g.capture_type_source(typ) or { flat.source_type_name(typ) }
					} else {
						'C.__v_typeid_${flat.source_type_name(typ)}'
					}
				}
				s = after
				before_previous = previous
				previous = .name
				tok = next
				continue
			}
			// Expanded operands are parsed as V again; type-id references keep their C identities.
			variant_source := g.capture_type_source(variant) or { flat.source_type_name(variant) }
			edits << FastcSourceEdit{
				start:       var_pos
				end:         s.offset
				replacement: if previous in [.key_is, .not_is] {
					variant_source
				} else {
					'\$zero(${variant_source})'
				}
			}
		}
		before_previous = previous
		before_previous_lit = previous_lit
		previous = tok
		previous_lit = s.lit
		tok = s.scan()
	}
	return fastc_apply_mapped_source_edits(source_file, edits)
}

// substitute_comptime_attribute rewrites one `$for x in Type.attributes { ... }` body for a
// single attribute entry `name` or `name: arg`: `<var>.name`, `<var>.arg` and `<var>.has_arg`
// become literals. Other `<var>.<member>` forms are left as-is so they surface as unsupported.
fn (g &Parser) substitute_comptime_attribute(source_file FastcSourceFile, loop_var string, attr string) FastcSourceFile {
	name, arg, has_arg := fastc_attribute_parts(attr)
	body := source_file.source
	file := token.File.unindexed('ca', body.len)
	mut s := scanner.new_scanner(g.prefs, .normal)
	s.init(file, body)
	mut edits := []FastcSourceEdit{}
	mut tok := s.scan()
	for tok != .eof {
		if fastc_comptime_loop_var_token(tok) && s.lit == loop_var {
			var_pos := s.pos
			after := s.scan()
			if after == .dot {
				member := s.scan()
				if member == .name && s.lit in ['name', 'arg', 'has_arg'] {
					replacement := match s.lit {
						'name' { fastc_string_literal(name) }
						'arg' { fastc_string_literal(arg) }
						else {
							if has_arg { 'true' } else { 'false' }
						}
					}
					edits << FastcSourceEdit{
						start:       var_pos
						end:         s.offset
						replacement: replacement
					}
				}
				tok = s.scan()
				continue
			}
			tok = after
			continue
		}
		tok = s.scan()
	}
	return fastc_apply_mapped_source_edits(source_file, edits)
}

// fastc_attribute_parts decodes one attribute entry as the C backend does: a single
// string literal (`@['baz']`, `@[r'a: b']`) is the whole name, without an argument;
// otherwise `name: arg` splits at the first colon. Quoted parts are decoded.
fn fastc_attribute_parts(attr string) (string, string, bool) {
	clean := attr.trim_space()
	if fastc_is_single_string_literal(clean) {
		return fastc_attribute_string_value(clean), '', false
	}
	colon := clean.index_u8(`:`)
	if colon < 0 {
		return clean, '', false
	}
	return fastc_attribute_string_value(clean[..colon].trim_space()), fastc_attribute_string_value(clean[colon + 1..].trim_space()), true
}

// fastc_is_single_string_literal reports whether `text` is one V string literal,
// optionally raw.
fn fastc_is_single_string_literal(text string) bool {
	raw := text.len >= 3 && text[0] == `r` && text[1] in [`'`, `"`]
	start := if raw { 1 } else { 0 }
	if text.len - start < 2 || text[start] !in [`'`, `"`] || text[text.len - 1] != text[start] {
		return false
	}
	quote := text[start]
	mut i := start + 1
	for i < text.len - 1 {
		if !raw && text[i] == `\\` {
			i += 2
			continue
		}
		if text[i] == quote {
			return false
		}
		i++
	}
	return i == text.len - 1
}

// fastc_attribute_string_value is the value of a string literal attribute part: a raw
// string's text, a quoted string's decoded text, or `text` itself when unquoted.
fn fastc_attribute_string_value(text string) string {
	if text.len >= 3 && text[0] == `r` && text[1] in [`'`, `"`] && text[text.len - 1] == text[1] {
		return text[2..text.len - 1]
	}
	if text.len >= 2 && text[0] in [`'`, `"`] && text[text.len - 1] == text[0] {
		return fastc_unescape_v_string(text[1..text.len - 1])
	}
	return text
}

// fastc_unescape_v_string decodes the escapes of a quoted V string's content with the
// C backend's rules (see comptime_cond_unescape in v.transform): `\x`, `\u` and `\U` hex
// codes, the single-character escapes, and line continuations. Other escapes stay as
// written.
fn fastc_unescape_v_string(value string) string {
	if value.index_u8(`\\`) < 0 {
		return value
	}
	mut out := []u8{cap: value.len}
	mut i := 0
	for i < value.len {
		if value[i] != `\\` || i + 1 >= value.len {
			out << value[i]
			i++
			continue
		}
		next := value[i + 1]
		if next == `\n` || (next == `\r` && i + 2 < value.len && value[i + 2] == `\n`) {
			i += if next == `\n` { 2 } else { 3 }
			for i < value.len && value[i] in [` `, `\t`, `\r`] {
				i++
			}
			continue
		}
		digits := match next {
			`x` { 2 }
			`u` { 4 }
			`U` { 8 }
			else { 0 }
		}
		if digits > 0 {
			code := fastc_escape_hex_code(value, i + 2, digits)
			if code >= 0 {
				if next == `x` {
					out << u8(code)
				} else {
					fastc_push_utf8(mut out, u32(code))
				}
				i += 2 + digits
				continue
			}
		}
		decoded := match next {
			`n` { 10 }
			`t` { 9 }
			`r` { 13 }
			`\\`, `'`, `"`, `$` { int(next) }
			`0` { 0 }
			`a` { 7 }
			`b` { 8 }
			`f` { 12 }
			`v` { 11 }
			else { -1 }
		}
		if decoded >= 0 {
			out << u8(decoded)
		} else {
			out << `\\`
			out << next
		}
		i += 2
	}
	return out.bytestr()
}

// fastc_escape_hex_code reads `count` hex digits of `value` from `start`, or -1.
fn fastc_escape_hex_code(value string, start int, count int) i64 {
	if start + count > value.len {
		return -1
	}
	mut code := i64(0)
	for k in 0 .. count {
		c := value[start + k]
		digit := if c >= `0` && c <= `9` {
			int(c - `0`)
		} else if c >= `a` && c <= `f` {
			int(c - `a`) + 10
		} else if c >= `A` && c <= `F` {
			int(c - `A`) + 10
		} else {
			-1
		}
		if digit < 0 {
			return -1
		}
		code = code * 16 + digit
	}
	return code
}

// fastc_push_utf8 appends the UTF-8 encoding of `code`.
fn fastc_push_utf8(mut out []u8, code u32) {
	if code < 0x80 {
		out << u8(code)
	} else if code < 0x800 {
		out << u8(0xc0 | (code >> 6))
		out << u8(0x80 | (code & 0x3f))
	} else if code < 0x10000 {
		out << u8(0xe0 | (code >> 12))
		out << u8(0x80 | ((code >> 6) & 0x3f))
		out << u8(0x80 | (code & 0x3f))
	} else {
		out << u8(0xf0 | (code >> 18))
		out << u8(0x80 | ((code >> 12) & 0x3f))
		out << u8(0x80 | ((code >> 6) & 0x3f))
		out << u8(0x80 | (code & 0x3f))
	}
}

// fastc_string_literal spells `value` as a single-quoted V string literal.
fn fastc_string_literal(value string) string {
	escaped := value.replace('\\', '\\\\').replace("'", "\\'").replace('$', '\\$')
	return "'${escaped}'"
}

// fastc_string_array_literal spells `values` as a V `[]string` literal.
fn fastc_string_array_literal(values []string) string {
	if values.len == 0 {
		return '[]string{}'
	}
	mut quoted := []string{cap: values.len}
	for value in values {
		quoted << fastc_string_literal(value)
	}
	return '[${quoted.join(', ')}]'
}

// fastc_attribute_array_literal returns a `[]VAttribute` literal of attribute entries
// (`skip`, `json: 'Red'`).
fn fastc_attribute_array_literal(attrs []string) string {
	if attrs.len == 0 {
		return '[]VAttribute{}'
	}
	mut values := []string{cap: attrs.len}
	for attr in attrs {
		name, arg, has_arg := fastc_attribute_parts(attr)
		values << 'VAttribute{name: ${fastc_string_literal(name)}, has_arg: ${has_arg}, arg: ${fastc_string_literal(arg)}}'
	}
	return '[${values.join(', ')}]'
}

// read_comptime_is_type reads the type on the right of `<var>.typ is <Type>` and
// returns its C spelling (empty if unrecognized), the source offset just past the
// type, and the already-scanned token that follows it.
fn (g &Parser) read_comptime_is_type(mut s scanner.Scanner) (string, int, token.Token) {
	first := s.scan()
	if first == .question {
		name_tok := s.scan()
		if name_tok != .name {
			return '', s.offset, s.scan()
		}
		name := s.lit
		name_end := s.offset
		next_token := s.scan()
		if next_token == .dot {
			qualified := s.scan()
			if qualified == .name {
				module_name := g.imports[name] or { name }
				key := fastc_type_key(module_name, s.lit)
				end := s.offset
				return '?${fastc_c_declared_type_name(key)}', end, s.scan()
			}
			return '', s.offset, s.scan()
		}
		return '?${g.resolve_type_name_c(name)}', name_end, next_token
	}
	if first == .dollar {
		group := s.scan()
		if group == .name || group.is_keyword() {
			name := s.lit
			end := s.offset
			return '@${name}', end, s.scan()
		}
		return '', s.offset, s.scan()
	}
	if first == .lsbr {
		bracket := s.scan()
		if bracket == .rsbr {
			element := s.scan()
			if element == .name {
				element_c := g.resolve_type_name_c(s.lit)
				end := s.offset
				return fastc_array_c_type(element_c), end, s.scan()
			}
		}
		return '', s.offset, s.scan()
	}
	if first != .name {
		return '', s.offset, s.scan()
	}
	name := s.lit
	name_end := s.offset
	next_token := s.scan()
	if next_token == .dot {
		qualified := s.scan()
		if qualified == .name {
			module_name := g.imports[name] or { name }
			key := fastc_type_key(module_name, s.lit)
			end := s.offset
			return fastc_c_declared_type_name(key), end, s.scan()
		}
		return '', s.offset, s.scan()
	}
	return g.resolve_type_name_c(name), name_end, next_token
}

// resolve_type_name_c resolves the storage spelling used by field type patterns.
fn (g &Parser) resolve_type_name_c(name string) string {
	if name == 'isize' || name == 'usize' {
		// An unknown type group cannot match a scalar or a container element.
		return '@removed_integer'
	}
	if primitive := fastc_primitive_c_type(name) {
		return primitive
	}
	key := g.resolve_declared_type_key(name) or { return name }
	return fastc_c_declared_type_name(flat.source_type_name(key))
}

fn (mut g Parser) parse_comptime_or() !bool {
	mut value := g.parse_comptime_and()!
	g.skip_comptime_condition_line_break()
	for g.tok == .logical_or {
		g.next()
		right := g.parse_comptime_and()!
		value = value || right
		g.skip_comptime_condition_line_break()
	}
	return value
}

// skip_comptime_condition_line_break skips the `;` the scanner inserts at a line break inside
// a condition that continues on the next line with `||` or `&&`.
fn (mut g Parser) skip_comptime_condition_line_break() {
	if g.tok != .semicolon {
		return
	}
	mut look := g.s
	next := look.scan()
	if next in [.logical_or, .and] {
		g.next()
	}
}

fn (mut g Parser) parse_comptime_and() !bool {
	mut value := g.parse_comptime_unary()!
	g.skip_comptime_condition_line_break()
	for g.tok == .and {
		g.next()
		right := g.parse_comptime_unary()!
		value = value && right
		g.skip_comptime_condition_line_break()
	}
	return value
}

fn (mut g Parser) parse_comptime_unary() !bool {
	if g.tok == .not {
		g.next()
		return !g.parse_comptime_unary()!
	}
	if g.tok == .lpar {
		g.next()
		value := g.parse_comptime_or()!
		g.expect(.rpar)!
		return value
	}
	if g.tok == .key_true {
		g.next()
		return true
	}
	if g.tok == .key_false {
		g.next()
		return false
	}
	if g.tok == .string {
		actual := g.lit.trim('\'"')
		g.next()
		operator := g.tok
		if operator in [.key_in, .not_in] {
			g.next()
			g.expect(.lsbr)!
			mut found := false
			for g.tok != .rsbr {
				if g.tok != .string { return g.unsupported('compile-time string membership value') }
				found = found || actual == g.lit.trim('\'"')
				g.next()
				if g.tok == .comma { g.next() }
			}
			g.next()
			return if operator == .key_in { found } else { !found }
		}
		if operator !in [.eq, .ne] {
			return g.unsupported('compile-time string comparison operator `${g.token_source()}`')
		}
		g.next()
		if g.tok != .string {
			return g.unsupported('compile-time string comparison value `${g.token_source()}`')
		}
		expected := g.lit.trim('\'"')
		g.next()
		return if operator == .eq { actual == expected } else { actual != expected }
	}
	if g.tok == .dollar {
		// `$pkgconfig('lib')`: true when pkg-config reports the library present.
		g.next()
		if g.tok != .name || g.lit != 'pkgconfig' {
			return g.unsupported('compile-time condition `${g.token_source()}`')
		}
		g.next()
		g.expect(.lpar)!
		if g.tok != .string {
			return g.unsupported('`\$pkgconfig` library name')
		}
		library := g.lit.trim('\'"')
		g.next()
		g.expect(.rpar)!
		return pref.comptime_pkgconfig_value(library)
	}
	mut subject_pointer_depth := 0
	for g.tok in [.amp, .and] {
		subject_pointer_depth += if g.tok == .and { 2 } else { 1 }
		g.next()
	}
	if g.tok != .name {
		return g.unsupported('compile-time condition `${g.token_source()}`')
	}
	name := g.lit
	g.next()
	// `T.unaliased_typ_text() is X` (json2's encoder dispatch): a comptime type test on the type
	// with aliases resolved. After monomorphization `T` is a concrete type name here, so
	// resolve the leading name's underlying (un-aliased) type before the `is` compare; for
	// a non-alias it is a no-op.
	mut unaliased := false
	mut indirections := false
	mut pointee_type := false
	if g.tok == .dot {
		g.next()
		if g.tok != .name || g.lit !in ['unaliased_typ', 'indirections', 'pointee_type'] {
			return g.unsupported('compile-time member `.${g.token_source()}`')
		}
		unaliased = g.lit == 'unaliased_typ'
		indirections = g.lit == 'indirections'
		pointee_type = g.lit == 'pointee_type'
		g.next()
	}
	if indirections {
		operator := g.tok
		if operator !in [.eq, .ne, .lt, .gt, .le, .ge] {
			return g.unsupported('compile-time `.indirections` comparison')
		}
		g.next()
		if g.tok != .number {
			return g.unsupported('compile-time `.indirections` value')
		}
		expected := g.lit.int()
		g.next()
		resolved := g.comptime_named_type(name)
		actual := flat.source_type_syntax(resolved).c_pointer_depth() + subject_pointer_depth
		return match operator {
			.eq { actual == expected }
			.ne { actual != expected }
			.lt { actual < expected }
			.gt { actual > expected }
			.le { actual <= expected }
			.ge { actual >= expected }
			else { false }
		}
	}
	if g.tok in [.key_is, .not_is] {
		operator := g.tok
		g.next()
		mut target_is_group := false
		mut target_type := u32(0)
		if g.tok == .dollar {
			target_is_group = true
			g.next()
			if g.tok != .name && !g.tok.is_keyword() {
				return g.unsupported('compile-time type group `${g.token_source()}`')
			}
			target_type = flat.source_type_id(g.lit)
			g.next()
		} else {
			target_type = g.parse_comptime_type_pattern()!
		}
		mut left_type := g.comptime_named_type(name)
		if subject_pointer_depth > 0 {
			left_type = fastc_with_pointer_depth(left_type, subject_pointer_depth)
		}
		if unaliased {
			left_type = g.underlying_alias_type(left_type)
		}
		if pointee_type {
			left_type = (if flat.source_type_query(left_type).has(.c_pointer_suffix) {
				flat.source_type_syntax(left_type).c_pointer_base()
			} else {
				flat.source_type_void
			})
		}
		matches := g.comptime_type_matches(left_type, target_type, target_is_group)
		return if operator == .key_is { matches } else { !matches }
	}
	if g.tok in [.key_in, .not_in] && !unaliased && !pointee_type {
		// `$if T in [i8, int, $pointer]`: true when `T` matches any listed type or group.
		operator := g.tok
		g.next()
		g.expect(.lsbr)!
		mut left_type := g.comptime_named_type(name)
		if subject_pointer_depth > 0 {
			left_type = fastc_with_pointer_depth(left_type, subject_pointer_depth)
		}
		mut found := false
		for g.tok != .rsbr {
			if g.tok == .eof {
				return g.unsupported('unfinished compile-time type list')
			}
			mut target_is_group := false
			mut target_type := u32(0)
			if g.tok == .dollar {
				target_is_group = true
				g.next()
				if g.tok != .name && !g.tok.is_keyword() {
					return g.unsupported('compile-time type group `${g.token_source()}`')
				}
				target_type = flat.source_type_id(g.lit)
				g.next()
			} else {
				target_type = g.parse_comptime_type_pattern()!
			}
			found = found || g.comptime_type_matches(left_type, target_type, target_is_group)
			if g.tok == .comma {
				g.next()
			}
		}
		g.next()
		return if operator == .key_in { found } else { !found }
	}
	if g.tok in [.eq, .ne] {
		// `$if @BACKEND == 'arm64'` etc.: compare a compile-time pseudo variable to a
		// string literal.
		operator := g.tok
		g.next()
		if g.tok != .string {
			return g.unsupported('compile-time comparison value `${g.token_source()}`')
		}
		expected := g.lit.trim('\'"')
		g.next()
		actual := g.comptime_pseudo_string(name) or {
			return g.unsupported('compile-time comparison of `${name}`')
		}
		return if operator == .eq { actual == expected } else { actual != expected }
	}
	is_optional := g.tok == .question
	if is_optional {
		g.next()
	}
	return if is_optional {
		pref.comptime_optional_flag_value(g.prefs, name)
	} else {
		pref.comptime_flag_value(g.prefs, name)
	}
}

// comptime_pseudo_string returns the plain string value of a compile-time pseudo
// variable used in a `$if … == '…'` comparison, or none when it is not comparable.
fn (g &Parser) comptime_pseudo_string(name string) ?string {
	return match name {
		'@BACKEND' { g.prefs.backend.str() }
		'@OS' { g.prefs.normalized_target_os() }
		'@CCOMPILER' { g.prefs.ccompiler }
		'@PLATFORM' { g.prefs.comptime_platform() }
		else { none }
	}
}

fn (g &Parser) comptime_named_type(name string) u32 {
	if local := g.locals[name] { return local.typ }
	if primitive := fastc_primitive_c_type(name) { return flat.source_type_id(primitive) }
	if key := g.resolve_declared_type_key(name) {
		return flat.source_type_id(fastc_c_declared_type_name(flat.source_type_name(key)))
	}
	if name.len <= 3 && name[0].is_capital() { return flat.source_type_voidptr }
	return flat.source_type_id(name)
}

// parse_comptime_type_pattern leaves legacy compatibility branches unreachable.
// These names are not constructible FastC types, including uint's private C spelling.
fn (mut g Parser) parse_comptime_type_pattern() !u32 {
	if g.tok == .name && (g.lit == 'isize' || g.lit == 'usize') {
		if g.lit in g.imports {
			mut look := g.s
			if look.scan() == .dot {
				return g.parse_comptime_composite_type_pattern()
			}
		}
		g.next()
		return 0
	}
	if g.tok == .name && g.lit !in ['map', 'chan', 'thread'] {
		mut offset := g.s.offset
		for offset < g.s.src.len && fastc_source_space_byte(g.s.src[offset]) {
			offset++
		}
		if offset >= g.s.src.len || g.s.src[offset] !in [`[`, `.`, `/`] {
			return g.parse_type()
		}
	}
	return g.parse_comptime_composite_type_pattern()
}

// parse_comptime_composite_type_pattern saves recovery state only for wrappers
// and qualified or generic names; ordinary names keep the normal type parser path.
fn (mut g Parser) parse_comptime_composite_type_pattern() !u32 {
	first := g.tok
	start := g.s
	return g.parse_type() or {
		if !err.msg().contains(fastc_removed_integer_type('isize'))
			&& !err.msg().contains(fastc_removed_integer_type('usize')) {
			return err
		}
		// A removed element makes the entire composite pattern nonmatching. Consume
		// its remaining syntax without resolving types, including nested wrappers.
		mut boundary := start
		next := fastc_skip_global_type(mut boundary, first, g.path)!
		g.s = boundary
		g.tok = next
		g.lit = boundary.lit
		u32(0)
	}
}

fn (g &Parser) comptime_type_matches(left_type u32, target_type u32, target_is_group bool) bool {
	if target_type == 0 { return false }
	left := g.underlying_alias_type(left_type)
	if !target_is_group {
		target := g.underlying_alias_type(target_type)
		if left != target && g.declared_kinds[g.semantic_type_key(target)] == .interface_ {
			// `$if T is Decoder` holds for every implementation of the interface.
			return g.type_implements_interface(left_type, target)
		}
		return left == target
	}
	left_key := g.semantic_type_key(left)
	original_key := g.semantic_type_key(left_type)
	return match flat.source_type_name(target_type) {
		'array' {
			// Both dynamic and fixed-size arrays.
			flat.source_type_query(left).has(.c_array_prefix) || left == fastc_type_array
				|| flat.source_type_query(left).has(.c_fixed_array_prefix)
		}
		'array_fixed' {
			flat.source_type_query(left).has(.c_fixed_array_prefix)
		}
		'map' {
			flat.source_type_query(left).has(.c_map_prefix) || left == fastc_type_map
		}
		'string' {
			left == flat.source_type_string
		}
		'int' {
			left in [flat.source_type_i8, flat.source_type_i16, flat.source_type_i32,
				flat.source_type_i64, flat.source_type_int, flat.source_type_isize,
				flat.source_type_u8, flat.source_type_u16, flat.source_type_u32, flat.source_type_u64,
				fastc_type_uint, flat.source_type_usize]
		}
		'float' {
			left in [flat.source_type_f32, flat.source_type_f64]
		}
		'struct' {
			// Builtin `string`, `array` and `map` are structs in FastC but not in V. As in
			// V, a pointer to a struct is not a struct.
			!fastc_is_pointer_type(left)
				&& left !in [flat.source_type_string, fastc_type_array, fastc_type_map]
				&& left_key in g.declared_kinds && g.declared_kinds[left_key] == .struct_
		}
		'enum' {
			!fastc_is_pointer_type(left) && left_key in g.declared_kinds
				&& g.declared_kinds[left_key] == .enum_
		}
		'interface' {
			left_key in g.declared_kinds && g.declared_kinds[left_key] == .interface_
		}
		'alias' {
			original_key in g.declared_kinds && g.declared_kinds[original_key] == .alias_
		}
		'sumtype' {
			!fastc_is_pointer_type(left) && flat.source_type_name(left) in g.sum_types
		}
		'array_dynamic' {
			!fastc_is_pointer_type(left) && !flat.source_type_query(left).has(.c_fixed_array_prefix)
				&& (flat.source_type_query(left).has(.c_array_prefix) || left == fastc_type_array)
		}
		'option' {
			left_type == fastc_type_option || fastc_typed_option_payload(left_type) != none
		}
		'pointer' {
			fastc_is_pointer_type(left_type)
				|| left in [flat.source_type_voidptr, flat.source_type_byteptr,
					flat.source_type_charptr]
		}
		'function' {
			fastc_callable_signature(left) != none
				|| flat.source_type_name(left).starts_with('__vf_fn_type_')
				|| g.fn_alias_return_types.contains(flat.source_type_name(left))
		}
		else {
			false
		}
	}
}

// type_implements_interface reports whether `typ` has every method `iface` declares.
fn (g &Parser) type_implements_interface(typ u32, iface u32) bool {
	if typ == u32(0) || g.is_boxed_type(typ) {
		return false
	}
	iface_key := g.semantic_type_key(iface)
	indexed := iface_key in g.interface_method_names
	pair := (u64(typ) << 32) | u64(iface_key)
	if indexed {
		if implemented := g.interface_implementation_memo[pair] { return implemented }
	}
	names := g.interface_method_names[iface_key] or {
		g.interface_method_names_memo[iface_key] or {
			prefix := flat.source_type_name(iface_key) + '.'
			mut found := []string{}
			for key, _ in g.functions {
				if key.starts_with(prefix) && !key[prefix.len..].contains('.') {
					found << key[prefix.len..]
				}
			}
			mut w := unsafe { &Parser(g) }
			w.interface_method_names_memo[iface_key] = found
			found
		}
	}
	mut implemented := names.len > 0
	for name in names {
		key, _ := g.resolve_method(typ, name)
		if key !in g.functions {
			implemented = false
			break
		}
	}
	// Only the shared declaration index guarantees immutable function/type tables.
	if indexed {
		mut w := unsafe { &Parser(g) }
		w.interface_implementation_memo[pair] = implemented
	}
	return implemented
}

fn (mut g Parser) skip_open_block() ! {
	mut depth := 1
	for depth > 0 {
		if g.tok == .eof {
			return g.unsupported('unfinished compile-time block')
		}
		if g.tok == .lcbr {
			depth++
		} else if g.tok == .rcbr {
			depth--
		}
		g.next()
	}
	g.skip_semicolons()
}

fn (mut g Parser) skip_comptime_if_chain() ! {
	if g.tok != .dollar {
		return g.unsupported('compile-time `\$else` branch')
	}
	g.next()

	g.expect(.key_if)!
	// A previous branch was selected, so later conditions do not resolve types.
	for g.tok !in [.lcbr, .eof] {
		g.next()
	}
	g.expect(.lcbr)!
	g.skip_open_block()!
	if g.tok == .dollar && g.dollar_keyword_is('else') {
		g.next()
		g.expect(.key_else)!
		if g.tok == .dollar {
			g.skip_comptime_if_chain()!
		} else {
			g.expect(.lcbr)!
			g.skip_open_block()!
		}
	}
}

// read_comptime_d_expression lowers `$d('key', default)`, the compile-time
// define value. FastC does not transport `-d key=value` values into its fixed
// build, so it emits the default expression.
fn (mut g Parser) read_comptime_d_expression() !string {
	g.expect(.name)! // consume `d`
	g.expect(.lpar)!
	if g.tok != .string {
		return g.unsupported('`\$d` compile-time value key')
	}
	name := fastc_string_literal_content(g.lit)
	g.next()
	g.expect(.comma)!
	default_value := g.read_expression([token.Token.rpar])!
	value_type := g.last_expression_type
	g.expect(.rpar)!
	g.last_expression_type = value_type
	g.last_expression = []FastcExpressionToken{}
	// `-d name=value` replaces the default, in the default's type.
	value := g.prefs.compile_values[name] or { return default_value }
	if value_type == flat.source_type_string {
		return '_S(${fastc_c_string(fastc_string_literal(value))!})'
	}
	if value_type == flat.source_type_bool {
		return if value in ['1', 'true'] { 'true' } else { 'false' }
	}
	if value.len > 0 && (value[0].is_digit() || value[0] in [`-`, `+`, `.`])
		&& value.bytes().all(it.is_alnum() || it in [`.`, `_`, `-`, `+`]) {
		return '(${value})'
	}
	return g.unsupported('`\$d` value `${value}` for `${name}`')
}

// read_comptime_embed_file lowers `$embed_file('path')` by reading the file at
// generation time. Direct string accessors lower to a literal; the full runtime
// also supports an EmbedFileData descriptor whose payload is already available.
fn (mut g Parser) read_comptime_embed_file() !string {
	g.expect(.name)! // consume `embed_file`
	g.expect(.lpar)!
	if g.tok != .string {
		return g.unsupported('`\$embed_file` requires a string literal path')
	}
	path_literal := g.lit
	g.next()
	// Additional arguments (e.g. an `EmbedFileIndex` or compression option) do not
	// change what the two supported accessors return, so ignore them.
	for g.tok == .comma {
		g.next()
		g.read_expression([token.Token.comma, token.Token.rpar])!
	}
	g.expect(.rpar)!
	embed_path := fastc_string_literal_content(path_literal)
		.replace('@VEXEROOT', g.prefs.vroot)
		.replace('@VMODROOT', fastc_vmod_root_for_file(g.path))
	resolved := if os.is_abs_path(embed_path) {
		embed_path
	} else {
		os.join_path(os.dir(g.path), embed_path)
	}
	if g.selfhost && !g.prefs.selfhost {
		if !os.is_file(resolved) {
			return g.unsupported('`\$embed_file` cannot read `${resolved}`')
		}
		typ := fastc_c_declared_type_name('v.embed_file.EmbedFileData')
		g.last_expression_type = flat.source_type_id(typ)
		g.last_expression = []FastcExpressionToken{}
		return '((${typ}){.path=_S(${fastc_c_string_value(embed_path)}), .apath=_S(${fastc_c_string_value(resolved)}), .len=${os.file_size(resolved)}, .uncompressed=(u8*)${fastc_embed_symbol(resolved)}})'
	}
	content := os.read_file(resolved) or {
		return g.unsupported('`\$embed_file` cannot read `${resolved}`')
	}
	if g.tok != .dot {
		return g.unsupported('`\$embed_file` is only supported with a `.to_string()` or `.to_bytes()` accessor')
	}
	g.next()
	if g.tok != .name {
		return g.unsupported('`\$embed_file` accessor')
	}
	accessor := g.lit
	g.next()
	g.expect(.lpar)!
	g.expect(.rpar)!
	match accessor {
		'to_string', 'str' {
			g.last_expression_type = flat.source_type_string
			g.last_expression = []FastcExpressionToken{}
			return '_S(${fastc_embed_c_string_value(content, '', '')})'
		}
		else {
			return g.unsupported('`\$embed_file` accessor `.${accessor}()`')
		}
	}
}

fn fastc_embed_symbol(path string) string {
	return '__vf_embed_${fastc_fnv_hash(u64(14695981039346656037), os.real_path(path)).hex()}'
}

// fastc_collect_embedded_payloads emits each resource once, outside expressions.
// Keeping large payloads out of expression tokens bounds initializer scratch memory.
struct FastcEmbeddedPayloadResult {
	payloads      map[string]string
	error_message string
}

fn fastc_collect_source_embedded_payloads(sources []FastcSourceFile, prefs &pref.Preferences) FastcEmbeddedPayloadResult {
	mut payloads := map[string]string{}
	cache := fastc_open_build_cache(prefs) or { unsafe { nil } }
	for source in sources {
		fastc_collect_embedded_payloads_cached(cache, source.source, source.path, prefs, mut
			payloads) or {
			return FastcEmbeddedPayloadResult{ error_message: err.msg() }
		}
	}
	return FastcEmbeddedPayloadResult{ payloads: payloads }
}

fn fastc_collect_embedded_payloads(source string, path string, prefs &pref.Preferences, mut payloads map[string]string) ! {
	fastc_collect_embedded_payloads_cached(unsafe { nil }, source, path, prefs, mut payloads)!
}

// fastc_collect_embedded_payloads_cached takes the C text of an embedded file from
// `cache` while the file keeps its size and time.
fn fastc_collect_embedded_payloads_cached(cache &FastcFileCache, source string, path string, prefs &pref.Preferences, mut payloads map[string]string) ! {
	if !source.contains('$embed_file') {
		return
	}
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(token.File.unindexed(path, source.len), source)
	mut tok := scan.scan()
	for tok != .eof {
		if tok == .dollar {
			mut look := scan
			next := look.scan()
			if next == .key_if {
				if selected := fastc_scan_selected_comptime_branch(mut look, next, path, prefs) {
					fastc_collect_embedded_payloads_cached(cache, selected.source, path, prefs, mut
						payloads)!
					scan = look
					tok = selected.tok
					continue
				}
			} else if next == .name && look.lit == 'embed_file' && look.scan() == .lpar
				&& look.scan() == .string {
				embed_path := fastc_string_literal_content(look.lit)
					.replace('@VEXEROOT', prefs.vroot)
					.replace('@VMODROOT', fastc_vmod_root_for_file(path))
				resolved := if os.is_abs_path(embed_path) {
					embed_path
				} else {
					os.join_path(os.dir(path), embed_path)
				}
				name := fastc_embed_symbol(resolved)
				if name !in payloads {
					payloads[name] = fastc_embedded_payload(cache, resolved, name)!
				}
				scan = look
			}
		}
		tok = scan.scan()
	}
}

// fastc_embed_c_string_value preserves every byte, including NUL and non-UTF-8
// data. Three-digit octal escapes cannot absorb a following hexadecimal digit.
@[direct_array_access; manualfree]
fn fastc_embed_c_string_value(content string, prefix string, suffix string) string {
	mut length := prefix.len + content.len + 2 + suffix.len
	for c in content {
		if c == `"` || c == `\\` {
			length++
		} else if c < 32 || c >= 127 {
			length += 3
		}
	}
	// The returned string owns this allocation; the array is only a borrowed write view.
	data := unsafe { malloc_noscan(length + 1) }
	mut result := unsafe { data.vbytes(length + 1) }
	unsafe { vmemcpy(data, prefix.str, prefix.len) }
	result[prefix.len] = `"`
	mut offset := prefix.len + 1
	for c in content {
		if c == `"` || c == `\\` {
			result[offset] = `\\`
			result[offset + 1] = c
			offset += 2
		} else if c < 32 || c >= 127 {
			result[offset] = `\\`
			result[offset + 1] = `0` + (c >> 6)
			result[offset + 2] = `0` + ((c >> 3) & 7)
			result[offset + 3] = `0` + (c & 7)
			offset += 4
		} else {
			result[offset] = c
			offset++
		}
	}
	result[offset] = `"`
	offset++
	unsafe { vmemcpy(data + offset, suffix.str, suffix.len) }
	result[length] = 0
	return unsafe { tos(data, length) }
}

// fastc_string_literal_content returns the raw text inside a scanned string
// literal token, stripping an optional `r`/`c` prefix and the surrounding quotes.
// Embed paths contain no escape sequences, so no unescaping is required.
fn fastc_string_literal_content(literal string) string {
	mut raw := literal
	if raw.len >= 3 && raw[0] in [`r`, `c`] && raw[1] in [`'`, `"`] {
		raw = raw[1..]
	}
	if raw.len >= 2 && raw[0] in [`'`, `"`, `\``] && raw[raw.len - 1] == raw[0] {
		return raw[1..raw.len - 1]
	}
	return raw
}

// comptime_if_ends_block reports whether the `$if` chain at the current `$` is the last
// thing in its block, which makes it the block's value. Otherwise, as in
// `{ $if !macos { return error('x') } value }`, it is a statement.
fn (g &Parser) comptime_if_ends_block() bool {
	mut look := g.s
	mut tok := look.scan()
	for tok == .key_if {
		mut depth := 0
		for {
			tok = look.scan()
			if tok == .eof {
				return false
			}
			if tok in [.lpar, .lsbr] {
				depth++
			} else if tok in [.rpar, .rsbr] {
				depth--
			} else if tok == .lcbr && depth == 0 {
				break
			}
		}
		tok = fastc_skip_balanced_tokens(mut look, tok, .lcbr, .rcbr) or { return false }
		for tok == .semicolon {
			tok = look.scan()
		}
		if tok != .dollar || look.scan() != .key_else {
			break
		}
		tok = look.scan()
		if tok == .dollar {
			tok = look.scan()
			continue
		}
		if tok != .lcbr {
			return false
		}
		tok = fastc_skip_balanced_tokens(mut look, tok, .lcbr, .rcbr) or { return false }
		break
	}
	for tok == .semicolon {
		tok = look.scan()
	}
	return tok == .rcbr
}

fn (g &Parser) dollar_keyword_is(keyword string) bool {
	mut offset := g.s.offset
	for offset < g.s.src.len && g.s.src[offset] in [` `, `\t`] {
		offset++
	}
	// The keyword must end at an identifier boundary, so `$newer` is not `$new`.
	end := offset + keyword.len
	if end > g.s.src.len || g.s.src[offset..end] != keyword {
		return false
	}
	if end == g.s.src.len {
		return true
	}
	next := g.s.src[end]
	return !((next >= `a` && next <= `z`) || (next >= `A` && next <= `Z`) || (next >= `0` && next <= `9`) || next == `_`)
}

fn (g &Parser) comptime_pseudo_expression(name string) ?string {
	mut line, mut column := fastc_line_column(g.s.src, g.s.pos)
	if line == 1 {
		column += g.source_column_offset
	}
	line += g.source_line_offset
	module_name := if g.module_name == '' { 'main' } else { g.module_name }
	function_name := g.current_function
	receiver_name := g.current_receiver_text().all_after_last('.')
	method_name := if receiver_name != '' {
		'${receiver_name}.${function_name}'
	} else {
		function_name
	}
	location_method := if receiver_name == '' {
		'${module_name}.${function_name}'
	} else if g.current_method_is_static {
		'${module_name}.${receiver_name}.${function_name} (static)'
	} else {
		'${module_name}.${receiver_name}{}.${function_name}'
	}
	value := match name {
		'@FN' {
			function_name
		}
		'@METHOD' {
			method_name
		}
		'@STRUCT' {
			receiver_name
		}
		'@MOD' {
			module_name
		}
		'@FILE' {
			g.path
		}
		'@DIR' {
			os.dir(g.path)
		}
		'@LINE' {
			line.str()
		}
		'@COLUMN' {
			column.str()
		}
		'@FILE_LINE' {
			'${os.file_name(g.path)}:${line}'
		}
		'@LOCATION' {
			'${g.path}:${line}, ${location_method}'
		}
		'@VEXEROOT', '@VROOT' {
			g.prefs.vroot
		}
		'@VMODROOT' {
			fastc_vmod_root_for_file(g.path)
		}
		'@VEXE' {
			g.prefs.vexe
		}
		'@VMOD_FILE' {
			vmod_file := os.join_path_single(fastc_vmod_root_for_file(g.path), 'v.mod')
			content := os.read_file(vmod_file) or { return none }
			content.replace('\r\n', '\n')
		}
		'@VHASH' {
			g.prefs.vhash
		}
		'@VCURRENTHASH' {
			g.prefs.vcurrent_hash
		}
		'@BUILD_DATE' {
			g.prefs.build_date
		}
		'@BUILD_TIME' {
			g.prefs.build_time
		}
		'@BUILD_TIMESTAMP' {
			g.prefs.build_timestamp
		}
		'@OS' {
			g.prefs.normalized_target_os()
		}
		'@CCOMPILER' {
			g.prefs.ccompiler
		}
		'@BACKEND' {
			g.prefs.backend
		}
		'@PLATFORM' {
			g.prefs.comptime_platform()
		}
		else {
			return none
		}
	}
	return '_S(${fastc_c_string_value(value)})'
}

fn (mut g Parser) read_comptime_if_expression() !string {
	g.expect(.dollar)!
	if g.tok == .name && g.lit == 'zero' {
		return g.read_comptime_zero_expression()!
	}
	if g.tok == .name && g.lit == 'd' {
		return g.read_comptime_d_expression()!
	}
	if g.tok == .name && g.lit == 'new' {
		return g.read_comptime_new_expression()!
	}
	if g.tok == .name && g.lit == 'embed_file' {
		return g.read_comptime_embed_file()!
	}
	if g.tok == .name && g.lit in ['embed_dir', 'embed_files'] {
		return g.unsupported('`\$${g.lit}` is not supported by the fastc backend')
	}
	g.expect(.key_if)!
	condition := g.parse_comptime_or()!
	g.expect(.lcbr)!
	if condition {
		value := g.read_block_expression_value()!
		value_type := g.last_expression_type
		option_value_type := if value_type in [fastc_type_option, fastc_type_result] {
			if g.last_expression.len > 0 {
				g.option_value_type_for_expression(g.last_expression)
			} else {
				g.last_option_value_type
			}
		} else {
			u32(0)
		}
		g.skip_semicolons()
		g.expect(.rcbr)!
		if g.tok == .dollar {
			g.next()
			g.expect(.key_else)!
			if g.tok == .dollar {
				g.skip_comptime_if_chain()!
			} else {
				g.expect(.lcbr)!
				g.skip_open_block()!
			}
		}
		g.last_expression_type = value_type
		g.last_option_value_type = option_value_type
		g.last_expression = []FastcExpressionToken{}
		return value
	}
	g.skip_open_block()!
	if g.tok != .dollar {
		return g.unsupported('compile-time if expression without `\$else`')
	}
	g.next()
	g.expect(.key_else)!
	if g.tok == .dollar {
		return g.read_comptime_if_expression()!
	}
	g.expect(.lcbr)!
	value := g.read_block_expression_value()!
	value_type := g.last_expression_type
	option_value_type := if value_type in [fastc_type_option, fastc_type_result] {
		if g.last_expression.len > 0 {
			g.option_value_type_for_expression(g.last_expression)
		} else {
			g.last_option_value_type
		}
	} else {
		u32(0)
	}
	g.skip_semicolons()
	g.expect(.rcbr)!
	g.last_expression_type = value_type
	g.last_option_value_type = option_value_type
	g.last_expression = []FastcExpressionToken{}
	return value
}

// read_comptime_new_expression lowers `$new(T)` to a heap-allocated, freshly initialised `&T`.
// A struct keeps its field defaults, like a `T{}` literal would; a union starts zeroed.
fn (mut g Parser) read_comptime_new_expression() !string {
	g.expect(.name)! // consume `new`
	g.expect(.lpar)!
	typ := g.parse_type()!
	g.expect(.rpar)!
	layout := g.underlying_alias_type(typ)
	layout_key := g.semantic_type_key(layout)
	init := if fastc_is_numeric_expression_type(layout) {
		g.comptime_zero_value(typ)!
	} else if layout_key in g.declared_kinds && g.declared_kinds[layout_key] in [
		.struct_,
		.union_,
	] {
		// Union fields have no defaults, so a union starts zeroed, like `T{}`.
		fastc_register_composite_type(typ, mut g.composite_types)
		g.render_empty_struct_initializer(layout)
	} else {
		return g.unsupported('`\$new` for `${flat.source_type_name(typ)}`')
	}
	c_type := fastc_output_c_type(flat.source_type_name(typ))
	// The pointer belongs to the program, which may free it, so it never comes from the box arena.
	value := '({ ${c_type} __vf_new_value = ${init}; (${c_type}*)v_fastc_heap_copy(&__vf_new_value, sizeof(${c_type})); })'
	g.last_expression_type = fastc_with_pointer_depth(typ, 1)
	g.last_expression = []FastcExpressionToken{}
	return value
}

fn (mut g Parser) read_comptime_zero_expression() !string {
	g.expect(.name)!
	g.expect(.lpar)!
	typ := g.parse_type()!
	g.expect(.rpar)!
	value := g.comptime_zero_value(typ)!
	g.last_expression_type = typ
	g.last_expression = []FastcExpressionToken{}
	return value
}

// comptime_zero_value renders the zero value of `typ` for `$zero` and `$new`.
fn (mut g Parser) comptime_zero_value(typ u32) !string {
	layout := g.underlying_alias_type(typ)
	fastc_register_composite_type(typ, mut g.composite_types)
	value := if fastc_is_pointer_type(layout) || fastc_is_numeric_expression_type(layout)
		|| layout in [flat.source_type_bool, flat.source_type_string] {
		if layout == flat.source_type_string {
			'_SLIT0'
		} else {
			'((${fastc_output_c_type(flat.source_type_name(typ))})0)'
		}
	} else if flat.source_type_query(layout).has(.c_array_prefix)
		|| flat.source_type_query(layout).has(.c_map_prefix) {
		g.map_lookup_missing_value_expression(typ)
	} else if enum_key := g.underlying_enum_type_key(g.semantic_type_key(layout)) {
		names := g.enum_field_names[flat.source_type_name(layout)]
		if !g.enum_flags[enum_key] && names.len > 0 {
			'${flat.source_type_name(layout)}__${names[0]}'
		} else {
			'((${flat.source_type_name(typ)})0)'
		}
	} else if layout == fastc_type_option {
		'(Option){.state=2}'
	} else if layout == fastc_type_chan {
		// A channel is a C pointer to its runtime struct; its zero value is the null channel.
		'((chan)0)'
	} else if fastc_callable_signature(layout) != none || g.fn_alias_return_types.contains(flat.source_type_name(typ)) {
		// A named function alias (`type Cb = fn (int) int`) resolves to a layout without the
		// callable name, so it is recognised by its own name, as render.v does. V accepts only
		// one alias level, so the name is checked directly.
		// A function type is a C function pointer; its zero value is the null pointer.
		'((${fastc_output_c_type(flat.source_type_name(typ))})0)'
	} else if flat.source_type_query(layout).has(.c_fixed_array_prefix) {
		// A fixed array has no declared key; its zero value is the empty initializer.
		g.render_empty_struct_initializer(typ)
	} else if g.semantic_type_key(layout) in g.declared_kinds
		&& g.declared_kinds[g.semantic_type_key(layout)] == .struct_ {
		// An undeclared key would read as the enum zero value `.struct_`, so check membership first.
		// Use the resolved layout: an alias name has no field defaults of its own.
		g.render_empty_struct_initializer(layout)
	} else {
		return g.unsupported('`\$zero` for `${flat.source_type_name(typ)}`')
	}
	return value
}

// --- veb `$veb.html()` template compilation -----------------------------------
// FastC compiles a handler's HTML template into V that accumulates the rendered
// output into a string builder local, mirroring the v3 parser's `compile_template_file`
// but only for the constructs gitly's templates use so far: plain text, `@{expr}` /
// `@ident` interpolation (HTML-escaped via `veb.filter_html`), `%key` i18n shorthand,
// `@include`, and `@if` / `@for` / `@else` control flow. Other `@` directives are
// reported as unsupported.
fn fastc_veb_ident_start(c u8) bool {
	return (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || c == `_`
}

fn fastc_veb_ident_part(c u8) bool {
	return fastc_veb_ident_start(c) || (c >= `0` && c <= `9`)
}

// fastc_veb_balanced_brace returns the index of the `}` matching the `{` at open_index,
// or -1 if unbalanced.
fn fastc_veb_balanced_brace(s string, open_index int) int {
	mut depth := 0
	mut i := open_index
	for i < s.len {
		if s[i] == `{` {
			depth++
		} else if s[i] == `}` {
			depth--
			if depth == 0 {
				return i
			}
		}
		i++
	}
	return -1
}

// fastc_veb_balanced_pair returns the index just past the `close` matching the `open`
// at open_index (or -1 if unbalanced). Single/double-quoted spans are skipped so
// brackets inside string literals (`@get('/a]b')`) do not affect nesting.
fn fastc_veb_balanced_pair(s string, open_index int, open u8, close u8) int {
	mut depth := 0
	mut i := open_index
	mut in_single := false
	mut in_double := false
	for i < s.len {
		ch := s[i]
		if ch == `\\` {
			i += 2
			continue
		}
		if in_single {
			if ch == `'` {
				in_single = false
			}
			i++
			continue
		}
		if in_double {
			if ch == `"` {
				in_double = false
			}
			i++
			continue
		}
		if ch == `'` {
			in_single = true
		} else if ch == `"` {
			in_double = true
		} else if ch == open {
			depth++
		} else if ch == close {
			depth--
			if depth == 0 {
				return i + 1
			}
		}
		i++
	}
	return -1
}

// fastc_veb_at_expr_end returns the index just past a bare `@` expression beginning at
// `start` (the char after `@`): an identifier plus any `.field` member accesses,
// `[index]` subscripts and `(call)` suffixes (`@a.b.c`, `@t.id`, `@f(x)`), mirroring the
// v parser's `find_tmpl_complex_at_expr_end`. Returns `start` if not an identifier.
fn fastc_veb_at_expr_end(s string, start int) int {
	if start >= s.len || !fastc_veb_ident_start(s[start]) {
		return start
	}
	mut i := start + 1
	for i < s.len && fastc_veb_ident_part(s[i]) {
		i++
	}
	for i < s.len {
		if s[i] == `[` {
			end := fastc_veb_balanced_pair(s, i, `[`, `]`)
			if end == -1 {
				return i
			}
			i = end
			continue
		}
		if s[i] == `(` {
			end := fastc_veb_balanced_pair(s, i, `(`, `)`)
			if end == -1 {
				return i
			}
			i = end
			continue
		}
		if i + 1 < s.len && s[i] == `.` && fastc_veb_ident_start(s[i + 1]) {
			i += 2
			for i < s.len && fastc_veb_ident_part(s[i]) {
				i++
			}
			continue
		}
		break
	}
	return i
}

// fastc_veb_expand_tr rewrites veb's `%key` / `%raw key` translation shorthand into
// `@{...}` interpolations of `veb.tr(...)`, mirroring the v3 parser's shorthand.
fn fastc_veb_expand_tr(line string, ctx_name string) string {
	if !line.contains('%') {
		return line
	}
	mut out := ''
	mut i := 0
	for i < line.len {
		if line[i] == `%` {
			mut is_raw := false
			mut start := i + 1
			if i + 5 <= line.len && line[i + 1..i + 5] == 'raw ' {
				is_raw = true
				start = i + 5
			}
			mut end := start
			for end < line.len && fastc_veb_ident_part(line[end]) {
				end++
			}
			key := line[start..end]
			if key.len > 0 {
				if is_raw {
					out += '@{veb.raw(veb.tr(${ctx_name}.lang.str(), "${key}"))}'
				} else {
					out += '@{veb.tr(${ctx_name}.lang.str(), "${key}")}'
				}
				i = end
				continue
			}
		}
		out += line[i].ascii_str()
		i++
	}
	return out
}

// fastc_veb_line_content converts one template text line into the content of a V
// single-quoted string literal: literal characters are escaped, `@{expr}` / `@ident`
// become `${veb.filter_html(expr)}` interpolations, and `@@` an literal `@`.
fn fastc_veb_line_content(line string, ctx_name string) string {
	expanded := fastc_veb_expand_tr(line, ctx_name)
	mut out := ''
	mut i := 0
	for i < expanded.len {
		ch := expanded[i]
		if ch == `\\` {
			out += '\\\\'
			i++
			continue
		}
		if ch == `'` {
			out += "\\'"
			i++
			continue
		}
		if ch == `$` {
			// A literal `$` in the template must not become interpolation in the
			// generated V string.
			out += r'\$'
			i++
			continue
		}
		if ch == `@` {
			if i + 1 < expanded.len && expanded[i + 1] == `@` {
				out += '@'
				i += 2
				continue
			}
			if i + 1 < expanded.len && expanded[i + 1] == `{` {
				close := fastc_veb_balanced_brace(expanded, i + 1)
				if close != -1 {
					expr := expanded[i + 2..close]
					out += r'\$' + '{veb.filter_html(' + expr + ')}'
					i = close + 1
					continue
				}
			}
			if i + 1 < expanded.len && fastc_veb_ident_start(expanded[i + 1]) {
				// A bare `@expr` interpolation covers the whole member/subscript/call
				// chain (`@author.username`, `@t.id`, `@f(x)`), not just the leading name.
				end := fastc_veb_at_expr_end(expanded, i + 1)
				expr := expanded[i + 1..end]
				out += r'\$' + '{veb.filter_html(' + expr + ')}'
				i = end
				continue
			}
			out += '@'
			i++
			continue
		}
		out += ch.ascii_str()
		i++
	}
	return out
}

// fastc_veb_read_template_lines reads a template file, inlining `@include 'path'`
// directives relative to the including file's directory.
fn fastc_veb_read_template_lines(path string, depth int) ![]string {
	if depth > 32 {
		return error('`@include` recursion too deep')
	}
	raw := os.read_lines(path) or { return error('cannot read template `${path}`') }
	base_dir := os.dir(os.real_path(path))
	mut out := []string{}
	for line in raw {
		trimmed := line.trim_space()
		if trimmed.starts_with('@include ') {
			mut inc := trimmed['@include '.len..].trim_space()
			inc = inc.trim_left('\'"').trim_right('\'"')
			inc_path := os.join_path_single(base_dir, inc)
			included := fastc_veb_read_template_lines(inc_path, depth + 1)!
			for included_line in included {
				out << included_line
			}
			continue
		}
		out << line
	}
	return out
}

// fastc_veb_compile_template compiles an HTML template into V source that accumulates
// the rendered output into `bname`.
// fastc_veb_append_stmt returns `<bname> += '<content>'` as a V statement. The single
// quotes are concatenated rather than written as `\'` inside an interpolated string
// literal, which FastC's own string lowering mis-renders.
fn fastc_veb_append_stmt(bname string, content string) string {
	q := "'"
	return '${bname} += ' + q + content + q + '\n'
}

fn fastc_veb_compile_template(path string, bname string, ctx_name string) !string {
	lines := fastc_veb_read_template_lines(path, 0)!
	mut out := 'mut ${bname} := ' + "''" + '\n'
	mut current := ''
	// Distinguishes control-flow braces (`@if`/`@for`, emitted as V `{`/`}`) from HTML
	// block shorthands (`.class {` / `span.x {` / `#id {`, emitted as <div>/<span> text)
	// so a closing `}` line resolves to the right one, mirroring the v parser's
	// `brace_block_kinds` stack.
	mut block_kinds := []string{}
	for line in lines {
		trimmed := line.trim_space()
		if trimmed.starts_with('@if ') {
			out += fastc_veb_append_stmt(bname, current)
			current = ''
			header := trimmed['@if '.len..].trim_right('{').trim_space()
			out += 'if ${header} {\n'
			block_kinds << 'control'
			continue
		}
		if trimmed.starts_with('@for ') {
			out += fastc_veb_append_stmt(bname, current)
			current = ''
			header := trimmed['@for '.len..].trim_right('{').trim_space()
			out += 'for ${header} {\n'
			block_kinds << 'control'
			continue
		}
		if trimmed == '@else' || trimmed == '@else {' || trimmed == '@else{' || trimmed.starts_with('@else if ') {
			out += fastc_veb_append_stmt(bname, current)
			current = ''
			rest := trimmed['@else'.len..].trim_right('{').trim_space()
			out += '} else ${rest} {\n'
			continue
		}
		if trimmed == '@end' {
			out += fastc_veb_append_stmt(bname, current)
			current = ''
			out += '}\n'
			if block_kinds.len > 0 && block_kinds.last() == 'control' {
				block_kinds.delete_last()
			}
			continue
		}
		if trimmed == '}' {
			// A closing HTML block (`</div>` / `</span>` text) unless it matches a
			// control block opened with a trailing `{`, which closes as V `}`.
			if block_kinds.len > 0 && block_kinds.last() == 'span' {
				current += '</span>' + r'\n'
				block_kinds.delete_last()
			} else if block_kinds.len > 0 && block_kinds.last() == 'div' {
				current += '</div>' + r'\n'
				block_kinds.delete_last()
			} else {
				out += fastc_veb_append_stmt(bname, current)
				current = ''
				out += '}\n'
				if block_kinds.len > 0 && block_kinds.last() == 'control' {
					block_kinds.delete_last()
				}
			}
			continue
		}
		if trimmed.starts_with('span.') && trimmed.ends_with('{') {
			// `span.header {` => `<span class="header">`
			class := trimmed['span.'.len..trimmed.len - 1].trim_space()
			current += '<span class="${class}">' + r'\n'
			block_kinds << 'span'
			continue
		}
		if trimmed.starts_with('.') && trimmed.ends_with('{') {
			// `.header {` => `<div class="header">`
			class := trimmed[1..trimmed.len - 1].trim_space()
			current += '<div class="${class}">' + r'\n'
			block_kinds << 'div'
			continue
		}
		if trimmed.starts_with('#') && trimmed.ends_with('{') {
			// `#header {` => `<div id="header">`
			id := trimmed[1..trimmed.len - 1].trim_space()
			current += '<div id="${id}">' + r'\n'
			block_kinds << 'div'
			continue
		}
		if trimmed.starts_with('@css ') || trimmed.starts_with('@js ') {
			// `@css 'url'` / `@js 'url'` expand to a literal <link>/<script> tag whose
			// URL is emitted verbatim (mirrors the v parser's tmpl.v), so treat the
			// generated HTML as ordinary template content.
			q := "'"
			is_css := trimmed.starts_with('@css ')
			prefix := if is_css { '@css '.len } else { '@js '.len }
			url := trimmed[prefix..].trim_space().trim(q)
			line_html := if is_css {
				'<link href="${url}" rel="stylesheet" type="text/css">'
			} else {
				'<script src="${url}"></script>'
			}
			current += fastc_veb_line_content(line_html, ctx_name) + r'\n'
			continue
		}
		// A standalone `@ident` line (control directives `@if`/`@for`/... are handled above)
		// is a bare interpolation like `@source`, not a directive — render it as content.
		// Only a `@` followed by a non-identifier is a malformed/unsupported directive.
		if trimmed.starts_with('@') && !trimmed.starts_with('@@') && !trimmed.starts_with('@{') && !(trimmed.len > 1 && fastc_veb_ident_start(trimmed[1])) {
			return error('unsupported template directive `${trimmed}`')
		}
		current += fastc_veb_line_content(line, ctx_name) + r'\n'
	}
	out += fastc_veb_append_stmt(bname, current)
	return out
}

// fastc_veb_template_path resolves the current handler's HTML template file
// (`templates/<fn>.html`, with a directory-relative and a vmod-root fallback).
fn (g &Parser) fastc_veb_template_path() ?string {
	dir := os.dir(os.real_path(g.path))
	fn_name := g.current_function
	mut candidates := [
		os.join_path(dir, 'templates', '${fn_name}.html'),
		os.join_path_single(dir, '${fn_name}.html'),
	]
	vmod_root := fastc_vmod_root_for_file(g.path)
	if vmod_root != '' && vmod_root != dir {
		candidates << os.join_path(vmod_root, 'templates', '${fn_name}.html')
	}
	for candidate in candidates {
		if os.exists(candidate) {
			return candidate
		}
	}
	return none
}

// fastc_veb_resolve_explicit_path resolves an explicit `$veb.html('path')` template path,
// relative to the source file's directory (and the vmod root), or as given.
fn (g &Parser) fastc_veb_resolve_explicit_path(path string) ?string {
	dir := os.dir(os.real_path(g.path))
	mut candidates := [
		os.join_path_single(dir, path),
		path,
	]
	vmod_root := fastc_vmod_root_for_file(g.path)
	if vmod_root != '' && vmod_root != dir {
		candidates << os.join_path_single(vmod_root, path)
	}
	for candidate in candidates {
		if os.exists(candidate) {
			return candidate
		}
	}
	return none
}

// fastc_veb_context_name returns the veb `Context` argument name in scope (the handler's
// `mut ctx Context` parameter), defaulting to `ctx`.
fn (g &Parser) fastc_veb_context_name() string {
	if 'ctx' in g.locals {
		return 'ctx'
	}
	for name, local in g.locals {
		base := fastc_trim_pointer_type(local.typ)
		if base == flat.source_type_id('Context') || flat.source_type_syntax(base).last_double_underscore_suffix() == flat.source_type_id('Context') {
			return name
		}
	}
	return 'ctx'
}

// parse_veb_html_return lowers `return $veb.html()`: it compiles the handler's template
// into builder statements, then returns `<ctx>.html(<builder>)`.
fn (mut g Parser) parse_veb_html_return() !bool {
	g.next() // consume `$`
	if g.tok != .name || g.lit != 'veb' {
		return g.unsupported('comptime `\$` expression')
	}
	g.next() // consume `veb`
	g.expect(.dot)!
	if g.tok != .name || g.lit != 'html' {
		return g.unsupported('`\$veb.${g.lit}()` is not supported (only `\$veb.html()`)')
	}
	g.next() // consume `html`
	g.expect(.lpar)!
	mut explicit_path := ''
	if g.tok == .string {
		explicit_path = g.lit.trim('\'"')
		g.next()
	}
	if g.tok != .rpar {
		return g.unsupported('`\$veb.html(...)` argument must be a string-literal path')
	}
	g.expect(.rpar)!
	g.consume_statement_end()
	tmpl_path := if explicit_path != '' {
		g.fastc_veb_resolve_explicit_path(explicit_path) or {
			return g.unsupported('veb template `${explicit_path}` not found')
		}
	} else {
		g.fastc_veb_template_path() or {
			return g.unsupported('veb template for `${g.current_function}` not found')
		}
	}
	ctx_name := g.fastc_veb_context_name()
	bname := '__vf_veb_tmpl'
	mut lowering := fastc_veb_compile_template(tmpl_path, bname, ctx_name) or {
		return g.unsupported('veb template `${tmpl_path}`: ${err.msg()}')
	}
	lowering += 'return ${ctx_name}.html(${bname})\n'
	g.write_line('{')
	g.indent++
	g.emit_orm_lowering_statements(lowering)!
	g.indent--
	g.write_line('}')
	return true
}

fn (mut g Parser) parse_selected_comptime_block() !bool {
	g.write_line('{')
	g.indent++
	terminates := g.parse_block_body()!
	g.indent--
	g.write_line('}')
	return terminates
}

const fastc_comptime_field_flags = ['is_option', 'is_array', 'is_map', 'is_chan', 'is_struct',
	'is_enum', 'is_pub', 'is_mut']

// comptime_field_flag answers `field.is_map` and the other kind tests of a `$for` field on
// its type without option, pointer and alias wrappers, as the regular compiler does.
fn (g &Parser) comptime_field_flag(field FastcStructField, flag string) bool {
	match flag {
		'is_option' { return field.option_value_type != 0 || field.typ == fastc_type_option }
		'is_pub' { return field.is_public }
		'is_mut' { return field.is_mutable }
		else {}
	}
	value_type := if field.option_value_type != 0 { field.option_value_type } else { field.typ }
	core := fastc_trim_pointer_type(g.underlying_alias_type(fastc_trim_pointer_type(value_type)))
	query := flat.source_type_query(core)
	if flag == 'is_array' {
		return query.has(.c_array_prefix) || query.has(.c_fixed_array_prefix)
	}
	if flag == 'is_map' {
		return query.has(.c_map_prefix)
	}
	if flag == 'is_chan' {
		return field.chan_element_type != 0 || core == fastc_type_chan
	}
	// Primitives, strings, arrays and maps are builtin structs in C, but not V structs.
	if fastc_primitive_c_type_id(core) != none || query.has(.c_array_prefix)
		|| query.has(.c_fixed_array_prefix) || query.has(.c_map_prefix) {
		return false
	}
	kind := g.declared_kinds[g.semantic_type_key(core)] or { return false }
	return (flag == 'is_struct' && kind == .struct_) || (flag == 'is_enum' && kind == .enum_)
}

// comptime_type_methods lists the methods with a receiver of the declared C type
// `c_type`, in declaration order, for `$for method in T.methods`.
fn (g &Parser) comptime_type_methods(c_type string) map[string]FastcFunctionSignature {
	type_key := flat.source_type_name(g.semantic_type_key(flat.source_type_id(c_type)))
	prefix := type_key + '.'
	mut found := []FastcFunctionSignature{}
	mut names := []string{}
	for key, signature in g.functions {
		if !key.starts_with(prefix) || signature.is_static_method || signature.is_disabled {
			continue
		}
		name := key[prefix.len..]
		if name.contains('.') {
			continue
		}
		mut index := found.len
		for index > 0 && (found[index - 1].path > signature.path
			|| (found[index - 1].path == signature.path && found[index - 1].position > signature.position)) {
			index--
		}
		found.insert(index, signature)
		names.insert(index, name)
	}
	mut methods := map[string]FastcFunctionSignature{}
	for index, name in names {
		methods[name] = found[index]
	}
	return methods
}

// substitute_comptime_method rewrites one `$for method in T.methods` body: `<var>.name`
// becomes the method name literal, `x.$<var>(...)` a direct call, and
// `<var>.return_type is <Type>` a literal `true`/`false`.
fn (g &Parser) substitute_comptime_method(source_file FastcSourceFile, loop_var string, method_name string, signature FastcFunctionSignature) FastcSourceFile {
	body := source_file.source
	file := token.File.unindexed('cm', body.len)
	mut s := scanner.new_scanner(g.prefs, .normal)
	s.init(file, body)
	mut edits := []FastcSourceEdit{}
	mut previous := token.Token.unknown
	mut tok := s.scan()
	for tok != .eof {
		if tok == .dollar && previous == .dot {
			dollar_pos := s.pos
			name_tok := s.scan()
			if fastc_comptime_loop_var_token(name_tok) && s.lit == loop_var {
				edits << FastcSourceEdit{
					start:       dollar_pos
					end:         s.offset
					replacement: method_name
				}
				previous = .name
				tok = s.scan()
				continue
			}
			previous = .dollar
			tok = name_tok
			continue
		}
		if fastc_comptime_loop_var_token(tok) && s.lit == loop_var && previous != .dot {
			var_pos := s.pos
			after := s.scan()
			if after == .dot {
				member := s.scan()
				if member == .name && s.lit == 'name' {
					edits << FastcSourceEdit{
						start:       var_pos
						end:         s.offset
						replacement: "'${method_name}'"
					}
					previous = .string
					tok = s.scan()
					continue
				}
				if member == .name && s.lit == 'return_type' {
					is_tok := s.scan()
					if is_tok == .key_is {
						type_c, type_end, next_after := g.read_comptime_is_type(mut s)
						if type_c != '' {
							matches := if type_c.starts_with('?') {
								signature.return_type == fastc_type_option
									&& signature.option_type == flat.source_type_id(type_c[1..])
							} else if type_c.starts_with('@') {
								g.comptime_type_matches(signature.return_type, flat.source_type_id(type_c[1..]),
									true)
							} else {
								signature.return_type == flat.source_type_id(type_c)
							}
							edits << FastcSourceEdit{
								start:       var_pos
								end:         type_end
								replacement: if matches { 'true' } else { 'false' }
							}
							previous = if matches {
								token.Token.key_true
							} else {
								token.Token.key_false
							}
							tok = next_after
							continue
						}
					}
					previous = is_tok
					tok = is_tok
					continue
				}
				previous = member
				tok = s.scan()
				continue
			}
			previous = after
			tok = after
			continue
		}
		previous = tok
		tok = s.scan()
	}
	return fastc_apply_mapped_source_edits(source_file, edits)
}

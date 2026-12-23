module fastc

import v.flat
import v.token

// A spawned worker can outlive the function that received a by-value argument.
// Promote its storage once so every worker and subsequent address uses one cell.
fn (mut g Parser) promote_spawn_parameter_storage() {
	if !g.selfhost || g.locals.len == 0 { return }
	for name in g.spawn_escaping_parameters() {
		local := g.locals[name] or { continue }
		if local.is_reference { continue }
		c_name := g.local_c_name(name)
		storage := g.temporary_name('spawn_parameter')
		g.write_line('__typeof__(${c_name}) *${storage} = (__typeof__(${c_name}) *)v_fastc_interface_box(&${c_name}, sizeof(${c_name}));')
		g.locals[name] = FastcLocal{
			...local
			is_reference: true
			typ:          flat.source_type_composition_two(.concat, local.typ, flat.source_type_id('*'))
			c_name:       storage
		}
	}
	g.type_memo.clear()
}

fn (g &Parser) spawn_escaping_parameters() []string {
	// Source buffers are immutable. Anonymous and generic functions temporarily
	// replace them, so share the byte check only while this exact buffer is current.
	source_pointer := voidptr(g.s.src.str)
	if !g.spawn_source_checked || g.spawn_source_pointer != source_pointer
		|| g.spawn_source_length != g.s.src.len {
		mut w := unsafe { &Parser(g) }
		w.spawn_source_pointer = source_pointer
		w.spawn_source_length = g.s.src.len
		w.spawn_source_has_word = fastc_source_contains_word(g.s.src, 'spawn')
			|| fastc_source_contains_word(g.s.src, 'go')
		w.spawn_source_checked = true
	}
	if !g.spawn_source_has_word { return [] }
	mut names := []string{}
	mut scan := g.s
	mut tok := g.tok
	mut braces := 1
	for tok != .eof && braces > 0 {
		if tok in [.key_spawn, .key_go] {
			mut call := scan
			mut call_tok := call.scan()
			callee := call.lit
			if call_tok == .name {
				call_tok = call.scan()
				if call_tok == .dot {
					if local := g.locals[callee] {
						if !local.is_reference && !flat.source_type_query(g.underlying_alias_type(local.typ)).has(.c_pointer_suffix) && callee !in names {
							names << callee
						}
					}
				}
			}
			for call_tok !in [.lpar, .semicolon, .rcbr, .eof] { call_tok = call.scan() }
			if call_tok == .lpar {
				mut depth := 1
				mut previous := token.Token.lpar
				for depth > 0 {
					call_tok = call.scan()
					if call_tok == .eof { break }
					if previous == .amp && call_tok == .name && call.lit in g.locals && call.lit !in names {
						names << call.lit
					}
					if call_tok == .lpar { depth++ }
					if call_tok == .rpar { depth-- }
					previous = call_tok
				}
			}
		}
		if tok == .lcbr { braces++ }
		if tok == .rcbr { braces-- }
		tok = scan.scan()
	}
	return names
}

// scan_escaping_address_locals returns the names whose address the function body, which
// starts at the current token, stores in a struct literal field (`field: &name`), appends
// (`<< &name`) or returns (`return &name`). V allocates such locals on the heap, so the
// address stays valid after the function returns.
fn (g &Parser) scan_escaping_address_locals() map[string]bool {
	mut names := map[string]bool{}
	if !g.selfhost || !g.s.src.contains('&') {
		return names
	}
	mut scan := g.s
	mut tok := g.tok
	mut braces := 1
	mut previous := token.Token.unknown
	for tok != .eof && braces > 0 {
		if tok == .amp && previous in [.colon, .key_return, .left_shift] {
			mut look := scan
			if look.scan() == .name {
				name := look.lit
				if look.scan() != .lpar {
					names[name] = true
				}
			}
		}
		if tok == .lcbr { braces++ }
		if tok == .rcbr { braces-- }
		previous = tok
		tok = scan.scan()
	}
	return names
}

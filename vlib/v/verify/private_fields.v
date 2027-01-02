module verify

import v.flat

// Integer fields such as the position of a scanner, which start at zero and are only ever
// increased. Their unknown values are assumed to be at least zero.
//
// Only the source decides this, before any function is translated. The struct has to be
// private, because V lets other modules write the private fields of a public one with a
// positional literal, through an embedding struct or in a generic function. Then every write
// to a field of that name in the module has to add or assign a number that is not negative.
// That an addition does not wrap around is a goal of the function that makes it.

// The narrower `i8` and `i16` are left out: a literal such as 200 can wrap around in them.
const signed_types = ['int', 'i32', 'i64', 'isize']

// FieldScan collects what rules out the fields of a module.
struct FieldScan {
mut:
	// The names of fields with a write that can make them negative.
	names map[string]bool
	// The module can write any memory or any field.
	all bool
	// The module has its own function `decode`, so a plain call of it is not a JSON decoder.
	own_decode bool
}

// mark_nonnegative_fields finds these fields in the modules whose files are all known.
fn (mut g Generator) mark_nonnegative_fields(partial map[string]bool) {
	mut candidates := map[string][]string{}
	for name, id in g.struct_nodes {
		node := g.a.node(id)
		// `pub struct` has the operator `.arrow`.
		if node.op == .arrow || name !in g.structs || g.ambiguous_structs[name] { continue }
		file, _ := g.node_source(node)
		module_name := g.modules[file]
		if partial[module_name] { continue }
		if g.a.children_of(node).any(g.is_nonnegative_candidate(g.a.node(it))) {
			candidates[module_name] << name
		}
	}
	if candidates.len == 0 { return }
	mut scans := map[string]FieldScan{}
	// Generic functions and interfaces of any module can write fields by their name.
	mut shared_scan := FieldScan{}
	for raw in g.a.file_node_ids {
		file := g.a.node(flat.NodeId(raw))
		module_name := g.modules[file.value]
		if module_name in candidates {
			mut scan := scans[module_name] or { FieldScan{} }
			scan.own_decode = g.declares_decode(module_name)
			g.scan_field_writes(flat.NodeId(raw), mut scan)
			scans[module_name] = scan
		}
		g.scan_shared_writes(flat.NodeId(raw), mut shared_scan)
	}
	if shared_scan.all { return }
	for module_name, names in candidates {
		scan := scans[module_name] or { continue }
		if scan.all { continue }
		for name in names {
			mut fields := g.structs[name].clone()
			for id in g.a.children_of(g.a.node(g.struct_nodes[name])) {
				field := g.a.node(id)
				if !g.is_nonnegative_candidate(field) || scan.names[field.value]
					|| shared_scan.names[field.value] {
					continue
				}
				known := fields[field.value] or { continue }
				fields[field.value] = StructField{ ...known, nonnegative: true }
			}
			g.structs[name] = fields.clone()
		}
	}
}

// is_nonnegative_candidate reports whether a field is a private signed integer that does not
// start below zero.
fn (g &Generator) is_nonnegative_candidate(field &flat.Node) bool {
	if field.kind != .field_decl || field.typ_text() !in signed_types { return false }
	flags := field.generic_params()[0] or { '' }
	return !flags.contains_any('pgove') && (field.children_count == 0
		|| (field.children_count == 1 && g.cannot_be_negative(g.a.child(field, 0))))
}

// cannot_be_negative reports whether an expression is plainly at least zero, apart from an
// overflow, which is a goal where the expression is used.
fn (g &Generator) cannot_be_negative(id flat.NodeId) bool {
	node := g.a.node(id)
	return match node.kind {
		// A longer literal could be too large for 32 bits.
		.int_literal { !node.value.starts_with('-') && node.value.len < 10 }
		.paren { node.children_count == 1 && g.cannot_be_negative(g.a.child(node, 0)) }
		.infix {
			node.op in [.plus, .mul, .div] && node.children_count == 2
				&& g.cannot_be_negative(g.a.child(node, 0))
				&& g.cannot_be_negative(g.a.child(node, 1))
		}
		// The length of a string or an array, unless a struct has a field of that name.
		.selector { node.value == 'len' && node.children_count == 1 && !g.redefines_length }
		else { false }
	}
}

// scan_field_writes notes the writes of a module that can make a field negative.
fn (g &Generator) scan_field_writes(id flat.NodeId, mut scan FieldScan) {
	if int(id) < 0 || int(id) >= g.a.nodes.len || scan.all { return }
	node := g.a.node(id)
	children := g.a.children_of(node)
	if node.is_mut && node.kind == .selector { scan.names[node.value] = true }
	match node.kind {
		.assign, .selector_assign, .index_assign, .decl_assign {
			if children.len == 2 {
				target := g.without_parens(children[0])
				if target.kind == .selector && node.kind != .decl_assign {
					if g.is_computed_field(target) { scan.all = true }
					if node.op !in [.assign, .plus_assign] || !g.cannot_be_negative(children[1]) {
						scan.names[target.value] = true
					}
				}
			} else if node.kind != .decl_assign {
				// `a.x, b.y = f()` or `a.x, b.y = b.y, a.x`.
				for child in children {
					target := g.without_parens(child)
					if target.kind != .selector { continue }
					if g.is_computed_field(target) { scan.all = true }
					scan.names[target.value] = true
				}
			}
		}
		.postfix {
			if node.op != .inc && children.len > 0 {
				target := g.without_parens(children[0])
				if target.kind == .selector { scan.names[target.value] = true }
			}
		}
		.prefix {
			if node.op == .amp && children.len > 0 {
				target := g.without_parens(children[0])
				if target.kind == .selector { scan.names[target.value] = true }
			}
		}
		.field_init {
			// `Scanner{ pos: n }`, also in `Scanner{ ...s, pos: n }`.
			if node.value != '' && children.len > 0 && !g.cannot_be_negative(children[0]) {
				scan.names[node.value] = true
			}
		}
		.struct_init {
			// `Scanner{ text, n }` names no fields.
			if children.any(g.a.node(it).kind != .field_init || g.a.node(it).value == '') {
				g.rule_out_fields_of(node, mut scan)
			}
		}
		.cast_expr {
			// `&Scanner(p)` or `&u8(s)` can look at any memory as anything.
			text := node.value_text()
			if text in ['u64', 'usize', 'i64', 'isize', 'int', 'u32'] && children.len == 1 {
				// `u64(voidptr(s))` only reads the address.
				address := g.without_parens(children[0])
				if address.kind == .cast_expr && address.value_text() == 'voidptr' {
					for child in g.a.children_of(address) { g.scan_field_writes(child, mut scan) }
					return
				}
			}
			if (text.starts_with('&') || text in ['voidptr', 'byteptr', 'charptr'])
				&& !(children.len == 1 && g.is_nil(children[0])) {
				scan.all = true
			}
		}
		.struct_decl {
			// The fields of a union share their memory.
			if node.typ_text().split(',').contains('union')
				&& !children.all(is_plain_number(g.a.node(it).typ_text())) {
				scan.all = true
			}
		}
		.asm_stmt, .sql_expr { scan.all = true }
		.call {
			if children.len > 0 && g.reaches_any_memory(children[0], scan.own_decode) {
				scan.all = true
			}
		}
		else {}
	}
	for child in children { g.scan_field_writes(child, mut scan) }
}

// rule_out_fields_of rules out all fields of the type of a literal. An alias or a type that
// has no struct of its own here can be any of them.
fn (g &Generator) rule_out_fields_of(literal &flat.Node, mut scan FieldScan) {
	file, _ := g.node_source(literal)
	name := g.type_name_in(g.modules[file], literal.value_text())
	decl := g.struct_nodes[name] or {
		scan.all = true
		return
	}
	for id in g.a.children_of(g.a.node(decl)) { scan.names[g.a.node(id).value] = true }
}

// reaches_any_memory reports whether a callee is a C function, one that copies raw memory, or
// a decoder that fills in structs.
fn (g &Generator) reaches_any_memory(id flat.NodeId, own_decode bool) bool {
	node := g.a.node(id)
	if node.kind == .selector && node.children_count == 1 {
		return node.value == 'decode' || g.names(g.a.child(node, 0), 'C')
	}
	if node.kind == .index && node.children_count > 0 {
		return g.reaches_any_memory(g.a.child(node, 0), own_decode)
	}
	return node.kind == .ident && (node.value.starts_with('C.')
		|| node.value in ['vmemcpy', 'vmemmove', 'vmemset', 'memdup']
		|| (node.value == 'decode' && !own_decode))
}

fn (g &Generator) declares_decode(module_name string) bool {
	for raw in g.a.file_node_ids {
		file := g.a.node(flat.NodeId(raw))
		if g.modules[file.value] == module_name
			&& g.a.children_of(file).any(g.a.node(it).kind == .fn_decl
				&& g.a.node(it).value == 'decode') {
			return true
		}
	}
	return false
}

// is_plain_number reports whether a type is a number or a fixed array of numbers.
fn is_plain_number(text string) bool {
	element := if text.starts_with('[') { text.all_after(']') } else { text }
	return element in ['u8', 'u16', 'u32', 'u64', 'i8', 'i16', 'i32', 'i64', 'int', 'f32', 'f64']
}

// is_computed_field reports whether a selector names its field at compile time, as in
// `x.\$(field.name)`.
fn (g &Generator) is_computed_field(node &flat.Node) bool {
	return node.children_count != 1 || node.value == '' || node.value.contains_any('$(')
}

// scan_shared_writes notes what generic functions and interfaces can write.
fn (g &Generator) scan_shared_writes(id flat.NodeId, mut scan FieldScan) {
	if int(id) < 0 || int(id) >= g.a.nodes.len || scan.all { return }
	node := g.a.node(id)
	if node.kind == .interface_decl {
		for child in g.a.children_of(node) { scan.names[g.a.node(child).value] = true }
		return
	}
	if node.kind == .fn_decl {
		if declared_generics(g.a, node).len > 0 { g.scan_named_writes(id, mut scan) }
		return
	}
	if node.kind in [.file, .comptime_if, .block] {
		for child in g.a.children_of(node) { g.scan_shared_writes(child, mut scan) }
	}
}

fn (g &Generator) scan_named_writes(id flat.NodeId, mut scan FieldScan) {
	if int(id) < 0 || int(id) >= g.a.nodes.len || scan.all { return }
	node := g.a.node(id)
	children := g.a.children_of(node)
	if node.kind in [.assign, .selector_assign, .index_assign, .postfix] || (node.kind == .prefix
		&& node.op == .amp) {
		for child in children {
			target := g.without_parens(child)
			if target.kind != .selector { continue }
			if g.is_computed_field(target) { scan.all = true }
			scan.names[target.value] = true
		}
	}
	if node.is_mut && node.kind == .selector { scan.names[node.value] = true }
	for child in children { g.scan_named_writes(child, mut scan) }
}

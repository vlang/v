module wit

import wasm

// wit_cabi_size_align returns the size and the alignment of a type in the linear memory of
// a 32-bit module, as the Canonical ABI defines them. `scope` is the name of the interface
// or world of `doc` in which the names of the type are looked up.
//
// It fails for invalid documents and for types without a layout: those of interfaces that
// are not in the document, records, tuples and `flags` without members, `flags` with more
// than 32 members, and types of 2 GB or more.
pub fn wit_cabi_size_align(doc WitDoc, scope string, t WitType) !(int, int) {
	r := resolve(doc, true)!
	index := r.ifaces[scope] or {
		world := r.worlds[scope] or {
			return wit_error(t.pos, 'error_unknown_interface', 'unknown interface or world `${scope}`')
		}
		r.world_scopes[world]
	}
	r.check_type(index, t)!
	// Each declaration comes after those that it depends on.
	mut layouts := map[int]wasm.CabiField{}
	for i in r.order {
		layouts[i] = r.decl_layout(r.decls[i], layouts) or { continue }
	}
	layout := r.type_layout(index, t, layouts)!
	return layout.size, layout.align
}

fn no_layout(pos WitPos, what string) IError {
	return wit_error(pos, 'error_no_layout', '${what} has no Canonical ABI layout')
}

// decl_layout returns the layout of a declaration. `layouts` has the layouts of the
// declarations that it depends on, without those that have none.
fn (r Resolver) decl_layout(decl TypeDecl, layouts map[int]wasm.CabiField) !wasm.CabiField {
	if decl.is_use {
		return layouts[r.used_decl(decl)!] or { no_layout(decl.pos, '`${decl.name}`') }
	}
	mut size, mut align := -1, -1
	if rec := decl.item.record {
		fields := r.member_layouts(decl.scope, rec.fields.map(it.typ), layouts)!
		_, size, align = wasm.cabi_record_layout(fields)
	} else if v := decl.item.variant {
		payloads := v.cases.map(it.typ or {
			WitType{
				kind: .absent
			}
		})
		cases := r.member_layouts(decl.scope, payloads, layouts)!
		_, size, align = wasm.cabi_variant_layout(cases.len, cases)
	} else if e := decl.item.enum_ {
		size, align = wasm.cabi_enum_layout(e.cases.len)
	} else if f := decl.item.flags {
		size, align = wasm.cabi_flags_layout(f.flags.len)
	} else if t := decl.item.type_def {
		return r.type_layout(decl.scope, t.typ, layouts)!
	} else {
		size, align = 4, 4 // the handle of a resource
	}
	if size < 0 {
		return no_layout(decl.pos, '`${decl.name}`')
	}
	return wasm.CabiField{decl.name, size, align}
}

// member_layouts returns the layouts of the members of an aggregate. It fails if there
// are none, or if the size of the aggregate could overflow.
fn (r Resolver) member_layouts(scope int, types []WitType, layouts map[int]wasm.CabiField) ![]wasm.CabiField {
	if types.len == 0 {
		return no_layout(WitPos{}, 'an empty type')
	}
	mut members := []wasm.CabiField{cap: types.len}
	mut total := i64(16) // space for the discriminant and the padding at the end
	for t in types {
		member := r.type_layout(scope, t, layouts)!
		total += i64(member.size) + member.align
		if total > max_i32 {
			return no_layout(t.pos, 'a type of 2 GB or more')
		}
		members << member
	}
	return members
}

fn (r Resolver) type_layout(scope int, t WitType, layouts map[int]wasm.CabiField) !wasm.CabiField {
	mut size, mut align := -1, -1
	match t.kind {
		.prim {
			size, align = if t.prim == 'string' {
				wasm.cabi_string_layout()
			} else {
				wasm.cabi_primitive_size_align(t.prim)
			}
		}
		.list {
			if count := t.size {
				item := r.type_layout(scope, t.items[0], layouts)!
				if i64(count) * item.size <= max_i32 {
					size, align = int(count) * item.size, item.align
				}
			} else {
				size, align = wasm.cabi_list_layout()
			}
		}
		.map {
			size, align = wasm.cabi_list_layout() // it is a list of tuples
		}
		.option {
			item := r.member_layouts(scope, t.items, layouts)![0]
			size, align = wasm.cabi_option_layout(item.size, item.align)
		}
		.result {
			mut payloads := t.items.clone()
			for payloads.len < 2 {
				payloads << WitType{
					kind: .absent
				}
			}
			items := r.member_layouts(scope, payloads, layouts)!
			size, align = wasm.cabi_result_layout(items[0].size, items[0].align, items[1].size,
				items[1].align)
		}
		.tuple {
			_, size, align = wasm.cabi_tuple_layout(r.member_layouts(scope, t.items, layouts)!)
		}
		.own, .borrow, .future, .stream {
			size, align = 4, 4 // handles
		}
		.named {
			return layouts[r.lookup(scope, t.name, t.pos)!] or { no_layout(t.pos, '`${t}`') }
		}
		.absent {
			size, align = 0, 1
		}
	}

	if size < 0 {
		return no_layout(t.pos, '`${t}`')
	}
	return wasm.CabiField{'', size, align}
}

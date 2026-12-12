module c

import v.flat
import v.types

// The type declaration block holds these markers in place of the declarations of the
// anonymous members of header-backed C structs. resolve_c_anon_member_markers replaces
// them once the function bodies are known.
const c_anon_typedefs_marker = '/* V3_C_ANON_MEMBER_TYPEDEFS */\n'
const c_anon_bodies_marker = '/* V3_C_ANON_MEMBER_BODIES */\n'
// MSVC has `__typeof__` in C only from Visual Studio 2022 17.9 on.
const c_anon_old_msvc_condition = '#if defined(_MSC_VER) && !defined(__clang__) && _MSC_VER < 1939'
const c_anon_decl_type_id = flat.source_type_id('c_anon')

// CAnonMember is the member of a header-backed C struct whose anonymous C type an
// anonymous V struct or union stands for.
struct CAnonMember {
	// value is a C expression of the member's type, for `__typeof__`, e.g.
	// `(*(ma_device_config*)0).playback` or `(*(*(X*)0).list)` for `list &struct {...}`.
	value string
}

// collect_c_anon_members finds the anonymous structs and unions declared as members of
// header-backed C structs (`struct C.X { m struct { ... } }`), including those nested in
// them and the element types of `[N]struct { ... }` and `&struct { ... }` members. The
// header gives such a member an anonymous type of its own that no V-generated struct is
// compatible with, so copying the member out (`p := x.m`) would not compile. These V types
// name the member's C type instead, which also keeps the header's layout with the members
// that the V declaration leaves out. A C struct that V lays out itself, with no header,
// keeps the generated anonymous structs: its member has their type.
// `names` are the struct declarations of the generated C, from c_struct_decl_names.
fn (mut g FlatGen) collect_c_anon_members(names []string) {
	if g.c_anon_members_ready {
		return
	}
	g.c_anon_members_ready = true
	if g.c_anon_struct_ids.len == 0 {
		return
	}
	mut owners := []u32{}
	mut owner_values := []string{}
	for name in names {
		if !name.starts_with('C.') {
			continue
		}
		owner_id := flat.source_type_id(name)
		fields := g.tc.structs[owner_id] or { continue }
		// Most C structs have no anonymous member; skip_builtin_struct can read a file.
		if fields.any(g.c_anon_member_type(it.typ) != 0) && g.skip_builtin_struct(name) {
			owners << owner_id
			owner_values << '(*(${g.struct_cname(name)}*)0)'
		}
	}
	for i := 0; i < owners.len; i++ {
		owner_id := owners[i]
		fields := g.tc.structs[owner_id] or { continue }
		owner := types.Type(types.Struct{
			name_id: owner_id
		})
		for field in fields {
			member_id := g.c_anon_member_type(field.typ)
			if member_id == 0 || member_id in g.c_anon_members || member_id !in g.tc.structs {
				continue
			}
			mut value := '${owner_values[i]}.${g.field_c_name(owner, field.name)}'
			mut typ := field.typ
			for {
				match typ {
					types.ArrayFixed {
						value += '[0]'
						typ = typ.elem_type
					}
					types.Pointer {
						value = '(*${value})'
						typ = typ.base_type
					}
					else {
						break
					}
				}
			}
			g.c_anon_members[member_id] = CAnonMember{
				value: value
			}
			g.c_anon_member_order << member_id
			owners << member_id
			owner_values << '(${value})'
		}
	}
}

// c_anon_member_type returns the anonymous aggregate declared in a C struct that a member
// of type `typ` holds, directly, in a fixed array or behind pointers, or 0 if there is none.
fn (g &FlatGen) c_anon_member_type(typ types.Type) u32 {
	mut t := typ
	for {
		match t {
			types.ArrayFixed {
				t = t.elem_type
			}
			types.Pointer {
				t = t.base_type
			}
			types.Struct {
				return if t.name_id in g.c_anon_struct_ids { t.name_id } else { 0 }
			}
			else {
				return 0
			}
		}
	}
	return 0
}

// write_c_anon_member_marker writes `marker` when the program has anonymous members of
// header-backed C structs.
fn (mut g FlatGen) write_c_anon_member_marker(marker string) {
	if g.c_anon_members.len > 0 {
		g.sb.write_string(marker)
		g.line_start = true
	}
}

// resolve_c_anon_member_markers declares the anonymous members of header-backed C
// structs at the markers that the type declaration block written to `g.sb` from
// `block_start` on holds. A member is declared as the type of the C member,
// `typedef __typeof__(...) Name;`, only when the generated C names it: in the block
// itself, in the function bodies (`fn_code` and `g.fn_segs`) or in `const_code`. Declaring the others could
// fail, as the header that has their C struct, or the member itself, need not be
// available in this build; in-place accesses (`x.m.field`) do not name them.
fn (mut g FlatGen) resolve_c_anon_member_markers(block_start int, fn_code string, const_code string) {
	if block_start < 0 || block_start >= g.sb.len {
		return
	}
	// A view of the builder; it is read before the builder changes.
	block := unsafe { tos(&u8(g.sb.data) + block_start, g.sb.len - block_start) }
	typedefs_at := block.index(c_anon_typedefs_marker) or { return }
	if !g.c_anon_members_ready {
		// The declaration block came from a parallel task, which collected its own.
		g.collect_c_anon_members(g.c_struct_decl_names())
	}
	mut used := map[u32]bool{}
	for id in g.c_anon_member_order {
		cn := g.struct_cname(flat.source_type_name(id))
		if block.contains(cn) || fn_code.contains(cn) || const_code.contains(cn)
			|| g.fn_segs.any(it.contains(cn)) {
			used[id] = true
		}
	}
	// The members of a used member's type are part of its fallback body.
	for id in g.c_anon_member_order {
		if !used[id] {
			continue
		}
		for field in g.tc.structs[id] or { []types.StructField{} } {
			member_id := g.c_anon_member_type(field.typ)
			if member_id != 0 && member_id in g.c_anon_members {
				used[member_id] = true
			}
		}
	}
	tail := g.sb.cut_to(block_start + typedefs_at)
	g.line_start = true
	if used.len > 0 {
		g.writeln(c_anon_old_msvc_condition)
		for id in g.c_anon_member_order {
			if used[id] {
				cn := g.struct_cname(flat.source_type_name(id))
				tag := if id in g.tc.unions { 'union' } else { 'struct' }
				g.writeln('typedef ${tag} ${cn} ${cn};')
			}
		}
		g.writeln('#else')
		for id in g.c_anon_member_order {
			if used[id] {
				cn := g.struct_cname(flat.source_type_name(id))
				member := g.c_anon_members[id] or { continue }
				g.writeln('typedef __typeof__(${member.value}) ${cn};')
			}
		}
		g.writeln('#endif')
	}
	rest := tail[c_anon_typedefs_marker.len..]
	bodies_at := rest.index(c_anon_bodies_marker) or {
		g.sb.write_string(rest)
		return
	}
	g.sb.write_string(rest[..bodies_at])
	g.line_start = true
	if used.len > 0 {
		g.writeln(c_anon_old_msvc_condition)
		g.emitting_c_anon_bodies = true
		// Nested members come later in the order, and are embedded by value.
		for i := g.c_anon_member_order.len - 1; i >= 0; i-- {
			id := g.c_anon_member_order[i]
			if used[id] {
				g.emit_struct(flat.source_type_name(id))
			}
		}
		g.emitting_c_anon_bodies = false
		g.writeln('#endif')
	}
	g.sb.write_string(rest[bodies_at + c_anon_bodies_marker.len..])
}

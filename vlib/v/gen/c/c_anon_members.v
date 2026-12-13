module c

import v.flat
import v.types

// MSVC has `__typeof__` in C only from Visual Studio 2022 17.9 on.
const c_anon_old_msvc_condition = 'defined(_MSC_VER) && !defined(__clang__) && _MSC_VER < 1939'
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

// c_anon_typeof_macro is the macro that write_c_anon_member_defines defines when the
// member type `cn` is declared as the type of its C member.
fn c_anon_typeof_macro(cn string) string {
	return '${cn}_V3_TYPEOF'
}

// emit_c_anon_member_forward_decls declares the anonymous member types of header-backed C
// structs, after the C structs have their names. A member type that the generated C uses
// is the C member's type; the others keep a V-generated body, as a member that only
// in-place accesses (`x.m.field`) use need not be in the header of this build, nor the
// C struct either.
fn (mut g FlatGen) emit_c_anon_member_forward_decls() {
	for id in g.c_anon_member_order {
		member := g.c_anon_members[id] or { continue }
		cn := g.struct_cname(flat.source_type_name(id))
		tag := if id in g.tc.unions { 'union' } else { 'struct' }
		g.writeln('#ifdef ${c_anon_typeof_macro(cn)}')
		g.writeln('typedef __typeof__(${member.value}) ${cn};')
		g.writeln('#else')
		g.writeln('typedef ${tag} ${cn} ${cn};')
		g.writeln('#endif')
	}
}

// write_c_anon_member_defines defines, ahead of the type declaration block, the macros
// that select the C member's own type for the anonymous member types of header-backed C
// structs that the generated C uses: those `fn_code`, `g.fn_segs` or `const_code` name,
// and those of globals. Copying such a member out, for example, names its type, while an
// in-place access does not. The type declaration block does not count: its declarations
// derived from struct fields, such as fixed-array typedefs, do not make a member used.
fn (mut g FlatGen) write_c_anon_member_defines(fn_code string, const_code string) {
	if g.c_anon_struct_ids.len == 0 {
		return
	}
	if !g.c_anon_members_ready {
		// The declaration block may come from a parallel task, which collected its own.
		g.collect_c_anon_members(g.c_struct_decl_names())
	}
	if g.c_anon_members.len == 0 {
		return
	}
	mut keys := map[string][]u32{}
	for id in g.c_anon_member_order {
		short := flat.source_type_name(flat.source_type_syntax(id).unqualified())
		keys[short] << id
	}
	mut used := map[u32]bool{}
	c_anon_member_uses(fn_code, keys, mut used)
	c_anon_member_uses(const_code, keys, mut used)
	for segment in g.fn_segs {
		c_anon_member_uses(segment, keys, mut used)
	}
	for _, typ in g.global_types {
		g.c_anon_member_type_uses(typ, mut used, 0)
	}
	if used.len == 0 {
		return
	}
	g.writeln('#if !(${c_anon_old_msvc_condition})')
	for id in g.c_anon_member_order {
		if used[id] {
			g.writeln('#define ${c_anon_typeof_macro(g.struct_cname(flat.source_type_name(id)))}')
		}
	}
	g.writeln('#endif')
}

// c_anon_member_uses adds to `used` the member types in `keys`, by their unqualified
// names, that whole C identifiers of `text` name, alone or within a derived name such as
// `Array_fixed_<name>_4`. It makes a single pass over `text`: such names start with
// `AnonStruct_` or `AnonUnion_` and end with `_<n>`, so `..._1` does not match `..._12`.
fn c_anon_member_uses(text string, keys map[string][]u32, mut used map[u32]bool) {
	mut pos := 0
	for pos < text.len {
		start := text.index_after_('Anon', pos)
		if start < 0 {
			return
		}
		mut end := start + 4
		for end < text.len && (text[end].is_alnum() || text[end] == `_`) {
			end++
		}
		pos = start + 4
		// Try the longest name first: each candidate ends a `_<digits>` run.
		mut stop := end
		for stop > start + 4 {
			if text[stop - 1].is_digit() && (stop == end || !text[stop].is_digit()) {
				mut digits := stop - 1
				for digits > start && text[digits - 1].is_digit() {
					digits--
				}
				if text[digits - 1] == `_` {
					// A view of `text`; the lookup does not keep it.
					name := unsafe { tos(text.str + start, stop - start) }
					if ids := keys[name] {
						for id in ids {
							used[id] = true
						}
						break
					}
				}
				stop = digits
			} else {
				stop--
			}
		}
	}
}

// c_anon_member_type_uses adds to `used` the member types in `g.c_anon_members` that a
// value of type `typ` holds.
fn (g &FlatGen) c_anon_member_type_uses(typ types.Type, mut used map[u32]bool, depth int) {
	if depth > 8 {
		return
	}
	match typ {
		types.Struct {
			if typ.name_id in g.c_anon_members {
				used[typ.name_id] = true
			}
		}
		types.Pointer, types.OptionType, types.ResultType, types.Alias {
			g.c_anon_member_type_uses(typ.base_type, mut used, depth + 1)
		}
		types.Array, types.ArrayFixed {
			g.c_anon_member_type_uses(typ.elem_type, mut used, depth + 1)
		}
		types.Map {
			g.c_anon_member_type_uses(typ.value_type, mut used, depth + 1)
		}
		else {}
	}
}

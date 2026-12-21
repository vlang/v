module c

// set_keep_unused_constants preserves constant storage for -no-skip-unused or
// opaque native compiler/linker inputs supplied by the driver.
pub fn (mut g FlatGen) set_keep_unused_constants(enabled bool) {
	g.keep_unused_constants = enabled
}

// prune_unused_const_arrays removes unreferenced, statically initialized scalar
// tables from the generated constant block. Runtime initializers are outside
// that block and remain roots, including their side effects. Separate objects
// and shared libraries retain their constant storage for other translation units.
fn (mut g FlatGen) prune_unused_const_arrays(start int, end int, fn_code string) {
	if g.keep_unused_constants || !g.has_used_fn_filter() || g.cache_split || g.object_file_mode || g.is_shared
		|| g.postinclude_directives.len > 0 || start < 0 || end <= start || end > g.sb.len {
		return
	}
	// Borrow the finished declaration prefix only until compaction. No builder
	// operation below can reallocate it, and no borrowed name survives this call.
	source := unsafe { tos(g.sb.data, g.sb.len) }
	support, definitions := const_array_definitions(source, start, end)
	if support.len == 0 {
		return
	}
	if g.const_arrays_have_opaque_native_refs() {
		return
	}
	mut candidate_names := map[string]bool{}
	for definition in support { candidate_names[definition.name] = true }
	search := const_array_search(candidate_names)
	mut refs := map[string]bool{}
	mut pending := []string{}
	g.keep_attributed_const_arrays(definitions, mut refs, mut pending)
	mut offset := 0
	for definition in support {
		const_array_collect_refs(source, offset, definition.start, definitions, search, mut refs, mut pending)
		offset = definition.end
	}
	const_array_collect_refs(source, offset, source.len, definitions, search, mut refs, mut pending)
	const_array_collect_refs(fn_code, 0, fn_code.len, definitions, search, mut refs, mut pending)
	for segment in g.fn_segs {
		const_array_collect_refs(segment, 0, segment.len, definitions, search, mut refs, mut pending)
	}
	for pending.len > 0 {
		name := pending.pop()
		for index in definitions[name] {
			definition := support[index]
			const_array_collect_refs(source, definition.start, definition.end, definitions, search, mut refs, mut pending)
		}
	}
	// Decide before moving bytes: definitions and map keys borrow this buffer.
	mut keep := []bool{len: support.len}
	for i, definition in support {
		keep[i] = refs[definition.name]
	}
	mut write_pos := 0
	offset = 0
	for i, definition in support {
		if keep[i] {
			continue
		}
		count := definition.start - offset
		if count > 0 {
			// Removed ranges only move later bytes toward the start of the buffer.
			unsafe { vmemmove(&u8(g.sb.data) + write_pos, &u8(g.sb.data) + offset, count) }
			write_pos += count
		}
		offset = definition.end
	}
	if offset == 0 {
		return
	}
	remaining := source.len - offset
	unsafe { vmemmove(&u8(g.sb.data) + write_pos, &u8(g.sb.data) + offset, remaining) }
	g.sb.go_back_to(write_pos + remaining)
}

// Native code can reference any module's externally visible constant storage.
// Only the compiler's own vlib directives have a known boundary here. User C
// directives and command-line flags remain opaque, so retain all arrays rather
// than trying to infer their references from native source or header contents.
fn (g &FlatGen) const_arrays_have_opaque_native_refs() bool {
	if g.initial_c_flags.len > 0 {
		return true
	}
	if isnil(g.a) {
		return false
	}
	mut source_file := ''
	for index in g.top_level_nodes() {
		node := g.a.nodes[index]
		if node.kind == .file {
			source_file = node.value
		} else if node.kind == .directive && !node.value.starts_with('@attributes:')
			&& node.value != 'string_interp_format' && !g.c_source_file_is_in_vlib(source_file) {
			// Attribute metadata and interpolation formats are not C directives.
			return true
		}
	}
	return false
}

fn (g &FlatGen) keep_attributed_const_arrays(definitions map[string][]int, mut refs map[string]bool, mut pending []string) {
	if g.decl_attrs.len == 0 || isnil(g.a) {
		return
	}
	mut values := map[int]bool{}
	for id, attrs in g.decl_attrs {
		if attrs.len == 0 || id < 0 || id >= g.a.nodes.len {
			continue
		}
		decl := g.a.nodes[id]
		if decl.kind != .const_decl {
			continue
		}
		for i in 0 .. decl.children_count {
			field := g.a.child_node(&decl, i)
			if field.children_count > 0 {
				values[int(g.a.child(field, 0))] = true
			}
		}
	}
	for name, value in g.const_vals {
		if values[int(value)] {
			cname := g.const_ident_c_name(name)
			if cname in definitions && !refs[cname] {
				refs[cname] = true
				pending << cname
			}
		}
	}
}

// Only the scalar array spelling emitted by emit_const qualifies. Pointer,
// aggregate, alias, external, and runtime-initialized storage is left intact.
@[direct_array_access]
fn const_array_definitions(source string, start int, end int) ([]CacheSupportDefinition, map[string][]int) {
	mut support := []CacheSupportDefinition{}
	mut definitions := map[string][]int{}
	mut pos := start
	for pos < end {
		line_start := pos
		for pos < end && source[pos] != `\n` { pos++ }
		line_end := pos
		if pos < end { pos++ }
		line := unsafe { source.substr_unsafe(line_start, line_end) }
		if !line.starts_with('const ') || !line.ends_with('};') {
			continue
		}
		mut type_end := 6
		for type_end < line.len && line[type_end] != ` ` { type_end++ }
		if type_end >= line.len || line[6..type_end] !in ['bool', 'char', 'i8', 'i16', 'i32', 'i64',
			'u8', 'u16', 'u32', 'u64', 'int', 'float', 'double', '__v_int', '__v_uint', 'size_t',
			'ptrdiff_t'] {
			continue
		}
		name_start := type_end + 1
		mut name_end := name_start
		for name_end < line.len && c_identifier_continue(line[name_end]) { name_end++ }
		if name_end == name_start || name_end >= line.len || line[name_end] != `[` {
			continue
		}
		mut array_end := name_end + 1
		for array_end < line.len && line[array_end].is_digit() { array_end++ }
		if array_end == name_end + 1 || !line[array_end..].starts_with('] = {') {
			continue
		}
		name := unsafe { line.substr_unsafe(name_start, name_end) }
		definitions[name] << support.len
		support << CacheSupportDefinition{ name: name, start: line_start, end: pos }
	}
	return support, definitions
}

struct ConstArraySearch {
	name_bits []u64
	width     int
	shifts    []u8
	starts    []bool
}

// Use a common prefix length for all candidates. A byte pair at the end of
// the window can only align with the same pair in a prefix. The rightmost
// occurrence gives the shortest safe shift. Hash collisions only shorten it.
fn const_array_search(names map[string]bool) ConstArraySearch {
	mut width := 32
	for name, _ in names {
		if name.len < width {
			width = name.len
		}
	}
	bits := cgen_name_len_bits(names)
	if width < 3 {
		return ConstArraySearch{ name_bits: bits }
	}
	mut shifts := []u8{len: 4096, init: u8(width - 1)}
	mut starts := []bool{len: 4096}
	for name, _ in names {
		starts[const_array_pair(name[0], name[1])] = true
		for i in 1 .. width {
			key := const_array_pair(name[i - 1], name[i])
			distance := u8(width - 1 - i)
			if distance < shifts[key] {
				shifts[key] = distance
			}
		}
	}
	return ConstArraySearch{ name_bits: bits, width: width, shifts: shifts, starts: starts }
}

@[inline]
fn const_array_pair(a u8, b u8) int {
	return (int(a & 63) << 6) | int(b & 63)
}

// Unlike declaration-only cache pruning, preserve references in literal text as
// well. Inline assembly can name storage inside its C string, and keeping an
// occasional table mentioned by a message is preferable to dropping that use.
@[direct_array_access]
fn const_array_collect_refs(source string, start int, end int, definitions map[string][]int, search &ConstArraySearch, mut refs map[string]bool, mut pending []string) {
	width := search.width
	limit := end - width
	mut pos := start
	for pos < end {
		if width > 0 {
			// Walk the shift table until a possible suffix matches. The window
			// fits in [start,end), and the two masked bytes index 4096 slots.
			for pos <= limit {
				last := pos + width - 1
				key := unsafe { (int(source.str[last - 1] & 63) << 6) | int(source.str[last] & 63) }
				shift := search.shifts[key]
				if shift == 0 {
					break
				}
				pos += int(shift)
			}
			if pos > limit {
				break
			}
			if !search.starts[const_array_pair(source[pos], source[pos + 1])] {
				pos++
				continue
			}
		}
		if !c_identifier_start(source[pos]) {
			pos++
			continue
		}
		// A shift may land inside an identifier. A run of digits only
		// belongs to an identifier if it follows an identifier start.
		mut previous := pos
		for previous > start && source[previous - 1].is_digit() {
			previous--
		}
		if previous > start && c_identifier_start(source[previous - 1]) {
			pos++
			continue
		}
		word_start := pos
		pos++
		for pos < end {
			d := source[pos]
			if (d >= `a` && d <= `z`) || (d >= `A` && d <= `Z`) || d == `_` || (d >= `0` && d <= `9`) {
				pos++
			} else {
				break
			}
		}
		name := unsafe { source.substr_unsafe(word_start, pos) }
		if cgen_name_may_be_in(search.name_bits, name) && name in definitions && !refs[name] {
			refs[name] = true
			pending << name
		}
	}
}

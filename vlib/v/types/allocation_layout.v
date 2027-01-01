module types

import v.flat

@[flag]
pub enum AllocationLayout {
	aligned
	scanned
}

// requires_aligned_allocation reports whether a value needs over-aligned storage.
pub fn (tc &TypeChecker) requires_aligned_allocation(typ &Type) bool {
	return tc.allocation_layout(typ).has(.aligned)
}

// allocation_layout describes alignment and scanning requirements of a canonical value.
pub fn (tc &TypeChecker) allocation_layout(typ &Type) AllocationLayout {
	match typ {
		Primitive, Char, Rune, ISize, USize, Enum {
			// Zero is the valid empty layout flag set.
			return unsafe { AllocationLayout(0) }
		}
		Alias, ArrayFixed, OptionType, ResultType, Struct, SumType, MultiReturn {}
		else { return .scanned }
	}
	id, canonical := tc.intern_type(typ)
	mut cache := tc.type_cache
	if !isnil(cache) {
		if cached := cache.allocation_layouts[id] {
			return cached
		}
	}
	mut seen := map[u32]bool{}
	layout := tc.value_allocation_layout(canonical, mut seen)
	if !isnil(cache) {
		cache.allocation_layouts[id] = layout
	}
	return layout
}

fn (tc &TypeChecker) value_allocation_layout(typ &Type,
	mut seen map[u32]bool) AllocationLayout {
	// Zero is the valid empty layout flag set.
	mut layout := unsafe { AllocationLayout(0) }
	name_id := match typ {
		Primitive, Char, Rune, ISize, USize, Enum { return layout }
		Alias, OptionType { return tc.value_allocation_layout(typ.base_type, mut seen) }
		ResultType {
			return tc.value_allocation_layout(typ.base_type, mut seen) | .scanned
		}
		ArrayFixed { return tc.value_allocation_layout(typ.elem_type, mut seen) }
		MultiReturn {
			for i in 0 .. typ.types.len {
				layout |= tc.value_allocation_layout(&typ.types[i], mut seen)
			}
			return layout
		}
		Struct, SumType { typ.source_type_id() }
		else { return .scanned }
	}
	if seen[name_id] {
		return .scanned
	}
	seen[name_id] = true
	defer { seen.delete(name_id) }
	if typ is Struct {
		return tc.struct_allocation_layout(name_id, mut seen)
	}
	base := tc.sum_base_name(name_id)
	variants := tc.sum_types.type_ids(base) or { return .scanned }
	for raw in variants {
		variant := tc.concrete_sum_variant_name(name_id, raw)
		parsed := tc.parse_canonical_type_cached(variant)
		layout |= tc.value_allocation_layout(parsed, mut seen)
	}
	return layout
}

fn (tc &TypeChecker) struct_allocation_layout(name_id u32,
	mut seen map[u32]bool) AllocationLayout {
	if flat.source_type_query(name_id).has(.c_prefix) {
		return .aligned | .scanned
	}
	syntax := flat.source_type_syntax(name_id)
	key := if syntax.application_valid() {
		syntax.application_base()
	} else {
		name_id
	}
	// Zero is the valid empty layout flag set.
	mut layout := unsafe { AllocationLayout(0) }
	if index := tc.first_type_declaration_ids[key] {
		if tc.declaration_has_attribute(flat.NodeId(index), 'aligned') {
			layout |= .aligned
		}
	}
	if key !in tc.structs {
		return layout | .scanned
	}
	for field in tc.struct_fields_for_type(name_id) {
		if tc.struct_field_is_shared(name_id, field.name) {
			layout |= .scanned
			continue
		}
		layout |= tc.value_allocation_layout(field.typ, mut seen)
	}
	return layout
}

// upper_word_bound returns a conservative upper bound, in pointer-sized words,
// for the storage of typ on a target with pointer_bits bits. Each field is
// rounded up to a whole word, so the sum overestimates actual offsets: a result
// below 64 words proves every pointer offset is representable in the u64 map.
// Unknown or unbounded layouts return 128 to force conservative scanning.
pub fn (tc &TypeChecker) upper_word_bound(typ &Type, pointer_bits int, mut seen map[u32]bool) int {
	// On a non-64-bit target a u64 or f64 field spans several pointer words
	// and alignment padding can push later fields even further, so the word
	// count cannot be bounded cheaply. Conservative scanning is always safe.
	if pointer_bits != 64 {
		return 128
	}
	clean := unalias_type(typ)
	match clean {
		Pointer {
			return 1
		}
		String {
			// A V string is 24 bytes (pointer, length, capacity): three
			// pointer-sized words on a 64-bit target.
			return 3
		}
		Primitive {
			// size is in bits; size 0 is the platform int. Round up to words.
			if clean.size == 0 {
				return 1
			}
			return (int(clean.size) + 63) / 64
		}
		Char, Rune, ISize, USize, Enum {
			return 1
		}
		ArrayFixed {
			elem_w := tc.upper_word_bound(clean.elem_type, pointer_bits, mut seen)
			if elem_w < 0 || clean.len < 0 {
				return 128
			}
			total := elem_w * clean.len
			return if total > 128 { 128 } else { total }
		}
		Struct {
			sid := clean.source_type_id()
			if sid in seen {
				return 128
			}
			seen[sid] = true
			fields := tc.structs[sid] or {
				tc.structs[flat.source_type_syntax(sid).unqualified()] or { []StructField{} }
			}
			mut total := 0
			for f in fields {
				w := tc.upper_word_bound(f.typ, pointer_bits, mut seen)
				if w < 0 || total + w > 128 {
					seen.delete(sid)
					return 128
				}
				total += w
			}
			seen.delete(sid)
			return total
		}
		Alias {
			return tc.upper_word_bound(clean.base_type, pointer_bits, mut seen)
		}
		OptionType, ResultType {
			return 128
		}
		else {
			// Dynamic arrays, maps, interfaces, sums, channels and anything
			// unrecognized: bound by the header alone when used for offset
			// tracking, but such fields already force conservative scanning
			// as non-direct references. Return a small header bound.
			return 4
		}
	}
}

// cached_upper_word_bound caches upper_word_bound for nominal structs so the
// vgc pointer-map pass does not walk the same type graph for every field.
pub fn (tc &TypeChecker) cached_upper_word_bound(typ &Type, pointer_bits int) int {
	clean := unalias_type(typ)
	if clean is Struct {
		sid := clean.source_type_id()
		mut cache := tc.type_cache
		if !isnil(cache) {
			if bound := cache.upper_word_bounds[sid] {
				return bound
			}
		}
		mut seen := map[u32]bool{}
		bound := tc.upper_word_bound(clean, pointer_bits, mut seen)
		if !isnil(cache) {
			cache.upper_word_bounds[sid] = bound
		}
		return bound
	}
	return tc.upper_word_bound(clean, pointer_bits, mut map[u32]bool{})
}

@[has_globals]
module flat

import strings

// SourceTypeComposition describes a spelling constructor over source spelling IDs.
// These are formatting operations, independent of semantic type resolution.
pub enum SourceTypeComposition {
	pointer
	array
	option
	result
	channel
	mutable_channel
	map
	fixed_array
	fixed_array_suffix
	fixed_array_size
	fixed_array_size_suffix
	function_type
	void_function_type
	multi_return
	mutable_parameter
	variadic_parameter
	shared_type
	atomic_type
	generic
	qualified
	thread
	function_type_spaced
	void_function_type_spaced
	named_parameter
	concat
	inferred_expression
	fastc_thread_handle
	fastc_composite_part
	legacy_mut_chars
	last_double_underscore_prefix
	last_double_underscore_suffix
	doubleunderscore_dotted
	ptr_name_base
	main_removed
}

struct SourceTypeCompositionEntry {
	hash u64
	next &SourceTypeCompositionEntry = unsafe { nil }
	len  int
	kind SourceTypeComposition
	id   u32
}

// Numeric tuple keys immediately follow the process-owned immutable header.
@[inline]
fn (entry &SourceTypeCompositionEntry) parts() &u32 {
	return unsafe { &u32(&u8(entry) + sizeof(SourceTypeCompositionEntry)) }
}

// Large programs intern hundreds of thousands of composite spellings; keep the
// chains short. The table is zero-initialized process storage.
const source_type_composition_slots = 65536

__global g_source_type_compositions [source_type_composition_slots]voidptr

// source_type_composition reuses a spelling built from an exact numeric tuple.
// Unary constructors take one part; maps take key/value; fixed arrays take the
// exact length spelling and element; fixed_array_size variants take the low and
// high words of a signed 64-bit length, then the element spelling. Functions take parameter spellings followed
// by the result; void_function_type takes only parameters. Multiple returns take
// their component spellings. Generics take a base followed by arguments;
// qualified spellings take a module and name. Shared and atomic are unary.
// Concatenation accepts any number of parts, including an empty tuple.
// inferred_expression takes raw expression-node bits instead of a spelling ID.
// fastc_thread_handle encodes one source spelling into its FastC thread handle name.
// fastc_composite_part applies FastC component escaping only when that spelling is requested.
// legacy_mut_chars removes leading raw bytes from the character set `m`, `u`, `t`, and ASCII space.
// last_double_underscore_prefix and last_double_underscore_suffix query the final raw delimiter.
// doubleunderscore_dotted replaces every raw double underscore with a dot.
// ptr_name_base removes a leading ptr only when at least one raw byte follows it.
// main_removed removes every raw main. occurrence without token or whitespace normalization.
// Entries own only IDs, so borrowed type descriptors and worker arenas can change
// or expire without invalidating a cached spelling.
@[direct_array_access; inline]
pub fn source_type_composition(kind SourceTypeComposition, parts []u32) u32 {
	mut hash := u64(kind) + u64(14_695_981_039_346_656_037)
	// An index loop keeps the direct access: a value iteration checks each bound.
	for index in 0 .. parts.len {
		hash = (hash ^ u64(parts[index])) * u64(1_099_511_628_211)
	}
	hash ^= hash >> 32
	slot := int(hash & u64(source_type_composition_slots - 1))
	cached := source_type_composition_find(slot, kind, parts, hash)
	if !isnil(cached) {
		return cached.id
	}
	return source_type_composition_miss(slot, kind, parts, hash)
}

// source_type_composition_one looks up a unary spelling without allocating a tuple.
@[inline]
pub fn source_type_composition_one(kind SourceTypeComposition, part u32) u32 {
	parts := [part]!
	// The lookup consumes this stack view synchronously and copies keys on a miss.
	return source_type_composition(kind, unsafe {
		array{ data: &parts[0], len: parts.len, cap: parts.len, element_size: sizeof(u32), flags: .nogrow | .nofree }
	})
}

// source_type_composition_two looks up a binary spelling without allocating a tuple.
@[inline]
pub fn source_type_composition_two(kind SourceTypeComposition, first u32, second u32) u32 {
	parts := [first, second]!
	// The lookup consumes this stack view synchronously and copies keys on a miss.
	return source_type_composition(kind, unsafe {
		array{ data: &parts[0], len: parts.len, cap: parts.len, element_size: sizeof(u32), flags: .nogrow | .nofree }
	})
}

// source_type_fixed_array reuses prefix or method-receiver suffix spellings.
// Numeric lengths stay numeric on hits, including targets where int is 64 bits.
pub fn source_type_fixed_array(length int, expression string, element u32, suffix bool) u32 {
	if expression.len > 0 {
		kind := if suffix {
			SourceTypeComposition.fixed_array_suffix
		} else {
			SourceTypeComposition.fixed_array
		}
		return source_type_composition_two(kind, source_type_id(expression), element)
	}
	bits := u64(i64(length))
	parts := [u32(bits), u32(bits >> 32), element]!
	kind := if suffix {
		SourceTypeComposition.fixed_array_size_suffix
	} else {
		SourceTypeComposition.fixed_array_size
	}
	// The cache copies this stack tuple only on a miss.
	return source_type_composition(kind, unsafe {
		array{ data: &parts[0], len: parts.len, cap: parts.len, element_size: sizeof(u32), flags: .nogrow | .nofree }
	})
}

@[direct_array_access; inline]
fn source_type_composition_head(slot int) &SourceTypeCompositionEntry {
	$if x32 {
		return unsafe { &SourceTypeCompositionEntry(voidptr(C.atomic_load_u32(voidptr(&g_source_type_compositions[slot])))) }
	} $else {
		return unsafe { &SourceTypeCompositionEntry(voidptr(C.atomic_load_u64(voidptr(&g_source_type_compositions[slot])))) }
	}
}

@[direct_array_access; inline; unsafe]
fn source_type_composition_find(slot int, kind SourceTypeComposition, parts []u32, hash u64) &SourceTypeCompositionEntry {
	mut entry := source_type_composition_head(slot)
	for !isnil(entry) {
		if entry.hash == hash && entry.kind == kind && entry.len == parts.len {
			mut equal := true
			for index in 0 .. parts.len {
				if unsafe { entry.parts()[index] } != parts[index] {
					equal = false
					break
				}
			}
			if equal {
				return entry
			}
		}
		entry = entry.next
	}
	return unsafe { nil }
}

fn source_type_composition_miss(slot int, kind SourceTypeComposition, parts []u32, hash u64) u32 {
	// Short formatting-only spellings need no temporary arena. The interner
	// copies their bytes before the stack buffer expires.
	id := source_type_composition_small_id(kind, parts) or {
		source_type_composition_scoped_id(kind, parts)
	}
	// Another writer may have published the tuple while its spelling was built.
	published := source_type_composition_find(slot, kind, parts, hash)
	if !isnil(published) {
		return published.id
	}
	max_parts := (u64(0x7fffffff) - u64(sizeof(SourceTypeCompositionEntry))) / u64(sizeof(u32))
	if u64(parts.len) > max_parts {
		panic('could not allocate composite source type parts')
	}
	payload_bytes := u64(sizeof(SourceTypeCompositionEntry)) + u64(parts.len) * u64(sizeof(u32))
	mut entry := unsafe { &SourceTypeCompositionEntry(node_payload_alloc_zeroed(uint(payload_bytes))) }
	if isnil(entry) {
		panic('could not allocate a composite source type')
	}
	if parts.len > 0 {
		unsafe { vmemcpy(entry.parts(), parts.data, parts.len * int(sizeof(u32))) }
	}
	// Process-owned immutable entries are visible only after the release store.
	// Push the entry with a compare-and-swap of the chain head, without a lock.
	// A writer that loses the swap rechecks the new chain, so a tuple is
	// normally published once; the ID is the interned rendering, so two equal
	// entries pushed at the same instant still answer alike.
	for {
		head := source_type_composition_head(slot)
		raced := source_type_composition_find(slot, kind, parts, hash)
		if !isnil(raced) {
			unsafe { node_payload_free(entry) }
			return raced.id
		}
		unsafe {
			*entry = SourceTypeCompositionEntry{
				kind: kind
				hash: hash
				len:  parts.len
				id:   id
				next: head
			}
		}
		$if x32 {
			mut expected := u32(voidptr(head))
			if C.atomic_compare_exchange_strong_u32(voidptr(&g_source_type_compositions[slot]),
				&expected, u32(voidptr(entry))) {
				return id
			}
		} $else {
			mut expected := u64(voidptr(head))
			if C.atomic_compare_exchange_strong_u64(voidptr(&g_source_type_compositions[slot]),
				&expected, u64(voidptr(entry))) {
				return id
			}
		}
	}
	return id
}

// Common renderings are five borrowed pieces, shared by short and long paths.
fn source_type_composition_pieces(kind SourceTypeComposition, parts []u32) ?[5]string {
	match kind {
		.qualified {
			return ['', source_type_name(parts[0]), '.', source_type_name(parts[1]), '']!
		}
		.named_parameter {
			return ['', source_type_name(parts[0]), ' ', source_type_name(parts[1]), '']!
		}
		.map {
			return ['map[', source_type_name(parts[0]), ']', source_type_name(parts[1]), '']!
		}
		.fixed_array {
			return ['[', source_type_name(parts[0]), ']', source_type_name(parts[1]), '']!
		}
		.fixed_array_suffix {
			return ['', source_type_name(parts[1]), '[', source_type_name(parts[0]), ']']!
		}
		else {}
	}
	prefix := match kind {
		.pointer { '&' }
		.array { '[]' }
		.option { '?' }
		.result { '!' }
		.channel { 'chan ' }
		.mutable_channel { 'chan mut ' }
		.mutable_parameter { 'mut ' }
		.variadic_parameter { '...' }
		.shared_type { 'shared ' }
		.atomic_type { 'atomic ' }
		.thread { 'thread ' }
		else { return none }
	}
	return [prefix, source_type_name(parts[0]), '', '', '']!
}

@[direct_array_access]
fn source_type_composition_small_id(kind SourceTypeComposition, parts []u32) ?u32 {
	pieces := source_type_composition_pieces(kind, parts) or { return none }
	mut len := 0
	for piece in pieces {
		// Reserve the final byte for NUL and bound every addition before copying.
		if piece.len > 255 - len { return none }
		len += piece.len
	}
	mut buffer := [256]u8{}
	mut offset := 0
	for piece in pieces {
		if piece.len > 0 {
			unsafe { vmemcpy(&buffer[offset], piece.str, piece.len) }
			offset += piece.len
		}
	}
	return source_type_id(unsafe { tos(&buffer[0], len) })
}

@[unsafe]
fn source_type_composition_scoped_id(kind SourceTypeComposition, parts []u32) u32 {
	// Temporary render buffers and numeric arrays have been copied before return.
	mut scratch_scope := voidptr(unsafe { nil })
	$if prealloc {
		scratch_scope = unsafe { prealloc_scope_begin() }
	}
	defer {
		$if prealloc {
			unsafe { prealloc_scope_end(scratch_scope) }
		}
	}

	// Rendering interns a spelling and must finish before taking its writer lock.
	return source_type_id(source_type_composition_text(kind, parts))
}

fn source_type_composition_text(kind SourceTypeComposition, parts []u32) string {
	if pieces := source_type_composition_pieces(kind, parts) {
		return '${pieces[0]}${pieces[1]}${pieces[2]}${pieces[3]}${pieces[4]}'
	}
	match kind {
		.inferred_expression { return 'typeof(__expr_${int(parts[0])})' }
		.legacy_mut_chars { return source_type_name(parts[0]).trim_left('mut ') }
		.last_double_underscore_prefix { return source_type_name(parts[0]).all_before_last('__') }
		.last_double_underscore_suffix { return source_type_name(parts[0]).all_after_last('__') }
		.doubleunderscore_dotted { return source_type_name(parts[0]).replace('__', '.') }
		.ptr_name_base {
			text := source_type_name(parts[0])
			return if text.starts_with('ptr') && text.len > 3 { text[3..] } else { '' }
		}
		.main_removed { return source_type_name(parts[0]).replace('main.', '') }
		.fastc_composite_part {
			text := source_type_name(parts[0])
			return if text.contains(' ') || text.contains('*') || text.contains('.') {
				text.replace(' ', '_').replace('*', '_ptr').replace('.', '__')
			} else {
				text
			}
		}
		.fastc_thread_handle {
			value_type := source_type_name(parts[0])
			if value_type in ['', 'void'] { return '__vf_thread_void' }
			hex_digits := '0123456789abcdef'
			mut text := strings.new_builder(value_type.len + 16)
			text.write_string('__vf_thread_k')
			for value in value_type {
				if (value >= `a` && value <= `z`) || (value >= `A` && value <= `Z`)
					|| (value >= `0` && value <= `9`) {
					text.write_u8(value)
				} else {
					text.write_u8(`_`)
					text.write_u8(hex_digits[value >> 4])
					text.write_u8(hex_digits[value & 0x0f])
				}
			}
			return text.str()
		}
		.concat {
			mut text := strings.new_builder(32 + parts.len * 8)
			for part in parts {
				text.write_string(source_type_name(part))
			}
			return text.str()
		}
		.generic {
			mut text := strings.new_builder(32 + parts.len * 8)
			text.write_string(source_type_name(parts[0]))
			text.write_u8(`[`)
			for index in 1 .. parts.len {
				if index > 1 { text.write_string(', ') }
				text.write_string(source_type_name(parts[index]))
			}
			text.write_u8(`]`)
			return text.str()
		}
		.fixed_array_size {
			return '[${i64(u64(parts[0]) | (u64(parts[1]) << 32))}]${source_type_name(parts[2])}'
		}
		.fixed_array_size_suffix {
			return '${source_type_name(parts[2])}[${i64(u64(parts[0]) | (u64(parts[1]) << 32))}]'
		}
		.function_type, .void_function_type, .function_type_spaced, .void_function_type_spaced,
		.multi_return {
			mut text := strings.new_builder(32 + parts.len * 8)
			has_result := kind == .function_type || kind == .function_type_spaced
			is_function := kind != .multi_return
			text.write_string(if kind == .function_type_spaced || kind == .void_function_type_spaced {
				'fn ('
			} else if is_function {
				'fn('
			} else {
				'('
			})
			count := parts.len - if has_result { 1 } else { 0 }
			for index in 0 .. count {
				if index > 0 { text.write_string(', ') }
				text.write_string(source_type_name(parts[index]))
			}
			text.write_u8(`)`)
			if has_result {
				text.write_u8(` `)
				text.write_string(source_type_name(parts[count]))
			}
			return text.str()
		}
		else { panic('unhandled source type composition') }
	}
}

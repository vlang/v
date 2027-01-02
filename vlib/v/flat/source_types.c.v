@[has_globals]
module flat

import hash

// Source spellings have process-wide identities, like declaration payloads.
// Immutable chunks let nodes carry their IDs across worker and arena boundaries.
// Hash slots publish immutable entries; only insertion takes the writer lock.
const source_type_chunk_bits = 10
const source_type_chunk_size = 1 << source_type_chunk_bits
const source_type_chunk_count = 16384
const source_type_read_cache_size = 4096

// Builtin spellings are interned once; hot paths carry their numeric identities.
pub const source_type_meta = source_type_id('type')
pub const source_type_void = source_type_id('void')
pub const source_type_unknown = source_type_id('unknown')
pub const source_type_generic = source_type_id('generic')
pub const source_type_nil = source_type_id('nil')
pub const source_type_none = source_type_id('none')
pub const source_type_string = source_type_id('string')
pub const source_type_char = source_type_id('char')
pub const source_type_rune = source_type_id('rune')
pub const source_type_isize = source_type_id('isize')
pub const source_type_usize = source_type_id('usize')
pub const source_type_uint = source_type_id('uint')
pub const source_type_voidptr = source_type_id('voidptr')
pub const source_type_byteptr = source_type_id('byteptr')
pub const source_type_charptr = source_type_id('charptr')
pub const source_type_bool = source_type_id('bool')
pub const source_type_int = source_type_id('int')
pub const source_type_i8 = source_type_id('i8')
pub const source_type_i16 = source_type_id('i16')
pub const source_type_i32 = source_type_id('i32')
pub const source_type_i64 = source_type_id('i64')
pub const source_type_u8 = source_type_id('u8')
pub const source_type_u16 = source_type_id('u16')
pub const source_type_u32 = source_type_id('u32')
pub const source_type_u64 = source_type_id('u64')
pub const source_type_f32 = source_type_id('f32')
pub const source_type_f64 = source_type_id('f64')

struct SourceTypeEntry {
	bytes &u8
	len   int
	hash  u32
	shape SourceTypeShape
	id    u32
	query SourceTypeQuery
}

// The bytes are process-owned; the borrowed string needs no stored ownership flag.
@[inline]
fn (entry &SourceTypeEntry) text() string {
	return unsafe { string{ str: entry.bytes, len: entry.len } }
}

// SourceTypeShape records spelling syntax once when a type is interned.
@[flag]
pub enum SourceTypeShape {
	dotted
	bracketed
	wrapped
	typeof_name
	typeof_expr
	builtin_alias
	optional
	pointer
	shared_type
	variadic
	padded
	array_type
	map_type
	leading_bracket
	option_type
	result_type
	mutable_type
	atomic_type
	channel_type
	thread_type
	function_compact
	function_spaced
	pointer_array
	pointer_map
	pointer_option
	pointer_chain
	bare_generic
	anonymous_struct
	generic_c_name
	context_independent
	unusable_decl
	shared_parameter_candidate
}

fn source_type_spelling_shape(text string) SourceTypeShape {
	mut shape := unsafe { SourceTypeShape(0) } // The empty set has no syntax flags.
	if text.contains('.') { shape.set(.dotted) }
	if text.contains('[') { shape.set(.bracketed) }
	if text.starts_with('&') || text.starts_with('?') || text.starts_with('!') {
		shape.set(.wrapped)
	}
	if text.starts_with('?') || text.starts_with('!') { shape.set(.optional) }
	if text.starts_with('&') { shape.set(.pointer) }
	if text.starts_with('shared ') { shape.set(.shared_type) }
	if text.starts_with('...') { shape.set(.variadic) }
	if text.starts_with('[]') { shape.set(.array_type) }
	if text.starts_with('map[') { shape.set(.map_type) }
	// A packed type carries its own layout. Ordinary [N]T decomposition
	// would include the storage attribute in the element name.
	if text.starts_with('[') && packed_element(text) == '' { shape.set(.leading_bracket) }
	if text.starts_with('?') { shape.set(.option_type) }
	if text.starts_with('!') { shape.set(.result_type) }
	if text.starts_with('mut ') { shape.set(.mutable_type) }
	if text.starts_with('atomic ') { shape.set(.atomic_type) }
	if text.starts_with('chan ') { shape.set(.channel_type) }
	if text.starts_with('thread ') { shape.set(.thread_type) }
	if text.starts_with('fn(') { shape.set(.function_compact) }
	if text.starts_with('fn (') { shape.set(.function_spaced) }
	if text.len > 0 && text[0] in [`s`, ` `, `\t`, `\n`, `\r`] {
		shape.set(.shared_parameter_candidate)
	}
	if text.starts_with('&[]') { shape.set(.pointer_array) }
	if text.starts_with('&map[') { shape.set(.pointer_map) }
	if text.starts_with('&?') { shape.set(.pointer_option) }
	if text.starts_with('&&') { shape.set(.pointer_chain) }
	if text.len > 0 && (source_type_space(text[0]) || source_type_space(text[text.len - 1])) {
		shape.set(.padded)
	}
	if text.contains('typeof') { shape.set(.typeof_name) }
	if text.len >= 8 && text.contains('typeof(') { shape.set(.typeof_expr) }
	if text in ['bool', 'string', 'void', 'int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32',
		'u64', 'f32', 'f64', 'rune', 'uint', 'isize', 'usize', 'voidptr', 'byteptr', 'charptr']
		|| is_custom_integer_name(text) || packed_element(text) != '' {
		shape.set(.builtin_alias)
	}
	if text == 'struct' || text.ends_with('.struct') { shape.set(.anonymous_struct) }
	if text.contains('_T_') { shape.set(.generic_c_name) }
	if source_type_spelling_context_independent(text) { shape.set(.context_independent) }
	if source_type_spelling_unusable_decl(text, shape) { shape.set(.unusable_decl) }
	mut start := 0
	mut end := text.len
	for start < end && source_type_space(text[start]) { start++ }
	for end > start && source_type_space(text[end - 1]) { end-- }
	if end - start == 1 && text[start] >= `A` && text[start] <= `Z` && text[start] != `C` {
		shape.set(.bare_generic)
	}
	return shape
}

// source_type_bytes is the set of the bytes of `text`, folded to 64 bits.
fn source_type_bytes(text string) u64 {
	mut seen := u64(0)
	for c in text {
		seen |= u64(1) << (c & 63)
	}
	return seen
}

// The byte sets of the fragments source_type_spelling_flags looks for in a
// plain name. A set that is still zero always allows the search.
const source_type_bytes_typeof = source_type_bytes('typeof')
const source_type_bytes_t = source_type_bytes('_T_')
const source_type_bytes_generic = source_type_bytes('generic')
const source_type_bytes_unknown = source_type_bytes('unknown')
const source_type_bytes_arc = source_type_bytes('Arc_')

// Classify plain raw names together: these have no wrappers, padding, or
// delimiters. All other spellings retain the complete legacy classifiers.
@[direct_array_access]
fn source_type_spelling_flags(text string) (SourceTypeShape, SourceTypeQuery) {
	mut shape := unsafe { SourceTypeShape(0) }
	mut query := unsafe { SourceTypeQuery(0) }
	if text.len == 0 {
		shape = source_type_spelling_shape(text)
		return shape, source_type_spelling_query(text, shape)
	}
	// The bytes of the name, folded to 64 bits: a fragment that has a byte the
	// name lacks is not in it, which spares the search for most names.
	mut seen := u64(0)
	for i, c in text {
		seen |= u64(1) << (c & 63)
		if c == `.` {
			shape.set(.dotted)
		} else if !source_type_query_ident(c) {
			shape = source_type_spelling_shape(text)
			return shape, source_type_spelling_query(text, shape)
		}
		if c >= `A` && c <= `Z`
			&& (i == 0 || !source_type_query_ident(text[i - 1]))
			&& (i + 1 == text.len || !source_type_query_ident(text[i + 1])) {
			query.set(.generic_token)
		}
	}
	query.set(.complete)
	builtin := match text.len {
		2 { text in ['i8', 'u8'] }
		3 { text in ['int', 'i16', 'i32', 'i64', 'u16', 'u32', 'u64', 'f32', 'f64'] }
		4 { text in ['bool', 'void', 'rune', 'uint'] }
		5 { text in ['isize', 'usize'] }
		6 { text == 'string' }
		7 { text in ['voidptr', 'byteptr', 'charptr'] }
		else { false }
	}
	if builtin || is_custom_integer_name(text) {
		shape.set(.builtin_alias)
	} else {
		query.set(.struct_candidate)
	}
	if shape.has(.builtin_alias) || text in ['char', 'nil', 'none', 'i128', 'u128'] {
		shape.set(.context_independent)
	}
	if seen & source_type_bytes_typeof == source_type_bytes_typeof && text.contains('typeof') {
		shape.set(.typeof_name)
	}
	if seen & source_type_bytes_t == source_type_bytes_t && text.contains('_T_') {
		shape.set(.generic_c_name)
	}
	if seen & source_type_bytes_generic == source_type_bytes_generic && text.contains('generic') {
		query.set(.generic_word)
	}
	unknown := seen & source_type_bytes_unknown == source_type_bytes_unknown
		&& text.contains('unknown')
	if unknown { query.set(.unknown_fragment) }
	if unknown || text in ['array', 'map', 'struct', 'union']
		|| (text.starts_with('Option') && (text.len == 'Option'.len || text['Option'.len] == `_`))
		|| text.starts_with('__Vo_')
		|| (text.starts_with('__v_option') && (text.len == '__v_option'.len
			|| text['__v_option'.len] == `_`))
		|| (text.starts_with('Result') && (text.len == 'Result'.len || text['Result'.len] == `_`)) {
		shape.set(.unusable_decl)
	}
	if seen & source_type_bytes_arc == source_type_bytes_arc && text.contains('Arc_') {
		query.set(.map_arc_key)
	}
	last := text.len - 1
	if text.len == 1 || text[last - 1] == `.` {
		if text[last] >= `A` && text[last] <= `Z` { query.set(.generic_fn_name) }
		if text[last] in [`T`, `U`, `V`, `K`] { query.set(.generic_name) }
	}
	if text.len == 1 && text[0] >= `A` && text[0] <= `Z` && text[0] != `C` {
		shape.set(.bare_generic)
	}
	if text == 'chan' { query.set(.channel) }
	if text == 'struct' || text.ends_with('.struct') { shape.set(.anonymous_struct) }
	if text.ends_with('.thread') { query.set(.thread_suffix) }
	if text.ends_with('_Ctx') { query.set(.ctx_suffix) }
	match text[0] {
		`.` {
			if text.starts_with('...') { shape.set(.variadic) }
		}
		`s` { shape.set(.shared_parameter_candidate) }
		`C` {
			if text.starts_with('C.') { query.set(.c_prefix) }
		}
		`m` {
			if text.starts_with('main.') { query.set(.main_prefix) }
		}
		`A` {
			if text.starts_with('Array_') { query.set(.c_array_prefix) }
			if text.starts_with('AnonStruct_') { query.set(.anon_struct_prefix) }
			if text.starts_with('AnonUnion_') { query.set(.anon_union_prefix) }
		}
		`F` {
			if text.starts_with('FixedArray_') { query.set(.c_fixed_array_prefix) }
		}
		`M` {
			if text.starts_with('Map_') { query.set(.c_map_prefix) }
		}
		`t` {
			if text.starts_with('thread') { query.set(.thread_prefix) }
		}
		`_` {
			if text.starts_with('__vf_thread_') { query.set(.c_thread_prefix) }
		}
		`J` {
			if text.starts_with('JS.') { query.set(.js_prefix) }
		}
		`T` {
			// TS. is the TypeScript spelling of the JS interop namespace.
			if text.starts_with('TS.') { query.set(.js_prefix) }
		}
		else {}
	}
	return shape, query
}

// Declaration fallback rejects these provisional spellings before alias resolution.
// Only ASCII spaces are removed from wrapper names; raw-name checks stay exact.
fn source_type_spelling_unusable_decl(text string, shape SourceTypeShape) bool {
	if text in ['unknown', 'array', 'map', 'struct', 'union'] || text.contains('unknown')
		|| shape.has(.typeof_expr) {
		return true
	}
	mut pos := 0
	for pos < text.len && text[pos] == ` ` {
		pos++
	}
	if pos == text.len {
		return false
	}
	if text[pos] == `_` && source_type_matches_spaced_wrapper(text, pos, '__Vo', false) {
		return true
	}
	token := match text[pos] {
		`O` { 'Option' }
		`_` { '__v_option' }
		`R` { 'Result' }
		else { return false }
	}
	return source_type_matches_spaced_wrapper(text, pos, token, true)
}

fn source_type_matches_spaced_wrapper(text string, start int, token string, allow_bare bool) bool {
	mut pos := start
	for c in token {
		for pos < text.len && text[pos] == ` ` {
			pos++
		}
		if pos == text.len || text[pos] != c {
			return false
		}
		pos++
	}
	for pos < text.len && text[pos] == ` ` {
		pos++
	}
	return if pos == text.len { allow_bare } else { text[pos] == `_` }
}

fn source_type_space(c u8) bool {
	return c == ` ` || c == `\n` || c == `\t` || c == `\v` || c == `\f` || c == `\r`
}

// Resolution can bypass declaration imports only for builtin leaves and these
// exact wrappers. Do not trim: callers decide whether padded spellings are valid.
@[manualfree]
fn source_type_spelling_context_independent(text string) bool {
	if text in ['', '!', '?'] {
		return true
	}
	mut start := 0
	for start < text.len {
		if text[start] in [`&`, `?`, `!`] {
			start++
		} else if text[start] == `[` && start + 1 < text.len && text[start + 1] == `]` {
			start += 2
		} else if text[start] == `[` {
			mut end := start + 1
			for end < text.len && text[end] >= `0` && text[end] <= `9` {
				end++
			}
			if end == start + 1 || end >= text.len || text[end] != `]` {
				return false
			}
			start = end + 1
		} else if start + 4 < text.len && text[start] == `m` && text[start + 1] == `a`
			&& text[start + 2] == `p` && text[start + 3] == `[` {
			mut end := start + 4
			mut depth := 1
			for end < text.len {
				if text[end] == `[` { depth++ }
				if text[end] == `]` {
					depth--
					if depth == 0 { break }
				}
				end++
			}
			if end >= text.len {
				return false
			}
			key := unsafe { text.substr_unsafe(start + 4, end) }
			if !source_type_spelling_context_independent(key) {
				return false
			}
			start = end + 1
		} else {
			break
		}
	}
	if text.len - start > 7 {
		return false
	}
	leaf := unsafe { text.substr_unsafe(start, text.len) }
	// Keep the builtin leaves accepted by types.is_builtin_type_name, excluding
	// the open container names `map` and `array`, which still require resolution.
	if is_custom_integer_name(leaf) { return true }
	return match leaf.len {
		2 { leaf in ['i8', 'u8'] }
		3 { leaf in ['int', 'i16', 'i32', 'i64', 'u16', 'u32', 'u64', 'f32', 'f64', 'nil'] }
		4 { leaf in ['bool', 'char', 'i128', 'rune', 'u128', 'uint', 'void', 'none'] }
		5 { leaf in ['isize', 'usize'] }
		6 { leaf == 'string' }
		7 { leaf in ['voidptr', 'charptr', 'byteptr'] }
		else { false }
	}
}

struct SourceTypeTable {
mut:
	chunks [source_type_chunk_count]voidptr
	count  u32
}

struct SourceTypeIndex {
	slots    &u32 = unsafe { nil }
	capacity u32
	previous &SourceTypeIndex = unsafe { nil }
}

__global g_source_types &SourceTypeTable
__global g_source_types_lock u32

// The hash index is split into shards by the top bits of a spelling's hash,
// each with its own writer lock, so threads that intern different spellings do
// not wait for each other (the shards of Zig's InternPool, src/InternPool.zig,
// and the striped locks of Odin's string interner, src/string_interner.cpp).
// IDs still come from one dense table: a writer reserves the next one with an
// atomic increment. Index headers and slots contain only C allocations; each
// shard roots its own generation chain, independently of the GC-managed entry
// table and worker arenas.
const source_type_shard_bits = 6
const source_type_shard_count = 1 << source_type_shard_bits

// SourceTypeShard fills a cache line, so that the locks of neighbouring shards
// do not share one.
struct SourceTypeShard {
mut:
	lock  u32
	count u32
	index &SourceTypeIndex = unsafe { nil }
	pad   [12]u32
}

__global g_source_type_shards [source_type_shard_count]SourceTypeShard

// A whole program uses a few hundred thousand spellings; a small direct-mapped
// cache keeps evicting entries that are about to be asked for again.
const source_type_recent_slots = 131072

__global g_source_type_recent_entries [source_type_recent_slots]voidptr
__global g_source_type_read_entries [source_type_read_cache_size]voidptr

// Spelling flags travel with the ID: one dense word per ID holds the shape in
// its low half and the query in its high half. Readers index it directly,
// without a cache probe or an entry read. Both flag sets fill their 32 bits, so
// a nonzero word marks a published ID; the rare spelling with no flags at all
// reads its entry instead. The table covers the whole ID space of the chunked
// entries, so a published ID never needs a bounds check; untouched pages stay
// unmapped. Word zero is the empty spelling: no shape, and the `complete` query.
// An ID beyond the ID space is a compiler bug: it indexes outside the table.
// If the optional reservation fails, readers use the authoritative entries.
__global g_source_type_flags &u64

// source_type_flags_capacity is the largest ID the dense per-ID tables hold
// (their slots run from 0 to this value inclusive). A 64-bit process reserves
// the whole ID space, so published IDs skip the bounds check; a 32-bit one
// keeps the reservation small and reads later IDs from their entries or pages.
@[inline]
fn source_type_flags_capacity() u32 {
	$if x32 {
		return u32(1) << 20
	} $else {
		return u32(source_type_chunk_count) * u32(source_type_chunk_size)
	}
}

// source_type_dense_table_alloc returns zeroed process memory for one pointer
// or word per ID up to source_type_flags_capacity. The slots hold no pointers a
// collector must follow, so plain C memory serves every build mode, and only
// the pages of IDs in use are ever touched.
fn source_type_dense_table_alloc(slot_size u32) voidptr {
	return unsafe { C.calloc(source_type_flags_capacity() + 1, slot_size) }
}

fn source_type_lock() {
	for {
		mut expected := u32(0)
		if C.atomic_compare_exchange_strong_u32(&g_source_types_lock, &expected, 1) {
			return
		}
		// Readers need no lock; contending writers only retry once it is free.
		for C.atomic_load_u32(&g_source_types_lock) != 0 {
			C.cpu_relax()
		}
	}
}

@[inline]
fn source_type_table_load() &SourceTypeTable {
	$if x32 {
		return unsafe { &SourceTypeTable(voidptr(C.atomic_load_u32(voidptr(&g_source_types)))) }
	} $else {
		return unsafe { &SourceTypeTable(voidptr(C.atomic_load_u64(voidptr(&g_source_types)))) }
	}
}

fn source_type_table_publish(table &SourceTypeTable) {
	$if x32 {
		C.atomic_store_u32(voidptr(&g_source_types), u32(voidptr(table)))
	} $else {
		C.atomic_store_u64(voidptr(&g_source_types), u64(voidptr(table)))
	}
}

@[inline]
fn source_type_shard_of(hashed u32) int {
	return int(hashed >> (32 - source_type_shard_bits))
}

@[inline]
fn source_type_index_load(shard int) &SourceTypeIndex {
	$if x32 {
		return unsafe { &SourceTypeIndex(voidptr(C.atomic_load_u32(voidptr(&g_source_type_shards[shard].index)))) }
	} $else {
		return unsafe { &SourceTypeIndex(voidptr(C.atomic_load_u64(voidptr(&g_source_type_shards[shard].index)))) }
	}
}

fn source_type_index_publish(shard int, index &SourceTypeIndex) {
	$if x32 {
		C.atomic_store_u32(voidptr(&g_source_type_shards[shard].index), u32(voidptr(index)))
	} $else {
		C.atomic_store_u64(voidptr(&g_source_type_shards[shard].index), u64(voidptr(index)))
	}
}

fn source_type_shard_lock(shard int) {
	for {
		mut expected := u32(0)
		if C.atomic_compare_exchange_strong_u32(&g_source_type_shards[shard].lock, &expected, 1) {
			return
		}
		for C.atomic_load_u32(&g_source_type_shards[shard].lock) != 0 {
			C.cpu_relax()
		}
	}
}

@[inline]
fn source_type_shard_unlock(shard int) {
	C.atomic_store_u32(&g_source_type_shards[shard].lock, 0)
}

@[inline]
fn source_type_chunk_load(slot &voidptr) voidptr {
	// Writers publish chunk pointers with compare-and-exchange.
	$if x32 {
		return voidptr(C.atomic_load_u32(voidptr(slot)))
	} $else {
		return voidptr(C.atomic_load_u64(voidptr(slot)))
	}
}

@[inline]
fn source_type_entry(table &SourceTypeTable, id u32) &SourceTypeEntry {
	idx := id - 1
	chunk := source_type_chunk_load(unsafe { &table.chunks[idx >> source_type_chunk_bits] })
	// Published IDs address immutable entries in nonmoving chunks.
	return unsafe { &SourceTypeEntry(chunk) + (idx & (source_type_chunk_size - 1)) }
}

// A compiler build interns about a hundred thousand spellings, spread over the
// shards. Starting each shard's index at its share keeps rehashing, which runs
// under the shard's lock, out of a build; untouched slots cost no physical memory.
const source_type_initial_index_capacity = u32(1) << 12

// source_type_grow_index doubles the index of a shard; its caller holds the
// shard's lock. The slots of the previous index are rehashed, which visits only
// that shard's IDs.
fn source_type_grow_index(table &SourceTypeTable, shard int) &SourceTypeIndex {
	previous := source_type_index_load(shard)
	capacity := if isnil(previous) {
		source_type_initial_index_capacity
	} else {
		previous.capacity * 2
	}
	// The hash index holds integers only; its storage belongs to the process,
	// independently of the calling worker's disposable allocation arena.
	slots := unsafe { &u32(C.calloc(capacity, sizeof(u32))) }
	if isnil(slots) {
		panic('could not allocate the source type index')
	}
	if !isnil(previous) {
		for old_slot in u32(0) .. previous.capacity {
			id := unsafe { previous.slots[old_slot] }
			if id == 0 {
				continue
			}
			entry := source_type_entry(table, id)
			mut slot := entry.hash & (capacity - 1)
			unsafe {
				for slots[slot] != 0 {
					slot = (slot + 1) & (capacity - 1)
				}
				slots[slot] = id
			}
		}
	}
	// A reader can still be probing any previous index. Keep old generations for
	// the process lifetime; geometric growth retains less than twice the latest
	// slot allocation. The owning chain uses the same C heap as the slots, so it
	// remains reachable independently of the GC and disposable worker arenas.
	mut index := unsafe { &SourceTypeIndex(C.calloc(1, sizeof(SourceTypeIndex))) }
	if isnil(index) {
		panic('could not allocate the source type index')
	}
	unsafe { *index = SourceTypeIndex{ slots: slots, capacity: capacity, previous: previous } }
	source_type_index_publish(shard, index)
	return index
}

fn source_type_find(table &SourceTypeTable, index &SourceTypeIndex, text string, hashed u32) u32 {
	if isnil(index) {
		return 0
	}
	mut slot := hashed & (index.capacity - 1)
	for {
		// An acquired slot makes the entry's bytes and chunk pointer visible.
		id := unsafe { C.atomic_load_u32(&index.slots[slot]) }
		if id == 0 {
			return 0
		}
		entry := source_type_entry(table, id)
		if entry.hash == hashed && entry.text() == text {
			return id
		}
		slot = (slot + 1) & (index.capacity - 1)
	}
}

// source_type_existing_id returns an interned spelling ID without inserting it.
// The empty spelling is always present as zero. Borrowed input bytes are not retained.
@[inline]
pub fn source_type_existing_id(text string) ?u32 {
	if text.len == 0 {
		return u32(0)
	}
	entry := source_type_lookup(text)
	if isnil(entry) {
		return none
	}
	return entry.id
}

// source_type_existing_name returns the process-owned spelling of an interned,
// nonempty name without adding to the interner.
@[inline]
pub fn source_type_existing_name(text string) ?string {
	if text.len == 0 {
		return none
	}
	entry := source_type_lookup(text)
	if isnil(entry) {
		return none
	}
	return entry.text()
}

@[inline]
fn source_type_lookup(text string) &SourceTypeEntry {
	slot := source_type_recent_slot(text)
	cached := source_type_recent_entry(slot)
	if !isnil(cached) && cached.text() == text {
		return cached
	}
	return source_type_lookup_miss(text, slot)
}

@[noinline]
fn source_type_lookup_miss(text string, slot int) &SourceTypeEntry {
	table := source_type_table_load()
	if isnil(table) {
		return unsafe { nil }
	}
	hashed := u32(hash.sum64_string(text, 0))
	id := source_type_find(table, source_type_index_load(source_type_shard_of(hashed)), text,
		hashed)
	if id == 0 {
		return unsafe { nil }
	}
	entry := source_type_entry(table, id)
	source_type_store_recent_entry(slot, entry)
	return entry
}

// source_type_id interns an owned source spelling and returns its stable u32 ID.
// Zero denotes an empty spelling. IDs are spelling identities, not checked types:
// resolving an unqualified name still requires its module and import context.
// Existing spellings are read without taking the insertion lock.
@[inline]
pub fn source_type_id(text string) u32 {
	if text.len == 0 {
		return 0
	}
	return source_type_intern(text).id
}

// source_type_identity interns a spelling and returns its ID and process-owned text.
@[inline]
pub fn source_type_identity(text string) (u32, string) {
	if text.len == 0 {
		return 0, ''
	}
	entry := source_type_intern(text)
	return entry.id, entry.text()
}

@[inline]
fn source_type_intern(text string) &SourceTypeEntry {
	// Only immutable process-owned entries are cached. Inputs can be borrowed from
	// a disposable arena, so every hit still checks the canonical spelling.
	slot := source_type_recent_slot(text)
	cached := source_type_recent_entry(slot)
	if !isnil(cached) && cached.text() == text {
		return cached
	}
	return source_type_intern_miss(text, slot)
}

@[noinline]
fn source_type_intern_miss(text string, slot int) &SourceTypeEntry {
	id := source_type_id_uncached(text)
	entry := source_type_entry(source_type_table_load(), id)
	source_type_store_recent_entry(slot, entry)
	return entry
}

@[direct_array_access; inline]
fn source_type_store_recent_entry(slot int, entry &SourceTypeEntry) {
	$if x32 {
		C.atomic_store_u32(voidptr(&g_source_type_recent_entries[slot]), u32(voidptr(entry)))
	} $else {
		C.atomic_store_u64(voidptr(&g_source_type_recent_entries[slot]), u64(voidptr(entry)))
	}
}

@[direct_array_access; inline]
fn source_type_recent_entry(slot int) &SourceTypeEntry {
	$if x32 {
		return unsafe { &SourceTypeEntry(voidptr(C.atomic_load_u32(voidptr(&g_source_type_recent_entries[slot])))) }
	} $else {
		return unsafe { &SourceTypeEntry(voidptr(C.atomic_load_u64(voidptr(&g_source_type_recent_entries[slot])))) }
	}
}

@[direct_array_access; inline]
fn source_type_recent_slot(text string) int {
	// Equal spellings share a slot even when callers borrow different buffers.
	// The complete canonical spelling is still checked before accepting a hit.
	mut key := u64(text.len)
	if text.len >= 8 {
		mut first := u64(0)
		mut last := u64(0)
		// Word copies stay within the borrowed slice, including unaligned views.
		unsafe {
			vmemcpy(&first, text.str, 8)
			vmemcpy(&last, text.str + text.len - 8, 8)
		}
		key ^= first ^ (last * u64(0x9e3779b97f4a7c15))
	} else {
		key ^= (u64(text[0]) << 8) ^ (u64(text[text.len >> 1]) << 16) ^ (u64(text[text.len - 1]) << 24)
	}
	key = (key ^ (key >> 32)) * u64(0x9e3779b97f4a7c15)
	return int((key >> 32) & u64(source_type_recent_slots - 1))
}

fn source_type_id_uncached(text string) u32 {
	if text.len == 0 {
		return 0
	}
	// The fingerprint filters candidates; complete spelling equality resolves collisions.
	hashed := u32(hash.sum64_string(text, 0))
	shard := source_type_shard_of(hashed)
	mut table := source_type_table_load()
	if !isnil(table) {
		id := source_type_find(table, source_type_index_load(shard), text, hashed)
		if id != 0 {
			return id
		}
	} else {
		table = source_type_table_create()
	}
	// Classifying the spelling and copying its bytes need no lock, so the
	// shard's lock guards only the probe and the publication. A writer that
	// loses a race for the same spelling frees its copy.
	shape, query := source_type_spelling_flags(text)
	bytes := node_payload_alloc_zeroed(uint(text.len) + 1)
	if isnil(bytes) {
		panic('could not allocate a source type spelling')
	}
	unsafe { vmemcpy(bytes, text.str, text.len) }
	source_type_shard_lock(shard)
	defer { source_type_shard_unlock(shard) }
	mut index := source_type_index_load(shard)
	if isnil(index) || (g_source_type_shards[shard].count + 1) * 4 >= index.capacity * 3 {
		index = source_type_grow_index(table, shard)
	}
	// Another writer may have inserted the spelling, or grown the index, while
	// this caller waited for the lock. Probe the current generation again.
	mut slot := hashed & (index.capacity - 1)
	for {
		id := unsafe { C.atomic_load_u32(&index.slots[slot]) }
		if id == 0 {
			break
		}
		entry := source_type_entry(table, id)
		if entry.hash == hashed && entry.text() == text {
			unsafe { node_payload_free(bytes) }
			return id
		}
		slot = (slot + 1) & (index.capacity - 1)
	}
	// The table's count is the number of reserved IDs; every published ID is
	// below it. Writers of other shards reserve theirs concurrently.
	id := C.atomic_fetch_add_u32(&table.count, 1) + 1
	idx := id - 1
	chunk := source_type_chunk_for(table, idx >> source_type_chunk_bits)
	// The reserved entry is private until the release store publishes its ID.
	unsafe {
		entry := &SourceTypeEntry(chunk) + (idx & (source_type_chunk_size - 1))
		*entry = SourceTypeEntry{
			bytes: &u8(bytes)
			len:   text.len
			hash:  hashed
			shape: shape
			id:    id
			query: query
		}
		// The flags word is complete before the release store publishes the ID.
		if !isnil(g_source_type_flags) && id <= source_type_flags_capacity() {
			g_source_type_flags[id] = source_type_flags_word(shape, query)
		}
	}
	g_source_type_shards[shard].count++
	unsafe { C.atomic_store_u32(&index.slots[slot], id) }
	return id
}

// source_type_table_create publishes the table of spellings once; the global
// writer lock orders the first writers.
fn source_type_table_create() &SourceTypeTable {
	source_type_lock()
	defer { C.atomic_store_u32(&g_source_types_lock, 0) }
	mut table := source_type_table_load()
	if isnil(table) {
		// Scanned, uncollectable storage keeps strings reachable with GC, and
		// raw storage in prealloc builds survives all disposable worker arenas.
		table = unsafe { &SourceTypeTable(node_payload_alloc_zeroed(sizeof(SourceTypeTable))) }
		if isnil(table) {
			panic('could not allocate the source type table')
		}
		source_type_flags_table_create()
		source_type_table_publish(table)
	}
	return table
}

// source_type_chunk_for returns the entry chunk of a reserved index, adding
// it when the index is the first of its chunk to be reserved. Writers of
// different shards can race for a new chunk; the first published one wins,
// and the others free theirs.
fn source_type_chunk_for(table &SourceTypeTable, chunk_idx u32) voidptr {
	if chunk_idx >= source_type_chunk_count {
		panic('too many source type spellings')
	}
	slot := unsafe { &table.chunks[chunk_idx] }
	existing := source_type_chunk_load(slot)
	if !isnil(existing) {
		return existing
	}
	chunk := node_payload_alloc_zeroed(source_type_chunk_size * sizeof(SourceTypeEntry))
	if isnil(chunk) {
		panic('could not allocate a source type chunk')
	}
	$if x32 {
		mut expected := u32(0)
		if C.atomic_compare_exchange_strong_u32(voidptr(slot), &expected, u32(chunk)) {
			return chunk
		}
		unsafe { node_payload_free(chunk) }
		return voidptr(expected)
	} $else {
		mut expected := u64(0)
		if C.atomic_compare_exchange_strong_u64(voidptr(slot), &expected, u64(chunk)) {
			return chunk
		}
		unsafe { node_payload_free(chunk) }
		return voidptr(expected)
	}
}

// source_type_read_entry caches immutable process-owned entries by their published ID.
@[direct_array_access; inline]
fn source_type_read_entry(id u32) &SourceTypeEntry {
	slot := int(id & u32(source_type_read_cache_size - 1))
	cached := $if x32 {
		unsafe { &SourceTypeEntry(voidptr(C.atomic_load_u32(voidptr(&g_source_type_read_entries[slot])))) }
	} $else {
		unsafe { &SourceTypeEntry(voidptr(C.atomic_load_u64(voidptr(&g_source_type_read_entries[slot])))) }
	}
	if !isnil(cached) && cached.id == id {
		return cached
	}
	return source_type_read_entry_miss(id, slot)
}

// Keep publication validation and cache insertion out of the hot lookup body.
@[direct_array_access; noinline]
fn source_type_read_entry_miss(id u32, slot int) &SourceTypeEntry {
	table := source_type_table_load()
	if isnil(table) || id > C.atomic_load_u32(&table.count) {
		panic('invalid source type ID')
	}
	entry := source_type_entry(table, id)
	// Only a checked published ID reaches this store. Entries never move or expire,
	// so a matching ID remains valid across index growth and disposable worker arenas.
	$if x32 {
		C.atomic_store_u32(voidptr(&g_source_type_read_entries[slot]), u32(voidptr(entry)))
	} $else {
		C.atomic_store_u64(voidptr(&g_source_type_read_entries[slot]), u64(voidptr(entry)))
	}
	return entry
}

// source_type_name resolves a source spelling ID at a text boundary.
@[inline]
pub fn source_type_name(id u32) string {
	if id == 0 {
		return ''
	}
	return source_type_read_entry(id).text()
}

// source_type_shape returns syntax properties without resolving spelling bytes.
@[inline]
pub fn source_type_shape(id u32) SourceTypeShape {
	return unsafe { SourceTypeShape(u32(source_type_flags(id))) }
}

// source_type_query returns context-free query results without decoding a spelling.
@[inline]
pub fn source_type_query(id u32) SourceTypeQuery {
	return unsafe { SourceTypeQuery(u32(source_type_flags(id) >> 32)) }
}

@[inline]
fn source_type_flags_word(shape SourceTypeShape, query SourceTypeQuery) u64 {
	return u64(u32(shape)) | (u64(u32(query)) << 32)
}

@[inline]
fn source_type_flags_table_load() &u64 {
	$if x32 {
		return unsafe { &u64(voidptr(C.atomic_load_u32(voidptr(&g_source_type_flags)))) }
	} $else {
		return unsafe { &u64(voidptr(C.atomic_load_u64(voidptr(&g_source_type_flags)))) }
	}
}

// source_type_flags_table_create allocates the flags table for the whole ID
// space when address space permits. The caller holds the writer lock and tries
// this once, before publishing the entry table. A refused reservation leaves
// the dense pointer nil; flags remain available from the authoritative entries.
fn source_type_flags_table_create() {
	flags := unsafe { &u64(source_type_dense_table_alloc(sizeof(u64))) }
	if isnil(flags) {
		return
	}
	unsafe {
		flags[0] = source_type_flags_word(SourceTypeShape(0), SourceTypeQuery.complete)
	}
	$if x32 {
		C.atomic_store_u32(voidptr(&g_source_type_flags), u32(voidptr(flags)))
	} $else {
		C.atomic_store_u64(voidptr(&g_source_type_flags), u64(voidptr(flags)))
	}
}

// source_type_flags reads the published flags word of a spelling ID.
@[direct_array_access; inline]
fn source_type_flags(id u32) u64 {
	flags := source_type_flags_table_load()
	$if x32 {
		if id > source_type_flags_capacity() {
			return source_type_flags_miss(id)
		}
	}
	if !isnil(flags) {
		word := unsafe { flags[id] }
		if word != 0 {
			return word
		}
	}
	return source_type_flags_miss(id)
}

// The empty spelling before any interning, a spelling without any flag, IDs
// beyond a small table, and invalid IDs reach this: a published ID's flags are
// visible wherever the ID is, and its entry answers for an all-zero word.
@[noinline]
fn source_type_flags_miss(id u32) u64 {
	if id == 0 {
		return source_type_flags_word(unsafe { SourceTypeShape(0) }, SourceTypeQuery.complete)
	}
	entry := source_type_read_entry(id)
	return source_type_flags_word(entry.shape, entry.query)
}

module c

import strings
import v.gen.c.naming
import v.types
import v.util

// c_name converts c name data for c.
fn c_name(name string) string {
	return naming.c_name(name)
}

const const_call_name_bit_words = 4096

// const_call_name_bit returns the `call_name_bits` slot of a call name suffix.
@[direct_array_access; inline]
fn const_call_name_bit(suffix string) u32 {
	mut hash := u32(2166136261)
	for i in 0 .. suffix.len {
		hash = (hash ^ u32(suffix[i])) * 16777619
	}
	return (hash ^ (hash >> 15)) & u32(const_call_name_bit_words * 64 - 1)
}

// CNameCache memoizes naming.c_name results. c_name is a pure function called
// hundreds of thousands of times per build over a few tens of thousands of
// distinct names; the cache lives on the heap so `&FlatGen` query methods can
// populate it, and each parallel worker owns a private instance.
@[heap]
struct CNameCache {
mut:
	entries          map[string]string
	base             &CNameCache = unsafe { nil }
	last_name        string
	last_value       string
	recent_names     [c_name_recent_slots]string
	recent_values    [c_name_recent_slots]string
	recent_populated [c_name_recent_slots]bool
}

// A body batch names a few thousand distinct symbols; the slots keep most of
// them out of the slower cache levels.
const c_name_recent_slots = 4096

@[direct_array_access; inline]
fn c_name_recent_slot(name string) int {
	if name.len == 0 {
		return 0
	}
	mut key := u64(name.len)
	if name.len >= 8 {
		mut first := u64(0)
		mut last := u64(0)
		// Copying bounded words also permits unaligned source slices.
		unsafe {
			vmemcpy(&first, name.str, 8)
			vmemcpy(&last, name.str + name.len - 8, 8)
		}
		key ^= first ^ (last * u64(0x9e3779b97f4a7c15))
	} else {
		key ^= (u64(name[0]) << 8) ^ (u64(name[name.len >> 1]) << 16) ^ (u64(name[name.len - 1]) << 24)
	}
	key = (key ^ (key >> 32)) * u64(0x9e3779b97f4a7c15)
	return int((key >> 32) & (c_name_recent_slots - 1))
}

// c_name_shape classifies the identifier and dotted fast paths in one scan.
// Bit 0 is a plain spelling, bit 1 a double underscore, and bit 2 a dot.
@[direct_array_access; inline]
fn c_name_shape(name string) u8 {
	mut shape := u8(1)
	mut previous_underscore := false
	for i in 0 .. name.len {
		c := name[i]
		if c == `.` {
			shape |= 4
			previous_underscore = false
			continue
		}
		if (c < `a` || c > `z`) && (c < `A` || c > `Z`) && (c < `0` || c > `9`) && c != `_` {
			return 0
		}
		if c == `_` && previous_underscore {
			shape |= 2
		}
		previous_underscore = c == `_`
	}
	return shape
}

// c_name_shape_unknown marks a shape that has not been scanned yet.
const c_name_shape_unknown = u8(255)

@[inline]
fn c_name_is_pre_sanitized(name string) bool {
	return c_name_shape(name) == 3
}

@[direct_array_access; inline]
fn c_name_is_string_literal_symbol(name string) bool {
	if name.len <= 2 || !name.starts_with('_s') {
		return false
	}
	for i in 2 .. name.len {
		if name[i] < `0` || name[i] > `9` {
			return false
		}
	}
	return true
}

@[direct_array_access; inline]
fn (c &CNameCache) recent(name string) ?string {
	slot := c_name_recent_slot(name)
	if c.recent_populated[slot] && c.recent_names[slot] == name {
		return c.recent_values[slot]
	}
	return none
}

@[direct_array_access; inline]
fn (mut c CNameCache) remember(name string, value string) {
	slot := c_name_recent_slot(name)
	c.recent_names[slot] = name
	c.recent_values[slot] = value
	c.recent_populated[slot] = true
}

// ConstShortIndex maps a const short name to its unique primary const name
// ('' marks an ambiguous short name). Full generation freezes it before
// parallel workers start; focused helpers may still build it lazily.
@[heap]
struct ConstShortIndex {
mut:
	built                     bool
	entries                   map[string]string
	call_names_ready          bool
	call_names                [64]u64
	call_const_vals_count     int
	call_const_exprs_count    int
	call_const_types_count    int
	call_const_suffixes_count int
	// A second filter over a hash of the whole suffix: `call_names` indexes a few
	// bytes and passes about half of the absent names of a large program.
	call_name_bits [const_call_name_bit_words]u64
}

// FnNameFactCache memoizes per-fn-name conclusions (1 = yes, -1 = no) that
// are pure functions of a name plus the fixed signature tables — e.g. whether
// a call target's first parameter is a mut receiver.
@[heap]
struct FnNameFactCache {
mut:
	entries    map[string]i8
	last_name  string
	last_value i8
}

@[heap]
struct ContextNameFactCache {
mut:
	file       string = '\x00'
	module     string
	entries    map[string]i8
	last_name  string
	last_value i8
	// parked keeps the entries of contexts switched away from, as in
	// ContextStringLookupCache.
	parked map[string]&ContextNameFacts
}

@[heap]
struct ContextNameFacts {
mut:
	entries map[string]i8
}

@[inline]
fn (mut c FnNameFactCache) get(name string) i8 {
	if c.last_value != 0 && c.last_name.len == name.len
		&& (unsafe { c.last_name.str == name.str } || c.last_name == name) {
		return c.last_value
	}
	if cached := c.entries[name] {
		c.last_name = name
		c.last_value = cached
		return cached
	}
	return 0
}

@[inline]
fn (mut c FnNameFactCache) put(name string, value i8) {
	c.entries[name] = value
	c.last_name = name
	c.last_value = value
}

@[inline]
fn (mut c ContextNameFactCache) get(name string) i8 {
	if c.last_value != 0 && c.last_name.len == name.len
		&& (unsafe { c.last_name.str == name.str } || c.last_name == name) {
		return c.last_value
	}
	if cached := c.entries[name] {
		c.last_name = name
		c.last_value = cached
		return cached
	}
	return 0
}

@[inline]
fn (mut c ContextNameFactCache) put(name string, value i8) {
	c.entries[name] = value
	c.last_name = name
	c.last_value = value
}

@[inline]
fn (mut c ContextNameFactCache) select_context(file string, module_name string) {
	if c.file.len == file.len && c.module.len == module_name.len
		&& (unsafe { c.file.str == file.str } || c.file == file)
		&& (unsafe { c.module.str == module_name.str } || c.module == module_name) {
		return
	}
	if c.entries.len > 0 {
		c.parked[context_lookup_key(c.file, c.module)] = &ContextNameFacts{
			entries: c.entries.move()
		}
	}
	c.file = file
	c.module = module_name
	key := context_lookup_key(file, module_name)
	if mut parked := c.parked[key] {
		c.entries = parked.entries.move()
		c.parked.delete(key)
	} else {
		c.entries = map[string]i8{}
	}
	c.last_name = ''
	c.last_value = 0
}

// AliasMethodLookupCache memoizes alias-target lookups, including empty misses.
// Source identities and method declaration names occupy separate key slots.
// The pointer lets read-only FlatGen queries populate a worker-local cache.
@[heap]
struct AliasMethodLookupCache {
mut:
	entries     map[u32]map[string]string
	last_target u32
	last_method string
	last_value  string
	last_valid  bool
}

@[inline]
fn (mut c AliasMethodLookupCache) get(target_id u32, method string) ?string {
	if c.last_valid && c.last_target == target_id && c.last_method.len == method.len
		&& (unsafe { c.last_method.str == method.str } || c.last_method == method) {
		return c.last_value
	}
	if cached := c.entries[target_id][method] {
		c.last_target = target_id
		c.last_method = method
		c.last_value = cached
		c.last_valid = true
		return cached
	}
	return none
}

@[inline]
fn (mut c AliasMethodLookupCache) put(target_id u32, method string, value string) {
	c.entries[target_id][method] = value
	c.last_target = target_id
	c.last_method = method
	c.last_value = value
	c.last_valid = true
}

// ContextStringLookupCache memoizes string lookups whose answers depend on the
// current source file and module. Hot lookups use the active context's map
// directly, so they never allocate a compound key. Function items are not
// grouped by file, so a context switch parks the active entries under their
// context instead of discarding them, and a returning context resumes them.
@[heap]
struct ContextStringLookupCache {
mut:
	file       string = '\x00'
	module     string
	entries    map[string]string
	last_name  string
	last_value string
	last_valid bool
	parked     map[string]&ContextStringEntries
}

@[heap]
struct ContextStringEntries {
mut:
	entries map[string]string
}

@[inline]
fn (mut c ContextStringLookupCache) get(name string) ?string {
	if c.last_valid && c.last_name.len == name.len
		&& (unsafe { c.last_name.str == name.str } || c.last_name == name) {
		return c.last_value
	}
	if cached := c.entries[name] {
		c.last_name = name
		c.last_value = cached
		c.last_valid = true
		return cached
	}
	return none
}

@[inline]
fn (mut c ContextStringLookupCache) put(name string, value string) {
	c.entries[name] = value
	c.last_name = name
	c.last_value = value
	c.last_valid = true
}

@[inline]
fn (mut c ContextStringLookupCache) select_context(file string, module_name string) {
	if c.file.len == file.len && c.module.len == module_name.len
		&& (unsafe { c.file.str == file.str } || c.file == file)
		&& (unsafe { c.module.str == module_name.str } || c.module == module_name) {
		return
	}
	if c.entries.len > 0 {
		c.parked[context_lookup_key(c.file, c.module)] = &ContextStringEntries{
			entries: c.entries.move()
		}
	}
	c.file = file
	c.module = module_name
	key := context_lookup_key(file, module_name)
	if mut parked := c.parked[key] {
		c.entries = parked.entries.move()
		c.parked.delete(key)
	} else {
		c.entries = map[string]string{}
	}
	c.last_name = ''
	c.last_value = ''
	c.last_valid = false
}

// context_lookup_key names a (file, module) lookup context. A newline cannot
// occur in either part.
@[inline]
fn context_lookup_key(file string, module_name string) string {
	return '${file}\n${module_name}'
}

struct SourceTypeLookupRecentEntry {
	name  u32
	value u32
	valid bool
}

// ContextSourceTypeLookupCache memoizes source-spelling lookups within one file and module.
// Zero values record misses; validity distinguishes an empty cache from a cached miss.
@[heap]
struct ContextSourceTypeLookupCache {
mut:
	file       string = '\x00'
	module     string
	entries    map[u32]u32
	recent     [64]SourceTypeLookupRecentEntry
	last_name  u32
	last_value u32
	last_valid bool
}

@[inline]
fn (mut c ContextSourceTypeLookupCache) get(name u32) ?u32 {
	if c.last_valid && c.last_name == name { return c.last_value }
	slot := int(name & 63)
	entry := c.recent[slot]
	if entry.valid && entry.name == name {
		c.last_name = name
		c.last_value = entry.value
		c.last_valid = true
		return entry.value
	}
	if cached := c.entries[name] {
		c.recent[slot] = SourceTypeLookupRecentEntry{ name: name, value: cached, valid: true }
		c.last_name = name
		c.last_value = cached
		c.last_valid = true
		return cached
	}
	return none
}

@[inline]
fn (mut c ContextSourceTypeLookupCache) put(name u32, value u32) {
	c.entries[name] = value
	c.recent[int(name & 63)] = SourceTypeLookupRecentEntry{ name: name, value: value, valid: true }
	c.last_name = name
	c.last_value = value
	c.last_valid = true
}

@[inline]
fn (mut c ContextSourceTypeLookupCache) select_context(file string, module_name string) {
	if c.file.len == file.len && c.module.len == module_name.len
		&& (unsafe { c.file.str == file.str } || c.file == file)
		&& (unsafe { c.module.str == module_name.str } || c.module == module_name) {
		return
	}
	c.file = file
	c.module = module_name
	c.entries = map[u32]u32{}
	c.recent = [64]SourceTypeLookupRecentEntry{}
	c.last_name = 0
	c.last_value = 0
	c.last_valid = false
}

fn (mut g FlatGen) reset_context_lookup_caches() {
	g.normalize_call_cache = &ContextStringLookupCache{}
	g.import_key_cache = &util.KeyRecentCache{}
	g.import_alias_cache = &ContextStringLookupCache{}
	g.enum_selector_cache = &ContextSourceTypeLookupCache{}
	g.enum_method_cache = &ContextStringLookupCache{}
	g.qualified_enum_method_cache = &ContextStringLookupCache{}
	g.import_type_cache = &ImportTypeCache{}
}

// ScratchLookupCaches holds a generator's memoizing caches while it emits from a
// disposable arena. Both a cached string and the map node holding it come from
// whichever arena is current when the entry is written, so a cache a scratch
// batch populates must not outlive that batch: the next lookup would compare
// against a freed key. The same swap keeps a task that borrows the master
// generator on a pool thread out of the memo maps body lanes concurrently clone.
// See begin_scratch_lookup_caches.
struct ScratchLookupCaches {
	interface_receiver_cache        &TypeNameLookupCache
	normalize_call_cache            &ContextStringLookupCache
	flattened_generic_name_cache    &TypeNameLookupCache
	generic_struct_context_ct_cache &TypeNameLookupCache
	struct_cname_cache              &TypeNameLookupCache
	unique_struct_ct_cache          &TypeNameLookupCache
	generic_init_ct_cache           &TypeNameLookupCache
	alias_method_cache              &AliasMethodLookupCache
	import_alias_cache              &ContextStringLookupCache
	enum_selector_cache             &ContextSourceTypeLookupCache
	enum_method_cache               &ContextStringLookupCache
	qualified_enum_method_cache     &ContextStringLookupCache
	import_type_cache               &ImportTypeCache
	mut_recv_facts                  &FnNameFactCache
	local_typedef_shadow_facts      &FnNameFactCache
	local_global_shadow_facts       &ContextNameFactCache
	generic_app_cache               &GenericAppCache
	struct_decl_pref_cache          &StructDeclPrefCache
	sum_variant_actual_cache        &SumVariantActualCache
	array_method_cache              map[string]string
	array_method_receiver_cache     map[u64]map[string]string
	param_types_cache               map[string][]types.Type
}

// begin_scratch_lookup_caches swaps in batch-local memo caches and returns the
// generator's own caches. The caller must pass the result to
// restore_scratch_lookup_caches once the scratch arena is no longer current;
// everything the batch memoized is then dropped together with that arena.
fn (mut g FlatGen) begin_scratch_lookup_caches() ScratchLookupCaches {
	saved := ScratchLookupCaches{
		interface_receiver_cache:        g.interface_receiver_cache
		normalize_call_cache:            g.normalize_call_cache
		flattened_generic_name_cache:    g.flattened_generic_name_cache
		generic_struct_context_ct_cache: g.generic_struct_context_ct_cache
		struct_cname_cache:              g.struct_cname_cache
		unique_struct_ct_cache:          g.unique_struct_ct_cache
		generic_init_ct_cache:           g.generic_init_ct_cache
		alias_method_cache:              g.alias_method_cache
		import_alias_cache:              g.import_alias_cache
		enum_selector_cache:             g.enum_selector_cache
		enum_method_cache:               g.enum_method_cache
		qualified_enum_method_cache:     g.qualified_enum_method_cache
		import_type_cache:               g.import_type_cache
		mut_recv_facts:                  g.mut_recv_facts
		local_typedef_shadow_facts:      g.local_typedef_shadow_facts
		local_global_shadow_facts:       g.local_global_shadow_facts
		generic_app_cache:               g.generic_app_cache
		struct_decl_pref_cache:          g.struct_decl_pref_cache
		sum_variant_actual_cache:        g.sum_variant_actual_cache
		array_method_cache:              g.array_method_cache
		array_method_receiver_cache:     g.array_method_receiver_cache
		param_types_cache:               g.param_types_cache
	}
	// A cache the generator has disabled stays disabled, so this only changes
	// where entries are written, never whether they are memoized at all.
	g.interface_receiver_cache = unsafe { scratch_type_name_lookup_cache(saved.interface_receiver_cache) }
	g.normalize_call_cache = unsafe { scratch_context_string_lookup_cache(saved.normalize_call_cache) }
	g.flattened_generic_name_cache = unsafe { scratch_type_name_lookup_cache(saved.flattened_generic_name_cache) }
	g.generic_struct_context_ct_cache = unsafe { scratch_type_name_lookup_cache(saved.generic_struct_context_ct_cache) }
	g.struct_cname_cache = unsafe { scratch_type_name_lookup_cache(saved.struct_cname_cache) }
	g.unique_struct_ct_cache = unsafe { scratch_type_name_lookup_cache(saved.unique_struct_ct_cache) }
	g.generic_init_ct_cache = unsafe { scratch_type_name_lookup_cache(saved.generic_init_ct_cache) }
	g.alias_method_cache = unsafe { scratch_alias_method_lookup_cache(saved.alias_method_cache) }
	g.import_alias_cache = unsafe { scratch_context_string_lookup_cache(saved.import_alias_cache) }
	g.enum_selector_cache = unsafe { scratch_context_source_type_lookup_cache(saved.enum_selector_cache) }
	g.enum_method_cache = unsafe { scratch_context_string_lookup_cache(saved.enum_method_cache) }
	g.qualified_enum_method_cache = unsafe { scratch_context_string_lookup_cache(saved.qualified_enum_method_cache) }
	g.import_type_cache = unsafe { scratch_import_type_cache(saved.import_type_cache) }
	g.mut_recv_facts = unsafe { scratch_fn_name_fact_cache(saved.mut_recv_facts) }
	g.local_typedef_shadow_facts = unsafe { scratch_fn_name_fact_cache(saved.local_typedef_shadow_facts) }
	g.local_global_shadow_facts = unsafe { scratch_context_name_fact_cache(saved.local_global_shadow_facts) }
	g.generic_app_cache = unsafe { scratch_generic_app_cache(saved.generic_app_cache) }
	g.struct_decl_pref_cache = unsafe { scratch_struct_decl_pref_cache(saved.struct_decl_pref_cache) }
	g.sum_variant_actual_cache = unsafe { scratch_sum_variant_actual_cache(saved.sum_variant_actual_cache) }
	g.array_method_cache = map[string]string{}
	g.array_method_receiver_cache = map[u64]map[string]string{}
	g.param_types_cache = map[string][]types.Type{}
	return saved
}

// restore_scratch_lookup_caches puts the generator's own caches back. It must run
// after the scratch arena stops being the current one and before it is freed.
fn (mut g FlatGen) restore_scratch_lookup_caches(saved ScratchLookupCaches) {
	g.interface_receiver_cache = saved.interface_receiver_cache
	g.normalize_call_cache = saved.normalize_call_cache
	g.flattened_generic_name_cache = saved.flattened_generic_name_cache
	g.generic_struct_context_ct_cache = saved.generic_struct_context_ct_cache
	g.struct_cname_cache = saved.struct_cname_cache
	g.unique_struct_ct_cache = saved.unique_struct_ct_cache
	g.generic_init_ct_cache = saved.generic_init_ct_cache
	g.alias_method_cache = saved.alias_method_cache
	g.import_alias_cache = saved.import_alias_cache
	g.enum_selector_cache = saved.enum_selector_cache
	g.enum_method_cache = saved.enum_method_cache
	g.qualified_enum_method_cache = saved.qualified_enum_method_cache
	g.import_type_cache = saved.import_type_cache
	g.mut_recv_facts = saved.mut_recv_facts
	g.local_typedef_shadow_facts = saved.local_typedef_shadow_facts
	g.local_global_shadow_facts = saved.local_global_shadow_facts
	g.generic_app_cache = saved.generic_app_cache
	g.struct_decl_pref_cache = saved.struct_decl_pref_cache
	g.sum_variant_actual_cache = saved.sum_variant_actual_cache
	// These three are plain maps rather than pointers, so putting the generator's
	// own map back is an aliasing copy the checker rejects outside `unsafe`.
	// Cloning would deep-copy a cache we are only restoring, and `saved` is a
	// by-value parameter that dies with this call, so nothing else can observe
	// the alias.
	unsafe {
		g.array_method_cache = saved.array_method_cache
		g.array_method_receiver_cache = saved.array_method_receiver_cache
		g.param_types_cache = saved.param_types_cache
	}
}

@[unsafe]
fn scratch_alias_method_lookup_cache(cache &AliasMethodLookupCache) &AliasMethodLookupCache {
	if isnil(cache) {
		return unsafe { nil }
	}
	return &AliasMethodLookupCache{}
}

@[unsafe]
fn scratch_context_source_type_lookup_cache(cache &ContextSourceTypeLookupCache) &ContextSourceTypeLookupCache {
	if isnil(cache) { return unsafe { nil } }
	return &ContextSourceTypeLookupCache{}
}

@[unsafe]
fn scratch_context_string_lookup_cache(cache &ContextStringLookupCache) &ContextStringLookupCache {
	if isnil(cache) {
		return unsafe { nil }
	}
	return &ContextStringLookupCache{}
}

// scratch_import_type_cache also drops the per-file child caches: `for_file`
// allocates an ImportFileTypeCache on first use, so a batch's entry would keep
// both the file key and that child alive past the arena that made them.
@[unsafe]
fn scratch_import_type_cache(cache &ImportTypeCache) &ImportTypeCache {
	if isnil(cache) {
		return unsafe { nil }
	}
	return &ImportTypeCache{}
}

@[unsafe]
fn scratch_fn_name_fact_cache(cache &FnNameFactCache) &FnNameFactCache {
	if isnil(cache) {
		return unsafe { nil }
	}
	return &FnNameFactCache{}
}

@[unsafe]
fn scratch_context_name_fact_cache(cache &ContextNameFactCache) &ContextNameFactCache {
	if isnil(cache) {
		return unsafe { nil }
	}
	return &ContextNameFactCache{}
}

@[unsafe]
fn scratch_struct_decl_pref_cache(cache &StructDeclPrefCache) &StructDeclPrefCache {
	if isnil(cache) {
		return unsafe { nil }
	}
	return &StructDeclPrefCache{}
}

@[unsafe]
fn scratch_sum_variant_actual_cache(cache &SumVariantActualCache) &SumVariantActualCache {
	if isnil(cache) {
		return unsafe { nil }
	}
	return &SumVariantActualCache{}
}

// scratch_generic_app_cache keeps reading the enclosing arena's entries through
// `base`, and keeps that overlay chain one level deep, exactly like the
// per-worker caches built by new_parallel_worker_config.
@[unsafe]
fn scratch_generic_app_cache(cache &GenericAppCache) &GenericAppCache {
	if isnil(cache) {
		return unsafe { nil }
	}
	if !isnil(cache.base) {
		return &GenericAppCache{
			base: cache.base
		}
	}
	return &GenericAppCache{
		base: cache
	}
}

// cname is the memoizing wrapper for naming.c_name used on FlatGen hot paths.
@[inline]
fn (g &FlatGen) cname(name string) string {
	if isnil(g.c_name_cache) {
		return naming.c_name(name)
	}
	mut cache := g.c_name_cache
	if cache.last_name.len == name.len
		&& (unsafe { cache.last_name.str == name.str } || cache.last_name == name) {
		return cache.last_value
	}
	if cached := cache.recent(name) {
		cache.last_name = name
		cache.last_value = cached
		return cached
	}
	return g.cname_uncached(name)
}

fn (g &FlatGen) cname_uncached(name string) string {
	mut cache := g.c_name_cache
	// c_name is pure, so every cache level holds the same C name for `name`: the
	// base's recent slots can answer before the map lookups.
	mut shape := c_name_shape_unknown
	if !isnil(cache.base) {
		if cached := cache.base.recent(name) {
			cache.last_name = name
			cache.last_value = cached
			cache.remember(name, cached)
			return cached
		}
		// An already mangled name is its own C name. Deciding that takes one scan
		// of the name, less than the two map probes and the insert that would
		// record it in this private overlay, so such names only use its recent slots.
		shape = c_name_shape(name)
		if shape == 3 && !naming.word_name_needs_internal_namespace(name) {
			cache.last_name = name
			cache.last_value = name
			cache.remember(name, name)
			return name
		}
		// The two rules below are the ones the map lookups would reach for a
		// name this overlay has not seen, which is nearly every name that gets
		// here: a body batch starts with an empty overlay and names each symbol
		// a few times. Both are decided by the scan above, so they skip the
		// failing probes. c_name is pure: a map entry could only hold the same name.
		if shape == 1 {
			// A plain name that is no reserved word, libc collision or special
			// symbol is its own C name. The overlay records it, as the rule after
			// the probe below does.
			if name != 'malloc' && name != 'int_str' && name != 'exit'
				&& !c_name_is_string_literal_symbol(name)
				&& !naming.plain_name_may_be_reserved(name) {
				cache.entries[name] = name
				cache.last_name = name
				cache.last_value = name
				cache.remember(name, name)
				return name
			}
		} else if shape & 4 != 0 && !name.starts_with('C.')
			&& !naming.word_name_needs_internal_namespace(name) {
			// A dotted name of words outside the internal namespaces: it skips
			// the insert (with its key copy) as well, and uses the recent slots only.
			result := naming.sanitize(name)
			cache.last_name = name
			cache.last_value = result
			cache.remember(name, result)
			return result
		}
	}
	if cached := cache.entries[name] {
		cache.last_name = name
		cache.last_value = cached
		cache.remember(name, cached)
		return cached
	}
	// A plain name that is no reserved word, libc collision or special symbol is
	// its own C name on every cache level.
	plain_identity := shape == 1 && name != 'malloc' && name != 'int_str' && name != 'exit'
		&& !c_name_is_string_literal_symbol(name) && !naming.plain_name_may_be_reserved(name)
	if plain_identity {
		cache.entries[name] = name
		cache.last_name = name
		cache.last_value = name
		cache.remember(name, name)
		return name
	}
	if !isnil(cache.base) {
		if cached := cache.base.entries[name] {
			cache.last_name = name
			cache.last_value = cached
			cache.remember(name, cached)
			return cached
		}
	}
	if shape == c_name_shape_unknown {
		shape = c_name_shape(name)
	}
	// A plain identifier without `__` cannot contain a reserved spelling.
	// Dotted names may acquire the static separator when sanitized.
	needs_internal_namespace := if shape == 0 {
		naming.c_name_needs_internal_namespace(name)
	} else {
		shape & 6 != 0 && naming.word_name_needs_internal_namespace(name)
	}
	if !needs_internal_namespace && shape == 3 {
		cache.entries[name] = name
		cache.last_name = name
		cache.last_value = name
		cache.remember(name, name)
		return name
	}
	if !needs_internal_namespace && shape == 1 && name != 'malloc'
		&& name != 'int_str' && name != 'exit'
		&& !c_name_is_string_literal_symbol(name) && !naming.is_reserved_word(name)
		&& !naming.is_libc_collision(name) {
		cache.entries[name] = name
		cache.last_name = name
		cache.last_value = name
		cache.remember(name, name)
		return name
	}
	if !needs_internal_namespace && !name.starts_with('C.') && shape & 4 != 0 {
		result := naming.sanitize(name)
		cache.entries[name] = result
		cache.last_name = name
		cache.last_value = result
		cache.remember(name, result)
		return result
	}
	result := naming.c_name(name)
	cache.entries[name] = result
	cache.last_name = name
	cache.last_value = result
	cache.remember(name, result)
	return result
}

fn c_local_name(name string) string {
	local_name := if name.contains('.') { name.all_after_last('.') } else { name }
	return c_name(local_name)
}

// trimmed_space is an allocation-free fast path for trim_space: type texts on
// the cgen hot paths are almost always already clean, and builtin trim clones
// even when there is nothing to trim.
@[inline]
fn trimmed_space(s string) string {
	if s.len == 0 {
		return s
	}
	c0 := s[0]
	cl := s[s.len - 1]
	if c0 != ` ` && c0 != `\n` && c0 != `\t` && c0 != `\v` && c0 != `\f` && c0 != `\r` && cl != ` `
		&& cl != `\n` && cl != `\t` && cl != `\v` && cl != `\f` && cl != `\r` {
		return s
	}
	return s.trim_space()
}

// c_escape supports c escape handling for c.
fn c_escape(s string) string {
	mut out := strings.new_builder(s.len * 4)
	c_escape_into(mut out, s)
	return out.str()
}

// c_escape_into appends the C-escaped form of s to out, without the temporary
// builder and copy that c_escape needs for its return value.
fn c_escape_into(mut out strings.Builder, s string) {
	c_escape_bytes_into(mut out, s, false)
}

// c_escape_bytes_into can restrict literal bodies to ASCII without changing
// the filename spelling used by C include and line directives.
@[direct_array_access]
fn c_escape_bytes_into(mut out strings.Builder, s string, ascii_only bool) {
	// Copy runs of bytes that need no escape in one write; literal tables are
	// mostly plain text, and a per-byte write dominated emitting them.
	mut run_start := 0
	for i in 0 .. s.len {
		b := s[i]
		if b >= 32 && b != 127 && b != `\\` && b != `"` && b != `?` && (!ascii_only || b < 128) {
			continue
		}
		out.write_string(s[run_start..i])
		run_start = i + 1
		match b {
			`\\` {
				out.write_string('\\\\')
			}
			`"` {
				out.write_string('\\"')
			}
			`?` {
				// `?` is escaped so that `??x` cannot be read back as a C trigraph.
				out.write_string('\\?')
			}
			`\n` {
				out.write_string('\\n')
			}
			`\t` {
				out.write_string('\\t')
			}
			`\r` {
				out.write_string('\\r')
			}
			else {
				if b < 32 || b == 127 || (ascii_only && b >= 128) {
					v := int(b)
					out.write_u8(`\\`)
					out.write_u8(u8(`0` + ((v >> 6) & 7)))
					out.write_u8(u8(`0` + ((v >> 3) & 7)))
					out.write_u8(u8(`0` + (v & 7)))
				} else {
					out.write_u8(b)
				}
			}
		}
	}
	if run_start == 0 {
		out.write_string(s)
	} else if run_start < s.len {
		out.write_string(s[run_start..])
	}
}

// c_literal_escape_into splits escaped literal bodies between complete escapes.
// Octal escapes preserve arbitrary V bytes in UTF-8 C source, including malformed
// UTF-8 that MSVC cannot preprocess. Each escape fits within the source-line bound.
fn c_literal_escape_into(mut out strings.Builder, s string) {
	max_bytes := c_string_literal_chunk_len / 4
	if s.len <= max_bytes {
		c_escape_bytes_into(mut out, s, true)
		return
	}
	mut start := 0
	for start < s.len {
		if start > 0 {
			out.write_string('"\n"')
		}
		mut end := if s.len - start > max_bytes { start + max_bytes } else { s.len }
		// Keep UTF-8 code points in one literal for C compilers that validate them.
		for end > start && end < s.len && s[end] >= 0x80 && s[end] < 0xc0 {
			end--
		}
		if end == start {
			end = if s.len - start > max_bytes { start + max_bytes } else { s.len }
		}
		c_escape_bytes_into(mut out, s[start..end], true)
		start = end
	}
}

// c_string_literal_chunk_len bounds how much of an escaped byte string is written
// before it is continued in the next adjacent literal, on the next source line.
// Two separate implementation limits make that necessary, and only the pair of them
// together is enough: a single string literal has a maximum length (C requires only
// 4095 characters of one, and MSVC rejects long ones outright), and so does one
// logical source line (again 4095 in C, 16384 in MSVC). Concatenating adjacent
// literals answers the first; putting them on their own lines answers the second.
// The bound is well under 4095 so that the text sharing the payload's first and last
// line -- the rest of the enclosing initializer -- still fits with room to spare.
const c_string_literal_chunk_len = 2048

// c_string_literal_max_total bounds how many bytes are spelled as a string
// literal at all. Adjacent literals concatenate into a single literal, and the
// *result* has a maximum length of its own, which no amount of splitting gets
// past. Past this, the bytes are written as an array object instead, which has
// no such limit.
//
// This is the 4095 characters C99 5.2.4.1 requires an implementation to accept
// in a string literal after concatenation, rather than the larger figure any
// particular compiler happens to allow. `-os cross` output is documented as
// compiling on any C compiler, so it has to hold to what C guarantees.
const c_string_literal_max_total = 4095

// embed_payload_needs_blob reports whether an `$embed_file` payload is too long
// to spell as a string literal; see c_string_literal_max_total.
fn embed_payload_needs_blob(payload_len int) bool {
	return payload_len > c_string_literal_max_total
}

// embed_blob_part_count is how many byte objects a payload is split into.
fn embed_blob_part_count(payload_len int) int {
	return (payload_len + c_max_object_size - 1) / c_max_object_size
}

// embed_blob_table_count is how many chunk tables it takes to list that many
// parts. Each table spends its last entry on the terminator, or on the link to
// the table that continues it.
fn embed_blob_table_count(parts int) int {
	per_table := embed_chunk_table_entries - 1
	return (parts + per_table - 1) / per_table
}

// c_max_object_size is how many bytes C99 5.2.4.1 requires a hosted
// implementation to accept in a single object. A payload past this is emitted as
// several objects and joined at runtime, for the same reason the literal cutoff
// is C's figure rather than one compiler's.
const c_max_object_size = 65535

// embed_chunk_table_entries is how many entries one chunk table holds, the last
// of which ends it or links to the next. A table is an object like any other, so
// it is bounded the same way: 4095 entries of a pointer and an int come to 65520
// bytes where that pair is widest, just inside c_max_object_size.
const embed_chunk_table_entries = 4095

// embed_blob_bytes_per_line keeps the array initializer of such a payload to
// short source lines, for the same reason the literal form is split.
const embed_blob_bytes_per_line = 20
const c_hex_digits = '0123456789abcdef'

// c_byte_string_escape renders arbitrary bytes as the body of a C string literal.
// Bytes that a C compiler reads back unchanged are kept as they are, and the rest become
// three digit octal escapes, which are never continued by the character after them.
// Keeping the common case one character wide matters for size: `$embed_file` payloads go
// through here, so escaping every byte would make each embedded byte cost four.
// A long result is continued in further literals on their own source lines; see
// c_string_literal_chunk_len. The caller can therefore write it out in one piece.
fn c_byte_string_escape(s string) string {
	mut out := strings.new_builder(s.len + (s.len >> 2))
	mut chunk := 0
	for i in 0 .. s.len {
		b := s[i]
		if chunk >= c_string_literal_chunk_len {
			out.write_string('"\n"')
			chunk = 0
		}
		if b == `"` || b == `\\` || b == `?` {
			// `?` is escaped so that `??x` cannot be read back as a trigraph.
			out.write_u8(`\\`)
			out.write_u8(b)
			chunk += 2
		} else if b >= 0x20 && b < 0x7f {
			out.write_u8(b)
			chunk++
		} else {
			v := int(b)
			out.write_u8(`\\`)
			out.write_u8(u8(`0` + ((v >> 6) & 7)))
			out.write_u8(u8(`0` + ((v >> 3) & 7)))
			out.write_u8(u8(`0` + (v & 7)))
			chunk += 4
		}
	}
	return out.str()
}

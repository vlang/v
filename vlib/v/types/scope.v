module types

import os

// Scope represents scope data used by types.
@[heap]
pub struct Scope {
pub mut:
	parent       &Scope = unsafe { nil }
	names        []string
	types        []Type
	name_indexes map[string]int
	// name_mask is a conservative bloom filter over this scope's own binding
	// names: a cleared bit proves the name is absent, letting chain walks skip
	// the per-level map probe (most lookups walk many levels that do not bind
	// the name at all). False positives only cost the probe they would have
	// paid anyway.
	name_mask        u64
	fast_lookup      bool
	fast_generation  u32
	fast_name_ptrs   [32]voidptr
	fast_name_lens   [32]u16
	fast_indexes     [32]u32
	fast_generations [32]u32
	generations      []i32
	storage_keys     []string
	next_generation  int
	lifetime         int
	// module_name is the module whose code this scope belongs to; child scopes inherit it.
	module_name string
	// module_globals lists the global names that several modules declare. Only the file
	// scope has it: a bare lookup of such a name resolves to the global of the looking
	// scope's module, bound in the file scope under its qualified name.
	module_globals &ScopeModuleGlobals = unsafe { nil }
}

// ScopeModuleGlobals holds the global names that several modules declare, and those that a
// function of another module hides.
@[heap]
pub struct ScopeModuleGlobals {
pub mut:
	names map[string]bool
	// fn_hidden_names lists the global names that a function of some other module has too.
	fn_hidden_names map[string]bool
	// fn_hidden lists these functions as `module.name`: in the code of `module`, `name` is
	// the function, unless the module declares a global of that name itself.
	fn_hidden map[string]bool
}

// hidden_by_fn reports whether `name` is, in the code of `module_name`, the module's own
// function rather than the global of that name of another module.
fn (m &ScopeModuleGlobals) hidden_by_fn(module_name string, name string) bool {
	return m.fn_hidden_names[name] && m.fn_hidden['${module_name}.${name}']
}

pub struct ScopeBindingOwner {
	scope       &Scope = unsafe { nil }
	index       int    = -1
	generation  int
	lifetime    int
	name        string
	storage_key string
}

@[direct_array_access; inline]
fn scope_name_bit(name string) u64 {
	if name.len == 0 {
		return u64(1)
	}
	// Distinguish equal-length identifiers sharing a prefix before probing a scope.
	return u64(1) << ((u32(name[0]) * 33 + u32(name[name.len - 1]) * 7 + u32(name.len)) & 63)
}

@[direct_array_access; inline]
fn scope_fast_slot(name string) int {
	// Identical identifiers often come from different source allocations.
	if name.len == 0 {
		return 0
	}
	return int((u32(name[0]) * 11 + u32(name[name.len - 1]) * 2 + u32(name.len) * 3) & 31)
}

// scope_linear_names is how many bindings a scope finds by scanning its names.
// Most scopes bind a few names; hashing a name, on insert and on a lookup that
// misses the fast slots, costs more than comparing it with each of them. A
// scope indexes its names in name_indexes only once it has more.
const scope_linear_names = 8

@[direct_array_access; inline]
fn (s &Scope) own_binding_index(name string) int {
	if s.fast_lookup {
		slot := scope_fast_slot(name)
		if s.fast_generations[slot] == s.fast_generation
			&& s.fast_name_lens[slot] == name.len
			&& (s.fast_name_ptrs[slot] == voidptr(name.str)
				|| s.names[int(s.fast_indexes[slot])] == name) {
			return int(s.fast_indexes[slot])
		}
	}
	$if !ownership ? {
		if s.names.len <= scope_linear_names {
			return s.scan_own_binding_index(name)
		}
	}
	if i := s.name_indexes[name] {
		return i
	}
	return -1
}

// scan_own_binding_index finds `name` among the names of a scope that has not
// indexed them (see scope_linear_names).
@[direct_array_access]
fn (s &Scope) scan_own_binding_index(name string) int {
	for i := s.names.len - 1; i >= 0; i-- {
		bound := s.names[i]
		if bound.len == name.len && (bound.str == name.str || bound == name) {
			return i
		}
	}
	return -1
}

@[direct_array_access; inline]
fn (mut s Scope) remember_fast_binding(name string, index int) {
	if !s.fast_lookup || name.len > 65535 {
		return
	}
	slot := scope_fast_slot(name)
	s.fast_name_ptrs[slot] = voidptr(name.str)
	s.fast_name_lens[slot] = u16(name.len)
	s.fast_indexes[slot] = u32(index)
	s.fast_generations[slot] = s.fast_generation
}

// scope_fast_lookup_enabled is read once: getenv takes the process-wide
// environment lock, which parallel workers creating scopes contended on.
const scope_fast_lookup_enabled = os.getenv('V3_NO_SCOPE_DIRECT') == ''

// new_scope returns a reusable type-checker scope with an optional parent.
pub fn new_scope(parent &Scope) &Scope {
	unsafe {
		return &Scope{
			parent:          parent
			fast_lookup:     scope_fast_lookup_enabled
			fast_generation: 1
			module_name:     if parent != nil { parent.module_name } else { '' }
		}
	}
}

// reset retargets a pooled scope, clearing its bindings while keeping the
// backing storage capacity so reuse does not reallocate. Without this clear
// a pooled scope's arrays accumulate every binding ever inserted across all
// generations, turning lookup/insert into an O(n) scan over dead entries.
pub fn (mut s Scope) reset(parent &Scope) {
	s.parent = parent
	s.module_name = if parent != unsafe { nil } { parent.module_name } else { '' }
	s.names.clear()
	s.types.clear()
	s.storage_keys.clear()
	// Scopes are pooled: the lifetime distinguishes bindings of a previous
	// occupant from the new one, so binding identity (storage_key,
	// nearest_binding_owned_by) stays exact in every build mode.
	s.lifetime++
	s.name_mask = 0
	s.fast_generation++
	if s.fast_generation == 0 {
		s.fast_generations = [32]u32{}
		s.fast_generation = 1
	}
	$if !ownership ? {
		// A small scope never indexed its names, and clearing an empty map
		// still zeroes all of its retained capacity.
		if s.name_indexes.len > 0 {
			s.name_indexes.clear()
		}
	}
	$if ownership ? {
		s.generations.clear()
		s.next_generation = 0
	}
}

// contains reports whether this scope or a parent has a binding for `name`,
// without copying its type or constructing a binding owner.
pub fn (s &Scope) contains(name string) bool {
	if name.len == 0 {
		return false
	}
	$if !ownership ? {
		bit := scope_name_bit(name)
		// Only the local pointer is reassigned; the scopes remain read-only.
		mut scope := unsafe { &Scope(s) }
		for scope != unsafe { nil } {
			if scope.name_mask & bit != 0 {
				if scope.own_binding_index(name) >= 0 {
					return true
				}
			}
			scope = scope.parent
		}
		return false
	}
	for i := s.names.len - 1; i >= 0; i-- {
		if s.names[i] == name {
			return true
		}
	}
	return s.parent != unsafe { nil } && s.parent.contains(name)
}

// lookup returns the nearest visible type binding for `name`.
@[direct_array_access]
pub fn (s &Scope) lookup(name string) ?Type {
	if name.len == 0 {
		return none
	}
	$if !ownership ? {
		// Only the local pointer is reassigned; the scopes remain read-only.
		bit := scope_name_bit(name)
		mut scope := unsafe { &Scope(s) }
		for scope != unsafe { nil } {
			if scope.name_mask & bit != 0 {
				i := scope.own_binding_index(name)
				if i >= 0 {
					if scope.module_globals != unsafe { nil } {
						index := scope.module_global_index(name, i, s.module_name)
						if index < 0 {
							scope = scope.parent
							continue
						}
						return scope.types[index]
					}
					return scope.types[i]
				}
			}
			scope = scope.parent
		}
		return none
	}
	mut scope := unsafe { &Scope(s) }
	for scope != unsafe { nil } {
		for i := scope.names.len - 1; i >= 0; i-- {
			if scope.names[i] == name {
				if scope.module_globals != unsafe { nil } {
					index := scope.module_global_index(name, i, s.module_name)
					if index < 0 {
						break
					}
					return scope.types[index]
				}
				return scope.types[i]
			}
		}
		scope = scope.parent
	}
	return none
}

// module_global_index returns `index`, the binding of `name` in this file scope, or, when
// several modules declare a global `name`, the binding of the global of `module_name`, or -1
// when `name` is a function of `module_name` there.
fn (s &Scope) module_global_index(name string, index int, module_name string) int {
	if module_name.len == 0 {
		return index
	}
	if s.module_globals.hidden_by_fn(module_name, name) {
		return -1
	}
	if s.module_globals.names[name] {
		qualified_name := '${module_name}.${name}'
		$if ownership ? {
			// Ownership builds keep the names of a scope only in its list.
			for i := s.names.len - 1; i >= 0; i-- {
				if s.names[i] == qualified_name {
					return i
				}
			}
		} $else {
			qualified := s.own_binding_index(qualified_name)
			if qualified >= 0 {
				return qualified
			}
		}
	}
	return index
}

// lookup_before returns the nearest binding for `name` in the scopes from this one
// up to, but not including, `stop` (the whole chain when `stop` is nil).
@[direct_array_access]
pub fn (s &Scope) lookup_before(name string, stop &Scope) ?Type {
	if name.len == 0 {
		return none
	}
	// Only the local pointer is reassigned; the scopes remain read-only.
	mut scope := unsafe { &Scope(s) }
	$if !ownership ? {
		bit := scope_name_bit(name)
		for scope != unsafe { nil } && voidptr(scope) != voidptr(stop) {
			if scope.name_mask & bit != 0 {
				i := scope.own_binding_index(name)
				if i >= 0 {
					return scope.types[i]
				}
			}
			scope = scope.parent
		}
		return none
	}
	for scope != unsafe { nil } && voidptr(scope) != voidptr(stop) {
		for i := scope.names.len - 1; i >= 0; i-- {
			if scope.names[i] == name {
				return scope.types[i]
			}
		}
		scope = scope.parent
	}
	return none
}

// binds_own reports whether this scope itself, not a parent, binds `name`.
@[inline]
pub fn (s &Scope) binds_own(name string) bool {
	$if !ownership ? {
		if s.name_mask & scope_name_bit(name) == 0 {
			return false
		}
		return s.own_binding_index(name) >= 0
	}
	return name in s.names
}

// lookup_owner returns the nearest scope that owns a visible binding for `name`.
@[direct_array_access]
pub fn (s &Scope) lookup_owner(name string) ?ScopeBindingOwner {
	if name.len == 0 {
		return none
	}
	$if !ownership ? {
		// Only the local pointer is reassigned; the scopes remain read-only.
		bit := scope_name_bit(name)
		mut scope := unsafe { &Scope(s) }
		for scope != unsafe { nil } {
			if scope.name_mask & bit == 0 {
				scope = scope.parent
				continue
			}
			mut i := scope.own_binding_index(name)
			if i >= 0 {
				if scope.module_globals != unsafe { nil } {
					i = scope.module_global_index(name, i, s.module_name)
					if i < 0 {
						scope = scope.parent
						continue
					}
				}
				return ScopeBindingOwner{
					scope:       scope
					index:       i
					lifetime:    scope.lifetime
					name:        name
					storage_key: scope.storage_keys[i]
				}
			}
			scope = scope.parent
		}
		return none
	}
	mut scope := unsafe { &Scope(s) }
	for scope != unsafe { nil } {
		for j := scope.names.len - 1; j >= 0; j-- {
			if scope.names[j] == name {
				i := if scope.module_globals != unsafe { nil } {
					scope.module_global_index(name, j, s.module_name)
				} else {
					j
				}
				if i < 0 {
					break
				}
				return ScopeBindingOwner{
					scope:       scope
					index:       i
					generation:  scope.generations[i]
					lifetime:    scope.lifetime
					storage_key: scope.storage_keys[i]
				}
			}
		}
		scope = scope.parent
	}
	return none
}

// bound_type returns the current type of this binding while its scope is live.
// It returns none after scope reuse or replacement of an ownership-mode binding.
@[inline]
pub fn (owner &ScopeBindingOwner) bound_type() ?Type {
	if owner.scope == unsafe { nil } || owner.lifetime != owner.scope.lifetime
		|| owner.index < 0 || owner.index >= owner.scope.types.len {
		return none
	}
	$if ownership ? {
		if owner.index >= owner.scope.generations.len
			|| owner.scope.generations[owner.index] != owner.generation {
			return none
		}
	} $else {
		if owner.index >= owner.scope.names.len || owner.scope.names[owner.index] != owner.name {
			return none
		}
	}
	return owner.scope.types[owner.index]
}

// storage_key returns a stable key for this binding owner while its scope is live.
pub fn (owner ScopeBindingOwner) storage_key() string {
	if owner.scope == unsafe { nil } || owner.index < 0 {
		return ''
	}
	return owner.storage_key
}

fn scope_binding_storage_key(scope &Scope, lifetime int, index int, generation int) string {
	$if !ownership ? {
		// The name alone would collapse every same-named binding in a
		// function to one storage entry; keep the exact binding identity.
		// Spelled as `${voidptr(scope)}:${lifetime}:${index}`, without the
		// interpolation machinery: every scope binding gets one.
		return scope_binding_storage_key_text(u64(voidptr(scope)), lifetime, index)
	}
	return '${voidptr(scope)}:${lifetime}:${index}:${generation}'
}

// scope_binding_storage_key_text writes the lowercase hex digits of `ptr` (no
// leading zeros, `0` for zero), then `:lifetime:index` in decimal.
@[direct_array_access]
fn scope_binding_storage_key_text(ptr u64, lifetime int, index int) string {
	if lifetime < 0 || index < 0 {
		return '${voidptr(ptr)}:${lifetime}:${index}'
	}
	mut buf := [64]u8{}
	mut n := 0
	mut shift := 60
	for shift > 0 && (ptr >> u64(shift)) & 0xf == 0 {
		shift -= 4
	}
	for shift >= 0 {
		digit := u8((ptr >> u64(shift)) & 0xf)
		buf[n] = if digit < 10 { `0` + digit } else { `a` + digit - 10 }
		n++
		shift -= 4
	}
	buf[n] = `:`
	n++
	n += write_storage_key_decimal(unsafe { &buf[n] }, lifetime)
	buf[n] = `:`
	n++
	n += write_storage_key_decimal(unsafe { &buf[n] }, index)
	// The key owns a standalone allocation, like an interpolated string.
	mut out := unsafe { malloc_noscan(n + 1) }
	unsafe {
		vmemcpy(out, &buf[0], n)
		out[n] = 0
	}
	return unsafe { tos(out, n) }
}

// write_storage_key_decimal writes the decimal digits of `value` (at least 0)
// to `dst`, which has room for 20 bytes, and returns how many it wrote.
@[direct_array_access]
fn write_storage_key_decimal(dst &u8, value int) int {
	mut digits := [20]u8{}
	mut count := 0
	mut rest := value
	for {
		digits[count] = u8(`0` + rest % 10)
		count++
		rest /= 10
		if rest == 0 {
			break
		}
	}
	for i in 0 .. count {
		unsafe {
			dst[i] = digits[count - 1 - i]
		}
	}
	return count
}

// belongs_to_scope reports whether this binding owner was declared directly in `scope`.
pub fn (owner ScopeBindingOwner) belongs_to_scope(scope &Scope) bool {
	return owner.scope != unsafe { nil } && scope != unsafe { nil }
		&& voidptr(owner.scope) == voidptr(scope) && owner.lifetime == scope.lifetime
}

// belongs_to_scope_chain_until reports whether this binding owner was declared
// between `scope` and `stop`, inclusive.
pub fn (owner ScopeBindingOwner) belongs_to_scope_chain_until(scope &Scope, stop &Scope) bool {
	if owner.scope == unsafe { nil } || scope == unsafe { nil } || stop == unsafe { nil } {
		return false
	}
	// Only the local pointer is reassigned; the scopes remain read-only.
	mut cur := unsafe { &Scope(scope) }
	for cur != unsafe { nil } {
		if owner.belongs_to_scope(cur) {
			return true
		}
		if voidptr(cur) == voidptr(stop) {
			return false
		}
		cur = cur.parent
	}
	return false
}

// nearest_binding_owned_by reports whether the nearest visible binding for
// `name` belongs to `owner`.
pub fn (s &Scope) nearest_binding_owned_by(name string, owner ScopeBindingOwner) bool {
	if name.len == 0 || owner.scope == unsafe { nil } || owner.index < 0 {
		return false
	}
	$if !ownership ? {
		bit := scope_name_bit(name)
		mut scope := unsafe { &Scope(s) }
		for scope != unsafe { nil } {
			if scope.name_mask & bit != 0 {
				i := scope.own_binding_index(name)
				if i >= 0 {
					return voidptr(scope) == voidptr(owner.scope)
						&& scope.lifetime == owner.lifetime && i == owner.index
				}
			}
			scope = scope.parent
		}
		return false
	}
	for i := s.names.len - 1; i >= 0; i-- {
		if s.names[i] == name {
			return voidptr(s) == voidptr(owner.scope) && s.lifetime == owner.lifetime
				&& i == owner.index && s.generations[i] == owner.generation
		}
	}
	if s.parent != unsafe { nil } {
		return s.parent.nearest_binding_owned_by(name, owner)
	}
	return false
}

// keep_string returns `text` itself. `arr << s` stores a copy of an addressable
// string `s`; strings are immutable, so pushing `keep_string(s)` stores `s`.
@[inline]
fn keep_string(text string) string {
	return text
}

// insert records or updates a type binding in this scope.
pub fn (mut s Scope) insert(name string, typ Type) {
	_ := s.insert_with_owner(name, typ)
}

// insert_with_owner records or updates a type binding and returns the exact
// binding identity now visible for `name`.
pub fn (mut s Scope) insert_with_owner(name string, typ Type) ScopeBindingOwner {
	$if !ownership ? {
		mut existing := -1
		if s.names.len <= scope_linear_names {
			existing = s.scan_own_binding_index(name)
		} else if i := s.name_indexes[name] {
			existing = i
		}
		if existing >= 0 {
			s.types[existing] = typ
			s.remember_fast_binding(name, existing)
			return ScopeBindingOwner{
				scope:       s
				index:       existing
				lifetime:    s.lifetime
				name:        name
				storage_key: s.storage_keys[existing]
			}
		}
		// Strings are immutable: the binding keeps the caller's name and the
		// fresh key instead of a pushed copy of each.
		s.names << keep_string(name)
		s.types << typ
		s.name_mask |= scope_name_bit(name)
		index := s.names.len - 1
		if index == scope_linear_names {
			for i, bound in s.names {
				s.name_indexes[bound] = i
			}
		} else if index > scope_linear_names {
			s.name_indexes[name] = index
		}
		s.remember_fast_binding(name, index)
		s.storage_keys << scope_binding_storage_key(s, s.lifetime, index, 0)
		return ScopeBindingOwner{
			scope:       s
			index:       index
			lifetime:    s.lifetime
			name:        name
			storage_key: s.storage_keys[index]
		}
	}
	for i := s.names.len - 1; i >= 0; i-- {
		if s.names[i] == name {
			s.types[i] = typ
			s.next_generation++
			s.generations[i] = s.next_generation
			storage_key := scope_binding_storage_key(s, s.lifetime, i, s.generations[i])
			s.storage_keys[i] = storage_key
			return ScopeBindingOwner{
				scope:       s
				index:       i
				generation:  s.generations[i]
				lifetime:    s.lifetime
				storage_key: storage_key
			}
		}
	}
	s.next_generation++
	s.names << name
	s.types << typ
	s.generations << s.next_generation
	index := s.names.len - 1
	storage_key := scope_binding_storage_key(s, s.lifetime, index, s.next_generation)
	s.storage_keys << storage_key
	return ScopeBindingOwner{
		scope:       s
		index:       index
		generation:  s.next_generation
		lifetime:    s.lifetime
		storage_key: storage_key
	}
}

// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module builtin

/*
This is a highly optimized hashmap implementation. It has several traits that
in combination makes it very fast and memory efficient. Here is a short expl-
anation of each trait. After reading this you should have a basic understand-
ing of how it functions:

1. Hash-function: Wyhash. Wyhash is the fastest hash-function for short keys
passing SMHasher, so it was an obvious choice.

2. Open addressing: Robin Hood Hashing. With this method, a hash-collision is
resolved by probing. As opposed to linear probing, Robin Hood hashing has a
simple but clever twist: As new keys are inserted, old keys are shifted arou-
nd in a way such that all keys stay reasonably close to the slot they origin-
ally hash to. A new key may displace a key already inserted if its probe cou-
nt is larger than that of the key at the current position.

3. Memory layout: key-value pairs are stored in a `DenseArray`. This is a dy-
namic array with a very low volume of unused memory, at the cost of more rea-
llocations when inserting elements. It also preserves the order of the key-v-
alues. This array is named `key_values`. Instead of probing a new key-value,
this map probes two 32-bit numbers collectively. The first number has its 8
most significant bits reserved for the probe-count and the remaining 24 bits
are cached bits from the hash which are utilized for faster re-hashing. This
number is often referred to as `meta`. The other 32-bit number is the index
at which the key-value was pushed to in `key_values`. Both of these numbers
are stored in a sparse array `metas`. The `meta`s and `kv_index`s are stored
at even and odd indices, respectively:

metas = [meta, kv_index, 0, 0, meta, kv_index, 0, 0, meta, kv_index, ...]
key_values = [kv, kv, kv, ...]

4. The size of metas is a power of two. This enables the use of bitwise AND
to convert the 64-bit hash to a bucket/index that doesn't overflow metas. If
the size is power of two you can use "hash & (SIZE - 1)" instead of "hash %
SIZE". Modulo is extremely expensive so using '&' is a big performance impro-
vement. The general concern with this approach is that you only make use of
the lower bits of the hash which can cause more collisions. This is solved by
using a well-dispersed hash-function.

5. The hashmap keeps track of the highest probe_count. The trick is to alloc-
ate `extra_metas` > max(probe_count), so you never have to do any bounds-che-
cking since the extra meta memory ensures that a meta will never go beyond
the last index.

6. Cached rehashing. When the `load_factor` of the map exceeds the `max_load_
factor` the size of metas is doubled and all the key-values are "rehashed" to
find the index for their meta's in the new array. Instead of rehashing compl-
etely, it simply uses the cached-hashbits stored in the meta, resulting in
much faster rehashing.
*/
// Number of bits from the hash stored for each entry
const hashbits = 24
// Number of bits from the hash stored for rehashing
const max_cached_hashbits = 16
// Initial log-number of buckets in the hashtable
const init_log_capicity = 5
// Initial number of buckets in the hashtable
const init_capicity = 1 << init_log_capicity
// Maximum load-factor (len / capacity)
const max_load_factor = 0.8
// Initial highest even index in metas
const init_even_index = init_capicity - 2
// Used for incrementing `extra_metas` when max
// probe count is too high, to avoid overflow
const extra_metas_inc = 4
// Bitmask to select all the hashbits
const hash_mask = u32(0x00FFFFFF)
// Used for incrementing the probe-count
const probe_inc = u32(0x01000000)

// DenseArray represents a dynamic array with very low growth factor
struct DenseArray {
	key_bytes   int
	value_bytes int
mut:
	key_noscan   bool = false // keys contain no GC pointers: skip them in mark
	value_noscan bool = false // values contain no GC pointers: skip them in mark
	cap          int
	len          int
	deletes      u32 // count
	// array allocated (with `cap` bytes) on first deletion
	// has non-zero element when key deleted
	all_deleted &u8 = unsafe { nil }
	keys        &u8 = unsafe { nil }
	values      &u8 = unsafe { nil }
}

@[inline]
fn new_dense_array(key_bytes int, value_bytes int) DenseArray {
	cap := 8
	return DenseArray{
		key_bytes:   key_bytes
		value_bytes: value_bytes
		cap:         cap
		len:         0
		deletes:     0
		all_deleted: unsafe { nil }
		keys:        unsafe { malloc(__at_least_one(u64(cap) * u64(key_bytes))) }
		values:      unsafe { malloc(__at_least_one(u64(cap) * u64(value_bytes))) }
	}
}

@[inline]
fn (d &DenseArray) key(i int) voidptr {
	return unsafe { voidptr(d.keys + i * d.key_bytes) }
}

// for cgen
@[inline]
fn (d &DenseArray) value(i int) voidptr {
	return unsafe { voidptr(d.values + i * d.value_bytes) }
}

@[inline]
fn (d &DenseArray) has_index(i int) bool {
	return d.deletes == 0 || unsafe { d.all_deleted[i] } == 0
}

@[inline]
fn (mut d DenseArray) trim_deleted_tail() {
	if d.deletes == 0 {
		return
	}
	for d.len > 0 && unsafe { d.all_deleted[d.len - 1] } != 0 {
		unsafe {
			d.all_deleted[d.len - 1] = 0
		}
		d.deletes--
		d.len--
	}
	if d.deletes == 0 {
		unsafe {
			free(d.all_deleted)
			d.all_deleted = nil
		}
	}
}

// realloc_data_noscan grows a pointer-free buffer on a noscan span: copy the
// old contents into a new block, release the old one. Callers zero the new tail
// when they read it, so the copied region needs no extra zeroing pass.
@[unsafe]
fn realloc_data_noscan(old_data &u8, old_size int, new_size int) &u8 {
	if old_data == unsafe { nil } {
		return unsafe { malloc_noscan(new_size) }
	}
	unsafe {
		new_data := malloc_noscan_uninit(new_size)
		min_size := if old_size < new_size { old_size } else { new_size }
		vmemcpy(new_data, old_data, min_size)
		free(old_data)
		return new_data
	}
}

fn (mut d DenseArray) reserve(n int) {
	if n <= d.cap {
		return
	}
	old_cap := d.cap
	old_key_size := d.key_bytes * old_cap
	old_value_size := d.value_bytes * old_cap
	unsafe {
		if d.key_noscan {
			d.keys = realloc_data_noscan(d.keys, old_key_size, d.key_bytes * n)
		} else {
			old_keys := d.keys
			d.keys = realloc_data(d.keys, old_key_size, d.key_bytes * n)
			$if vgc ? {
				// The old table is garbage: the contents moved. Reclaim the
				// slots now when this thread owns the span instead of
				// floating them to the next collection.
				vgc_free(old_keys)
			}
		}
		// Zero-sized values keep the initial one-byte allocation across growth.
		if d.value_bytes != 0 {
			if d.value_noscan {
				d.values = realloc_data_noscan(d.values, old_value_size, d.value_bytes * n)
			} else {
				old_values := d.values
				d.values = realloc_data(d.values, old_value_size, d.value_bytes * n)
				$if vgc ? {
					vgc_free(old_values)
				}
			}
		}
		if d.deletes != 0 {
			d.all_deleted = realloc_data_noscan(d.all_deleted, old_cap, n)
			vmemset(voidptr(d.all_deleted + d.len), 0, n - d.len)
		}
	}
	// A failed later resize can leave an earlier buffer larger. The committed
	// capacity must stay within every buffer until all of them have grown.
	d.cap = n
}

// Make space to append an element and return index
// The growth-factor is roughly 1.125 `(x + (x >> 3))`
@[inline]
fn (mut d DenseArray) expand() int {
	if d.cap == d.len {
		// The growth work lives in reserve(), which also owns the noscan
		// realloc paths, the eager vgc_free of replaced scan buffers and the
		// committed-cap guard. Keeping it in one place avoids duplicating
		// those ownership rules here.
		d.reserve(d.cap + (d.cap >> 3))
	}
	push_index := d.len
	unsafe {
		if d.deletes != 0 {
			d.all_deleted[push_index] = 0
		}
	}
	d.len++
	return push_index
}

type MapHashFn = fn (voidptr) u64

type MapEqFn = fn (voidptr, voidptr) bool

type MapCloneFn = fn (voidptr, voidptr)

type MapFreeFn = fn (voidptr)

// map is the internal representation of a V `map` type.
pub struct map {
	// Number of bytes of a key
	key_bytes int
	// Number of bytes of a value
	value_bytes int
mut:
	// Highest even index in the hashtable
	even_index u32
	// Number of cached hashbits left for rehashing
	cached_hashbits u8
	// Used for right-shifting out used hashbits
	shift u8
	// Array storing key-values (ordered)
	key_values DenseArray
	// Pointer to meta-data:
	// - Odd indices store kv_index.
	// - Even indices store probe_count and hashbits.
	metas &u32
	// Extra metas that allows for no ranging when incrementing
	// index in the hashmap
	extra_metas     u32
	has_string_keys bool
	hash_fn         MapHashFn
	key_eq_fn       MapEqFn
	clone_fn        MapCloneFn
	free_fn         MapFreeFn
pub mut:
	// Number of key-values currently in the hashmap
	len int
}

@[inline]
fn map_eq_string(a voidptr, b voidptr) bool {
	return fast_string_eq(*unsafe { &string(a) }, *unsafe { &string(b) })
}

@[inline]
fn map_eq_int_1(a voidptr, b voidptr) bool {
	return unsafe { *&u8(a) == *&u8(b) }
}

@[inline]
fn map_eq_int_2(a voidptr, b voidptr) bool {
	return unsafe { *&u16(a) == *&u16(b) }
}

@[inline]
fn map_eq_int_4(a voidptr, b voidptr) bool {
	return unsafe { *&u32(a) == *&u32(b) }
}

@[inline]
fn map_eq_int_8(a voidptr, b voidptr) bool {
	return unsafe { *&u64(a) == *&u64(b) }
}

// A 128-bit key is two u64 halves, so equality is a byte compare. Reading them
// as u64 would need an alignment guarantee the map's key storage does not give.
@[inline]
fn map_eq_int_16(a voidptr, b voidptr) bool {
	return unsafe { vmemcmp(a, b, 16) == 0 }
}

// map_map_eq compares two maps for equality.
// Returns true if both maps have the same keys and associated values.
fn map_map_eq(a map, b map) bool {
	if a.len != b.len {
		return false
	}
	for i := 0; i < a.key_values.len; i++ {
		if !a.key_values.has_index(i) {
			continue
		}
		k := a.key_values.key(i)
		if !b.exists(k) {
			return false
		}
		va := a.key_values.value(i)
		vb := b.get(k, va)
		if unsafe { vmemcmp(va, vb, a.value_bytes) } != 0 {
			return false
		}
	}
	return true
}

// The map takes ownership of the cloned buffer through the copied string header.
@[inline; manualfree]
fn map_clone_string(dest voidptr, pkey voidptr) {
	unsafe {
		s := *&string(pkey)
		cloned := s.clone()
		// Use memcpy for native backend compatibility
		// (*&string(dest)) = cloned doesn't reliably store full struct
		// The destination owns cloned; autofree must not release the transferred key.
		vmemcpy(dest, voidptr(&cloned), sizeof(string))
	}
}

@[inline]
fn map_clone_int_1(dest voidptr, pkey voidptr) {
	unsafe {
		*&u8(dest) = *&u8(pkey)
	}
}

@[inline]
fn map_clone_int_2(dest voidptr, pkey voidptr) {
	unsafe {
		*&u16(dest) = *&u16(pkey)
	}
}

@[inline]
fn map_clone_int_4(dest voidptr, pkey voidptr) {
	unsafe {
		*&u32(dest) = *&u32(pkey)
	}
}

@[inline]
fn map_clone_int_8(dest voidptr, pkey voidptr) {
	unsafe {
		*&u64(dest) = *&u64(pkey)
	}
}

@[inline]
fn map_clone_int_16(dest voidptr, pkey voidptr) {
	unsafe {
		vmemcpy(dest, pkey, 16)
	}
}

@[inline]
fn map_free_string(pkey voidptr) {
	unsafe {
		(*&string(pkey)).free()
	}
}

@[inline]
fn map_free_nop(_ voidptr) {
}

fn new_map_with_dense_array(key_bytes int, value_bytes int, hash_fn MapHashFn, key_eq_fn MapEqFn,
	clone_fn MapCloneFn, free_fn MapFreeFn, key_values DenseArray, metas &u32) map {
	has_string_keys := key_bytes > int(sizeof(voidptr))
	return map{
		key_bytes:       key_bytes
		value_bytes:     value_bytes
		even_index:      init_even_index
		cached_hashbits: max_cached_hashbits
		shift:           init_log_capicity
		key_values:      key_values
		metas:           unsafe { metas }
		extra_metas:     extra_metas_inc
		len:             0
		has_string_keys: has_string_keys
		hash_fn:         hash_fn
		key_eq_fn:       key_eq_fn
		clone_fn:        clone_fn
		free_fn:         free_fn
	}
}

fn new_map(key_bytes int, value_bytes int, hash_fn MapHashFn, key_eq_fn MapEqFn, clone_fn MapCloneFn, free_fn MapFreeFn) map {
	// for now assume anything bigger than a pointer is a string
	has_string_keys := key_bytes > int(sizeof(voidptr))
	// Keep this as a local before returning it. Alpine's x86_64 TCC can leave fields
	// uninitialized when this large nested struct is returned as a compound literal.
	result := map{
		key_bytes:       key_bytes
		value_bytes:     value_bytes
		even_index:      init_even_index
		cached_hashbits: max_cached_hashbits
		shift:           init_log_capicity
		key_values:      DenseArray{ key_bytes: key_bytes, value_bytes: value_bytes }
		metas:           unsafe { nil }
		extra_metas:     extra_metas_inc
		len:             0
		has_string_keys: has_string_keys
		hash_fn:         hash_fn
		key_eq_fn:       key_eq_fn
		clone_fn:        clone_fn
		free_fn:         free_fn
	}
	return result
}

fn new_map_init(hash_fn MapHashFn, key_eq_fn MapEqFn, clone_fn MapCloneFn, free_fn MapFreeFn, n int, key_bytes int,
	value_bytes int, keys voidptr, values voidptr) map {
	mut out := new_map(key_bytes, value_bytes, hash_fn, key_eq_fn, clone_fn, free_fn)
	// TODO: pre-allocate n slots
	mut pkey := &u8(keys)
	mut pval := &u8(values)
	for _ in 0 .. n {
		unsafe {
			out.set(pkey, pval)
			pkey = pkey + key_bytes
			pval = pval + value_bytes
		}
	}
	return out
}

fn new_map_update_init(update &map, n int, key_bytes int, value_bytes int, keys voidptr, values voidptr) map {
	mut out := unsafe { update.clone() }
	mut pkey := &u8(keys)
	mut pval := &u8(values)
	for _ in 0 .. n {
		unsafe {
			out.set(pkey, pval)
			pkey = pkey + key_bytes
			pval = pval + value_bytes
		}
	}
	return out
}

// move moves the map to a new location in memory and resets the old location
// to an empty map with the same key/value operations.
@[manualfree]
pub fn (mut m map) move() map {
	r := *m
	unsafe {
		*m = new_map(r.key_bytes, r.value_bytes, r.hash_fn, r.key_eq_fn, r.clone_fn,
			r.free_fn)
	}
	return r
}

// clear clears the map without deallocating the allocated data.
// It does it by setting the map length to `0`
// Example: mut m := {'abc': 'xyz', 'def': 'aaa'}; m.clear(); assert m.len == 0
pub fn (mut m map) clear() {
	if m.metas == unsafe { nil } {
		return
	}
	unsafe {
		if m.key_values.all_deleted != 0 {
			free(m.key_values.all_deleted)
			m.key_values.all_deleted = nil
		}
		vmemset(m.key_values.keys, 0, m.key_values.key_bytes * m.key_values.cap)
		vmemset(m.metas, 0, sizeof(u32) * (m.even_index + 2 + m.extra_metas))
	}
	m.key_values.len = 0
	m.key_values.deletes = 0
	m.even_index = init_even_index
	m.cached_hashbits = max_cached_hashbits
	m.shift = init_log_capicity
	m.len = 0
}

// keys_equal exposes the standard string comparator to inlining while preserving
// the callback for all other key representations and custom comparators.
@[inline]
fn (m &map) keys_equal(a voidptr, b voidptr) bool {
	if voidptr(m.key_eq_fn) == voidptr(map_eq_string) {
		return map_eq_string(a, b)
	}
	return m.key_eq_fn(a, b)
}

@[inline]
fn (m &map) key_to_index(pkey voidptr) (u32, u32) {
	if voidptr(m.hash_fn) == unsafe { nil } {
		unsafe {
			p := &u64(m)
			prev2 := (&u64(uint(m) - uint(16)))[0]
			prev1 := (&u64(uint(m) - uint(8)))[0]
			panic('map.hash_fn is nil map_ptr=${uint(m)} key_bytes=${m.key_bytes} value_bytes=${m.value_bytes} even_index=${m.even_index} shift=${m.shift} metas=${uint(m.metas)} prev2=${prev2} prev1=${prev1} w0=${p[0]} w1=${p[1]} w2=${p[2]} w3=${p[3]} w4=${p[4]} w5=${p[5]} w6=${p[6]} w7=${p[7]} hash_fn=${uint(voidptr(m.hash_fn))}')
		}
	}
	hash := if voidptr(m.hash_fn) == voidptr(map_hash_string) {
		map_hash_string(pkey)
	} else {
		m.hash_fn(pkey)
	}
	index := hash & m.even_index
	// Valid table growth cannot exhaust the 64-bit hash before the u32 index.
	meta := ((hash >> (m.shift & 63)) & hash_mask) | probe_inc
	return u32(index), u32(meta)
}

@[inline]
fn (m &map) meta_less(_index u32, _metas u32) (u32, u32) {
	mut index := _index
	mut meta := _metas
	for meta < unsafe { m.metas[index] } {
		index += 2
		meta += probe_inc
	}
	return index, meta
}

@[inline]
fn (mut m map) meta_greater(_index u32, _metas u32, kvi u32) {
	mut meta := _metas
	mut index := _index
	mut kv_index := kvi
	for unsafe { m.metas[index] } != 0 {
		if meta > unsafe { m.metas[index] } {
			unsafe {
				tmp_meta := m.metas[index]
				m.metas[index] = meta
				meta = tmp_meta
				tmp_index := m.metas[index + 1]
				m.metas[index + 1] = kv_index
				kv_index = tmp_index
			}
		}
		index += 2
		meta += probe_inc
		// Grow metas if probing is approaching the buffer boundary
		if index + 2 >= m.even_index + 2 + m.extra_metas {
			m.ensure_extra_metas_grow()
		}
	}
	unsafe {
		m.metas[index] = meta
		m.metas[index + 1] = kv_index
	}
	probe_count := (meta >> hashbits) - 1
	m.ensure_extra_metas(probe_count)
}

fn (mut m map) ensure_extra_metas_grow() {
	size_of_u32 := sizeof(u32)
	old_mem_size := (m.even_index + 2 + m.extra_metas)
	m.extra_metas += extra_metas_inc
	mem_size := (m.even_index + 2 + m.extra_metas)
	unsafe {
		x := realloc_data_noscan(byteptr(m.metas), int(size_of_u32 * old_mem_size), int(size_of_u32 * mem_size))
		m.metas = &u32(x)
		vmemset(byteptr(m.metas) + (mem_size - extra_metas_inc) * size_of_u32, 0, int(sizeof(u32) * extra_metas_inc))
	}
}

@[inline]
fn (mut m map) ensure_extra_metas(probe_count u32) {
	if (probe_count << 1) == m.extra_metas {
		size_of_u32 := sizeof(u32)
		old_mem_size := (m.even_index + 2 + m.extra_metas)
		m.extra_metas += extra_metas_inc
		mem_size := (m.even_index + 2 + m.extra_metas)
		unsafe {
			x := realloc_data_noscan(byteptr(m.metas), int(size_of_u32 * old_mem_size), int(size_of_u32 * mem_size))
			m.metas = &u32(x)
			vmemset(byteptr(m.metas) + (mem_size - extra_metas_inc) * size_of_u32, 0, int(sizeof(u32) * extra_metas_inc))
		}
		// Should almost never happen
		if probe_count == 252 {
			panic('Probe overflow')
		}
	}
}

// Insert new element to the map. The element is inserted if its key is
// not equivalent to the key of any other element already in the container.
// If the key already exists, its value is changed to the value of the new element.
@[inline]
fn (mut m map) set(key voidptr, value voidptr) {
	if m.len == 1 && m.key_values.len == 1 && m.keys_equal(key, m.key_values.key(0)) {
		unsafe { vmemcpy(m.key_values.value(0), value, m.value_bytes) }
		return
	}
	m.set_general(key, value)
}

fn (mut m map) set_general(key voidptr, value voidptr) {
	if m.metas == unsafe { nil } {
		// Most compiler bookkeeping maps remain empty. Allocate backing storage
		// only on the first insertion or an explicit reservation.
		m.key_values = new_dense_array(m.key_bytes, m.value_bytes)
		m.metas = unsafe { &u32(vcalloc_noscan(sizeof(u32) * (m.even_index + 2 + m.extra_metas))) }
	}
	// Integer-based load factor check: equivalent to (2*len)/even_index > 0.8
	// which simplifies to 5*len > 2*even_index (avoids float ops broken in ARM64 backend)
	if u32(5) * u32(m.len) > u32(2) * m.even_index {
		m.expand()
	}
	mut index, mut meta := m.key_to_index(key)
	index, meta = m.meta_less(index, meta)
	// While we might have a match
	for meta == unsafe { m.metas[index] } {
		kv_index := int(unsafe { m.metas[index + 1] })
		pkey := unsafe { m.key_values.key(kv_index) }
		if m.keys_equal(key, pkey) {
			unsafe {
				pval := m.key_values.value(kv_index)
				vmemcpy(pval, value, m.value_bytes)
			}
			return
		}
		index += 2
		meta += probe_inc
	}
	kv_index := m.key_values.expand()
	unsafe {
		pkey := m.key_values.key(kv_index)
		pvalue := m.key_values.value(kv_index)
		m.clone_fn(pkey, key)
		vmemcpy(pvalue, value, m.value_bytes)
	}
	m.meta_greater(index, meta, u32(kv_index))
	m.len++
}

// try_put stores `value` under `key`, but only when the map can do it without
// growing or rehashing its own storage. Updating a key that already exists always
// succeeds, even at full capacity. Inserting a new key succeeds only when the
// dense key/value storage and the metadata table both have a free slot. It
// returns false and leaves the map unchanged otherwise. The map's storage never
// grows, but like any insertion, a new string key is still cloned by the map.
pub fn (mut m map) try_put(key voidptr, value voidptr) bool {
	if m.metas == unsafe { nil } {
		return false
	}
	mut index, mut meta := m.key_to_index(key)
	index, meta = m.meta_less(index, meta)
	for meta == unsafe { m.metas[index] } {
		kv_index := int(unsafe { m.metas[index + 1] })
		pkey := unsafe { m.key_values.key(kv_index) }
		if m.keys_equal(key, pkey) {
			unsafe {
				pval := m.key_values.value(kv_index)
				vmemcpy(pval, value, m.value_bytes)
			}
			return true
		}
		index += 2
		meta += probe_inc
	}
	// A new key would make set_general() expand the metadata table.
	if u32(5) * u32(m.len) > u32(2) * m.even_index {
		return false
	}
	if m.key_values.len >= m.key_values.cap {
		return false
	}
	// meta_greater() shifts entries up to the first free slot, and may grow the
	// metadata tail. Find that slot first, so a refusal leaves the map untouched.
	mut free_index := index
	mut free_meta := meta
	for unsafe { m.metas[free_index] } != 0 {
		resident := unsafe { m.metas[free_index] }
		if free_meta > resident {
			free_meta = resident
		}
		free_index += 2
		free_meta += probe_inc
	}
	if free_index >= m.even_index + m.extra_metas {
		return false
	}
	if ((free_meta >> hashbits) - 1) << 1 == m.extra_metas {
		return false
	}
	kv_index := m.key_values.expand()
	unsafe {
		pkey := m.key_values.key(kv_index)
		pvalue := m.key_values.value(kv_index)
		m.clone_fn(pkey, key)
		vmemcpy(pvalue, value, m.value_bytes)
	}
	m.meta_greater(index, meta, u32(kv_index))
	m.len++
	return true
}

// Doubles the size of the hashmap
fn (mut m map) expand() {
	old_cap := m.even_index
	m.even_index = ((m.even_index + 2) << 1) - 2
	// Check if any hashbits are left
	if m.cached_hashbits == 0 {
		m.shift += max_cached_hashbits
		m.cached_hashbits = max_cached_hashbits
		m.rehash()
	} else {
		m.cached_rehash(old_cap)
		m.cached_hashbits--
	}
}

// rehash reconstructs the hash table.
// All the elements in the container are rearranged according
// to their hash value into the newly sized key-value container.
// Rehashes are performed when the load_factor is going to surpass
// the max_load_factor in an operation.
fn (mut m map) rehash() {
	meta_bytes := sizeof(u32) * (m.even_index + 2 + m.extra_metas)
	m.reserve_metas(meta_bytes)
}

fn (mut m map) reserve_metas(meta_bytes u32) {
	unsafe {
		// The table is rebuilt from scratch below, so the old contents are
		// garbage: drop them instead of copying (v_realloc cannot preserve
		// unknown-size blocks under -prealloc; use realloc_data when content
		// matters) and zero the fresh noscan table in one go. Keep the nil
		// guard on a nonempty request before the zeroed table reaches the
		// rebuild loop.
		free(m.metas)
		fresh := vcalloc_noscan(int(meta_bytes))
		if isnil(fresh) && meta_bytes > 0 {
			_memory_panic(@FN, int(meta_bytes))
		}
		m.metas = &u32(fresh)
	}
	for i := 0; i < m.key_values.len; i++ {
		if !m.key_values.has_index(i) {
			continue
		}
		pkey := unsafe { m.key_values.key(i) }
		mut index, mut meta := m.key_to_index(pkey)
		index, meta = m.meta_less(index, meta)
		m.meta_greater(index, meta, u32(i))
	}
}

// reserve_growth_fits reports whether the metadata table can still double
// from `index`: its byte size must fit both the u32 intermediate of
// `meta_bytes` and the signed int accepted by the allocator.
fn (m &map) reserve_growth_fits(index u32) bool {
	max_meta_bytes := if u64(max_int) < u64(max_u32) { u64(max_int) } else { u64(max_u32) }
	max_slots := max_meta_bytes / u64(sizeof(u32))
	return u64(index) * 2 + 4 + u64(m.extra_metas) <= max_slots
}

// reserve ensures that the map can store at least `n` entries without rehashing.
pub fn (mut m map) reserve(n u32) {
	if m.len == 0 {
		old_index := m.even_index
		for u64(n) * 5 > u64(m.even_index) * 2 {
			// Without this guard the even index wraps at 0xfffffffe and the
			// loop never reaches the allocation below.
			if !m.reserve_growth_fits(m.even_index) {
				panic('map.reserve: the metadata table cannot hold ${n} entries')
			}
			m.even_index = ((m.even_index + 2) << 1) - 2
			if m.cached_hashbits == 0 {
				m.shift += max_cached_hashbits
				m.cached_hashbits = max_cached_hashbits
			} else {
				m.cached_hashbits--
			}
		}
		if m.even_index != old_index || (n > 0 && m.metas == unsafe { nil }) {
			// Empty maps have no entries to rehash. Allocate the final metadata
			// table once instead of zeroing every intermediate doubled table.
			meta_bytes := sizeof(u32) * (m.even_index + 2 + m.extra_metas)
			unsafe {
				free(m.metas)
				m.metas = &u32(vcalloc_noscan(meta_bytes))
			}
		}
	} else {
		for u64(n) * 5 > u64(m.even_index) * 2 {
			if !m.reserve_growth_fits(m.even_index) {
				panic('map.reserve: the metadata table cannot hold ${n} entries')
			}
			m.expand()
		}
	}
	dense_cap := u64(n) + u64(m.key_values.deletes)
	if dense_cap > u64(max_int) {
		panic('map.reserve: max_int will be exceeded')
	}
	// DenseArray's geometric growth starts at eight slots.
	if dense_cap > 0 && dense_cap < 8 {
		m.key_values.reserve(8)
	} else {
		m.key_values.reserve(int(dense_cap))
	}
}

// cached_rehashd works like rehash. However, instead of rehashing the
// key completely, it uses the bits cached in `metas`.
fn (mut m map) cached_rehash(old_cap u32) {
	old_metas := m.metas
	metasize := int(sizeof(u32) * (m.even_index + 2 + m.extra_metas))
	m.metas = unsafe { &u32(vcalloc(metasize)) }
	old_extra_metas := m.extra_metas
	for i := u32(0); i <= old_cap + old_extra_metas; i += 2 {
		if unsafe { old_metas[i] } == 0 {
			continue
		}
		old_meta := unsafe { old_metas[i] }
		old_probe_count := ((old_meta >> hashbits) - 1) << 1
		old_index := (i - old_probe_count) & (m.even_index >> 1)
		mut index := (old_index | (old_meta << m.shift)) & m.even_index
		mut meta := (old_meta & hash_mask) | probe_inc
		kv_index := unsafe { old_metas[i + 1] }
		index, meta = m.meta_less(index, meta)
		m.meta_greater(index, meta, kv_index)
	}
	unsafe { free(old_metas) }
}

// get_and_set is used for assignment operators. If the argument-key
// does not exist in the map, it's added to the map along with the zero/default value.
// If the key exists, its respective value is returned.
fn (mut m map) get_and_set(key voidptr, zero voidptr) voidptr {
	if m.metas == unsafe { nil } {
		m.set(key, zero)
	}
	for {
		mut index, mut meta := m.key_to_index(key)
		for {
			if meta == unsafe { m.metas[index] } {
				kv_index := int(unsafe { m.metas[index + 1] })
				pkey := unsafe { m.key_values.key(kv_index) }
				if m.keys_equal(key, pkey) {
					pval := unsafe { m.key_values.value(kv_index) }
					return unsafe { &u8(pval) }
				}
			}
			index += 2
			meta += probe_inc
			if meta > unsafe { m.metas[index] } {
				break
			}
		}
		// Key not found, insert key with zero-value
		m.set(key, zero)
	}
	return unsafe { nil }
}

// At most two dense slots cost less to compare than to hash and probe.
// Tombstones are checked even when only one live mapping remains.
@[inline]
fn (m &map) small_key_index(key voidptr) int {
	for i in 0 .. m.key_values.len {
		if m.key_values.has_index(i) && m.keys_equal(key, m.key_values.key(i)) {
			return i
		}
	}
	return -1
}

// If `key` matches the key of an element in the container,
// the method returns a reference to its mapped value.
// If not, a zero/default value is returned.
@[inline]
fn (m &map) get(key voidptr, zero voidptr) voidptr {
	if m.len == 0 {
		return zero
	}
	if m.key_values.len == 1 {
		if m.keys_equal(key, m.key_values.key(0)) {
			return m.key_values.value(0)
		}
		return zero
	}
	return m.get_nonempty(key, zero)
}

@[inline]
fn (m &map) get_nonempty(key voidptr, zero voidptr) voidptr {
	if m.key_values.len <= 2 {
		i := m.small_key_index(key)
		if i >= 0 {
			return m.key_values.value(i)
		}
		return zero
	}
	mut index, mut meta := m.key_to_index(key)
	for {
		stored_meta := unsafe { m.metas[index] }
		if meta == stored_meta {
			kv_index := int(unsafe { m.metas[index + 1] })
			pkey := unsafe { m.key_values.key(kv_index) }
			if m.keys_equal(key, pkey) {
				pval := unsafe { m.key_values.value(kv_index) }
				return unsafe { &u8(pval) }
			}
		} else if meta > stored_meta {
			break
		}
		index += 2
		meta += probe_inc
	}
	return zero
}

// If `key` matches the key of an element in the container,
// the method returns a reference to its mapped value.
// If not, a zero pointer is returned.
// This is used in `x := m['key'] or { ... }`
@[inline]
fn (m &map) get_check(key voidptr) voidptr {
	if m.len == 0 {
		return 0
	}
	if m.key_values.len == 1 {
		if m.keys_equal(key, m.key_values.key(0)) {
			return m.key_values.value(0)
		}
		return 0
	}
	return m.get_check_nonempty(key)
}

@[inline]
fn (m &map) get_check_nonempty(key voidptr) voidptr {
	if m.key_values.len <= 2 {
		i := m.small_key_index(key)
		if i >= 0 {
			return m.key_values.value(i)
		}
		return 0
	}
	mut index, mut meta := m.key_to_index(key)
	for {
		stored_meta := unsafe { m.metas[index] }
		if meta == stored_meta {
			kv_index := int(unsafe { m.metas[index + 1] })
			pkey := unsafe { m.key_values.key(kv_index) }
			if m.keys_equal(key, pkey) {
				pval := unsafe { m.key_values.value(kv_index) }
				return unsafe { &u8(pval) }
			}
		} else if meta > stored_meta {
			break
		}
		index += 2
		meta += probe_inc
	}
	return 0
}

// If `key` matches the key of an element in the container,
// the method returns a reference to the stored key.
// If not, a zero pointer is returned.
@[inline]
fn (m &map) get_key_check(key voidptr) voidptr {
	if m.len == 0 {
		return 0
	}
	if m.key_values.len == 1 {
		if m.keys_equal(key, m.key_values.key(0)) {
			return m.key_values.key(0)
		}
		return 0
	}
	return m.get_key_check_nonempty(key)
}

@[inline]
fn (m &map) get_key_check_nonempty(key voidptr) voidptr {
	if m.key_values.len <= 2 {
		i := m.small_key_index(key)
		if i >= 0 {
			return m.key_values.key(i)
		}
		return 0
	}
	mut index, mut meta := m.key_to_index(key)
	for {
		stored_meta := unsafe { m.metas[index] }
		if meta == stored_meta {
			kv_index := int(unsafe { m.metas[index + 1] })
			pkey := unsafe { m.key_values.key(kv_index) }
			if m.keys_equal(key, pkey) {
				return unsafe { &u8(pkey) }
			}
		} else if meta > stored_meta {
			break
		}
		index += 2
		meta += probe_inc
	}
	return 0
}

// Checks whether a particular key exists in the map.
@[inline]
fn (m &map) exists(key voidptr) bool {
	if m.len == 0 {
		return false
	}
	if m.key_values.len == 1 {
		if m.keys_equal(key, m.key_values.key(0)) {
			return true
		}
		return false
	}
	return m.exists_nonempty(key)
}

@[inline]
fn (m &map) exists_nonempty(key voidptr) bool {
	if m.key_values.len <= 2 {
		i := m.small_key_index(key)
		if i >= 0 {
			return true
		}
		return false
	}
	mut index, mut meta := m.key_to_index(key)
	for {
		stored_meta := unsafe { m.metas[index] }
		if meta == stored_meta {
			kv_index := int(unsafe { m.metas[index + 1] })
			pkey := unsafe { m.key_values.key(kv_index) }
			if m.keys_equal(key, pkey) {
				return true
			}
		} else if meta > stored_meta {
			break
		}
		index += 2
		meta += probe_inc
	}
	return false
}

@[inline]
fn (mut d DenseArray) delete(i int) {
	if i == d.len - 1 {
		d.len--
		d.trim_deleted_tail()
		return
	}
	if d.deletes == 0 {
		bitmap := vcalloc(d.cap)
		if isnil(bitmap) {
			_memory_panic('map.delete', d.cap)
		}
		d.all_deleted = bitmap
	}
	d.deletes++
	unsafe {
		d.all_deleted[i] = 1
	}
}

// delete removes the mapping of a particular key from the map. Compaction
// prepares replacement storage before removing the key.
@[unsafe]
pub fn (mut m map) delete(key voidptr) {
	if m.len == 0 {
		return
	}
	mut index, mut meta := m.key_to_index(key)
	index, meta = m.meta_less(index, meta)
	// Perform backwards shifting
	for meta == unsafe { m.metas[index] } {
		kv_index := int(unsafe { m.metas[index + 1] })
		pkey := unsafe { m.key_values.key(kv_index) }
		if m.keys_equal(key, pkey) {
			if m.key_values.compacts_after_delete(kv_index) {
				m.delete_compacted(kv_index)
				return
			}
			// The first interior deletion can allocate its bitmap. Commit the dense
			// deletion before changing the sparse table or the public count.
			m.key_values.delete(kv_index)
			for (unsafe { m.metas[index + 2] } >> hashbits) > 1 {
				unsafe {
					m.metas[index] = m.metas[index + 2] - probe_inc
					m.metas[index + 1] = m.metas[index + 3]
				}
				index += 2
			}
			m.len--
			unsafe {
				m.metas[index] = 0
				m.free_fn(pkey)
				// Mark key as deleted
				vmemset(pkey, 0, m.key_bytes)
				// Deleted values must not keep their former pointees reachable by the GC.
				vmemset(m.key_values.value(kv_index), 0, m.value_bytes)
			}
			return
		}
		index += 2
		meta += probe_inc
	}
}

// keys returns all keys in the map.
pub fn (m &map) keys() array {
	mut keys := __new_array(m.len, 0, m.key_bytes)
	mut item := unsafe { &u8(keys.data) }
	if m.key_values.deletes == 0 {
		for i := 0; i < m.key_values.len; i++ {
			unsafe {
				pkey := m.key_values.key(i)
				m.clone_fn(item, pkey)
				item = item + m.key_bytes
			}
		}
		return keys
	}
	for i := 0; i < m.key_values.len; i++ {
		if !m.key_values.has_index(i) {
			continue
		}
		unsafe {
			pkey := m.key_values.key(i)
			m.clone_fn(item, pkey)
			item = item + m.key_bytes
		}
	}
	return keys
}

// values returns all values in the map.
pub fn (m &map) values() array {
	mut values := __new_array(m.len, 0, m.value_bytes)
	if m.len == 0 {
		return values
	}
	mut item := unsafe { &u8(values.data) }

	if m.key_values.deletes == 0 {
		unsafe {
			vmemcpy(item, m.key_values.values, m.value_bytes * m.key_values.len)
		}
		return values
	}

	for i := 0; i < m.key_values.len; i++ {
		if !m.key_values.has_index(i) {
			continue
		}
		unsafe {
			pvalue := m.key_values.value(i)
			vmemcpy(item, pvalue, m.value_bytes)
			item = item + m.value_bytes
		}
	}
	return values
}

// warning: only copies keys, does not clone
@[unsafe]
fn (d &DenseArray) clone() DenseArray {
	res := DenseArray{
		key_bytes:    d.key_bytes
		value_bytes:  d.value_bytes
		key_noscan:   d.key_noscan
		value_noscan: d.value_noscan
		cap:          d.cap
		len:          d.len
		deletes:      d.deletes
		all_deleted:  unsafe { nil }
		values:       unsafe { nil }
		keys:         unsafe { nil }
	}
	unsafe {
		if d.deletes != 0 {
			res.all_deleted = memdup_noscan(d.all_deleted, d.cap)
		}
		if d.key_noscan {
			res.keys = memdup_noscan(d.keys, d.cap * d.key_bytes)
		} else {
			res.keys = memdup(d.keys, d.cap * d.key_bytes)
		}
		if d.value_noscan {
			res.values = memdup_noscan(d.values, d.cap * d.value_bytes)
		} else {
			res.values = memdup(d.values, d.cap * d.value_bytes)
		}
	}
	return res
}

// clone returns a clone of the `map`.
@[unsafe]
pub fn (m &map) clone() map {
	if m.metas == unsafe { nil } {
		mut out := new_map(m.key_bytes, m.value_bytes, m.hash_fn, m.key_eq_fn, m.clone_fn,
			m.free_fn)
		out.key_values.key_noscan = m.key_values.key_noscan
		out.key_values.value_noscan = m.key_values.value_noscan
		return out
	}
	metasize := int(sizeof(u32) * (m.even_index + 2 + m.extra_metas))
	res := map{
		key_bytes:       m.key_bytes
		value_bytes:     m.value_bytes
		even_index:      m.even_index
		cached_hashbits: m.cached_hashbits
		shift:           m.shift
		key_values:      unsafe { m.key_values.clone() }
		metas:           unsafe { &u32(malloc_noscan(metasize)) }
		extra_metas:     m.extra_metas
		len:             m.len
		has_string_keys: m.has_string_keys
		hash_fn:         m.hash_fn
		key_eq_fn:       m.key_eq_fn
		clone_fn:        m.clone_fn
		free_fn:         m.free_fn
	}
	unsafe { vmemcpy(res.metas, m.metas, metasize) }
	if !m.has_string_keys {
		return res
	}
	// clone keys
	for i in 0 .. m.key_values.len {
		if !m.key_values.has_index(i) {
			continue
		}
		m.clone_fn(res.key_values.key(i), m.key_values.key(i))
	}
	return res
}

// map_clone_sharing_keys stores at `dest` a copy of the map at `src`. This
// backend clones every key.
@[unsafe]
pub fn map_clone_sharing_keys(dest voidptr, src voidptr) {
	source := unsafe { &map(src) }
	unsafe {
		*(&map(dest)) = source.clone()
	}
}

// free releases all memory resources occupied by the `map`.
@[unsafe]
pub fn (m &map) free() {
	unsafe { free(m.metas) }
	unsafe {
		m.metas = nil
	}
	if m.key_values.deletes == 0 {
		for i := 0; i < m.key_values.len; i++ {
			unsafe {
				pkey := m.key_values.key(i)
				m.free_fn(pkey)
				vmemset(pkey, 0, m.key_bytes)
			}
		}
	} else {
		for i := 0; i < m.key_values.len; i++ {
			if !m.key_values.has_index(i) {
				continue
			}
			unsafe {
				pkey := m.key_values.key(i)
				m.free_fn(pkey)
				vmemset(pkey, 0, m.key_bytes)
			}
		}
	}
	unsafe {
		if m.key_values.all_deleted != nil {
			free(m.key_values.all_deleted)
			m.key_values.all_deleted = nil
		}
		if m.key_values.keys != nil {
			free(m.key_values.keys)
			m.key_values.keys = nil
		}
		if m.key_values.values != nil {
			free(m.key_values.values)
			m.key_values.values = nil
		}
		// TODO: the next lines assume that callback functions are static and independent from each particular
		// map instance. Closures may invalidate that assumption, so revisit when RC for closures works.
		m.hash_fn = nil
		m.key_eq_fn = nil
		m.clone_fn = nil
		m.free_fn = nil
		m.key_values.cap = 0
		m.key_values.len = 0
		m.key_values.deletes = 0
		m.even_index = 0
		m.cached_hashbits = 0
		m.shift = 0
		m.extra_metas = 0
		m.has_string_keys = false
		m.len = 0
	}
}

// Reserve every replacement before removing the key. A denied compaction
// leaves both lookup and insertion order unchanged and may be retried.
fn (mut m map) delete_compacted(index int) {
	storage := m.key_values.compacted_without(index)
	mut staged := map{ ...m, key_values: storage, metas: unsafe { nil } }
	mut committed := false
	defer {
		if !committed {
			unsafe {
				staged.key_values.free_storage()
				free(staged.metas)
			}
		}
	}
	staged.rehash()
	old_storage := m.key_values
	old_metas := m.metas
	m.key_values = staged.key_values
	m.metas = staged.metas
	m.extra_metas = staged.extra_metas
	m.len--
	committed = true
	unsafe {
		m.free_fn(old_storage.key(index))
		old_storage.free_storage()
		free(old_metas)
	}
}

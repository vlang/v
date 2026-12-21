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
	cap             int
	len             int
	deletes         u32 // count
	key_alignment   u8
	value_alignment u8
	// Set by the noscan map constructors; they share the padding before `all_deleted`.
	key_noscan   bool // keys contain no GC pointers: skip them in mark
	value_noscan bool // values contain no GC pointers: skip them in mark
	// array allocated (with `cap` bytes) on first deletion
	// has non-zero element when key deleted
	all_deleted &u8 = unsafe { nil }
	keys        &u8 = unsafe { nil }
	values      &u8 = unsafe { nil }
}

@[inline]
fn new_dense_array(key_bytes int, value_bytes int, key_alignment u8, value_alignment u8) DenseArray {
	cap := 8
	return DenseArray{
		key_bytes:       key_bytes
		value_bytes:     value_bytes
		key_alignment:   key_alignment
		value_alignment: value_alignment
		cap:             cap
		len:             0
		deletes:         0
		all_deleted:     unsafe { nil }
		keys:            dense_array_allocate(u64(cap) * u64(key_bytes), key_alignment)
		values:          dense_array_allocate(u64(cap) * u64(value_bytes), value_alignment)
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

fn (mut d DenseArray) reserve(n int) {
	if n <= d.cap {
		return
	}
	old_cap := d.cap
	old_key_size := d.key_bytes * old_cap
	old_value_size := d.value_bytes * old_cap
	unsafe {
		d.keys = dense_array_resize(d.keys, old_key_size, d.key_bytes * n, d.key_alignment)
		// Zero-sized values retain their initial one-byte allocation across growth.
		if d.value_bytes != 0 || d.values == nil {
			d.values = dense_array_resize(d.values, old_value_size, d.value_bytes * n, d.value_alignment)
		}
		if d.deletes != 0 {
			d.all_deleted = realloc_data(d.all_deleted, old_cap, n)
			vmemset(voidptr(d.all_deleted + d.len), 0, n - d.len)
		}
	}
	// A failed later resize can leave an earlier buffer larger. The committed
	// capacity must stay within every buffer until all of them have grown.
	d.cap = n
}

// Make space to append an element and return index
// Preallocated arenas retain old buffers, so doubling bounds their cumulative
// storage and copying. Other allocators use the compact 1.125 growth factor.
@[inline]
fn (mut d DenseArray) reserve_slot() {
	if d.cap == d.len {
		mut growth := d.cap >> 3
		$if prealloc {
			growth = d.cap
		}
		d.reserve(d.cap + int_max(1, growth))
	}
}

@[inline]
fn (mut d DenseArray) expand() int {
	d.reserve_slot()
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

// VMapData contains the internal state of a V `map` type.
struct VMapData {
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
	// Callback tags occupy existing padding and preserve custom hash/equality independently.
	hash_kind u8
	eq_kind   u8
	// Array storing key-values (ordered)
	key_values DenseArray
	// Pointer to meta-data:
	// - Odd indices store kv_index.
	// - Even indices store probe_count and hashbits.
	metas &u32
	// Extra metas that allows for no ranging when incrementing
	// index in the hashmap
	extra_metas u32
	hash_fn     MapHashFn
	key_eq_fn   MapEqFn
	clone_fn    MapCloneFn
	free_fn     MapFreeFn
	// Number of key-values currently in the hashmap
	count int
	// Conservative residues of cloned standard string keys; deletions retain a superset.
	string_length_bits u64
	string_first_bits  u64
}

// map is the pointer-sized internal representation of a V `map` type.
pub struct map {
mut:
	data &VMapData = unsafe { nil }
}

// map_empty_data keeps freed maps readable without retaining their allocated header.
__global map_empty_data = VMapData{
	metas: unsafe { nil }
}

@[inline]
fn map_eq_string(a voidptr, b voidptr) bool {
	$if native ? {
		// Both arguments point to string keys. Read their fields in place to
		// avoid passing two full string descriptors through the native ABI.
		left := unsafe { &string(a) }
		right := unsafe { &string(b) }
		if left.len != right.len {
			return false
		}
		if left.len == 0 {
			return true
		}
		return string_bytes_equal(left.str, right.str, left.len)
	} $else {
		return fast_string_eq(*unsafe { &string(a) }, *unsafe { &string(b) })
	}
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
	if a.data.count != b.data.count {
		return false
	}
	for i := 0; i < a.data.key_values.len; i++ {
		if !a.data.key_values.has_index(i) {
			continue
		}
		k := a.data.key_values.key(i)
		if !b.data.exists(k) {
			return false
		}
		va := a.data.key_values.value(i)
		vb := b.data.get(k, va)
		if unsafe { vmemcmp(va, vb, a.data.value_bytes) } != 0 {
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

// Classify once when constructing the map; zero preserves custom callbacks.
@[inline]
fn map_hash_kind(callback MapHashFn) u8 {
	return if voidptr(callback) == voidptr(map_hash_string) {
		u8(1)
	} else if voidptr(callback) == voidptr(map_hash_int_4) {
		u8(4)
	} else if voidptr(callback) == voidptr(map_hash_int_8) {
		u8(8)
	} else {
		u8(0)
	}
}

@[inline]
fn map_eq_kind(callback MapEqFn) u8 {
	return if voidptr(callback) == voidptr(map_eq_string) {
		u8(1)
	} else if voidptr(callback) == voidptr(map_eq_int_4) {
		u8(4)
	} else if voidptr(callback) == voidptr(map_eq_int_8) {
		u8(8)
	} else {
		u8(0)
	}
}

// The extra bit enables the filter without repeating callback comparisons on reads.
// A custom clone is excluded because it can change the stored string bytes.
@[inline]
fn map_length_filter_eq_kind(hash_fn MapHashFn, key_eq_fn MapEqFn, clone_fn MapCloneFn) u8 {
	kind := map_eq_kind(key_eq_fn)
	if kind == 1 && voidptr(hash_fn) == voidptr(map_hash_string)
		&& voidptr(clone_fn) == voidptr(map_clone_string) {
		return kind | u8(16)
	}
	return kind
}

@[inline]
fn map_string_length_bit(key voidptr) u64 {
	return u64(1) << (u32(unsafe { (&string(key)).len }) & u32(63))
}

@[inline]
fn map_string_first_bit(key voidptr) u64 {
	value := unsafe { &string(key) }
	first := if value.len == 0 { u8(0) } else { unsafe { value.str[0] } }
	return u64(1) << (u32(first) & u32(63))
}

@[inline]
fn (m &VMapData) rejects_string_key(key voidptr) bool {
	return m.eq_kind & 16 != 0
		&& (m.string_length_bits & map_string_length_bit(key) == 0
			|| m.string_first_bits & map_string_first_bit(key) == 0)
}

@[inline]
fn (mut m VMapData) remember_string_key(key voidptr) {
	if m.eq_kind & 16 == 0 {
		return
	}
	m.string_length_bits |= map_string_length_bit(key)
	m.string_first_bits |= map_string_first_bit(key)
	if m.string_length_bits == u64(0xffffffffffffffff)
		&& m.string_first_bits == u64(0xffffffffffffffff) {
		// Neither saturated filter can reject another lookup until clear.
		m.eq_kind &= u8(0xef)
	}
}

fn new_map_data(key_bytes int, value_bytes int, hash_fn MapHashFn, key_eq_fn MapEqFn, clone_fn MapCloneFn,
	free_fn MapFreeFn) &VMapData {
	// Arenas retain old metadata slabs, so reserve a modest probe tail before
	// insertion instead of repeatedly copying the slab to add four entries.
	mut initial_extra_metas := u32(extra_metas_inc)
	$if prealloc {
		initial_extra_metas = 32
	}
	return &VMapData{
		key_bytes:       key_bytes
		value_bytes:     value_bytes
		even_index:      init_even_index
		cached_hashbits: max_cached_hashbits
		shift:           init_log_capicity
		hash_kind:       map_hash_kind(hash_fn)
		eq_kind:         map_length_filter_eq_kind(hash_fn, key_eq_fn, clone_fn)
		key_values:      DenseArray{ key_bytes: key_bytes, value_bytes: value_bytes }
		metas:           unsafe { nil }
		extra_metas:     initial_extra_metas
		count:           0
		hash_fn:         hash_fn
		key_eq_fn:       key_eq_fn
		clone_fn:        clone_fn
		free_fn:         free_fn
	}
}

fn new_map_with_dense_array(key_bytes int, value_bytes int, hash_fn MapHashFn, key_eq_fn MapEqFn,
	clone_fn MapCloneFn, free_fn MapFreeFn, key_values DenseArray, metas &u32) map {
	mut data := &VMapData{
		key_bytes:       key_bytes
		value_bytes:     value_bytes
		even_index:      init_even_index
		cached_hashbits: max_cached_hashbits
		shift:           init_log_capicity
		hash_kind:       map_hash_kind(hash_fn)
		eq_kind:         map_length_filter_eq_kind(hash_fn, key_eq_fn, clone_fn)
		key_values:      key_values
		metas:           unsafe { metas }
		extra_metas:     extra_metas_inc
		count:           0
		hash_fn:         hash_fn
		key_eq_fn:       key_eq_fn
		clone_fn:        clone_fn
		free_fn:         free_fn
	}
	if data.eq_kind & 16 != 0 {
		for i in 0 .. key_values.len {
			if key_values.has_index(i) {
				data.remember_string_key(key_values.key(i))
			}
		}
	}
	return map{ data: data }
}

fn new_map(key_bytes int, value_bytes int, hash_fn MapHashFn, key_eq_fn MapEqFn, clone_fn MapCloneFn, free_fn MapFreeFn) map {
	return map{
		data: new_map_data(key_bytes, value_bytes, hash_fn, key_eq_fn, clone_fn, free_fn)
	}
}

fn new_map_aligned(key_bytes int, value_bytes int, hash_fn MapHashFn, key_eq_fn MapEqFn,
	clone_fn MapCloneFn, free_fn MapFreeFn, key_alignment uint, value_alignment uint) map {
	mut result := new_map(key_bytes, value_bytes, hash_fn, key_eq_fn, clone_fn, free_fn)
	result.data.key_values.key_alignment = data_alignment_exponent(key_alignment)
	result.data.key_values.value_alignment = data_alignment_exponent(value_alignment)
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
// to an empty map.
// The existing storage is transferred without cloning, including with -autofree.
@[manualfree]
pub fn (mut m map) move() map {
	// Assign the header directly because copying *m under -autofree clones the map.
	r := map{ data: m.data }
	if m.data == unsafe { nil } || m.data == &map_empty_data {
		m.data = &map_empty_data
	} else {
		m.data = new_map_data(m.data.key_bytes, m.data.value_bytes, m.data.hash_fn, m.data.key_eq_fn, m.data.clone_fn, m.data.free_fn)
		m.data.key_values.key_alignment = r.data.key_values.key_alignment
		m.data.key_values.value_alignment = r.data.key_values.value_alignment
	}
	return r
}

// clear clears the map without deallocating the allocated data.
// It does it by setting the map length to `0`
// Example: mut m := {'abc': 'xyz', 'def': 'aaa'}; m.clear(); assert m.len == 0
pub fn (mut m map) clear() {
	m.data.clear()
}

fn (mut m VMapData) clear() {
	if m.metas == unsafe { nil } {
		return
	}
	m.string_length_bits = 0
	m.string_first_bits = 0
	m.eq_kind = map_length_filter_eq_kind(m.hash_fn, m.key_eq_fn, m.clone_fn)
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
	m.count = 0
}

// panic_nil_map_hash_fn reports a corrupted map header. It is kept out of line
// so the diagnostic's string building does not stop key_to_index, which runs on
// every map access, from being inlined.
@[noinline]
fn (m &VMapData) panic_nil_map_hash_fn() {
	unsafe {
		p := &u64(m)
		prev2 := (&u64(uint(m) - uint(16)))[0]
		prev1 := (&u64(uint(m) - uint(8)))[0]
		panic('map.hash_fn is nil map_ptr=${uint(m)} key_bytes=${m.key_bytes} value_bytes=${m.value_bytes} even_index=${m.even_index} shift=${m.shift} metas=${uint(m.metas)} prev2=${prev2} prev1=${prev1} w0=${p[0]} w1=${p[1]} w2=${p[2]} w3=${p[3]} w4=${p[4]} w5=${p[5]} w6=${p[6]} w7=${p[7]} hash_fn=${uint(voidptr(m.hash_fn))}')
	}
}

// keys_equal exposes the standard string comparator to inlining while preserving
// the callback for all other key representations and custom comparators.
@[inline]
fn (m &VMapData) keys_equal(a voidptr, b voidptr) bool {
	if m.eq_kind & 1 != 0 {
		return map_eq_string(a, b)
	}
	if m.eq_kind == 4 {
		return map_eq_int_4(a, b)
	}
	if m.eq_kind == 8 {
		return map_eq_int_8(a, b)
	}
	return m.key_eq_fn(a, b)
}

@[inline]
fn (m &VMapData) key_to_index(pkey voidptr) (u32, u32) {
	hash := if m.hash_kind & 1 != 0 {
		map_hash_string(pkey)
	} else if m.hash_kind == 4 {
		map_hash_int_4(pkey)
	} else if m.hash_kind == 8 {
		map_hash_int_8(pkey)
	} else {
		if voidptr(m.hash_fn) == unsafe { nil } {
			m.panic_nil_map_hash_fn()
		}
		m.hash_fn(pkey)
	}
	index := hash & m.even_index
	// Valid table growth cannot exhaust the 64-bit hash before the u32 index.
	meta := ((hash >> (m.shift & 63)) & hash_mask) | probe_inc
	return u32(index), u32(meta)
}

@[inline]
fn (m &VMapData) meta_less(_index u32, _metas u32) (u32, u32) {
	mut index := _index
	mut meta := _metas
	for meta < unsafe { m.metas[index] } {
		index += 2
		meta += probe_inc
	}
	return index, meta
}

@[inline]
fn (mut m VMapData) meta_greater(_index u32, _metas u32, kvi u32) {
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

fn (mut m VMapData) ensure_extra_metas_grow() {
	old_words := m.even_index + 2 + m.extra_metas
	new_words := old_words + extra_metas_inc
	unsafe {
		m.metas = &u32(realloc_data(byteptr(m.metas), int(sizeof(u32) * old_words), int(sizeof(u32) * new_words)))
		vmemset(&m.metas[old_words], 0, int(sizeof(u32) * extra_metas_inc))
	}
	m.extra_metas += extra_metas_inc
}

@[inline]
fn (mut m VMapData) ensure_extra_metas(probe_count u32) {
	if (probe_count << 1) == m.extra_metas {
		if probe_count == 252 {
			panic('Probe overflow')
		}
		m.ensure_extra_metas_grow()
	}
}

// When a caller can recover, acquire any space needed by the Robin Hood
// displacement chain before changing an occupied bucket. Most inserts land
// directly in an empty slot. Rehash builds an unpublished table.
fn (mut m VMapData) reserve_insert_metas(start u32, initial u32) {
	mut index := start
	mut meta := initial
	for unsafe { m.metas[index] } != 0 {
		resident := unsafe { m.metas[index] }
		if meta > resident {
			meta = resident
		}
		index += 2
		meta += probe_inc
		if index + 2 >= m.even_index + 2 + m.extra_metas {
			m.ensure_extra_metas_grow()
		}
	}
	m.ensure_extra_metas((meta >> hashbits) - 1)
}

// The metadata table contains only integers. Treat a nil backing allocation as
// a recoverable memory failure before the new table can be published or used.
fn map_allocate_metas(bytes int) &u32 {
	$if gcboehm_opt ? {
		// malloc_noscan checks the collector result before we clear the block.
		unsafe {
			p := malloc_noscan(bytes)
			vmemset(p, 0, bytes)
			return &u32(p)
		}
	} $else {
		p := unsafe { vcalloc_noscan(bytes) }
		if p == unsafe { nil } {
			_memory_panic(@FN, bytes)
		}
		return unsafe { &u32(p) }
	}
}

// Insert new element to the map. The element is inserted if its key is
// not equivalent to the key of any other element already in the container.
// If the key already exists, its value is changed to the value of the new element.
@[inline]
fn (mut m map) set(key voidptr, value voidptr) {
	m.data.set(key, value)
}

@[inline]
fn (mut m VMapData) set(key voidptr, value voidptr) {
	$if race ? {
		// Like Go, every insertion is a write of the map, even when it only replaces the
		// value of an existing key: it races with an unsynchronized `m.len`.
		racewrite(&m.count)
	}
	if m.count == 1 && m.key_values.len == 1 && m.keys_equal(key, m.key_values.key(0)) {
		unsafe { vmemcpy(m.key_values.value(0), value, m.value_bytes) }
		return
	}
	m.set_general(key, value)
}

fn (mut m VMapData) set_general(key voidptr, value voidptr) {
	if m.metas == unsafe { nil } {
		// Most compiler bookkeeping maps remain empty. Allocate backing storage
		// only on the first insertion or an explicit reservation.
		m.key_values.reserve(8)
		m.metas = map_allocate_metas(int(sizeof(u32) * (m.even_index + 2 + m.extra_metas)))
	}
	// Integer-based load factor check: equivalent to (2*len)/even_index > 0.8
	// which simplifies to 5*len > 2*even_index (avoids float ops broken in ARM64 backend)
	if u32(5) * u32(m.count) > u32(2) * m.even_index {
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
	if g_panic_state.top != unsafe { nil } {
		m.reserve_insert_metas(index, meta)
	}
	m.key_values.reserve_slot()
	kv_index := m.key_values.len
	unsafe {
		pkey := m.key_values.key(kv_index)
		pvalue := m.key_values.value(kv_index)
		m.clone_fn(pkey, key)
		m.remember_string_key(pkey)
		vmemcpy(pvalue, value, m.value_bytes)
	}
	m.meta_greater(index, meta, u32(kv_index))
	if m.key_values.deletes != 0 {
		unsafe { m.key_values.all_deleted[kv_index] = 0 }
	}
	m.key_values.len++
	m.count++
}

// try_put stores `value` under `key`, but only when the map can do it without
// growing or rehashing its own storage. Updating a key that already exists always
// succeeds, even at full capacity. Inserting a new key succeeds only when the
// dense key/value storage and the metadata table both have a free slot. It
// returns false and leaves the map unchanged otherwise. The map's storage never
// grows, but like any insertion, a new string key is still cloned by the map.
fn (mut m VMapData) try_put(key voidptr, value voidptr) bool {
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
	if u32(5) * u32(m.count) > u32(2) * m.even_index {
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
	kv_index := m.key_values.len
	unsafe {
		pkey := m.key_values.key(kv_index)
		pvalue := m.key_values.value(kv_index)
		m.clone_fn(pkey, key)
		m.remember_string_key(pkey)
		vmemcpy(pvalue, value, m.value_bytes)
	}
	m.meta_greater(index, meta, u32(kv_index))
	if m.key_values.deletes != 0 {
		unsafe { m.key_values.all_deleted[kv_index] = 0 }
	}
	m.key_values.len++
	m.count++
	return true
}

// expand doubles the hash table. The staged header borrows the keys and values.
@[manualfree]
fn (mut m VMapData) expand() {
	old_cap := m.even_index
	old_metas := m.metas
	old_extra := m.extra_metas
	mut grown := VMapData{
		...m
		even_index: ((old_cap + 2) << 1) - 2
		metas:      unsafe { nil }
	}
	mut installed := false
	defer {
		if !installed {
			unsafe { free(grown.metas) }
		}
	}
	if grown.cached_hashbits == 0 {
		grown.shift += max_cached_hashbits
		grown.cached_hashbits = max_cached_hashbits
		// The old table must remain valid if hashing or allocation panics.
		// Rebuild in fresh storage and release the old block only after installation.
		grown.rehash(0)
	} else {
		grown.cached_rehash(old_metas, old_cap, old_extra)
		grown.cached_hashbits--
	}
	m.even_index = grown.even_index
	m.shift = grown.shift
	m.cached_hashbits = grown.cached_hashbits
	m.extra_metas = grown.extra_metas
	m.metas = grown.metas
	installed = true
	$if prealloc {
		unsafe { prealloc_discard_pages(old_metas, uint(sizeof(u32)) * uint(old_cap + 2 + old_extra)) }
	}
	unsafe { free(old_metas) }
}

// rehash reconstructs the hash table.
// All the elements in the container are rearranged according
// to their hash value into the newly sized key-value container.
// Rehashes are performed when the load_factor is going to surpass
// the max_load_factor in an operation.
fn (mut m VMapData) rehash(old_meta_bytes u32) {
	meta_bytes := sizeof(u32) * (m.even_index + 2 + m.extra_metas)
	m.reserve_metas(old_meta_bytes, meta_bytes)
}

fn (mut m VMapData) reserve_metas(old_meta_bytes u32, meta_bytes u32) {
	if isnil(m.metas) {
		fresh := unsafe { malloc_noscan(int(meta_bytes)) }
		if isnil(fresh) { _memory_panic(@FN, int(meta_bytes)) }
		unsafe {
			vmemset(fresh, 0, int(meta_bytes))
			m.metas = &u32(fresh)
		}
	} else {
		unsafe {
			// v_realloc cannot know the old block size, and under -prealloc it
			// copies the whole new size from the old block. Pass the real old
			// size so realloc_data copies only bytes that actually exist.
			x := realloc_data(byteptr(m.metas), int(old_meta_bytes), int(meta_bytes))
			m.metas = &u32(x)
			vmemset(m.metas, 0, int(meta_bytes))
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

// reserve ensures that the map can store at least `n` entries without rehashing.
pub fn (mut m map) reserve(n u32) {
	m.data.reserve(n)
}

// try_put stores `value` under `key` only when the map can do it without growing
// or rehashing its storage. Updating an existing key always succeeds. It returns
// false and leaves the map unchanged when a new key does not fit.
pub fn (mut m map) try_put(key voidptr, value voidptr) bool {
	return m.data.try_put(key, value)
}

// reserve_growth_fits reports whether the metadata table can still double
// from `index`: its byte size must fit both the u32 intermediate of
// `meta_bytes` and the signed int accepted by map_allocate_metas.
fn (m &VMapData) reserve_growth_fits(index u32) bool {
	max_meta_bytes := if u64(max_int) < u64(max_u32) { u64(max_int) } else { u64(max_u32) }
	max_slots := max_meta_bytes / u64(sizeof(u32))
	return u64(index) * 2 + 4 + u64(m.extra_metas) <= max_slots
}

fn (mut m VMapData) reserve(n u32) {
	if m.count == 0 {
		mut index := m.even_index
		mut cached := m.cached_hashbits
		mut shift := m.shift
		for u64(n) * 5 > u64(index) * 2 {
			// Without this guard the even index wraps at 0xfffffffe and the
			// loop never reaches the allocation below.
			if !m.reserve_growth_fits(index) {
				panic('map.reserve: the metadata table cannot hold ${n} entries')
			}
			index = ((index + 2) << 1) - 2
			if cached == 0 {
				shift += max_cached_hashbits
				cached = max_cached_hashbits
			} else {
				cached--
			}
		}
		if index != m.even_index || (n > 0 && m.metas == unsafe { nil }) {
			// Empty maps have no entries to rehash. Allocate the final metadata
			// table once instead of zeroing every intermediate doubled table.
			meta_bytes := sizeof(u32) * (index + 2 + m.extra_metas)
			unsafe {
				replacement := map_allocate_metas(int(meta_bytes))
				free(m.metas)
				m.metas = replacement
				m.even_index = index
				m.shift = shift
				m.cached_hashbits = cached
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
	m.key_values.reserve(int(dense_cap))
}

// cached_rehashd works like rehash. However, instead of rehashing the
// key completely, it uses the bits cached in `metas`.
fn (mut m VMapData) cached_rehash(old_metas &u32, old_cap u32, old_extra_metas u32) {
	metasize := int(sizeof(u32) * (m.even_index + 2 + m.extra_metas))
	m.metas = map_allocate_metas(metasize)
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
}

// get_and_set is used for assignment operators. If the argument-key
// does not exist in the map, it's added to the map along with the zero/default value.
// If the key exists, its respective value is returned.
fn (mut m map) get_and_set(key voidptr, zero voidptr) voidptr {
	return m.data.get_and_set(key, zero)
}

fn (mut m VMapData) get_and_set(key voidptr, zero voidptr) voidptr {
	$if race ? {
		// Used for `m[key] += x`, `m[key]++` and the like: a write of the map, as in set().
		racewrite(&m.count)
	}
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
fn (m &VMapData) small_key_index(key voidptr) int {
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
fn (m &map) get(key voidptr, zero voidptr) voidptr {
	return m.data.get(key, zero)
}

@[inline]
fn (m &VMapData) get(key voidptr, zero voidptr) voidptr {
	if m.count == 0 {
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
fn (m &VMapData) get_nonempty(key voidptr, zero voidptr) voidptr {
	if m.key_values.len <= 2 {
		i := m.small_key_index(key)
		if i >= 0 {
			return m.key_values.value(i)
		}
		return zero
	}
	if m.rejects_string_key(key) {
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
fn (m &map) get_check(key voidptr) voidptr {
	return m.data.get_check(key)
}

@[inline]
fn (m &VMapData) get_check(key voidptr) voidptr {
	if m.count == 0 {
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
fn (m &VMapData) get_check_nonempty(key voidptr) voidptr {
	if m.key_values.len <= 2 {
		i := m.small_key_index(key)
		if i >= 0 {
			return m.key_values.value(i)
		}
		return 0
	}
	if m.rejects_string_key(key) {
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
fn (m &map) get_key_check(key voidptr) voidptr {
	return m.data.get_key_check(key)
}

@[inline]
fn (m &VMapData) get_key_check(key voidptr) voidptr {
	if m.count == 0 {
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
fn (m &VMapData) get_key_check_nonempty(key voidptr) voidptr {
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
fn (m &map) exists(key voidptr) bool {
	return m.data.exists(key)
}

@[inline]
fn (m &VMapData) exists(key voidptr) bool {
	if m.count == 0 {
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
fn (m &VMapData) exists_nonempty(key voidptr) bool {
	if m.key_values.len <= 2 {
		i := m.small_key_index(key)
		if i >= 0 {
			return true
		}
		return false
	}
	if m.rejects_string_key(key) {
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
	unsafe { m.data.delete(key) }
}

@[unsafe]
fn (mut m VMapData) delete(key voidptr) {
	$if race ? {
		// Like Go, every delete is a write of the map, even of a missing key.
		racewrite(&m.count)
	}
	if m.count == 0 {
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
			m.count--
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

@[inline]
fn dense_array_allocate(size u64, alignment u8) &u8 {
	if alignment == 0 {
		return unsafe { malloc(__at_least_one(size)) }
	}
	return alloc_array_data_aligned(size, uint(1) << alignment, false)
}

@[inline; unsafe]
fn dense_array_free(data &u8, alignment u8) {
	if alignment == 0 {
		unsafe { free(data) }
		return
	}
	unsafe {
		header := &ArrayDataHeader(data - array_data_header_size())
		free(header.allocation)
	}
}

@[inline; unsafe]
fn dense_array_resize(data &u8, previous int, requested int, alignment u8) &u8 {
	if data == unsafe { nil } {
		return dense_array_allocate(u64(requested), alignment)
	}
	if alignment == 0 {
		return unsafe { realloc_data(data, previous, requested) }
	}
	result := dense_array_allocate(u64(requested), alignment)
	count := if previous < requested { previous } else { requested }
	if count > 0 {
		unsafe { vmemcpy(result, data, count) }
	}
	unsafe { dense_array_free(data, alignment) }
	return result
}

// keys returns all keys in the map.
pub fn (m &map) keys() array {
	return m.data.keys()
}

fn (m &VMapData) keys() array {
	alignment := m.key_values.key_alignment
	mut keys := if alignment == 0 {
		__new_array(m.count, 0, m.key_bytes)
	} else {
		__new_array_aligned(m.count, 0, m.key_bytes, uint(1) << alignment)
	}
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
	return m.data.values()
}

fn (m &VMapData) values() array {
	alignment := m.key_values.value_alignment
	mut values := if alignment == 0 {
		__new_array(m.count, 0, m.value_bytes)
	} else {
		__new_array_aligned(m.count, 0, m.value_bytes, uint(1) << alignment)
	}
	if m.count == 0 {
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
		key_bytes:       d.key_bytes
		value_bytes:     d.value_bytes
		key_alignment:   d.key_alignment
		value_alignment: d.value_alignment
		cap:             d.cap
		len:             d.len
		deletes:         d.deletes
		all_deleted:     unsafe { nil }
		values:          unsafe { nil }
		keys:            unsafe { nil }
	}
	unsafe {
		if d.deletes != 0 {
			res.all_deleted = memdup(d.all_deleted, d.cap)
		}
		res.keys = dense_array_allocate(u64(d.cap) * u64(d.key_bytes), d.key_alignment)
		vmemcpy(res.keys, d.keys, d.cap * d.key_bytes)
		res.values = dense_array_allocate(u64(d.cap) * u64(d.value_bytes), d.value_alignment)
		vmemcpy(res.values, d.values, d.cap * d.value_bytes)
	}
	return res
}

// clone returns a clone of the `map`.
@[unsafe]
pub fn (m &map) clone() map {
	if m.data == unsafe { nil } || m.data == &map_empty_data {
		return map{
			data: &map_empty_data
		}
	}
	return map{
		data: unsafe { m.data.clone() }
	}
}

@[unsafe]
fn (m &VMapData) clone() &VMapData {
	// clear() and deleting every key can leave large backing slabs behind.
	// An empty clone needs its own writable header, but none of that capacity.
	if m.count == 0 || m.metas == unsafe { nil } {
		mut result := new_map_data(m.key_bytes, m.value_bytes, m.hash_fn, m.key_eq_fn, m.clone_fn, m.free_fn)
		result.key_values.key_alignment = m.key_values.key_alignment
		result.key_values.value_alignment = m.key_values.value_alignment
		return result
	}
	// Reused checker maps can retain a large reservation after their contents
	// shrink. Rebuilding a sparse clone copies only live entries, in their
	// original insertion order, rather than all retained slabs and tombstones.
	if m.even_index >= 128 && u64(m.count) * 8 < u64(m.even_index) {
		mut compact := new_map_data(m.key_bytes, m.value_bytes, m.hash_fn, m.key_eq_fn,
			m.clone_fn, m.free_fn)
		compact.key_values.key_alignment = m.key_values.key_alignment
		compact.key_values.value_alignment = m.key_values.value_alignment
		compact.reserve(u32(m.count))
		for i in 0 .. m.key_values.len {
			if m.key_values.has_index(i) {
				compact.set(m.key_values.key(i), m.key_values.value(i))
			}
		}
		return compact
	}
	metasize := int(sizeof(u32) * (m.even_index + 2 + m.extra_metas))
	res := &VMapData{
		key_bytes:          m.key_bytes
		value_bytes:        m.value_bytes
		even_index:         m.even_index
		cached_hashbits:    m.cached_hashbits
		shift:              m.shift
		hash_kind:          m.hash_kind
		eq_kind:            m.eq_kind
		key_values:         unsafe { m.key_values.clone() }
		metas:              unsafe { &u32(malloc_noscan(metasize)) }
		extra_metas:        m.extra_metas
		count:              m.count
		string_length_bits: m.string_length_bits
		string_first_bits:  m.string_first_bits
		hash_fn:            m.hash_fn
		key_eq_fn:          m.key_eq_fn
		clone_fn:           m.clone_fn
		free_fn:            m.free_fn
	}
	unsafe { vmemcpy(res.metas, m.metas, metasize) }
	if m.key_bytes <= int(sizeof(voidptr)) {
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

// map_clone_sharing_keys stores at `dest` a copy of the map at `src` whose keys
// share their heap bytes with `src` instead of being cloned. Both pointers must
// address maps of the same type. The copy's entries, index and later insertions
// are its own; deleting from or freeing it never frees a key, so the keys of
// `src` must outlive the copy.
@[unsafe]
pub fn map_clone_sharing_keys(dest voidptr, src voidptr) {
	source := unsafe { &map(src) }
	unsafe {
		*(&map(dest)) = source.clone_with_shared_keys()
	}
}

@[unsafe]
fn (m &map) clone_with_shared_keys() map {
	if m.data != unsafe { nil } && m.data != &map_empty_data && m.data.count > 0
		&& m.data.metas != unsafe { nil } && voidptr(m.data.clone_fn) == voidptr(map_clone_string)
		&& m.data.even_index >= 128 && u64(m.data.count) * 8 < u64(m.data.even_index) {
		// A sparse map is compacted as clone() does, but its string keys stay shared.
		return unsafe { m.compact_clone_sharing_string_keys() }
	}
	if m.data == unsafe { nil } || m.data == &map_empty_data || m.data.count == 0
		|| m.data.metas == unsafe { nil } || m.data.key_bytes <= int(sizeof(voidptr))
		|| (m.data.even_index >= 128 && u64(m.data.count) * 8 < u64(m.data.even_index)) {
		return unsafe { m.clone() }
	}
	src := m.data
	metasize := int(sizeof(u32) * (src.even_index + 2 + src.extra_metas))
	res := &VMapData{
		key_bytes:          src.key_bytes
		value_bytes:        src.value_bytes
		even_index:         src.even_index
		cached_hashbits:    src.cached_hashbits
		shift:              src.shift
		hash_kind:          src.hash_kind
		eq_kind:            src.eq_kind
		key_values:         unsafe { src.key_values.clone() }
		metas:              unsafe { &u32(malloc_noscan(metasize)) }
		extra_metas:        src.extra_metas
		count:              src.count
		string_length_bits: src.string_length_bits
		string_first_bits:  src.string_first_bits
		hash_fn:            src.hash_fn
		key_eq_fn:          src.key_eq_fn
		clone_fn:           src.clone_fn
		free_fn:            map_free_nop
	}
	unsafe { vmemcpy(res.metas, src.metas, metasize) }
	return map{
		data: res
	}
}

// map_clone_string_shared stores the source key itself, without cloning its bytes.
fn map_clone_string_shared(dest voidptr, pkey voidptr) {
	unsafe { vmemcpy(dest, pkey, sizeof(string)) }
}

// compact_clone_sharing_string_keys is the sparse-map compaction of
// VMapData.clone: live entries in their insertion order, at the capacity they
// need. The copy borrows the string keys, like clone_with_shared_keys, and
// clones the keys it inserts later.
@[unsafe]
fn (m &map) compact_clone_sharing_string_keys() map {
	src := m.data
	mut compact := new_map_data(src.key_bytes, src.value_bytes, src.hash_fn, src.key_eq_fn,
		src.clone_fn, map_free_nop)
	compact.key_values.key_alignment = src.key_values.key_alignment
	compact.key_values.value_alignment = src.key_values.value_alignment
	compact.reserve(u32(src.count))
	compact.clone_fn = map_clone_string_shared
	for i in 0 .. src.key_values.len {
		if src.key_values.has_index(i) {
			compact.set(src.key_values.key(i), src.key_values.value(i))
		}
	}
	compact.clone_fn = src.clone_fn
	return map{
		data: compact
	}
}

// free releases all memory resources occupied by the `map`.
@[unsafe]
pub fn (m &map) free() {
	if m.data == unsafe { nil } || m.data == &map_empty_data {
		return
	}
	data := m.data
	mut target := unsafe { &map(m) }
	target.data = &map_empty_data
	unsafe {
		data.free()
		free(data)
	}
}

@[unsafe]
fn (m &VMapData) free() {
	$if prealloc {
		unsafe { prealloc_discard_pages(m.metas, uint(sizeof(u32)) * uint(m.even_index + 2 + m.extra_metas)) }
	}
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
			$if prealloc {
				prealloc_discard_pages(m.key_values.keys, uint(m.key_values.cap) * uint(m.key_bytes))
			}
			dense_array_free(m.key_values.keys, m.key_values.key_alignment)
			m.key_values.keys = nil
		}
		if m.key_values.values != nil {
			$if prealloc {
				prealloc_discard_pages(m.key_values.values, uint(m.key_values.cap) * uint(m.value_bytes))
			}
			dense_array_free(m.key_values.values, m.key_values.value_alignment)
			m.key_values.values = nil
		}
		// TODO: the next lines assume that callback functions are static and independent from each particular
		// map instance. Closures may invalidate that assumption, so revisit when RC for closures works.
		m.hash_kind = 0
		m.eq_kind = 0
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
		m.string_length_bits = 0
		m.string_first_bits = 0
		m.count = 0
	}
}

// Reserve every replacement before removing the key. A denied compaction
// leaves both lookup and insertion order unchanged and may be retried.
// The staged header transfers its replacement storage to the map on success.
@[manualfree]
fn (mut m VMapData) delete_compacted(index int) {
	storage := m.key_values.compacted_without(index)
	mut staged := VMapData{ ...m, key_values: storage, metas: unsafe { nil } }
	mut committed := false
	defer {
		if !committed {
			unsafe {
				staged.key_values.free_storage()
				free(staged.metas)
			}
		}
	}
	staged.rehash(0) // staged.metas is nil, so there is no old block to copy
	old_storage := m.key_values
	old_metas := m.metas
	m.key_values = staged.key_values
	m.metas = staged.metas
	m.extra_metas = staged.extra_metas
	m.count--
	committed = true
	unsafe {
		m.free_fn(old_storage.key(index))
		old_storage.free_storage()
		free(old_metas)
	}
}

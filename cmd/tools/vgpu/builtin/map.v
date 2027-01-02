module builtin

// Maps with keys of one word: a number, or the address of a string. The entries are in a list
// in insertion order. A map with more than a few entries also has an index: a table with the
// lists of the entries whose hashes end with the same bits. Only the functions that add an
// entry change the index, so threads can read a map at the same time.

// Compiled code reads the first two words.
struct VgpuMap {
mut:
	first &VgpuMapEntry = unsafe { nil }
	count u64
	last  &VgpuMapEntry = unsafe { nil }
	index &u64          = unsafe { nil }
	mask  u64
}

// Compiled code reads the key, the value and the links. The chain of a deleted entry is the
// entry itself, and its next entry stays for loops that are at the deleted one.
struct VgpuMapEntry {
mut:
	key      u64
	value    u64
	next     &VgpuMapEntry = unsafe { nil }
	previous &VgpuMapEntry = unsafe { nil }
	chain    &VgpuMapEntry = unsafe { nil }
	hash     u64
}

const vgpu_map_plain_entries = u64(8)
const vgpu_map_factor = u64(0x9e3779b97f4a7c15)

fn vgpu_map_hash(key u64, text bool) u64 {
	mut hash := key
	if text {
		len := u64(unsafe { *(&u32(voidptr(key - 4))) })
		hash = len
		if len >= 8 {
			last := key + len - 8
			mut at := key
			for at < last {
				hash = (hash ^ unsafe { *(&u64(voidptr(at))) }) * vgpu_map_factor
				hash ^= hash >> 32
				at += 8
			}
			hash ^= unsafe { *(&u64(voidptr(last))) }
		} else {
			mut word := u64(0)
			for at in key .. key + len {
				word = word << 8 | u64(unsafe { *(&u8(voidptr(at))) })
			}
			hash ^= word << 8
		}
	}
	hash *= vgpu_map_factor
	return hash ^ hash >> 32
}

fn vgpu_map_same(a u64, b u64, text bool) bool {
	if a == b {
		return true
	}
	if !text {
		return false
	}
	unsafe {
		len := *(&u32(voidptr(a - 4)))
		return len == *(&u32(voidptr(b - 4))) && C.memcmp(voidptr(a), voidptr(b), len) == 0
	}
}

// vgpu_map_find returns the entry with a key, or nil.
fn vgpu_map_find(key u64, table &VgpuMap, text bool) &VgpuMapEntry {
	if isnil(table.index) {
		mut entry := table.first
		for !isnil(entry) && !vgpu_map_same(key, entry.key, text) {
			entry = entry.next
		}
		return entry
	}
	return vgpu_map_lookup(key, table, text, vgpu_map_hash(key, text))
}

fn vgpu_map_lookup(key u64, table &VgpuMap, text bool, hash u64) &VgpuMapEntry {
	mut entry := unsafe { &VgpuMapEntry(voidptr(table.index[hash & table.mask])) }
	for !isnil(entry) && !(entry.hash == hash && vgpu_map_same(key, entry.key, text)) {
		entry = entry.chain
	}
	return entry
}

// vgpu_map_slot returns the entry with a key, which it adds if it is missing.
fn vgpu_map_slot(key u64, table &VgpuMap, text bool) &VgpuMapEntry {
	if isnil(table.index) {
		entry := vgpu_map_find(key, table, text)
		return if isnil(entry) { vgpu_map_add(key, table, text) } else { entry }
	}
	hash := vgpu_map_hash(key, text)
	entry := vgpu_map_lookup(key, table, text, hash)
	return if isnil(entry) { vgpu_map_append(table, key, hash) } else { entry }
}

// vgpu_map_add adds the entry of a key that the map does not have.
fn vgpu_map_add(key u64, table &VgpuMap, text bool) &VgpuMapEntry {
	return vgpu_map_append(table, key, vgpu_map_hash(key, text))
}

fn vgpu_map_append(header &VgpuMap, key u64, hash u64) &VgpuMapEntry {
	mut table := unsafe { header }
	mut entry := unsafe { &VgpuMapEntry(C.malloc(sizeof(VgpuMapEntry))) }
	entry.key = key
	entry.value = 0
	entry.next = unsafe { nil }
	entry.previous = table.last
	entry.chain = unsafe { nil }
	entry.hash = hash
	if isnil(table.last) {
		table.first = entry
	} else {
		mut last := table.last
		last.next = entry
	}
	table.last = entry
	table.count++
	if table.count > vgpu_map_plain_entries && table.count > table.mask {
		vgpu_map_grow(table)
	} else if !isnil(table.index) {
		vgpu_map_enter(table, entry)
	}
	return entry
}

// vgpu_map_enter puts an entry in the index.
fn vgpu_map_enter(table &VgpuMap, added &VgpuMapEntry) {
	mut entry := unsafe { added }
	slot := entry.hash & table.mask
	unsafe {
		entry.chain = &VgpuMapEntry(voidptr(table.index[slot]))
		table.index[slot] = u64(voidptr(entry))
	}
}

// vgpu_map_grow builds a new index with room for the entries to double.
fn vgpu_map_grow(header &VgpuMap) {
	mut table := unsafe { header }
	mut slots := u64(32)
	for slots < 2 * table.count {
		slots *= 2
	}
	unsafe { C.free(table.index) }
	table.index = unsafe { &u64(C.calloc(slots, 8)) }
	table.mask = slots - 1
	mut entry := table.first
	for !isnil(entry) {
		vgpu_map_enter(table, entry)
		entry = entry.next
	}
}

// vgpu_map_delete removes the entry of a key from the map.
fn vgpu_map_delete(key u64, header &VgpuMap, text bool) {
	mut table := unsafe { header }
	mut entry := vgpu_map_find(key, table, text)
	if isnil(entry) {
		return
	}
	if !isnil(table.index) {
		slot := entry.hash & table.mask
		mut at := unsafe { &VgpuMapEntry(voidptr(table.index[slot])) }
		if voidptr(at) == voidptr(entry) {
			unsafe {
				table.index[slot] = u64(voidptr(entry.chain))
			}
		} else {
			for voidptr(at.chain) != voidptr(entry) {
				at = at.chain
			}
			at.chain = entry.chain
		}
	}
	mut previous := entry.previous
	mut next := entry.next
	if isnil(previous) {
		table.first = next
	} else {
		previous.next = next
	}
	if isnil(next) {
		table.last = previous
	} else {
		next.previous = previous
	}
	entry.chain = entry
	table.count--
}

// vgpu_map_clear removes all entries.
fn vgpu_map_clear(header &VgpuMap) {
	mut table := unsafe { header }
	mut entry := table.first
	for !isnil(entry) {
		next := entry.next
		entry.chain = entry
		entry = next
	}
	unsafe { C.free(table.index) }
	table.first = unsafe { nil }
	table.count = 0
	table.last = unsafe { nil }
	table.index = unsafe { nil }
	table.mask = 0
}

// vgpu_map_clone returns a map with the same entries in the same order.
fn vgpu_map_clone(table &VgpuMap) &VgpuMap {
	mut copy := unsafe { &VgpuMap(C.calloc(1, sizeof(VgpuMap))) }
	mut entry := table.first
	for !isnil(entry) {
		mut added := vgpu_map_append(copy, entry.key, entry.hash)
		added.value = entry.value
		entry = entry.next
	}
	return copy
}

// vgpu_map_snapshot returns a copy for a loop with mutable values that deletes entries of the map.
// The entries of the copy refer to the map in place of the previous entry.
fn vgpu_map_snapshot(table &VgpuMap) &VgpuMap {
	copy := vgpu_map_clone(table)
	mut entry := copy.first
	for !isnil(entry) {
		entry.previous = unsafe { &VgpuMapEntry(voidptr(table)) }
		entry = entry.next
	}
	return copy
}

// vgpu_map_current returns the address of the value in the map of an entry of a snapshot, or
// of the value in the snapshot if the map does not have the key any longer.
fn vgpu_map_current(entry &VgpuMapEntry, _ voidptr, text bool) voidptr {
	found := vgpu_map_find(entry.key, unsafe { &VgpuMap(voidptr(entry.previous)) }, text)
	return voidptr(unsafe { if isnil(found) { &entry.value } else { &found.value } })
}

module datatypes

const cuckoo_bucket_size = 4
const cuckoo_max_kicks = 512

// CuckooFilter is a probabilistic set that supports deletion, unlike BloomFilter.
// Lookups may return false positives, but never false negatives for elements that
// were added and not removed. Fingerprints are stored in buckets; adding an
// element stores its fingerprint in one of two candidate buckets and can move
// other fingerprints to make room.
pub struct CuckooFilter[T] {
	hash_func    fn (T) u32 = unsafe { nil }
	bucket_count int
mut:
	buckets []u16
	size    int
}

// new_cuckoo_filter creates an empty CuckooFilter using `hash_func` to hash
// elements. The number of buckets is rounded up to a power of two so that
// `bucket_count * 4 >= capacity`. Capacity must be positive.
pub fn new_cuckoo_filter[T](hash_func fn (T) u32, capacity int) !CuckooFilter[T] {
	if capacity <= 0 {
		return error('datatypes: CuckooFilter capacity must be positive, got ${capacity}')
	}
	if capacity > max_int / cuckoo_bucket_size {
		return error('datatypes: CuckooFilter capacity is too large: ${capacity}')
	}
	mut bucket_count := 1
	for bucket_count * cuckoo_bucket_size < capacity {
		bucket_count *= 2
	}
	if bucket_count < 2 {
		bucket_count = 2
	}
	return CuckooFilter[T]{
		hash_func:    hash_func
		bucket_count: bucket_count
		buckets:      []u16{len: bucket_count * cuckoo_bucket_size}
	}
}

// cuckoo_mix mixes a fingerprint so that both candidate buckets differ.
fn cuckoo_mix(x u32) u32 {
	mut h := x
	h = (h ^ (h >> 16)) * u32(0x85ebca6b)
	h = (h ^ (h >> 13)) * u32(0xc2b2ae35)
	return h ^ (h >> 16)
}

fn cuckoo_fingerprint(hash u32) u16 {
	fp := u16(hash >> 16)
	if fp == 0 {
		return 1
	}
	return fp
}

fn (f &CuckooFilter[T]) alternate_bucket(bucket int, fp u16) int {
	return bucket ^ (int(cuckoo_mix(u32(fp))) & (f.bucket_count - 1))
}

fn (f &CuckooFilter[T]) find_fingerprint(bucket int, fp u16) int {
	base := bucket * cuckoo_bucket_size
	for slot in 0 .. cuckoo_bucket_size {
		if f.buckets[base + slot] == fp {
			return slot
		}
	}
	return -1
}

fn (mut f CuckooFilter[T]) insert_into_bucket(bucket int, fp u16) bool {
	base := bucket * cuckoo_bucket_size
	for slot in 0 .. cuckoo_bucket_size {
		if f.buckets[base + slot] == 0 {
			f.buckets[base + slot] = fp
			return true
		}
	}
	return false
}

// add inserts an element into the filter. It returns false when no free slot
// can be found and leaves the filter unchanged in that case.
pub fn (mut f CuckooFilter[T]) add(element T) bool {
	hash := f.hash_func(element)
	fp := cuckoo_fingerprint(hash)
	i1 := int(hash) & (f.bucket_count - 1)
	i2 := f.alternate_bucket(i1, fp)
	if f.insert_into_bucket(i1, fp) || f.insert_into_bucket(i2, fp) {
		f.size++
		return true
	}

	mut bucket := i1
	mut current := fp
	mut state := hash | 1
	mut undo_positions := []int{cap: cuckoo_max_kicks}
	mut undo_values := []u16{cap: cuckoo_max_kicks}
	for _ in 0 .. cuckoo_max_kicks {
		state ^= state << 13
		state ^= state >> 17
		state ^= state << 5
		slot := int(state) & (cuckoo_bucket_size - 1)
		pos := bucket * cuckoo_bucket_size + slot
		evicted := f.buckets[pos]
		undo_positions << pos
		undo_values << evicted
		f.buckets[pos] = current
		current = evicted
		bucket = f.alternate_bucket(bucket, current)
		if f.insert_into_bucket(bucket, current) {
			f.size++
			return true
		}
	}
	for i := undo_positions.len - 1; i >= 0; i-- {
		f.buckets[undo_positions[i]] = undo_values[i]
	}
	return false
}

// contains reports whether an element may be in the filter. False positives are
// possible, but false negatives cannot occur for present elements.
pub fn (f &CuckooFilter[T]) contains(element T) bool {
	hash := f.hash_func(element)
	fp := cuckoo_fingerprint(hash)
	i1 := int(hash) & (f.bucket_count - 1)
	i2 := f.alternate_bucket(i1, fp)
	return f.find_fingerprint(i1, fp) >= 0 || (i2 != i1 && f.find_fingerprint(i2, fp) >= 0)
}

// remove deletes one stored fingerprint matching the element and reports
// whether a match was found. A false positive lookup can remove another
// element's fingerprint, as with any probabilistic filter.
pub fn (mut f CuckooFilter[T]) remove(element T) bool {
	hash := f.hash_func(element)
	fp := cuckoo_fingerprint(hash)
	i1 := int(hash) & (f.bucket_count - 1)
	i2 := f.alternate_bucket(i1, fp)
	mut slot := f.find_fingerprint(i1, fp)
	if slot >= 0 {
		f.buckets[i1 * cuckoo_bucket_size + slot] = 0
		f.size--
		return true
	}
	slot = f.find_fingerprint(i2, fp)
	if slot >= 0 {
		f.buckets[i2 * cuckoo_bucket_size + slot] = 0
		f.size--
		return true
	}
	return false
}

// len returns the number of stored fingerprints.
pub fn (f &CuckooFilter[T]) len() int {
	return f.size
}

// is_empty reports whether no fingerprints are stored.
pub fn (f &CuckooFilter[T]) is_empty() bool {
	return f.size == 0
}

// capacity returns the total number of slots in the filter.
pub fn (f &CuckooFilter[T]) capacity() int {
	return f.bucket_count * cuckoo_bucket_size
}

// clear removes all stored fingerprints.
pub fn (mut f CuckooFilter[T]) clear() {
	for i in 0 .. f.buckets.len {
		f.buckets[i] = 0
	}
	f.size = 0
}

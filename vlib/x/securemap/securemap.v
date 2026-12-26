// Module securemap provides an opt-in map for untrusted keys that is resistant
// to hash-flooding (HashDoS) attacks.
//
// V's builtin maps use fixed hash constants, so an attacker who knows them can
// craft many keys that collide in one bucket. securemap hashes every key with
// keyed BLAKE2b (PMAC-256) using a per-instance random secret before handing
// the digest to an ordinary V map. Without the secret, a caller cannot choose
// keys that collide, and digests are uniformly distributed over 256 bits.
//
// This is an isolated opt-in wrapper: it does not change builtin map hashing,
// so it cannot break deterministic compiler or test behavior.
module securemap

import crypto.blake2b
import crypto.rand

struct Entry[V] {
mut:
	key   string
	value V
}

// SecureMap stores values under keys hashed with a secret key unknown to callers.
// Do not serialize or expose the map's secret; copying a SecureMap copies its secret.
pub struct SecureMap[V] {
mut:
	secret  []u8 @[required]
	buckets map[string][]Entry[V]
	count   int
}

// new creates a map with a fresh 16-byte random secret.
pub fn new[V]() !SecureMap[V] {
	return with_secret[V](rand.bytes(16)!)
}

// with_secret creates a map using an explicit keyed-hash secret.
// The secret must be 16 to 64 bytes. A fixed secret is useful for tests that
// need reproducible behavior, but production callers should prefer new().
pub fn with_secret[V](secret []u8) !SecureMap[V] {
	if secret.len < 16 {
		return error('securemap: secret must be at least 16 bytes')
	}
	if secret.len > blake2b.size512 {
		return error('securemap: secret must be at most ${blake2b.size512} bytes')
	}
	return SecureMap[V]{
		secret: secret.clone()
	}
}

fn (m &SecureMap[V]) digest(key string) string {
	return blake2b.pmac256(key.bytes(), m.secret).bytestr()
}

// set inserts or replaces the value for key.
pub fn (mut m SecureMap[V]) set(key string, value V) {
	digest := m.digest(key)
	mut bucket := m.buckets[digest]
	for i, entry in bucket {
		if entry.key == key {
			bucket[i].value = value
			m.buckets[digest] = bucket
			return
		}
	}
	bucket << Entry[V]{
		key:   key
		value: value
	}
	m.buckets[digest] = bucket
	m.count++
}

// get returns the value stored under key, or none when it is absent.
pub fn (m &SecureMap[V]) get(key string) ?V {
	for entry in m.buckets[m.digest(key)] {
		if entry.key == key {
			return entry.value
		}
	}
	return none
}

// contains reports whether key is present.
pub fn (m &SecureMap[V]) contains(key string) bool {
	for entry in m.buckets[m.digest(key)] {
		if entry.key == key {
			return true
		}
	}
	return false
}

// delete removes key and returns true if it was present.
pub fn (mut m SecureMap[V]) delete(key string) bool {
	digest := m.digest(key)
	mut bucket := m.buckets[digest]
	for i, entry in bucket {
		if entry.key == key {
			bucket.delete(i)
			if bucket.len == 0 {
				m.buckets.delete(digest)
			} else {
				m.buckets[digest] = bucket
			}
			m.count--
			return true
		}
	}
	return false
}

// len returns the number of stored entries.
pub fn (m &SecureMap[V]) len() int {
	return m.count
}

// keys returns the original keys in unspecified order.
pub fn (m &SecureMap[V]) keys() []string {
	mut result := []string{cap: m.count}
	for bucket in m.buckets.values() {
		for entry in bucket {
			result << entry.key
		}
	}
	return result
}

// clear removes all entries while keeping the map's secret.
pub fn (mut m SecureMap[V]) clear() {
	m.buckets.clear()
	m.count = 0
}

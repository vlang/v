module vfs

import time

// CacheConfig bounds one URI cache. `max_entries` and `max_bytes` are hard
// ceilings; `ttl_ms` is the default lifetime of an entry.
pub struct CacheConfig {
pub:
	max_entries int
	max_bytes   int
	ttl_ms      i64
}

// default_cache_config matches mcpfs's mount cache: 256 entries, 16 MiB and a
// 30 second TTL.
pub fn default_cache_config() CacheConfig {
	return CacheConfig{
		max_entries: 256
		max_bytes:   16 * 1024 * 1024
		ttl_ms:      30_000
	}
}

// CacheEntry is one cached URI. `ttl_ms` of -1 means "use the cache default";
// a non-negative value only wins when it is shorter than the default, so a
// server's `ttlMs: 0` expires immediately. `data` is shared between the cache
// and its readers and must be treated as read-only.
pub struct CacheEntry {
pub:
	uri       string
	data      []u8
	mime_type string
	digest    string
	ttl_ms    i64 = -1
	stored_at i64
}

// CacheStats is a snapshot of a cache's occupancy and counters. Counters are
// cumulative; `clear` only resets `entries` and `bytes`.
pub struct CacheStats {
pub:
	entries   int
	bytes     int
	hits      int
	misses    int
	evictions int
	expired   int
}

// Cache is a TTL and capacity bounded map from URI to bytes, evicting the
// least recently used entry first.
pub struct Cache {
mut:
	config    CacheConfig
	entries   map[string]CacheEntry
	order     []string
	bytes     int
	hits      int
	misses    int
	evictions int
	expired   int
pub mut:
	// now_override fixes the clock in milliseconds for deterministic tests.
	// Zero uses the wall clock.
	now_override i64
}

// new_cache validates config and returns an empty cache.
pub fn new_cache(config CacheConfig) !Cache {
	if config.max_entries <= 0 {
		return error('vfs: cache max_entries must be positive')
	}
	if config.max_bytes <= 0 {
		return error('vfs: cache max_bytes must be positive')
	}
	if config.ttl_ms < 0 {
		return error('vfs: cache ttl_ms must not be negative')
	}
	return Cache{
		config:  config
		entries: map[string]CacheEntry{}
	}
}

// get returns a live entry and marks it most recently used. An expired entry is
// dropped and reported as a miss.
pub fn (mut c Cache) get(uri string) ?CacheEntry {
	if uri !in c.entries {
		c.misses++
		return none
	}
	entry := c.entries[uri]
	if c.now() - entry.stored_at >= c.ttl_for(entry) {
		c.remove(uri)
		c.expired++
		c.misses++
		return none
	}
	c.hits++
	c.touch(uri)
	return entry
}

// put stores data under uri with the cache's default TTL. It returns false when
// the entry is larger than the whole cache and therefore cannot be stored.
pub fn (mut c Cache) put(uri string, data []u8) bool {
	return c.put_entry(CacheEntry{
		uri:  uri
		data: data
	})
}

// put_entry stores a full entry, keeping its MIME type, digest and per-entry
// TTL. `stored_at` is assigned by the cache.
pub fn (mut c Cache) put_entry(entry CacheEntry) bool {
	if entry.uri.len == 0 {
		return false
	}
	if entry.data.len > c.config.max_bytes {
		return false
	}
	if entry.uri in c.entries {
		c.remove(entry.uri)
	}
	mut stored := CacheEntry{
		uri:       entry.uri
		data:      entry.data
		mime_type: entry.mime_type
		digest:    entry.digest
		ttl_ms:    entry.ttl_ms
		stored_at: c.now()
	}
	c.entries[stored.uri] = stored
	c.order << stored.uri
	c.bytes += stored.data.len
	c.evict()
	return true
}

// invalidate drops one URI, for example after a resource update notification.
pub fn (mut c Cache) invalidate(uri string) {
	c.remove(uri)
}

// clear drops every entry. Cumulative counters are kept.
pub fn (mut c Cache) clear() {
	c.entries = map[string]CacheEntry{}
	c.order = []
	c.bytes = 0
}

// stats returns a snapshot of occupancy and counters.
pub fn (c &Cache) stats() CacheStats {
	return CacheStats{
		entries:   c.entries.len
		bytes:     c.bytes
		hits:      c.hits
		misses:    c.misses
		evictions: c.evictions
		expired:   c.expired
	}
}

fn (c &Cache) now() i64 {
	if c.now_override > 0 {
		return c.now_override
	}
	return time.now().unix_milli()
}

fn (c &Cache) ttl_for(entry CacheEntry) i64 {
	if entry.ttl_ms >= 0 && entry.ttl_ms < c.config.ttl_ms {
		return entry.ttl_ms
	}
	return c.config.ttl_ms
}

fn (mut c Cache) touch(uri string) {
	for i, item in c.order {
		if item == uri {
			if i == c.order.len - 1 {
				return
			}
			c.order.delete(i)
			c.order << uri
			return
		}
	}
}

fn (mut c Cache) remove(uri string) {
	if uri !in c.entries {
		return
	}
	entry := c.entries[uri]
	c.bytes -= entry.data.len
	c.entries.delete(uri)
	for i, item in c.order {
		if item == uri {
			c.order.delete(i)
			break
		}
	}
}

fn (mut c Cache) evict() {
	for c.entries.len > c.config.max_entries || c.bytes > c.config.max_bytes {
		if c.order.len == 0 {
			break
		}
		oldest := c.order[0]
		c.remove(oldest)
		c.evictions++
	}
}

module vfs

fn new_test_cache(max_entries int, max_bytes int, ttl_ms i64) Cache {
	mut cache := new_cache(CacheConfig{
		max_entries: max_entries
		max_bytes:   max_bytes
		ttl_ms:      ttl_ms
	}) or { panic(err.msg()) }
	cache.now_override = 1000
	return cache
}

fn must_get(mut cache Cache, uri string) CacheEntry {
	return cache.get(uri) or { panic('missing ${uri}') }
}

fn assert_missing(mut cache Cache, uri string) {
	if entry := cache.get(uri) {
		assert false, 'expected ${uri} to be missing, got ${entry.data.len} bytes'
	}
}

fn test_put_and_get() {
	mut cache := new_test_cache(4, 1024, 100)
	assert cache.put('a', 'alpha'.bytes())
	entry := must_get(mut cache, 'a')
	assert entry.data.bytestr() == 'alpha'
	assert entry.stored_at == 1000
}

fn test_expiry() {
	mut cache := new_test_cache(4, 1024, 100)
	assert cache.put('a', 'alpha'.bytes())
	cache.now_override = 1099
	must_get(mut cache, 'a')
	cache.now_override = 1100
	assert_missing(mut cache, 'a')
	stats := cache.stats()
	assert stats.expired == 1
	assert stats.entries == 0
}

fn test_per_entry_ttl_takes_precedence() {
	mut cache := new_test_cache(4, 1024, 1000)
	// Zero expires immediately even though the default is a full second.
	assert cache.put_entry(CacheEntry{
		uri:    'zero'
		data:   'x'.bytes()
		ttl_ms: 0
	})
	assert_missing(mut cache, 'zero')
	// A shorter per-entry TTL wins.
	assert cache.put_entry(CacheEntry{
		uri:    'short'
		data:   'x'.bytes()
		ttl_ms: 10
	})
	cache.now_override = 1009
	must_get(mut cache, 'short')
	cache.now_override = 1010
	assert_missing(mut cache, 'short')
	// A longer per-entry TTL loses to the shorter cache default.
	assert cache.put_entry(CacheEntry{
		uri:    'long'
		data:   'x'.bytes()
		ttl_ms: 5000
	})
	// Stored at 1010, so the 1000 ms default expires it at 2010.
	cache.now_override = 2009
	must_get(mut cache, 'long')
	cache.now_override = 2010
	assert_missing(mut cache, 'long')
}

fn test_lru_eviction_by_bytes() {
	mut cache := new_test_cache(10, 10, 1000)
	assert cache.put('a', 'aaaa'.bytes())
	assert cache.put('b', 'bbbb'.bytes())
	must_get(mut cache, 'a')
	// b is now the least recently used entry and the only one that can go.
	assert cache.put('c', 'cccc'.bytes())
	assert cache.stats().entries == 2
	assert_missing(mut cache, 'b')
	must_get(mut cache, 'a')
	must_get(mut cache, 'c')
}

fn test_entry_capacity() {
	mut cache := new_test_cache(2, 1024, 1000)
	assert cache.put('a', [u8(1)])
	assert cache.put('b', [u8(2)])
	assert cache.put('c', [u8(3)])
	assert cache.stats().entries == 2
	assert_missing(mut cache, 'a')
	must_get(mut cache, 'b')
	must_get(mut cache, 'c')
}

fn test_oversized_entry_is_not_cached() {
	mut cache := new_test_cache(4, 4, 1000)
	assert !cache.put('big', '12345'.bytes())
	stats := cache.stats()
	assert stats.entries == 0
	assert stats.evictions == 0
}

fn test_invalidate() {
	mut cache := new_test_cache(4, 1024, 1000)
	assert cache.put('a', 'x'.bytes())
	cache.invalidate('a')
	assert_missing(mut cache, 'a')
	cache.invalidate('missing')
	assert cache.stats().entries == 0
}

fn test_clear_keeps_counters() {
	mut cache := new_test_cache(4, 1024, 1000)
	assert cache.put('a', 'x'.bytes())
	entry := must_get(mut cache, 'a')
	assert entry.uri == 'a'
	cache.clear()
	stats := cache.stats()
	assert stats.entries == 0
	assert stats.bytes == 0
	assert stats.hits == 1
}

fn test_stats() {
	mut cache := new_test_cache(1, 100, 1000)
	assert cache.put('a', 'aaa'.bytes())
	assert cache.put('b', 'bb'.bytes())
	entry := must_get(mut cache, 'b')
	assert entry.data.bytestr() == 'bb'
	assert_missing(mut cache, 'a')
	stats := cache.stats()
	assert stats.entries == 1
	assert stats.bytes == 2
	assert stats.evictions == 1
	assert stats.hits == 1
	assert stats.misses == 1
}

fn test_put_replaces_existing_entry() {
	mut cache := new_test_cache(4, 1024, 1000)
	assert cache.put('a', 'old'.bytes())
	cache.now_override = 1001
	assert cache.put('a', 'new'.bytes())
	entry := must_get(mut cache, 'a')
	assert entry.data.bytestr() == 'new'
	assert entry.stored_at == 1001
	assert cache.stats().entries == 1
	assert cache.stats().bytes == 3
}

fn test_entry_metadata_roundtrip() {
	mut cache := new_test_cache(4, 1024, 1000)
	assert cache.put_entry(CacheEntry{
		uri:       'res://a'
		data:      'body'.bytes()
		mime_type: 'text/plain'
		digest:    'sha256:abc'
	})
	entry := must_get(mut cache, 'res://a')
	assert entry.mime_type == 'text/plain'
	assert entry.digest == 'sha256:abc'
	assert entry.data.bytestr() == 'body'
}

fn test_invalid_config() {
	new_cache(CacheConfig{}) or {
		assert err.msg().contains('max_entries')
		return
	}
	assert false, 'an empty config should be rejected'
}

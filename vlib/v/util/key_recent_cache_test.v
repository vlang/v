module util

fn test_key_recent_cache_starts_empty() {
	cache := KeyRecentCache{}
	state, value := cache.get('a', 'b', 'c')
	assert state == 0
	assert value == ''
}

fn test_key_recent_cache_returns_hits_and_known_misses() {
	mut cache := KeyRecentCache{}
	cache.put('alpha', 'beta', 'gamma', 1, 'value')
	hit_state, hit_value := cache.get('alpha', 'beta', 'gamma')
	assert hit_state == 1
	assert hit_value == 'value'
	// The key is copied, so a separately allocated copy of the same spelling hits.
	fresh := 'alp' + 'ha'
	copy_state, copy_value := cache.get(fresh, 'beta', 'gamma')
	assert copy_state == 1
	assert copy_value == 'value'
	// A miss is remembered too, and its stored value is returned as stored.
	cache.put('alpha', 'beta', 'gamma', -1, '')
	miss_state, miss_value := cache.get('alpha', 'beta', 'gamma')
	assert miss_state == -1
	assert miss_value == ''
	// Putting the key again replaces the state and the value of the slot.
	cache.put('alpha', 'beta', 'gamma', 1, 'new')
	replaced_state, replaced_value := cache.get('alpha', 'beta', 'gamma')
	assert replaced_state == 1
	assert replaced_value == 'new'
}

fn test_key_recent_cache_bounds_the_key_storage() {
	mut cache := KeyRecentCache{}
	fits := 'a'.repeat(key_recent_key_cap)
	cache.put(fits, '', '', 1, 'fits')
	state, value := cache.get(fits, '', '')
	assert state == 1
	assert value == 'fits'
	over := 'a'.repeat(key_recent_key_cap + 1)
	cache.put(over, '', '', 1, 'over')
	state2, value2 := cache.get(over, '', '')
	assert state2 == 0
	assert value2 == ''
}

fn test_key_recent_cache_compares_the_stored_bytes() {
	mut cache := KeyRecentCache{}
	cache.put('abcd', '', '', 1, 'v')
	state, _ := cache.get('abcd', '', '')
	assert state == 1
	// Corrupt the stored key while keeping its recorded length: a hit needs the
	// bytes, not only the lengths, to match.
	slot := key_recent_slot('abcd', '', '')
	cache.keys[slot * key_recent_key_cap] = `z`
	corrupted, _ := cache.get('abcd', '', '')
	assert corrupted == 0
}

fn test_key_part_hash_samples_both_ends_and_the_middle() {
	assert key_part_hash('') == 0
	allocated := 'x' + 'yz'
	assert key_part_hash(allocated) == key_part_hash('xyz')
	assert key_part_hash('abc') != key_part_hash('abd')
	assert key_recent_slot('a', 'b', 'c') in 0 .. key_recent_slots
}

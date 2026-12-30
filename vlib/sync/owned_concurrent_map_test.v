// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_concurrent_map_scope() {
	owner := sync.new_owned_concurrent_map[string, string]()
	m := owner.get()
	m.store('key'.repeat(100), 'value'.repeat(100))
	assert (m.load('key'.repeat(100)) or { '' }).len == 500
	assert m.len() == 1
}

fn test_owned_concurrent_map_early_drop() {
	mut owner := sync.new_owned_concurrent_map[int, int]()
	owner.drop()
	owner.drop()
}

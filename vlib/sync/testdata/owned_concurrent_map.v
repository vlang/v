module main

import sync

fn use_empty_map() {
	owner := sync.new_owned_concurrent_map[int, int]()
	assert owner.get().len() == 0
}

fn use_populated_map() {
	owner := sync.new_owned_concurrent_map[int, int]()
	m := owner.get()
	m.store(-42, 7)
	assert (m.load(-42) or { panic('missing key') }) == 7
	value, loaded := m.load_or_store(1000, 9)
	assert !loaded && value == 9
	m.delete(-42)
	assert m.len() == 1
}

fn main() {
	eprintln('begin maps')
	for _ in 0 .. 10 {
		use_empty_map()
		use_populated_map()
	}
	eprintln('end maps')
}

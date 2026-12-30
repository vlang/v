module main

import sync

fn use_empty_map() {
	owner := sync.new_owned_concurrent_map[int, int]()
	assert owner.get().len() == 0
}

fn main() {
	eprintln('begin maps')
	for _ in 0 .. 10 {
		use_empty_map()
	}
	eprintln('end maps')
}

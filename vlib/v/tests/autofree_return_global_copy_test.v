// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// A function that returns a global on one path and a fresh copy on another
// must not let the caller free the global's storage.
__global shared_items []Item

struct Item {
	name string
}

fn make(item Item, n int) []Item {
	if n == 0 {
		return shared_items
	}
	return shared_items.clone()
}

fn use(item Item) int {
	a := make(item, 0)
	return a.len
}

fn test_return_global_or_copy_is_safe() {
	item := Item{'n'.repeat(20)}
	shared_items = [item]
	assert use(item) == 1
	assert shared_items[0].name == item.name
}

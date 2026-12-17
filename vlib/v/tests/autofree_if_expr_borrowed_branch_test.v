// vtest vflags: -autofree -gc none -enable-globals
// A local set by an `if` or `match` expression owns its value, so a branch that
// yields a parameter gives it a copy: dropping the local must not free the caller's
// value. A type with its own `free()` that holds a resource handle, even in a nested
// struct, and has no `clone()` can't be copied, so the branch keeps borrowing it.
struct Item {
	name string
	tags []string
}

__global closed = []int{}

struct Handle {
	fd int
}

struct Resource {
	handle Handle
	name   string
}

fn (mut r Resource) free() {
	closed << r.handle.fd
	unsafe { r.name.free() }
}

fn pick_resources(first bool, resources []Resource) int {
	picked := if first { resources } else { resources }
	return picked.len
}

fn resources_round(n int) {
	resources := [Resource{Handle{1}, text('a')}, Resource{Handle{2}, text('b')}]
	assert pick_resources(true, resources) == 2
	assert resources[0].name == 'aa'
}

fn text(s string) string {
	return s.repeat(2)
}

fn body_len(identifier string) int {
	body := if identifier.starts_with('"') {
		identifier[1..identifier.len - 1].replace('""', '"')
	} else {
		identifier
	}
	return body.len
}

fn pick_name(kind int, name string) int {
	picked := match kind {
		0 { text('zero') }
		1 { name }
		else { text('other') }
	}
	return picked.len
}

fn pick_tags(fresh bool, tags []string) int {
	picked := if fresh { [text('t')] } else { tags }
	return picked.len
}

fn pick_item(fresh bool, item Item) string {
	picked := if fresh {
		Item{text('f'), [text('g')]}
	} else {
		item
	}
	return picked.tags[0]
}

fn test_if_expr_with_borrowed_string_branch() {
	name := text('users')
	assert body_len(name) == 10
	assert body_len(name) == 10
	assert name == 'usersusers'
	quoted := '"' + text('a') + '"'
	assert body_len(quoted) == 2
	assert quoted == '"aa"'
}

fn test_match_expr_with_borrowed_string_branch() {
	name := text('n')
	assert pick_name(1, name) == 2
	assert pick_name(1, name) == 2
	assert pick_name(0, name) == 8
	assert name == 'nn'
}

fn test_if_expr_with_borrowed_array_branch() {
	tags := [text('a'), text('b')]
	assert pick_tags(false, tags) == 2
	assert pick_tags(true, tags) == 1
	assert tags == ['aa', 'bb']
}

fn test_if_expr_with_borrowed_struct_branch() {
	item := Item{text('i'), [text('t')]}
	assert pick_item(false, item) == 'tt'
	assert pick_item(true, item) == 'gg'
	assert item.name == 'ii'
	assert item.tags == ['tt']
}

fn test_if_expr_with_borrowed_nested_handle_branch() {
	closed.clear()
	resources_round(2)
	closed.sort()
	assert closed == [1, 2]
}

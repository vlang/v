// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none -enable-globals
// A map value or array element read as the result of an if or match expression is copied,
// so the container keeps its value. A struct with a custom `free()` and no `clone()` holds a
// resource the default clone would share, so it still moves out.
struct Item {
	name string
	tags []string
}

__global closed = []int{}

struct Handle {
	fd   int
	name string
}

fn (mut h Handle) free() {
	closed << h.fd
	unsafe { h.name.free() }
}

struct ClonedHandle {
	fd   int
	name string
}

fn (h ClonedHandle) clone() ClonedHandle {
	return ClonedHandle{h.fd + 10, h.name.clone()}
}

fn (mut h ClonedHandle) free() {
	closed << h.fd
	unsafe { h.name.free() }
}

fn pick_handle(items []Handle, first bool) int {
	picked := if first { items[0] } else { items[1] }
	return picked.fd
}

fn handle_round(n int) {
	items := [Handle{1, 'a'.repeat(n)}, Handle{2, 'b'.repeat(n)}]
	assert pick_handle(items, true) == 1
}

fn pick_cloned(items []ClonedHandle, first bool) int {
	picked := if first { items[0] } else { items[1] }
	return picked.fd
}

fn cloned_round(n int) {
	items := [ClonedHandle{1, 'a'.repeat(n)}, ClonedHandle{2, 'b'.repeat(n)}]
	assert pick_cloned(items, true) == 11
	assert items[0].name == 'aa'
}

fn sql_state(mut fields map[string]string, n int) string {
	fields['C'] = '23505'.repeat(n)
	code := if fields['C'] == 'XX000' { '00000' } else { fields['C'] }
	return code + '/' + fields['C']
}

fn fresh_or_read(fields map[string]string, fresh bool, n int) string {
	value := if fresh { 'f'.repeat(n) } else { fields['C'] }
	return value
}

fn matched(items []Item, i int) Item {
	item := match i {
		0 { items[0] }
		1 { items[1] }
		else { Item{} }
	}
	return item
}

fn test_a_branch_result_read_from_a_map_is_a_copy() {
	mut fields := map[string]string{}
	for _ in 0 .. 3 {
		assert sql_state(mut fields, 2) == '2350523505/2350523505'
		assert fields['C'] == '2350523505'
		assert fresh_or_read(fields, true, 2) == 'ff'
		assert fresh_or_read(fields, false, 2) == '2350523505'
		assert fields['C'] == '2350523505'
	}
}

fn test_a_branch_result_read_from_an_array_is_a_copy() {
	items := [Item{'a'.repeat(2), ['x'.repeat(2)]}, Item{'b'.repeat(2), []}]
	for _ in 0 .. 3 {
		assert matched(items, 0).name == 'aa'
		assert matched(items, 0).tags == ['xx']
		assert matched(items, 1).name == 'bb'
		assert matched(items, 2).name == ''
	}
	assert items[0].name == 'aa'
	assert items[0].tags == ['xx']
	assert items[1].name == 'bb'
}

fn test_a_branch_result_with_a_custom_free_and_no_clone_is_not_shared() {
	closed.clear()
	handle_round(2)
	assert closed.filter(it == 1).len == 1, '${closed}'
}

fn test_a_branch_result_with_a_custom_free_and_clone_is_cloned() {
	closed.clear()
	cloned_round(2)
	assert closed.filter(it == 11).len == 1, '${closed}'
	assert closed.filter(it == 1).len == 1, '${closed}'
}

@[manualfree]
fn manual_handle(items []ClonedHandle, first bool) int {
	picked := if first { items[0] } else { items[1] }
	return picked.fd
}

fn test_manualfree_branch_read_does_not_clone() {
	items := [ClonedHandle{1, 'a'.repeat(2)}, ClonedHandle{2, 'b'.repeat(2)}]
	assert manual_handle(items, true) == 1
}

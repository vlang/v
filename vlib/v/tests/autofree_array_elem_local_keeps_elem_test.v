// vtest vflags: -autofree -gc none
struct Column {
	name string
}

fn test_local_copied_from_array_element_keeps_element() {
	columns := [Column{'v'.repeat(2)}]
	for _ in 0 .. 2 {
		for i in 1 .. 2 {
			column := columns[i - 1]
			assert column.name == 'vv'
		}
	}
	assert columns[0].name == 'vv'
}

fn test_string_element_is_not_moved_out() {
	names := ['n'.repeat(2)]
	n := names[0]
	assert n == 'nn'
	assert names[0] == 'nn'
}

// The local gets its own copy, so it outlives its container, and deleting or
// replacing the element doesn't affect it.
fn text(s string) string {
	return s.repeat(2)
}

struct Res {
	name string
	tags []string
}

fn first_of_local(s string) Res {
	items := [Res{text(s), [text('t')]}, Res{text('b'), []}]
	item := items[0]
	return item
}

fn first_string_of_local(s string) string {
	items := [text(s), text('z')]
	item := items[0]
	return item
}

fn copy_then_delete(s string) string {
	mut items := [text(s), text('z')]
	item := items[0]
	items.delete(0)
	items[0] = text('q')
	assert items == ['qq']
	return item
}

fn test_copy_outlives_its_container() {
	r := first_of_local('a')
	assert r.name == 'aa'
	assert r.tags == ['tt']
	assert first_string_of_local('c') == 'cc'
}

fn test_copy_survives_delete_and_replace() {
	assert copy_then_delete('d') == 'dd'
}

// A type with its own free() and a handle field but no clone() can't be copied
// (a default copy would share the handle), so reading it into a local from an owned
// local array still moves it out of its slot: it's freed once, not twice.
struct Handle {
	id    int
	frees &int = unsafe { nil }
}

fn (h &Handle) free() {
	if h.frees != unsafe { nil } {
		unsafe {
			(*h.frees)++
		}
	}
}

fn handle_id(frees &int) int {
	handles := [Handle{
		id:    7
		frees: frees
	}]
	h := handles[0]
	return h.id
}

fn test_handle_without_clone_is_freed_once() {
	mut frees := 0
	assert handle_id(&frees) == 7
	assert frees == 1
}

fn nested_handle_id(frees &int) int {
	handles := [[Handle{
		id:    8
		frees: frees
	}]]
	h := handles[0][0]
	return h.id
}

fn test_nested_handle_without_clone_is_freed_once() {
	mut frees := 0
	assert nested_handle_id(&frees) == 8
	assert frees == 1
}

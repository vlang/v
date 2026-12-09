// vtest vflags: -gc none -autofree -d track_heap -nocache

#include "@VEXEROOT/vlib/v/tests/testdata/autofree_heap_tracking.h"

fn C.autofree_heap_start()
fn C.autofree_heap_live() int
fn C.autofree_heap_allocations() int
fn C.autofree_heap_bad_frees() int

fn copy_ints(values []int) []int {
	return values.clone()
}

fn copy_values[T](values []T) []T {
	return values.clone()
}

fn copy_text(value string) string {
	return value.clone()
}

fn copy_map(values map[string]int) map[string]int {
	return values.clone()
}

fn forwarded_copy(values []int) []int {
	result := copy_ints(values)
	return result
}

fn inspect_borrowed(values []int, text string, words map[string]int) {
	assert values.len == 3 && values[0] == 1 && values[2] == 3
	assert text == 'kept alive'
	assert words['one'] == 1
}

fn inspect_borrowed_strings(text string) {
	values := [text]
	mut appended := []string{}
	appended << text
	words := {
		'key': text
	}
	assert values[0] == 'kept alive'
	assert appended[0] == 'kept alive'
	assert words['key'] == 'kept alive'
}

@[noinline]
fn use_returned_clones() {
	values := [1, 2, 3]
	copy := copy_ints(values)
	generic_copy := copy_values(values)
	forwarded := forwarded_copy(values)
	text := 'kept alive'.clone()
	text_copy := copy_text(text)
	words := {
		'one': 1
	}
	word_copy := copy_map(words)
	inspect_borrowed(values, text, words)
	assert values == copy
	assert generic_copy == values
	assert forwarded == values
	assert text_copy == text
	assert word_copy['one'] == words['one']
}

// A user method called clone is still allowed to return its borrowed receiver.
struct CloneView {
	values []int
}

fn (view CloneView) clone() CloneView {
	return view
}

fn inspect_custom_clone(view CloneView) {
	copy := view.clone()
	assert copy.values[0] == 7
}

@[noinline]
fn use_borrowed_custom_clone() {
	view := CloneView{ values: [7, 8] }
	inspect_custom_clone(view)
	assert view.values.len == 2 && view.values[0] == 7 && view.values[1] == 8
	// This control retains the caller's struct storage; whole-struct autofree
	// inference is outside the builtin-container cleanup exercised here.
	unsafe { view.values.free() }
}

type BorrowedText = string

fn (text BorrowedText) clone() BorrowedText {
	return text
}

fn inspect_alias_clone(text BorrowedText) {
	copy := text.clone()
	assert string(copy) == 'kept alive'
}

@[noinline]
fn use_borrowed_alias_clone() {
	text := 'kept alive'.clone()
	inspect_alias_clone(BorrowedText(text))
	assert text == 'kept alive'
}

@[noinline]
fn empty_scope() {}

fn test_autofree_releases_returned_builtin_clones() {
	C.autofree_heap_start()
	empty_scope()
	assert C.autofree_heap_live() == 0
	assert C.autofree_heap_allocations() == 0
	assert C.autofree_heap_bad_frees() == 0
	C.autofree_heap_start()
	use_returned_clones()
	assert C.autofree_heap_live() == 0
	assert C.autofree_heap_allocations() > 0
	assert C.autofree_heap_bad_frees() == 0
}

fn test_autofree_keeps_borrowed_custom_clone_storage_alive() {
	C.autofree_heap_start()
	use_borrowed_custom_clone()
	assert C.autofree_heap_live() == 0
	assert C.autofree_heap_allocations() > 0
	assert C.autofree_heap_bad_frees() == 0
	C.autofree_heap_start()
	use_borrowed_alias_clone()
	assert C.autofree_heap_live() == 0
	assert C.autofree_heap_allocations() > 0
	assert C.autofree_heap_bad_frees() == 0
}

fn test_autofree_preserves_borrowed_container_elements() {
	// These containers hold borrowed strings, so whole-element destruction is
	// not inferred merely because the container's allocation belongs to a local.
	text := 'kept alive'.clone()
	inspect_borrowed_strings(text)
	assert text == 'kept alive'
}

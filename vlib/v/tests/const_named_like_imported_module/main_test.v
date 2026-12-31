module main

import a.store
import a.store as items
import a.store as text
import a.other
import a.server

struct Library {
	clear fn (int) int  = unsafe { nil }
	find  fn (int) ?int = unsafe { nil }
}

const library = Library{
	clear: fn (n int) int {
		return n + 10
	}
	find:  fn (n int) ?int {
		return n + 20
	}
}

fn test_imported_module_wins_over_const_with_method() {
	other.run()!
	n := server.start()!
	assert n == 3
}

// `other` has a private constant with the name of each module below, and
// `Library` has function fields with the names of the called functions.
fn test_imported_module_wins_over_private_const_of_another_module() {
	assert store.clear('text') == 4
	assert store.find('text') or { 0 } == 4
	assert store.find('') or { -1 } == -1
	assert store.str() == 'module'
	assert other.len() == 310
}

// The names of these functions are also builtin methods of the constant's type.
fn test_import_alias_wins_over_private_const_of_another_module() {
	assert items.clear('text') == 4
	assert items.clone() == 7
	assert items.contains(2) == 'module 2'
	assert items.str() == 'module'
	assert text.clone() == 7
	assert text.contains(2) == 'module 2'
	assert text.str() == 'module'
}

// A call on a string constant with literal arguments is computed by the compiler.
fn test_module_function_is_not_folded_from_a_private_string_const() {
	assert text.starts_with('p') == 'module p'
	assert text.to_upper() == 'module upper'
	assert text.len() == 5
	len := text.len
	assert len() == 5
}

// The code of a template belongs to the file that expands it.
fn test_imported_module_wins_in_a_template() {
	names := ['a', 'bc']
	lines := $tmpl('page.txt').split_into_lines()
	assert lines == ['limit 9 9 9', 'call 4 module 2 module upper', 'a 1', 'bc 2']
}

fn triple(n int) int {
	return n * 3
}

// `other` has a private constant with a function value and this name.
fn test_own_function_wins_over_private_const_of_another_module() {
	assert triple(4) == 12
	assert [1, 2].map(triple(it)) == [3, 6]
	call := triple
	assert call(5) == 15
}

fn test_function_field_of_a_visible_const() {
	assert library.clear(1) == 11
	assert library.find(1)? == 21
	assert other.call_field(1) == 101
}

fn test_const_of_the_same_module_wins_over_import() {
	assert other.read() == '[1, 2, 3] 2 4'
}

// These expressions belong to `other`, where `items` is a constant, and are
// expanded in this file, where it is a module.
fn test_default_values_and_generic_bodies_keep_their_own_imports() {
	assert other.describe() == '[1, 2, 3]'
	assert other.has('x') == 'x true [1, 2, 3] 9 PRIVATE'
}

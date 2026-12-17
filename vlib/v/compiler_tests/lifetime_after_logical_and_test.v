import os
import v.tempname

// Keep the exact separators inside the source. Formatting a declaration
// would move the comment or collapse the space between && and the lifetime.
fn test_logical_and_and_double_references_with_ownership() {
	root := os.join_path(os.vtmp_dir(), 'logical_and_lifetimes_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, "fn deref['a](p &&'a int) int {
	return unsafe { **p }
}

// Whitespace or a comment between the reference prefix and its lifetime does
// not turn `&&` into the logical operator.
fn deref_spaced['a](p && 'a int) int {
	return unsafe { **p }
}

fn deref_commented['a](p && /* annotation */ 'a int) int {
	return unsafe { **p }
}

// A later apostrophe must not make the parameter list look like the start of a
// string, and neither must one inside a comment.
fn deref_later_apostrophe['a](p &&'a int) int {
	text := ' annotation'
	assert text.len == 11
	return unsafe { **p }
}

fn deref_comment_apostrophe['a](p &&'a int /* ' annotation */) int {
	return unsafe { **p }
}

// A later quote can even be followed by a valid expression operator or terminator.
fn deref_operator['a](p &&'a int) int {
	text := ' + annotation'
	assert text.len == 13
	return deref(p)
}

fn deref_comment_operator['a](p &&'a int /* ' + annotation */) int {
	return deref(p)
}

fn deref_terminator['a](offset int, p &&'a int) int {
	text := ';'
	assert text.len == 1
	return deref(p) + offset
}

fn deref_modified['a](mut p &&'a int) int {
	println('+')
	return unsafe { **p }
}

fn deref_multiline['a](
	offset int
	p &&'a int
) int {
	println('+')
	return unsafe { **p } + offset
}

fn nested['a](p map[string]&&'a int) int {
	println('+')
	return p.len
}

fn accepts(ok bool) bool {
	return ok
}

fn yes() bool {
	return true
}

fn check_same_line() {
	ok := yes() && 'a b'.contains('b') println(ok)
	assert ok
}

const enabled_by_default = true

struct Holder['a] {
	active bool =
		enabled_by_default && 'a b'.contains('b')
	continued bool = enabled_by_default
		&& 'a b'.contains('b')
	continued_call bool = yes()
		&& 'a b'.contains('b')
	grouped bool = (yes()
		&& 'grouped value'.contains('value'))
	nested bool = ((yes()
		&& 'nested value'.contains('value')))
	value &&'a int
	label string = '+'
}

struct PublicHolder['a] {
	pub value &&'a int
	label string = '+'
}

struct GroupedHolder['a] {
	x, y &&'a int
	label string = '+'
}

struct PublicGroupedHolder['a] {
	pub mut x, y &&'a int
	label string = '+'
}

interface Reader {
	first() int
	second['a](p &'a int) &'a int
}

fn main() {
	println('+')
	check_same_line()
	p := ['a b', 'c d']
	ok := 'a b' in p && 'c d' in p
	assert ok
	value := 7
	pointer := &value
	assert deref(&pointer) == 7
	assert deref_spaced(&pointer) == 7
	assert deref_commented(&pointer) == 7
	assert deref_later_apostrophe(&pointer) == 7
	assert deref_comment_apostrophe(&pointer) == 7
	assert deref_operator(&pointer) == 7
	assert deref_comment_operator(&pointer) == 7
	assert deref_terminator(0, &pointer) == 7
	enabled := true
	// End the preceding statement in a name before both grouping and a call.
	assert enabled
	assert (enabled && 'c d' in p) && enabled
	accepts(enabled && 'c d' in p)
	assert accepts(enabled && 'c d' in p)
	assert p.len > 0 && 'c d' in p
}
")!
	result := os.exec([@VEXE, '-d', 'ownership', 'run', path])
	assert result.exit_code == 0, result.output
}

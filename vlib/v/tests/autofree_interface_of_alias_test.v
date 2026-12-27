import os

// An interface value that contains an alias of a string must keep the alias, because the methods
// belong to the alias, and it must not be freed as a string.
type Text = string

fn (t Text) size() int {
	return string(t).len
}

interface Sized {
	size() int
}

struct Holder {
	text Text
	name Text
}

fn repeated(s string, n int) string {
	return s.repeat(n)
}

fn field(h &Holder) Sized {
	return h.text
}

fn chosen(h &Holder, b bool) Sized {
	return if b { h.text } else { h.name }
}

fn cast(s string) Sized {
	return Text(s)
}

fn alias(t Text) Sized {
	return t
}

fn test_interface_keeps_the_alias_of_a_copied_string() {
	h := Holder{
		text: Text(repeated('a', 3))
		name: Text(repeated('b', 4))
	}
	for _ in 0 .. 3 {
		a := field(&h)
		b := chosen(&h, true)
		c := chosen(&h, false)
		assert a.size() == 3
		assert b.size() == 3
		assert c.size() == 4
	}
	assert string(h.text) == 'aaa'
	assert string(h.name) == 'bbbb'
}

fn sizes(n int) int {
	s := repeated('c', n)
	t := Text(repeated('d', n + 1))
	a := cast(s)
	b := alias(t)
	total := a.size() + b.size()
	assert s == 'c'.repeat(n)
	assert string(t) == 'd'.repeat(n + 1)
	return total
}

fn test_interface_of_a_parameter_is_not_freed_as_a_string() {
	for n in 1 .. 50 {
		assert sizes(n) == 2 * n + 1
	}
}

// The free of an interface value as a string reads past the end of the value, which does not
// always fail, so this looks for it in the C code.
fn test_no_string_free_of_an_interface() {
	source := os.join_path(os.vtmp_dir(), 'autofree_interface_of_alias_${os.getpid()}.v')
	output := source + '.c'
	defer {
		os.rm(source) or {}
		os.rm(output) or {}
	}
	os.write_file(source, "type Text = string

fn (t Text) size() int {
	return string(t).len
}

interface Sized {
	size() int
}

fn cast(s string) Sized {
	return Text(s)
}

fn chosen(s string, t string, first bool) Sized {
	return if first { Text(s) } else { Text(t) }
}

fn main() {
	source := 'a'.repeat(3)
	boxed_value := cast(source)
	println(boxed_value.size())
	boxed_result := chosen(source, 'b'.repeat(4), false)
	println(boxed_result.size())
}
")!
	res := os.exec([@VEXE, '-autofree', '-gc', 'none', '-o', output, source])
	assert res.exit_code == 0, res.output
	code := os.read_file(output)!
	assert code.contains('string__free(&(source))')
	assert !code.contains('string__free(&(boxed_value))')
	assert !code.contains('string__free(&(boxed_result))')
}

import os

// A generic function that removes an element and then returns it must copy it before the array or
// the map frees it. The caller frees the copy.
const autofree_generic_removed_element_source = "import os

type Value = Row | int | string

struct Row {
	name string
}

struct Stack[T] {
mut:
	items []T
	top   T
}

fn (mut s Stack[T]) pop() T {
	last := s.items[s.items.len - 1]
	s.items.delete_last()
	return last
}

fn (mut s Stack[T]) replace(value T) T {
	old := s.top
	s.top = value
	return old
}

fn pop[T](mut list []T) T {
	last := list[list.len - 1]
	list.delete_last()
	return last
}

fn pop_or_peek[T](mut list []T, take bool) T {
	if take {
		last := list[list.len - 1]
		list.delete_last()
		return last
	}
	return list[0]
}

fn pop_or_default[T](mut list []T, fallback T) T {
	if list.len == 0 {
		return fallback
	}
	last := list[list.len - 1]
	list.delete_last()
	return last
}

fn pop_first[T](mut list []T) ?T {
	if list.len == 0 {
		return none
	}
	first := list[0]
	list.delete(0)
	return first
}

fn remove[T](mut values map[string]T, key string) ?T {
	value := values[key] or { return none }
	values.delete(key)
	return value
}

// The array still owns this element.
fn peek[T](mut list []T) T {
	value := list[0]
	return value
}

fn text(value Value) string {
	return match value {
		Row { value.name.clone() }
		int { value.str() }
		string { value.clone() }
	}
}

fn strings(n int) int {
	mut list := ['a'.repeat(n), 'b'.repeat(n), 'c'.repeat(n)]
	last := pop(mut list)
	assert last == 'c'.repeat(n)
	first := pop_first(mut list) or { return 0 }
	assert first == 'a'.repeat(n)
	mut stack := Stack[string]{['d'.repeat(n), 'e'.repeat(n)], 'f'.repeat(n)}
	popped := stack.pop()
	assert popped == 'e'.repeat(n)
	mut values := {
		'x': 'g'.repeat(n)
	}
	removed := remove(mut values, 'x') or { return 0 }
	assert removed == 'g'.repeat(n)
	assert list.len == 1 && list[0] == 'b'.repeat(n)
	assert stack.items.len == 1 && stack.items[0] == 'd'.repeat(n) && values.len == 0
	return last.len + first.len + popped.len + removed.len
}

fn mixed(n int) int {
	mut list := [Value(Row{'a'.repeat(n)}), Value(Row{'b'.repeat(n)})]
	first := pop_or_peek(mut list, false)
	last := pop_or_peek(mut list, true)
	first_text := text(first)
	last_text := text(last)
	assert first_text == 'a'.repeat(n)
	assert last_text == 'b'.repeat(n)
	assert list.len == 1
	return first_text.len + last_text.len
}

fn defaults(n int) int {
	mut list := [Value(Row{'a'.repeat(n)})]
	fallback := Value(Row{'b'.repeat(n)})
	last := pop_or_default(mut list, fallback)
	other := pop_or_default(mut list, fallback)
	last_text := text(last)
	other_text := text(other)
	assert last_text == 'a'.repeat(n)
	assert other_text == 'b'.repeat(n)
	assert text(fallback) == other_text
	mut names := ['c'.repeat(n)]
	name := 'd'.repeat(n)
	popped := pop_or_default(mut names, name)
	missing := pop_or_default(mut names, name)
	assert popped == 'c'.repeat(n)
	assert missing == name
	return last_text.len + other_text.len + popped.len + missing.len
}

fn sums(n int) int {
	mut list := [Value('a'.repeat(n)), Value(Row{'b'.repeat(n)}), Value(Row{'c'.repeat(n)})]
	last := pop(mut list)
	last_text := text(last)
	assert last_text == 'c'.repeat(n)
	first := pop_first(mut list) or { return 0 }
	first_text := text(first)
	assert first_text == 'a'.repeat(n)
	mut stack := Stack[Value]{[Value(1), Value(Row{'e'.repeat(n)})], Value('f'.repeat(n))}
	popped := stack.pop()
	popped_text := text(popped)
	assert popped_text == 'e'.repeat(n)
	next := peek(mut list)
	next_text := text(next)
	assert next_text == 'b'.repeat(n)
	return last_text.len + first_text.len + popped_text.len + next_text.len
}

fn main() {
	n := os.args.len + 3
	strings(n)
	sums(n)
	mixed(n)
	defaults(n)
	mut stack := Stack[string]{[], 'h'.repeat(n)}
	old := stack.replace('i'.repeat(n))
	assert old == 'h'.repeat(n) && stack.top == 'i'.repeat(n)
	eprintln('BEGIN')
	mut sum := 0
	for _ in 0 .. 3 {
		sum += strings(n) + sums(n) + mixed(n) + defaults(n)
	}
	eprintln('END')
	assert sum == 3 * 14 * n
	println('ok')
}
"

fn test_autofree_generic_removed_element() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_removed_element_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generic_removed_element_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}

// V evaluates the base, the index and the slice bounds from left to right. The C backend
// emits them as arguments of one call (`array_slice(base, low, high)`), whose evaluation
// order C leaves unspecified (gcc on x86_64 evaluates them right to left).

struct OrderedFields {
mut:
	before int
	items  []int
	after  int
}

struct OrderedPair {
	before int
	pair   int
	after  int
}

struct OrderedText {
	before int
	text   string
	after  int
}

fn source(mut calls []int) []int {
	calls << 0
	return [0, 1, 2, 3]
}

fn fixed_source(mut calls []int) [4]int {
	calls << 0
	return [0, 1, 2, 3]!
}

fn text_source(mut calls []int) string {
	calls << 0
	return 'abcd'
}

fn bound(mut calls []int, value int) int {
	calls << value
	return value
}

struct Counter {
mut:
	n int
}

fn grow(mut counter Counter) []int {
	counter.n++
	return [0, 1, 2, 3]
}

fn next_bound(mut counter Counter) !int {
	counter.n++
	return counter.n
}

fn replace_items(mut holder OrderedFields) !int {
	holder.items = [9]
	return 0
}

fn test_slice_or_captures_operands_before_propagated_bounds() {
	mut counter := Counter{}
	values := grow(mut counter)[counter.n..next_bound(mut counter)!] or { [4] }
	assert values == [1]
	assert counter.n == 2

	mut holder := OrderedFields{
		items: [10, 20]
	}
	prefix := holder.items[replace_items(mut holder)!..1] or { [4] }
	assert prefix == [10]
	assert holder.items == [9]
}

fn pair(a int, b int) int {
	return a * 10 + b
}

fn test_slice_operands_are_evaluated_left_to_right() {
	mut calls := []int{}
	values := source(mut calls)[bound(mut calls, 1)..bound(mut calls, 3)]
	assert values == [1, 2]
	assert calls == [0, 1, 3]
	calls.clear()
	view := unsafe { source(mut calls)[bound(mut calls, 2)..bound(mut calls, 4)] }
	assert view == [2, 3]
	assert calls == [0, 2, 4]
	calls.clear()
	fixed := fixed_source(mut calls)[bound(mut calls, 1)..bound(mut calls, 3)]
	assert fixed == [1, 2]
	assert calls == [0, 1, 3]
	calls.clear()
	text := text_source(mut calls)[bound(mut calls, 1)..bound(mut calls, 3)]
	assert text == 'bc'
	assert calls == [0, 1, 3]
}

fn test_slice_bound_reads_storage_written_by_base() {
	mut counter := Counter{
		n: 1
	}
	values := grow(mut counter)[0..counter.n]
	assert values == [0, 1]
	assert counter.n == 2
}

fn test_index_operands_are_evaluated_left_to_right() {
	mut calls := []int{}
	value := source(mut calls)[bound(mut calls, 2)]
	assert value == 2
	assert calls == [0, 2]
	calls.clear()
	fixed := fixed_source(mut calls)[bound(mut calls, 3)]
	assert fixed == 3
	assert calls == [0, 3]
}

fn test_struct_fields_keep_order_around_slice_operands() {
	mut calls := []int{}
	mut holder := OrderedFields{
		before: bound(mut calls, 4)
		items:  source(mut calls)[bound(mut calls, 1)..bound(mut calls, 3)]
		after:  bound(mut calls, 5)
	}
	holder.items[0] = 9
	assert holder.items == [9, 2]
	assert holder.before == 4
	assert holder.after == 5
	assert calls == [4, 0, 1, 3, 5]
	calls.clear()
	open := OrderedFields{
		before: bound(mut calls, 4)
		items:  source(mut calls)[1..]
		after:  bound(mut calls, 5)
	}
	assert open.items == [1, 2, 3]
	assert calls == [4, 0, 5]
	calls.clear()
	text := OrderedText{
		before: bound(mut calls, 4)
		text:   text_source(mut calls)[bound(mut calls, 1)..]
		after:  bound(mut calls, 5)
	}
	assert text.text == 'bcd'
	assert calls == [4, 0, 1, 5]
}

fn test_struct_fields_keep_order_around_call_arguments() {
	mut calls := []int{}
	holder := OrderedPair{
		before: bound(mut calls, 4)
		pair:   pair(bound(mut calls, 1), bound(mut calls, 2))
		after:  bound(mut calls, 5)
	}
	assert holder.pair == 12
	assert calls == [4, 1, 2, 5]
}

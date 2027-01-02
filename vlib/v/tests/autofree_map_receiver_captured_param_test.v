// vtest vflags: -autofree
// With -autofree, the transform asks for the type of a receiver such as `items.map(it.plus(k))`.
// That checked the argument again, when `k` was not in scope any more.
struct Item {
	n    int
	tags []string
}

fn (i Item) plus(k int) string {
	return '${i.n + k}'
}

fn join_items(items []Item, k int) string {
	return items.map(it.plus(k)).join(', ')
}

fn describe_items(items []Item, k int) string {
	return '(${items.map(it.plus(k)).join(', ')})'
}

fn join_with_local(items []Item) string {
	offset := items.len
	return items.map(it.plus(offset)).join(', ')
}

fn interpolate_items(items []Item, k int) string {
	return items.map('<${it.plus(k)}>').join(', ')
}

fn join_parenthesized(items []Item, k int) string {
	return items.map((it.plus(k))).join(', ')
}

fn join_infix(items []Item, k int) string {
	return items.map(it.n.str() + k.str()).join(', ')
}

fn join_conditional(items []Item, k int) string {
	return items.map(if k > 0 { it.plus(k) } else { 'none' }).join(', ')
}

fn join_match(items []Item, k int) string {
	return items.map(match k {
		1 { it.plus(k) }
		else { 'other' }
	}).join(', ')
}

fn join_numbers(items []Item, k int) string {
	return items.map(it.n + k).map(it.str() + k.str()).join(', ')
}

fn join_casts(items []Item, k int) string {
	return items.map(i64(it.n + k)).map(it.str()).join(', ')
}

fn join_structs(items []Item, k int) string {
	return items.map(Item{ n: it.n + k }).map(it.plus(k)).join(', ')
}

fn join_nested(items []Item, k int) string {
	return items.map(it.tags.map(it + k.str()).join('-')).join(', ')
}

fn generic_lengths[T](values []T) []int {
	return values.map(it.str()).filter(it != '').map(it.len)
}

fn generic_join[T](values []T, k int) string {
	return values.map(it.str() + k.str()).filter(it != '').join(', ')
}

fn test_map_argument_reads_a_variable_of_the_function() {
	items := [Item{1, ['a', 'b']}, Item{2, ['c']}]
	assert join_items(items, 1) == '2, 3'
	assert describe_items(items, 1) == '(2, 3)'
	assert interpolate_items(items, 1) == '<2>, <3>'
	assert join_with_local(items) == '3, 4'
}

fn test_map_argument_can_be_any_expression() {
	items := [Item{1, ['a', 'b']}, Item{2, ['c']}]
	assert join_parenthesized(items, 1) == '2, 3'
	assert join_infix(items, 1) == '11, 21'
	assert join_conditional(items, 1) == '2, 3'
	assert join_match(items, 1) == '2, 3'
	assert join_numbers(items, 1) == '21, 31'
	assert join_casts(items, 1) == '2, 3'
	assert join_structs(items, 1) == '3, 4'
	assert join_nested(items, 1) == 'a1-b1, c1'
}

fn test_method_chain_in_a_generic_function() {
	assert generic_lengths([1, 22]) == [1, 2]
	assert generic_join([1, 22], 3) == '13, 223'
}

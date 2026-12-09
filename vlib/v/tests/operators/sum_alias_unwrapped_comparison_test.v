type OrderedValue = int | string

type OrderedAny = OrderedValue

fn (a OrderedAny) < (b OrderedAny) bool {
	return (a as int) < (b as int)
}

fn ordered_result(value OrderedAny) !OrderedAny {
	return value
}

fn ordered_option(value OrderedAny) ?OrderedAny {
	return value
}

fn test_sum_alias_comparison_with_result_propagation() ! {
	a := OrderedAny(OrderedValue(1))
	b := OrderedAny(OrderedValue(2))
	assert a < b
	assert a < ordered_result(b)!
	assert !(b < ordered_result(a)!)
	assert ordered_result(a)! < b
	assert ordered_result(a)! < ordered_result(b)!
	assert b > ordered_result(a)!
	assert a <= ordered_result(a)!
	assert b >= ordered_result(a)!
}

fn test_sum_alias_comparison_with_option_propagation() ? {
	a := OrderedAny(OrderedValue(1))
	b := OrderedAny(OrderedValue(2))
	assert a < ordered_option(b)?
	assert !(b < ordered_option(a)?)
	assert ordered_option(a)? < b
	assert ordered_option(a)? < ordered_option(b)?
}

fn test_sum_alias_comparison_with_or_blocks() {
	a := OrderedAny(OrderedValue(1))
	b := OrderedAny(OrderedValue(2))
	assert a < (ordered_result(b) or { a })
	assert (ordered_result(a) or { b }) < b
	assert a < (ordered_option(b) or { a })
	assert (ordered_option(a) or { b }) < b
}

fn ordered_mark(mut trace []int, value int) OrderedAny {
	trace << value
	return OrderedAny(OrderedValue(value))
}

fn ordered_mark_result(mut trace []int, value int) !OrderedAny {
	return ordered_mark(mut trace, value)
}

fn test_sum_alias_comparison_preserves_operand_order() ! {
	mut trace := []int{}
	assert ordered_mark(mut trace, 1) < ordered_mark_result(mut trace, 2)!
	assert trace == [1, 2]
}

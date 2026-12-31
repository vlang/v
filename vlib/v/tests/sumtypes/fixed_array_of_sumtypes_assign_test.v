type Item = []int | bool

fn test_fixed_array_assignment_wraps_array_variants() {
	mut src := [Item(false)]!
	src = [[1, 2]]!
	assert (src[0] as []int) == [1, 2]
	mut items := src[..].clone()
	items << [true, false]
	assert items.len == 3
	assert (items[0] as []int) == [1, 2]
	assert items[1] as bool
	assert !(items[2] as bool)
}

fn test_fixed_array_assignment_sets_each_variant_tag() {
	mut items := [Item(false), Item(true)]!
	items = [true, false]!
	assert items[0] as bool
	assert !(items[1] as bool)
	items = [Item([3, 4]), Item(true)]!
	assert (items[0] as []int) == [3, 4]
	assert items[1] as bool
}

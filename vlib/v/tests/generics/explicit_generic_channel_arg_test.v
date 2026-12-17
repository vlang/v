struct Holder[T] {
	v T
}

fn mk[T]() Holder[T] {
	return Holder[T]{}
}

fn test_explicit_channel_array_generic_argument() {
	q := mk[chan []int]()
	assert typeof(q).name == 'Holder[chan []int]'
	assert typeof(q.v).name == 'chan []int'
}

fn test_explicit_channel_array_generic_function_value() {
	make_holder := mk[chan []int]
	q := make_holder()
	assert typeof(q).name == 'Holder[chan []int]'
	assert typeof(q.v).name == 'chan []int'
}

fn test_explicit_nested_channel_generic_argument() {
	q := mk[chan chan []int]()
	assert typeof(q).name == 'Holder[chan chan []int]'
}

fn test_explicit_channel_fixed_array_generic_argument() {
	q := mk[chan [2]int]()
	assert typeof(q).name == 'Holder[chan [2]int]'
}

fn test_explicit_channel_map_generic_argument() {
	q := mk[chan map[string][]int]()
	assert typeof(q).name == 'Holder[chan map[string][]int]'
}

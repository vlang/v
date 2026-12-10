struct ChannelHolder[T] {
	value T
}

fn new_channel_holder[T]() ChannelHolder[T] {
	return ChannelHolder[T]{}
}

fn channel_holder_for[T]() ChannelHolder[chan []T] {
	return new_channel_holder[chan []T]()
}

fn test_explicit_channel_type_arguments() {
	scalar := new_channel_holder[chan int]()
	assert typeof(scalar).name == 'ChannelHolder[chan int]'

	array := new_channel_holder[chan []int]()
	assert typeof(array).name == 'ChannelHolder[chan []int]'
	assert typeof(array.value).name == 'chan []int'

	fixed := new_channel_holder[chan [2]int]()
	assert typeof(fixed).name == 'ChannelHolder[chan [2]int]'

	mapping := new_channel_holder[chan map[string][]int]()
	assert typeof(mapping).name == 'ChannelHolder[chan map[string][]int]'

	nested := new_channel_holder[chan chan []int]()
	assert typeof(nested).name == 'ChannelHolder[chan chan []int]'
}

fn test_generic_channel_type_arguments_are_substituted() {
	ints := channel_holder_for[int]()
	assert typeof(ints).name == 'ChannelHolder[chan []int]'
	assert typeof(ints.value).name == 'chan []int'

	strings := channel_holder_for[string]()
	assert typeof(strings).name == 'ChannelHolder[chan []string]'
	assert typeof(strings.value).name == 'chan []string'
}

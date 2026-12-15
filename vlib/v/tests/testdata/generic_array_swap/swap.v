module generic_array_swap

@[params]
pub struct SwapOptions {
pub:
	index int = 1
}

// swap_first exchanges the first element with the element at options.index.
pub fn swap_first[T](mut values []T, options SwapOptions) ! {
	index := options.index
	if index < 1 || index >= values.len {
		return error('invalid swap index')
	}
	values[0], values[index] = values[index], values[0]
}

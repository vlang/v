type CounterValue = int | string

fn increment(mut value CounterValue) {
	if mut value is int {
		value += 2
		value++
	}
}

fn test_mut_sum_param_arithmetic() {
	mut value := CounterValue(3)
	increment(mut value)
	assert value == CounterValue(6)
	mut other := CounterValue('unchanged')
	increment(mut other)
	assert other == CounterValue('unchanged')
}

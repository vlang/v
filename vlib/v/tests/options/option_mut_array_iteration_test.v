fn optional_word_length(mut words ?[]string) int {
	mut total := 0
	for word in words {
		total += word.len
	}
	return total
}

fn replace_optional_words(mut words ?[]string) int {
	words = ['ab', 'c']
	return optional_word_length(mut words)
}

fn replace_and_iterate_optional_words(mut words ?[]string) int {
	words = ['ab', 'c']
	mut total := 0
	for word in words {
		total += word.len
	}
	return total
}

fn suffix_optional_words(mut words ?[]string) {
	for mut word in words {
		word += '!'
	}
}

struct OptionalArgumentCalls {
mut:
	count int
}

fn make_optional_argument_words(mut calls OptionalArgumentCalls) []string {
	calls.count++
	return ['ab', 'c']
}

fn test_mut_optional_array_iteration() {
	mut absent := ?[]string(none)
	assert optional_word_length(mut absent) == 0
	suffix_optional_words(mut absent)
	assert absent == none
	assert replace_and_iterate_optional_words(mut absent) == 3
	assert absent? == ['ab', 'c']
	assert optional_word_length(mut absent) == 3
	suffix_optional_words(mut absent)
	assert absent? == ['ab!', 'c!']
}

fn test_mut_optional_array_keeps_plain_argument_storage() {
	mut words := ['ab', 'c']
	assert optional_word_length(mut words) == 3
	suffix_optional_words(mut words)
	assert words == ['ab!', 'c!']
	assert replace_and_iterate_optional_words(mut words) == 3
	assert words == ['ab!', 'c!']
	assert replace_optional_words(mut words) == 3
	assert words == ['ab!', 'c!']
}

fn test_mut_optional_array_temporary_arguments() {
	assert optional_word_length(mut ['ab', 'c']) == 3
	assert optional_word_length(mut []string{}) == 0
	assert replace_and_iterate_optional_words(mut ['initial']) == 3
	mut calls := OptionalArgumentCalls{}
	assert optional_word_length(mut make_optional_argument_words(mut calls)) == 3
	assert calls.count == 1
}

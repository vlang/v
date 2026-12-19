fn successful_void_option() ? {}

fn empty_void_option() ? {
	return none
}

fn test_void_option_string_does_not_read_payload_storage() {
	assert '${successful_void_option()}' == 'Option(0)'
	assert '${empty_void_option()}' == 'Option(none)'
}

fn forward_void_option(available bool) ? {
	if !available {
		empty_void_option()?
	}
	successful_void_option()?
}

fn test_propagated_void_option_string_does_not_read_payload_storage() {
	assert '${forward_void_option(true)}' == 'Option(0)'
	assert '${forward_void_option(false)}' == 'Option(none)'
}

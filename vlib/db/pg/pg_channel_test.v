// vtest build: !windows && !musl?
module pg

fn test_channel_names_preserve_case_and_require_identifiers() {
	assert quoted_channel('MyChannel')! == '"MyChannel"'
	assert quoted_channel('my_channel2')! == '"my_channel2"'
	for channel in ['', '*', 'two words', 'bad"name'] {
		if _ := quoted_channel(channel) {
			assert false, 'accepted invalid channel `${channel}`'
		}
	}
}

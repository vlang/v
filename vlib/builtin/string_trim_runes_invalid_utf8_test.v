// trim, trim_left and trim_right with a non-ASCII cutset must return a substring of
// the input: bytes that are not valid UTF-8 are kept as they are.
fn test_trim_with_a_non_ascii_cutset_keeps_invalid_utf8_bytes() {
	invalid := [u8(0xff)].bytestr()
	lone_lead := [u8(0xc3)].bytestr()
	assert invalid.trim('é') == invalid
	assert invalid.trim_left('é') == invalid
	assert invalid.trim_right('é') == invalid
	assert 'é${lone_lead}xé'.trim('é') == '${lone_lead}x'
	assert 'éé${invalid}a${invalid}é'.trim_left('é') == '${invalid}a${invalid}é'
	assert 'é${invalid}a${invalid}éé'.trim_right('é') == 'é${invalid}a${invalid}'
}

fn test_trim_with_a_non_ascii_cutset_still_trims_runes() {
	assert 'éaéb€é'.trim('é€') == 'aéb'
	assert '€€x'.trim_left('€') == 'x'
	assert 'x€é€'.trim_right('€é') == 'x'
	assert 'ééé'.trim('é') == ''
	assert '😀a😀'.trim('😀') == 'a'
}

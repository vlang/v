module decoder

import toml.ast

fn test_decode_date_time_expands_single_digit_milliseconds() {
	mut zulu := ast.DateTime{ text: '1979-05-27T00:32:00.5Z' }
	Decoder{}.decode_date_time(mut zulu)!
	assert zulu.text == '1979-05-27T00:32:00.5000Z'

	mut offset := ast.DateTime{ text: '1979-05-27T00:32:00.5-07:00' }
	Decoder{}.decode_date_time(mut offset)!
	assert offset.text == '1979-05-27T00:32:00.5000-07:00'

	mut plus := ast.DateTime{ text: '1979-05-27T00:32:00.5+07:00' }
	Decoder{}.decode_date_time(mut plus)!
	assert plus.text == '1979-05-27T00:32:00.5000+07:00'

	mut precise := ast.DateTime{ text: '1979-05-27T00:32:00.999999Z' }
	Decoder{}.decode_date_time(mut precise)!
	assert precise.text == '1979-05-27T00:32:00.999999Z'
}

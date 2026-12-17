import net.mail

fn test_parse_keeps_a_comma_in_a_quoted_display_name() {
	mut m := mail.new_message()
	m.set_from('a@example.com')
	m.add_to('"Doe, John" <john@example.com>')
	m.add_to('b@example.com')
	m.add_cc('"x\\", y" <x@example.com>')
	m.set_text_body('body')
	parsed := mail.parse(m.encode()!)!
	assert parsed.to == ['"Doe, John" <john@example.com>', 'b@example.com']
	assert parsed.cc == ['"x\\", y" <x@example.com>']
}

fn test_parse_keeps_a_comma_in_a_comment() {
	raw := 'From: a@example.com\r\nTo: c@example.com (Doe, (inner, x) John), d@example.com\r\n\r\nbody\r\n'
	parsed := mail.parse(raw)!
	assert parsed.to == ['c@example.com (Doe, (inner, x) John)', 'd@example.com']
}

fn test_parse_splits_a_plain_address_list() {
	raw := 'From: a@example.com\r\nTo: b@example.com,c@example.com , ,d@example.com\r\n\r\nbody\r\n'
	parsed := mail.parse(raw)!
	assert parsed.to == ['b@example.com', 'c@example.com', 'd@example.com']
}

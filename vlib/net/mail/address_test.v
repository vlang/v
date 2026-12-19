module mail

fn test_parse_address() {
	a := parse_address('John Doe <john@example.com>')!
	assert a.name == 'John Doe'
	assert a.address == 'john@example.com'
	b := parse_address('jane@example.com')!
	assert b.address == 'jane@example.com'
}

fn test_parse_address_quoted_gt() {
	a := parse_address('"A > B" <a@example.com>')!
	assert a.name == 'A > B'
	assert a.address == 'a@example.com'
}

fn test_address_string_escapes_quotes() {
	a := Address{ name: 'Jane "JJ" Doe', address: 'jane@example.com' }
	assert a.string() == '"Jane \\"JJ\\" Doe" <jane@example.com>'
	b := parse_address(a.string())!
	assert b.name == 'Jane "JJ" Doe'
	assert b.address == 'jane@example.com'
}

fn test_parse_address_rejects_header_injection() {
	if _ := parse_address('alice@example.com\r\nBcc: attacker@example.net') {
		assert false, 'CRLF header injection must fail'
	}
	if _ := parse_address('Alice <alice@example.com\r\nBcc: x>') {
		assert false, 'CRLF in angle address must fail'
	}
}

fn test_address_string_strips_header_controls() {
	addresses := [
		Address{
			name:    'Alice\r\nBcc: victim@example.com'
			address: 'alice@example.com'
		},
		Address{
			name:    'Alice'
			address: 'alice@example.com\r\nBcc: victim@example.com'
		},
		Address{
			name:    'Ali\x00ce'
			address: 'alice@example.com'
		},
	]
	for a in addresses {
		rendered := a.string()
		assert !rendered.contains('\r'), rendered
		assert !rendered.contains('\n'), rendered
		assert !rendered.contains('\x00'), rendered
	}
	assert Address{
		name:    'Alice\r\nBcc: victim@example.com'
		address: 'alice@example.com'
	}.string() == '"AliceBcc: victim@example.com" <alice@example.com>'
}

fn test_parse_address_rejects_multiple_mailboxes() {
	if _ := parse_address('Alice <alice@example.com>, Bob <bob@example.net>') {
		assert false, 'single parser must not silently keep first mailbox'
	}
	if _ := parse_address('alice@example.com, bob@example.net') {
		assert false, 'bare list must fail in single parser'
	}
}

fn test_parse_address_ignores_brackets_in_comments() {
	a := parse_address('Alice (a < b) <alice@example.com>')!
	assert a.address == 'alice@example.com'
	assert a.name == 'Alice'
}

fn test_parse_address_leading_comment() {
	a := parse_address('(c) e@f')!
	assert a.address == 'e@f'
	assert a.name == ''
	b := parse_address('  (c, (nested) d) e@f (trailing)')!
	assert b.address == 'e@f'
}

fn test_parse_address_unbalanced_leading_comment() {
	if _ := parse_address('(c e@f') {
		assert false
	}
}

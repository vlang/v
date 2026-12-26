module veb

fn session_cookie_decodes(token string, secret string) bool {
	if _ := decode_session_cookie(token, secret) {
		return true
	}
	return false
}

fn session_values_decode(payload string) bool {
	if _ := decode_session_values(payload) {
		return true
	}
	return false
}

fn test_decode_session_cookie_rejects_a_token_without_two_parts() {
	for token in ['', 'nodot', 'a.b.c'] {
		assert !session_cookie_decodes(token, 'secret')
	}
}

fn test_decode_session_values_rejects_non_positive_expiry_and_malformed_entries() {
	assert !session_values_decode('0\nuser=ada\n')
	assert !session_values_decode('-5\nuser=ada\n')
	assert !session_values_decode('abc\nuser=ada\n')
	assert !session_values_decode('123\nentry_without_separator\n')
	assert !session_values_decode('123\ninvalid=!\n')
	assert session_values_decode('123\nuser=ada\n')
}

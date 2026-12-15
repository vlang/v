import net.http

fn cookie_pairs(line string) []string {
	h := http.new_header(key: .cookie, value: line)
	return http.read_cookies(h, '').map('${it.name}=${it.value}')
}

fn test_read_cookies_skips_an_empty_part_between_semicolons() {
	assert cookie_pairs('a=1;;b=2') == ['a=1', 'b=2']
	assert cookie_pairs('a=1;;;b=2;;') == ['a=1', 'b=2']
}

fn test_read_cookies_skips_a_leading_semicolon() {
	assert cookie_pairs(';a=1') == ['a=1']
	assert cookie_pairs(';;a=1; b=2') == ['a=1', 'b=2']
}

fn test_read_cookies_keeps_separated_pairs() {
	assert cookie_pairs('a=1; ;b=2') == ['a=1', 'b=2']
	assert cookie_pairs('a=1;b=2') == ['a=1', 'b=2']
	assert cookie_pairs('a=1') == ['a=1']
	assert cookie_pairs(';') == []string{}
}

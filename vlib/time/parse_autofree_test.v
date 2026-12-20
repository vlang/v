// vtest build: !msvc-windows && !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
module time

fn test_parse_format_regression_21369_autofree() {
	for _ in 0 .. 1000 {
		t := parse_format('04 Oct 2023', 'DD MMM YYYY') or {
			panic('parse_format should succeed under -autofree')
		}
		assert t.year == 2023
		assert t.month == 10
		assert t.day == 4
		assert t.hour == 0
		assert t.minute == 0
		assert t.second == 0
	}
}

fn test_parse_posix_tail_autofree() {
	rule, has_rule := parse_posix_tail('\nEST5EDT,M3.2.0,M11.1.0\n'.bytes(), 0)
	assert has_rule
	assert rule.std_name == 'EST'
	assert rule.dst_name == 'EDT'
}

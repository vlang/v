import encoding.utf8

fn test_fullwidth_latin_to_upper() {
	assert utf8.to_upper('ａｂｃｘｙｚ') == 'ＡＢＣＸＹＺ'
	assert utf8.to_upper('Ｖ ｌａｎｇ') == 'Ｖ ＬＡＮＧ'
}

fn test_fullwidth_latin_to_lower() {
	assert utf8.to_lower('ＡＢＣＸＹＺ') == 'ａｂｃｘｙｚ'
	assert utf8.to_lower('Ｖ ＬＡＮＧ') == 'ｖ ｌａｎｇ'
}

fn test_fullwidth_latin_round_trip() {
	upper := 'ＡＢＣＤＥＦＧＨＩＪＫＬＭＮＯＰＱＲＳＴＵＶＷＸＹＺ'
	lower := 'ａｂｃｄｅｆｇｈｉｊｋｌｍｎｏｐｑｒｓｔｕｖｗｘｙｚ'
	assert utf8.to_upper(lower) == upper
	assert utf8.to_lower(upper) == lower
	assert utf8.to_upper(upper) == upper
	assert utf8.to_lower(lower) == lower
}

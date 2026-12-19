module ast

fn test_number_i64_parses_every_base() {
	assert Number{ text: '42' }.i64() == 42
	assert Number{ text: '-7' }.i64() == -7
	assert Number{ text: '0xff' }.i64() == 255
	assert Number{ text: '0x1_0' }.i64() == 16
	assert Number{ text: '0o17' }.i64() == 15
	assert Number{ text: '0b101' }.i64() == 5
	assert Number{ text: '0b2' }.i64() == 0
}

fn test_date_time_type_str() {
	assert DateTimeType(Date{ text: '2026-01-02' }).str() == '2026-01-02'
	assert DateTimeType(Time{ text: '01:02:03' }).str() == '01:02:03'
	assert DateTimeType(DateTime{ text: '2026-01-02T01:02:03Z' }).str() == '2026-01-02T01:02:03Z'
}

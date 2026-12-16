import toml

fn test_dates() {
	toml_txt := '
	# Offset Date-Time
	odt1 = 1979-05-27T07:32:00Z
	odt2 = 1979-05-27T00:32:00-07:00
	odt3 = 1979-05-27T00:32:00.999999-07:00
	odt4 = 1979-05-27 07:32:00Z
	# Local Date-Time
	ldt1 = 1979-05-27T07:32:00
	ldt2 = 1979-05-27T00:32:00.999999
	# Local Date
	ld1 = 1979-05-27
	# Local Time
	lt1 = 07:32:00
	lt2 = 00:32:00.999999
'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	// Re-use vars
	mut odt_time := toml.DateTime{'1979-05-27T07:32:00Z'}
	mut odt_str := toml_doc.value('odt1').string()

	// odt1 test section
	assert odt_str == '1979-05-27T07:32:00Z'
	odt1 := toml_doc.value('odt1')
	assert odt1.datetime() == odt_time

	// odt2 test section
	odt_time = toml.DateTime{'1979-05-27T00:32:00-07:00'}
	odt2 := toml_doc.value('odt2')
	assert odt2.datetime() == odt_time

	// odt3 test section
	odt_time = toml.DateTime{'1979-05-27T00:32:00.999999-07:00'}
	odt3 := toml_doc.value('odt3')
	assert odt3.datetime() == odt_time

	// odt4 test section
	odt_time = toml.DateTime{'1979-05-27 07:32:00Z'}
	odt4 := toml_doc.value('odt4')
	assert odt4.datetime() == odt_time

	// ldt1 test section
	odt_time = toml.DateTime{'1979-05-27T07:32:00'}
	ldt1 := toml_doc.value('ldt1')
	assert ldt1.datetime() == odt_time

	// ldt2 test section
	odt_time = toml.DateTime{'1979-05-27T00:32:00.999999'}
	ldt2 := toml_doc.value('ldt2')
	assert ldt2.datetime() == odt_time

	// ld1 test section
	od_time := toml.Date{'1979-05-27'}
	ld1 := toml_doc.value('ld1')
	assert ld1.date() == od_time
	assert ld1.string() == '1979-05-27'

	// lt1 test section
	mut ot_time := toml.Time{'07:32:00'}
	lt1 := toml_doc.value('lt1')
	assert lt1.time() == ot_time
	assert lt1.string() == '07:32:00'

	// lt2 test section
	ot_time = toml.Time{'00:32:00.999999'}
	lt2 := toml_doc.value('lt2')
	assert lt2.time() == ot_time
	assert lt2.string() == '00:32:00.999999'
}

fn test_scanner_lookbehind_preserves_signed_numbers_and_datetime() ! {
	doc := toml.parse_text('negative = -12
positive = +34
float = -1.25
date = 1979-05-27 07:32:00Z
')!
	assert doc.value('negative').int() == -12
	assert doc.value('positive').int() == 34
	assert doc.value('float').f64() == -1.25
	assert doc.value('date').datetime() == toml.DateTime{'1979-05-27 07:32:00Z'}
}

// A local time has no time zone; an offset is only valid in an offset date-time.
fn test_local_time_with_an_offset_is_rejected() {
	for value in ['17:45:00+02:00', '17:45:00-05:00', '17:45:00Z', '17:45:00z', '17:45:00.5Z',
		'[17:45:00Z]', '{ t = 17:45:00+01:00 }'] {
		if _ := toml.parse_text('x = ${value}') {
			assert false, '`${value}` should be rejected'
		}
	}
}

fn test_local_times_and_offset_date_times_still_parse() {
	for value in ['17:45:00', '17:45:00.123', '1979-05-27T07:32:00Z', '1979-05-27T07:32:00+02:00',
		'1979-05-27T07:32:00-05:00', '1979-05-27 07:32:00Z', '1979-05-27T07:32:00'] {
		toml.parse_text('x = ${value}') or {
			assert false, '`${value}` should parse: ${err.msg()}'
		}
	}
}

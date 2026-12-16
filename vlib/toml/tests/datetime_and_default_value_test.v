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

const toml_text = '# This TOML can reflect/decode to a struct
val_string = "test"
val_bool = false
val_int = 456
val_i64 = 4567
val_u64 = 45678
val_f32 = 200.2
val_f64 = 2000.2
val_datetime = 2024-10-05 09:10:20.000
val_date = 2099-09-09
val_time = 22:22:22.222
'

const toml_all_default_text = '# This TOML can reflect/decode to a struct all with default values'

struct Test {
	val_string   string        = 'abcd'
	val_bool     bool          = true
	val_int      int           = 123
	val_i64      i64           = 1234
	val_u64      u64           = 12345
	val_f32      f32           = 100.1
	val_f64      f64           = 1000.1
	val_datetime toml.DateTime = toml.DateTime{'1980-07-11 21:23:42.123'}
	val_date     toml.Date     = toml.Date{'1977-07-07'}
	val_time     toml.Time     = toml.Time{'11:11:11.111'}
}

fn test_reflect_default_values() {
	toml_has_values := toml.parse_text(toml_text) or { panic(err) }
	test_has_values := toml_has_values.reflect[Test]()

	assert test_has_values.val_string == 'test'
	assert test_has_values.val_bool == false
	assert test_has_values.val_int == 456
	assert test_has_values.val_i64 == 4567
	assert test_has_values.val_u64 == 45678
	assert test_has_values.val_f32 == 200.2
	assert test_has_values.val_f64 == 2000.2
	assert test_has_values.val_datetime == toml.DateTime{'2024-10-05 09:10:20.000'}
	assert test_has_values.val_date == toml.Date{'2099-09-09'}
	assert test_has_values.val_time == toml.Time{'22:22:22.222'}

	toml_all_default_values := toml.parse_text(toml_all_default_text) or { panic(err) }
	test_all_default_values := toml_all_default_values.reflect[Test]()

	assert test_all_default_values.val_string == 'abcd'
	assert test_all_default_values.val_bool == true
	assert test_all_default_values.val_int == 123
	assert test_all_default_values.val_i64 == 1234
	assert test_all_default_values.val_u64 == 12345
	assert test_all_default_values.val_f32 == 100.1
	assert test_all_default_values.val_f64 == 1000.1
	assert test_all_default_values.val_datetime == toml.DateTime{'1980-07-11 21:23:42.123'}
	assert test_all_default_values.val_date == toml.Date{'1977-07-07'}
	assert test_all_default_values.val_time == toml.Time{'11:11:11.111'}
}

fn test_decode_struct_default_values() {
	test_has_values := toml.decode[Test](toml_text) or { panic(err) }
	assert test_has_values.val_string == 'test'
	assert test_has_values.val_bool == false
	assert test_has_values.val_int == 456
	assert test_has_values.val_i64 == 4567
	assert test_has_values.val_u64 == 45678
	assert test_has_values.val_f32 == 200.2
	assert test_has_values.val_f64 == 2000.2
	assert test_has_values.val_datetime == toml.DateTime{'2024-10-05 09:10:20.000'}
	assert test_has_values.val_date == toml.Date{'2099-09-09'}
	assert test_has_values.val_time == toml.Time{'22:22:22.222'}

	test_all_default_values := toml.decode[Test](toml_all_default_text) or { panic(err) }
	assert test_all_default_values.val_string == 'abcd'
	assert test_all_default_values.val_bool == true
	assert test_all_default_values.val_int == 123
	assert test_all_default_values.val_i64 == 1234
	assert test_all_default_values.val_u64 == 12345
	assert test_all_default_values.val_f32 == 100.1
	assert test_all_default_values.val_f64 == 1000.1
	assert test_all_default_values.val_datetime == toml.DateTime{'1980-07-11 21:23:42.123'}
	assert test_all_default_values.val_date == toml.Date{'1977-07-07'}
	assert test_all_default_values.val_time == toml.Time{'11:11:11.111'}
}

fn test_default_to() {
	default_value := 4321
	mut toml_txt := 'var = 1234'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }
	value := toml_doc.value('tar').default_to(default_value).int()
	assert value == default_value
}

enum JobTitle {
	worker
	executive
}

struct Nested {
	n int
}

struct DefaultNested {
	count int = 11
	text  string
}

struct DefaultNestedOptions {
	plain    DefaultNested  = DefaultNested{42, 'initial'}
	optional ?DefaultNested = DefaultNested{42, 'initial'}
	empty    ?DefaultNested
}

struct Optionals {
	a      ?int
	b      ?string
	c      ?bool
	f      ?f64
	n      ?u16
	role   ?JobTitle
	day    ?toml.Date
	nested ?Nested
	list   ?[]int
}

fn test_decode_option_fills_from_value() {
	o := toml.decode[Optionals]('a = 5\nb = "hi"\nc = true\nf = 1.5\nn = 8080\nrole = 1\nday = 2026-01-02\n\n[nested]\nn = 3\n') or {
		panic(err)
	}
	assert (o.a or { -1 }) == 5
	assert (o.b or { 'unset' }) == 'hi'
	assert (o.c or { false }) == true
	assert (o.f or { 0.0 }) == 1.5
	assert (o.n or { u16(0) }) == u16(8080)
	assert (o.role or { JobTitle.worker }) == JobTitle.executive
	assert (o.day or { toml.Date{} }).str() == '2026-01-02'
	assert (o.nested or { Nested{} }).n == 3
}

// A key that is not in the document leaves the field at `none`, which is the
// point of an Option: absence is distinguishable from a zero value.
fn test_decode_option_stays_none_for_missing_key() {
	o := toml.decode[Optionals]('a = 5') or { panic(err) }
	assert (o.a or { -1 }) == 5
	assert (o.b or { 'unset' }) == 'unset'
	assert (o.c or { false }) == false
	assert (o.f or { 0.0 }) == 0.0
	assert (o.n or { u16(7) }) == u16(7)
	assert (o.role or { JobTitle.worker }) == JobTitle.worker
	assert (o.day or { toml.Date{} }).str() == ''
	assert (o.nested or { Nested{} }).n == 0
}

fn test_encode_option_writes_the_payload() {
	s := toml.encode[Optionals](Optionals{
		a:      5
		b:      'hi'
		n:      u16(8080)
		role:   JobTitle.executive
		day:    toml.Date{'2026-01-02'}
		nested: Nested{3}
	})
	doc := toml.parse_text(s) or { panic(err) }
	assert doc.value('a').int() == 5
	assert doc.value('b').string() == 'hi'
	assert doc.value('n').int() == 8080
	assert doc.value('role').int() == 1
	assert doc.value('day').date().str() == '2026-01-02'
	assert doc.value('nested.n').int() == 3
}

// TOML has no null, so a `none` field must not produce a key at all. It used to
// be written as the string "Option(none)".
fn test_encode_option_omits_none() {
	s := toml.encode[Optionals](Optionals{})
	assert !s.contains('none')
	assert s.trim_space() == ''
	doc := toml.parse_text(toml.encode[Optionals](Optionals{ a: 5 })) or { panic(err) }
	assert doc.value('a').int() == 5
	assert doc.value('b') == toml.Any(toml.Null{})
}

fn test_encode_decode_option_round_trip() {
	original := Optionals{
		a:      5
		b:      'hi'
		c:      true
		f:      1.5
		n:      u16(8080)
		role:   JobTitle.executive
		day:    toml.Date{'2026-01-02'}
		nested: Nested{3}
	}
	back := toml.decode[Optionals](toml.encode[Optionals](original)) or { panic(err) }
	assert back == original
}

// An out of range value for a narrow payload is rejected the same way it is for
// a plain field, so the option stays at its previous value.
fn test_decode_option_rejects_out_of_range() {
	o := toml.decode[Optionals]('n = 99999') or { panic(err) }
	assert (o.n or { u16(7) }) == u16(7)
}

fn test_decode_optional_struct_keeps_initialized_defaults() {
	o := toml.decode[DefaultNestedOptions]('[plain]\ntext = "changed"\n[optional]\ntext = "changed"\n[empty]\ntext = "new"')!
	optional := o.optional or { panic('expected optional struct') }
	assert optional.count == 42
	assert optional.text == 'changed'
	assert optional == o.plain
	empty := o.empty or { panic('expected newly initialized struct') }
	assert empty.count == 11
	assert empty.text == 'new'
}

fn test_decode_optional_struct_empty_and_missing_tables_keep_defaults() {
	for input in ['', '[plain]\n[optional]'] {
		o := toml.decode[DefaultNestedOptions](input)!
		optional := o.optional or { panic('expected initialized struct') }
		assert optional.count == 42
		assert optional.text == 'initial'
		assert optional == o.plain
		assert o.empty == none
	}
	updated := toml.decode[DefaultNestedOptions]('[optional]\ncount = 0')!
	assert (updated.optional or { panic('expected updated struct') }).count == 0
	assert (updated.optional or { panic('expected updated struct') }).text == 'initial'
}

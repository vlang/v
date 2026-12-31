module time

// CalendarKind identifies a supported calendar system.
// The string identifiers used by `calendar_from_id` and `id` follow CLDR,
// so a value can be carried in an RFC 9557 `[u-ca=...]` annotation.
pub enum CalendarKind {
	iso8601
	gregory
	julian
	buddhist
	japanese
	roc
	persian
	indian
	coptic
	ethiopic
	ethioaa
	hebrew
	islamic_civil
	islamic_tbla
	islamic_umalqura
	islamic_rgsa
	chinese
	dangi
}

// MonthCode identifies a month independently of its position in a year.
// `number` is the CLDR month number (1..13); `leap` marks a leap month, so
// M05L is the leap month after M05.
pub struct MonthCode {
pub:
	number u8
	leap   bool
}

// month_code builds a MonthCode after checking the month number.
pub fn month_code(number int, leap bool) !MonthCode {
	if number < 1 || number > 13 {
		return error('invalid month code number: ${number}')
	}
	return MonthCode{
		number: u8(number)
		leap:   leap
	}
}

// str returns the CLDR form of the month code, such as M01 or M05L.
pub fn (m MonthCode) str() string {
	if m.leap {
		return 'M${m.number:02}L'
	}
	return 'M${m.number:02}'
}

// parse_month_code reads a CLDR month code.
pub fn parse_month_code(s string) !MonthCode {
	if s.len < 3 || s.len > 4 || s[0] != `M` || !s[1].is_digit() || !s[2].is_digit() {
		return error('invalid month code: "${s}"')
	}
	n := s[1..3].int()
	if n < 1 || n > 13 {
		return error('invalid month code: "${s}"')
	}
	if s.len == 4 {
		if s[3] != `L` {
			return error('invalid month code: "${s}"')
		}
		return MonthCode{
			number: u8(n)
			leap:   true
		}
	}
	return MonthCode{
		number: u8(n)
	}
}

// == compares month codes by value.
pub fn (a MonthCode) == (b MonthCode) bool {
	return a.number == b.number && a.leap == b.leap
}

// DateFields is a date expressed in one calendar.
// `year` is the proleptic year of the calendar. `month` is the 1-based
// position inside the year, while `month_code` is stable across years (it is
// the only way to name a leap month). `era` and `era_year` are optional and
// are used by calendars that number years inside eras.
pub struct DateFields {
pub:
	year       int
	month      int
	month_code MonthCode
	day        int
	era        ?string
	era_year   ?int
}

// str renders the fields for debugging.
pub fn (f DateFields) str() string {
	return '${f.year}-${f.month:02}-${f.day:02} (${f.month_code.str()})'
}

// Overflow controls what happens when date fields are out of range.
pub enum Overflow {
	constrain
	reject
}

// Disambiguation controls how a wall-clock time is mapped to an instant
// across a daylight-saving gap or overlap.
pub enum Disambiguation {
	compatible
	earlier
	later
	reject
}

// CalendarErrorKind classifies calendar conversion failures.
pub enum CalendarErrorKind {
	invalid_id
	invalid_date
	out_of_range
	unsupported
	ambiguous
}

// CalendarError is returned by calendar conversions and date constructors.
pub struct CalendarError {
	Error
pub:
	kind    CalendarErrorKind
	message string
}

// msg implements IError.
pub fn (e CalendarError) msg() string {
	return e.message
}

fn calendar_error(kind CalendarErrorKind, message string) IError {
	return CalendarError{
		kind:    kind
		message: message
	}
}

// id returns the CLDR identifier of the calendar.
pub fn (k CalendarKind) id() string {
	return match k {
		.iso8601 { 'iso8601' }
		.gregory { 'gregory' }
		.julian { 'julian' }
		.buddhist { 'buddhist' }
		.japanese { 'japanese' }
		.roc { 'roc' }
		.persian { 'persian' }
		.indian { 'indian' }
		.coptic { 'coptic' }
		.ethiopic { 'ethiopic' }
		.ethioaa { 'ethioaa' }
		.hebrew { 'hebrew' }
		.islamic_civil { 'islamic-civil' }
		.islamic_tbla { 'islamic-tbla' }
		.islamic_umalqura { 'islamic-umalqura' }
		.islamic_rgsa { 'islamic-rgsa' }
		.chinese { 'chinese' }
		.dangi { 'dangi' }
	}
}

// calendar_from_id resolves a CLDR calendar identifier.
// `islamic` is deliberately rejected because it does not name one algorithm;
// callers must choose islamic-civil, islamic-tbla or islamic-umalqura.
pub fn calendar_from_id(id string) !CalendarKind {
	return match id {
		'iso8601', 'iso' { CalendarKind.iso8601 }
		'gregory', 'gregorian' { CalendarKind.gregory }
		'julian' { CalendarKind.julian }
		'buddhist' { CalendarKind.buddhist }
		'japanese' { CalendarKind.japanese }
		'roc', 'minguo' { CalendarKind.roc }
		'persian', 'solar-hijri' { CalendarKind.persian }
		'indian', 'saka' { CalendarKind.indian }
		'coptic' { CalendarKind.coptic }
		'ethiopic' { CalendarKind.ethiopic }
		'ethioaa', 'ethiopic-amete-alem' { CalendarKind.ethioaa }
		'hebrew' { CalendarKind.hebrew }
		'islamic-civil', 'islamicc' { CalendarKind.islamic_civil }
		'islamic-tbla' { CalendarKind.islamic_tbla }
		'islamic-umalqura' { CalendarKind.islamic_umalqura }
		'islamic-rgsa' { CalendarKind.islamic_rgsa }
		'chinese' { CalendarKind.chinese }
		'dangi' { CalendarKind.dangi }
		else {
			return calendar_error(.invalid_id, 'unknown calendar: "${id}"')
		}
	}
}

// from_date converts calendar fields to days since 1970-01-01.
// When `month` is positive it is used as the position in the year; otherwise
// `month_code` selects the month. The result is validated by each calendar.
pub fn (k CalendarKind) from_date(f DateFields) !i64 {
	ff := if f.month > 0 {
		f
	} else if f.month_code.number > 0 {
		month := k.month_from_code(f.year, f.month_code)!
		DateFields{
			...f
			month: month
		}
	} else {
		return calendar_error(.invalid_date, 'month or month_code is required')
	}
	return match k {
		.iso8601 { iso_from_date(ff) }
		.gregory { gregory_from_date(ff) }
		.julian { julian_from_date(ff) }
		.buddhist { buddhist_from_date(ff) }
		.japanese { japanese_from_date(ff) }
		.roc { roc_from_date(ff) }
		.persian { persian_from_date(ff) }
		.indian { indian_from_date(ff) }
		.coptic { coptic_from_date(ff) }
		.ethiopic { ethiopic_from_date(ff) }
		.ethioaa { ethioaa_from_date(ff) }
		.hebrew { hebrew_from_date(ff) }
		.islamic_civil { islamic_civil_from_date(ff) }
		.islamic_tbla { islamic_tbla_from_date(ff) }
		.islamic_umalqura { islamic_umalqura_from_date(ff) }
		.islamic_rgsa { islamic_rgsa_from_date(ff) }
		.chinese { chinese_from_date(ff) }
		.dangi { dangi_from_date(ff) }
	}
}

// to_date converts days since 1970-01-01 to calendar fields.
pub fn (k CalendarKind) to_date(days i64) !DateFields {
	match k {
		.iso8601 { return iso_to_date(days) }
		.gregory { return gregory_to_date(days) }
		.julian { return julian_to_date(days) }
		.buddhist { return buddhist_to_date(days) }
		.japanese { return japanese_to_date(days) }
		.roc { return roc_to_date(days) }
		.persian { return persian_to_date(days) }
		.indian { return indian_to_date(days) }
		.coptic { return coptic_to_date(days) }
		.ethiopic { return ethiopic_to_date(days) }
		.ethioaa { return ethioaa_to_date(days) }
		.hebrew { return hebrew_to_date(days) }
		.islamic_civil { return islamic_civil_to_date(days) }
		.islamic_tbla { return islamic_tbla_to_date(days) }
		.islamic_umalqura { return islamic_umalqura_to_date(days) }
		.islamic_rgsa { return islamic_rgsa_to_date(days) }
		.chinese { return chinese_to_date(days) }
		.dangi { return dangi_to_date(days) }
	}
}

// month_from_code returns the position in `year` of a month code.
fn (k CalendarKind) month_from_code(year int, code MonthCode) !int {
	start := k.from_date(DateFields{
		year:  year
		month: 1
		day:   1
	})!
	end := k.from_date(DateFields{
		year:  year + 1
		month: 1
		day:   1
	})!
	mut day := start
	for m in 1 .. 14 {
		f := k.to_date(day)!
		if f.month_code == code {
			return m
		}
		next := if f.month < k.months_in_year(year) {
			k.from_date(DateFields{
				year:  year
				month: m + 1
				day:   1
			})!
		} else {
			end
		}
		if next >= end {
			break
		}
		day = next
	}
	return calendar_error(.invalid_date, 'month code ${code.str()} does not exist in year ${year}')
}

// months_in_year counts the months of a calendar year.
pub fn (k CalendarKind) months_in_year(year int) int {
	start := k.from_date(DateFields{
		year:  year
		month: 1
		day:   1
	}) or { return 0 }
	end := k.from_date(DateFields{
		year:  year + 1
		month: 1
		day:   1
	}) or { return 0 }
	mut count := 0
	mut day := start
	for day < end {
		count++
		f := k.to_date(day) or { return count }
		day = k.from_date(DateFields{
			year:  year
			month: f.month + 1
			day:   1
		}) or { return count }
	}
	return count
}

// days_in_month returns the length of the month containing `f`.
pub fn (k CalendarKind) days_in_month(f DateFields) !int {
	first := k.from_date(DateFields{
		year:  f.year
		month: f.month
		day:   1
	})!
	next_month := if f.month < k.months_in_year(f.year) {
		k.from_date(DateFields{
			year:  f.year
			month: f.month + 1
			day:   1
		})!
	} else {
		k.from_date(DateFields{
			year:  f.year + 1
			month: 1
			day:   1
		})!
	}
	return int(next_month - first)
}

// days_in_year returns the length of a calendar year.
pub fn (k CalendarKind) days_in_year(year int) int {
	start := k.from_date(DateFields{
		year:  year
		month: 1
		day:   1
	}) or { return 0 }
	end := k.from_date(DateFields{
		year:  year + 1
		month: 1
		day:   1
	}) or { return 0 }
	return int(end - start)
}

// in_leap_year reports whether a year has an extra day or month.
pub fn (k CalendarKind) in_leap_year(year int) bool {
	return match k {
		.iso8601, .gregory, .japanese { is_leap_year(year) }
		.julian { julian_days_in_month(year, 2) == 29 }
		// Reduce by the Gregorian cycle before shifting to avoid integer overflow.
		.buddhist { is_leap_year(year % 400 - 543) }
		.roc { is_leap_year(year % 400 + 1911) }
		.persian {
			r := jal_cal(year, false) or { return false }
			r.leap == 0
		}
		.indian { is_leap_year(year + 78) }
		.coptic, .ethiopic, .ethioaa { floor_mod(i64(year), 4) == 3 }
		.hebrew { floor_mod(i64(7 * year + 1), 19) < 7 }
		.islamic_civil, .islamic_tbla, .islamic_rgsa { islamic_leap(year) }
		.islamic_umalqura { k.days_in_year(year) == 355 }
		.chinese, .dangi { k.months_in_year(year) == 13 }
	}
}

// floor_div divides rounding towards negative infinity.
@[inline]
fn floor_div(a i64, b i64) i64 {
	mut q := a / b
	if a % b != 0 && ((a < 0) != (b < 0)) {
		q--
	}
	return q
}

// floor_mod returns the remainder matching floor_div.
@[inline]
fn floor_mod(a i64, b i64) i64 {
	return a - floor_div(a, b) * b
}

// supported_calendars returns every CalendarKind, in CLDR id order.
pub fn supported_calendars() []CalendarKind {
	return [
		.iso8601,
		.gregory,
		.julian,
		.buddhist,
		.japanese,
		.roc,
		.persian,
		.indian,
		.coptic,
		.ethiopic,
		.ethioaa,
		.hebrew,
		.islamic_civil,
		.islamic_tbla,
		.islamic_umalqura,
		.islamic_rgsa,
		.chinese,
		.dangi,
	]
}

// is_solar reports whether years follow the sun.
pub fn (k CalendarKind) is_solar() bool {
	return k in [.iso8601, .gregory, .julian, .buddhist, .japanese, .roc, .persian, .indian, .coptic,
		.ethiopic, .ethioaa]
}

// is_lunar reports whether years follow the moon without solar adjustment.
pub fn (k CalendarKind) is_lunar() bool {
	return k in [.islamic_civil, .islamic_tbla, .islamic_umalqura, .islamic_rgsa]
}

// is_lunisolar reports whether months are lunar and years solar.
pub fn (k CalendarKind) is_lunisolar() bool {
	return k in [.hebrew, .chinese, .dangi]
}

// is_leap reports whether this month code is a leap month.
pub fn (m MonthCode) is_leap() bool {
	return m.leap
}

// jdn_from_epoch_days converts days since 1970-01-01 to a Julian day number.
@[inline]
fn jdn_from_epoch_days(days i64) i64 {
	return days + 2440588
}

// epoch_days_from_jdn converts a Julian day number to days since 1970-01-01.
@[inline]
fn epoch_days_from_jdn(jdn i64) i64 {
	return jdn - 2440588
}

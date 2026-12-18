module time

// Chinese and Dangi (Korean) lunisolar calendars.
//
// Both calendars use lunar months that begin on the astronomical new moon and
// lunar years that begin on the second (rarely the third) new moon after the
// winter solstice. The Chinese calendar follows Beijing time and the Dangi
// calendar Korean time, so their leap months occasionally disagree (for
// example 2012-04-23 is M03L in Dangi but M04 in Chinese).
//
// Year convention: `DateFields.year` is the related Gregorian year of the
// lunar year, meaning the Gregorian year in which the lunar year begins. It is
// not the sexagenary cycle year and it is not the Dangi era year (which would
// be Gregorian + 2333). DateFields has no era for these calendars, and CLDR
// likewise formats them by their related year.
//
// Data source: ICU4X, `components/calendar/src/cal/east_asian_traditional`
// (Unicode License v3, https://github.com/unicode-org/icu4x). The Chinese table
// agrees with the Purple Mountain Observatory (1900-2025) and the Hong Kong
// Observatory (1901-2100); the Dangi table agrees with the Korea Astronomy and
// Space Science Institute (1900-2050). Later entries are computed with the
// GB/T 33661-2017 rules (adapted to Korean time for Dangi) and are less
// certain. Both tables cover related years 1900..2102; dates outside that
// range return CalendarError with kind .out_of_range.
//
// Each table entry packs one lunar year:
//   bits 0..12   month lengths in order, including the leap month
//                (bit i = ordinal month i+1; 1 = 30 days, 0 = 29 days)
//   bits 13..16  ordinal position of the leap month (0 = no leap month)
//   bits 17..22  new year offset from January 19 of the related year

// east_asian_start_year is the first related year in both tables.
const east_asian_start_year = 1900

const chinese_year_data = [
	0x001936d2,
	0x003e0752,
	0x00280ea5,
	0x0014d64a,
	0x0038064b,
	0x00200a9b,
	0x000cb556,
	0x0032056a,
	0x001c0b59,
	0x00067752,
	0x002c0752,
	0x0016fb25,
	0x003c0b25,
	0x00240a4b,
	0x000ed4ab,
	0x003402ad,
	0x001e056b,
	0x00086b69,
	0x002e0da9,
	0x001b1d92,
	0x00400e92,
	0x00280d25,
	0x0012da4d,
	0x00380a56,
	0x002202b6,
	0x000ab5b5,
	0x003206d4,
	0x001c0ea9,
	0x00087e92,
	0x002c0e92,
	0x0016ed26,
	0x003a052b,
	0x00240a57,
	0x000ed2b6,
	0x00340b5a,
	0x002006d4,
	0x000a8ec9,
	0x002e0749,
	0x00191693,
	0x003e0a93,
	0x0028052b,
	0x0010ea5b,
	0x00360aad,
	0x0022056a,
	0x000cbb55,
	0x00320ba4,
	0x001c0b49,
	0x00067a93,
	0x002c0a95,
	0x0015152d,
	0x003a0536,
	0x00240aad,
	0x0010d5aa,
	0x003405b2,
	0x001e0da5,
	0x000a9d4a,
	0x00300d4a,
	0x00192a95,
	0x003c0a97,
	0x00280556,
	0x0012eab5,
	0x00360ad5,
	0x002206d2,
	0x000caea5,
	0x00320ea5,
	0x001c064a,
	0x00048c97,
	0x002a0a9b,
	0x0017155a,
	0x003a056a,
	0x00240b69,
	0x0010d752,
	0x00360b52,
	0x001e0b25,
	0x0008b64b,
	0x002e0a4b,
	0x001934ab,
	0x003c02ad,
	0x0026056d,
	0x0012eb69,
	0x00380da9,
	0x00220d92,
	0x000cbd25,
	0x00320d25,
	0x001d7a4d,
	0x00400a56,
	0x002a02b6,
	0x0014e5b5,
	0x003a06d5,
	0x00240ea9,
	0x0010de92,
	0x00360e92,
	0x00200d26,
	0x00088a56,
	0x002c0a57,
	0x001934d6,
	0x003e035a,
	0x002606d5,
	0x0012d6c9,
	0x00380749,
	0x00220693,
	0x000ab52b,
	0x0030052b,
	0x001a0a5b,
	0x0006755a,
	0x002a056a,
	0x00151b55,
	0x003c0ba4,
	0x00260b49,
	0x000eda93,
	0x00340a95,
	0x001e052d,
	0x0008aaad,
	0x002c0ab5,
	0x001955aa,
	0x003e05d2,
	0x00280da5,
	0x0012fd4a,
	0x00380d4a,
	0x00220c95,
	0x000cb52e,
	0x00300556,
	0x001a0ab5,
	0x000675b2,
	0x002c06d2,
	0x0014eea5,
	0x003a0725,
	0x0024064b,
	0x000ecc97,
	0x00320cab,
	0x001e055a,
	0x00088ad6,
	0x002e0b69,
	0x00199752,
	0x003e0b52,
	0x00280b25,
	0x0012fa4b,
	0x00360a4b,
	0x002004ab,
	0x000ac55b,
	0x003005ad,
	0x001a0b6a,
	0x00067b52,
	0x002c0d92,
	0x00171d25,
	0x003a0d25,
	0x00240a55,
	0x000ed4ad,
	0x003404b6,
	0x001c05b5,
	0x00088daa,
	0x002e0ec9,
	0x001b3e92,
	0x003e0e92,
	0x00280d26,
	0x0012ea56,
	0x00360a57,
	0x00200556,
	0x000aa6d5,
	0x00300755,
	0x001c0749,
	0x00048e93,
	0x002a0693,
	0x0015152b,
	0x003a052b,
	0x00220a5b,
	0x000ed55a,
	0x0034056a,
	0x001e0b65,
	0x0008b74a,
	0x002e0b4a,
	0x00193a95,
	0x003e0a95,
	0x0026052d,
	0x0010eaad,
	0x00360ab5,
	0x002205aa,
	0x000aaba5,
	0x00300da5,
	0x001c0d4a,
	0x00069c95,
	0x002a0c96,
	0x0015194e,
	0x003a0556,
	0x00240ab5,
	0x000ed5b2,
	0x003406d2,
	0x001e0ea5,
	0x000aae4a,
	0x002c068b,
	0x00172c97,
	0x003c04ab,
	0x0026055b,
	0x0010ead6,
	0x00360b6a,
	0x00220752,
	0x000cb725,
	0x00300b45,
	0x001a0a8b,
	0x0004749b,
	0x002a04ab,
	0x0015095b,
	0x003a05ad,
]!

const dangi_year_data = [
	0x001936d2,
	0x003e0752,
	0x00280ea5,
	0x0014d64a,
	0x0038064b,
	0x00200a9b,
	0x000cb556,
	0x0032056a,
	0x001c0b59,
	0x00067752,
	0x002c0752,
	0x0016fb25,
	0x003c0b25,
	0x00240a4b,
	0x000ed29b,
	0x00340aad,
	0x0020056a,
	0x00086b69,
	0x002e0ba9,
	0x001b1b52,
	0x00400d92,
	0x00280d25,
	0x0012da4d,
	0x00380956,
	0x002202b5,
	0x000ab5ad,
	0x003206d4,
	0x001c0da9,
	0x00087d92,
	0x002c0e92,
	0x0016ed26,
	0x003a0527,
	0x00240a57,
	0x000ed2b6,
	0x00340ada,
	0x002006d4,
	0x000a8ea9,
	0x002e0749,
	0x00191693,
	0x003e0a93,
	0x0028052b,
	0x0010ea5b,
	0x0036096d,
	0x00220b6a,
	0x000ebb54,
	0x00320ba4,
	0x001c0b49,
	0x00067a93,
	0x002c0a95,
	0x0015152b,
	0x003a052d,
	0x00240aad,
	0x0010d56a,
	0x00340db2,
	0x00200da4,
	0x000a9d49,
	0x00300d4a,
	0x00193a95,
	0x003e0a96,
	0x00280556,
	0x0012eab5,
	0x00360ad5,
	0x002206d2,
	0x000caea5,
	0x00320ea5,
	0x001c0e4a,
	0x00068c96,
	0x002a0a9b,
	0x00171556,
	0x003a056a,
	0x00240b59,
	0x0010d752,
	0x00360752,
	0x001e0725,
	0x0008b64b,
	0x002e0a4b,
	0x001932ab,
	0x003c02ad,
	0x0026056b,
	0x0012eb69,
	0x00380da9,
	0x00220d92,
	0x000cbb25,
	0x00320d25,
	0x001d7a4d,
	0x00400a56,
	0x002a02b6,
	0x0014f5ad,
	0x003c06d4,
	0x00240da9,
	0x0010dd92,
	0x00360e92,
	0x00200d26,
	0x00088a56,
	0x002c0a57,
	0x001932b6,
	0x003e0b5a,
	0x002806d4,
	0x0012cec9,
	0x00380749,
	0x00220693,
	0x000ab527,
	0x0030052b,
	0x001a0a5b,
	0x0006755a,
	0x002a036a,
	0x00151b55,
	0x003c0ba4,
	0x00260b49,
	0x000eda93,
	0x00340a95,
	0x001e052d,
	0x00088a5d,
	0x002c0aad,
	0x001955aa,
	0x003e05d2,
	0x00280da5,
	0x0012dd4a,
	0x00380d4a,
	0x00220a95,
	0x000cb52d,
	0x00300556,
	0x001a0ab5,
	0x000675aa,
	0x002c06d2,
	0x0014eea5,
	0x003a0ea5,
	0x00260e4a,
	0x0010cc96,
	0x00320c9b,
	0x001e055a,
	0x00088ad5,
	0x002e0b69,
	0x00199752,
	0x003e0752,
	0x00280b25,
	0x0012f64b,
	0x00360a4b,
	0x002004ab,
	0x000ac55b,
	0x0030056d,
	0x001a0b69,
	0x00067b52,
	0x002c0d92,
	0x00171d25,
	0x003a0d25,
	0x00240a4d,
	0x000ed4ad,
	0x003402b6,
	0x001c05b5,
	0x00088da9,
	0x002e0ea9,
	0x001b3d92,
	0x003e0e92,
	0x00280d26,
	0x0012ea56,
	0x00360a57,
	0x002004d6,
	0x000aa6b5,
	0x003006d5,
	0x001c0ec9,
	0x00068e92,
	0x002a0693,
	0x0015152b,
	0x003a052b,
	0x00220a5b,
	0x000ed55a,
	0x0034056a,
	0x001e0b55,
	0x0008b749,
	0x002e0b49,
	0x00193a93,
	0x003e0a95,
	0x0026052d,
	0x0010eaad,
	0x00360ab5,
	0x002205aa,
	0x000aaba5,
	0x00300da5,
	0x001c0d4a,
	0x00069a95,
	0x002a0c95,
	0x0015152e,
	0x003a0556,
	0x00240ab5,
	0x000ed5b2,
	0x003406d2,
	0x001e0ea5,
	0x000abe4a,
	0x002e064a,
	0x00172c97,
	0x003c0cab,
	0x0028055a,
	0x0010ead5,
	0x00360b69,
	0x00220752,
	0x000cb6a5,
	0x00300b25,
	0x001a064b,
	0x00049497,
	0x002a04ab,
	0x0015055b,
	0x003a05ad,
]!

// EastAsianYear is one decoded row of the tables above.
struct EastAsianYear {
	month_lengths u16 // bit i set = ordinal month i+1 has 30 days
	leap_month    u8  // ordinal position of the leap month, 0 = none
	new_year      i64 // first day of the lunar year, days since 1970-01-01
}

// east_asian_year decodes the table row for a related Gregorian year.
fn east_asian_year(data []int, year int, name string) !EastAsianYear {
	last := east_asian_start_year + data.len - 1
	if year < east_asian_start_year || year > last {
		return calendar_error(.out_of_range, '${name} year out of range: ${year} (supported ${east_asian_start_year}..${last})')
	}
	packed := data[year - east_asian_start_year]
	return EastAsianYear{
		month_lengths: u16(packed & 0x1fff)
		leap_month:    u8((packed >> 13) & 0xf)
		new_year:      i64(days_from_civil(year, 1, 19)) + i64((packed >> 17) & 0x3f)
	}
}

// months returns the number of months in the lunar year (12 or 13).
fn (y EastAsianYear) months() int {
	return if y.leap_month == 0 { 12 } else { 13 }
}

// month_days returns the length of an ordinal month (1-based).
fn (y EastAsianYear) month_days(ordinal int) int {
	return 29 + ((int(y.month_lengths) >> (ordinal - 1)) & 1)
}

// days_before_month counts the days in the months before an ordinal month.
fn (y EastAsianYear) days_before_month(ordinal int) int {
	mut days := 0
	for m in 1 .. ordinal {
		days += y.month_days(m)
	}
	return days
}

// days returns the length of the lunar year.
fn (y EastAsianYear) days() int {
	return y.days_before_month(y.months() + 1)
}

// month_code maps an ordinal month to its stable code, such as M05 or M05L.
fn (y EastAsianYear) month_code(ordinal int) MonthCode {
	leap := int(y.leap_month)
	if leap == 0 || ordinal < leap {
		return MonthCode{
			number: u8(ordinal)
		}
	}
	if ordinal == leap {
		return MonthCode{
			number: u8(leap - 1)
			leap:   true
		}
	}
	return MonthCode{
		number: u8(ordinal - 1)
	}
}

// east_asian_to_date converts days since 1970-01-01 to lunar fields.
fn east_asian_to_date(days i64, data []int, name string) !DateFields {
	gy, _, _ := civil_from_days(days)
	last := east_asian_start_year + data.len - 1
	if gy < east_asian_start_year || gy > last + 1 {
		return calendar_error(.out_of_range, '${name} date out of range')
	}
	// The last tabulated year ends in the following Gregorian year.
	mut year := if gy > last { last } else { gy }
	mut y := east_asian_year(data, year, name)!
	if days < y.new_year {
		year--
		if year < east_asian_start_year {
			return calendar_error(.out_of_range, '${name} date out of range')
		}
		y = east_asian_year(data, year, name)!
	}
	if days >= y.new_year + i64(y.days()) {
		return calendar_error(.out_of_range, '${name} date out of range')
	}
	mut day_offset := int(days - y.new_year)
	mut month := 1
	for month < y.months() && day_offset >= y.month_days(month) {
		day_offset -= y.month_days(month)
		month++
	}
	return DateFields{
		year:       year
		month:      month
		month_code: y.month_code(month)
		day:        day_offset + 1
	}
}

// east_asian_from_date converts lunar fields to days since 1970-01-01.
// `f.month` is the ordinal month; the dispatcher resolves `f.month_code` to it
// first. When a month code is also present it must match.
fn east_asian_from_date(f DateFields, data []int, name string) !i64 {
	y := east_asian_year(data, f.year, name)!
	if f.month < 1 || f.month > y.months() {
		return calendar_error(.invalid_date, '${name} month out of range: ${f.month}')
	}
	code := y.month_code(f.month)
	if f.month_code.number > 0 && (f.month_code.number != code.number || f.month_code.leap != code.leap) {
		return calendar_error(.invalid_date, '${name} month code ${f.month_code.str()} does not match month ${f.month}')
	}
	max_day := y.month_days(f.month)
	if f.day < 1 || f.day > max_day {
		return calendar_error(.invalid_date, '${name} day out of range: ${f.day}')
	}
	return y.new_year + i64(y.days_before_month(f.month) + f.day - 1)
}

fn chinese_from_date(f DateFields) !i64 {
	return east_asian_from_date(f, chinese_year_data, 'Chinese')
}

fn chinese_to_date(days i64) !DateFields {
	return east_asian_to_date(days, chinese_year_data, 'Chinese')
}

fn dangi_from_date(f DateFields) !i64 {
	return east_asian_from_date(f, dangi_year_data, 'Dangi')
}

fn dangi_to_date(days i64) !DateFields {
	return east_asian_to_date(days, dangi_year_data, 'Dangi')
}

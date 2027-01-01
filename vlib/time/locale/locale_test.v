import time
import time.locale

fn greg(year int, month int, day int) time.DateFields {
	return time.DateFields{
		year:       year
		month:      month
		month_code: time.MonthCode{
			number: u8(month)
		}
		day:        day
	}
}

fn test_en_short_date() {
	loc := locale.locale_from_id('en')!
	f := locale.date_time_format(loc, locale.DateTimeFormatOptions{
		date_style: .short
	})!
	assert f.format_fields(greg(2026, 12, 18), 0, 0, 0, 0, 0) == '12/18/26'
}

fn test_en_medium_date() {
	loc := locale.locale_from_id('en')!
	f := locale.date_time_format(loc, locale.DateTimeFormatOptions{
		date_style: .medium
	})!
	assert f.format_fields(greg(2026, 12, 18), 0, 0, 0, 0, 0) == 'Dec 18, 2026'
}

fn test_en_full_date() {
	loc := locale.locale_from_id('en')!
	f := locale.date_time_format(loc, locale.DateTimeFormatOptions{
		date_style: .full
	})!
	assert f.format_fields(greg(2026, 12, 18), 0, 0, 0, 0, 0) == 'Friday, December 18, 2026'
}

fn test_fa_persian_long_date() {
	loc := locale.locale_from_id('fa')!
	f := locale.date_time_format(loc, locale.DateTimeFormatOptions{
		calendar:   .persian
		date_style: .long
	})!
	fields := time.DateFields{
		year:       1403
		month:      1
		month_code: time.MonthCode{
			number: 1
		}
		day:        1
		era:        'ap'
		era_year:   1403
	}
	assert f.format_fields(fields, 0, 0, 0, 0, 0) == '۱ فروردین ۱۴۰۳'
}

// The expected texts are those of `Intl.DateTimeFormat`.
fn test_dates_are_converted_to_the_calendar_of_the_format() {
	date := time.parse_plain_date('2024-02-29')!
	fa := locale.date_time_format(locale.locale_from_id('fa')!, date_style: .long)!
	assert fa.format_plain_date(date)! == '۱۰ اسفند ۱۴۰۲'
	th := locale.date_time_format(locale.locale_from_id('th')!, date_style: .long)!
	assert th.format_plain_date(date)! == '29 กุมภาพันธ์ 2567'
	assert th.format_plain_date(date.with_calendar(.buddhist))! == '29 กุมภาพันธ์ 2567'

	en := locale.date_time_format(locale.locale_from_id('en')!, date_style: .long)!
	assert en.format_plain_date(date.with_calendar(.persian))! == 'February 29, 2024'
	date_time := time.plain_date_time(date, time.parse_plain_time('23:30:00')!)
	assert fa.format_plain_date_time(date_time)! == '۱۰ اسفند ۱۴۰۲'
	zoned := time.zoned_date_time(time.parse_instant('2024-02-28T22:30:00Z')!,
		time.fixed_zone('', 7200), .gregory)
	assert fa.format_zoned_date_time(zoned)! == '۱۰ اسفند ۱۴۰۲'
}

fn test_time_12h_and_24h() {
	en := locale.locale_from_id('en')!
	f12 := locale.date_time_format(en, locale.DateTimeFormatOptions{
		time_style: .short
	})!
	assert f12.format_fields(greg(2026, 12, 18), 15, 5, 0, 0, 0) == '3:05 PM'

	fa := locale.locale_from_id('fa')!
	f24 := locale.date_time_format(fa, locale.DateTimeFormatOptions{
		time_style: .short
	})!
	assert f24.format_fields(greg(2026, 12, 18), 15, 5, 0, 0, 0) == '۱۵:۰۵'
}

fn test_era_for_bce() {
	loc := locale.locale_from_id('en')!
	f := locale.date_time_format(loc, locale.DateTimeFormatOptions{
		pattern: 'G y'
	})!
	fields := time.DateFields{
		year:       0
		month:      1
		month_code: time.MonthCode{
			number: 1
		}
		day:        1
		era:        'bce'
		era_year:   1
	}
	assert f.format_fields(fields, 0, 0, 0, 0, 0) == 'BC 1'
}

fn test_leap_month_numeric_fallback() {
	loc := locale.locale_from_id('en')!
	f := locale.date_time_format(loc, locale.DateTimeFormatOptions{
		pattern: 'MMMM'
	})!
	fields := time.DateFields{
		year:       2026
		month:      5
		month_code: time.MonthCode{
			number: 5
			leap:   true
		}
		day:        1
	}
	assert f.format_fields(fields, 0, 0, 0, 0, 0) == '5'
}

fn test_quoted_literal() {
	loc := locale.locale_from_id('en')!
	f := locale.date_time_format(loc, locale.DateTimeFormatOptions{
		pattern: "yyyy 'year' MMMM"
	})!
	assert f.format_fields(greg(2026, 12, 18), 0, 0, 0, 0, 0) == '2026 year December'

	clock := locale.date_time_format(loc, locale.DateTimeFormatOptions{
		pattern: "h 'o''clock' a"
	})!
	assert clock.format_fields(greg(2026, 12, 18), 15, 0, 0, 0, 0) == "3 o'clock PM"
}

fn test_skeleton_lookup() {
	en := locale.locale_from_id('en')!
	assert en.available_format('yMMMd') or { '' } == 'MMM d, y'
	assert en.available_format('Hm') or { '' } == 'H:mm'
	assert en.available_format('doesNotExist') or { 'missing' } == 'missing'

	fa := locale.locale_from_id('fa')!
	assert fa.available_format('yMMMd') or { '' } == 'd MMM y'
}

fn test_numbering_system_override() {
	fa := locale.locale_from_id('fa')!
	latn := fa.with_numbering_system('latn')!
	f := locale.date_time_format(latn, locale.DateTimeFormatOptions{
		pattern: 'yyyy'
	})!
	assert f.format_fields(greg(1403, 1, 1), 0, 0, 0, 0, 0) == '1403'
}

fn test_combined_date_and_time() {
	en := locale.locale_from_id('en')!
	f := locale.date_time_format(en, locale.DateTimeFormatOptions{
		date_style: .medium
		time_style: .short
	})!
	assert f.format_fields(greg(2026, 12, 18), 15, 5, 0, 0, 0) == 'Dec 18, 2026, 3:05 PM'
}

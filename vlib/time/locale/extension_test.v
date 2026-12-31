module locale

import time

fn ext_fields(tag string) !time.DateFields {
	loc := locale_from_id(tag)!
	cal := loc.resolved_calendar()
	return time.parse_plain_date('2024-03-20[u-ca=${cal.id()}]')!.fields()!
}

fn ext_medium(tag string) !string {
	loc := locale_from_id(tag)!
	cal := loc.resolved_calendar()
	f := date_time_format(loc, DateTimeFormatOptions{
		date_style: .medium
	})!
	return f.format_fields(ext_fields(tag)!, 0, 0, 0, 0, 0)
}

fn test_locale_subtags_and_extensions() {
	loc := locale_from_id('fa-IR-u-ca-gregory-nu-latn-hc-h23')!
	assert loc.language == 'fa'
	assert loc.region == 'IR'
	assert loc.calendar == .gregory
	assert loc.numbering_system == 'latn'
	assert loc.hour_cycle == .h23
	assert locale_from_id('EN_gb')!.language == 'en'
	locale_from_id('xx-YY') or {
		assert err.msg().contains('unsupported')
		return
	}
	assert false, 'xx-YY should be rejected'
}

fn test_week_info_matches_cldr() {
	assert week_info('en-US')!.first_day == .sunday
	assert week_info('en-GB')!.first_day == .monday
	assert week_info('en-GB')!.min_days == 4
	assert week_info('fa-IR')!.first_day == .saturday
	assert week_info('fa-IR')!.weekend == [time.Weekday.friday]
	assert week_info('fa-AF')!.weekend == [time.Weekday.thursday, time.Weekday.friday]
	assert week_info('he-IL')!.first_day == .sunday
	assert week_info('zh-CN')!.first_day == .monday
	assert week_info('zh-TW')!.first_day == .sunday
	assert week_info('hi-IN')!.weekend == [time.Weekday.sunday]
}

fn test_medium_formats() {
	assert ext_medium('en-US')! == 'Mar 20, 2024'
	assert ext_medium('en-GB')! == '20 Mar 2024'
	assert ext_medium('ja-JP')! == '2024/03/20'
	assert ext_medium('zh-CN')! == '2024年3月20日'
	for tag in ['fa-IR', 'ar-EG', 'he-IL', 'hi-IN', 'th-TH'] {
		assert ext_medium(tag)! != ''
	}
	assert ext_medium('fa-IR')!.contains('فروردین')
	assert ext_medium('th-TH')!.contains('2567')
}

fn test_format_to_parts_roundtrip() {
	loc := locale_from_id('en-US')!
	f := date_time_format(loc, DateTimeFormatOptions{
		date_style: .long
		time_style: .medium
	})!
	fields := ext_fields('en-US')!
	text := f.format_fields(fields, 13, 45, 6, 789_000_000, -18_000)
	parts := f.format_to_parts(fields, 13, 45, 6, 789_000_000, -18_000)
	mut joined := ''
	mut kinds := []PartKind{}
	for p in parts {
		joined += p.text
		kinds << p.kind
	}
	assert joined == text
	assert PartKind.year in kinds
	assert PartKind.month in kinds
	assert PartKind.day in kinds
}

fn test_format_range_and_resolved() {
	loc := locale_from_id('en-US')!
	f := date_time_format(loc, DateTimeFormatOptions{
		date_style: .medium
	})!
	start := time.DateFields{
		year:  2024
		month: 3
		day:   10
	}
	end := time.DateFields{
		year:  2024
		month: 3
		day:   20
	}
	r := f.format_range(start, end)
	assert r.contains('–')
	assert r.contains('10')
	assert r.contains('20')
	opts := f.resolved_options()
	assert opts.locale == 'en-us'
	assert opts.calendar == .gregory
	assert opts.numbering_system == 'latn'
}

fn test_relative_time() {
	en := relative_time_format(locale_from_id('en')!, .long)
	assert en.format(-2, .day) == '2 days ago'
	assert en.format(3, .hour) == 'in 3 hours'
	fa := relative_time_format(locale_from_id('fa')!, .long)
	assert fa.format(-2, .day).contains('پیش')
	assert fa.format(3, .hour).contains('بعد')
}

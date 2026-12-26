module time

// CalendarEra describes one era of a calendar.
// `id` is the era identifier used by DateFields.era (calendars without eras
// use the calendar id). `start` is the first ISO day number of the era and
// `end` is the first day after it, so an era covers [start, end); none means
// the era is ongoing. `leap` marks an era whose year numbering follows a
// lunisolar cycle that can contain a leap month.
pub struct CalendarEra {
pub:
	id    string
	start i64
	end   ?i64
	leap  bool
}

// calendar_era_min_day is the earliest ISO day accepted by
// plain_date_from_iso_days.
const calendar_era_min_day = i64(-100_000_000)

// calendar_era_start resolves an era boundary to its ISO day number. A
// calendar with a narrower range falls back to the start of the PlainDate
// range.
fn calendar_era_start(k CalendarKind, f DateFields) i64 {
	return k.from_date(f) or { calendar_era_min_day }
}

// minimum_months_in_year returns the smallest number of months in a year.
pub fn (k CalendarKind) minimum_months_in_year() int {
	return match k {
		.coptic, .ethiopic, .ethioaa { 13 }
		.hebrew, .chinese, .dangi { 12 }
		.iso8601, .gregory, .julian, .buddhist, .japanese, .roc { 12 }
		.persian, .indian { 12 }
		.islamic_civil, .islamic_tbla, .islamic_umalqura, .islamic_rgsa { 12 }
	}
}

// maximum_months_in_year returns the largest number of months in a year.
pub fn (k CalendarKind) maximum_months_in_year() int {
	return match k {
		.coptic, .ethiopic, .ethioaa { 13 }
		.hebrew, .chinese, .dangi { 13 }
		.iso8601, .gregory, .julian, .buddhist, .japanese, .roc { 12 }
		.persian, .indian { 12 }
		.islamic_civil, .islamic_tbla, .islamic_umalqura, .islamic_rgsa { 12 }
	}
}

// minimum_days_in_month returns the length of the shortest month. It includes
// the epagomenal month of the 13-month calendars, which has 5 or 6 days.
pub fn (k CalendarKind) minimum_days_in_month() int {
	return match k {
		.iso8601, .gregory, .julian, .buddhist, .japanese, .roc { 28 }
		.persian { 29 }
		.indian { 30 }
		.coptic, .ethiopic, .ethioaa { 5 }
		.hebrew, .chinese, .dangi { 29 }
		.islamic_civil, .islamic_tbla, .islamic_umalqura, .islamic_rgsa { 29 }
	}
}

// maximum_days_in_month returns the length of the longest month.
pub fn (k CalendarKind) maximum_days_in_month() int {
	return match k {
		.iso8601, .gregory, .julian, .buddhist, .japanese, .roc { 31 }
		.persian { 31 }
		.indian { 31 }
		.coptic, .ethiopic, .ethioaa { 30 }
		.hebrew, .chinese, .dangi { 30 }
		.islamic_civil, .islamic_tbla, .islamic_umalqura, .islamic_rgsa { 30 }
	}
}

// days_in_week returns the number of days in a week. Every supported
// calendar uses seven-day weeks.
pub fn (k CalendarKind) days_in_week() int {
	return 7
}

// eras returns the eras of the calendar in chronological order. The earliest
// era starts at the beginning of the PlainDate range and the last one is
// open-ended. Calendars without era data in DateFields still return one era
// named after the calendar.
pub fn (k CalendarKind) eras() []CalendarEra {
	ce := i64(days_from_civil(1, 1, 1))
	julian_ce := epoch_days_from_jdn(julian_to_jdn(1, 1, 1))
	roc := i64(days_from_civil(1912, 1, 1))
	meiji := i64(days_from_civil(1868, 10, 23))
	taisho := i64(days_from_civil(1912, 7, 30))
	showa := i64(days_from_civil(1926, 12, 25))
	heisei := i64(days_from_civil(1989, 1, 8))
	reiwa := i64(days_from_civil(2019, 5, 1))
	hijri := calendar_era_start(k, DateFields{
		year:  1
		month: 1
		day:   1
	})
	return match k {
		.iso8601 {
			[CalendarEra{ id: 'iso8601', start: calendar_era_min_day }]
		}
		.gregory {
			[
				CalendarEra{ id: 'bce', start: calendar_era_min_day, end: ce },
				CalendarEra{ id: 'ce', start: ce },
			]
		}
		.julian {
			[
				CalendarEra{ id: 'bce', start: calendar_era_min_day, end: julian_ce },
				CalendarEra{ id: 'ce', start: julian_ce },
			]
		}
		.buddhist {
			[CalendarEra{ id: 'be', start: calendar_era_min_day }]
		}
		.japanese {
			[
				CalendarEra{ id: 'bce', start: calendar_era_min_day, end: ce },
				CalendarEra{ id: 'ce', start: ce, end: meiji },
				CalendarEra{ id: 'meiji', start: meiji, end: taisho },
				CalendarEra{ id: 'taisho', start: taisho, end: showa },
				CalendarEra{ id: 'showa', start: showa, end: heisei },
				CalendarEra{ id: 'heisei', start: heisei, end: reiwa },
				CalendarEra{ id: 'reiwa', start: reiwa },
			]
		}
		.roc {
			[
				CalendarEra{ id: 'before-roc', start: calendar_era_min_day, end: roc },
				CalendarEra{ id: 'roc', start: roc },
			]
		}
		.persian {
			[CalendarEra{ id: 'ap', start: calendar_era_min_day }]
		}
		.indian {
			[CalendarEra{ id: 'saka', start: calendar_era_min_day }]
		}
		.coptic {
			[CalendarEra{ id: 'am', start: calendar_era_min_day }]
		}
		.ethiopic {
			[CalendarEra{ id: 'am', start: calendar_era_min_day }]
		}
		.ethioaa {
			[CalendarEra{ id: 'aa', start: calendar_era_min_day }]
		}
		.hebrew {
			[CalendarEra{ id: 'am', start: calendar_era_min_day, leap: true }]
		}
		.islamic_civil, .islamic_tbla, .islamic_umalqura, .islamic_rgsa {
			[
				CalendarEra{ id: 'bh', start: calendar_era_min_day, end: hijri },
				CalendarEra{ id: 'ah', start: hijri },
			]
		}
		.chinese {
			[CalendarEra{ id: 'related-year', start: calendar_era_min_day, leap: true }]
		}
		.dangi {
			[CalendarEra{ id: 'related-year', start: calendar_era_min_day, leap: true }]
		}
	}
}

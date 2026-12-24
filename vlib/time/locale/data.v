module locale

import time

// NameSet holds the CLDR wide, abbreviated and narrow names of a field.
// An empty list means that the names are unavailable; the formatter then
// falls back to the next shorter form or to a numeric field.
struct NameSet {
	wide   []string
	abbr   []string
	narrow []string
}

// PeriodName holds the names of one day period, such as am or midnight.
struct PeriodName {
	wide   string
	abbr   string
	narrow string
}

// EraName holds the names of one era.
struct EraName {
	wide   string
	abbr   string
	narrow string
}

// PatternSet holds the CLDR patterns of the four date/time styles.
struct PatternSet {
	full   string
	long   string
	medium string
	short  string
}

// CalendarNames is the calendar-dependent part of the locale data.
struct CalendarNames {
	months      NameSet
	months_leap []string
	eras        map[string]EraName
}

// LocaleData is the resolved CLDR data used by a DateTimeFormat.
struct LocaleData {
	language          string
	calendar          time.CalendarKind
	months            NameSet
	months_leap       []string
	weekdays          NameSet
	day_periods       map[string]PeriodName
	eras              map[string]EraName
	date_formats      PatternSet
	time_formats      PatternSet
	date_time_formats PatternSet
	available_formats map[string]string
}

// locale_data resolves the data of a language, region and calendar.
// The region selects regional conventions (en-US vs en-GB, zh-CN vs zh-TW)
// and the calendar selects month and era names.
fn locale_data(language string, region string, script string, calendar time.CalendarKind) ?LocaleData {
	mut base := LocaleData{}
	match language {
		'en' {
			base = en_base(region)
		}
		'fa' {
			base = fa_base()
		}
		'ar' {
			base = ar_base()
		}
		'he' {
			base = he_base()
		}
		'ja' {
			base = ja_base()
		}
		'zh' {
			base = zh_base(is_traditional_chinese(region, script))
		}
		'hi' {
			base = hi_base()
		}
		'th' {
			base = th_base()
		}
		else {
			return none
		}
	}
	names := calendar_names(language, region, calendar)
	return LocaleData{
		...base
		calendar:    calendar
		months:      names.months
		months_leap: names.months_leap
		eras:        names.eras
	}
}

// is_traditional_chinese reports whether a Chinese locale uses Traditional
// characters. An explicit script subtag wins over the region.
fn is_traditional_chinese(region string, script string) bool {
	if script != '' {
		return script.to_lower() == 'hant'
	}
	return region == 'TW' || region == 'HK' || region == 'MO'
}

// calendar_names returns the month and era names of a language for a calendar.
// Calendars without data fall back to numeric month fields and era identifiers.
fn calendar_names(language string, region string, calendar time.CalendarKind) CalendarNames {
	return match language {
		'en' { en_calendar_names(calendar) }
		'fa' { fa_calendar_names(region, calendar) }
		'ar' { ar_calendar_names(calendar) }
		'he' { he_calendar_names(calendar) }
		'ja' { ja_calendar_names(calendar) }
		'zh' { zh_calendar_names(calendar) }
		'hi' { hi_calendar_names(calendar) }
		'th' { th_calendar_names(calendar) }
		else { CalendarNames{} }
	}
}

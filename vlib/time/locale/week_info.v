module locale

import time

// WeekInfo is the CLDR week data of a locale: the first day of the week,
// the minimal number of days in the first week of a year and the weekend.
pub struct WeekInfo {
pub:
	first_day time.Weekday
	min_days  int
	weekend   []time.Weekday
}

// WeekData is the internal CLDR form of WeekInfo, with days numbered
// 1 (Monday) to 7 (Sunday) like Intl.Locale.weekInfo.
struct WeekData {
	first_day int
	min_days  int
	weekend   []int
}

// week_data returns the CLDR week rules of a language and region.
// Values come from the CLDR weekData tables; region 001 defaults apply
// when a language has no region.
fn week_data(language string, region string) WeekData {
	return match language {
		'en' {
			if region == 'GB' {
				WeekData{ first_day: 1, min_days: 4, weekend: [6, 7] }
			} else {
				WeekData{ first_day: 7, min_days: 1, weekend: [6, 7] }
			}
		}
		'fa' {
			if region == 'AF' {
				WeekData{ first_day: 6, min_days: 1, weekend: [4, 5] }
			} else {
				WeekData{ first_day: 6, min_days: 1, weekend: [5] }
			}
		}
		'ar' {
			if region == 'SA' {
				WeekData{ first_day: 7, min_days: 1, weekend: [5, 6] }
			} else {
				WeekData{ first_day: 6, min_days: 1, weekend: [5, 6] }
			}
		}
		'he' {
			WeekData{ first_day: 7, min_days: 1, weekend: [5, 6] }
		}
		'ja' {
			WeekData{ first_day: 7, min_days: 1, weekend: [6, 7] }
		}
		'zh' {
			if region == 'TW' || region == 'HK' || region == 'MO' {
				WeekData{ first_day: 7, min_days: 1, weekend: [6, 7] }
			} else {
				WeekData{ first_day: 1, min_days: 1, weekend: [6, 7] }
			}
		}
		'hi' {
			WeekData{ first_day: 7, min_days: 1, weekend: [7] }
		}
		'th' {
			WeekData{ first_day: 7, min_days: 1, weekend: [6, 7] }
		}
		else {
			WeekData{ first_day: 7, min_days: 1, weekend: [6, 7] }
		}
	}
}

fn weekday_from_number(n int) time.Weekday {
	return unsafe { time.Weekday(n) }
}

// week_info returns the first day, minimal days and weekend of a locale.
pub fn week_info(locale_id string) !WeekInfo {
	loc := locale_from_id(locale_id)!
	data := week_data(loc.language, loc.region)
	return WeekInfo{
		first_day: weekday_from_number(data.first_day)
		min_days:  data.min_days
		weekend:   data.weekend.map(weekday_from_number(it))
	}
}

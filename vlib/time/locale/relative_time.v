module locale

import time

// RelativeTimeUnit is a unit accepted by RelativeTimeFormat.
pub enum RelativeTimeUnit {
	year
	month
	week
	day
	hour
	minute
	second
}

// RelativeTimeStyle selects the length of the unit names.
// The CLDR short and narrow forms are not tabulated yet: every style
// currently prints the long names.
pub enum RelativeTimeStyle {
	long
	short
	narrow
}

// RelativeUnitData holds the names and affixes of one relative unit.
// `{0}` in future/past is the localized number and `{1}` the unit name.
struct RelativeUnitData {
	one    string
	other  string
	future string
	past   string
}

// RelativeData is the internal CLDR data of a language.
struct RelativeData {
	units    map[string]RelativeUnitData
	list_sep string
	compact  bool
}

// RelativeTimeFormat formats past and future values such as "3 days ago".
pub struct RelativeTimeFormat {
pub:
	locale Locale
	style  RelativeTimeStyle
}

// relative_time_format builds a formatter for a locale.
pub fn relative_time_format(loc Locale, style RelativeTimeStyle) RelativeTimeFormat {
	return RelativeTimeFormat{
		locale: loc
		style:  style
	}
}

fn relative_unit_key(unit RelativeTimeUnit) string {
	return match unit {
		.year { 'year' }
		.month { 'month' }
		.week { 'week' }
		.day { 'day' }
		.hour { 'hour' }
		.minute { 'minute' }
		.second { 'second' }
	}
}

fn relative_unit(one string, other string, future string, past string) RelativeUnitData {
	return RelativeUnitData{
		one:    one
		other:  other
		future: future
		past:   past
	}
}

// relative_data returns the relative-time patterns of a language.
// zh selects Traditional forms for TW, HK and MO.
fn relative_data(language string, region string) RelativeData {
	return match language {
		'en' {
			RelativeData{
				units:    {
					'year':   relative_unit('year', 'years', 'in {0} {1}', '{0} {1} ago')
					'month':  relative_unit('month', 'months', 'in {0} {1}', '{0} {1} ago')
					'week':   relative_unit('week', 'weeks', 'in {0} {1}', '{0} {1} ago')
					'day':    relative_unit('day', 'days', 'in {0} {1}', '{0} {1} ago')
					'hour':   relative_unit('hour', 'hours', 'in {0} {1}', '{0} {1} ago')
					'minute': relative_unit('minute', 'minutes', 'in {0} {1}', '{0} {1} ago')
					'second': relative_unit('second', 'seconds', 'in {0} {1}', '{0} {1} ago')
				}
				list_sep: ', '
			}
		}
		'fa' {
			RelativeData{
				units:    {
					'year':   relative_unit('سال', 'سال', '{0} {1} بعد', '{0} {1} پیش')
					'month':  relative_unit('ماه', 'ماه', '{0} {1} بعد', '{0} {1} پیش')
					'week':   relative_unit('هفته', 'هفته', '{0} {1} بعد', '{0} {1} پیش')
					'day':    relative_unit('روز', 'روز', '{0} {1} دیگر', '{0} {1} پیش')
					'hour':   relative_unit('ساعت', 'ساعت', '{0} {1} بعد', '{0} {1} پیش')
					'minute': relative_unit('دقیقه', 'دقیقه', '{0} {1} بعد', '{0} {1} پیش')
					'second': relative_unit('ثانیه', 'ثانیه', '{0} {1} بعد', '{0} {1} پیش')
				}
				list_sep: '، '
			}
		}
		'ar' {
			RelativeData{
				units:    {
					'year':   relative_unit('سنة', 'سنوات', 'خلال {0} {1}', 'قبل {0} {1}')
					'month':  relative_unit('شهر', 'أشهر', 'خلال {0} {1}', 'قبل {0} {1}')
					'week':   relative_unit('أسبوع', 'أسابيع', 'خلال {0} {1}', 'قبل {0} {1}')
					'day':    relative_unit('يوم', 'أيام', 'خلال {0} {1}', 'قبل {0} {1}')
					'hour':   relative_unit('ساعة', 'ساعات', 'خلال {0} {1}', 'قبل {0} {1}')
					'minute': relative_unit('دقيقة', 'دقائق', 'خلال {0} {1}', 'قبل {0} {1}')
					'second': relative_unit('ثانية', 'ثوان', 'خلال {0} {1}', 'قبل {0} {1}')
				}
				list_sep: '، '
			}
		}
		'he' {
			RelativeData{
				units:    {
					'year':   relative_unit('שנה', 'שנים', 'בעוד {0} {1}', 'לפני {0} {1}')
					'month':  relative_unit('חודש', 'חודשים', 'בעוד {0} {1}', 'לפני {0} {1}')
					'week':   relative_unit('שבוע', 'שבועות', 'בעוד {0} {1}', 'לפני {0} {1}')
					'day':    relative_unit('יום', 'ימים', 'בעוד {0} {1}', 'לפני {0} {1}')
					'hour':   relative_unit('שעה', 'שעות', 'בעוד {0} {1}', 'לפני {0} {1}')
					'minute': relative_unit('דקה', 'דקות', 'בעוד {0} {1}', 'לפני {0} {1}')
					'second': relative_unit('שנייה', 'שניות', 'בעוד {0} {1}', 'לפני {0} {1}')
				}
				list_sep: ', '
			}
		}
		'ja' {
			RelativeData{
				units:    {
					'year':   relative_unit('年', '年', '{0} {1}後', '{0} {1}前')
					'month':  relative_unit('か月', 'か月', '{0} {1}後', '{0} {1}前')
					'week':   relative_unit('週間', '週間', '{0} {1}後', '{0} {1}前')
					'day':    relative_unit('日', '日', '{0} {1}後', '{0} {1}前')
					'hour':   relative_unit('時間', '時間', '{0} {1}後', '{0} {1}前')
					'minute': relative_unit('分', '分', '{0} {1}後', '{0} {1}前')
					'second': relative_unit('秒', '秒', '{0} {1}後', '{0} {1}前')
				}
				list_sep: '、'
				compact:  true
			}
		}
		'zh' {
			if region == 'TW' || region == 'HK' || region == 'MO' {
				return RelativeData{
					units:    {
						'year':   relative_unit('年', '年', '{0}{1}後', '{0}{1}前')
						'month':  relative_unit('個月', '個月', '{0}{1}後', '{0}{1}前')
						'week':   relative_unit('週', '週', '{0}{1}後', '{0}{1}前')
						'day':    relative_unit('天', '天', '{0}{1}後', '{0}{1}前')
						'hour':   relative_unit('小時', '小時', '{0}{1}後', '{0}{1}前')
						'minute': relative_unit('分鐘', '分鐘', '{0}{1}後', '{0}{1}前')
						'second': relative_unit('秒鐘', '秒鐘', '{0}{1}後', '{0}{1}前')
					}
					list_sep: '、'
					compact:  true
				}
			}
			RelativeData{
				units:    {
					'year':   relative_unit('年', '年', '{0}{1}后', '{0}{1}前')
					'month':  relative_unit('个月', '个月', '{0}{1}后', '{0}{1}前')
					'week':   relative_unit('周', '周', '{0}{1}后', '{0}{1}前')
					'day':    relative_unit('天', '天', '{0}{1}后', '{0}{1}前')
					'hour':   relative_unit('小时', '小时', '{0}{1}后', '{0}{1}前')
					'minute': relative_unit('分钟', '分钟', '{0}{1}后', '{0}{1}前')
					'second': relative_unit('秒钟', '秒钟', '{0}{1}后', '{0}{1}前')
				}
				list_sep: '、'
				compact:  true
			}
		}
		'hi' {
			RelativeData{
				units:    {
					'year':   relative_unit('वर्ष', 'वर्ष', '{0} {1} में', '{0} {1} पहले')
					'month':  relative_unit('महीना', 'महीने', '{0} {1} में', '{0} {1} पहले')
					'week':   relative_unit('सप्ताह', 'सप्ताह', '{0} {1} में', '{0} {1} पहले')
					'day':    relative_unit('दिन', 'दिन', '{0} {1} में', '{0} {1} पहले')
					'hour':   relative_unit('घंटा', 'घंटे', '{0} {1} में', '{0} {1} पहले')
					'minute': relative_unit('मिनट', 'मिनट', '{0} {1} में', '{0} {1} पहले')
					'second': relative_unit('सेकंड', 'सेकंड', '{0} {1} में', '{0} {1} पहले')
				}
				list_sep: ', '
			}
		}
		'th' {
			RelativeData{
				units:    {
					'year':   relative_unit('ปี', 'ปี', 'ในอีก {0} {1}', '{0} {1}ที่ผ่านมา')
					'month':  relative_unit('เดือน', 'เดือน', 'ในอีก {0} {1}', '{0} {1}ที่ผ่านมา')
					'week':   relative_unit('สัปดาห์', 'สัปดาห์', 'ในอีก {0} {1}', '{0} {1}ที่ผ่านมา')
					'day':    relative_unit('วัน', 'วัน', 'ในอีก {0} {1}', '{0} {1}ที่ผ่านมา')
					'hour':   relative_unit('ชั่วโมง', 'ชั่วโมง', 'ในอีก {0} {1}', '{0} {1}ที่ผ่านมา')
					'minute': relative_unit('นาที', 'นาที', 'ในอีก {0} {1}', '{0} {1}ที่ผ่านมา')
					'second': relative_unit('วินาที', 'วินาที', 'ในอีก {0} {1}', '{0} {1}ที่ผ่านมา')
				}
				list_sep: ', '
			}
		}
		else {
			RelativeData{}
		}
	}
}

// plural_category returns the CLDR plural category used by the unit names.
// Only the en and fa rules are implemented; other languages use one for 1
// and other otherwise, as documented by the task's basic plural support.
fn plural_category(language string, n i64) string {
	abs := if n < 0 { -n } else { n }
	return match language {
		'en' {
			if abs == 1 { 'one' } else { 'other' }
		}
		'fa' {
			if abs == 0 || abs == 1 { 'one' } else { 'other' }
		}
		else {
			if abs == 1 { 'one' } else { 'other' }
		}
	}
}

// format formats a signed value in a unit, such as "3 days ago".
pub fn (f RelativeTimeFormat) format(value i64, unit RelativeTimeUnit) string {
	data := relative_data(f.locale.language, f.locale.region)
	key := relative_unit_key(unit)
	ud := data.units[key] or {
		RelativeUnitData{
			one:    key
			other:  key
			future: '{0} {1}'
			past:   '{0} {1}'
		}
	}
	n := if value < 0 { -value } else { value }
	name := if plural_category(f.locale.language, n) == 'one' { ud.one } else { ud.other }
	number := format_int(int(n), 1, f.locale.numbering_system)
	template := if value < 0 { ud.past } else { ud.future }
	return template.replace('{0}', number).replace('{1}', name)
}

// format_duration formats a calendar duration with the locale's unit names,
// such as "1 year, 2 months". Sub-second fields are ignored.
pub fn (f RelativeTimeFormat) format_duration(d time.CalendarDuration) string {
	data := relative_data(f.locale.language, f.locale.region)
	mut pieces := []string{}
	if d.years != 0 {
		pieces << f.unit_text(data, d.years, 'year')
	}
	if d.months != 0 {
		pieces << f.unit_text(data, d.months, 'month')
	}
	if d.weeks != 0 {
		pieces << f.unit_text(data, d.weeks, 'week')
	}
	if d.days != 0 {
		pieces << f.unit_text(data, d.days, 'day')
	}
	if d.hours != 0 {
		pieces << f.unit_text(data, d.hours, 'hour')
	}
	if d.minutes != 0 {
		pieces << f.unit_text(data, d.minutes, 'minute')
	}
	if d.seconds != 0 {
		pieces << f.unit_text(data, d.seconds, 'second')
	}
	if pieces.len == 0 {
		return f.unit_text(data, 0, 'second')
	}
	return pieces.join(data.list_sep)
}

fn (f RelativeTimeFormat) unit_text(data RelativeData, value i64, key string) string {
	ud := data.units[key] or { RelativeUnitData{ one: key, other: key } }
	n := if value < 0 { -value } else { value }
	name := if plural_category(f.locale.language, n) == 'one' { ud.one } else { ud.other }
	number := format_int(int(n), 1, f.locale.numbering_system)
	sep := if data.compact { '' } else { ' ' }
	return '${number}${sep}${name}'
}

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

// locale_data resolves the data of a language and calendar pair.
fn locale_data(language string, calendar time.CalendarKind) ?LocaleData {
	mut base := LocaleData{}
	match language {
		'en' {
			base = en_base()
		}
		'fa' {
			base = fa_base()
		}
		else {
			return none
		}
	}
	names := calendar_names(language, calendar)
	return LocaleData{
		...base
		calendar:    calendar
		months:      names.months
		months_leap: names.months_leap
		eras:        names.eras
	}
}

fn en_base() LocaleData {
	return LocaleData{
		language:          'en'
		weekdays:          NameSet{
			wide:   ['Sunday', 'Monday', 'Tuesday', 'Wednesday', 'Thursday', 'Friday', 'Saturday']
			abbr:   ['Sun', 'Mon', 'Tue', 'Wed', 'Thu', 'Fri', 'Sat']
			narrow: ['S', 'M', 'T', 'W', 'T', 'F', 'S']
		}
		day_periods:       {
			'am':         PeriodName{
				wide:   'AM'
				abbr:   'AM'
				narrow: 'a'
			}
			'pm':         PeriodName{
				wide:   'PM'
				abbr:   'PM'
				narrow: 'p'
			}
			'midnight':   PeriodName{
				wide:   'midnight'
				abbr:   'midnight'
				narrow: 'mi'
			}
			'noon':       PeriodName{
				wide:   'noon'
				abbr:   'noon'
				narrow: 'n'
			}
			'morning1':   PeriodName{
				wide:   'in the morning'
				abbr:   'in the morning'
				narrow: 'in the morning'
			}
			'afternoon1': PeriodName{
				wide:   'in the afternoon'
				abbr:   'in the afternoon'
				narrow: 'in the afternoon'
			}
			'evening1':   PeriodName{
				wide:   'in the evening'
				abbr:   'in the evening'
				narrow: 'in the evening'
			}
			'night1':     PeriodName{
				wide:   'at night'
				abbr:   'at night'
				narrow: 'at night'
			}
		}
		date_formats:      PatternSet{
			full:   'EEEE, MMMM d, y'
			long:   'MMMM d, y'
			medium: 'MMM d, y'
			short:  'M/d/yy'
		}
		time_formats:      PatternSet{
			full:   'h:mm:ss a zzzz'
			long:   'h:mm:ss a z'
			medium: 'h:mm:ss a'
			short:  'h:mm a'
		}
		date_time_formats: PatternSet{
			full:   "{1} 'at' {0}"
			long:   "{1} 'at' {0}"
			medium: '{1}, {0}'
			short:  '{1}, {0}'
		}
		available_formats: {
			'Gy':     'y G'
			'GyMMM':  'MMM y G'
			'Md':     'M/d'
			'MEd':    'EEE, M/d'
			'hm':     'h:mm a'
			'hms':    'h:mm:ss a'
			'Hm':     'H:mm'
			'Hms':    'H:mm:ss'
			'yMd':    'M/d/y'
			'yMEd':   'EEE, M/d/y'
			'yMMMd':  'MMM d, y'
			'yMMMMd': 'MMMM d, y'
		}
	}
}

fn fa_base() LocaleData {
	return LocaleData{
		language:          'fa'
		weekdays:          NameSet{
			wide:   ['یکشنبه', 'دوشنبه', 'سه شنبه', 'چهارشنبه',
				'پنج شنبه', 'جمعه', 'شنبه']
			abbr:   ['یکشنبه', 'دوشنبه', 'سه شنبه', 'چهارشنبه',
				'پنج شنبه', 'جمعه', 'شنبه']
			narrow: ['ی', 'د', 'س', 'چ', 'پ', 'ج', 'ش']
		}
		day_periods:       {
			'am':         PeriodName{
				wide:   'قبل از ظهر'
				abbr:   'ق.ظ'
				narrow: 'ق'
			}
			'pm':         PeriodName{
				wide:   'بعد از ظهر'
				abbr:   'ب.ظ'
				narrow: 'ب'
			}
			'midnight':   PeriodName{
				wide:   'نیمه شب'
				abbr:   'نیمه شب'
				narrow: 'ن'
			}
			'noon':       PeriodName{
				wide:   'ظهر'
				abbr:   'ظهر'
				narrow: 'ظ'
			}
			'morning1':   PeriodName{
				wide:   'صبح'
				abbr:   'صبح'
				narrow: 'ص'
			}
			'afternoon1': PeriodName{
				wide:   'بعد از ظهر'
				abbr:   'بعد از ظهر'
				narrow: 'ب'
			}
			'evening1':   PeriodName{
				wide:   'عصر'
				abbr:   'عصر'
				narrow: 'ع'
			}
			'night1':     PeriodName{
				wide:   'شب'
				abbr:   'شب'
				narrow: 'ش'
			}
		}
		date_formats:      PatternSet{
			full:   'EEEE d MMMM y'
			long:   'd MMMM y'
			medium: 'd MMM y'
			short:  'y/M/d'
		}
		time_formats:      PatternSet{
			full:   'H:mm:ss zzzz'
			long:   'H:mm:ss z'
			medium: 'H:mm:ss'
			short:  'H:mm'
		}
		date_time_formats: PatternSet{
			full:   '{1}، ساعت {0}'
			long:   '{1}، ساعت {0}'
			medium: '{1}، {0}'
			short:  '{1}، {0}'
		}
		available_formats: {
			'Gy':     'y G'
			'GyMMM':  'MMM y G'
			'Md':     'M/d'
			'MEd':    'EEE M/d'
			'hm':     'h:mm a'
			'hms':    'h:mm:ss a'
			'Hm':     'H:mm'
			'Hms':    'H:mm:ss'
			'yMd':    'y/M/d'
			'yMEd':   'EEE y/M/d'
			'yMMMd':  'd MMM y'
			'yMMMMd': 'd MMMM y'
		}
	}
}

// calendar_names returns the month and era names of a language for a calendar.
// Calendars without data fall back to numeric month fields and era identifiers.
fn calendar_names(language string, calendar time.CalendarKind) CalendarNames {
	return match calendar {
		.gregory, .iso8601, .julian, .buddhist, .japanese, .roc {
			gregorian_names(language)
		}
		.persian {
			persian_names(language)
		}
		else {
			CalendarNames{}
		}
	}
}

fn gregorian_names(language string) CalendarNames {
	return match language {
		'en' {
			CalendarNames{
				months: NameSet{
					wide:   ['January', 'February', 'March', 'April', 'May', 'June', 'July', 'August',
						'September', 'October', 'November', 'December']
					abbr:   ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct',
						'Nov', 'Dec']
					narrow: ['J', 'F', 'M', 'A', 'M', 'J', 'J', 'A', 'S', 'O', 'N', 'D']
				}
				eras:   {
					'bce': EraName{
						wide:   'Before Christ'
						abbr:   'BC'
						narrow: 'B'
					}
					'ce':  EraName{
						wide:   'Anno Domini'
						abbr:   'AD'
						narrow: 'A'
					}
				}
			}
		}
		'fa' {
			CalendarNames{
				months: NameSet{
					wide: ['ژانویه', 'فوریه', 'مارس', 'آوریل', 'مه', 'ژوئن',
						'ژوئیه', 'اوت', 'سپتامبر', 'اکتبر', 'نوامبر',
						'دسامبر']
					abbr: ['ژانویه', 'فوریه', 'مارس', 'آوریل', 'مه', 'ژوئن',
						'ژوئیه', 'اوت', 'سپتامبر', 'اکتبر', 'نوامبر',
						'دسامبر']
				}
				eras:   {
					'bce': EraName{
						wide:   'قبل از میلاد'
						abbr:   'ق.م.'
						narrow: 'ق'
					}
					'ce':  EraName{
						wide:   'میلادی'
						abbr:   'م.'
						narrow: 'م'
					}
				}
			}
		}
		else {
			CalendarNames{}
		}
	}
}

fn persian_names(language string) CalendarNames {
	return match language {
		'en' {
			CalendarNames{
				months: NameSet{
					wide:   ['Farvardin', 'Ordibehesht', 'Khordad', 'Tir', 'Mordad', 'Shahrivar',
						'Mehr', 'Aban', 'Azar', 'Dey', 'Bahman', 'Esfand']
					abbr:   ['Far', 'Ord', 'Kho', 'Tir', 'Mor', 'Sha', 'Meh', 'Aba', 'Aza', 'Dey',
						'Bah', 'Esf']
					narrow: ['F', 'O', 'K', 'T', 'M', 'S', 'M', 'A', 'A', 'D', 'B', 'E']
				}
				eras:   {
					'ap': EraName{
						wide:   'Anno Persico'
						abbr:   'AP'
						narrow: 'A'
					}
				}
			}
		}
		'fa' {
			CalendarNames{
				months: NameSet{
					wide:   ['فروردین', 'اردیبهشت', 'خرداد', 'تیر', 'مرداد',
						'شهریور', 'مهر', 'آبان', 'آذر', 'دی', 'بهمن', 'اسفند']
					abbr:   ['فروردین', 'اردیبهشت', 'خرداد', 'تیر', 'مرداد',
						'شهریور', 'مهر', 'آبان', 'آذر', 'دی', 'بهمن', 'اسفند']
					narrow: ['ف', 'ا', 'خ', 'ت', 'م', 'ش', 'م', 'آ', 'آ', 'د', 'ب',
						'ا']
				}
				eras:   {
					'ap': EraName{
						wide:   'هجری شمسی'
						abbr:   'ه.ش.'
						narrow: 'ه'
					}
				}
			}
		}
		else {
			CalendarNames{}
		}
	}
}

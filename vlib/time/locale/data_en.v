module locale

import time

// data_en.v holds the English CLDR data. Region selects the en-US or en-GB
// conventions, because they differ in field order, hour cycle and week rules.
fn en_base(region string) LocaleData {
	base := LocaleData{
		language:          'en'
		weekdays:          NameSet{
			wide:   ['Sunday', 'Monday', 'Tuesday', 'Wednesday', 'Thursday', 'Friday', 'Saturday']
			abbr:   ['Sun', 'Mon', 'Tue', 'Wed', 'Thu', 'Fri', 'Sat']
			narrow: ['S', 'M', 'T', 'W', 'T', 'F', 'S']
		}
		day_periods:       {
			'am':         PeriodName{ wide: 'AM', abbr: 'AM', narrow: 'AM' }
			'pm':         PeriodName{ wide: 'PM', abbr: 'PM', narrow: 'PM' }
			'midnight':   PeriodName{ wide: 'midnight', abbr: 'midnight', narrow: 'mi' }
			'noon':       PeriodName{ wide: 'noon', abbr: 'noon', narrow: 'n' }
			'morning1':   PeriodName{ wide: 'in the morning', abbr: 'in the morning', narrow: 'in the morning' }
			'afternoon1': PeriodName{ wide: 'in the afternoon', abbr: 'in the afternoon', narrow: 'in the afternoon' }
			'evening1':   PeriodName{ wide: 'in the evening', abbr: 'in the evening', narrow: 'in the evening' }
			'night1':     PeriodName{ wide: 'in the morning', abbr: 'in the morning', narrow: 'in the morning' }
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
			full:   "{1}' at '{0}"
			long:   "{1}' at '{0}"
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
			'Hms':    'HH:mm:ss'
			'yMd':    'M/d/y'
			'yMEd':   'EEE, M/d/y'
			'yMMMd':  'MMM d, y'
			'yMMMMd': 'MMMM d, y'
		}
	}
	if region != 'GB' {
		return base
	}
	return LocaleData{
		...base
		date_formats:      PatternSet{
			full:   'EEEE, d MMMM y'
			long:   'd MMMM y'
			medium: 'd MMM y'
			short:  'dd/MM/y'
		}
		time_formats:      PatternSet{
			full:   'HH:mm:ss zzzz'
			long:   'HH:mm:ss z'
			medium: 'HH:mm:ss'
			short:  'HH:mm'
		}
		available_formats: {
			'Gy':     'y G'
			'GyMMM':  'MMM y G'
			'Md':     'd/M'
			'MEd':    'EEE d/M'
			'hm':     'HH:mm'
			'hms':    'HH:mm:ss'
			'Hm':     'HH:mm'
			'Hms':    'HH:mm:ss'
			'yMd':    'd/M/y'
			'yMEd':   'EEE, d/M/y'
			'yMMMd':  'd MMM y'
			'yMMMMd': 'd MMMM y'
		}
	}
}

fn en_calendar_names(calendar time.CalendarKind) CalendarNames {
	return match calendar {
		.gregory, .iso8601, .julian, .roc {
			CalendarNames{
				months: NameSet{
					wide:   [
						'January',
						'February',
						'March',
						'April',
						'May',
						'June',
						'July',
						'August',
						'September',
						'October',
						'November',
						'December',
					]
					abbr:   ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct',
						'Nov', 'Dec']
					narrow: ['J', 'F', 'M', 'A', 'M', 'J', 'J', 'A', 'S', 'O', 'N', 'D']
				}
				eras:   {
					'ce':  EraName{ wide: 'Anno Domini', abbr: 'AD', narrow: 'A' }
					'bce': EraName{ wide: 'Before Christ', abbr: 'BC', narrow: 'B' }
				}
			}
		}
		.persian {
			CalendarNames{
				months: NameSet{
					wide:   [
						'Farvardin',
						'Ordibehesht',
						'Khordad',
						'Tir',
						'Mordad',
						'Shahrivar',
						'Mehr',
						'Aban',
						'Azar',
						'Dey',
						'Bahman',
						'Esfand',
					]
					abbr:   [
						'Farvardin',
						'Ordibehesht',
						'Khordad',
						'Tir',
						'Mordad',
						'Shahrivar',
						'Mehr',
						'Aban',
						'Azar',
						'Dey',
						'Bahman',
						'Esfand',
					]
					narrow: ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
				}
				eras:   {
					'ap': EraName{ wide: 'AP', abbr: 'AP', narrow: 'AP' }
				}
			}
		}
		else {
			CalendarNames{}
		}
	}
}

module locale

import time

// data_he.v holds the Hebrew CLDR data.
fn he_base() LocaleData {
	return LocaleData{
		language:          'he'
		weekdays:          NameSet{
			wide:   ['יום ראשון', 'יום שני', 'יום שלישי', 'יום רביעי',
				'יום חמישי', 'יום שישי', 'יום שבת']
			abbr:   ['יום א׳', 'יום ב׳', 'יום ג׳', 'יום ד׳', 'יום ה׳',
				'יום ו׳', 'שבת']
			narrow: ['א׳', 'ב׳', 'ג׳', 'ד׳', 'ה׳', 'ו׳', 'ש׳']
		}
		day_periods:       {
			'am':         PeriodName{ wide: 'AM', abbr: 'AM', narrow: 'AM' }
			'pm':         PeriodName{ wide: 'PM', abbr: 'PM', narrow: 'PM' }
			'morning1':   PeriodName{ wide: 'בבוקר', abbr: 'בוקר', narrow: 'בבוקר' }
			'afternoon1': PeriodName{ wide: 'בצהריים', abbr: 'צהריים', narrow: 'בצהריים' }
			'evening1':   PeriodName{ wide: 'בערב', abbr: 'ערב', narrow: 'בערב' }
			'night1':     PeriodName{ wide: 'בלילה', abbr: 'לילה', narrow: 'בלילה' }
		}
		date_formats:      PatternSet{
			full:   'EEEE, d בMMMM y'
			long:   'd בMMMM y'
			medium: 'd בMMM y'
			short:  'd.M.y'
		}
		time_formats:      PatternSet{
			full:   'H:mm:ss zzzz'
			long:   'H:mm:ss z'
			medium: 'H:mm:ss'
			short:  'H:mm'
		}
		date_time_formats: PatternSet{
			full:   '{1} בשעה {0}'
			long:   '{1} בשעה {0}'
			medium: '{1}, {0}'
			short:  '{1}, {0}'
		}
		available_formats: {
			'Gy':     'y G'
			'GyMMM':  'MMM y G'
			'Md':     'd.M'
			'MEd':    'EEE, d.M'
			'hm':     'H:mm'
			'hms':    'H:mm:ss'
			'Hm':     'H:mm'
			'Hms':    'H:mm:ss'
			'yMd':    'd.M.y'
			'yMEd':   'EEE, d.M.y'
			'yMMMd':  'd בMMM y'
			'yMMMMd': 'd בMMMM y'
		}
	}
}

fn he_calendar_names(calendar time.CalendarKind) CalendarNames {
	return match calendar {
		.gregory, .iso8601, .julian, .roc {
			CalendarNames{
				months: NameSet{
					wide:   [
						'ינואר',
						'פברואר',
						'מרץ',
						'אפריל',
						'מאי',
						'יוני',
						'יולי',
						'אוגוסט',
						'ספטמבר',
						'אוקטובר',
						'נובמבר',
						'דצמבר',
					]
					abbr:   ['ינו׳', 'פבר׳', 'מרץ', 'אפר׳', 'מאי', 'יוני',
						'יולי', 'אוג׳', 'ספט׳', 'אוק׳', 'נוב׳', 'דצמ׳']
					narrow: ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
				}
				eras:   {
					'ce':  EraName{ wide: 'לספירה', abbr: 'לספירה', narrow: 'אחריי' }
					'bce': EraName{ wide: 'לפני הספירה', abbr: 'לפנה״ס', narrow: 'לפני' }
				}
			}
		}
		.persian {
			CalendarNames{
				months: NameSet{
					wide:   ['פרורדין', 'ארדיבהשת', 'ח׳רדאד', 'תיר',
						'מרדאד', 'שהריור', 'מהר', 'אבאן', 'אד׳ר', 'די',
						'בהמן', 'אספנד']
					abbr:   ['פרורדין', 'ארדיבהשת', 'ח׳רדאד', 'תיר',
						'מרדאד', 'שהריור', 'מהר', 'אבאן', 'אד׳ר', 'די',
						'בהמן', 'אספנד']
					narrow: ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
				}
				eras:   {
					'ap': EraName{ wide: 'הספירה הפרסית', abbr: 'AP', narrow: 'AP' }
				}
			}
		}
		.hebrew {
			CalendarNames{
				months:      NameSet{
					wide:   ['תשרי', 'חשוון', 'כסלו', 'טבת', 'שבט', 'אדר',
						'ניסן', 'אייר', 'סיוון', 'תמוז', 'אב', 'אלול']
					abbr:   ['תשרי', 'חשוון', 'כסלו', 'טבת', 'שבט', 'אדר',
						'ניסן', 'אייר', 'סיוון', 'תמוז', 'אב', 'אלול']
					narrow: ['תש׳', 'חש׳', 'כס׳', 'טב׳', 'שב׳', 'אד׳', 'ני׳',
						'אי׳', 'סי׳', 'תמ׳', 'אב', 'אל׳']
				}
				months_leap: ['', '', '', '', 'אדר א׳']
				eras:        {
					'am': EraName{ wide: 'לבריאת העולם', abbr: 'AM', narrow: 'AM' }
				}
			}
		}
		else {
			CalendarNames{}
		}
	}
}

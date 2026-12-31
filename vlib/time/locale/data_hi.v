module locale

import time

// data_hi.v holds the Hindi CLDR data.
fn hi_base() LocaleData {
	return LocaleData{
		language:          'hi'
		weekdays:          NameSet{
			wide:   ['रविवार', 'सोमवार', 'मंगलवार',
				'बुधवार', 'गुरुवार', 'शुक्रवार',
				'शनिवार']
			abbr:   ['रवि', 'सोम', 'मंगल', 'बुध', 'गुरु',
				'शुक्र', 'शनि']
			narrow: ['र', 'सो', 'मं', 'बु', 'गु', 'शु', 'श']
		}
		day_periods:       {
			'am':         PeriodName{ wide: 'am', abbr: 'am', narrow: 'am' }
			'pm':         PeriodName{ wide: 'pm', abbr: 'pm', narrow: 'pm' }
			'morning1':   PeriodName{ wide: 'सुबह', abbr: 'सुबह', narrow: 'सुबह' }
			'afternoon1': PeriodName{ wide: 'दोपहर', abbr: 'दोपहर', narrow: 'दोपहर' }
			'evening1':   PeriodName{ wide: 'शाम', abbr: 'शाम', narrow: 'शाम' }
			'night1':     PeriodName{ wide: 'रात', abbr: 'रात', narrow: 'रात' }
		}
		date_formats:      PatternSet{
			full:   'EEEE, d MMMM y'
			long:   'd MMMM y'
			medium: 'd MMM y'
			short:  'd/M/yy'
		}
		time_formats:      PatternSet{
			full:   'h:mm:ss a zzzz'
			long:   'h:mm:ss a z'
			medium: 'h:mm:ss a'
			short:  'h:mm a'
		}
		date_time_formats: PatternSet{
			full:   '{1} को {0}'
			long:   '{1} को {0}'
			medium: '{1}, {0}'
			short:  '{1}, {0}'
		}
		available_formats: {
			'Gy':     'y G'
			'GyMMM':  'MMM G y'
			'Md':     'd/M'
			'MEd':    'EEE, d/M'
			'hm':     'h:mm a'
			'hms':    'h:mm:ss a'
			'Hm':     'HH:mm'
			'Hms':    'HH:mm:ss'
			'yMd':    'd/M/y'
			'yMEd':   'EEE, d/M/y'
			'yMMMd':  'd MMM y'
			'yMMMMd': 'd MMMM y'
		}
	}
}

fn hi_calendar_names(calendar time.CalendarKind) CalendarNames {
	return match calendar {
		.gregory, .iso8601, .julian, .roc {
			CalendarNames{
				months: NameSet{
					wide:   [
						'जनवरी',
						'फ़रवरी',
						'मार्च',
						'अप्रैल',
						'मई',
						'जून',
						'जुलाई',
						'अगस्त',
						'सितंबर',
						'अक्टूबर',
						'नवंबर',
						'दिसंबर',
					]
					abbr:   ['जन॰', 'फ़र॰', 'मार्च', 'अप्रैल',
						'मई', 'जून', 'जुल॰', 'अग॰', 'सित॰',
						'अक्टू॰', 'नव॰', 'दिस॰']
					narrow: ['ज', 'फ़', 'मा', 'अ', 'म', 'जू', 'जु', 'अ',
						'सि', 'अ', 'न', 'दि']
				}
				eras:   {
					'ce':  EraName{ wide: 'ईसवी सन', abbr: 'ईस्वी', narrow: 'ईस्वी' }
					'bce': EraName{ wide: 'ईसा-पूर्व', abbr: 'ईसा-पूर्व', narrow: 'ईसा-पूर्व' }
				}
			}
		}
		.persian {
			CalendarNames{
				months: NameSet{
					wide:   [
						'फर्वादिन',
						'ओर्दिवेहेस्ट',
						'खोरर्दाद',
						'टिर',
						'मोरदाद',
						'शाहरीवर्',
						'मेहर',
						'अवन',
						'अज़र',
						'डे',
						'बहमन',
						'ईस्फन्द्',
					]
					abbr:   [
						'फर्वादिन',
						'ओर्दिवेहेस्ट',
						'खोरर्दाद',
						'टिर',
						'मोरदाद',
						'शाहरीवर्',
						'मेहर',
						'अवन',
						'अज़र',
						'डे',
						'बहमन',
						'ईस्फन्द्',
					]
					narrow: ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
				}
				eras:   {
					'ap': EraName{ wide: 'AP', abbr: 'AP', narrow: 'AP' }
				}
			}
		}
		.indian {
			CalendarNames{
				months: NameSet{
					wide:   [
						'चैत्र',
						'वैशाख',
						'ज्येष्ठ',
						'आषाढ़',
						'श्रावण',
						'भाद्रपद',
						'अश्विन',
						'कार्तिक',
						'अग्रहायण',
						'पौष',
						'माघ',
						'फाल्गुन',
					]
					abbr:   [
						'चैत्र',
						'वैशाख',
						'ज्येष्ठ',
						'आषाढ़',
						'श्रावण',
						'भाद्रपद',
						'अश्विन',
						'कार्तिक',
						'अग्रहायण',
						'पौष',
						'माघ',
						'फाल्गुन',
					]
					narrow: ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
				}
				eras:   {
					'saka': EraName{ wide: 'शक', abbr: 'शक', narrow: 'शक' }
				}
			}
		}
		else {
			CalendarNames{}
		}
	}
}

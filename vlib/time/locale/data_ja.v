module locale

import time

// data_ja.v holds the Japanese CLDR data.
fn ja_base() LocaleData {
	return LocaleData{
		language:          'ja'
		weekdays:          NameSet{
			wide:   ['日曜日', '月曜日', '火曜日', '水曜日', '木曜日', '金曜日',
				'土曜日']
			abbr:   ['日', '月', '火', '水', '木', '金', '土']
			narrow: ['日', '月', '火', '水', '木', '金', '土']
		}
		day_periods:       {
			'am':         PeriodName{ wide: '午前', abbr: '午前', narrow: '午前' }
			'pm':         PeriodName{ wide: '午後', abbr: '午後', narrow: '午後' }
			'morning1':   PeriodName{ wide: '朝', abbr: '朝', narrow: '朝' }
			'afternoon1': PeriodName{ wide: '昼', abbr: '昼', narrow: '昼' }
			'evening1':   PeriodName{ wide: '夜', abbr: '夜', narrow: '夜' }
			'night1':     PeriodName{ wide: '夜中', abbr: '夜中', narrow: '夜中' }
		}
		date_formats:      PatternSet{
			full:   'y年M月d日EEEE'
			long:   'y年M月d日'
			medium: 'y/MM/dd'
			short:  'y/MM/dd'
		}
		time_formats:      PatternSet{
			full:   'H時mm分ss秒 zzzz'
			long:   'H:mm:ss z'
			medium: 'H:mm:ss'
			short:  'H:mm'
		}
		date_time_formats: PatternSet{
			full:   '{1} {0}'
			long:   '{1} {0}'
			medium: '{1} {0}'
			short:  '{1} {0}'
		}
		available_formats: {
			'Gy':     'Gy年'
			'GyMMM':  'Gy年MMM月'
			'Md':     'M/d'
			'MEd':    'M/d(EEE)'
			'hm':     'H:mm'
			'hms':    'H:mm:ss'
			'Hm':     'H:mm'
			'Hms':    'H:mm:ss'
			'yMd':    'y/M/d'
			'yMEd':   'y/M/d(EEE)'
			'yMMMd':  'y年MMM月d日'
			'yMMMMd': 'y年MMMM月d日'
		}
	}
}

fn ja_calendar_names(calendar time.CalendarKind) CalendarNames {
	return match calendar {
		.gregory, .iso8601, .julian, .roc {
			CalendarNames{
				months: NameSet{
					wide:   ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
					abbr:   ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
					narrow: ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
				}
				eras:   {
					'ce':  EraName{ wide: '西暦', abbr: '西暦', narrow: 'AD' }
					'bce': EraName{ wide: '紀元前', abbr: '紀元前', narrow: 'BC' }
				}
			}
		}
		.japanese {
			CalendarNames{
				months: NameSet{
					wide:   ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
					abbr:   ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
					narrow: ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
				}
				eras:   {
					'reiwa':  EraName{ wide: '令和', abbr: '令和', narrow: 'R' }
					'heisei': EraName{ wide: '平成', abbr: '平成', narrow: 'H' }
					'showa':  EraName{ wide: '昭和', abbr: '昭和', narrow: 'S' }
					'taisho': EraName{ wide: '大正', abbr: '大正', narrow: 'T' }
					'meiji':  EraName{ wide: '明治', abbr: '明治', narrow: 'M' }
					'ce':     EraName{ wide: '西暦', abbr: '西暦', narrow: 'AD' }
					'bce':    EraName{ wide: '紀元前', abbr: '紀元前', narrow: 'BC' }
				}
			}
		}
		.persian {
			CalendarNames{
				months: NameSet{
					wide:   ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
					abbr:   ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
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

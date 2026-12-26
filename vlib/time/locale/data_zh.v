module locale

import time

// data_zh.v holds the Chinese CLDR data. Region (or script) selects Simplified
// zh-CN or Traditional zh-TW text.
fn zh_base(traditional bool) LocaleData {
	if traditional {
		return LocaleData{
			language:          'zh'
			weekdays:          NameSet{
				wide:   ['星期日', '星期一', '星期二', '星期三', '星期四', '星期五',
					'星期六']
				abbr:   ['週日', '週一', '週二', '週三', '週四', '週五', '週六']
				narrow: ['日', '一', '二', '三', '四', '五', '六']
			}
			day_periods:       {
				'am':         PeriodName{ wide: '上午', abbr: '上午', narrow: '上午' }
				'pm':         PeriodName{ wide: '下午', abbr: '下午', narrow: '下午' }
				'morning1':   PeriodName{ wide: '上午', abbr: '上午', narrow: '上午' }
				'afternoon1': PeriodName{ wide: '下午', abbr: '下午', narrow: '下午' }
				'evening1':   PeriodName{ wide: '晚上', abbr: '晚上', narrow: '晚上' }
				'night1':     PeriodName{ wide: '凌晨', abbr: '凌晨', narrow: '凌晨' }
			}
			date_formats:      PatternSet{
				full:   'y年M月d日 EEEE'
				long:   'y年M月d日'
				medium: 'y年M月d日'
				short:  'y/M/d'
			}
			time_formats:      PatternSet{
				full:   'ah:mm:ss [zzzz]'
				long:   'ah:mm:ss [z]'
				medium: 'ah:mm:ss'
				short:  'ah:mm'
			}
			date_time_formats: PatternSet{
				full:   '{1} {0}'
				long:   '{1} {0}'
				medium: '{1} {0}'
				short:  '{1} {0}'
			}
			available_formats: {
				'Gy':     'Gy年'
				'GyMMM':  'Gy年MMM月'
				'Md':     'M/d'
				'MEd':    'M/d（EEE）'
				'hm':     'ah:mm'
				'hms':    'ah:mm:ss'
				'Hm':     'HH:mm'
				'Hms':    'HH:mm:ss'
				'yMd':    'y/M/d'
				'yMEd':   'y/M/d（EEE）'
				'yMMMd':  'y年MMM月d日'
				'yMMMMd': 'y年MMMM月d日'
			}
		}
	}
	return LocaleData{
		language:          'zh'
		weekdays:          NameSet{
			wide:   ['星期日', '星期一', '星期二', '星期三', '星期四', '星期五',
				'星期六']
			abbr:   ['周日', '周一', '周二', '周三', '周四', '周五', '周六']
			narrow: ['日', '一', '二', '三', '四', '五', '六']
		}
		day_periods:       {
			'am':         PeriodName{ wide: '上午', abbr: '上午', narrow: '上午' }
			'pm':         PeriodName{ wide: '下午', abbr: '下午', narrow: '下午' }
			'morning1':   PeriodName{ wide: '上午', abbr: '上午', narrow: '上午' }
			'afternoon1': PeriodName{ wide: '下午', abbr: '下午', narrow: '下午' }
			'evening1':   PeriodName{ wide: '晚上', abbr: '晚上', narrow: '晚上' }
			'night1':     PeriodName{ wide: '凌晨', abbr: '凌晨', narrow: '凌晨' }
		}
		date_formats:      PatternSet{
			full:   'y年M月d日EEEE'
			long:   'y年M月d日'
			medium: 'y年M月d日'
			short:  'y/M/d'
		}
		time_formats:      PatternSet{
			full:   'zzzz HH:mm:ss'
			long:   'z HH:mm:ss'
			medium: 'HH:mm:ss'
			short:  'HH:mm'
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
			'MEd':    'M/dEEE'
			'hm':     'HH:mm'
			'hms':    'HH:mm:ss'
			'Hm':     'HH:mm'
			'Hms':    'HH:mm:ss'
			'yMd':    'y/M/d'
			'yMEd':   'y/M/dEEE'
			'yMMMd':  'y年MMM月d日'
			'yMMMMd': 'y年MMMM月d日'
		}
	}
}

fn zh_calendar_names(calendar time.CalendarKind) CalendarNames {
	return match calendar {
		.gregory, .iso8601, .julian, .roc {
			CalendarNames{
				months: NameSet{
					wide:   ['一月', '二月', '三月', '四月', '五月', '六月', '七月',
						'八月', '九月', '十月', '十一月', '十二月']
					abbr:   ['1月', '2月', '3月', '4月', '5月', '6月', '7月', '8月', '9月',
						'10月', '11月', '12月']
					narrow: ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
				}
				eras:   {
					'ce':  EraName{ wide: '公元', abbr: '公元', narrow: '公元' }
					'bce': EraName{ wide: '公元前', abbr: '公元前', narrow: '公元前' }
				}
			}
		}
		.persian {
			CalendarNames{
				months: NameSet{
					wide:   ['01', '02', '03', '04', '05', '06', '07', '08', '09', '10', '11',
						'12']
					abbr:   ['01', '02', '03', '04', '05', '06', '07', '08', '09', '10', '11',
						'12']
					narrow: ['01', '02', '03', '04', '05', '06', '07', '08', '09', '10', '11',
						'12']
				}
				eras:   {
					'ap': EraName{ wide: '波斯历', abbr: '波斯历', narrow: '波斯历' }
				}
			}
		}
		.chinese, .dangi {
			CalendarNames{
				months:      NameSet{
					wide:   ['正月', '二月', '三月', '四月', '五月', '六月', '七月',
						'八月', '九月', '十月', '十一月', '腊月']
					abbr:   ['正月', '二月', '三月', '四月', '五月', '六月', '七月',
						'八月', '九月', '十月', '十一月', '腊月']
					narrow: ['正', '二', '三', '四', '五', '六', '七', '八', '九', '十',
						'冬', '腊']
				}
				months_leap: ['', '闰二月']
				eras:        {}
			}
		}
		else {
			CalendarNames{}
		}
	}
}

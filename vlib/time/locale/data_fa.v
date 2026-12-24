module locale

import time

// data_fa.v holds the Persian CLDR data. Iranian and Afghan Persian share
// patterns but name the Persian months differently.
fn fa_base() LocaleData {
	return LocaleData{
		language:          'fa'
		weekdays:          NameSet{
			wide:   ['یکشنبه', 'دوشنبه', 'سه‌شنبه', 'چهارشنبه',
				'پنجشنبه', 'جمعه', 'شنبه']
			abbr:   ['یکشنبه', 'دوشنبه', 'سه‌شنبه', 'چهارشنبه',
				'پنجشنبه', 'جمعه', 'شنبه']
			narrow: ['ی', 'د', 'س', 'چ', 'پ', 'ج', 'ش']
		}
		day_periods:       {
			'am':         PeriodName{ wide: 'ق.ظ.', abbr: 'ق.ظ.', narrow: 'ق.ظ.' }
			'pm':         PeriodName{ wide: 'ب.ظ.', abbr: 'ب.ظ.', narrow: 'ب.ظ.' }
			'midnight':   PeriodName{ wide: 'نیمه شب', abbr: 'نیمه شب', narrow: 'ن' }
			'noon':       PeriodName{ wide: 'ظهر', abbr: 'ظهر', narrow: 'ظ' }
			'morning1':   PeriodName{ wide: 'صبح', abbr: 'صبح', narrow: 'صبح' }
			'afternoon1': PeriodName{ wide: 'عصر', abbr: 'عصر', narrow: 'عصر' }
			'evening1':   PeriodName{ wide: 'شب', abbr: 'شب', narrow: 'شب' }
			'night1':     PeriodName{ wide: 'بامداد', abbr: 'بامداد', narrow: 'بامداد' }
		}
		date_formats:      PatternSet{
			full:   'y MMMM d, EEEE'
			long:   'd MMMM y'
			medium: 'd MMMM y'
			short:  'y/M/d'
		}
		time_formats:      PatternSet{
			full:   'H:mm:ss (zzzz)'
			long:   'H:mm:ss (z)'
			medium: 'H:mm:ss'
			short:  'H:mm'
		}
		date_time_formats: PatternSet{
			full:   '{1} ساعت {0}'
			long:   '{1} ساعت {0}'
			medium: '{1}، {0}'
			short:  '{1}, {0}'
		}
		available_formats: {
			'Gy':     'y G'
			'GyMMM':  'MMM y G'
			'Md':     'M/d'
			'MEd':    'EEE M/d'
			'hm':     'H:mm'
			'hms':    'H:mm:ss'
			'Hm':     'H:mm'
			'Hms':    'H:mm:ss'
			'yMd':    'y/M/d'
			'yMEd':   'EEE y/M/d'
			'yMMMd':  'd MMM y'
			'yMMMMd': 'd MMMM y'
		}
	}
}

fn fa_calendar_names(region string, calendar time.CalendarKind) CalendarNames {
	return match calendar {
		.gregory, .iso8601, .julian, .roc {
			CalendarNames{
				months: NameSet{
					wide:   [
						'ژانویه',
						'فوریه',
						'مارس',
						'آوریل',
						'مه',
						'ژوئن',
						'ژوئیه',
						'اوت',
						'سپتامبر',
						'اکتبر',
						'نوامبر',
						'دسامبر',
					]
					abbr:   [
						'ژانویه',
						'فوریه',
						'مارس',
						'آوریل',
						'مه',
						'ژوئن',
						'ژوئیه',
						'اوت',
						'سپتامبر',
						'اکتبر',
						'نوامبر',
						'دسامبر',
					]
					narrow: ['ژ', 'ف', 'م', 'آ', 'م', 'ژ', 'ژ', 'ا', 'س', 'ا', 'ن',
						'د']
				}
				eras:   {
					'ce':  EraName{ wide: 'میلادی', abbr: 'م.', narrow: 'م' }
					'bce': EraName{ wide: 'قبل از میلاد', abbr: 'ق.م.', narrow: 'ق' }
				}
			}
		}
		.persian {
			if region == 'AF' {
				CalendarNames{
					months: NameSet{
						wide:   ['حمل', 'ثور', 'جوزا', 'سرطان', 'اسد', 'سنبلهٔ',
							'میزان', 'عقرب', 'قوس', 'جدی', 'دلو', 'حوت']
						abbr:   ['حمل', 'ثور', 'جوزا', 'سرطان', 'اسد', 'سنبلهٔ',
							'میزان', 'عقرب', 'قوس', 'جدی', 'دلو', 'حوت']
						narrow: ['ح', 'ث', 'ج', 'س', 'ا', 'س', 'م', 'ع', 'ق', 'ج', 'د',
							'ح']
					}
					eras:   {
						'ap': EraName{ wide: 'هجری شمسی', abbr: 'ه‍.ش.', narrow: 'ه‍.ش.' }
					}
				}
			} else {
				CalendarNames{
					months: NameSet{
						wide:   ['فروردین', 'اردیبهشت', 'خرداد', 'تیر',
							'مرداد', 'شهریور', 'مهر', 'آبان', 'آذر', 'دی',
							'بهمن', 'اسفند']
						abbr:   ['فروردین', 'اردیبهشت', 'خرداد', 'تیر',
							'مرداد', 'شهریور', 'مهر', 'آبان', 'آذر', 'دی',
							'بهمن', 'اسفند']
						narrow: ['ف', 'ا', 'خ', 'ت', 'م', 'ش', 'م', 'آ', 'آ', 'د', 'ب',
							'ا']
					}
					eras:   {
						'ap': EraName{ wide: 'هجری شمسی', abbr: 'ه‍.ش.', narrow: 'ه‍.ش.' }
					}
				}
			}
		}
		else {
			CalendarNames{}
		}
	}
}

module locale

import time

// data_ar.v holds the Arabic CLDR data (Egypt and Saudi Arabia share patterns).
fn ar_base() LocaleData {
	return LocaleData{
		language:          'ar'
		weekdays:          NameSet{
			wide:   ['الأحد', 'الاثنين', 'الثلاثاء', 'الأربعاء',
				'الخميس', 'الجمعة', 'السبت']
			abbr:   ['الأحد', 'الاثنين', 'الثلاثاء', 'الأربعاء',
				'الخميس', 'الجمعة', 'السبت']
			narrow: ['ح', 'ن', 'ث', 'ر', 'خ', 'ج', 'س']
		}
		day_periods:       {
			'am':         PeriodName{ wide: 'ص', abbr: 'ص', narrow: 'ص' }
			'pm':         PeriodName{ wide: 'م', abbr: 'م', narrow: 'م' }
			'morning1':   PeriodName{ wide: 'صباحًا', abbr: 'ص', narrow: 'صباحًا' }
			'afternoon1': PeriodName{ wide: 'بعد الظهر', abbr: 'بعد الظهر', narrow: 'بعد الظهر' }
			'evening1':   PeriodName{ wide: 'مساءً', abbr: 'مساءً', narrow: 'مساءً' }
			'night1':     PeriodName{ wide: 'ليلاً', abbr: 'ليلاً', narrow: 'ليلاً' }
		}
		date_formats:      PatternSet{
			full:   'EEEE، d MMMM y'
			long:   'd MMMM y'
			medium: 'd/M/y'
			short:  'd/M/y'
		}
		time_formats:      PatternSet{
			full:   'h:mm:ss a zzzz'
			long:   'h:mm:ss a z'
			medium: 'h:mm:ss a'
			short:  'h:mm a'
		}
		date_time_formats: PatternSet{
			full:   '{1} في {0}'
			long:   '{1} في {0}'
			medium: '{1}، {0}'
			short:  '{1}، {0}'
		}
		available_formats: {
			'Gy':     'y G'
			'GyMMM':  'MMM y G'
			'Md':     'd/M'
			'MEd':    'EEE، d/M'
			'hm':     'h:mm a'
			'hms':    'h:mm:ss a'
			'Hm':     'H:mm'
			'Hms':    'H:mm:ss'
			'yMd':    'd/M/y'
			'yMEd':   'EEE، d/M/y'
			'yMMMd':  'd MMM y'
			'yMMMMd': 'd MMMM y'
		}
	}
}

fn ar_calendar_names(calendar time.CalendarKind) CalendarNames {
	return match calendar {
		.gregory, .iso8601, .julian, .roc {
			CalendarNames{
				months: NameSet{
					wide:   [
						'يناير',
						'فبراير',
						'مارس',
						'أبريل',
						'مايو',
						'يونيو',
						'يوليو',
						'أغسطس',
						'سبتمبر',
						'أكتوبر',
						'نوفمبر',
						'ديسمبر',
					]
					abbr:   [
						'يناير',
						'فبراير',
						'مارس',
						'أبريل',
						'مايو',
						'يونيو',
						'يوليو',
						'أغسطس',
						'سبتمبر',
						'أكتوبر',
						'نوفمبر',
						'ديسمبر',
					]
					narrow: ['ي', 'ف', 'م', 'أ', 'و', 'ن', 'ل', 'غ', 'س', 'ك', 'ب',
						'د']
				}
				eras:   {
					'ce':  EraName{ wide: 'ميلادي', abbr: 'م', narrow: 'م' }
					'bce': EraName{ wide: 'قبل الميلاد', abbr: 'ق.م', narrow: 'ق.م' }
				}
			}
		}
		.persian {
			CalendarNames{
				months: NameSet{
					wide:   ['فرفردن', 'أذربيهشت', 'خرداد', 'تار', 'مرداد',
						'شهرفار', 'مهر', 'آيان', 'آذر', 'دي', 'بهمن',
						'اسفندار']
					abbr:   ['فرفردن', 'أذربيهشت', 'خرداد', 'تار', 'مرداد',
						'شهرفار', 'مهر', 'آيان', 'آذر', 'دي', 'بهمن',
						'اسفندار']
					narrow: ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
				}
				eras:   {
					'ap': EraName{ wide: 'ه‍.ش', abbr: 'ه‍.ش', narrow: 'ه‍.ش' }
				}
			}
		}
		.islamic_civil, .islamic_tbla, .islamic_umalqura, .islamic_rgsa {
			CalendarNames{
				months: NameSet{
					wide:   [
						'محرم',
						'صفر',
						'ربيع الأول',
						'ربيع الآخر',
						'جمادى الأولى',
						'جمادى الآخرة',
						'رجب',
						'شعبان',
						'رمضان',
						'شوال',
						'ذو القعدة',
						'ذو الحجة',
					]
					abbr:   [
						'محرم',
						'صفر',
						'ربيع الأول',
						'ربيع الآخر',
						'جمادى الأولى',
						'جمادى الآخرة',
						'رجب',
						'شعبان',
						'رمضان',
						'شوال',
						'ذو القعدة',
						'ذو الحجة',
					]
					narrow: ['١', '٢', '٣', '٤', '٥', '٦', '٧', '٨', '٩', '١٠', '١١',
						'١٢']
				}
				eras:   {
					'ah': EraName{ wide: 'هـ', abbr: 'هـ', narrow: 'هـ' }
					'bh': EraName{ wide: 'هـ', abbr: 'هـ', narrow: 'هـ' }
				}
			}
		}
		.coptic {
			CalendarNames{
				months: NameSet{
					wide:   [
						'توت',
						'بابه',
						'هاتور',
						'كيهك',
						'طوبة',
						'أمشير',
						'برمهات',
						'برمودة',
						'بشنس',
						'بؤونة',
						'أبيب',
						'مسرى',
						'نسيئ',
					]
					abbr:   [
						'توت',
						'بابه',
						'هاتور',
						'كيهك',
						'طوبة',
						'أمشير',
						'برمهات',
						'برمودة',
						'بشنس',
						'بؤونة',
						'أبيب',
						'مسرى',
						'نسيئ',
					]
					narrow: ['١', '٢', '٣', '٤', '٥', '٦', '٧', '٨', '٩', '١٠', '١١',
						'١٢', '١٣']
				}
				eras:   {
					'am': EraName{ wide: 'AM', abbr: 'AM', narrow: 'AM' }
				}
			}
		}
		.ethiopic, .ethioaa {
			CalendarNames{
				months: NameSet{
					wide:   [
						'مسكريم',
						'تكمت',
						'هدار',
						'تهساس',
						'تر',
						'يكتت',
						'مجابيت',
						'ميازيا',
						'جنبت',
						'سين',
						'هامل',
						'نهاس',
						'باجمن',
					]
					abbr:   [
						'مسكريم',
						'تكمت',
						'هدار',
						'تهساس',
						'تر',
						'يكتت',
						'مجابيت',
						'ميازيا',
						'جنبت',
						'سين',
						'هامل',
						'نهاس',
						'باجمن',
					]
					narrow: ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12', '13']
				}
				eras:   {
					'am': EraName{ wide: 'AM', abbr: 'AM', narrow: 'AM' }
				}
			}
		}
		else {
			CalendarNames{}
		}
	}
}

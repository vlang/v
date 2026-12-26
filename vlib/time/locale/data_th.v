module locale

import time

// data_th.v holds the Thai CLDR data. The default calendar is Buddhist.
fn th_base() LocaleData {
	return LocaleData{
		language:          'th'
		weekdays:          NameSet{
			wide:   ['วันอาทิตย์', 'วันจันทร์',
				'วันอังคาร', 'วันพุธ', 'วันพฤหัสบดี',
				'วันศุกร์', 'วันเสาร์']
			abbr:   ['อาทิตย์', 'จันทร์', 'อังคาร', 'พุธ',
				'พฤหัส', 'ศุกร์', 'เสาร์']
			narrow: ['อา', 'จ', 'อ', 'พ', 'พฤ', 'ศ', 'ส']
		}
		day_periods:       {
			'am':         PeriodName{ wide: 'AM', abbr: 'AM', narrow: 'AM' }
			'pm':         PeriodName{ wide: 'PM', abbr: 'PM', narrow: 'PM' }
			'morning1':   PeriodName{ wide: 'ในตอนเช้า', abbr: 'ในตอนเช้า', narrow: 'เช้า' }
			'afternoon1': PeriodName{ wide: 'บ่าย', abbr: 'บ่าย', narrow: 'บ่าย' }
			'evening1':   PeriodName{ wide: 'ค่ำ', abbr: 'ค่ำ', narrow: 'ค่ำ' }
			'night1':     PeriodName{ wide: 'กลางคืน', abbr: 'กลางคืน', narrow: 'กลางคืน' }
		}
		date_formats:      PatternSet{
			full:   'EEEEที่ d MMMM G y'
			long:   'd MMMM y'
			medium: 'd MMM y'
			short:  'd/M/yy'
		}
		time_formats:      PatternSet{
			full:   'H นาฬิกา mm นาที ss วินาที zzzz'
			long:   'H นาฬิกา mm นาที ss วินาที z'
			medium: 'HH:mm:ss'
			short:  'HH:mm'
		}
		date_time_formats: PatternSet{
			full:   '{1} เวลา {0}'
			long:   '{1} เวลา {0}'
			medium: '{1} {0}'
			short:  '{1} {0}'
		}
		available_formats: {
			'Gy':     'G y'
			'GyMMM':  'MMM G y'
			'Md':     'd/M'
			'MEd':    'EEE d/M'
			'hm':     'HH:mm'
			'hms':    'HH:mm:ss'
			'Hm':     'HH:mm'
			'Hms':    'HH:mm:ss'
			'yMd':    'd/M/y'
			'yMEd':   'EEE d/M/y'
			'yMMMd':  'd MMM y'
			'yMMMMd': 'd MMMM y'
		}
	}
}

fn th_calendar_names(calendar time.CalendarKind) CalendarNames {
	return match calendar {
		.gregory, .iso8601, .julian, .roc {
			CalendarNames{
				months: NameSet{
					wide:   [
						'มกราคม',
						'กุมภาพันธ์',
						'มีนาคม',
						'เมษายน',
						'พฤษภาคม',
						'มิถุนายน',
						'กรกฎาคม',
						'สิงหาคม',
						'กันยายน',
						'ตุลาคม',
						'พฤศจิกายน',
						'ธันวาคม',
					]
					abbr:   ['ม.ค.', 'ก.พ.', 'มี.ค.', 'เม.ย.', 'พ.ค.',
						'มิ.ย.', 'ก.ค.', 'ส.ค.', 'ก.ย.', 'ต.ค.', 'พ.ย.',
						'ธ.ค.']
					narrow: ['ม.ค.', 'ก.พ.', 'มี.ค.', 'เม.ย.', 'พ.ค.',
						'มิ.ย.', 'ก.ค.', 'ส.ค.', 'ก.ย.', 'ต.ค.', 'พ.ย.',
						'ธ.ค.']
				}
				eras:   {
					'ce':  EraName{ wide: 'คริสต์ศักราช', abbr: 'ค.ศ.', narrow: 'ค.ศ.' }
					'bce': EraName{ wide: 'ปีก่อนคริสตกาล', abbr: 'ก่อน ค.ศ.', narrow: 'ก่อน ค.ศ.' }
				}
			}
		}
		.buddhist {
			CalendarNames{
				months: NameSet{
					wide:   [
						'มกราคม',
						'กุมภาพันธ์',
						'มีนาคม',
						'เมษายน',
						'พฤษภาคม',
						'มิถุนายน',
						'กรกฎาคม',
						'สิงหาคม',
						'กันยายน',
						'ตุลาคม',
						'พฤศจิกายน',
						'ธันวาคม',
					]
					abbr:   ['ม.ค.', 'ก.พ.', 'มี.ค.', 'เม.ย.', 'พ.ค.',
						'มิ.ย.', 'ก.ค.', 'ส.ค.', 'ก.ย.', 'ต.ค.', 'พ.ย.',
						'ธ.ค.']
					narrow: ['ม.ค.', 'ก.พ.', 'มี.ค.', 'เม.ย.', 'พ.ค.',
						'มิ.ย.', 'ก.ค.', 'ส.ค.', 'ก.ย.', 'ต.ค.', 'พ.ย.',
						'ธ.ค.']
				}
				eras:   {
					'be': EraName{ wide: 'พุทธศักราช', abbr: 'พ.ศ.', narrow: 'พ.ศ.' }
				}
			}
		}
		.persian {
			CalendarNames{
				months: NameSet{
					wide:   [
						'ฟาร์วาร์ดิน',
						'ออร์ดิเบเฮชต์',
						'คอร์แดด',
						'เตอร์',
						'มอร์แดด',
						'ชาหริวาร์',
						'เมฮร์',
						'อะบาน',
						'อะซาร์',
						'เดย์',
						'บาฮ์มาน',
						'เอสฟานด์',
					]
					abbr:   [
						'ฟาร์วาร์ดิน',
						'ออร์ดิเบเฮชต์',
						'คอร์แดด',
						'เตอร์',
						'มอร์แดด',
						'ชาหริวาร์',
						'เมฮร์',
						'อะบาน',
						'อะซาร์',
						'เดย์',
						'บาฮ์มาน',
						'เอสฟานด์',
					]
					narrow: ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12']
				}
				eras:   {
					'ap': EraName{ wide: 'ปีเปอร์เซีย', abbr: 'ปีเปอร์เซีย', narrow: 'ปีเปอร์เซีย' }
				}
			}
		}
		else {
			CalendarNames{}
		}
	}
}

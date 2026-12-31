module time

// Buddhist calendar: Gregorian months and days, with year BE = CE + 543.
fn buddhist_from_date(f DateFields) !i64 {
	return iso_from_date(DateFields{
		...f
		year: f.year - 543
	})
}

fn buddhist_to_date(days i64) DateFields {
	f := iso_to_date(days)
	y := f.year + 543
	return DateFields{
		...f
		year:     y
		era:      'be'
		era_year: y
	}
}

// Republic of China (Minguo) calendar: Gregorian months and days,
// with year 1 starting in 1912.
fn roc_from_date(f DateFields) !i64 {
	return iso_from_date(DateFields{
		...f
		year: f.year + 1911
	})
}

fn roc_to_date(days i64) DateFields {
	f := iso_to_date(days)
	y := f.year - 1911
	return DateFields{
		...f
		year:     y
		era:      if y >= 1 { 'roc' } else { 'before-roc' }
		era_year: if y >= 1 { y } else { 1 - y }
	}
}

struct JapaneseEra {
	id    string
	year  int
	month int
	day   int
}

fn japanese_era_table() []JapaneseEra {
	return [
		JapaneseEra{
			id:    'reiwa'
			year:  2019
			month: 5
			day:   1
		},
		JapaneseEra{
			id:    'heisei'
			year:  1989
			month: 1
			day:   8
		},
		JapaneseEra{
			id:    'showa'
			year:  1926
			month: 12
			day:   25
		},
		JapaneseEra{
			id:    'taisho'
			year:  1912
			month: 7
			day:   30
		},
		JapaneseEra{
			id:    'meiji'
			year:  1868
			month: 10
			day:   23
		},
	]
}

fn japanese_era_for_days(days i64) ?JapaneseEra {
	for e in japanese_era_table() {
		if days >= i64(days_from_civil(e.year, e.month, e.day)) {
			return e
		}
	}
	return none
}

// Japanese calendar: Gregorian months and days, with an era for each reign.
// Before the Meiji era the Gregorian CE/BCE eras are used, following CLDR.
fn japanese_from_date(f DateFields) !i64 {
	mut year := f.year
	if era := f.era {
		if era != 'ce' && era != 'bce' {
			mut found := false
			for e in japanese_era_table() {
				if e.id == era {
					year = e.year + (f.era_year or { 1 }) - 1
					found = true
					break
				}
			}
			if !found {
				return calendar_error(.invalid_date, 'unknown Japanese era: "${era}"')
			}
		}
	}
	return iso_from_date(DateFields{
		...f
		year: year
	})
}

fn japanese_to_date(days i64) DateFields {
	f := iso_to_date(days)
	if e := japanese_era_for_days(days) {
		return DateFields{
			...f
			era:      e.id
			era_year: f.year - e.year + 1
		}
	}
	y := f.year
	return DateFields{
		...f
		era:      if y >= 1 { 'ce' } else { 'bce' }
		era_year: if y >= 1 { y } else { 1 - y }
	}
}

const persian_breaks = [
	-61,
	9,
	38,
	199,
	426,
	686,
	756,
	818,
	1111,
	1181,
	1210,
	1635,
	2060,
	2097,
	2192,
	2262,
	2324,
	2394,
	2456,
	3178,
]!

struct JalCal {
	leap  int
	gy    int
	march int
}

// jal_cal is the Borkowski leap-year calculation used by jalaali-js.
// `leap == 0` means a leap year; otherwise it is the distance to the next leap year.
fn jal_cal(jy int, without_leap bool) !JalCal {
	gy := jy + 621
	mut leap_j := -14
	mut jp := persian_breaks[0]
	if jy < jp || jy >= persian_breaks[persian_breaks.len - 1] {
		return calendar_error(.out_of_range, 'Persian year out of range: ${jy}')
	}
	mut jump := 0
	for i in 1 .. persian_breaks.len {
		jm := persian_breaks[i]
		jump = jm - jp
		if jy < jm {
			break
		}
		leap_j += (jump / 33) * 8 + ((jump % 33) / 4)
		jp = jm
	}
	mut n := jy - jp
	leap_j += (n / 33) * 8 + ((n % 33 + 3) / 4)
	if jump % 33 == 4 && jump - n == 4 {
		leap_j++
	}
	leap_g := gy / 4 - ((gy / 100 + 1) * 3) / 4 - 150
	march := 20 + leap_j - leap_g
	mut leap := 0
	if !without_leap {
		if jump - n < 6 {
			n = n - jump + ((jump + 4) / 33) * 33
		}
		leap = (((n + 1) % 33) - 1) % 4
		if leap == -1 {
			leap = 4
		}
	}
	return JalCal{
		leap:  leap
		gy:    gy
		march: march
	}
}

fn persian_days_in_month(year int, month int, leap int) int {
	if month <= 6 {
		return 31
	}
	if month <= 11 {
		return 30
	}
	return if leap == 0 { 30 } else { 29 }
}

// Persian (Solar Hijri) calendar, arithmetic Borkowski variant.
fn persian_from_date(f DateFields) !i64 {
	if f.month < 1 || f.month > 12 {
		return calendar_error(.invalid_date, 'Persian month out of range: ${f.month}')
	}
	r := jal_cal(f.year, false)!
	max_day := persian_days_in_month(f.year, f.month, r.leap)
	if f.day < 1 || f.day > max_day {
		return calendar_error(.invalid_date, 'Persian day out of range: ${f.day}')
	}
	base := days_from_civil(r.gy, 3, r.march)
	offset := (f.month - 1) * 31 - (f.month / 7) * (f.month - 7) + f.day - 1
	return i64(base + offset)
}

fn persian_to_date(days i64) !DateFields {
	gy, _, _ := civil_from_days(days)
	mut jy := gy - 621
	r := jal_cal(jy, false)!
	year_start := days_from_civil(r.gy, 3, r.march)
	mut k := days - i64(year_start)
	if k >= 0 {
		if k <= 185 {
			month := int(k / 31) + 1
			day := int(k % 31) + 1
			return DateFields{
				year:       jy
				month:      month
				month_code: MonthCode{
					number: u8(month)
				}
				day:        day
				era:        'ap'
				era_year:   jy
			}
		}
		k -= 186
	} else {
		jy--
		k += 179
		if r.leap == 1 {
			k++
		}
	}
	month := int(k / 30) + 7
	day := int(k % 30) + 1
	return DateFields{
		year:       jy
		month:      month
		month_code: MonthCode{
			number: u8(month)
		}
		day:        day
		era:        'ap'
		era_year:   jy
	}
}

// Indian national (Saka) calendar.
fn indian_chaitra_days(saka_year int) int {
	return if is_leap_year(saka_year + 78) { 31 } else { 30 }
}

fn indian_days_in_month(saka_year int, month int) int {
	return match month {
		1 { indian_chaitra_days(saka_year) }
		2, 3, 4, 5, 6 { 31 }
		7, 8, 9, 10, 11, 12 { 30 }
		else { 0 }
	}
}

fn indian_year_start(saka_year int) i64 {
	gy := saka_year + 78
	return i64(days_from_civil(gy, 3, if is_leap_year(gy) { 21 } else { 22 }))
}

fn indian_from_date(f DateFields) !i64 {
	if f.month < 1 || f.month > 12 {
		return calendar_error(.invalid_date, 'Indian month out of range: ${f.month}')
	}
	max_day := indian_days_in_month(f.year, f.month)
	if f.day < 1 || f.day > max_day {
		return calendar_error(.invalid_date, 'Indian day out of range: ${f.day}')
	}
	mut offset := i64(0)
	for m in 1 .. f.month {
		offset += indian_days_in_month(f.year, m)
	}
	offset += f.day - 1
	return indian_year_start(f.year) + offset
}

fn indian_to_date(days i64) DateFields {
	gy, _, _ := civil_from_days(days)
	mut year := gy - 78
	if days < indian_year_start(year) {
		year--
	}
	mut offset := days - indian_year_start(year)
	mut month := 1
	for month < 12 && offset >= indian_days_in_month(year, month) {
		offset -= indian_days_in_month(year, month)
		month++
	}
	return DateFields{
		year:       year
		month:      month
		month_code: MonthCode{
			number: u8(month)
		}
		day:        int(offset) + 1
		era:        'saka'
		era_year:   year
	}
}

// Coptic calendar: 12 months of 30 days plus a short 13th month.
// Leap years are those where year % 4 == 3.
const coptic_epoch_jdn = i64(1825030)

fn coptic_from_date(f DateFields) !i64 {
	if f.month < 1 || f.month > 13 {
		return calendar_error(.invalid_date, 'Coptic month out of range: ${f.month}')
	}
	max_day := if f.month == 13 {
		if floor_mod(i64(f.year), 4) == 3 { 6 } else { 5 }
	} else {
		30
	}
	if f.day < 1 || f.day > max_day {
		return calendar_error(.invalid_date, 'Coptic day out of range: ${f.day}')
	}
	n := i64(365) * (f.year - 1) + floor_div(i64(f.year), 4) + (f.month - 1) * 30 + (f.day - 1)
	return epoch_days_from_jdn(coptic_epoch_jdn) + n
}

fn coptic_to_date(days i64) DateFields {
	n := days - epoch_days_from_jdn(coptic_epoch_jdn)
	mut year := int(floor_div(n + 365, 1461)) * 4
	for i64(365) * year + floor_div(i64(year + 1), 4) <= n {
		year++
	}
	for i64(365) * (year - 1) + floor_div(i64(year), 4) > n {
		year--
	}
	year_start := i64(365) * (year - 1) + floor_div(i64(year), 4)
	doy := n - year_start
	month := int(doy / 30) + 1
	day := int(doy % 30) + 1
	return DateFields{
		year:       year
		month:      month
		month_code: MonthCode{
			number: u8(month)
		}
		day:        day
		era:        'am'
		era_year:   year
	}
}

// Ethiopian calendar: same month structure as Coptic, with the Amete Mihret epoch.
// Amete Alem (ethioaa) is Amete Mihret plus 5500 years.
const ethiopic_epoch_jdn = i64(1724221)
const ethiopic_amete_alem_offset = 5500

fn ethiopic_am_from_date(f DateFields) !i64 {
	if f.month < 1 || f.month > 13 {
		return calendar_error(.invalid_date, 'Ethiopic month out of range: ${f.month}')
	}
	max_day := if f.month == 13 {
		if floor_mod(i64(f.year), 4) == 3 { 6 } else { 5 }
	} else {
		30
	}
	if f.day < 1 || f.day > max_day {
		return calendar_error(.invalid_date, 'Ethiopic day out of range: ${f.day}')
	}
	n := i64(365) * (f.year - 1) + floor_div(i64(f.year), 4) + (f.month - 1) * 30 + (f.day - 1)
	return epoch_days_from_jdn(ethiopic_epoch_jdn) + n
}

fn ethiopic_am_to_date(days i64) DateFields {
	n := days - epoch_days_from_jdn(ethiopic_epoch_jdn)
	mut year := int(floor_div(n + 365, 1461)) * 4
	for i64(365) * year + floor_div(i64(year + 1), 4) <= n {
		year++
	}
	for i64(365) * (year - 1) + floor_div(i64(year), 4) > n {
		year--
	}
	year_start := i64(365) * (year - 1) + floor_div(i64(year), 4)
	doy := n - year_start
	month := int(doy / 30) + 1
	day := int(doy % 30) + 1
	return DateFields{
		year:       year
		month:      month
		month_code: MonthCode{
			number: u8(month)
		}
		day:        day
		era:        'am'
		era_year:   year
	}
}

fn ethiopic_from_date(f DateFields) !i64 {
	return ethiopic_am_from_date(f)
}

fn ethiopic_to_date(days i64) DateFields {
	return ethiopic_am_to_date(days)
}

fn ethioaa_from_date(f DateFields) !i64 {
	return ethiopic_am_from_date(DateFields{
		...f
		year: f.year - ethiopic_amete_alem_offset
	})
}

fn ethioaa_to_date(days i64) DateFields {
	f := ethiopic_am_to_date(days)
	y := f.year + ethiopic_amete_alem_offset
	return DateFields{
		...f
		year:     y
		era:      'aa'
		era_year: y
	}
}

module time

fn test_windows_system_time_rule_converts_the_fields() {
	$if windows {
		st := SystemTime{
			month:       3
			day:         2
			day_of_week: 0
			hour:        2
			minute:      30
			second:      15
		}
		rule := windows_system_time_rule(st)
		assert rule.kind == .month_week_day
		assert rule.month == 3
		assert rule.week == 2
		assert rule.weekday == 0
		assert rule.seconds == 2 * seconds_per_hour + 30 * seconds_per_minute + 15
	}
}

fn test_windows_posix_rule_carries_the_zones_and_transition_rules() {
	$if windows {
		mut info := TimeZoneInformation{}
		info.standard_date = SystemTime{
			month:       10
			day:         5
			day_of_week: 0
			hour:        2
		}
		info.daylight_date = SystemTime{
			month:       4
			day:         1
			day_of_week: 0
			hour:        2
		}
		rule := windows_posix_rule(Zone{
			name:   'EST'
			offset: -5 * seconds_per_hour
		}, Zone{
			name:   'EDT'
			offset: -4 * seconds_per_hour
			is_dst: true
		}, info)
		assert rule.std_name == 'EST'
		assert rule.std_offset == -5 * seconds_per_hour
		assert rule.dst_name == 'EDT'
		assert rule.dst_offset == -4 * seconds_per_hour
		assert rule.has_dst
		assert rule.start.month == 4 && rule.start.week == 1 && rule.start.weekday == 0
		assert rule.end.month == 10 && rule.end.week == 5 && rule.end.weekday == 0
		assert rule.start.seconds == 2 * seconds_per_hour
		assert rule.end.seconds == 2 * seconds_per_hour
	}
}

fn test_windows_month_week_day_fifth_week_is_the_last_occurrence() {
	$if windows {
		for year in [2024, 2025, 2026, 2038] {
			for month in 1 .. 13 {
				days := days_in_month(month, year) or { 31 }
				day := windows_month_week_day(year, month, 5, 0)
				assert day >= 1 && day <= days, '${year}-${month}: ${day}'
				assert day + 7 > days, '${year}-${month}: ${day} is not the last Sunday'
				assert Time.new(Time{
					year:  year
					month: month
					day:   day
				}).weekday() == .sunday
			}
		}
	}
}

fn test_add_windows_year_transitions_southern_hemisphere() {
	$if windows {
		mut rules := TimeZoneInformation{
			bias:          300
			standard_date: SystemTime{
				month:       4
				day:         1
				day_of_week: 0
				hour:        2
			}
			daylight_date: SystemTime{
				month:       10
				day:         1
				day_of_week: 0
				hour:        2
			}
			daylight_bias: -60
		}
		rules.standard_name[0] = u16(`A`)
		rules.daylight_name[0] = u16(`B`)
		mut loc := &Location{
			name: 'Local'
		}
		loc.add_windows_year_transitions(2000, rules)
		assert loc.transitions.len == 3
		// The year starts in daylight time, since DST ends (April) before it starts (October).
		assert loc.zones[loc.transitions[0].index].is_dst
		assert loc.transitions[0].when == time_fields_to_unix(Time{
			year:  2000
			month: 1
			day:   1
		}) + 4 * seconds_per_hour
		assert !loc.zones[loc.transitions[1].index].is_dst
		assert loc.zones[loc.transitions[2].index].is_dst
		assert loc.transitions[1].when < loc.transitions[2].when
	}
}

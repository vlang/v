import os
import sync
import time

// Defer loading until testsuite_begin has selected the bundled zoneinfo.
const shanghai_fixture = sync.new_lazy_lock(fn () &time.Location {
	return time.load_location('Asia/Shanghai') or { panic(err) }
})

fn shanghai_location() &time.Location {
	mut location := shanghai_fixture
	return *location.get()
}

fn testsuite_begin() {
	os.setenv('ZONEINFO', os.join_path(@VEXEROOT, 'vlib', 'time', 'tzdata', 'zoneinfo.zip'), true)
}

fn test_load_location_utc() {
	loc := time.load_location('UTC')!
	assert loc.offset_at(1_704_067_200)! == 0
	t := loc.unix_to_local(1_704_067_200)!
	assert t.unix() == 1_704_067_200
	t_loc := t.location() or { panic('missing location') }
	assert t_loc.name == 'UTC'
	assert (t.zone()!).name == 'UTC'
	assert t.year == 2024
	assert t.month == 1
	assert t.day == 1
	assert t.hour == 0
}

fn test_load_location_gmt_preserves_zone_name() {
	for name in ['GMT', 'Etc/GMT'] {
		loc := time.load_location(name)!
		assert loc.name == name
		assert (loc.zone_at(1_704_067_200)!).name == 'GMT'
		assert loc.unix_to_local(1_704_067_200)!.strftime('%Z') == 'GMT'
	}
}

fn test_load_location_from_embedded_zoneinfo_zip() {
	loc := time.load_location('Asia/Shanghai')!
	assert loc.offset_at(1_704_067_200)! == 28_800
	t := loc.unix_to_local(1_704_067_200)!
	assert t.unix() == 1_704_067_200
	t_loc := t.location() or { panic('missing location') }
	assert t_loc.name == 'Asia/Shanghai'
	assert (t.zone()!).offset == 28_800
	assert t.year == 2024
	assert t.month == 1
	assert t.day == 1
	assert t.hour == 8
	assert t.minute == 0
	assert t.second == 0
}

fn test_load_location_from_zoneinfo_env_zip() {
	zoneinfo_zip := os.join_path(@VEXEROOT, 'vlib', 'time', 'tzdata', 'zoneinfo.zip')
	os.setenv('ZONEINFO', zoneinfo_zip, true)
	loc := time.load_location('Pacific/Niue')!
	t := loc.unix_to_local(1_704_067_200)!
	assert t.year == 2023
	assert t.month == 12
	assert t.day == 31
	assert t.hour == 13
	assert t.unix() == 1_704_067_200
}

fn test_bundled_zoneinfo_has_future_posix_rules() {
	zoneinfo_zip := os.join_path(@VEXEROOT, 'vlib', 'time', 'tzdata', 'zoneinfo.zip')
	os.setenv('ZONEINFO', zoneinfo_zip, true)
	loc := time.load_location('America/Los_Angeles')!
	winter := loc.zone_at(1_893_456_000)! // 2030-01-01 00:00 UTC
	summer := loc.zone_at(1_900_000_000)! // 2030-03-17 17:46:40 UTC
	assert winter.name == 'PST'
	assert winter.offset == -28_800
	assert winter.is_dst == false
	assert summer.name == 'PDT'
	assert summer.offset == -25_200
	assert summer.is_dst == true
}

fn test_bundled_zoneinfo_has_2026_canada_rules() {
	// tz 2026b-2026e: British Columbia, Alberta, the Northwest Territories and Manitoba
	// stay on their daylight offset after 2026-11-01.
	zoneinfo_zip := os.join_path(@VEXEROOT, 'vlib', 'time', 'tzdata', 'zoneinfo.zip')
	os.setenv('ZONEINFO', zoneinfo_zip, true)
	december := i64(1_797_336_000) // 2026-12-15 12:00 UTC
	for name, offset in {
		'America/Vancouver': -25_200
		'America/Edmonton':  -21_600
		'America/Inuvik':    -21_600
		'America/Winnipeg':  -18_000
	} {
		loc := time.load_location(name)!
		assert loc.offset_at(december)! == offset, name
	}
}

fn test_bundled_zoneinfo_preserves_pre_1970_history() {
	zoneinfo_zip := os.join_path(@VEXEROOT, 'vlib', 'time', 'tzdata', 'zoneinfo.zip')
	os.setenv('ZONEINFO', zoneinfo_zip, true)
	loc := time.load_location('Africa/Accra')!
	zone := loc.zone_at(-931_046_400)! // 1940-07-01 00:00 UTC
	assert zone.offset == 20 * 60
}

fn test_load_location_with_dst_transition() {
	loc := time.load_location('America/New_York')!
	before := loc.unix_to_local(1_710_053_940)!
	after := loc.unix_to_local(1_710_054_000)!
	assert loc.offset_at(1_705_320_000)! == -18_000
	assert loc.offset_at(1_721_044_800)! == -14_400
	before_zone := before.zone()!
	assert before_zone.name == 'EST'
	assert before_zone.is_dst == false
	assert before.year == 2024
	assert before.month == 3
	assert before.day == 10
	assert before.hour == 1
	assert before.minute == 59
	assert after.year == 2024
	assert after.month == 3
	assert after.day == 10
	assert after.hour == 3
	assert after.minute == 0
	after_zone := after.zone()!
	assert after_zone.name == 'EDT'
	assert after_zone.is_dst == true
}

fn test_load_location_local() {
	loc := time.load_location('Local')!
	t := time.utc().in(loc)!
	t_loc := t.location() or { panic('missing location') }
	assert t_loc.name == 'Local' || t_loc.name.len > 0
	assert t.zone()!.name.len > 0
}

fn test_time_in_keeps_nanosecond() {
	loc := shanghai_location()
	utc_time := time.unix_nanosecond(1_704_067_200, 123_456_789)
	local := utc_time.in(loc)!
	assert local.unix() == 1_704_067_200
	local_loc := local.location() or { panic('missing location') }
	assert local_loc.name == 'Asia/Shanghai'
	assert local.year == 2024
	assert local.month == 1
	assert local.day == 1
	assert local.hour == 8
	assert local.nanosecond == 123_456_789
}

fn test_location_time_utc_formats_use_instant() {
	loc := shanghai_location()
	local := time.unix_nanosecond(1_704_067_200, 123_456_789).in(loc)!
	assert local.year == 2024
	assert local.hour == 8
	assert local.format_rfc3339() == '2024-01-01T00:00:00.123Z'
	assert local.format_rfc3339_micro() == '2024-01-01T00:00:00.123456Z'
	assert local.format_rfc3339_nano() == '2024-01-01T00:00:00.123456789Z'
	assert local.http_header_string() == 'Mon, 01 Jan 2024 00:00:00 GMT'
}

fn test_location_time_strftime_uses_wall_clock() {
	loc := shanghai_location()
	local := time.unix(1_704_067_200).in(loc)!
	assert local.strftime('%Y-%m-%d %H:%M:%S') == '2024-01-01 08:00:00'
}

fn test_location_time_strftime_uses_location_zone_directives() {
	loc := time.load_location('America/New_York')!
	local := time.unix(1_710_054_000).in(loc)!
	assert local.strftime('%Y-%m-%d %H:%M:%S %Z %z') == '2024-03-10 03:00:00 EDT -0400'
	assert local.strftime('%s') == '1710054000'
	assert local.strftime('%%Z %Z') == '%Z EDT'
	assert local.strftime('%12s|%10Z|%10z|%EZ|%Oz') == '  1710054000|       EDT|     -0400|EDT|-0400'
	assert local.strftime('%-12s|%-10Z') == '  1710054000|       EDT'
}

fn test_location_time_strftime_alternate_zone_case() {
	loc := time.load_location('Pacific/Guam')!
	local := loc.unix_to_local(1_704_067_200)!
	assert local.strftime('%Z') == 'ChST'
	assert local.strftime('%#Z') == 'chst'
	assert local.strftime('%^Z') == 'CHST'
}

fn test_location_time_week_of_year_across_fall_back() {
	loc := time.load_location('America/New_York')!
	local := loc.unix_to_local(1_636_344_000)! // 2021-11-07 23:00 EST
	assert local.week_of_year() == 44
}

fn test_location_time_custom_format_uses_location_offset() {
	shanghai := shanghai_location()
	shanghai_time := time.unix(1_704_067_200).in(shanghai)!
	assert shanghai_time.custom_format('YYYY-MM-DD HH:mm Z ZZ ZZZ') == '2024-01-01 08:00 +8 +0800 +08:00'

	kathmandu := time.load_location('Asia/Kathmandu')!
	kathmandu_time := time.unix(1_704_067_200).in(kathmandu)!
	assert kathmandu_time.custom_format('YYYY-MM-DD HH:mm Z ZZ ZZZ') == '2024-01-01 05:45 +5 +0545 +05:45'

	new_york := time.load_location('America/New_York')!
	new_york_time := time.unix(1_710_054_000).in(new_york)!
	assert new_york_time.custom_format('YYYY-MM-DD HH:mm Z ZZ ZZZ') == '2024-03-10 03:00 -4 -0400 -04:00'
}

fn test_location_time_is_not_utc() {
	loc := shanghai_location()
	local := time.unix(1_704_067_200).in(loc)!
	assert local.is_utc() == false
	assert time.unix(1_704_067_200).is_utc() == true
}

fn test_location_time_add_keeps_instant_and_location() {
	loc := shanghai_location()
	local := time.unix_nanosecond(1_704_067_200, 123_456_789).in(loc)!
	added := local.add(1 * time.second)
	added_loc := added.location() or { panic('missing location') }
	assert added_loc.name == 'Asia/Shanghai'
	assert added.unix() == 1_704_067_201
	assert added.year == 2024
	assert added.month == 1
	assert added.day == 1
	assert added.hour == 8
	assert added.minute == 0
	assert added.second == 1
	assert added.nanosecond == 123_456_789
}

fn test_location_time_add_seconds_keeps_unix_epoch() {
	loc := shanghai_location()
	local := time.unix(0).in(loc)!
	added := local.add_seconds(1)
	added_loc := added.location() or { panic('missing location') }
	assert added_loc.name == 'Asia/Shanghai'
	assert added.unix() == 1
	assert added.year == 1970
	assert added.month == 1
	assert added.day == 1
	assert added.hour == 8
	assert added.minute == 0
	assert added.second == 1
}

fn test_location_time_equals_same_location_and_instant() {
	loc := shanghai_location()
	utc_time := time.unix_nanosecond(1_704_067_200, 123_456_789)
	zoned := utc_time.in(loc)!
	zoned_again := utc_time.in(loc)!
	assert zoned == zoned_again
	assert utc_time != zoned
}

fn test_location_time_equality_is_transitive() {
	loc := shanghai_location()
	utc_time := time.unix_nanosecond(1_704_067_200, 123_456_789)
	local := utc_time.utc_to_local()
	zoned := utc_time.in(loc)!
	assert utc_time != local
	assert local != zoned
	assert utc_time != zoned
}

fn test_zero_time_has_no_location_and_compares_equal() {
	zero := time.Time{}
	assert zero.location() == none
	assert zero.is_zero()
	assert zero == time.Time{}
}

fn test_invalid_location_name() {
	if _ := time.load_location('../UTC') {
		assert false
	} else {
		assert err.msg().contains('invalid time zone location')
	}
	if _ := time.load_location('/UTC') {
		assert false
	} else {
		assert err.msg().contains('invalid time zone location')
	}
	if _ := time.load_location('') {
		assert false
	} else {
		assert err.msg().contains('invalid time zone location')
	}
}

fn test_load_location_southern_hemisphere_dst() {
	loc := time.load_location('America/Santiago')!
	// Southern-hemisphere DST: offset is larger (less negative) in summer.
	summer := loc.zone_at(1_709_251_200)! // 2024-02-29 21:00 UTC
	winter := loc.zone_at(1_719_792_000)! // 2024-06-30 20:00 UTC
	assert summer.is_dst == true
	assert summer.offset == -10_800
	assert winter.is_dst == false
	assert winter.offset == -14_400
	summer_local := loc.unix_to_local(1_709_251_200)!
	assert summer_local.year == 2024
	assert summer_local.month == 2
	assert summer_local.day == 29
	assert summer_local.hour == 21
}

fn test_load_location_posix_future_dst() {
	// Beyond the last packed transition, rules come from the POSIX TZ tail.
	loc := time.load_location('Europe/London')!
	winter := loc.zone_at(2_524_608_000)! // 2050-01-01 00:00 UTC
	summer := loc.zone_at(2_540_246_400)! // 2050-07-01 00:00 UTC
	assert winter.offset == 0
	assert winter.is_dst == false
	assert winter.name == 'GMT'
	assert summer.offset == 3_600
	assert summer.is_dst == true
	assert summer.name == 'BST'
	summer_local := loc.unix_to_local(2_540_246_400)!
	assert summer_local.year == 2050
	assert summer_local.month == 7
	assert summer_local.day == 1
	assert summer_local.hour == 1
}

fn test_load_location_posix_fixed_future_rule() {
	// IANA 2026c and later model Morocco as fixed at +00 from 2026-09-20.
	loc := time.load_location('Africa/Casablanca')!
	start_of_year := loc.zone_at(2_524_608_000)! // 2050-01-01 00:00 UTC
	end_of_year := loc.zone_at(2_556_057_600)! // 2050-12-31 00:00 UTC
	assert start_of_year.name == '+00'
	assert start_of_year.offset == 0
	assert start_of_year.is_dst == false
	assert end_of_year.name == '+00'
	assert end_of_year.offset == 0
	assert end_of_year.is_dst == false
	local_new_year := loc.zone_at(2_556_138_600)! // 2050-12-31 22:30 UTC
	assert local_new_year.name == '+00'
	assert local_new_year.offset == 0
	assert local_new_year.is_dst == false
}

fn test_fixed_offset_etc_gmt() {
	// Note: Etc/GMT+N uses POSIX sign (opposite of civil intuition).
	loc := time.load_location('Etc/GMT+5')!
	assert loc.offset_at(1_704_067_200)! == -18_000
	t := loc.unix_to_local(1_704_067_200)!
	assert t.year == 2023
	assert t.month == 12
	assert t.day == 31
	assert t.hour == 19
}

fn test_location_time_is_not_is_local() {
	loc := shanghai_location()
	local := time.unix(1_704_067_200).in(loc)!
	assert local.is_local == false
	assert local.location() != none
	// Zoned and plain UTC values remain distinct representations.
	assert local != time.unix(1_704_067_200)
}

fn test_location_time_local_uses_stored_instant() {
	$if windows {
		loc := time.load_location('Asia/Shanghai')!
		utc_time := time.unix_nanosecond(1_704_067_200, 123_000_000)
		zoned := utc_time.in(loc)!
		zoned_local := zoned.local()
		assert zoned_local.is_local
		assert zoned_local == utc_time.local()
	}
}

fn test_unknown_location_name() {
	if _ := time.load_location('Not/ARealZone') {
		assert false
	} else {
		assert err.msg().contains('unknown time zone location')
	}
}

fn test_load_location_local_ignores_tz_local() {
	old_tz := os.getenv_opt('TZ')
	os.setenv('TZ', 'Local', true)
	defer {
		if old := old_tz {
			os.setenv('TZ', old, true)
		} else {
			os.unsetenv('TZ')
		}
	}
	loc := time.load_location('Local')!
	assert loc.name.len > 0
}

fn test_load_location_local_empty_tz_is_utc() {
	$if !windows {
		// Windows removes TZ when it is set to an empty value.
		old_tz := os.getenv_opt('TZ')
		os.setenv('TZ', '', true)
		defer {
			if old := old_tz {
				os.setenv('TZ', old, true)
			} else {
				os.unsetenv('TZ')
			}
		}
		loc := time.load_location('Local')!
		zone := loc.zone_at(1_704_067_200)!
		assert loc.name == 'UTC'
		assert zone.name == 'UTC'
		assert zone.offset == 0
	}
}

fn test_load_location_local_empty_tz_uses_system_zone_on_windows() {
	$if windows {
		old_tz := os.getenv_opt('TZ')
		defer {
			if old := old_tz {
				os.setenv('TZ', old, true)
			} else {
				os.unsetenv('TZ')
			}
		}
		os.unsetenv('TZ')
		system_loc := time.load_location('Local')!
		os.setenv('TZ', 'UTC0', true)
		utc_loc := time.load_location('Local')!
		assert (utc_loc.zone_at(1_704_067_200)!).offset == 0
		os.setenv('TZ', '', true)
		assert os.getenv_opt('TZ') == none
		loc := time.load_location('Local')!
		assert loc.name == system_loc.name
		for timestamp in [i64(1_704_067_200), i64(1_719_792_000)] {
			zone := loc.zone_at(timestamp)!
			system_zone := system_loc.zone_at(timestamp)!
			assert zone.name == system_zone.name
			assert zone.offset == system_zone.offset
			assert zone.is_dst == system_zone.is_dst
		}
	}
}

fn test_load_location_local_posix_tz() {
	old_tz := os.getenv_opt('TZ')
	os.setenv('TZ', 'EST5EDT,M3.2.0,M11.1.0', true)
	defer {
		if old := old_tz {
			os.setenv('TZ', old, true)
		} else {
			os.unsetenv('TZ')
		}
	}
	loc := time.load_location('Local')!
	winter := loc.zone_at(1_704_067_200)! // 2024-01-01 00:00 UTC
	summer := loc.zone_at(1_719_792_000)! // 2024-06-30 20:00 UTC
	assert winter.name == 'EST'
	assert winter.offset == -18_000
	assert winter.is_dst == false
	assert summer.name == 'EDT'
	assert summer.offset == -14_400
	assert summer.is_dst == true
}

fn test_load_location_local_colon_prefixed_posix_tz() {
	$if !windows {
		old_tz := os.getenv_opt('TZ')
		os.setenv('TZ', ':EST5EDT,M3.2.0,M11.1.0', true)
		defer {
			if old := old_tz {
				os.setenv('TZ', old, true)
			} else {
				os.unsetenv('TZ')
			}
		}
		loc := time.load_location('Local')!
		winter := loc.zone_at(1_704_067_200)! // 2024-01-01 00:00 UTC
		summer := loc.zone_at(1_719_792_000)! // 2024-06-30 20:00 UTC
		assert winter.name == 'EST'
		assert winter.offset == -18_000
		assert summer.name == 'EDT'
		assert summer.offset == -14_400
	}
}

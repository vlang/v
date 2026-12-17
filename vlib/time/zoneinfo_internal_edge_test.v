module time

fn test_parse_posix_offset_signs() {
	west, west_end := parse_posix_offset('5', 0)!
	assert west == -5 * seconds_per_hour
	assert west_end == 1
	east, east_end := parse_posix_offset('-2:30', 0)!
	assert east == 2 * seconds_per_hour + 30 * seconds_per_minute
	assert east_end == 5
	explicit_west, plus_end := parse_posix_offset('+1:15', 0)!
	assert explicit_west == -(seconds_per_hour + 15 * seconds_per_minute)
	assert plus_end == 5
}

fn test_parse_posix_time_signs_and_bases() {
	wall, wall_basis := parse_posix_time('2:30')!
	assert wall == 2 * seconds_per_hour + 30 * seconds_per_minute
	assert wall_basis == .wall
	positive, _ := parse_posix_time('+2')!
	assert positive == 2 * seconds_per_hour
	negative, _ := parse_posix_time('-1:30:15')!
	assert negative == -(seconds_per_hour + 30 * seconds_per_minute + 15)
	utc, utc_basis := parse_posix_time('1u')!
	assert utc == seconds_per_hour
	assert utc_basis == .utc
	parse_posix_time('2x') or {
		assert err.msg().contains('unsupported POSIX time')
		return
	}
	assert false, 'an unknown basis must be rejected'
}

fn test_parse_posix_tail_requires_a_newline_and_a_rule() {
	no_tail, has_no_tail := parse_posix_tail('EST5'.bytes(), 0)
	assert !has_no_tail
	assert no_tail.std_name == ''
	empty_tail, has_empty_tail := parse_posix_tail('\n'.bytes(), 0)
	assert !has_empty_tail
	assert empty_tail.std_name == ''
	bad_tail, has_bad_tail := parse_posix_tail('\nnot a zone\n'.bytes(), 0)
	assert !has_bad_tail
	assert bad_tail.std_name == ''
	rule, has_rule := parse_posix_tail('\nEST5\n'.bytes(), 0)
	assert has_rule
	assert rule.std_name == 'EST'
	assert rule.std_offset == -5 * seconds_per_hour
	assert !rule.has_dst
}

fn test_tzif_abbreviation_bounds() {
	assert tzif_abbreviation([]u8{}, 0) == ''
	assert tzif_abbreviation('UTC'.bytes(), -1) == ''
	assert tzif_abbreviation('UTC'.bytes(), 3) == ''
	assert tzif_abbreviation('UTC\0XYZ'.bytes(), 0) == 'UTC'
	assert tzif_abbreviation('UTC\0XYZ'.bytes(), 4) == 'XYZ'
}

fn test_zip_integer_readers_reject_out_of_range_offsets() {
	data := [u8(0x34), 0x12, 0x78, 0x56]
	assert read_zip_u16(data, 0) == 0x1234
	assert read_zip_u16(data, 3) == 0
	assert read_zip_u32(data, 0) == u32(0x56781234)
	assert read_zip_u32(data, 1) == 0
}

fn test_first_standard_zone_index() {
	all_dst := &Location{
		zones: [Zone{
			name:   'DST'
			is_dst: true
		}]
	}
	assert all_dst.first_standard_zone_index() == 0
	mixed := &Location{
		zones: [Zone{
			name:   'DST'
			is_dst: true
		}, Zone{
			name: 'STD'
		}]
	}
	assert mixed.first_standard_zone_index() == 1
}

fn invalid_tzif_loader(_ string) ![]u8 {
	return [u8(1), 2, 3]
}

fn working_tzif_loader(name string) ![]u8 {
	return load_zoneinfo_from_source(zoneinfo_vroot_zip, name)
}

fn test_loader_with_invalid_data_falls_through_to_the_next_loader() {
	loc := load_zoneinfo_location_from_sources('Europe/London', [], [
		invalid_tzif_loader,
		working_tzif_loader,
	])!
	assert loc.name == 'Europe/London'
	assert loc.offset_at(1_704_067_200)! == 0
}

fn test_loader_errors_are_reported_when_every_loader_fails() {
	if _ := load_zoneinfo_location_from_sources('Europe/London', [], [invalid_tzif_loader]) {
		assert false, 'invalid TZif data must not produce a location'
	} else {
		assert err.msg().contains('TZif')
	}
}

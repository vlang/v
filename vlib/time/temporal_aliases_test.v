module time

fn test_temporal_aliases() {
	d := parse_date('2024-03-20[u-ca=persian]')!
	assert d.calendar == .persian
	assert (d.fields()!).year == 1403
	g := to_calendar_date(d, .gregory)
	assert (g.fields()!).year == 2024
	assert parse_time('12:34:56')!.to_string() == '12:34:56'
	assert parse_date_time('2024-03-20T12:00')!.time.hour() == 12
	assert parse_absolute('2024-03-20T12:00:00Z')!.unix() == 1_710_936_000
	t := unix(1_710_936_000)
	assert from_date(t, .persian)!.calendar == .persian
}

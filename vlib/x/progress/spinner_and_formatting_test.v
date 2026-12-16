module progress

import term
import time

fn ms(n int) time.Duration {
	return n * time.millisecond
}

fn test_spinner_frame_follows_time() {
	mut s := Spinner.new(SpinnerOptions{
		frames:   ['a', 'b', 'c']
		interval: ms(100)
	})
	assert s.render(ms(0), false, 80) == 'a'
	assert s.render(ms(99), false, 80) == 'a'
	assert s.render(ms(100), false, 80) == 'b'
	assert s.render(ms(250), false, 80) == 'c'
	assert s.render(ms(300), false, 80) == 'a' // wraps
	assert s.render(ms(100 * 3 * 1_000_000 + 100), false, 80) == 'b' // long runs stay consistent
}

fn test_spinner_bad_options_fall_back() {
	// no frames -> the default set; zero interval -> 80ms (and no divide by zero)
	mut s := Spinner.new(SpinnerOptions{
		frames:   []string{}
		interval: 0
	})
	defaults := spinner_dots()
	assert s.render(ms(0), false, 80) == defaults[0]
	assert s.render(ms(80), false, 80) == defaults[1]
}

fn test_spinner_layout_text_and_time() {
	mut s := Spinner.new(SpinnerOptions{
		frames:       ['-']
		text:         'work '
		show_elapsed: true
	})
	// frame, text (trailing space trimmed), elapsed: one space between parts
	assert s.render(5 * time.second, false, 80) == '- work 00:05'
	s.set_text('other')
	assert s.render(65 * time.second, false, 80) == '- other 01:05'
}

fn test_spinner_has_no_bar_columns() {
	mut s := Spinner.new(SpinnerOptions{
		frames: ['-']
		text:   'x'
	})
	line := s.render(5 * time.second, false, 80)
	assert line == '- x' // no percent, no rate, no ETA
	assert !line.contains('%')
}

// column of the text, measured in terminal columns (not bytes: the done mark
// is multi-byte)
fn text_column(line string) int {
	i := line.index('x') or { return -1 }
	return term.printable_len(line[..i])
}

fn test_spinner_text_does_not_jitter_when_frames_differ_in_width() {
	mut s := Spinner.new(SpinnerOptions{
		frames:   ['.', '..', '...']
		interval: ms(10)
		text:     'x'
	})
	a := text_column(s.render(ms(0), false, 80))
	b := text_column(s.render(ms(10), false, 80))
	c := text_column(s.render(ms(20), false, 80))
	assert a >= 0
	assert a == b
	assert b == c
	// the done marker is padded the same way
	assert text_column(s.render(ms(30), true, 80)) == a
}

fn test_spinner_done_shows_done_frame() {
	mut s := Spinner.new(SpinnerOptions{
		frames: ['a', 'b']
		text:   'x'
	})
	assert s.render(ms(500), true, 80) == '✓ x'
	mut custom := Spinner.new(SpinnerOptions{
		frames:     ['a', 'b']
		text:       'x'
		done_frame: 'OK'
	})
	assert custom.render(ms(500), true, 80).starts_with('OK')
}

fn test_spinner_with_no_text_has_no_trailing_space() {
	mut s := Spinner.new(SpinnerOptions{
		frames:   ['.', '..', '...']
		interval: ms(10)
	})
	assert s.render(ms(0), false, 80) == '.'
	assert s.render(ms(20), false, 80) == '...'
}

fn test_spinner_shortens_text_but_keeps_frame_and_time() {
	mut s := Spinner.new(SpinnerOptions{
		frames:       ['-']
		text:         'a very long label that cannot possibly fit in twenty columns'
		show_elapsed: true
	})
	line := s.render(7 * time.second, false, 20)
	assert term.printable_len(line) <= 19
	assert line.starts_with('- a very')
	assert line.contains('…')
	assert line.ends_with(' 00:07')
}

fn test_spinner_never_reaches_last_column() {
	for set in [spinner_dots(), spinner_set(54), spinner_set(52), spinner_moon()] {
		mut s := Spinner.new(SpinnerOptions{
			frames:       set
			text:         'some fairly long text here '
			show_elapsed: true
		})
		for width in [2, 3, 5, 8, 12, 20, 40, 80] {
			for t in [0, 90, 180, 1000] {
				line := s.render(ms(t), false, width)
				assert term.printable_len(line) <= width - 1
			}
		}
	}
}

fn test_spinner_normalises_trailing_spaces_in_frames() {
	// emoji sets ship with a trailing space; it must not double up with the separator
	mut s := Spinner.new(SpinnerOptions{
		frames: ['A ', 'B ']
		text:   'x'
	})
	assert s.render(ms(0), false, 80) == 'A x'
	mut moon := Spinner.new(SpinnerOptions{
		frames: spinner_moon()
		text:   'x'
	})
	line := moon.render(ms(0), false, 80)
	assert line.ends_with(' x')
	assert !line.contains('  ')
	// a frame that is only spaces still animates (blank), at the same width
	mut dots := Spinner.new(SpinnerOptions{
		frames: spinner_ellipsis()
		text:   'x'
	})
	for i in 0 .. 6 {
		assert text_column(dots.render(ms(80 * i), false, 80)) == 4
	}
}

fn test_frame_sets_are_sane() {
	assert spinner_table.len == 76
	assert spinner_set_count() == spinner_table.len
	for i, set in spinner_table {
		assert set.len > 0, 'set ${i} is empty'
		for f in set {
			assert f.len > 0, 'set ${i} has an empty frame'
		}
	}
	assert spinner_dots() == spinner_table[14]
	assert spinner_line() == ['|', '/', '-', '\\']
	// every named preset is a real set
	for set in [spinner_dots(), spinner_braille(), spinner_line(), spinner_arrows(), spinner_circle(),
		spinner_quarters(), spinner_grow(), spinner_bounce(), spinner_pulse(), spinner_ellipsis(),
		spinner_earth(), spinner_moon()] {
		assert set.len > 1
	}
}

fn test_spinner_set_returns_independent_copies() {
	mut a := spinner_set(9)
	a[0] = 'CHANGED'
	assert spinner_set(9)[0] == '|' // the table is untouched
	assert spinner_line()[0] == '|'
	assert spinner_set(0) == spinner_arrows()
}

fn test_fmt_rate() {
	u := RateUnit{}
	assert fmt_rate(0.0, u) == '  0.0it/s'
	assert fmt_rate(-3.0, u) == '  0.0it/s'
	assert fmt_rate(0.5, u) == '  0.5it/s' // regression: used to print 499.9it/s
	assert fmt_rate(5.0, u) == '  5.0it/s'
	assert fmt_rate(1500.0, u) == '  1.5kit/s'
	assert fmt_rate(2.0e10, u) == ' 20.0Git/s'
	// rounding must not produce "1000.0" with the wrong prefix
	assert fmt_rate(999.96, u) == '  1.0kit/s'
	// beyond the last prefix: clamp, don't index out of range
	assert fmt_rate(1.0e40, u).contains('Qit/s')
	assert fmt_rate(2.0, RateUnit{
		period:        time.minute
		period_string: 'min'
		unit:          'B'
	}) == '120.0B/min'
}

fn test_fmt_time() {
	assert fmt_time(75 * time.second, .mmss) == '01:15'
	assert fmt_time(100 * time.minute, .mmss) == '100:00'
	assert fmt_time(3725 * time.second, .hhmmss) == '01:02:05'
	assert fmt_time(3725 * time.second, .hhmm) == '01:02'
	assert fmt_time(3725 * time.second, .s) == '3725s'
	assert fmt_time(1500 * time.millisecond, .sf) == '1.50s'
	assert fmt_time(-5 * time.second, .mmss) == '00:00'
	assert fmt_time(75 * time.second + 250 * time.millisecond, .mmssf) == '01:15.25'
	assert fmt_time(3725 * time.second + 120 * time.millisecond, .hhmmssf) == '01:02:05.12'
	assert fmt_time(0, .mmssf) == '00:00.00'
	assert fmt_time_unknown(.mmss) == '--:--'
	assert fmt_time_unknown(.hhmmss) == '--:--:--'
}

fn test_si_and_iec_prefix_lists() {
	si := UnitPrefixList.si()
	assert si.base == 1000.0
	assert si.sizes[..4] == ['', 'k', 'M', 'G']
	assert UnitPrefixList{}.sizes == si.sizes // the zero value is SI
	iec := UnitPrefixList.iec()
	assert iec.base == 1024.0
	assert iec.sizes == ['', 'Ki', 'Mi', 'Gi', 'Ti', 'Pi', 'Ei', 'Zi', 'Yi']
}

fn test_unit_presets() {
	items := RateUnit.items()
	bytes := RateUnit.bytes()
	iec := RateUnit.bytes_iec()
	assert items == RateUnit{}
	assert items.unit == 'it'
	assert bytes.unit == 'B'
	assert bytes.prefixes.base == 1000.0
	assert iec.unit == 'B'
	assert iec.prefixes.base == 1024.0
}

fn test_fmt_rate_bytes_si() {
	u := RateUnit.bytes()
	assert fmt_rate(0.0, u) == '  0.0B/s'
	assert fmt_rate(512.0, u) == '512.0B/s'
	assert fmt_rate(1500.0, u) == '  1.5kB/s'
	assert fmt_rate(2_500_000.0, u) == '  2.5MB/s'
	assert fmt_rate(3.2e9, u) == '  3.2GB/s'
}

fn test_fmt_rate_bytes_iec() {
	u := RateUnit.bytes_iec()
	assert fmt_rate(0.0, u) == '  0.0B/s'
	assert fmt_rate(512.0, u) == '512.0B/s'
	assert fmt_rate(1024.0, u) == '  1.0KiB/s'
	assert fmt_rate(1536.0, u) == '  1.5KiB/s'
	assert fmt_rate(3.5 * 1024 * 1024, u) == '  3.5MiB/s'
	assert fmt_rate(2.0 * 1024 * 1024 * 1024, u) == '  2.0GiB/s'
	// below one: no prefix, and the scaling must agree with that
	assert fmt_rate(0.5, u) == '  0.5B/s'
	// rounding must not show "1024.0B/s": it carries into the next prefix
	assert fmt_rate(1023.96, u) == '  1.0KiB/s'
	assert fmt_rate(1023.9, u) == '1023.9B/s'
	// the last IEC prefix is Yi; larger rates stay there instead of indexing past it
	assert fmt_rate(1.0e40, u).contains('YiB/s')
}

fn test_a_custom_period_and_unit_still_work_with_prefixes() {
	u := RateUnit{
		unit:          'B'
		period:        time.minute
		period_string: 'min'
		prefixes:      UnitPrefixList.iec()
	}
	// 100 bytes per second is 6000 per minute: 5.9 KiB/min
	assert fmt_rate(100.0, u) == '  5.9KiB/min'
}

fn test_estimator_needs_two_samples() {
	mut e := RateEstimator{}
	assert e.rate() < 0.0
	e.update(0, 0)
	assert e.rate() < 0.0
	e.update(10, 100_000_000) // 100ms later, +10 items
	assert e.rate() > 99.0 && e.rate() < 101.0
}

fn test_estimator_follows_speed_changes() {
	mut e := RateEstimator{}
	mut ns := i64(0)
	mut v := i64(0)
	e.update(v, ns)
	for _ in 0 .. 20 { // 2s at 100/s
		ns += 100_000_000
		v += 10
		e.update(v, ns)
	}
	assert e.rate() > 99.0 && e.rate() < 101.0
	for _ in 0 .. 10 { // 1s at 200/s: partly adapted, not yet there
		ns += 100_000_000
		v += 20
		e.update(v, ns)
	}
	assert e.rate() > 110.0 && e.rate() < 199.0
	for _ in 0 .. 100 { // 10s more: converged
		ns += 100_000_000
		v += 20
		e.update(v, ns)
	}
	assert e.rate() > 199.0 && e.rate() < 201.0
}

fn test_estimator_ignores_too_close_samples_and_backwards_values() {
	mut e := RateEstimator{}
	e.update(0, 0)
	e.update(5, 10_000_000) // 10ms < min_dt: ignored
	assert e.rate() < 0.0
	e.update(10, 100_000_000)
	e.update(2, 200_000_000) // value went backwards: counts as 0/s, never negative
	assert e.rate() >= 0.0
}

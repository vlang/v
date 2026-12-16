module progress

import os
import strings
import sync.stdatomic
import term
import time

fn test_bar_counting() {
	mut b := Bar.new(10)
	assert b.value() == 0
	assert !b.is_done()
	b.inc()
	b.add(4)
	b.add(0) // ignored
	b.add(-3) // ignored
	assert b.value() == 5
	assert !b.is_done()
	b.add(100) // overshoot is clamped, not an error
	assert b.value() == 10
	assert b.is_done()
}

fn test_bar_large_increments_saturate_without_overflow() {
	mut b := Bar.new(10)
	b.inc()
	b.add(max_i64)
	assert b.value() == 10
	assert b.is_done()
	b.add(max_i64)
	b.inc()
	assert b.value() == 10
	assert b.is_done()

	mut huge := Bar.new(max_i64)
	huge.add(max_i64 - 1)
	assert huge.value() == max_i64 - 1
	assert !huge.is_done()
	huge.add(2)
	assert huge.value() == max_i64
	assert huge.is_done()
}

fn test_bar_set_and_finish() {
	mut b := Bar.new(100)
	b.set(40)
	assert b.value() == 40
	b.set(-5)
	assert b.value() == 0
	b.set(500)
	assert b.value() == 100
	assert b.is_done()

	mut c := Bar.new(100)
	c.add(10)
	c.finish() // done early, e.g. after an error
	assert c.is_done()
	assert c.value() == 10
}

fn test_empty_bar_is_already_done() {
	mut b := Bar.new(0) // e.g. "copy 0 files": must not panic or divide by zero
	assert b.is_done()
	snap := b.snapshot()
	assert snap.fraction() == 1.0
}

fn test_elapsed_freezes_on_completion() {
	mut b := Bar.new(2)
	b.add(2)
	e1 := b.elapsed()
	// A live clock would have advanced by the next tick.
	tick := time.sys_mono_now()
	for time.sys_mono_now() == tick {
		time.sleep(100 * time.microsecond)
	}
	assert b.elapsed() == e1
}

fn count_worker(mut b Bar, n int) {
	for _ in 0 .. n {
		b.inc()
	}
}

fn test_concurrent_adds_lose_nothing() {
	mut b := Bar.new(8 * 100_000)
	mut ts := []thread{cap: 8}
	for _ in 0 .. 8 {
		ts << spawn count_worker(mut b, 100_000)
	}
	ts.wait()
	assert b.value() == 800_000
	assert b.is_done()
}

fn test_render_exact_line() {
	mut b := Bar.new(100, BarOptions{
		text:         'x '
		length:       20
		show_rate:    true
		show_elapsed: true
	})
	snap := Snapshot{
		value:   50
		max:     100
		elapsed: 10 * time.second
		rate:    5.0
	}
	assert b.render(snap, 200) == 'x  50.00% [==========>         ]   5.0it/s 00:10 00:10'
}

fn test_render_unknown_rate_shows_placeholders() {
	mut b := Bar.new(100, BarOptions{
		length:    10
		show_rate: true
	})
	line := b.render(Snapshot{ value: 3, max: 100, rate: -1.0 }, 200)
	assert line.contains('--.-it/s')
	assert line.ends_with('--:--')
	// zero speed is "known", but an ETA from it would be nonsense
	line2 := b.render(Snapshot{ value: 3, max: 100, rate: 0.0 }, 200)
	assert line2.contains('  0.0it/s')
	assert line2.ends_with('--:--')
}

fn test_render_done_line() {
	mut b := Bar.new(100, BarOptions{ length: 10 })
	line := b.render(Snapshot{ value: 100, max: 100, rate: 50.0, done: true }, 200)
	assert line == '100.00% [==========] 00:00'
}

fn test_render_never_reaches_last_column() {
	for style in [Style(ClassicStyle{}), Style(BlockStyle{})] {
		for len in [0, 10, 30, 200] {
			mut b := Bar.new(100, BarOptions{
				text:         'downloading '
				length:       len
				style:        style
				show_rate:    true
				show_elapsed: true
			})
			for width in [12, 20, 30, 40, 60, 80, 120] {
				line := b.render(Snapshot{
					value:   37
					max:     100
					elapsed: 83 * time.second
					rate:    1234.5
				}, width)
				assert term.printable_len(line) <= width - 1
			}
		}
	}
}

fn test_render_length_zero_fills_terminal() {
	mut b := Bar.new(100, BarOptions{ length: 0 })
	line := b.render(Snapshot{ value: 10, max: 100, rate: 1.0 }, 80)
	assert term.printable_len(line) == 79
}

fn test_render_shrinks_bar_before_cutting_text() {
	mut b := Bar.new(100, BarOptions{
		text:   'name '
		length: 50
	})
	line := b.render(Snapshot{ value: 50, max: 100, rate: 1.0 }, 50)
	assert line.starts_with('name ')
	assert line.contains(']') // the frame survived: the bar was squeezed, not truncated
	assert term.printable_len(line) <= 49
}

fn test_set_text() {
	mut b := Bar.new(10, BarOptions{ text: 'a ' })
	b.set_text('b ')
	line := b.render(Snapshot{ value: 1, max: 10, rate: 1.0 }, 80)
	assert line.starts_with('b ')
}

fn draw_to_string(s Style, f f64, cells int) string {
	mut sb := strings.new_builder(32)
	s.draw(mut sb, f, cells)
	return sb.str()
}

fn test_classic_style() {
	s := ClassicStyle{}
	assert draw_to_string(s, 0.0, 10) == ' [>         ]'
	assert draw_to_string(s, 0.5, 10) == ' [=====>    ]'
	assert draw_to_string(s, 1.0, 10) == ' [==========]'
	// out-of-range fractions are clamped; zero cells draws only the frame
	assert draw_to_string(s, 7.0, 10) == ' [==========]'
	assert draw_to_string(s, -1.0, 10) == ' [>         ]'
	assert draw_to_string(s, 0.5, 0) == ' []'
}

fn test_block_style() {
	s := BlockStyle{}
	assert draw_to_string(s, 0.0, 10) == '▕          ▏'
	assert draw_to_string(s, 0.5, 10) == '▕█████     ▏'
	assert draw_to_string(s, 0.55, 10) == '▕█████▌    ▏'
	assert draw_to_string(s, 1.0, 10) == '▕██████████▏'
	// every eighth gets its own glyph, and the width never changes
	for i in 0 .. 81 {
		line := draw_to_string(s, f64(i) / 80.0, 10)
		assert line.runes().len == 12
	}
}

fn test_cut_to_counts_columns_not_runes() {
	assert cut_to('abcdef', 3) == 'abc'
	assert cut_to('abc', 10) == 'abc'
	assert cut_to('abc', 0) == ''
	// each emoji is two columns wide: three would be six columns
	assert term.printable_len(cut_to('🌑🌒🌓', 5)) <= 5
	assert term.printable_len(cut_to('🌑🌒🌓', 1)) == 0 // cannot fit even one
}

fn test_cut_to_uses_plain_text_when_styled_text_is_shortened() {
	styled := '\x1b[31mred\x1b[0m'
	assert cut_to(styled, 3) == styled
	assert cut_to(styled, 1) == 'r'
	assert cut_to('\x1b(Babcdef', 3) == 'abc'
	assert cut_to('\x1b]8;;https://example.test\x1b\\abcdef\x1b]8;;\x1b\\', 3) == 'abc'
	assert cut_to('\x1bPignored\x1b\\abcdef', 3) == 'abc'
}

// These tests run real threads, so they never assume how fast anything is.
// Where a test needs the render thread to have drawn something, it waits for
// that to show up in the output (wait_for_output), up to a generous deadline,
// rather than sleeping a guessed amount of time.

fn ms(n int) time.Duration {
	return n * time.millisecond
}

// run_group_to_file runs `body` against a MultiBar that writes to a temporary
// file, and returns what was written. `body` gets the file's path so it can
// wait for output to appear.
fn run_group_to_file(name string, opts MultiBarOptions, body fn (mut mb MultiBar, path string)) !string {
	path := os.join_path(os.vtmp_dir(), 'x_progress_${name}_${os.getpid()}.log')
	mut f := os.create(path)!
	defer {
		os.rm(path) or {}
	}
	mut o := opts
	o.output_fd = f.fd
	mut mb := MultiBar.new(o)
	body(mut mb, path)
	f.close()
	return os.read_file(path)!
}

// wait_for_output blocks until `needle` shows up in the file at `path`.
// The 20 second deadline is only a safety net, so a bug fails the test rather
// than hanging the test run.
fn wait_for_output(path string, needle string) {
	deadline := time.sys_mono_now() + u64(20 * time.second)
	for time.sys_mono_now() < deadline {
		if (os.read_file(path) or { '' }).contains(needle) {
			return
		}
		time.sleep(ms(2))
	}
	assert false, 'timed out waiting for ${needle.bytes()} in the output'
}

// ---------------------------------------------------------------- bars

fn test_multibar_live_output() ! {
	out := run_group_to_file('live', MultiBarOptions{
		force: true
		width: 60
		delay: ms(5)
	}, fn (mut mb MultiBar, path string) {
		mut a := mb.add_bar(20, BarOptions{ text: 'a ', on_end: 'DONE-A' })
		mut b := mb.add_bar(40, BarOptions{ text: 'b ', on_end: 'DONE-B' })
		mut c := mb.add_bar(10, BarOptions{ text: 'c ', leave: true })
		mb.start()
		mb.println('hello from a log line')
		wait_for_output(path, 'c ') // the first frame: all three rows are drawn
		a.inc() // a row changes, so the block must be redrawn in place
		wait_for_output(path, '\x1b[2A')
		a.add(19)
		b.add(40)
		c.add(10)
		mb.wait()
	})!
	// each completion is reported exactly once (the old loop re-printed it forever)
	assert out.count('DONE-A') == 1
	assert out.count('DONE-B') == 1
	assert out.count('hello from a log line') == 1
	// `leave: true` keeps the final state of c
	assert out.contains('c 100.00%')
	// cursor: hidden once, shown once, and shown last
	assert out.count('\x1b[?25l') == 1
	assert out.count('\x1b[?25h') == 1
	assert out.ends_with('\x1b[?25h')
}

fn test_multibar_without_a_terminal_prints_plain_final_lines() ! {
	out := run_group_to_file('plain', MultiBarOptions{
		delay: ms(5)
	}, fn (mut mb MultiBar, _ string) {
		mut a := mb.add_bar(5, BarOptions{ text: 'a ', on_end: 'DONE-A' })
		mut b := mb.add_bar(5, BarOptions{ text: 'b ', length: 10 })
		mb.start()
		mb.println('a log line')
		a.add(5)
		b.add(5)
		mb.wait()
	})!
	assert !out.contains('\x1b') // no escape codes in a log file
	assert !out.contains('\r')
	assert out.count('DONE-A') == 1
	assert out.contains('a log line')
	// b has no on_end; with no live display it still gets a summary line
	assert out.contains('b 100.00% [==========] 00:00')
}

fn test_nonterminal_output_strips_styles_from_summaries_and_logs() ! {
	out := run_group_to_file('plain_ansi', MultiBarOptions{
		delay: ms(5)
	}, fn (mut mb MultiBar, _ string) {
		mb.println('\x1b[31mbefore\x1b[0m')
		mut b := mb.add_bar(1, text: '\x1b[31mbar \x1b[0m', on_end: '\x1b[32mDONE\x1b[0m')
		mb.start()
		mb.println('\x1b]8;;https://example.test\x1b\\during\x1b]8;;\x1b\\')
		b.inc()
		mb.wait()
		mb.println('\x1b(Bafter')
	})!
	assert out == 'before\nduring\nDONE\nafter\n'
}

fn test_multibar_stop_finishes_unfinished_bars() ! {
	out := run_group_to_file('stop', MultiBarOptions{
		delay: ms(5)
	}, fn (mut mb MultiBar, _ string) {
		mut a := mb.add_bar(100, BarOptions{ length: 10 })
		mb.start()
		a.add(10)
		mb.stop() // would block forever with wait(): a never reaches 100
	})!
	assert out.contains(' 10.00%')
}

fn test_bars_can_be_added_while_running() ! {
	out := run_group_to_file('dynamic', MultiBarOptions{
		delay: ms(5)
	}, fn (mut mb MultiBar, path string) {
		mut a := mb.add_bar(1, BarOptions{ on_end: 'DONE-A' })
		mb.start()
		a.inc()
		wait_for_output(path, 'DONE-A') // a has left the display; the group must stay alive
		mut b := mb.add_bar(1, BarOptions{ on_end: 'DONE-B' })
		b.inc()
		mb.wait()
	})!
	assert out.count('DONE-A') == 1
	assert out.count('DONE-B') == 1
}

fn test_a_lone_items_display_ends_by_itself() ! {
	out := run_group_to_file('lone', MultiBarOptions{
		delay: ms(5)
	}, fn (mut mb MultiBar, path string) {
		mb.closing = true // what Bar.new() and Spinner.new() do for their private group
		mut b := mb.add_bar(3, BarOptions{ on_end: 'LONE-DONE' })
		b.start() // an item's start() starts its group
		b.add(3)
		wait_for_output(path, 'LONE-DONE') // no wait() yet: the display ended on its own
		b.wait() // regression: used to spin forever on the plain bar
	})!
	assert out.count('LONE-DONE') == 1
}

fn test_standalone_constructors_get_a_closing_group_and_draw_nothing_yet() {
	mut b := Bar.new(5)
	assert b.max == 5
	assert b.group.closing
	mut s := Spinner.new()
	assert s.group.closing
	// nothing was started, so nothing was written and no thread exists
	assert !b.group.started
	assert !s.group.started
}

fn test_many_bars_still_finish() ! {
	out := run_group_to_file('many', MultiBarOptions{
		force: true
		width: 50
		delay: ms(5)
	}, fn (mut mb MultiBar, _ string) {
		mut bars := []&Bar{cap: 30}
		for i in 0 .. 30 {
			bars << mb.add_bar(10, BarOptions{ text: 'b${i} ', on_end: 'END${i}' })
		}
		mb.start()
		for _ in 0 .. 10 {
			for mut b in bars {
				b.inc()
			}
		}
		mb.wait()
	})!
	for i in 0 .. 30 {
		assert out.count('END${i}\n') == 1
	}
}

fn wait_for_clock_tick() {
	tick := time.sys_mono_now()
	for time.sys_mono_now() == tick {
		time.sleep(100 * time.microsecond)
	}
}

fn test_bars_finishing_in_one_frame_print_in_completion_order() ! {
	out := run_group_to_file('order', MultiBarOptions{
		delay: ms(5)
	}, fn (mut mb MultiBar, _ string) {
		mut first_registered := mb.add_bar(1, BarOptions{ on_end: 'REGISTERED-FIRST' })
		mut second_registered := mb.add_bar(1, BarOptions{ on_end: 'REGISTERED-SECOND' })
		// Both complete before the first frame is drawn, but the one
		// registered second completes first. Wait for the clock to tick so the
		// two completion times are certainly different.
		second_registered.inc()
		wait_for_clock_tick()
		first_registered.inc()
		mb.start()
		mb.wait()
	})!
	second := out.index('REGISTERED-SECOND') or { -1 }
	first := out.index('REGISTERED-FIRST') or { -1 }
	assert second >= 0
	assert second < first
}

// ------------------------------------------------------------------ spinners

fn test_spinner_is_driven_like_a_bar() ! {
	out := run_group_to_file('spin_life', MultiBarOptions{
		delay: ms(5)
	}, fn (mut mb MultiBar, path string) {
		mut sp := mb.add_spinner(SpinnerOptions{ on_end: 'SPIN-DONE' })
		assert !sp.is_done()
		sp.start()
		sp.println('spinner started')
		wait_for_output(path, 'spinner started')
		assert !sp.is_done() // unlike a bar, nothing finishes it but finish()
		sp.finish()
		assert sp.is_done()
		sp.wait() // returns once the final frame is drawn
		e := sp.elapsed()
		wait_for_clock_tick()
		assert sp.elapsed() == e // frozen
		assert e > 0
	})!
	assert out.count('SPIN-DONE') == 1
}

fn waiter(mut mb MultiBar, mut flag stdatomic.AtomicVal[i64]) {
	mb.wait()
	flag.store(1)
}

fn wait_for_join(mut mb MultiBar) {
	deadline := time.sys_mono_now() + u64(20 * time.second)
	for {
		mb.mu.lock()
		joined := mb.joined
		mb.mu.unlock()
		if joined {
			return
		}
		if time.sys_mono_now() >= deadline {
			panic('wait() did not start joining the render thread')
		}
		time.sleep(ms(1))
	}
}

fn test_wait_blocks_until_the_spinner_is_finished() ! {
	out := run_group_to_file('spin_wait', MultiBarOptions{
		delay: ms(5)
	}, fn (mut mb MultiBar, path string) {
		mut sp := mb.add_spinner(SpinnerOptions{ on_end: 'SPIN-DONE' })
		mut b := mb.add_bar(2, BarOptions{ on_end: 'BAR-DONE' })
		mb.start()
		mut flag := stdatomic.new_atomic(i64(0))
		t := spawn waiter(mut mb, mut flag)
		// Let wait() enter the join before giving the renderer a completed bar.
		wait_for_join(mut mb)
		b.add(2) // the bar is complete, the spinner is not
		wait_for_output(path, 'BAR-DONE')
		// Observe another frame with only the spinner left.
		mb.println('still waiting')
		wait_for_output(path, 'still waiting')
		assert flag.load() == 0 // wait() is still blocked on the spinner
		sp.finish()
		t.wait()
		assert flag.load() == 1
	})!
	assert out.count('SPIN-DONE') == 1
	assert out.count('BAR-DONE') == 1
}

fn test_stop_finishes_spinners() ! {
	out := run_group_to_file('spin_stop', MultiBarOptions{
		delay: ms(5)
	}, fn (mut mb MultiBar, _ string) {
		_ := mb.add_spinner(SpinnerOptions{
			frames: ['-']
			text:   'never finishes'
		})
		mb.start()
		mb.stop() // would hang with wait()
	})!
	// not a terminal: a spinner still reports one plain summary line
	assert out.contains('✓ never finishes')
	assert !out.contains('\x1b')
}

fn test_spinners_and_bars_mix_without_a_terminal() ! {
	out := run_group_to_file('mix_plain', MultiBarOptions{
		delay: ms(5)
	}, fn (mut mb MultiBar, _ string) {
		mut sp := mb.add_spinner(SpinnerOptions{ text: 'connecting ', on_end: 'SPIN-DONE' })
		mut b := mb.add_bar(4, BarOptions{ on_end: 'BAR-DONE' })
		mb.start()
		sp.finish()
		b.add(4)
		mb.wait()
	})!
	assert out.count('SPIN-DONE') == 1
	assert out.count('BAR-DONE') == 1
	assert !out.contains('\x1b')
	assert !out.contains('\r')
}

fn test_spinners_and_bars_mix_live() ! {
	out := run_group_to_file('mix_live', MultiBarOptions{
		force: true
		width: 60
		delay: ms(5)
	}, fn (mut mb MultiBar, path string) {
		mut sp := mb.add_spinner(SpinnerOptions{
			frames:   ['<A>', '<B>']
			interval: ms(10)
			text:     'spinning '
			on_end:   'SPIN-DONE'
		})
		mut b := mb.add_bar(10, BarOptions{ text: 'bar ', on_end: 'BAR-DONE' })
		mb.start()
		wait_for_output(path, '<A> spinning')
		wait_for_output(path, '<B> spinning') // the spinner really animates
		b.add(10)
		sp.finish()
		mb.wait()
	})!
	// two live rows, redrawn in place
	assert out.contains('\x1b[1A')
	assert out.count('SPIN-DONE') == 1
	assert out.count('BAR-DONE') == 1
	assert out.count('\x1b[?25l') == 1
	assert out.ends_with('\x1b[?25h')
}

fn test_leave_keeps_a_finished_spinner() ! {
	out := run_group_to_file('spin_leave', MultiBarOptions{
		force: true
		width: 60
		delay: ms(5)
	}, fn (mut mb MultiBar, path string) {
		mut sp := mb.add_spinner(SpinnerOptions{
			frames:       ['-']
			text:         'indexing '
			leave:        true
			show_elapsed: true
		})
		mb.start()
		wait_for_output(path, '- indexing')
		sp.finish()
		mb.wait()
	})!
	assert out.contains('✓ indexing ')
}

fn test_spinner_text_can_change_while_running() ! {
	out := run_group_to_file('spin_text', MultiBarOptions{
		force: true
		width: 60
		delay: ms(5)
	}, fn (mut mb MultiBar, path string) {
		mut sp := mb.add_spinner(SpinnerOptions{
			frames: ['-']
			text:   'first'
		})
		mb.start()
		wait_for_output(path, '- first')
		sp.set_text('second')
		wait_for_output(path, '- second')
		sp.finish()
		mb.wait()
	})!
	assert out.contains('- first')
	assert out.contains('- second')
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

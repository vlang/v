module readline

import os

#include <sys/wait.h>

fn C.clearerr(stream &C.FILE)

// test_analyse_treats_rune_255_as_character checks that U+00FF (ÿ) is
// inserted as a character instead of ending the line: 255 is a valid rune,
// not an EOF indicator (read errors never reach analyse; read_char returns
// them as errors first).
fn test_analyse_treats_rune_255_as_character() {
	mut r := Readline{}
	assert r.analyse(255) == .insert_character
	assert r.analyse(int(`ÿ`)) == .insert_character
	// the real control characters still end the line
	assert r.analyse(0) == .eof
	assert r.analyse(0x3) == .interrupt
	assert r.analyse(0x4) == .eof
}

// test_delete_word_left_on_single_character_line checks that Ctrl+W on a
// one-character line deletes it instead of panicking on index -1: after the
// end-of-line clamp the cursor is 0, so there is no previous character.
fn test_delete_word_left_on_single_character_line() {
	mut r := Readline{
		current: [rune(`a`)]
		cursor:  1
	}
	r.delete_word_left()
	assert r.current == []rune{}
	assert r.cursor == 0
}

fn test_delete_word_left_handles_empty_spaces_and_unicode() {
	for text in ['', ' ', 'a ', 'ÿ', '日本語'] {
		mut r := Readline{ current: text.runes(), cursor: text.runes().len }
		r.delete_word_left()
		assert r.current == []rune{}
		assert r.cursor == 0
	}
	mut r := Readline{ current: 'left right'.runes(), cursor: 5 }
	r.delete_word_left()
	assert r.current.string() == 'right'
	assert r.cursor == 0
}

// test_read_line_utf8_leaves_raw_mode_when_reading_fails checks that a read
// error does not leave the terminal in raw mode. stdin is replaced by
// /dev/null, so the first read fails; `is_raw` stands for raw mode having been
// enabled on a terminal, which `read_line_utf8` must undo before returning.
fn test_read_line_utf8_leaves_raw_mode_when_reading_fails() {
	saved := C.dup(0)
	devnull := C.open(c'/dev/null', C.O_RDONLY)
	assert saved >= 0 && devnull >= 0
	// If stdin were not replaced, the test would read the real terminal.
	assert C.dup2(devnull, 0) == 0
	defer {
		C.dup2(saved, 0)
		C.close(saved)
		C.close(devnull)
		C.clearerr(C.stdin)
	}
	mut r := Readline{
		is_raw: true
	}
	assert r.analyse_control() == .nothing
	r.read_line_utf8('') or {
		assert !r.is_raw, 'read_line_utf8 returned `${err.msg()}` with raw mode still on'
		return
	}
	assert false, 'reading from /dev/null must fail'
}

fn esc_seq(s string) []u8 {
	return s.bytes()
}

// test_escape_sequence_complete checks where an escape sequence ends, so that
// the rest of a sequence isn't inserted as characters.
fn test_escape_sequence_complete() {
	assert escape_sequence_complete(esc_seq('\x1b\x1b'))
	assert escape_sequence_complete(esc_seq('[' + '0'.repeat(31)))
	assert escape_sequence_complete(esc_seq('[1;\x1b'))
	assert !escape_sequence_complete([]u8{})
	assert !escape_sequence_complete(esc_seq('['))
	assert escape_sequence_complete(esc_seq('[D'))
	assert !escape_sequence_complete(esc_seq('[1'))
	assert !escape_sequence_complete(esc_seq('[1;3'))
	assert escape_sequence_complete(esc_seq('[1;3D'))
	assert escape_sequence_complete(esc_seq('[3~'))
	assert !escape_sequence_complete(esc_seq('O'))
	assert escape_sequence_complete(esc_seq('OH'))
	assert escape_sequence_complete(esc_seq('b'))
	assert !escape_sequence_complete(esc_seq('\x1b'))
	assert !escape_sequence_complete(esc_seq('\x1b['))
	assert escape_sequence_complete(esc_seq('\x1b[C'))
}

// test_escape_sequence_action checks the keys that different terminals send
// for the arrows, Home and End, and moving by word.
fn test_escape_sequence_action() {
	assert escape_sequence_action('[A') == .history_previous
	assert escape_sequence_action('OB') == .history_next
	assert escape_sequence_action('[C') == .move_cursor_right
	assert escape_sequence_action('OD') == .move_cursor_left
	for seq in ['[H', 'OH', '[1~', '[7~'] {
		assert escape_sequence_action(seq) == .move_cursor_start
	}
	for seq in ['[F', 'OF', '[4~', '[8~'] {
		assert escape_sequence_action(seq) == .move_cursor_end
	}
	assert escape_sequence_action('[3~') == .delete_right
	assert escape_sequence_action('[2~') == .overwrite
	// ctrl, then alt or option, with an arrow
	for seq in ['[1;5C', '[1;3C', 'f', '\x1b[C'] {
		assert escape_sequence_action(seq) == .move_cursor_word_right
	}
	for seq in ['[1;5D', '[1;3D', 'b', '\x1b[D'] {
		assert escape_sequence_action(seq) == .move_cursor_word_left
	}
	// shift with an arrow, and other keys, do nothing
	assert escape_sequence_action('[1;2C') == .nothing
	assert escape_sequence_action('x') == .nothing
}

fn test_display_text_without_highlight_callback() {
	r := Readline{
		current: 'select 1'.runes()
	}
	assert r.display_text() == 'select 1'
}

fn test_display_text_uses_highlight_callback() {
	r := Readline{
		current:            'select 1'.runes()
		highlight_callback: fn (text string) string {
			return text.replace('select', '\x1b[1mselect\x1b[0m')
		}
	}
	assert r.display_text() == '\x1b[1mselect\x1b[0m 1'
}

fn test_prompt_width_ignores_ansi_escape_codes() {
	assert prompt_width('sql> ') == 5
	assert prompt_width('\x1b[90msql> \x1b[0m') == 5
	assert prompt_width('\x1b[1;34m数据\x1b[0m> ') == 6
}

// test_suspend_does_not_stop_the_shell runs `suspend` like a program that a
// shell with job control started: in its own process group, as a child of the
// shell. The program must stop, but the shell must go on. `VCHILD` is set, since
// `v` sets it for the REPL that it starts.
fn test_suspend_does_not_stop_the_shell() {
	old_vchild := os.getenv_opt('VCHILD')
	os.setenv('VCHILD', 'true', true)
	defer {
		if value := old_vchild {
			os.setenv('VCHILD', value, true)
		} else {
			os.unsetenv('VCHILD')
		}
	}
	shell := os.fork()
	assert shell >= 0
	if shell == 0 {
		if C.setpgid(0, 0) != 0 {
			C._exit(1)
		}
		program := os.fork()
		if program < 0 {
			C._exit(1)
		}
		if program == 0 {
			if C.setpgid(0, 0) != 0 {
				C._exit(1)
			}
			mut r := Readline{}
			r.suspend()
			C._exit(1)
		}
		status := wait_for_suspend_child(program)
		C._exit(if is_stopped(status) { 0 } else { 1 })
	}
	status := wait_for_suspend_child(shell)
	assert !is_stopped(status), 'suspend stopped the shell'
	assert status == 0, 'suspend did not stop the program'
}

// Return the first wait status, killing and reaping a child only if it stopped.
fn wait_for_suspend_child(pid int) int {
	if pid <= 0 {
		return -1
	}
	mut status := 0
	for C.waitpid(pid, &status, C.WUNTRACED) != pid {
		if C.errno != C.EINTR {
			return -1
		}
	}
	if is_stopped(status) {
		if C.kill(pid, C.SIGKILL) != 0 {
			return -1
		}
		for C.waitpid(pid, unsafe { nil }, 0) != pid {
			if C.errno != C.EINTR {
				return -1
			}
		}
	}
	return status
}

// is_stopped does the same as the C macro `WIFSTOPPED`.
fn is_stopped(status int) bool {
	return status & 0xff == 0x7f
}

fn test_tab_completion_after_history_navigation() {
	mut r := Readline{
		current:         'h'.runes()
		previous_lines:  [[]rune{}, 'q'.runes(), []rune{}]
		completion_list: ['help', 'hello', 'quit']
	}
	r.execute(.completion, 0)
	assert r.current.string() == 'help'
	r.execute(.history_previous, 0)
	r.execute(.completion, 0)
	assert r.current.string() == 'quit'
	r.execute(.history_next, 0)
	r.execute(.completion, 0)
	assert r.current.string() == 'help'
}

fn test_tab_completion_resets_after_cursor_movement_and_commit() {
	mut r := Readline{
		current:         'h'.runes()
		previous_lines:  [[]rune{}, []rune{}]
		completion_list: ['help', 'hello']
	}
	r.execute(.completion, 0)
	r.execute(.completion, 0)
	assert r.current.string() == 'hello'
	r.execute(.move_cursor_left, 0)
	r.execute(.completion, 0)
	assert r.current.string() == 'hello'
	r.execute(.commit_line, 0)
	assert r.last_prefix_completion.len == 0
	assert r.last_completion_offset == 0
}

fn test_word_deletion_and_history_buffers() {
	mut r := Readline{
		current:        'left x'.runes()
		cursor:         6
		overwrite:      true
		previous_lines: [
			[]rune{},
			'saved'.runes(),
			[]rune{},
		]
	}
	r.delete_word_left()
	assert r.current.string() == 'left '
	assert r.cursor == 5
	r.history_previous()
	r.cursor = 0
	r.insert_character(int(`X`))
	assert r.current.string() == 'Xaved'
	assert r.previous_lines[1].string() == 'saved'
	r.history_next()
	r.cursor = 0
	r.insert_character(int(`X`))
	assert r.previous_lines[0].string() == 'left '
}

fn test_zero_width_uses_default_terminal_width() {
	assert calculate_screen_position(0, 0, 0, 81, [0, 0]) == [1, 1]
}

fn test_ctrl_c_cancels_input_without_adding_history() ! {
	mut input := os.pipe()!
	saved := C.dup(0)
	assert saved >= 0
	defer {
		C.dup2(saved, 0)
		C.close(saved)
		C.clearerr(C.stdin)
	}
	input.write('saved\ndiscard\x03keep\x04\x04'.bytes())!
	assert C.dup2(input.read_fd, 0) == 0
	input.close()
	mut r := Readline{}
	assert r.read_line('')! == 'saved'
	if line := r.read_line('') {
		assert false, 'Ctrl+C returned ${line}'
	} else {
		assert err.msg() == 'interrupted'
	}
	assert !r.is_raw
	assert r.current.len == 0 && r.cursor == 0
	assert r.previous_lines.len == 3
	assert r.previous_lines[1].string() == 'saved'
	assert r.read_line('')! == 'keep'
	r.read_line('') or {
		assert err.msg() == 'empty line'
		return
	}
	assert false, 'Ctrl+D on an empty line must end input'
}

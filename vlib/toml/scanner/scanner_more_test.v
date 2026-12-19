module scanner

import os
import toml.input

fn test_new_simple_reads_text() {
	mut s := new_simple(Config{
		input: input.Config{
			text: 'ab'
		}
	})!
	assert s.next() == `a`
	assert s.next() == `b`
	assert s.next() == end_of_text
	unsafe { s.free() }
}

fn test_new_simple_file_reads_a_file() {
	path := os.join_path(os.vtmp_dir(), 'toml_scanner_simple_file.txt')
	os.write_file(path, 'xy')!
	defer {
		os.rm(path) or {}
	}
	mut s := new_simple_file(path)!
	assert s.next() == `x`
	assert s.next() == `y`
	assert s.next() == end_of_text
	unsafe { s.free() }
}

fn test_null_character_is_rejected() {
	mut s := new_simple_text('a\x00b')!
	assert s.scan()!.kind == .bare
	if _ := s.scan() {
		assert false
	} else {
		assert err.msg().contains('NULL control character')
	}
}

fn test_formatting_is_skipped_when_not_tokenized() {
	mut s := new_simple(Config{
		input:               input.Config{
			text: ' a'
		}
		tokenize_formatting: false
	})!
	assert s.scan()!.kind == .bare
}

fn test_skip_n_clamps_to_the_end_of_the_text() {
	mut s := new_simple_text('abc')!
	s.skip_n(100)
	assert s.pos == 3
	assert s.at() == end_of_text
}

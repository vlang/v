module errors

import os
import v.ansi
import v.token

fn test_formatted_source_error_reads_the_logical_file_of_a_directive() {
	ansi.set_colors_enabled(false)
	defer {
		ansi.set_colors_enabled(true)
	}
	root := os.join_path(os.vtmp_dir(), 'errors_line_directive_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	physical := os.join_path(root, 'err.v')
	logical := os.join_path(root, 'app.zbr')
	physical_source := 'fn main() {\n\tx := 1\n#line 2 "${logical}"\n\tprintln(b)\n}\n'
	logical_source := 'first line\nsecond line\nthird line\nfourth line\n'
	os.write_file(physical, physical_source) or { panic(err) }
	os.write_file(logical, logical_source) or { panic(err) }
	mut files := token.FileSet.new()
	mut file := files.add_file(physical, physical_source.len)
	file.index_lines(physical_source)
	directive := physical_source.index('#line') or { panic('no directive') }
	file.add_line_directive(directive, 2, logical)
	b := physical_source.index('b)') or { panic('no b') }
	output := formatted_source_error('error:', 'undefined ident: `b`', file, token.new_span(1, b,
		b + 1))
	assert output == '${relative_error_path(logical)}:2:10: error: undefined ident: `b`
    1 | first line
    2 | second line
      |          ^
    3 | third line
    4 | fourth line', output
}

fn test_formatted_source_error_falls_back_when_the_logical_file_is_unreadable() {
	ansi.set_colors_enabled(false)
	defer {
		ansi.set_colors_enabled(true)
	}
	root := os.join_path(os.vtmp_dir(), 'errors_line_directive_missing_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	physical := os.join_path(root, 'err.v')
	missing := os.join_path(root, 'missing.zbr')
	physical_source := 'fn main() {\n\tx := 1\n#line 2 "${missing}"\n\tprintln(b)\n}\n'
	os.write_file(physical, physical_source) or { panic(err) }
	mut files := token.FileSet.new()
	mut file := files.add_file(physical, physical_source.len)
	file.index_lines(physical_source)
	directive := physical_source.index('#line') or { panic('no directive') }
	file.add_line_directive(directive, 2, missing)
	b := physical_source.index('b)') or { panic('no b') }
	output := formatted_source_error('error:', 'undefined ident: `b`', file, token.new_span(1, b,
		b + 1))
	// The location names the logical file, but the excerpt is the physical line,
	// numbered as its logical line.
	assert output == '${relative_error_path(missing)}:2:10: error: undefined ident: `b`
    2 |     println(b)
      |             ^', output
}

fn test_formatted_source_error_numbers_a_physical_line_without_a_file_name() {
	ansi.set_colors_enabled(false)
	defer {
		ansi.set_colors_enabled(true)
	}
	root := os.join_path(os.vtmp_dir(), 'errors_line_directive_same_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	physical := os.join_path(root, 'plain.v')
	source := 'alpha\nbeta\n#line 10\ngamma\n'
	os.write_file(physical, source) or { panic(err) }
	mut files := token.FileSet.new()
	mut file := files.add_file(physical, source.len)
	file.index_lines(source)
	directive := source.index('#line') or { panic('no directive') }
	file.add_line_directive(directive, 10, '')
	gamma := source.index('gamma') or { panic('no gamma') }
	output := formatted_source_error('error:', 'msg', file, token.new_span(1, gamma, gamma + 5))
	assert output == '${relative_error_path(physical)}:10:1: error: msg
   10 | gamma
      | ~~~~~', output
}

fn test_formatted_source_error_of_an_empty_file_shows_no_excerpt() {
	ansi.set_colors_enabled(false)
	defer {
		ansi.set_colors_enabled(true)
	}
	root := os.join_path(os.vtmp_dir(), 'errors_empty_source_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'empty.v')
	os.write_file(path, '') or { panic(err) }
	mut files := token.FileSet.new()
	mut file := files.add_file(path, 0)
	file.index_lines('')
	output := formatted_source_error('error:', 'empty', file, token.new_pos(1, 0))
	assert output == '${relative_error_path(path)}:1:1: error: empty', output
}

fn test_formatted_source_error_reads_an_unindexed_file() {
	ansi.set_colors_enabled(false)
	defer {
		ansi.set_colors_enabled(true)
	}
	root := os.join_path(os.vtmp_dir(), 'errors_unindexed_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'plain.v')
	source := 'one\ntwo\n'
	os.write_file(path, source) or { panic(err) }
	// A file record whose source was never indexed still gets an excerpt by scanning.
	file := &token.File{
		name: path
		size: source.len
	}
	output := formatted_source_error('error:', 'msg', file, token.new_pos(1, 0))
	assert output.starts_with('${relative_error_path(path)}:1:1: error: msg\n'), output
	assert output.contains('    1 | one'), output
	assert output.contains('    2 | two'), output
}

fn test_formatted_source_error_prints_an_empty_last_line() {
	ansi.set_colors_enabled(false)
	defer {
		ansi.set_colors_enabled(true)
	}
	root := os.join_path(os.vtmp_dir(), 'errors_tail_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'tail.v')
	source := 'a\n\n'
	os.write_file(path, source) or { panic(err) }
	mut files := token.FileSet.new()
	mut file := files.add_file(path, source.len)
	file.index_lines(source)
	output := formatted_source_error('error:', 'at the end', file, token.new_pos(1, 2))
	assert output == '${relative_error_path(path)}:2:1: error: at the end
    1 | a
    2 |
      | ^', output
}

fn test_diagnostic_run_reuses_a_line_found_in_a_crlf_source() {
	source := 'a\r\nb\r\nc\r\n'
	mut run := DiagnosticRun{
		source_known: true
		source_read:  true
		source_name:  'memory'
		source:       source
	}
	assert run.source_lines_through(source, 1, 1) == ['a']
	// The second request scans from the cached line through the CR LF pairs.
	assert run.source_lines_through(source, 3, 3) == ['', '', 'c']
}

fn test_source_lines_for_excerpt_of_an_uncached_source_keeps_the_requested_lines() {
	mut run := DiagnosticRun{}
	assert run.source_lines_for_excerpt('one\ntwo\nthree\n', 2, 3, true) == ['two', 'three']
}

fn test_valid_utf8_sequence_len_rejects_malformed_sequences() {
	assert valid_utf8_sequence_len('ascii', 0) == 1
	assert valid_utf8_sequence_len('\xc2\xa2', 0) == 2
	assert valid_utf8_sequence_len('\xe2\x82\xac', 0) == 3
	assert valid_utf8_sequence_len('\xf0\x9f\x98\x80', 0) == 4
	// Overlong 3-byte form, and the second byte limit of the 4-byte form.
	assert valid_utf8_sequence_len('\xe0\x80\x80', 0) == 0
	assert valid_utf8_sequence_len('\xe0\xa0\x80', 0) == 3
	assert valid_utf8_sequence_len('\xf4\x90\x80\x80', 0) == 0
	assert valid_utf8_sequence_len('\xf4\x8f\xbf\xbf', 0) == 4
	// A later byte outside the continuation range invalidates the sequence.
	assert valid_utf8_sequence_len('\xe2\x82A', 0) == 0
	assert valid_utf8_sequence_len('\xe2', 0) == 0
	assert valid_utf8_sequence_len('\xff', 0) == 0
}

module errors

import os
import v.token

fn test_details_without_a_file_name_reports_the_position() {
	assert details(&token.File{}, token.Position{
		line:   3
		column: 4
	}, 1) == 'at 3:4'
}

fn test_details_of_an_unreadable_file_names_it() {
	path := os.join_path(os.vtmp_dir(), 'errors_details_missing_${os.getpid()}.v')
	assert details(&token.File{
		name: path
	}, token.Position{
		line:   3
		column: 4
	}, 1) == 'at 3:4 in `${path}`'
}

fn test_details_prints_the_lines_around_the_position() {
	root := os.join_path(os.vtmp_dir(), 'errors_details_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'sample.v')
	source := 'fn main() {\n\tx := 1\n\tprintln(x)\n}\n'
	os.write_file(path, source) or { panic(err) }
	mut files := token.FileSet.new()
	mut file := files.add_file(path, source.len)
	file.index_lines(source)
	offset := source.index('println') or { panic('no println') }
	pos := file.position(token.new_span(1, offset, offset + 'println'.len))
	// The caret sits under the column of the position, with tabs expanded to four spaces.
	assert details(file, pos, 1) == '    2 |     x := 1
    3 |     println(x)
            ^
    4 | }'
	// Two rows of padding reach the first line and the empty line after the last `\\n`.
	assert details(file, pos, 2) == '    1 | fn main() {
    2 |     x := 1
    3 |     println(x)
            ^
    4 | }
    5 | '
	// No padding shows only the line of the position.
	assert details(file, pos, 0) == '    3 |     println(x)
            ^'
}

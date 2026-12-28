module main

import db.sqlite
import json2

fn test_structured_outputs() {
	text := 'a|b\rc\n\x01\b\f'
	rows := [sqlite.Row{ names: ['key|x'], vals: [text] }]
	decoded := json2.decode[[]map[string]string](format(rows, .json, true))!
	assert decoded[0]['key|x'] == text
	assert csv_escape('a\rb') == '"a\rb"'
	md := format(rows, .markdown, true)
	assert md.contains('key\\|x')
	assert md.contains('a\\|b<br>c<br>')
}

fn test_cell_display_widths() {
	assert fit_cell('é', 2) == 'é '
	assert fit_cell('中文', 3) == '中 '
	assert fit_cell('e\u0301', 1) == 'e\u0301'
	rows := [sqlite.Row{ names: ['a'], vals: ['é'] }, sqlite.Row{ names: ['a'], vals: ['ab'] }]
	for mode in [OutputMode.table, .box] {
		lines := format(rows, mode, false).split_into_lines()
		for line in lines {
			assert utf8_str_visible_length(line) == utf8_str_visible_length(lines[0]), line
		}
	}
}

module main

import db.sqlite
import term

fn test_table_and_box_align_unicode_cells() ! {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	rows := db.exec("select 'é' as 日 union all select 'ab' union all select '日'")!
	for mode in [OutputMode.table, .box] {
		output := format(rows, mode, true)
		for line in output.split_into_lines() {
			assert term.printable_len(line) == 6
		}
		assert output.contains(' é  ')
		assert output.contains(' 日 ')
	}
}

fn test_fixed_width_preserves_whole_graphemes() {
	rows := [sqlite.Row{ vals: ['e\u0301x', '日x', 'a日'] }]
	assert format_opts(rows,
		headers:    false
		col_widths: {
			0: 1
			1: 2
			2: 2
		}
	) == '+---+----+----+\n| e\u0301 | 日 | a  |\n+---+----+----+'
}

fn test_markdown_escapes_cell_boundaries() ! {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	rows := db.exec("select 'a|b' as 'x|y'")!
	assert format(rows, .markdown, true) == '| x\\|y |\n| --- |\n| a\\|b |'
	multiline := [sqlite.Row{ vals: ['a\r\nb\rc\nd', r'a\|b'] }]
	assert format(multiline, .markdown, false) == r'| a<br>b<br>c<br>d | a\\\|b |'
	assert format_opts(rows,
		mode:       .markdown
		headers:    false
		col_widths: {
			0: 3
		}
	) == r'| a\|b |'
}

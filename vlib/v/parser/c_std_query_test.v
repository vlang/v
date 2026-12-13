module parser

import os
import v.pref

struct CStdQueryCase {
	std        string
	extensions string
	selected   string
}

fn test_c_std_query_uses_effective_standard() {
	root := os.join_path(os.vtmp_dir(), 'c_std_query_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := 'module main\n' +
		"\$if c_std == 'c11' { fn c11_branch() {} } \$else { fn not_c11_branch() {} }\n" +
		"\$if c_std == 'gnu11' { fn gnu11_branch() {} } \$else { fn not_gnu11_branch() {} }\n" +
		"\$if c_std == 'c99' { fn c99_branch() {} } \$else { fn not_c99_branch() {} }\n"
	path := os.join_path(root, 'query.v')
	os.write_file(path, source)!
	cases := [
		CStdQueryCase{ selected: 'gnu11_branch' },
		CStdQueryCase{ extensions: 'iso', selected: 'c11_branch' },
		CStdQueryCase{ std: 'c11', selected: 'c11_branch' },
		CStdQueryCase{ std: 'gnu11', selected: 'gnu11_branch' },
		CStdQueryCase{ std: 'gnu11', extensions: 'iso', selected: 'c11_branch' },
		CStdQueryCase{ std: 'c11', extensions: 'gnu', selected: 'gnu11_branch' },
		CStdQueryCase{ std: 'c99', selected: 'c99_branch' },
	]
	for query in cases {
		mut prefs := pref.new_preferences()
		prefs.c_std = query.std
		prefs.c_extensions = query.extensions
		mut p := Parser.new(prefs)
		p.parse_into(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		names := p.a.nodes.filter(it.kind == .fn_decl).map(it.value)
		assert query.selected in names, 'expected ${query.selected} for -std=${query.std} -c-extensions=${query.extensions}, got ${names}'
		for rejected in ['c11_branch', 'gnu11_branch', 'c99_branch'] {
			if rejected != query.selected {
				assert rejected !in names
			}
		}
	}
}

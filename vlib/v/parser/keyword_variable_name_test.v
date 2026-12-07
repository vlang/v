module parser

import v.pref

fn assert_keyword_variable_name_diagnostic(diagnostic Diagnostic, source string, name string, line int) {
	assert diagnostic.message == 'cannot use keyword `${name}` as a variable name'
	assert diagnostic.line == line
	assert source[diagnostic.pos.offset..diagnostic.pos.end] == name
}

fn test_statement_keywords_cannot_be_variable_names() {
	keywords := ['go', 'spawn', 'match', 'fn']
	mut declarations := ''
	for i, name in keywords {
		declarations += "fn check_${i}() {\n\t${name} := 1\n\tprintln('done')\n}\n"
	}
	for is_fmt in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.is_fmt = is_fmt
		mut p := Parser.new(prefs)
		p.parse_text('keyword_variable_declarations.v', declarations)
		assert p.diagnostics.len == keywords.len, p.diagnostics.str()
		for i, name in keywords {
			assert_keyword_variable_name_diagnostic(p.diagnostics[i], declarations, name, i * 4 + 2)
		}

		// Keep each invalid reference in its own source so recovery stops at that fixture.
		for name in keywords {
			source := 'fn main() {\n\t${name} := 1\n\tprintln(${name})\n}\n'
			mut reference_parser := Parser.new(prefs)
			reference_parser.parse_text('keyword_variable_reference.v', source)
			assert reference_parser.diagnostics.len > 0
			assert_keyword_variable_name_diagnostic(reference_parser.diagnostics[0], source, name,
				2)
		}
	}
}

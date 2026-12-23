module parser

import v.pref

fn test_parser_builtin_names_are_rejected_at_main_function_declarations() {
	names := ['dump', 'sizeof', 'typeof', 'isreftype']
	calls := names.map('${it}(1, 2)').join('\n')
	for prefix in ['', 'pub '] {
		declarations := names.map('${prefix}fn ${it}(a int, b int) int { return a + b }')
		source := declarations.join('\n') + '\nfn main() {\n' + calls + '\n}\n'
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('reserved_builtin_names.v', source)
		for name in names {
			matching := p.diagnostics.filter(it.message == 'cannot redefine builtin function `${name}`')
			assert matching.len == 1, p.diagnostics.str()
			assert source[matching[0].pos.offset..matching[0].pos.end] == name
		}
	}
}

fn test_parser_builtin_names_keep_module_functions() {
	names := ['dump', 'sizeof', 'typeof', 'isreftype']
	declarations := names.map('pub fn ${it}(a int, b int) int { return a + b }')
	source := 'module other\n' + declarations.join('\n') + '\n'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('reserved_builtin_module_functions.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.filter(it.kind == .fn_decl).map(it.value) == names
}

fn test_parser_builtin_names_keep_methods() {
	names := ['dump', 'sizeof', 'typeof', 'isreftype']
	declarations := names.map('fn (r Reader) ${it}(a int, b int) int { return a + b }')
	calls := names.map('\t_ = Reader{}.${it}(1, 2)').join('\n')
	source := 'struct Reader {}\n' + declarations.join('\n') + '\nfn main() {\n' + calls + '\n}\n'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('reserved_builtin_methods.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	methods := a.nodes.filter(it.kind == .fn_decl && it.value.starts_with('Reader.')).map(it.value)
	assert methods == names.map('Reader.${it}')
	assert a.nodes.count(it.kind == .call) == names.len
}

fn test_parser_builtin_names_keep_c_functions() {
	names := ['dump', 'sizeof', 'typeof', 'isreftype']
	declarations := names.map('fn C.${it}(a int, b int) int')
	source := declarations.join('\n') + '\nfn main() {}\n'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('reserved_builtin_c_functions.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.filter(it.kind == .c_fn_decl).map(it.value) == names
}

fn test_formatter_can_parse_main_functions_named_like_parser_builtins() {
	names := ['dump', 'sizeof', 'typeof', 'isreftype']
	declarations := names.map('fn ${it}(a int, b int) int { return a + b }')
	source := declarations.join('\n') + '\n'
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	mut p := Parser.new(prefs)
	a := p.parse_text('reserved_builtin_formatter_functions.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.filter(it.kind == .fn_decl).map(it.value) == names
}

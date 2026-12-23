module parser

import os
import v.pref

fn test_array_initializer_rejects_positional_elements_in_compiler_and_formatter() {
	root := os.join_path(os.vtmp_dir(), 'array_init_positional_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	message := 'array initializer elements must use square brackets'
	expressions := ['[]int{1, 2, 3}', "[]string{'a', 'b'}", '[]Any{1, "s"}', '&[]int{1, 2}',
		'[3]int{1, 2, 3}', '[]int{len: 2, 1, 2}', '[]Point{Point{x: 1, y: 2}, Point{x: 3, y: 4}}',
		'[]int{1, 2} == []int{}']
	declarations := 'type Any = int | string\nstruct Point { x int y int }\n'
	mut parser_source := declarations
	mut sources := map[string]string{}
	for i, expression in expressions {
		path := os.join_path(root, 'array_init_${i}.v')
		body := '{\n\tx := ${expression}\n\t_ = x\n}\n'
		source := declarations + 'fn main() ' + body
		os.write_file(path, source)!
		sources[path] = source
		parser_source += 'fn check_${i}() ' + body
	}
	lines := parser_source.split_into_lines()
	for is_fmt in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.is_fmt = is_fmt
		mut p := Parser.new(prefs)
		p.parse_text('array_init_positional.v', parser_source)
		assert p.diagnostics.len == expressions.len, p.diagnostics.str()
		for i, diagnostic in p.diagnostics {
			assert diagnostic.message == message
			assert lines[diagnostic.line - 1].trim_space() == 'x := ${expressions[i]}'
		}
	}
	result := os.exec([@VEXE, '-no-prod-options', 'fmt', '-w', ...sources.keys()])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines()
	for path, source in sources {
		name := os.file_name(path)
		assert diagnostics.any(it.contains('${name}:') && it.contains(message)), result.output
		assert os.read_file(path)! == source
	}
}

fn test_array_initializer_named_fields_and_square_bracket_elements_remain_valid() {
	expressions := ['[]int{}', '[]int{len: 3, cap: 4, init: 7}', '[3]int{init: 7}', '[1, 2, 3]',
		'[3]int[1, 2, 3]']
	mut source := 'fn main() {\n'
	for i, expression in expressions {
		source += '\tx_${i} := ${expression}\n\t_ = x_${i}\n'
	}
	source += '}\n'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('array_init_valid.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.filter(it.kind in [.array_init, .array_literal]).len == expressions.len
}

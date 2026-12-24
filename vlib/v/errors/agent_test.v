module errors

import os
import v.flat
import v.token

fn test_set_agent_errors_enables_agent_and_json_output() {
	set_agent_errors(false)
	set_json_output(false)
	defer {
		set_agent_errors(false)
		set_json_output(false)
	}
	assert !agent_errors()
	set_agent_errors(true)
	assert agent_errors()
	assert json_output()
	set_agent_errors(false)
	assert !agent_errors()
	// Turning the agent form off leaves the JSON output it implied on.
	assert json_output()
}

fn test_agent_error_code_names_each_class_of_diagnostic() {
	classes := {
		'undefined variable: `x`':             'E_CHECK_UNDEFINED_VAR'
		'undefined function: `f`':             'E_CHECK_UNDEFINED_IDENT'
		'undefined ident: `y`':                'E_CHECK_UNDEFINED_IDENT'
		'unknown type `Foo`':                  'E_CHECK_UNKNOWN_TYPE'
		'mismatched types `int` and `string`': 'E_CHECK_TYPE_MISMATCH'
		'cannot use `int` as `string`':        'E_CHECK_TYPE_MISMATCH'
		'expected type, got `+`':              'E_PARSER_EXPECTED_TYPE'
		'expected a type, got `)`':            'E_PARSER_EXPECTED_TYPE'
		'expected `}`, got end of file':       'E_PARSER_EXPECTED'
		'unused variable: `x`':                'E_CHECK_UNUSED'
		'`os` is imported but never used':     'E_CHECK_UNUSED'
	}
	for message, code in classes {
		assert agent_error_code('error:', message) == code, message
	}
	assert agent_error_code('warning:', 'something else') == 'E_WARNING'
	assert agent_error_code('notice:', 'something else') == 'E_NOTICE'
	assert agent_error_code('error:', 'something else') == 'E_ERROR'
}

fn test_agent_context_snippet_reads_the_line_of_a_position() {
	root := os.join_path(os.vtmp_dir(), 'errors_agent_snippet_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	source := 'fn main() {\r\n\tprintln(1)\r\n}\r\n'
	os.write_file(path, source) or { panic(err) }
	mut files := token.FileSet.new()
	mut file := files.add_file(path, source.len)
	file.index_lines(source)
	assert agent_context_snippet(file, token.Pos{}) == ''
	offset := source.index('println') or { panic('no println') }
	assert agent_context_snippet(file, token.new_pos(1, offset)) == '\tprintln(1)'
	// A position past the end of the source has no line to show.
	assert agent_context_snippet(file, token.new_pos(1, source.len + 3)) == ''
}

fn test_agent_context_snippet_for_path_reads_the_line_by_number() {
	root := os.join_path(os.vtmp_dir(), 'errors_agent_path_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	os.write_file(path, 'first\r\nsecond\r\n') or { panic(err) }
	assert agent_context_snippet_for_path(path, 0) == ''
	assert agent_context_snippet_for_path(path, 2) == 'second'
	assert agent_context_snippet_for_path(path, 3) == ''
	assert agent_context_snippet_for_path(os.join_path(root, 'missing.v'), 1) == ''
}

fn test_agent_explanations_and_fixes_cover_the_known_codes() {
	codes := [
		'E_CHECK_UNDEFINED_VAR',
		'E_CHECK_UNDEFINED_IDENT',
		'E_CHECK_UNKNOWN_TYPE',
		'E_CHECK_TYPE_MISMATCH',
		'E_PARSER_EXPECTED_TYPE',
		'E_PARSER_EXPECTED',
		'E_CHECK_UNUSED',
	]
	for code in codes {
		assert agent_explanation(code) != 'See the referenced documentation for details.', code
		fix_fallback := 'Apply the change indicated by the diagnostic message.'
		assert agent_suggested_fix(code, '') != fix_fallback, code
	}
	assert agent_explanation('E_OTHER') == 'See the referenced documentation for details.'
	assert agent_suggested_fix('E_OTHER', '') == 'Apply the change indicated by the diagnostic message.'
	assert agent_explanation('E_CHECK_TYPE_MISMATCH') == 'The value does not match the expected type.'
	mismatch_fix := agent_suggested_fix('E_CHECK_TYPE_MISMATCH', '')
	assert mismatch_fix == 'Convert the value to the expected type, or change the declaration.'
}

fn test_agent_json_message_carries_the_agent_fields() {
	set_agent_errors(false)
	set_json_output(false)
	defer {
		set_agent_errors(false)
		set_json_output(false)
	}
	set_agent_errors(true)
	expected := '{"severity":"warning","message":"something","error_code":"E_WARNING",' +
		'"context_snippet":"","explanation":"See the referenced documentation for details.",' +
		'"suggested_fix":"Apply the change indicated by the diagnostic message.",' +
		'"doc_url":"https://github.com/vlang/v/blob/master/SKILL.md#E_WARNING",' +
		'"location":{"file":"","line":0,"column":0}}'
	assert json_message('warning:', 'something', []string{}) == expected
}

fn test_agent_json_located_message_reads_the_snippet() {
	set_agent_errors(false)
	set_json_output(false)
	defer {
		set_agent_errors(false)
		set_json_output(false)
	}
	root := os.join_path(os.vtmp_dir(), 'errors_agent_json_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'snippet.v')
	os.write_file(path, 'one\ntwo\n') or { panic(err) }
	set_agent_errors(true)
	output := json_located_message('error:', 'undefined variable: `x`', ['detail'], path, 2, 3)
	escaped_path := json_escape(path)
	expected := '{"file":"${escaped_path}","line":2,"col":3,"end_line":2,"end_col":4,' +
		'"severity":"error","message":"undefined variable: `x`","details":"detail",' +
		'"error_code":"E_CHECK_UNDEFINED_VAR","context_snippet":"two",' +
		'"explanation":"V requires every variable to be declared before it is used. ' +
		'An identifier that resolves to no declaration in scope is an error.",' +
		'"suggested_fix":"Declare the variable before use, for example `name := value`, ' +
		'or fix the typo in its name.",' +
		'"doc_url":"https://github.com/vlang/v/blob/master/SKILL.md#E_CHECK_UNDEFINED_VAR",' +
		'"location":{"file":"${escaped_path}","line":2,"column":3}}'
	assert output == expected
}

fn test_json_error_locates_by_node_when_the_pos_is_empty() {
	root := os.join_path(os.vtmp_dir(), 'errors_json_node_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	source := 'fn main() {}\n'
	os.write_file(path, source) or { panic(err) }
	mut files := token.FileSet.new()
	mut file := files.add_file(path, source.len)
	file.index_lines(source)
	set_agent_errors(false)
	a := &flat.FlatAst{
		source_files: {
			1: file
		}
		nodes:        [
			flat.Node{
				pos: token.new_pos(1, source.index('main') or { panic('no main') })
			},
		]
	}
	// No position and no node: the message has no location.
	assert json_error('error:', 'lost', []string{}, a, flat.NodeId(-1), token.Pos{}) ==
		json_message('error:', 'lost', []string{})
	// The node position is used when the pos is empty.
	output := json_error('error:', 'node', []string{}, a, flat.NodeId(0), token.Pos{})
	relative := json_escape(relative_error_path(path))
	assert output.starts_with('{"file":"${relative}","line":1,"col":4,'), output
}

fn test_agent_json_error_locates_its_snippet() {
	set_agent_errors(false)
	set_json_output(false)
	defer {
		set_agent_errors(false)
		set_json_output(false)
	}
	root := os.join_path(os.vtmp_dir(), 'errors_agent_json_error_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	source := 'fn main() {\n\tx := 1\n}\n'
	os.write_file(path, source) or { panic(err) }
	mut files := token.FileSet.new()
	mut file := files.add_file(path, source.len)
	file.index_lines(source)
	a := &flat.FlatAst{
		source_files: {
			1: file
		}
	}
	offset := source.index('x :=') or { panic('no x') }
	pos := token.new_span(1, offset, offset + 1)
	set_agent_errors(true)
	output := json_error('error:', 'unused variable: `x`', []string{}, a, flat.NodeId(-1), pos)
	assert output.contains('"error_code":"E_CHECK_UNUSED"'), output
	assert output.contains('"context_snippet":"\\tx := 1"'), output
	location := '"location":{"file":"${json_escape(relative_error_path(path))}","line":2,"column":2}'
	assert output.contains(location), output
}

import os

const repl_dir = os.join_path(os.vtmp_dir(), 'vrepl_cd_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir_all(os.join_path(repl_dir, 'my folder'))!
}

fn testsuite_end() {
	os.rmdir_all(repl_dir) or {}
}

fn repl_shell(input string) string {
	mut p := os.new_process(@VEXE)
	p.set_args(['repl', '-replfolder', repl_dir])
	p.set_redirect_stdio_merged()
	p.run()
	p.stdin_write(input + '\nexit\n')
	p.stdin_close()
	output := p.stdout_slurp()
	p.wait()
	p.close()
	assert p.code == 0, output
	return output
}

fn test_shell_cd_quoted_directory() {
	output := repl_shell('!sh cd "my folder"\n!sh echo ok > marker')
	assert os.is_file(os.join_path(repl_dir, 'my folder', 'marker')), output
}

fn test_shell_cd_missing_path_keeps_session_alive() {
	output := repl_shell('!sh cd\n!sh echo continued')
	assert output.contains('usage: !sh cd DIRECTORY'), output
	assert output.contains('continued'), output
}

fn test_shell_cd_prefix_is_not_a_directory_change() {
	$if !windows {
		output := repl_shell('!sh cdprobe() { echo probe-ran; }; cdprobe')
		assert output.trim_space() == 'probe-ran', output
	}
}

fn test_shell_cd_invalid_arguments_keep_session_alive() {
	output := repl_shell('!sh cd extra folder\n!sh cd "unfinished\n!sh echo continued')
	assert output.contains('usage: !sh cd DIRECTORY'), output
	assert output.contains('failed'), output
	assert output.contains('continued'), output
}

fn test_input_preserves_literal_answer() {
	answer := r"it's me C:\tmp\name $user ${1 + 2}"
	output := repl_shell("name := os.input('name: ')\n" + answer + '\nname')
	assert output.trim_space() == answer, output
}

fn test_input_preserves_expression_after_prompt() {
	output := repl_shell("n := os.input('n: ').int()\n41\nn + 1")
	assert output.trim_space() == '42', output
}

fn test_input_with_quoted_parenthesis_and_multiple_answers() {
	output := repl_shell("println(os.input('first): ') + os.input('second: '))\na\nb")
	assert output.trim_space() == 'ab', output
}

fn test_input_raw_prompt_with_trailing_backslash() {
	output := repl_shell("name := os.input(r'C:\\')\nAlice\nname")
	assert output.trim_space() == 'Alice', output
}

fn test_input_call_text_in_comments_does_not_consume_a_line() {
	output := repl_shell("println('ok') // os.input('unused')\nprintln('next')")
	assert output.split_into_lines() == ['ok', 'next'], output
}

fn test_input_call_text_in_block_comments_is_ignored() {
	output := repl_shell("println('ok') /* os.input('unused') */\nprintln('next')")
	assert output.split_into_lines() == ['ok', 'next'], output
}

fn test_input_after_nested_block_comment() {
	output := repl_shell("println(/* outer /* inner */ os.input('unused') */ os.input('actual'))\nanswer")
	assert output.trim_space() == 'answer', output
}

fn test_repl_preserves_braces_in_double_quotes() {
	output := repl_shell('println("{a}")\nprintln("{")\nprintln("done")')
	assert output.trim_space().split_into_lines() == ['{a}', '{', 'done'], output
}

fn test_repl_methods_do_not_register_empty_function_names() {
	output := repl_shell('struct Point {}\nfn (p Point) hi() int { return 42 }\ndebug_repl\n1 + 1')
	assert output.contains('functions_name: []'), output
	assert output.trim_space().ends_with('2'), output
}

fn test_repl_strips_all_string_literals_for_expression_detection() {
	output := repl_shell([
		"'a' + ' word'.repeat(2) + ' for you'",
		'"a" + " if " + "x=y"',
		"r'C:\\' + ' for you'",
		"'\\'' + ' or '",
		"'\\\\' + ' as '",
		'"it\'s" + \' for \'',
		"'\${'for '}' + 'x'",
		"'\${if 1 < 2 { 1 } else { 2 }}'",
		"`'`.str() + ' for '",
		"'café' + ' for 日本語'",
	].join('\n'))
	assert output.trim_space().split_into_lines() == [
		'a word word for you',
		'a if x=y',
		'C:\\ for you',
		"' or ",
		'\\ as ',
		"it's for ",
		'for x',
		'1',
		"' for ",
		'café for 日本語',
	], output
}

fn test_repl_preserves_statements_with_matching_string_text() {
	output := repl_shell([
		"for x in ['for '] { println(x) }",
		"s := 'a' + ' for you'",
		's',
	].join('\n'))
	assert output.trim_space().split_into_lines() == [
		'for ',
		'a for you',
	], output
}

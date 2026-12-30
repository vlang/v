import os

const collapsed_enum_root = os.join_path(os.vtmp_dir(), 'v_collapsed_enum_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(collapsed_enum_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(collapsed_enum_root) or {}
}

const collapsed_enum_fixture = 'module ui2

pub enum MessageBoxStyle {
	info
	warning
	error
	question
}

pub enum MessageBoxButtons {
	ok
	ok_cancel
	yes_no
}

pub enum MessageBoxResult {
	ok
	cancel
	yes
	no
}

pub struct MessageBoxConfig {
pub:
	title   string
	text    string
	style   MessageBoxStyle   = .info
	buttons MessageBoxButtons = .ok
}

pub fn message_box(cfg MessageBoxConfig) MessageBoxResult {
	assert cfg.title == "title"
	assert cfg.text == "text"
	if cfg.style == .question && cfg.buttons == .yes_no {
		return .yes
	}
	return .no
}

pub fn question_style() MessageBoxStyle {
	return .question
}

pub fn wrong_style() MessageBoxButtons {
	return .yes_no
}
'

fn collapsed_enum_test_project(name string, extra_module_source string) string {
	root := os.join_path(collapsed_enum_root, name)
	os.mkdir_all(os.join_path(root, 'ui2')) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "collapsed_enum_test" }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'ui2', 'message_box.v'), collapsed_enum_fixture +
		extra_module_source) or { panic(err) }
	return root
}

fn test_collapsed_struct_enum_shorthand_uses_field_context() {
	root := collapsed_enum_test_project('valid', '
pub fn confirm(title string, text string) bool {
	return message_box(title: title, text: text, style: .question, buttons: .yes_no) == .yes
}
')
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, 'import ui2

fn main() {
	assert ui2.confirm("title", "text")
	assert ui2.message_box(title: "title", text: "text", style: .question, buttons: .yes_no) == .yes
	assert ui2.message_box(title: "title", text: "text", style: ((.question)), buttons: (.yes_no)) == .yes
	assert ui2.message_box(buttons: .yes_no, style: .question, text: "text", title: "title") == .yes
	assert ui2.message_box(title: "title", text: "text", style: ui2.MessageBoxStyle.question,
		buttons: ui2.MessageBoxButtons.yes_no) == .yes
	assert ui2.message_box(title: "title", text: "text", style: ui2.question_style(),
		buttons: .yes_no) == .yes
	assert ui2.message_box(ui2.MessageBoxConfig{
		title: "title"
		text: "text"
		style: .question
		buttons: .yes_no
	}) == .yes
}
') or { panic(err) }
	modes := ['', '-no-parallel']
	mut jobs := []thread os.Result{}
	for i, flags in modes {
		output := os.join_path(root, 'valid_${i}')
		jobs << spawn os.exec([@VEXE, '-gc', 'none', ...(os.split_args(flags) or { panic(err) }),
			'-o', output, 'run', main_path])
	}
	for i, result in jobs.wait() {
		flags := modes[i]
		assert result.exit_code == 0, 'flags=${flags}: ${result.output}'
	}
}

// Keep each invalid call in its own file so identical diagnostics cannot
// satisfy another case. Check the whole project once per mode on first use.
fn run_invalid_collapsed_enum_fields(modes []string) ! {
	root := collapsed_enum_test_project('invalid', '')
	mut calls := []string{}
	for name, expression in {
		'integer':           '0'
		'other_enum':        'ui2.MessageBoxButtons.yes_no'
		'other_enum_call':   'ui2.wrong_style()'
		'unknown_shorthand': '.missing'
	} {
		calls << 'reject_${name}()'
		os.write_file(os.join_path(root, '${name}.v'), 'import ui2

fn reject_${name}() {
	_ := ui2.message_box(title: "title", text: "text", style: ${expression},
		buttons: ui2.MessageBoxButtons.yes_no)
}
')!
	}
	os.write_file(os.join_path(root, 'main.v'), 'fn main() {\n${calls.join('\n')}\n}\n')!
	mut jobs := []thread os.Result{}
	for flags in modes {
		jobs << spawn os.exec([@VEXE, '-gc', 'none', ...os.split_args(flags)!, '-nocolor', '-check',
			root])
	}
	for i, result in jobs.wait() {
		assert result.exit_code != 0, 'flags=${modes[i]}: invalid enum fields were accepted'
		output := result.output.replace('${os.file_name(root)}.ui2.', 'ui2.')
		os.write_file(os.join_path(collapsed_enum_root, 'errors_${i}.txt'), output)!
	}
}

fn check_invalid_collapsed_enum_field(name string, diagnostic string) ! {
	modes := ['', '-no-parallel']
	if !os.is_dir(os.join_path(collapsed_enum_root, 'invalid')) {
		run_invalid_collapsed_enum_fields(modes)!
	}
	for i, flags in modes {
		output := os.read_file(os.join_path(collapsed_enum_root, 'errors_${i}.txt'))!
		assert output.split_into_lines().any(it.contains('${name}.v:') && it.contains(': error: ${diagnostic}')), '${name}, flags=${flags}: ${output}'
	}
}

fn test_collapsed_struct_enum_field_rejects_integer() {
	check_invalid_collapsed_enum_field('integer',
		'cannot assign to field `style`: expected `ui2.MessageBoxStyle`, not `int literal`')!
}

fn test_collapsed_struct_enum_field_rejects_other_enum() {
	check_invalid_collapsed_enum_field('other_enum',
		'cannot assign to field `style`: expected `ui2.MessageBoxStyle`, not `ui2.MessageBoxButtons`')!
}

fn test_collapsed_struct_enum_field_rejects_other_enum_call() {
	check_invalid_collapsed_enum_field('other_enum_call',
		'cannot assign to field `style`: expected `ui2.MessageBoxStyle`, not `ui2.MessageBoxButtons`')!
}

fn test_collapsed_struct_enum_field_rejects_unknown_shorthand() {
	check_invalid_collapsed_enum_field('unknown_shorthand',
		'unknown enum field `missing` for `ui2.MessageBoxStyle`')!
}

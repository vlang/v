// vtest build: tinyc && !musl? && !sanitized_job?
import os
import document as doc
import v.pref

// fn test_generate() {}
// fn test_generate_from_ast() {}
fn test_generate_with_pos_collects_variables_from_innermost_scope() {
	mod_dir := os.join_path(os.vtmp_dir(), 'vdoc_generate_with_pos_${os.getpid()}')
	os.rmdir_all(mod_dir) or {}
	os.mkdir_all(mod_dir)!
	defer {
		os.rmdir_all(mod_dir) or {}
	}
	source := 'module scope_test

fn inspect(argument string) {
	outer := 1
	if true {
		nested := "inside"
		_ = nested // nested cursor
	}
	_ = outer // function cursor
}
'
	file_path := os.join_path(mod_dir, 'scope_sample.v')
	os.write_file(file_path, source)!
	real_file_path := os.real_path(file_path)

	nested_pos := source.index('nested cursor') or { panic('missing nested cursor') }
	nested_doc := doc.generate_with_pos(mod_dir, 'scope_sample.v', nested_pos)!
	assert nested_doc.filename == real_file_path
	assert nested_doc.pos == nested_pos
	assert nested_doc.scoped_contents.keys() == ['nested']
	assert nested_doc.scoped_contents['nested']!.kind == .variable
	assert nested_doc.scoped_contents['nested']!.from_scope
	assert nested_doc.scoped_contents['nested']!.return_type == 'string'
	assert nested_doc.scoped_contents['nested']!.file_path == real_file_path

	function_pos := source.index('function cursor') or { panic('missing function cursor') }
	function_doc := doc.generate_with_pos(mod_dir, 'scope_sample.v', function_pos)!
	mut names := function_doc.scoped_contents.keys()
	names.sort()
	assert names == ['argument', 'outer']
	assert function_doc.scoped_contents['argument']!.return_type == 'string'
	assert function_doc.scoped_contents['outer']!.return_type == 'int'
}

fn test_generate_from_mod() {
	nested_mod_name := 'net.http.chunked'
	nested_mod_doc := doc.generate_from_mod(nested_mod_name, false, true) or {
		eprintln(err)
		assert false
		doc.Doc{}
	}
	assert nested_mod_doc.head.name == nested_mod_name
	assert nested_mod_doc.head.content == 'module ${nested_mod_name}'
	assert nested_mod_doc.contents.len == 3
	assert nested_mod_doc.contents['ChunkScanner'].children.len == 4
}

fn test_tags_with_flag_struct_attribute() {
	mod_name := 'gg'
	mod_doc := doc.generate_from_mod(mod_name, false, true) or {
		eprintln(err)
		assert false
		doc.Doc{}
	}
	assert mod_doc.head.name == mod_name

	mouse_buttons := mod_doc.contents['MouseButtons']!
	assert mouse_buttons.content == '@[flag]
pub enum MouseButtons {
	left
	right
	middle
}'
	assert mouse_buttons.attrs == {
		'flag': '@[flag]'
	}
	assert mouse_buttons.tags == ['@[flag]']

	end_options := mod_doc.contents['EndOptions']
	assert end_options.content == '@[params]
pub struct EndOptions {
pub:
	how EndEnum
}'
	assert end_options.attrs == {
		'params': '@[params]'
	}
	assert end_options.tags == ['@[params]']

	pipeline_container := mod_doc.contents['PipelineContainer']
	assert pipeline_container.content == "@[heap]
pub struct PipelineContainer {
pub mut:
	alpha    render.Pipeline
	add      render.Pipeline
	multiply render.Pipeline
	screen   render.Pipeline
	// font draws the text atlas: the same alpha blend as `alpha`, but with the
	// font shader that reads the r8 atlas's red channel as coverage.
	font render.Pipeline
}"
	assert pipeline_container.attrs == {
		'heap': '@[heap]'
	}
	assert pipeline_container.tags == ['@[heap]']
}

fn test_generated_enum_helpers_are_documented() {
	mod_doc := doc.generate_from_mod('gg', false, true) or {
		eprintln(err)
		assert false
		doc.Doc{}
	}

	mouse_buttons := mod_doc.contents['MouseButtons']!
	mouse_button_methods := mouse_buttons.children.filter(it.kind == .method)
	assert mouse_button_methods.map(it.name) == ['is_empty', 'has', 'all', 'set', 'set_all', 'clear',
		'clear_all', 'toggle']
	assert mouse_button_methods.map(it.content) == [
		'pub fn (e &MouseButtons) is_empty() bool',
		'pub fn (e &MouseButtons) has(flag MouseButtons) bool',
		'pub fn (e &MouseButtons) all(flag MouseButtons) bool',
		'pub fn (mut e MouseButtons) set(flag MouseButtons)',
		'pub fn (mut e MouseButtons) set_all()',
		'pub fn (mut e MouseButtons) clear(flag MouseButtons)',
		'pub fn (mut e MouseButtons) clear_all()',
		'pub fn (mut e MouseButtons) toggle(flag MouseButtons)',
	]
	assert mouse_button_methods.all(it.parent_name == 'MouseButtons' && it.comments.len == 1)

	mouse_buttons_from := mod_doc.contents['MouseButtons.from']!
	assert mouse_buttons_from.kind == .method
	assert mouse_buttons_from.content == 'pub fn MouseButtons.from[W](input W) !MouseButtons'
	assert mouse_buttons_from.pos == mouse_buttons.pos

	mouse_buttons_zero := mod_doc.contents['MouseButtons.zero']!
	assert mouse_buttons_zero.kind == .method
	assert mouse_buttons_zero.content == 'pub fn MouseButtons.zero() MouseButtons'

	// Enums without `@[flag]` only get `from`.
	end_enum := mod_doc.contents['EndEnum']!
	assert end_enum.children.filter(it.kind == .method).len == 0
	assert mod_doc.contents['EndEnum.from']!.content == 'pub fn EndEnum.from[W](input W) !EndEnum'
	assert 'EndEnum.zero' !in mod_doc.contents
}

fn test_merge_doc_comments_keeps_blockquotes_on_separate_lines() {
	comments := [
		doc.DocComment{
			text: '> **Note**\n> line one\n> line two'
		},
	]
	assert doc.merge_doc_comments(comments).trim_space() == '> **Note**\n> line one\n> line two'
}

fn test_merge_doc_comments_starts_a_list_after_text_on_a_new_line() {
	comments := [
		doc.DocComment{
			text: 'The fields are:\n- `a` is a\n- `b` is b\nSearch order:\n1. first\n2. second'
		},
	]
	assert doc.merge_doc_comments(comments).trim_space() == 'The fields are:\n- `a` is a\n- `b` is b\nSearch order:\n1. first\n2. second'
}

fn test_the_text_around_an_example_is_kept() {
	mod_dir := os.join_path(os.vtmp_dir(), 'vdoc_examples_text_${os.getpid()}')
	os.rmdir_all(mod_dir) or {}
	os.mkdir_all(mod_dir)!
	defer { os.rmdir_all(mod_dir) or {} }
	os.write_file(os.join_path(mod_dir, 'ex.v'), 'module ex

// first describes first.
// Example:
// ```v
// assert 1 == 1
// ```
// More text after the example.
pub fn first() {}

// second describes second.
// Example: assert 2 == 2
// More text after a one-line example.
pub fn second() {}

// third describes third.
// Example:
//   assert 3 == 3
// More text.
pub fn third() {}
')!
	mod_doc := doc.generate(mod_dir, true, true, .auto)!
	first := mod_doc.contents['first']!
	assert first.merge_comments_without_examples() == 'first describes first. More text after the example.'
	assert first.examples() == ['assert 1 == 1']
	second := mod_doc.contents['second']!
	assert second.merge_comments_without_examples() == 'second describes second. More text after a one-line example.'
	assert second.examples() == ['assert 2 == 2']
	// Without a code block after it, an `Example:` line is text, like the lines after it.
	third := mod_doc.contents['third']!
	assert third.merge_comments_without_examples() == 'third describes third. Example: assert 3 == 3 More text.'
	assert third.examples() == []
}

fn test_merge_doc_comments_preserves_readme_markdown() {
	readme := '# Description

`regex` is a small but powerful regular expression library,
written in pure V.

1. The basic atomic elements of this regex engine are the tokens.
   In a query string a simple character is a token.

> **Note**
> `regex` is *not* PCRE compatible.
'
	comments := [
		doc.DocComment{
			is_readme: true
			text:      readme
		},
	]
	assert doc.merge_doc_comments(comments) == readme
}

fn test_enum_comments_after_top_level_comptime_if_are_documented() {
	mod_dir := os.join_path(os.vtmp_dir(), 'vdoc_issue_23338_${os.getpid()}')
	os.rmdir_all(mod_dir) or {}
	os.mkdir_all(mod_dir)!
	defer {
		os.rmdir_all(mod_dir) or {}
	}
	os.write_file(os.join_path(mod_dir, 'issue_23338.v'), 'module issue_23338

\$if macos {
}

// Foo lorem ipsum foo.
pub enum Foo {
	foo
}

// Bar ipsum lorem bar.
pub enum Bar {
	bar
}
')!
	mod_doc := doc.generate(mod_dir, false, true, .auto) or {
		eprintln(err)
		assert false
		doc.Doc{}
	}
	assert mod_doc.contents['Foo']!.merge_comments_without_examples() == 'Foo lorem ipsum foo.'
	assert mod_doc.contents['Bar']!.merge_comments_without_examples() == 'Bar ipsum lorem bar.'
}

fn test_module_comments_after_top_level_comptime_if_stay_on_module() {
	mod_dir := os.join_path(os.vtmp_dir(), 'vdoc_issue_23338_module_${os.getpid()}')
	os.rmdir_all(mod_dir) or {}
	os.mkdir_all(mod_dir)!
	defer {
		os.rmdir_all(mod_dir) or {}
	}
	os.write_file(os.join_path(mod_dir, 'issue_23338.v'), 'module issue_23338

\$if macos {
}

// `issue_23338` module overview.

pub fn foo() {}
')!
	mod_doc := doc.generate(mod_dir, false, true, .auto) or {
		eprintln(err)
		assert false
		doc.Doc{}
	}
	assert mod_doc.head.merge_comments_without_examples() == '`issue_23338` module overview.'
	assert mod_doc.contents['foo']!.comments.len == 0
}

fn test_generate_with_symbol_filter_resolves_methods_and_reports_unknown_symbols() {
	mod_dir := os.join_path(os.vtmp_dir(), 'vdoc_symbol_filter_${os.getpid()}')
	os.rmdir_all(mod_dir) or {}
	os.mkdir_all(mod_dir)!
	defer {
		os.rmdir_all(mod_dir) or {}
	}
	os.write_file(os.join_path(mod_dir, 'main.v'), 'module symbol_filter

pub struct File {
pub mut:
	fd int
}

// read reads from the file.
pub fn (mut f File) read() int {
	return f.fd
}

// top_level does something.
pub fn top_level() {}

pub const max_items = 10
')!
	qualified := doc.generate(mod_dir, true, true, .auto, 'File.read')!
	assert 'File' in qualified.contents
	assert qualified.contents['File'].children.map(it.name) == ['read']
	short := doc.generate(mod_dir, true, true, .auto, 'read')!
	assert short.contents['File'].children.map(it.name) == ['read']
	// A constant is selected by the name it declares, not by the `Constants` group.
	constant := doc.generate(mod_dir, true, true, .auto, 'max_items')!
	assert 'Constants' in constant.contents
	assert constant.contents['Constants'].children.len == 1
	mut unknown_error := ''
	doc.generate(mod_dir, true, true, .auto, 'File.missing') or { unknown_error = err.msg() }
	assert unknown_error.contains('`File.missing` symbol in module `symbol_filter` not found')
}

fn test_generate_uses_only_sources_for_the_selected_platform() {
	mod_dir := os.join_path(os.vtmp_dir(), 'vdoc_platform_files_${os.getpid()}')
	os.rmdir_all(mod_dir) or {}
	os.mkdir_all(mod_dir)!
	defer {
		os.rmdir_all(mod_dir) or {}
	}
	host_os := pref.host_os_name()
	foreign_os := if host_os == 'windows' { 'linux' } else { 'windows' }
	os.write_file(os.join_path(mod_dir, 'common.v'), 'module platform_files\n\npub fn common() {}\n')!
	os.write_file(os.join_path(mod_dir, 'host_${host_os}.c.v'), 'module platform_files\n\npub fn host_specific() {}\n')!
	os.write_file(os.join_path(mod_dir, 'foreign_${foreign_os}.c.v'), 'module platform_files\n\npub fn foreign_specific() {}\n')!
	os.write_file(os.join_path(mod_dir, 'backend.js.v'), 'module platform_files\n\npub fn js_specific() {}\n')!
	os.write_file(os.join_path(mod_dir, 'backend.native.v'), 'module platform_files\n\npub fn native_specific() {}\n')!
	mod_doc := doc.generate(mod_dir, true, false, .auto)!
	assert 'common' in mod_doc.contents
	assert 'host_specific' in mod_doc.contents
	assert 'foreign_specific' !in mod_doc.contents
	assert 'js_specific' !in mod_doc.contents
	assert 'native_specific' !in mod_doc.contents
}

fn test_symbol_filter_distinguishes_constants_type_from_constant_groups() {
	mod_dir := os.join_path(os.vtmp_dir(), 'vdoc_constants_filter_${os.getpid()}')
	os.mkdir_all(mod_dir)!
	defer { os.rmdir_all(mod_dir) or {} }
	os.write_file(os.join_path(mod_dir, 'main.v'), 'module symbols

pub struct Constants {}
pub fn (c Constants) read() int { return 1 }
')!
	method := doc.generate(mod_dir, true, true, .auto, 'Constants.read')!
	assert method.contents['Constants'].children.map(it.name) == ['read']
}

fn test_symbol_filter_validates_platform_constants_before_grouping() {
	mod_dir := os.join_path(os.vtmp_dir(), 'vdoc_platform_filter_${os.getpid()}')
	os.mkdir_all(mod_dir)!
	defer { os.rmdir_all(mod_dir) or {} }
	os.write_file(os.join_path(mod_dir, 'values_windows.v'), 'module symbols

pub const first_value = 1
pub const second_value = 2
')!
	values := doc.generate(mod_dir, true, true, .cross, 'first_value', 'second_value')!
	assert values.contents['Constants'].children[0].content.contains('second_value')
}

fn test_bodyless_functions_and_methods() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_bodyless_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'sample.c.v'), 'module sample

pub struct Demo {}

pub fn (d Demo) view(x int) string // method
fn C.external(int) int
pub fn external(y int) string')!
	d := doc.generate(dir, false, true, .auto, 'Demo.view', 'external')!
	method := d.contents['Demo']!.children.first()
	assert method.name == 'view'
	assert method.return_type == 'string'
	assert method.content == 'pub fn (d Demo) view(x int) string'
	external := d.contents['external']!
	assert external.return_type == 'string'
	assert external.content == 'pub fn external(y int) string'
	all := doc.generate(dir, false, true, .auto)!
	assert all.contents.len == 2
}

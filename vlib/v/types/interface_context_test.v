module types

import os

fn test_interface_context_preserves_mutability_checks() {
	root := os.join_path(os.vtmp_dir(), 'v3_interface_context_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	prefix := 'interface Layout { mut: id int }
interface Widget { mut: id int }
struct Item { mut: id int }
fn (w Widget) alias() Widget { return w }
fn (mut w Widget) change() { w.id = 42 }
'
	cases := [
		'l := Layout(Item{id: 1}); mut w := mut l as Widget; w.id = 2',
		'l := Layout(Item{id: 1}); if l is Item { mut w := Widget(l).alias(); w.id = 42 }',
		'l := Layout(Item{id: 1}); if l is Item { Widget(l).change() }',
		'mut l := Layout(Item{id: 1}); if l is Item { println(l.id) }',
		'mut l := Layout(Item{id: 1}); if l is Item && l.id > 0 { println(l.id) }',
		'mut l := Layout(Item{id: 1}); if !(l is Item) || false {} else { println(l.id) }',
		'mut l := Layout(Item{id: 1}); if l !is Item {} else { println(l.id) }',
		'mut l := Layout(Item{id: 1}); if l !is Item { return }; println(l.id)',
		'mut l := Layout(Item{id: 1}); if !(l is Item) { panic("unexpected") }; println(l.id)',
	]
	mut calls := []string{cap: cases.len}
	for i, body in cases {
		path := os.join_path(root, 'invalid_${i}.v')
		os.write_file(path, 'module main\nfn check_interface_${i}() { ${body} }\n')!
		calls << 'check_interface_${i}()'
	}
	os.write_file(os.join_path(root, 'main.v'), prefix + 'fn main() {\n' + calls.join('\n') +
		'\n}\n')!
	result := os.exec([@VEXE, '-nocolor', '-check', root])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
	for i, body in cases {
		errors := diagnostics.filter(it.contains('invalid_${i}.v:'))
		// A narrowed struct reference reaches the mutable receiver check directly.
		mut_receiver_error := body.contains('Widget(l).change()')
			&& errors.any(it.contains('cannot pass expression as `mut`'))
		assert errors.any(it.contains('immutable') || it.contains('smart casting'))
			|| mut_receiver_error, '${body}\n${result.output}'
	}
}

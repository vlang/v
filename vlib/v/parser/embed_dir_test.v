module parser

import os
import v.flat
import v.pref

fn parse_embed_probe(source string) Parser {
	mut p := Parser.new(pref.new_preferences())
	_ := p.parse_text(os.join_path(@DIR, 'probe.v'), source)
	return p
}

fn embedded_fs_nodes(a &flat.FlatAst) []flat.NodeId {
	mut ids := []flat.NodeId{}
	typ := flat.source_type_id('embed_file.EmbeddedFS')
	for i in 0 .. a.nodes.len {
		node := a.nodes[i]
		if node.kind == .struct_init && node.source_value_id() == typ {
			ids << flat.NodeId(i)
		}
	}
	return ids
}

fn embedded_fs_file_count(a &flat.FlatAst, id flat.NodeId) int {
	node := a.node(id)
	for i in 0 .. node.children_count {
		field := a.child_node(node, i)
		if field.kind == .field_init && field.value == 'files' && field.children_count > 0 {
			return int(a.child_node(field, 0).children_count)
		}
	}
	return -1
}

fn embedded_fs_root(a &flat.FlatAst, id flat.NodeId) string {
	node := a.node(id)
	for i in 0 .. node.children_count {
		field := a.child_node(node, i)
		if field.kind == .field_init && field.value == 'root' && field.children_count > 0 {
			value := a.child_node(field, 0)
			if value.kind == .string_literal {
				return value.value
			}
		}
	}
	return ''
}

fn test_embed_dir_expands_a_directory() {
	p := parse_embed_probe('module main
fn main() {
	x := \$embed_dir("testdata/embed_dir_fixture")
	_ = x
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	nodes := embedded_fs_nodes(p.a)
	assert nodes.len == 1
	assert embedded_fs_file_count(p.a, nodes[0]) == 3
}

fn test_embed_dir_all_includes_hidden_files() {
	p := parse_embed_probe('module main
fn main() {
	x := \$embed_dir("testdata/embed_dir_fixture", all)
	_ = x
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	nodes := embedded_fs_nodes(p.a)
	assert nodes.len == 1
	assert embedded_fs_file_count(p.a, nodes[0]) == 4
}

fn test_embed_files_matches_recursive_globs() {
	p := parse_embed_probe('module main
fn main() {
	x := \$embed_files("testdata/embed_dir_fixture/**/*.txt")
	_ = x
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	nodes := embedded_fs_nodes(p.a)
	assert nodes.len == 1
	// one.txt and sub/three.txt; the hidden file is skipped.
	assert embedded_fs_file_count(p.a, nodes[0]) == 2
	assert embedded_fs_root(p.a, nodes[0]) == 'testdata/embed_dir_fixture'
}

fn test_embed_dir_reports_a_missing_directory() {
	p := parse_embed_probe('module main
fn main() {
	x := \$embed_dir("testdata/no_such_directory")
	_ = x
}
')
	assert p.diagnostics.any(it.message.contains('not a directory')), p.diagnostics.str()
}

fn test_embed_files_reports_a_pattern_without_matches() {
	p := parse_embed_probe('module main
fn main() {
	x := \$embed_files("testdata/embed_dir_fixture/**/*.nothing")
	_ = x
}
')
	assert p.diagnostics.any(it.message.contains('no files match')), p.diagnostics.str()
}

fn test_embed_dir_reports_an_unknown_compression() {
	p := parse_embed_probe('module main
fn main() {
	x := \$embed_dir("testdata/embed_dir_fixture", .bogus)
	_ = x
}
')
	mut found := false
	for node in p.a.nodes {
		if node.kind == .directive && node.value == 'embed_invalid_compression:bogus' {
			found = true
		}
	}
	assert found
}

fn test_embed_dir_in_fmt_mode_does_not_read_the_directory() {
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	mut p := Parser.new(prefs)
	_ := p.parse_text(os.join_path(@DIR, 'probe.v'), 'module main
fn main() {
	x := \$embed_dir("testdata/no_such_directory")
	_ = x
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

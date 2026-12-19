module parser

import os
import v.flat
import v.pref

// TmplParseResult is what a template fixture parse exposes to the assertions: the
// callee of every call in the resulting AST, the recorded diagnostic messages and
// the number of unreplaced `.veb_template` placeholders (meaningful for the
// in-place lowering paths; other paths leave the original placeholder as an orphan).
struct TmplParseResult {
	callees             []string
	messages            []string
	leaked_placeholders int
}

fn parse_tmpl_fixture(name string, template_name string, template_content string, source string) TmplParseResult {
	root := os.join_path(os.vtmp_dir(), 'v3_tmpl_escaper_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	if template_name.len > 0 {
		os.write_file(os.join_path(root, template_name), template_content) or { panic(err) }
	}
	source_path := os.join_path(root, 'main.v')
	os.write_file(source_path, source) or { panic(err) }
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_file(source_path)
	return TmplParseResult{
		callees:             tmpl_call_callee_names(a)
		messages:            p.diagnostics.map(it.message)
		leaked_placeholders: a.nodes.filter(it.kind == .veb_template && !it.is_veb_template_input()).len
	}
}

// tmpl_call_callee_names collects the readable callee of every call in the AST:
// `name` for a plain function, `module.name` for a qualified one.
fn tmpl_call_callee_names(a &flat.FlatAst) []string {
	mut names := []string{}
	for node in a.nodes {
		if node.kind != .call || node.children_count == 0 {
			continue
		}
		callee := a.nodes[int(a.child(&node, 0))]
		mut name := ''
		if callee.kind == .ident {
			name = callee.value
		} else if callee.kind == .selector && callee.children_count > 0 {
			base := a.nodes[int(a.child(&callee, 0))]
			name = '${base.value}.${callee.value}'
		}
		if name.len > 0 && name !in names {
			names << name
		}
	}
	return names
}

fn test_tmpl_custom_escaper_wraps_interpolations() {
	res := parse_tmpl_fixture('custom', 'page.txt', 'Hi @{name}\n',
		"module main\n\nfn shout(s string) string {\n\treturn s.to_upper()\n}\n\nfn render(name string) string {\n\treturn \$tmpl('page.txt', shout)\n}\n")
	assert res.messages.len == 0, res.messages.str()
	assert 'shout' in res.callees
	assert 'veb.filter_html' !in res.callees
}

fn test_tmpl_without_escaper_leaves_interpolations_unwrapped() {
	res := parse_tmpl_fixture('none', 'page.txt', 'Hi @{name}\n',
		"module main\n\nfn render(name string) string {\n\treturn \$tmpl('page.txt')\n}\n")
	assert res.messages.len == 0, res.messages.str()
	assert 'veb.filter_html' !in res.callees
	assert 'shout' !in res.callees
}

fn test_tmpl_accepts_qualified_escaper() {
	res := parse_tmpl_fixture('qualified', 'page.txt', '@{name}\n',
		"module main\n\nfn render(name string) string {\n\treturn \$tmpl('page.txt', veb.filter_html)\n}\n")
	assert res.messages.len == 0, res.messages.str()
	assert 'veb.filter_html' in res.callees
}

fn test_tmpl_escaper_must_be_a_function_reference() {
	res := parse_tmpl_fixture('invalid', 'page.txt', '@{name}\n',
		"module main\n\nfn render(name string) string {\n\ta := \$tmpl('page.txt', 42)\n\tb := \$tmpl('page.txt', 'shout')\n\tc := \$tmpl('page.txt', shout())\n\treturn a + b + c\n}\n")
	escaper_errors := res.messages.filter(it.contains('escaper must be a compile-time function reference'))
	assert escaper_errors.len == 3, res.messages.str()
}

fn test_tmpl_escaper_argument_must_not_be_empty() {
	res := parse_tmpl_fixture('empty', 'page.txt', '@{name}\n',
		"module main\n\nfn render(name string) string {\n\treturn \$tmpl('page.txt', )\n}\n")
	assert res.messages.any(it.contains('escaper argument expected after `,`')), res.messages.str()
}

fn test_veb_html_keeps_filter_html_and_translation_shorthand() {
	res := parse_tmpl_fixture('veb', 'page.html', '%title @{name}\n',
		"module main\n\nstruct Context {}\nstruct Result {}\n\nfn (ctx &Context) html(s string) Result {\n\treturn Result{}\n}\n\nfn handler(mut ctx Context) Result {\n\treturn \$veb.html('page.html')\n}\n")
	assert res.messages.len == 0, res.messages.str()
	assert 'veb.filter_html' in res.callees
	assert 'veb.tr' in res.callees
	assert 'ctx.html' in res.callees
}

fn test_tmpl_does_not_expand_veb_translation_shorthand() {
	res := parse_tmpl_fixture('no_tr', 'page.html', '%title\n',
		"module main\n\nfn render() string {\n\treturn \$tmpl('page.html')\n}\n")
	assert res.messages.len == 0, res.messages.str()
	assert 'veb.tr' !in res.callees
}

// A template in a short-circuited operand is lowered as an inline closure; the
// escaper must survive that path too, and no placeholder may leak.
fn test_tmpl_escaper_in_short_circuit_is_lowered() {
	res := parse_tmpl_fixture('short_circuit', 'page.txt', '@{name}\n',
		"module main\n\nfn shout(s string) string {\n\treturn s.to_upper()\n}\n\nfn render(ok bool, name string) bool {\n\treturn ok && \$tmpl('page.txt', shout).len > 0\n}\n")
	assert res.messages.len == 0, res.messages.str()
	assert 'shout' in res.callees
	assert res.leaked_placeholders == 0
}

// A template bound to a local goes through the assignment lowering; the escaper
// must be applied there too. (The original placeholder node stays in the
// append-only node array as an orphan, so only the generated call is asserted.)
fn test_tmpl_escaper_in_assignment_is_lowered() {
	res := parse_tmpl_fixture('assign', 'page.txt', '@{name}\n',
		"module main\n\nfn shout(s string) string {\n\treturn s.to_upper()\n}\n\nfn render(name string) string {\n\tpage := \$tmpl('page.txt', shout)\n\treturn page\n}\n")
	assert res.messages.len == 0, res.messages.str()
	assert 'shout' in res.callees
}

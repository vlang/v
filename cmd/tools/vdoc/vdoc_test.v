// vtest retry: 2
// vtest build: !windows
module main

import os
import arrays
import document as doc
import encoding.utf8
import json2
import x.markdown
import term

const vexe_path = @VEXE
const vdoc_exe = os.executable()
const tpath = os.join_path(os.vtmp_dir(), 'vod_test_module')

fn testsuite_begin() {
	// The CLI fixtures can run the vdoc code already linked into this suite.
	// Run it before setting up the suite directory so the child inherits the
	// caller's fixtures and working directory.
	if os.args.len > 1 && os.args[1] == 'doc' {
		main()
		exit(0)
	}
	os.setenv('VEXE', vexe_path, true)
	os.rmdir_all(tpath) or {}
	os.mkdir_all(tpath)!
	os.chdir(tpath)!
}

fn testsuite_end() {
	os.rmdir_all(tpath) or {}
}

fn test_trim_doc_node_description() {
	mod := 'foo'
	mut readme := '## Description

`foo` is a module that provides tools and utility functions to assist in working with bar.
It also assists with composing and testing baz.'
	expected := 'is a module that provides tools and utility functions to assist in working with'
	res := trim_doc_node_description(mod, readme).trim_space()
	assert res == expected

	readme = '# Foo
`foo` is a module that provides tools and utility functions to assist in working with bar.
It also assists with composing and testing baz.'
	res2 := trim_doc_node_description(mod, readme).trim_space()
	assert res2 == res
	// A description is cut after 80 characters, not in the middle of a multi-byte character.
	long := 'This module implements a FNV-1a hash. (see https://en.wikipedia.org/wiki/Fowler–Noll–Vo)'
	cut := trim_doc_node_description(mod, long)
	assert cut.runes().len == 80
	assert cut.ends_with('Fowler–')
	assert utf8.validate_str(cut)
	// It is in a JS string, so its quotes and backslashes are escaped.
	assert trim_doc_node_description(mod, 'sep is "/" or "\\" on Windows') == 'sep is \\"/\\" or \\"\\\\\\" on Windows'
}

fn test_the_search_has_no_results_without_a_section() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_search_links_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(os.join_path(dir, 'src', 'a'))!
	defer { os.rmdir_all(dir) or {} }
	// The private type has no section, unlike its public method.
	os.write_file(os.join_path(dir, 'src', 'a', 'a.v'), 'module a\n\nstruct priv {}\n\n// run runs.\npub fn (p priv) run() {}\n\n// Pub is public.\npub struct Pub {}\n')!
	out := os.join_path(dir, 'html')
	res := os.exec_opt([vdoc_exe, 'doc', '-f', 'html', '-m', '-o', out, os.join_path(dir, 'src')])!
	assert res.exit_code == 0, res.output
	index := os.read_file(os.join_path(out, 'search_index.js'))!
	assert !index.contains('"priv"'), index
	assert index.contains('.html#priv.run"'), index
	// Each result links to a section of its page.
	links := index.all_after('var searchData').split('","').filter(it.contains('.html#'))
	assert links.len == 2, index
	for link in links {
		page := os.read_file(os.join_path(out, link.all_before('#')))!
		assert page.contains('id="${link.all_after('#')}"'), link
	}
}

fn test_html_shell_has_navigation_and_admonitions() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_shell_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(os.join_path(dir, 'src', 'a'))!
	os.mkdir_all(os.join_path(dir, 'src', 'b'))!
	defer {
		os.rmdir_all(dir) or {}
	}
	// A manifest fixes the module root independently of the test runner's temporary path.
	os.write_file(os.join_path(dir, 'v.mod'), 'Module { name: "shell" }\n')!
	a_source := '// A module.\n//\n// ::: tip Remember\n// Use `v doc`.\n// :::\nmodule a\n\n// run runs.\npub fn run() {}\n'
	os.write_file(os.join_path(dir, 'src', 'a', 'a.v'), a_source)!
	description := 'b'.repeat(159) + '界'
	os.write_file(os.join_path(dir, 'src', 'b', 'b.v'), '// ${description}extra\nmodule b\n\n// stop stops.\npub fn stop() {}\n')!
	out := os.join_path(dir, 'html')
	mut args := [vdoc_exe, 'doc', '-f', 'html', '-m', '-o', out, os.join_path(dir, 'src')]
	if theme := os.getenv_opt('VDOCTHEME') {
		args << ['-theme-dir', theme]
	}
	res := os.exec_opt(args)!
	assert res.exit_code == 0, res.output
	a_html := os.read_file(os.join_path(out, 'a.html'))!
	assert a_html.contains('<nav class="doc-pager"'), a_html
	assert a_html.contains('<meta name="description" content="A module.'), a_html
	assert a_html.contains('<div class="admonition tip">'), a_html
	assert a_html.contains('<p class="admonition-title">Remember</p>'), a_html
	assert a_html.contains('href="./b.html"'), a_html
	b_html := os.read_file(os.join_path(out, 'b.html'))!
	assert b_html.contains('<meta name="description" content="${description}"')
	assert utf8.validate_str(b_html)
	assert b_html.contains('href="./a.html"'), b_html
}

fn test_a_page_links_to_each_module_once() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_module_links_${os.getpid()}')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'src')
	os.mkdir_all(src)!
	os.write_file(os.join_path(dir, 'v.mod'), 'Module { name: "links" }\n')!
	// The two programs have the same module name, and so the same page.
	for folder, mod in {
		'alib':  'alib'
		'prog1': 'main'
		'prog2': 'main'
		'zlib':  'zlib'
	} {
		os.mkdir_all(os.join_path(src, folder))!
		os.write_file(os.join_path(src, folder, '${folder}.v'), '// ${folder} is documented.\nmodule ${mod}\n\n// run runs.\npub fn run() {}\n')!
	}
	out := os.join_path(dir, 'html')
	res := os.exec_opt([vdoc_exe, 'doc', '-f', 'html', '-m', '-o', out, src])!
	assert res.exit_code == 0, res.output
	alib := os.read_file(os.join_path(out, 'alib.html'))!
	// One link in the menu, and one to the next module.
	assert alib.count('href="./main.html"') == 2, alib
	assert alib.count('href="./zlib.html"') == 1, alib
	main_page := os.read_file(os.join_path(out, 'main.html'))!
	pager := main_page.all_after('<nav class="doc-pager"').all_before('</nav>')
	assert pager.contains('href="./alib.html"') && pager.contains('href="./zlib.html"'), pager
	assert !pager.contains('main.html'), pager
}

fn test_single_module_html_refreshes_only_unmodified_theme_assets() {
	dir := os.join_path(tpath, 'theme_refresh')
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'src')
	out := os.join_path(dir, 'out')
	theme := os.join_path(dir, 'theme')
	os.mkdir_all(src)!
	os.mkdir_all(out)!
	os.write_file(os.join_path(src, 'a.v'), '// A module.\nmodule a\n')!
	os.cp_all(default_theme, theme, false)!
	os.write_file(os.join_path(out, 'normalize.css'), 'user stylesheet')!
	os.exec_opt([vdoc_exe, 'doc', '-f', 'html', '-o', out, src])!
	os.write_file(os.join_path(out, 'dark-mode.js'), 'local edits')!
	for name in css_js_assets {
		os.write_file(os.join_path(theme, name), '/* new ${name} */')!
	}
	os.exec_opt([vdoc_exe, 'doc', '-f', 'html', '-theme-dir', theme, '-o', out, src])!
	assert os.read_file(os.join_path(out, 'doc.css'))! == '/* new doc.css */'
	assert os.read_file(os.join_path(out, 'doc.js'))! == '/* new doc.js */'
	assert os.read_file(os.join_path(out, 'normalize.css'))! == 'user stylesheet'
	assert os.read_file(os.join_path(out, 'dark-mode.js'))! == 'local edits'
}

fn test_single_module_output_file_keeps_its_name_and_parent() {
	dir := os.join_path(tpath, 'named_output')
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'src')
	os.mkdir_all(src)!
	os.write_file(os.join_path(src, 'a.v'), '// A module.\nmodule a\n\npub fn run() {}\n')!
	out := os.join_path(dir, 'nested')
	page := os.join_path(out, 'custom.html')
	os.exec_opt([vdoc_exe, 'doc', '-o', page, src])!
	assert os.is_file(page)
	assert os.is_file(os.join_path(out, 'doc.css'))
	index := os.read_file(os.join_path(out, 'search_index.js'))!
	assert index.contains('custom.html#run'), index
	assert !os.exists(os.join_path(out, 'a.html'))
	os.exec_opt([vdoc_exe, 'doc', '-inline-assets', '-o', page, src])!
	theme := os.join_path(dir, 'theme')
	os.cp_all(default_theme, theme, false)!
	os.write_file(os.join_path(theme, 'doc.css'), '/* refreshed */')!
	os.exec_opt([vdoc_exe, 'doc', '-theme-dir', theme, '-o', page, src])!
	assert os.read_file(os.join_path(out, 'doc.css'))! == '/* refreshed */'
	for name in ['search_index.js', 'favicon.ico', 'fonts/OFL.txt'] {
		os.write_file(os.join_path(out, name), 'unrelated')!
	}
	os.write_file(page, 'old page')!
	os.exec_opt([vdoc_exe, 'doc', '-f', 'html', '-o', page, src])!
	assert os.read_file(page)!.contains('id="run"')
	for name in ['search_index.js', 'favicon.ico', 'fonts/OFL.txt'] {
		assert os.read_file(os.join_path(out, name))! == 'unrelated'
	}
	// An existing directory keeps its meaning even with a format extension.
	folder := os.join_path(dir, 'docs.md')
	os.mkdir_all(folder)!
	os.exec_opt([vdoc_exe, 'doc', '-o', folder, src])!
	assert os.is_file(os.join_path(folder, 'a.md'))
}

fn test_the_fonts_are_in_the_output() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_fonts_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'a.v'), '// A module.\nmodule a\n')!
	out := os.join_path(dir, 'out')
	inlined := os.join_path(dir, 'inlined')
	os.mkdir_all(out)!
	os.mkdir_all(inlined)!
	res := os.exec_opt([vdoc_exe, 'doc', '-f', 'html', '-o', out, dir])!
	assert res.exit_code == 0, res.output
	css := os.read_file(os.join_path(out, 'doc.css'))!
	links := css.split("url('")[1..].map(it.all_before("'"))
	assert links.len > 0
	for link in links {
		assert os.read_bytes(os.join_path(out, link))!.bytestr().starts_with('wOF2'), link
	}
	assert os.exists(os.join_path(out, 'fonts', 'OFL.txt'))
	assert !os.read_file(os.join_path(out, 'a.html'))!.contains('fonts.googleapis.com')

	inline_res := os.exec_opt([vdoc_exe, 'doc', '-f', 'html', '-inline-assets', '-o', inlined,
		dir])!
	assert inline_res.exit_code == 0, inline_res.output
	page := os.read_file(os.join_path(inlined, 'a.html'))!
	assert page.count('url(data:font/woff2;base64,') == links.len
	assert !page.contains("url('fonts/")
	assert !os.exists(os.join_path(inlined, 'fonts'))
}

fn test_ignore_rules() {
	os.write_file('.vdocignore', ['pattern1', 'pattern2', '/path1'].join_lines())!
	os.mkdir('subdir')!
	os.write_file(os.join_path('subdir', '.vdocignore'), ['pattern3', '/path2'].join_lines())!
	rules := IgnoreRules.get('.')
	assert rules.patterns['.'] == ['pattern1', 'pattern2']
	assert rules.patterns['./subdir'] == ['pattern3']
	assert rules.paths == {
		'./path1':        true
		'./subdir/path2': true
	}
}

fn test_get_module_list() {
	// For information on leading slash rules, refer to the comments in `IgnoreRules.get`.
	ignore_rules := ['bravo', '/echo', '/foxtrot/golf', 'hotel.v/', 'india/juliett']
	os.write_file('.vdocignore', ignore_rules.join_lines())!

	/* Create some submodules.
	Modules inside `testdata` and `tests` directories and modules that
	only contain `_test.v` files should be ignored by default. */
	// Modules NOT to ignore.
	submodules_no_ignore := [
		'alpha',
		'alpha_bravo', // test `bravo`
		'bravo_charly', // test `bravo`
		'charly',
		'charly/alpha',
		'charly/delta', // test `delta` in separate ignore file in `alpha`
		'charly/echo', // test `/echo`
		'charly/foxtrot/golf', // test `/foxtrot/golf`
		'foxtrot',
		'golf',
		'hotel', // will include a `hotel.v` file, whose pattern is in the ignore list with a trailing slash
	]
	// Modules TO ignore.
	submodules_to_ignore := [
		'alpha/bravo', // test `bravo`
		'alpha/delta', // test `delta` in separate ignore file
		'alpha/india/juliett/kilo', // test `india/juliett`
		'bravo', // test `bravo`
		'echo', // test `/echo`
		'foxtrot/golf', // test `/foxtrot/golf`
		'hotel.v', // test `hotel.v/`
		'tests', // test default
		'testdata', // test default
		'testdata/foxtrot', // test default
	]
	for p in arrays.append(submodules_no_ignore, submodules_to_ignore) {
		os.mkdir_all(p)!
		mod_name := p.all_after_last('/')
		os.write_file(os.join_path(p, '${mod_name}.v'), 'module ${mod_name}')!
	}
	// Create a module that only contains a `_test.v` file.
	os.mkdir('delta')!
	os.write_file(os.join_path('delta', 'delta_test.v'), 'module delta')!
	// Add a `.vdocignore` file to a submodule.
	os.write_file(os.join_path('alpha', '.vdocignore'), 'delta\n')!

	mod_list := get_modules(tpath)
	// dump(mod_list)
	assert mod_list.len == submodules_no_ignore.len
	for m in submodules_no_ignore.map(os.join_path(tpath, it)) {
		assert m in mod_list
	}
	for m in submodules_to_ignore.map(os.join_path(tpath, it)) {
		assert m !in mod_list
	}
	// `delta` only contains a `_test.v` file.
	assert !mod_list.any(it.contains(os.join_path(tpath, 'delta')))
}

fn test_vlib_builtin_docs_exclude_alternative_runtimes() {
	root := os.join_path(tpath, 'builtin_docs', 'vlib')
	builtin_dir := os.join_path(root, 'builtin')
	os.mkdir_all(builtin_dir)!
	os.cp(os.join_path(os.dir(vexe_path), 'vlib', '.vdocignore'), os.join_path(root, '.vdocignore'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'vlib_docs' }\n")!
	os.write_file(os.join_path(builtin_dir, 'builtin.v'), 'module builtin\n\npub fn builtin_api() {}\n')!
	// Use every alternative runtime in vlib, including newly added bare targets.
	for entry in os.ls(os.join_path(os.dir(vexe_path), 'vlib', 'builtin'))! {
		if !entry.ends_with('_bare') && entry !in ['js', 'wasm'] {
			continue
		}
		runtime_dir := os.join_path(builtin_dir, entry)
		os.mkdir_all(runtime_dir)!
		os.write_file(os.join_path(runtime_dir, 'runtime.v'), 'module builtin\n\npub fn runtime_api() {}\n')!
	}
	mut expected := [builtin_dir]
	for name in ['closure', 'overflow', 'wchar'] {
		module_dir := os.join_path(builtin_dir, name)
		os.mkdir_all(module_dir)!
		os.write_file(os.join_path(module_dir, 'module.v'), 'module ${name}\n\npub fn public_api() {}\n')!
		expected << module_dir
	}
	assert get_modules(root) == expected
	output := os.join_path(tpath, 'builtin_docs', 'output')
	os.exec_opt([vdoc_exe, 'doc', '-m', '-f', 'html', '-os', 'cross', '-no-timestamp', '-o', output,
		root])!
	html := os.read_file(os.join_path(output, 'builtin.html'))!
	assert html.contains('id="builtin_api"')
	assert !html.contains('runtime_api')
	for name in ['closure', 'overflow', 'wchar'] {
		assert os.exists(os.join_path(output, 'builtin.${name}.html'))
	}
}

fn test_html_highlight_escapes_html_tokens() {
	code := 'fn main() {
	// <h1>owned</h1>
	assert 1 < 2
}'
	highlighted := html_highlight(code)
	assert highlighted.contains('// &lt;h1&gt;owned&lt;/h1&gt;')
	assert !highlighted.contains('<h1>owned</h1>')
	assert highlighted.contains('<span class="token operator">&lt;</span>')
}

// classify returns every token of `code` with its kind, as `raw:kind`.
fn classify(code string) []string {
	return highlight_tokens(code).map('${code[it.start..it.end]}:${it.typ}')
}

// The terminal and the HTML output both use `highlight_tokens`, so they highlight the same things.
fn test_highlight_tokens_names() {
	assert classify('int f() Foo os.') == ['int:builtin', 'f:function', '(:punctuation', '):punctuation',
		'Foo:type_name', 'os:module_', '.:punctuation']
}

fn test_highlight_tokens_byte_as_an_identifier() {
	assert classify('byte') == ['byte:name']
	assert classify('byte()') == ['byte:function', '(:punctuation', '):punctuation']
	assert classify('u8') == ['u8:builtin']
}

fn test_highlight_tokens_option_and_chan() {
	assert classify('?int chan') == ['?:operator', 'int:builtin', 'chan:builtin']
}

fn test_highlight_tokens_string_interpolation() {
	assert classify("'a\${x}b'") == ["'a:string", '$:string_interp', '{:string_interp', 'x:name',
		'}:string_interp', "b':string"]
}

fn test_highlight_tokens_braces_inside_an_interpolation() {
	assert classify("'\${Foo{}}'") == ["':string", '$:string_interp', '{:string_interp', 'Foo:type_name',
		'{:punctuation', '}:punctuation', '}:string_interp', "':string"]
}

fn test_highlight_tokens_nested_interpolation() {
	assert classify("'\${f('\${x}')}'") == ["':string", '$:string_interp', '{:string_interp',
		'f:function', '(:punctuation', "':string", '$:string_interp', '{:string_interp', 'x:name',
		'}:string_interp', "':string", '):punctuation', '}:string_interp', "':string"]
}

fn test_highlight_tokens_braces_outside_strings() {
	assert classify('struct S {}') == ['struct:keyword', 'S:type_name', '{:punctuation', '}:punctuation']
}

// kind_of returns the kind of the first token in `code` whose text is `raw`.
fn kind_of(code string, raw string) string {
	for highlighted in highlight_tokens(code) {
		if code[highlighted.start..highlighted.end] == raw {
			return highlighted.typ.str()
		}
	}
	return 'no token `${raw}`'
}

// kinds_of returns the kind of every token of `code` that is `raw`.
fn kinds_of(code string, raw string) []string {
	return highlight_tokens(code).filter(code[it.start..it.end] == raw).map(it.typ.str())
}

fn test_highlight_tokens_map_as_a_builtin() {
	assert classify('map[string]int') == ['map:builtin', '[:punctuation', 'string:builtin',
		']:punctuation', 'int:builtin']
	// The `.map()` method is not the map type.
	assert kind_of('a.map(it)', 'map') == 'function'
}

fn test_highlight_tokens_generic_function() {
	assert kind_of('fn map_of[T](x T) T', 'map_of') == 'function'
	assert kind_of('decode[Config](text)', 'decode') == 'function'
	assert kind_of('pairs[map[string]int](x)', 'pairs') == 'function'
	// An index is not a call.
	assert kinds_of('items[0] + items[1]', 'items') == ['name', 'name']
}

fn test_highlight_tokens_negated_keywords() {
	assert classify('a in b') == ['a:name', 'in:keyword', 'b:name']
	assert classify('a !in b') == ['a:name', '!in:keyword', 'b:name']
	assert classify('a is B') == ['a:name', 'is:keyword', 'B:type_name']
	assert classify('a !is B') == ['a:name', '!is:keyword', 'B:type_name']
}

fn test_highlight_tokens_comptime_dollar() {
	assert classify('\$if x {} \$else {}') == ['$:keyword', 'if:keyword', 'x:name', '{:punctuation',
		'}:punctuation', '$:keyword', 'else:keyword', '{:punctuation', '}:punctuation']
}

fn test_highlight_tokens_format_spec() {
	assert classify("'\${n:5.2f}'") == ["':string", '$:string_interp', '{:string_interp', 'n:name',
		'::string_interp', '5.2:string_interp', 'f:string_interp', '}:string_interp', "':string"]
	assert classify("'\${x:-10}'") == ["':string", '$:string_interp', '{:string_interp', 'x:name',
		'::string_interp', '-:string_interp', '10:string_interp', '}:string_interp', "':string"]
	assert kind_of("'\${a[1..2]:5}'", ':') == 'string_interp'
	// A `:` inside a nested expression is not a format spec.
	assert kind_of("'\${f({'a': 1})}'", ':') == 'punctuation'
	assert kind_of("'\${f(a: 1)}'", ':') == 'punctuation'
	assert kind_of("'\${f(a: 1)}'", '1') == 'number'
}

fn test_highlight_tokens_attribute() {
	assert classify("@[deprecated: 'use y'; inline] fn f()") == ['@[:attribute', 'deprecated:attribute',
		'::punctuation', "'use y':string", 'inline:attribute', ']:attribute', 'fn:keyword', 'f:function',
		'(:punctuation', '):punctuation']
	assert classify('@[if debug]') == ['@[:attribute', 'if:attribute', 'debug:attribute', ']:attribute']
	// An enum value in an argument is an enum value, not a word of the attribute.
	assert classify('@[x: .bar]') == ['@[:attribute', 'x:attribute', '::punctuation', '.:enum_value',
		'bar:enum_value', ']:attribute']
	// An attribute ends at its `]`, so later names and brackets are classified as usual.
	assert classify('@[x] a[0]') == ['@[:attribute', 'x:attribute', ']:attribute', 'a:name',
		'[:punctuation', '0:number', ']:punctuation']
}

fn test_highlight_tokens_enum_value() {
	assert classify('s = .closed') == ['s:name', '=:operator', '.:enum_value', 'closed:enum_value']
	assert classify('f(.a, .b)') == ['f:function', '(:punctuation', '.:enum_value', 'a:enum_value',
		',:punctuation', '.:enum_value', 'b:enum_value', '):punctuation']
	assert kind_of('match x {\n\t.a {}\n\t.b {}\n}', 'a') == 'enum_value'
}

fn test_highlight_tokens_qualified_enum_value() {
	assert classify('State.unknown') == ['State:type_name', '.:enum_value', 'unknown:enum_value']
	assert kind_of('http.Method.post', 'post') == 'enum_value'
	// A static method, compile time reflection and C or JS names are not enum values.
	assert kind_of('Foo.new()', 'new') == 'function'
	assert kind_of('fn Sides.from[W](input W) !Sides', 'from') == 'function'
	assert kind_of('Sides.from[int](3)', 'from') == 'function'
	assert kind_of('Sides.top[0]', 'top') == 'enum_value'
	assert kind_of('\$for f in T.fields {}', 'fields') == 'name'
	assert classify('C.FILE') == ['C:type_name', '.:punctuation', 'FILE:type_name']
	assert classify('JS.foo') == ['JS:type_name', '.:punctuation', 'foo:name']
}

fn test_highlight_tokens_keywords_used_as_enum_fields() {
	// Any keyword can be an enum field.
	assert classify('enum Fill {\n\tnone\n\ttype = 2\n}') == ['enum:keyword', 'Fill:type_name',
		'{:punctuation', 'none:name', 'type:name', '=:operator', '2:number', '}:punctuation']
	assert classify('f = .none') == ['f:name', '=:operator', '.:enum_value', 'none:enum_value']
	assert kinds_of('Fill.none', 'none') == ['enum_value']
	assert kind_of('match f {\n\t.none {}\n}', 'none') == 'enum_value'
	// Elsewhere, they are still keywords.
	assert kind_of('x := none', 'none') == 'none'
	assert kind_of('enum Fill {\n\ta\n}\nfn f() {\n\treturn\n}', 'return') == 'keyword'
	assert kind_of('\$if T is \$enum {\n\treturn 1\n}', 'return') == 'keyword'
}

fn test_highlight_tokens_field_access_is_not_an_enum_value() {
	assert classify('foo.bar') == ['foo:module_', '.:punctuation', 'bar:name']
	assert kind_of('a[0].x', 'x') == 'name'
	assert kind_of('f()?.x', 'x') == 'name'
	// The kinds that end a value include strings, chars and numbers.
	assert kind_of("'a'.len", 'len') == 'name'
	assert kind_of('`a`.str()', 'str') == 'function'
	assert kind_of('`a`.bytes', 'bytes') == 'name'
	// A method called on the next line is not an enum value either.
	assert classify('x\n\t.map()') == ['x:name', '.:punctuation', 'map:function', '(:punctuation',
		'):punctuation']
}

fn test_highlight_tokens_module_names() {
	assert kind_of('os.args', 'os') == 'module_'
	assert kind_of('fn f(r http.Request)', 'http') == 'module_'
	assert kinds_of('import net.http\nhttp.get(url)', 'http') == ['module_', 'module_']
	// An import alias is a module, even when it is named like an implicit variable.
	assert kinds_of('import arrays as a\na.sum([1, 2, 3])', 'a') == ['module_', 'module_']
	assert kinds_of('import arrays as it\nit.sum([1])', 'it') == ['module_', 'module_']
	// A declared variable still hides the import.
	assert kinds_of('import arrays as a\na := [1]\na.len', 'a') == ['module_', 'name', 'name']
	assert classify('import net.http as h') == ['import:keyword', 'net:module_', '.:punctuation',
		'http:module_', 'as:keyword', 'h:module_']
	assert kind_of('module demo', 'demo') == 'module_'
	// Fields named like the keywords do not start a module path.
	assert kind_of('struct Foo {\n\tmodule string\n}', 'string') == 'builtin'
	assert kind_of('x := node.module\ng.f(x)', 'f') == 'function'
	// The symbols of a selective import are no modules.
	assert kinds_of('import os { args }\nargs.len', 'args') == ['name', 'name']
	// A field of a field is no module.
	assert kind_of('os.args.len', 'args') == 'name'
}

fn test_highlight_tokens_variables_are_not_module_names() {
	assert kinds_of('a := [1]\nassert a.len == 1', 'a') == ['name', 'name']
	assert kinds_of('mut x, y := 1, 2\ny.str()', 'y') == ['name', 'name']
	// Only the names before `:=` are declared, not a name that ends the line before.
	assert kinds_of('import net.http as h\nresp := h.get(url)', 'h') == ['module_', 'module_']
	assert kinds_of('for i, item in items { item.name }', 'item') == ['name', 'name']
	assert kinds_of('fn (s Foo) f(mut b Bar) { s.x = b.y }', 's') == ['name', 'name']
	assert kinds_of('fn (s Foo) f(mut b Bar) { s.x = b.y }', 'b') == ['name', 'name']
	assert kinds_of('fn (x int, y int) { y.str() }', 'y') == ['name', 'name']
	assert kinds_of('squares := parallel.amap(xs, |x| x.sq())', 'x') == ['name', 'name']
	assert kinds_of('const cfg = Config{}\ncfg.name', 'cfg') == ['name', 'name']
	assert kind_of('a.map(it.len)', 'it') == 'name'
	assert kind_of('f() or { panic(err.msg()) }', 'err') == 'name'
	// The parameter of a closure does not hide the module before it.
	assert kind_of('squares := parallel.amap(xs, |x| x.sq())', 'parallel') == 'module_'
	assert kinds_of('for i, x in xs { x.y }', 'x') == ['name', 'name']
	// A `for` condition declares no variables.
	assert kinds_of('for os.args.len > 0 { os.args.pop() }', 'os') == ['module_', 'module_']
	assert kinds_of('const (\n\ta = 1\n\tcfg = Config{}\n)\ncfg.name', 'cfg') == [
		'name',
		'name',
	]
	assert kinds_of('fn (s Stack[T]) peek[U](x U) { s.items }', 's') == ['name', 'name']
	assert kinds_of('fn [x] () { x.str() }', 'x') == ['name', 'name']
	assert kinds_of('if w is Mars { w.dust_storm() }', 'w') == ['name', 'name']
	assert kinds_of('match w { Mars { w.dust_storm() } else {} }', 'w') == ['name', 'name']
	assert kinds_of('x := y as Foo\ny.z', 'y') == ['name', 'name']
}

fn test_highlight_tokens_string_escapes() {
	assert classify("'a\\nb'") == ["'a:string", '\\n:escape', "b':string"]
	assert classify("'\\x41\\u00e9\\101\\0'") == ["':string", '\\x41:escape', '\\u00e9:escape',
		'\\101:escape', '\\0:escape', "':string"]
	// An octal escape takes exactly three digits; otherwise `\0` is an escape of its own.
	assert classify("'\\01'") == ["':string", '\\0:escape', "1':string"]
	assert classify("'\\012'") == ["':string", '\\012:escape', "':string"]
	assert classify("'\\08'") == ["':string", '\\0:escape', "8':string"]
	// Another digit without three octal digits keeps its `\`, so it is no escape.
	assert classify("'\\1'") == ["'\\1':string"]
	assert classify("'\\12'") == ["'\\12':string"]
	assert classify("'\\8\\n'") == ["'\\8:string", '\\n:escape', "':string"]
	assert classify("'\\\${x}'").filter(it.ends_with(':escape')) == ['\\$:escape']
	assert classify("r'a\\n'") == ["r'a\\n':string"]
	// A part after an interpolation that starts with `r` is no raw string, even when it ends
	// with the quote that follows the `r`.
	assert classify('\'\${x}r"\\n\'').filter(it.ends_with(':escape')) == ['\\n:escape']
	assert classify('\'\${x}r"\\n"\${y}\'').filter(it.ends_with(':escape')) == ['\\n:escape']
	// An unfinished raw string is still raw, and so is a raw string inside an interpolation.
	assert classify("r'path\\name").filter(it.ends_with(':escape')) == []
	assert classify("'\${r'\\n'}'").filter(it.ends_with(':escape')) == []
	assert classify("'a\\") == ["'a:string", '\\:escape']
}

fn test_highlight_tokens_c_string() {
	assert classify("c'hi'") == ["c'hi':string"]
	// A char literal whose text starts like the scanner's mark for a C string.
	assert classify('`c:`') == ['`c:`:char']
	assert kind_of('x(`c:a`)', '`c:a`') == 'char'
}

fn test_highlight_tokens_comptime_pseudo_variable() {
	assert kind_of('println(@FN)', '@FN') == 'keyword'
	assert kind_of('@BUILD_TIMESTAMP.i64()', '@BUILD_TIMESTAMP') == 'keyword'
	// A keyword used as a name, like `@type`, is not one.
	assert kind_of('fn @lock() {}', '@lock') == 'function'
}

fn test_highlight_tokens_unclosed_attribute_ends_with_its_line() {
	assert kind_of('@[deprecated\nfn foo() {}', 'fn') == 'keyword'
}

fn test_highlight_tokens_attribute_arguments_keep_their_kinds() {
	assert kind_of('@[x: false; inline]', 'false') == 'boolean'
	assert kind_of('@[noalloc: strict]', 'strict') == 'name'
	assert kind_of('@[x: false; inline]', 'inline') == 'attribute'
	assert kind_of("@[x: 'use \${label}'; inline]", 'label') == 'name'
	assert kind_of("@[x: 'use \${label}'; inline]", 'inline') == 'attribute'
	assert kind_of("@[x: '\${a[0]}'; inline]", 'a') == 'name'
	assert kind_of("@[x: '\${f('\${label}')}'; inline]", 'label') == 'name'
	assert kind_of("@[x: '\${f('\${label}')}'; inline]", 'inline') == 'attribute'
}

fn test_highlight_tokens_attribute_call_arguments_keep_their_kinds() {
	code := "@[deprecated(msg: 'use g', after: '2999-01-01')]"
	assert kind_of(code, 'msg') == 'name'
	assert kind_of(code, 'after') == 'name'
	assert kind_of(code, 'deprecated') == 'attribute'
}

fn test_highlight_tokens_spaced_field_access_is_not_an_enum_value() {
	assert kind_of('foo .bar', 'bar') == 'name'
	assert kind_of('foo\n\t.bar', 'bar') == 'name'
	assert kind_of('a[0] .bar', 'bar') == 'name'
	assert kind_of('f()\n\t.bar', 'bar') == 'name'
	// Inspect the last token because the struct field's name occurs twice.
	assert classify('Item{ field: 1 } .field').last() == 'field:name'
	assert classify('Item{ field: 1 }\n\t.field').last() == 'field:name'
	assert classify('match x { .a { Item{} } else { Item{} } } .field').last() == 'field:name'
}

fn test_highlight_tokens_separated_enum_values() {
	assert kind_of('match x {\n\t.a {}\n\t.b {}\n}', 'b') == 'enum_value'
	assert kind_of('[.a .b]', 'b') == 'enum_value'
	assert kind_of('[State.a .b]', 'b') == 'enum_value'
	assert kind_of('match x { .a { Item{} } .b {} }', 'b') == 'enum_value'
	assert kind_of('match x { State.a { if ok {} } .b {} }', 'b') == 'enum_value'
}

// The tests below check how each output displays the kinds.

fn test_color_highlight_string_interpolation() {
	interp_open := term.bright_magenta('$') + term.bright_magenta('{')
	assert color_highlight("':\${port}'") == term.yellow("':") + interp_open + 'port' +
		term.bright_magenta('}') + term.yellow("'")
}

fn test_color_highlight_option_and_chan() {
	assert color_highlight('?int') == term.magenta('?') + term.green('int')
	assert color_highlight('chan int') == term.green('chan') + ' ' + term.green('int')
}

fn test_color_highlight_attribute_arguments() {
	assert color_highlight('@[x: false]') == term.gray('@[') + term.gray('x') + ': ' +
		term.bright_magenta('false') + term.gray(']')
	assert color_highlight('.closed') == term.bright_magenta('.') + term.bright_magenta('closed')
}

fn test_color_highlight_module_names_and_escapes() {
	assert color_highlight('os.args') == term.bold('os') + '.' + 'args'
	assert color_highlight("'\\n'") == term.yellow("'") + term.bright_magenta('\\n') + term.yellow("'")
}

fn test_html_highlight_string_interpolation() {
	interp := '<span class="token string_interp">'
	assert html_highlight("'\${x}'") == '<span class="token string">\'</span>${interp}$</span>${interp}{</span>x${interp}}</span><span class="token string">\'</span>'
}

fn test_html_highlight_names() {
	assert html_highlight('x os.Foo') == 'x <span class="token module_">os</span><span class="token punctuation">.</span><span class="token type_name">Foo</span>'
}

fn test_html_highlight_attribute_arguments_and_enum_values() {
	assert html_highlight('@[x: false]') == '<span class="token attribute">@[</span><span class="token attribute">x</span><span class="token punctuation">:</span> <span class="token boolean">false</span><span class="token attribute">]</span>'
	assert html_highlight('.closed') == '<span class="token enum_value">.</span><span class="token enum_value">closed</span>'
}

fn test_readme_frontmatter_preserves_colons_in_values() {
	dir := os.join_path(tpath, 'frontmatter')
	os.mkdir(dir)!
	os.write_file(os.join_path(dir, 'README.md'), '---\ntitle: V: a guide\nignored\nauthor: Sam\n---\nBody\n')!
	vd := VDoc{
		cfg: Config{}
	}
	readme := vd.get_readme(dir)
	assert readme.frontmatter['title'] == 'V: a guide'
	assert readme.frontmatter['author'] == 'Sam'
	assert readme.frontmatter.len == 2
	assert readme.content == 'Body\n'
}

fn test_get_readme_md_src() {
	// a special testcase for `src` dir get_readme
	// https://github.com/vlang/v/issues/24232

	os.mkdir('src')!
	os.write_file('v.mod', "Module {
        name: 'foobar'
        description: 'foobar'
        version: '0.0.0'
        license: 'MIT'
        dependencies: []
}
")!
	os.write_file('src/foobar.v', 'module foobar

// square calculates the second power of `x`
pub fn square(x int) int {
        return x * x
}
')!
	res := os.exec_opt([vdoc_exe, 'doc', '-m', 'src/', '-v']) or { panic(err) }
	assert res.exit_code == 0
	assert res.output.contains('square')
}

fn test_gen_modules_toc_skips_hash_links_for_prefix_only_groups() {
	mut vd := VDoc{
		cfg: Config{
			is_multi: true
		}
	}
	vd.docs = [
		doc.Doc{
			head: doc.DocNode{
				name: 'main'
			}
		},
		doc.Doc{
			head: doc.DocNode{
				name: 'db.mysql'
			}
		},
		doc.Doc{
			head: doc.DocNode{
				name: 'db.sqlite'
			}
		},
	]
	toc := vd.gen_modules_toc('main')
	assert !toc.contains('href="#"')
	assert toc.contains('<div class="menu-row"><a>db</a></div>')
	assert toc.contains('<li><a href="./db.mysql.html">mysql</a></li>')
}

fn test_gen_modules_toc_uses_prefix_module_page_when_available() {
	mut vd := VDoc{
		cfg: Config{
			is_multi: true
		}
	}
	vd.docs = [
		doc.Doc{
			head: doc.DocNode{
				name: 'db.sqlite'
			}
		},
		doc.Doc{
			head: doc.DocNode{
				name: 'db'
			}
		},
	]
	toc := vd.gen_modules_toc('db')
	assert toc.contains('<div class="menu-row"><a href="./db.html">db</a></div>')
}

fn test_module_overview_uses_post_module_comment_without_readme() {
	mod_dir := 'module_overview'
	os.mkdir(mod_dir)!
	os.write_file(os.join_path(mod_dir, 'overview.v'), "module overview

// `overview` uses the first comment after the module declaration as the module overview.

pub fn greet() string {
	return 'hello'
}
")!
	res := os.exec_opt([vdoc_exe, 'doc', '-no-timestamp', '-f', 'text', '-o', '-', '-readme',
		'-comments', '${'./' + mod_dir}']) or { panic(err) }
	assert res.exit_code == 0
	assert res.output.replace('\r\n', '\n').trim_space() == 'module overview
    `overview` uses the first comment after the module declaration as the module overview.

fn greet() string'
}

fn test_html_keeps_enum_comment_after_top_level_comptime_if() {
	mod_dir := 'issue_23338'
	os.mkdir(mod_dir)!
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
	res := os.exec_opt([vdoc_exe, 'doc', '-no-timestamp', '-m', '-f', 'html', '-o', '-',
		'-html-only-contents', '${'./' + mod_dir}']) or { panic(err) }
	assert res.exit_code == 0
	output := res.output.replace('\r\n', '\n')
	assert output.contains('Foo lorem ipsum foo.')
	assert output.contains('Bar ipsum lorem bar.')
}

fn test_doc_generates_for_modules_without_public_symbols() {
	mod_dir := 'module_without_public_symbols'
	os.mkdir(mod_dir)!
	os.write_file(os.join_path(mod_dir, 'module_without_public_symbols.v'), 'module module_without_public_symbols

const internal = 1
')!
	res := os.exec_opt([vdoc_exe, 'doc', '-no-timestamp', '-f', 'text', '-o', '-', '${'./' + mod_dir}']) or {
		panic(err)
	}
	assert res.exit_code == 0
	assert res.output.replace('\r\n', '\n').trim_space() == 'module module_without_public_symbols'
}

fn test_doc_reports_an_unknown_symbol_filter() {
	mod_dir := 'symbol_filter_unknown'
	os.mkdir(mod_dir)!
	os.write_file(os.join_path(mod_dir, 'main.v'), 'module symbol_filter_unknown

pub fn hello() {}
')!
	// `os.execute` (not `execute_opt`) so the expected non-zero exit is not an error.
	res := os.exec([vdoc_exe, 'doc', '-no-color', '${'./' + mod_dir}', 'NotAThing'])
	assert res.exit_code != 0
	assert res.output.contains('`NotAThing` symbol in module `symbol_filter_unknown` not found')
}

fn test_resolve_relative_markdown_link() {
	base := 'https://github.com/vlang/v/blob/master/vlib/net/html/'
	assert resolve_relative_markdown_link(base, 'parser_test.v') == 'https://github.com/vlang/v/blob/master/vlib/net/html/parser_test.v'
	assert resolve_relative_markdown_link(base, './html_test.v') == 'https://github.com/vlang/v/blob/master/vlib/net/html/html_test.v'
	assert resolve_relative_markdown_link(base, '../README.md#usage') == 'https://github.com/vlang/v/blob/master/vlib/net/README.md#usage'
}

fn test_resolve_relative_markdown_link_keeps_absolute_urls() {
	base := 'https://github.com/vlang/v/blob/master/vlib/net/html/'
	assert resolve_relative_markdown_link(base, 'https://vlang.io') == 'https://vlang.io'
	assert resolve_relative_markdown_link(base, '/rooted/path') == '/rooted/path'
	assert resolve_relative_markdown_link(base, '#local') == '#local'
}

fn test_markdown_distinguishes_methods_with_the_same_name() {
	dir := os.join_path(tpath, 'method_headings')
	os.mkdir(dir)!
	os.write_file(os.join_path(dir, 'methods.v'), 'module method_headings

pub struct First {}
pub struct Second {}

pub fn (f First) read() {}
pub fn (s Second) read() {}
')!
	res := os.exec_opt([vdoc_exe, 'doc', '-f', 'md', '-o', '-', dir])!
	assert res.output.contains('## First.read')
	assert res.output.contains('## Second.read')
	assert res.output.contains('[First.read](#firstread)')
	assert res.output.contains('[Second.read](#secondread)')
	assert !res.output.contains('## read')
}

fn test_markdown_renderer_resolves_relative_links() ! {
	base := 'https://github.com/vlang/v/blob/master/vlib/net/html/'
	mut renderer := markdown.HTMLRenderer{
		opts:          markdown.Options{}
		link_base:     base
		link_resolver: fn (b string, url string) string {
			return resolve_relative_markdown_link(b, url)
		}
	}
	out := markdown.render('More examples in [parser](parser_test.v).', mut renderer)
	assert out.contains('<a href="https://github.com/vlang/v/blob/master/vlib/net/html/parser_test.v">')
}

fn test_prepare_markdown_for_html_preserves_blockquote_linebreaks() ! {
	mut renderer := markdown.HTMLRenderer{
		opts: markdown.Options{}
	}
	out := markdown.render(prepare_markdown_for_html('> **Note**\n> line one\n> line two'), mut renderer)
	assert out.contains('<blockquote>')
	assert out.contains('<strong>Note</strong>')
}

fn test_prepare_markdown_for_html_skips_fenced_code_blocks() {
	input := '```sh\n> prompt\n> next\n```'
	assert prepare_markdown_for_html(input) == input
}

fn test_markdown_renderer_preserves_wrapped_readme_markdown() ! {
	input := '1. The basic atomic elements of this regex engine are the tokens.\n   In a query string a simple character is a token.\n\n- The basic element **is the token not the sequence of symbols**,\n  and the most simple token, is a single character.\n\n- `|` **the OR operator acts on tokens,** for example `abc|ebc` is not\n  `abc` OR `ebc`.'
	mut renderer := markdown.HTMLRenderer{
		opts: markdown.Options{}
	}
	out := markdown.render(prepare_markdown_for_html(input), mut renderer)
	assert !out.contains('tokens.In')
	assert !out.contains('mostsimple')
	assert !out.contains('not<code>abc</code>')
	assert out.contains('tokens. In a query string a simple character is a token.')
	assert out.contains('the most simple token')
	assert out.contains('is not <code>abc</code> OR <code>ebc</code>')
}

fn test_markdown_renderer_highlights_only_v_code_blocks() ! {
	input := '```sh\nv run server.v\n```\n\n```cpp\n#include <x>\n```\n\n```V\nos.args\n```\n\n```v ignore\nfn f() {}\n```\n\n```\nfn g() {}\n```'
	mut renderer := new_doc_markdown_renderer('')
	out := markdown.render(input, mut renderer)
	// Code in other languages, or without a language, is shown as it is, and escaped.
	assert out.contains('<code class="language-sh">v run server.v\n</code>')
	assert out.contains('<code class="language-cpp">#include &lt;x&gt;\n</code>')
	assert out.contains('fn g() {}')
	// The language is the first word of the fence, in any case.
	assert out.contains('<span class="token module_">os</span>')
	assert out.contains('<span class="token keyword">fn</span> <span class="token function">f</span>')
}

fn test_a_group_of_constants_is_named_after_its_first_constant() {
	assert get_node_id(doc.DocNode{
		kind:    .const_group
		content: "@[markused]\nconst sep = '/'\nconst delim = ':'"
	}) == 'sep'
	assert get_node_id(doc.DocNode{
		name: 'Constants'
		kind: .const_group
	}) == 'Constants'
}

fn test_a_heading_of_the_module_description_does_not_have_the_id_of_a_symbol() {
	contents := [doc.DocNode{
		name: 'scrypt'
		kind: .function
	}]
	head := '<h1 id="scrypt">scrypt</h1>\n<h2 id="usage">Usage</h2>'
	assert without_symbol_ids(head, contents) == '<h1 id="scrypt-heading">scrypt</h1>\n<h2 id="usage">Usage</h2>'
}

fn test_the_table_of_contents_groups_the_functions_and_the_types() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_grouped_toc_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'a.v'), 'module a\n\npub const c = 1\n\npub fn run() {}\n\npub enum Mode {\n\tread\n}\n\npub struct File {}\n\npub fn (f File) close() {}\n\npub fn File.open() File {\n\treturn File{}\n}\n')!
	d := doc.generate(dir, true, true, .auto)!
	toc := grouped_toc_html(d.head, d.contents.arr())
	assert toc.contains('<li><a href="#Constants">Constants</a></li>')
	// The name stands out from the rest of the label, which is dimmed.
	assert toc.contains('<summary>Functions <span class="toc-count">(1)</span></summary><ul><li><a href="#run" title="run()">run<span class="toc-detail">()</span></a></li></ul>')
	// The types are sorted by name, and a type lists its static functions and its methods.
	assert toc.contains('<summary>Types <span class="toc-count">(2)</span></summary>')
	assert (toc.index('struct File') or { -1 }) < (toc.index('enum Mode') or { -1 })
	assert toc.contains('<summary><a href="#File">struct File</a></summary><ul><li><a href="#File.open" title="File.open()">File.open<span class="toc-detail">()</span></a></li><li><a href="#File.close" title="(f File) close()"><span class="toc-detail">(f File) </span>close<span class="toc-detail">()</span></a></li></ul>')
	assert toc.contains('<li><a href="#Mode">enum Mode</a></li>') || toc.contains('<a href="#Mode">enum Mode</a></summary>')
}

fn test_the_table_of_contents_marks_the_deprecated_symbols() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_deprecated_toc_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'a.v'), "module a\n\npub fn run() {}\n\n@[deprecated: 'use run() instead']\n@[deprecated_after: '2026-01-01']\npub fn old() {}\n\n@[deprecated]\npub struct Old {}\n")!
	d := doc.generate(dir, true, true, .auto)!
	toc := grouped_toc_html(d.head, d.contents.arr())
	assert toc.contains('<li><a class="deprecated" href="#old" title="old(), deprecated: use run() instead"><span class="toc-label">old<span class="toc-detail">()</span></span><span class="toc-badge">deprecated</span></a></li>')
	assert toc.contains('<li><a href="#run" title="run()">')
	// Without a message, the tooltip only says that it is deprecated.
	assert toc.contains('<a class="deprecated" href="#Old" title="struct Old"><span class="toc-label">struct Old</span><span class="toc-badge">deprecated</span></a>')
}

fn test_a_deprecation_is_found_among_the_attributes_of_a_group() {
	message := fn (tags []string) string {
		return deprecation_of(doc.DocNode{ tags: tags }) or { 'not deprecated' }
	}
	assert message(['@[deprecated; inline]']) == ''
	assert message(["@[inline; deprecated: 'use c']"]) == 'use c'
	assert message(["@[deprecated: 'use c'; deprecated_after: '2025-01-01']"]) == 'use c'
	// A semicolon in the message does not end it.
	assert message(["@[deprecated: 'use a; or b']"]) == 'use a; or b'
	assert message(['@[inline; deprecated_after]']) == 'not deprecated'
	assert message(['@[inline]']) == 'not deprecated'
}

fn test_the_table_of_contents_shows_how_a_function_is_called() {
	assert toc_call_label('pub fn abs_path(path string) string', 'abs_path') == 'abs_path(path)'
	// A receiver is shown as it is declared, so that it shows if it is mutable or a reference.
	assert toc_call_label('@[manualfree]\nfn (mut f File) read(mut buf []u8) !int', 'read') == '(mut f File) read(buf)'
	assert toc_call_label('pub fn (f &File) eof() bool', 'eof') == '(f &File) eof()'
	assert toc_call_label('pub fn (shared m  Map[K, V]) len() int', 'len') == '(shared m Map[K, V]) len()'
	assert toc_call_label('pub fn File.open(path string, mode int) !File', 'File.open') == 'File.open(path, mode)'
	// A generic function shows its type parameters.
	assert toc_call_label('pub fn map[T, U](a []T, f fn (T) U) []U', 'map') == 'map[T, U](a, f)'
	assert toc_call_label('pub fn (c Cache[K,V]) get[R](key K) ?R', 'get') == '(c Cache[K, V]) get[R](key)'
	assert toc_call_label('pub fn join(base string, elems ...string) string', 'join') == 'join(base, elems)'
	// A long signature can continue on the next lines.
	assert toc_call_label('pub fn f(a int,\n\tb int) int', 'f') == 'f(a, b)'
	assert toc_call_label('pub struct Point {}', 'Point') == 'Point'
}

fn test_a_union_is_labelled_as_such() {
	assert kind_label(doc.DocNode{ kind: .struct, content: 'pub union Value {\n\ti int\n}' }) == 'union'
	assert kind_label(doc.DocNode{ kind: .struct, content: '@[typedef]\nunion C.XEvent {\n}' }) == 'union'
	assert kind_label(doc.DocNode{ kind: .struct, content: 'pub struct Point {\n}' }) == 'struct'
	assert kind_label(doc.DocNode{ kind: .function, content: 'pub fn f()' }) == 'fn'
}

fn test_the_platform_selector_is_only_for_symbols_of_some_platforms() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_platform_selector_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'a.v'), 'module a\n\npub fn everywhere() {}\n')!
	everywhere := doc.generate(dir, true, true, .cross)!
	assert platform_selector_html(everywhere) == ''
	os.write_file(os.join_path(dir, 'a_windows.c.v'), 'module a\n\npub fn on_windows() {}\n')!
	cross := doc.generate(dir, true, true, .cross)!
	selector := platform_selector_html(cross)
	assert selector.starts_with('<select class="platform-select"')
	assert selector.contains('<option value="">All platforms</option>')
	assert selector.contains('<option value="windows">Windows</option>')
	assert platforms_attr(cross.contents['on_windows']!.platforms) == ' data-platforms="windows"'
	assert platforms_attr(cross.contents['everywhere']!.platforms) == ''
	// Without `-os cross`, no symbol is limited to some platforms.
	assert platform_selector_html(doc.generate(dir, true, true, .windows)!) == ''
}

fn test_the_toc_has_the_label_of_each_declaration_of_a_function() {
	dn := doc.DocNode{
		name:      'destroy'
		kind:      .method
		content:   'pub fn (mut sem Semaphore) destroy()'
		platforms: [.linux, .macos]
		variants:  [
			doc.DocNode{
				name:      'destroy'
				kind:      .method
				content:   'pub fn (s Semaphore) destroy()'
				platforms: [.windows]
			},
		]
	}
	entry := toc_link_html('Semaphore.destroy', toc_call_label(dn.content, dn.name), dn)
	assert entry.contains('<span class="toc-variant" data-platforms="linux macos" title="(mut sem Semaphore) destroy()"><span class="toc-detail">(mut sem Semaphore) </span>destroy')
	assert entry.contains('<span class="toc-variant" data-platforms="windows" title="(s Semaphore) destroy()"><span class="toc-detail">(s Semaphore) </span>destroy')
	// Each label has its own tooltip, so that the one of the selected platform is shown.
	assert entry.starts_with('<li><a href="#Semaphore.destroy"><span')
	// Declarations that are called the same way have one label.
	same := doc.DocNode{
		...dn
		variants: [doc.DocNode{
			...dn.variants[0]
			content: 'pub fn (mut sem Semaphore) destroy() ?'
		}]
	}
	assert !toc_link_html('Semaphore.destroy', toc_call_label(same.content, same.name), same).contains('toc-variant')
	// A deprecated function is marked once, and each of its labels has the deprecation in its
	// tooltip.
	deprecated := doc.DocNode{
		...dn
		tags: ["@[deprecated: 'use close']"]
	}
	deprecated_entry := toc_link_html('Semaphore.destroy', toc_call_label(deprecated.content,
		deprecated.name), deprecated)
	assert deprecated_entry.starts_with('<li><a class="deprecated" href="#Semaphore.destroy"><span class="toc-label"><span class="toc-variant"')
	assert deprecated_entry.contains('title="(mut sem Semaphore) destroy(), deprecated: use close"')
	assert deprecated_entry.contains('title="(s Semaphore) destroy(), deprecated: use close"')
	assert deprecated_entry.ends_with('</span><span class="toc-badge">deprecated</span></a></li>')
}

fn test_the_platform_selector_hides_the_members_and_the_constants_of_hidden_platforms() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_platform_members_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	// The type is only declared on Windows, and its method in a file of all the platforms.
	os.write_file(os.join_path(dir, 'a_windows.c.v'), 'module a\n\n// win_value is a value.\npub const win_value = 1\n\n// Handle is a handle.\npub struct Handle {}\n')!
	os.write_file(os.join_path(dir, 'a.v'), 'module a\n\n// close closes it.\npub fn (h Handle) close() {}\n\n// Handle.new returns a handle.\npub fn Handle.new() Handle {\n\treturn Handle{}\n}\n')!
	html_dir := os.join_path(os.vtmp_dir(), 'vdoc_platform_members_html_${os.getpid()}')
	defer { os.rmdir_all(html_dir) or {} }
	res := os.exec_opt([vdoc_exe, 'doc', '-no-timestamp', '-f', 'html', '-os', 'cross', '-o', html_dir,
		dir]) or { panic(err) }
	assert res.exit_code == 0
	page := os.read_file(os.join_path(html_dir, 'a.html'))!
	assert page.contains('<section id="Handle.close" class="doc-node" data-platforms="windows">')
	assert page.contains('<section id="Handle.new" class="doc-node" data-platforms="windows">')
	// The platform of the other pages is applied before the symbols, while the page loads.
	assert page.contains('<select class="platform-select"')
	assert page.contains('<script>${platform_early_js}</script></div>')
	// The section of all the constants has no constant to show on the other platforms.
	assert page.contains('<section id="Constants" class="doc-node const" data-platforms="windows">')
	assert within_platforms([], [.windows]) == [doc.Platform.windows]
	assert within_platforms([.linux, .windows], [.windows, .macos]) == [doc.Platform.windows]
	assert within_platforms([.linux], []) == [doc.Platform.linux]
	assert within_platforms([.linux], [.windows]) == [doc.Platform.linux]
}

fn test_markdown_renderer_supports_github_flavored_markdown() {
	mut renderer := new_doc_markdown_renderer('')
	// Bare URLs are links, without a `)` that closes no `(` of the URL.
	out := markdown.render('See https://vlang.io for more (or https://docs.vlang.io).', mut
		renderer)
	assert out.contains('See <a href="https://vlang.io">https://vlang.io</a> for more')
	assert out.contains('(or <a href="https://docs.vlang.io">https://docs.vlang.io</a>).')
	// Tables, strikethrough and task lists.
	assert markdown.render('| a | b |\n|---|---|\n| 1 | 2 |', mut renderer).contains('<td>1</td>')
	assert markdown.render('~~old~~', mut renderer).contains('<del>old</del>')
	assert markdown.render('- [x] done', mut renderer).contains('type="checkbox"')
	// A link whose text is a URL keeps its destination, and is not nested in another link.
	assert render_doc_markdown(prepare_markdown_for_html('[https://vlang.io](https://docs.vlang.io)'), mut
		renderer) == '<p><a href="https://docs.vlang.io">https://vlang.io</a></p>'
}

fn test_doc_multi_stdout_includes_every_module() {
	root := os.join_path(tpath, 'multi_stdout')
	for name in ['alpha', 'beta'] {
		dir := os.join_path(root, name)
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\n\npub fn ${name}_fn() {}\n')!
	}
	text := os.exec_opt([vdoc_exe, 'doc', '-m', '-f', 'text', '-o', '-', root])!
	assert text.output.count('fn alpha_fn()') == 1
	assert text.output.count('fn beta_fn()') == 1
	json := os.exec_opt([vdoc_exe, 'doc', '-m', '-f', 'json', '-o', 'stdout', root])!
	modules := json2.decode[[]json2.Any](json.output)!
	assert modules.len == 2
	assert modules[0].str().contains('alpha_fn')
	assert modules[1].str().contains('beta_fn')
}

fn test_doc_multi_skips_modules_without_valid_files_for_platform() {
	// https://github.com/vlang/v/issues/27464
	// A module whose only V files are filtered out for the target platform (e.g.
	// the `ios`/`macos` modules when generating docs on Linux) is skipped during
	// generation. It must not produce an empty `Doc` that later crashes rendering.
	base_dir := 'skip_platform_modules'
	good_dir := os.join_path(base_dir, 'good')
	skipped_dir := os.join_path(base_dir, 'winonly')
	os.mkdir_all(good_dir)!
	os.mkdir_all(skipped_dir)!
	os.write_file(os.join_path(good_dir, 'good.v'), "module good

// hello returns a greeting.
pub fn hello() string {
	return 'hi'
}
")!
	// This file only compiles on Windows, so on every other platform the `winonly`
	// module has no valid V files and gets skipped. The test never runs on Windows
	// (see the `vtest build: !windows` directive at the top of the file).
	os.write_file(os.join_path(skipped_dir, 'winonly_windows.c.v'), 'module winonly

// only_win does nothing useful here.
pub fn only_win() int {
	return 1
}
')!
	// `-color` exercises the original crash path in `gen_plaintext`.
	res := os.exec_opt([vdoc_exe, 'doc', '-no-timestamp', '-m', '-color', '-f', 'text', '-o', '-',
		'${'./' + base_dir}']) or { panic(err) }
	// The crash showed up as a non-zero exit code (V panic), so this is the key check.
	assert res.exit_code == 0
	assert res.output.contains('hello')
	// The skipped module must not be documented (its public symbol must be absent).
	// Note: `os.execute_opt` merges stderr, where the `Skipping folder: ...winonly`
	// notice is printed, so we check for the rendered symbol rather than the name.
	assert !res.output.contains('only_win')
}

fn test_doc_multi_all_modules_skipped_fails_for_file_output() {
	// https://github.com/vlang/v/issues/27464 (review follow-up)
	// When every discovered module is filtered out for the target platform, there
	// is nothing to document. Writing to a real output path must fail with the same
	// `No documentation found` error as the stdout path, instead of silently
	// creating/cleaning an empty output directory and exiting 0.
	base_dir := 'all_skipped_modules'
	skipped_dir := os.join_path(base_dir, 'winonly')
	out_dir := os.join_path(base_dir, 'out')
	os.mkdir_all(skipped_dir)!
	os.write_file(os.join_path(skipped_dir, 'winonly_windows.c.v'), 'module winonly

pub fn only_win() int {
	return 1
}
')!
	// `os.execute` (not `execute_opt`) so the expected non-zero exit is not an error.
	res := os.exec([vdoc_exe, 'doc', '-no-timestamp', '-m', '-f', 'html', '-o', '${'./' + out_dir}',
		'${'./' + base_dir}'])
	assert res.exit_code != 0
	assert res.output.contains('No documentation found')
	// The output directory must not have been created.
	assert !os.exists(out_dir)
}

// The "Available modules" list names modules, not directories: each one as it
// sits under the input root, which is what a reader can act on. `modules/` is an
// ordinary directory now, so a module under one keeps that in its name.
fn test_module_display_name_is_relative_to_the_input_root() {
	assert module_display_name('/tmp/app/modules/foo', '/tmp/app') == 'modules.foo'
	assert module_display_name('/tmp/app/foo', '/tmp/app') == 'foo'
	assert module_display_name('/tmp/app/foo/bar', '/tmp/app/') == 'foo.bar'
	assert module_display_name('./vlib/os', '.') == 'vlib.os'
	assert module_display_name('vlib/v/ast', 'vlib') == 'v.ast'
	// An input that is the module itself, and anything the root does not hold,
	// are named by the directory they are.
	assert module_display_name('/tmp/app', '/tmp/app') == 'app'
	assert module_display_name('/somewhere/else/foo', '/tmp/app') == 'foo'
}

fn write_subdirs_fixture(root string, vmod_extra string, files map[string]string) ! {
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), "Module {\n\tname: 'mypkg'\n\tversion: '0.0.1'\n${vmod_extra}}\n")!
	for rel, content in files {
		path := os.join_path(root, rel)
		os.mkdir_all(os.dir(path))!
		os.write_file(path, content)!
	}
}

fn test_vmod_subdirs_are_documented_as_part_of_the_module() {
	root := 'subdirs_mod'
	write_subdirs_fixture(root, "\tsubdirs: ['internal', 'internal/deep']\n", {
		'root.v':                   'module mypkg\n\npub fn root_fn() {}\n'
		'internal/sub.v':           'module mypkg\n\npub fn sub_fn() {}\n'
		'internal/deep/deep.v':     'module mypkg\n\npub fn deep_fn() {}\n'
		'internal/nested/v.mod':    "Module {\n\tname: 'nested'\n}\n"
		'internal/nested/nested.v': 'module nested\n\npub fn nested_fn() {}\n'
		'internal_other/other.v':   'module internal_other\n\npub fn other_fn() {}\n'
	})!
	d := doc.generate(root, true, true, .auto)!
	assert d.head.name == 'mypkg'
	assert d.contents.keys().sorted() == ['deep_fn', 'root_fn', 'sub_fn']
	assert get_modules(root) == [root, os.join_path(root, 'internal', 'nested'),
		os.join_path(root, 'internal_other')]
	res := os.exec_opt([vdoc_exe, 'doc', '-no-timestamp', '-f', 'text', '-o', '-', root])!
	assert res.output.contains('fn root_fn()')
	assert res.output.contains('fn sub_fn()')
	assert res.output.contains('fn deep_fn()')
}

fn test_vmod_subdirs_without_root_files() {
	root := 'subdirs_only'
	write_subdirs_fixture(root, "\tsubdirs: ['internal']\n", {
		'internal/sub.v': 'module mypkg\n\npub fn sub_fn() {}\n'
	})!
	d := doc.generate(root, true, true, .auto)!
	assert d.contents.keys() == ['sub_fn']
	assert get_modules(root) == [root]
}

fn test_vmod_external_subdirs_without_root_files() {
	root := 'subdirs_external_only'
	write_subdirs_fixture(root, "\tsubdirs: ['../subdirs_external_only_sources']\n", {
		'../subdirs_external_only_sources/sub.v': 'module mypkg\n\npub fn external_fn() {}\n'
	})!
	assert get_modules(root) == [root]
	os.exec_opt([vdoc_exe, 'doc', '-no-timestamp', '-m', '-f', 'text', root])!
	output := os.read_file(os.join_path(root, '_docs', 'mypkg.txt'))!
	assert output.contains('fn external_fn()')
}

fn test_vmod_external_subdirs_are_owned_by_base_url_source_root() {
	root := 'subdirs_external_base_url'
	write_subdirs_fixture(root, "\tbase_url: 'src'\n\tsubdirs: ['../shared']\n", {
		'shared/sub.v': 'module mypkg\n\npub fn external_fn() {}\n'
	})!
	source_root := os.join_path(root, 'src')
	os.mkdir_all(source_root)!
	assert get_modules(root) == [source_root]
	assert get_modules('./${root}') == [os.join_path('.', source_root)]
}

fn test_vmod_external_subdirs_are_not_discovered_as_separate_modules() {
	root := 'subdirs_external_collection'
	module_root := os.join_path(root, 'mypkg')
	write_subdirs_fixture(module_root, "\tsubdirs: ['../shared']\n", {
		'../shared/sub.v': 'module mypkg\n\npub fn external_fn() {}\n'
	})!
	assert get_modules(root) == [module_root]
}

fn test_vmod_external_subdirs_with_only_ignored_files_are_skipped() {
	root := 'subdirs_external_ignored'
	write_subdirs_fixture(root, "\tsubdirs: ['../subdirs_external_ignored_sources']\n", {
		'../subdirs_external_ignored_sources/tests/sub.v': 'module mypkg\n\npub fn ignored_fn() {}\n'
	})!
	assert get_modules(root) == []string{}
}

fn test_vmod_subdirs_are_resolved_from_base_url() {
	root := 'subdirs_base_url'
	write_subdirs_fixture(root, "\tbase_url: 'src'\n\tsubdirs: ['internal']\n", {
		'src/root.v':         'module mypkg\n\npub fn root_fn() {}\n'
		'src/internal/sub.v': 'module mypkg\n\npub fn sub_fn() {}\n'
	})!
	src := os.join_path(root, 'src')
	d := doc.generate(src, true, true, .auto)!
	assert d.contents.keys().sorted() == ['root_fn', 'sub_fn']
	assert get_modules(root) == [src]
}

fn test_vmod_subdirs_dot_walks_the_whole_module_tree() {
	root := 'subdirs_dot'
	write_subdirs_fixture(root, "\tsubdirs: ['.']\n", {
		'root.v':                   'module mypkg\n\npub struct Thing {}\n\npub fn (t Thing) method_fn() {}\n'
		'internal/deep/deep.v':     'module mypkg\n\npub fn deep_fn() {}\n'
		'internal/nested/v.mod':    "Module {\n\tname: 'nested'\n}\n"
		'internal/nested/nested.v': 'module nested\n\npub fn nested_fn() {}\n'
	})!
	// A symlink to an already documented file must not document its symbols twice.
	os.symlink(os.real_path(os.join_path(root, 'root.v')), os.join_path(root, 'internal',
		'root_link.v'))!
	d := doc.generate(root, true, true, .auto)!
	assert d.contents.keys().sorted() == ['Thing', 'deep_fn']
	assert d.contents['Thing'].children.filter(it.name == 'method_fn').len == 1
	assert get_modules(root) == [root, os.join_path(root, 'internal', 'nested')]
}

fn test_repo_file_path_for_links_keeps_subdirs() {
	root := 'subdirs_links'
	write_subdirs_fixture(root, "\tsubdirs: ['internal']\n", {
		'root.v':         'module mypkg\n\npub fn root_fn() {}\n'
		'internal/sub.v': 'module mypkg\n\npub fn sub_fn() {}\n'
	})!
	vd := VDoc{
		cfg: Config{
			input_path: root
		}
	}
	real_root := os.real_path(root)
	assert repo_file_path_for_links(vd.links_root(), os.join_path(real_root, 'root.v')) == 'root.v'
	assert repo_file_path_for_links(vd.links_root(), os.join_path(real_root, 'internal', 'sub.v')) == 'internal/sub.v'
}

fn test_repo_file_path_for_links_keeps_external_subdirs() {
	repo := 'subdirs_external_links'
	root := os.join_path(repo, 'mypkg')
	os.mkdir_all(os.join_path(repo, '.git'))!
	write_subdirs_fixture(root, "\trepo_url: 'https://github.com/example/project'\n\trepo_branch: 'main'\n\tsubdirs: ['../shared', '../other']\n", {
		'root.v':          'module mypkg\n\npub fn root_fn() {}\n'
		'../shared/sub.v': 'module mypkg\n\n// external_fn links to [a guide](guide.md).\npub fn external_fn() {}\n'
		'../other/sub.v':  'module mypkg\n\npub fn other_fn() {}\n'
	})!
	vd := VDoc{
		cfg: Config{
			input_path: root
		}
	}
	real_repo := os.real_path(repo)
	assert repo_file_path_for_links(vd.links_root(), os.join_path(real_repo, 'mypkg', 'root.v')) == 'mypkg/root.v'
	assert repo_file_path_for_links(vd.links_root(), os.join_path(real_repo, 'shared', 'sub.v')) == 'shared/sub.v'
	assert repo_file_path_for_links(vd.links_root(), os.join_path(real_repo, 'other', 'sub.v')) == 'other/sub.v'
	res := os.exec_opt([vdoc_exe, 'doc', '-no-timestamp', '-f', 'html', '-o', '-', '-html-only-contents',
		'-comments', root])!
	assert res.output.contains('https://github.com/example/project/blob/main/shared/sub.v#L')
	assert res.output.contains('https://github.com/example/project/blob/main/other/sub.v#L')
	assert res.output.contains('https://github.com/example/project/blob/main/shared/guide.md')
}

fn test_repo_file_path_for_links_uses_base_url_manifest_root() {
	root := 'subdirs_base_url_links'
	write_subdirs_fixture(root, "\tbase_url: 'src'\n\tsubdirs: ['../shared', 'internal']\n", {
		'src/root.v':         'module mypkg\n\npub fn root_fn() {}\n'
		'src/internal/sub.v': 'module mypkg\n\npub fn internal_fn() {}\n'
		'shared/sub.v':       'module mypkg\n\npub fn external_fn() {}\n'
	})!
	vd := VDoc{
		cfg: Config{
			input_path: os.join_path(root, 'src')
		}
	}
	real_root := os.real_path(root)
	assert repo_file_path_for_links(vd.links_root(), os.join_path(real_root, 'src', 'root.v')) == 'src/root.v'
	assert repo_file_path_for_links(vd.links_root(), os.join_path(real_root, 'src', 'internal', 'sub.v')) == 'src/internal/sub.v'
	assert repo_file_path_for_links(vd.links_root(), os.join_path(real_root, 'shared', 'sub.v')) == 'shared/sub.v'
}

fn test_repo_file_path_for_links_handles_worktrees_and_file_inputs() {
	repo := 'subdirs_worktree_links'
	root := os.join_path(repo, 'mypkg')
	os.mkdir_all(repo)!
	os.write_file(os.join_path(repo, '.git'), 'gitdir: /unused/worktrees/mypkg\n')!
	write_subdirs_fixture(root, "\tsubdirs: ['../shared']\n", {
		'root.v':          'module mypkg\n\npub fn root_fn() {}\n'
		'../shared/sub.v': 'module mypkg\n\npub fn external_fn() {}\n'
	})!
	real_repo := os.real_path(repo)
	for is_multi in [false, true] {
		vd := VDoc{
			cfg: Config{
				input_path: os.join_path(root, 'root.v')
				is_multi:   is_multi
			}
		}
		assert repo_file_path_for_links(vd.links_root(), '') == ''
		assert repo_file_path_for_links(vd.links_root(), os.join_path(real_repo, 'mypkg', 'root.v')) == 'mypkg/root.v'
		assert repo_file_path_for_links(vd.links_root(), os.join_path(real_repo, 'shared', 'sub.v')) == 'shared/sub.v'
	}
}

fn test_repo_file_path_for_links_preserves_manifestless_input_roots() {
	// Keep this fixture outside the suite's v.mod created by the README test.
	fixture_root := tpath + '_links_no_manifest'
	defer {
		os.rmdir_all(fixture_root) or {}
	}
	root := os.join_path(fixture_root, 'nested')
	os.mkdir_all(root)!
	file := os.join_path(root, 'file.v')
	os.write_file(file, 'module mypkg\n')!
	for input_path in [root, file] {
		for is_multi in [false, true] {
			vd := VDoc{
				cfg: Config{
					input_path: input_path
					is_multi:   is_multi
				}
			}
			expected := if is_multi && input_path == root { 'nested/file.v' } else { 'file.v' }
			assert repo_file_path_for_links(vd.links_root(), os.real_path(file)) == expected
		}
	}
}

fn test_repo_file_path_for_links_ignores_unrelated_enclosing_checkout() {
	repo := 'links_unrelated_checkout'
	os.mkdir_all(os.join_path(repo, '.git'))!
	os.write_file(os.join_path(repo, 'v.mod'), "Module {\n\tname: 'outer'\n\trepo_url: 'https://github.com/example/outer'\n}\n")!
	for base_url in ['', 'src'] {
		root := os.join_path(repo, 'examples', if base_url == '' { 'mypkg' } else { 'mypkg_src' })
		write_subdirs_fixture(root, "\trepo_url: 'https://github.com/example/mypkg'\n\trepo_branch: 'main'\n\tbase_url: '${base_url}'\n\tsubdirs: ['internal']\n", {
			os.join_path(base_url, 'root.v'):            'module mypkg\n\n// root_fn links to [a guide](guide.md).\npub fn root_fn() {}\n'
			os.join_path(base_url, 'internal', 'sub.v'): 'module mypkg\n\npub fn sub_fn() {}\n'
		})!
		source_root := os.join_path(root, base_url)
		file := os.real_path(os.join_path(source_root, 'root.v'))
		expected := if base_url == '' { 'root.v' } else { 'src/root.v' }
		for input_path in [source_root, file] {
			for is_multi in [false, true] {
				vd := VDoc{
					cfg: Config{
						input_path: input_path
						is_multi:   is_multi
					}
				}
				assert repo_file_path_for_links(vd.links_root(), file) == expected
			}
		}
	}
	root := os.join_path(repo, 'examples', 'mypkg')
	res := os.exec_opt([vdoc_exe, 'doc', '-no-timestamp', '-f', 'html', '-o', '-', '-html-only-contents',
		'-comments', root])!
	assert res.output.contains('https://github.com/example/mypkg/blob/main/root.v#L')
	assert res.output.contains('https://github.com/example/mypkg/blob/main/internal/sub.v#L')
	assert res.output.contains('https://github.com/example/mypkg/blob/main/guide.md')
	assert !res.output.contains('/blob/main/examples/')
}

fn test_repo_file_path_for_links_keeps_manifestless_git_root() {
	repo := 'links_git_without_manifest'
	root := os.join_path(repo, 'nested')
	os.mkdir_all(root)!
	os.write_file(os.join_path(repo, '.git'), 'gitdir: /unused/worktrees/mypkg\n')!
	file := os.join_path(root, 'file.v')
	os.write_file(file, 'module mypkg\n')!
	for input_path in [root, file] {
		for is_multi in [false, true] {
			vd := VDoc{
				cfg: Config{
					input_path: input_path
					is_multi:   is_multi
				}
			}
			assert repo_file_path_for_links(vd.links_root(), os.real_path(file)) == 'nested/file.v'
		}
	}
}

fn test_vdocignore_applies_to_vmod_subdirs() {
	root := 'subdirs_ignored'
	// A subdir outside of the module folder is documented, but the default rules
	// (e.g. `testdata`) still apply to it.
	os.mkdir_all('subdirs_shared')!
	os.write_file(os.join_path('subdirs_shared', 'shared.v'), 'module mypkg\n\npub fn shared_fn() {}\n')!
	os.mkdir_all(os.join_path('subdirs_shared', 'testdata'))!
	os.write_file(os.join_path('subdirs_shared', 'testdata', 't.v'), 'module mypkg\n\npub fn shared_fixture_fn() {}\n')!
	os.mkdir_all('subdirs_link_target')!
	os.write_file(os.join_path('subdirs_link_target', 'linked.v'), 'module mypkg\n\npub fn linked_fn() {}\n')!
	os.mkdir_all('subdirs_two_links_target')!
	os.write_file(os.join_path('subdirs_two_links_target', 'two.v'), 'module mypkg\n\npub fn two_links_fn() {}\n')!
	write_subdirs_fixture(root, "\tsubdirs: ['internal', 'linked', 'ignored_link', 'allowed_link', '../subdirs_shared']\n", {
		'.vdocignore':           'private\nskip.v\n/linked\n/ignored_link/two.v\n'
		'root.v':                'module mypkg\n\npub fn root_fn() {}\n'
		'internal/sub.v':        'module mypkg\n\npub fn sub_fn() {}\n'
		'internal/skip.v':       'module mypkg\n\npub fn skipped_fn() {}\n'
		'internal/private/p.v':  'module mypkg\n\npub fn private_fn() {}\n'
		'internal/testdata/t.v': 'module mypkg\n\npub fn fixture_fn() {}\n'
	})!
	// Rules match the subdir name used in the module, even when it is a symlink.
	os.symlink(os.real_path('subdirs_link_target'), os.join_path(root, 'linked'))!
	// A file ignored through one alias is still documented when reached through another one.
	os.symlink(os.real_path('subdirs_two_links_target'), os.join_path(root, 'ignored_link'))!
	os.symlink(os.real_path('subdirs_two_links_target'), os.join_path(root, 'allowed_link'))!
	single := os.exec_opt([vdoc_exe, 'doc', '-no-timestamp', '-f', 'text', '-o', '-', root])!
	os.exec_opt([vdoc_exe, 'doc', '-no-timestamp', '-m', '-f', 'text', root])!
	multi := os.read_file(os.join_path(root, '_docs', 'mypkg.txt'))!
	for output in [single.output, multi] {
		assert output.contains('fn root_fn()')
		assert output.contains('fn sub_fn()')
		assert output.contains('fn shared_fn()')
		assert !output.contains('skipped_fn')
		assert !output.contains('private_fn')
		assert !output.contains('fixture_fn')
		assert !output.contains('shared_fixture_fn')
		assert !output.contains('linked_fn')
		assert output.contains('fn two_links_fn()')
	}
}

fn test_os_cross_labels_the_symbols_of_some_platforms() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_os_cross_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'plat.v'), 'module plat\n\npub fn everywhere() {}\n')!
	os.write_file(os.join_path(dir, 'plat_windows.c.v'), 'module plat\n\npub fn on_windows() {}\n')!
	os.write_file(os.join_path(dir, 'plat_nix.c.v'), 'module plat\n\npub fn on_unix() {}\n')!
	for platform in ['cross', 'all'] {
		res := os.exec_opt([vdoc_exe, 'doc', '-os', platform, '-f', 'text', '-o', '-', dir])!
		assert res.output.contains('fn everywhere()\n// Available on Unix only.\nfn on_unix()\n// Available on Windows only.\nfn on_windows()\n'), res.output
	}
	// In HTML, the note comes right before the signature, which the theme attaches it to.
	html := os.exec_opt([vdoc_exe, 'doc', '-os', 'cross', '-f', 'html', '-o', '-', '-html-only-contents',
		dir])!
	assert html.output.contains('<p class="platforms">Available on <strong>Windows</strong> only.</p>\n<pre class="signature">'), html.output
}

fn test_os_cross_shows_the_own_comment_of_each_declaration() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_os_cross_variants_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'lock_nix.c.v'), 'module lock\n\n// Lock uses pthreads.\n@[heap]\npub struct Lock {\n\tm int\n}\n\npub const spins = 10 // spins before sleeping\n')!
	os.write_file(os.join_path(dir, 'lock_windows.c.v'), 'module lock\n\n// Lock uses an SRWLOCK.\npub struct Lock {\n\tm voidptr\n}\n\npub const spins = 10 // how often to spin\n')!
	res := os.exec_opt([vdoc_exe, 'doc', '-os', 'cross', '-comments', '-f', 'text', '-o', '-',
		dir])!
	// A constant that is only written differently is documented once.
	assert res.output.contains('const spins = 10 // spins before sleeping\n'), res.output
	assert !res.output.contains('how often to spin'), res.output
	// Each declaration is followed by its own comment.
	assert res.output.contains('// Available on Unix only.\n@[heap]\nstruct Lock {\n\tm int\n}\n    Lock uses pthreads.\n// Available on Windows only.\nstruct Lock {\n\tm voidptr\n}\n    Lock uses an SRWLOCK.\n'), res.output
	// In HTML, each declaration shows its own attributes in its signature, not above all of them.
	html := os.exec_opt([vdoc_exe, 'doc', '-os', 'cross', '-f', 'html', '-o', '-', '-html-only-contents',
		dir])!
	assert !html.output.contains('<div class="attributes">'), html.output
	assert html.output.contains('Available on <strong>Unix</strong> only.</p>\n<pre class="signature">\n<code><span class="token attribute">@[</span>'), html.output
}

fn test_the_platform_selector_hides_the_comments_and_the_examples_of_other_declarations() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_variant_docs_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	// `sep` has another comment and example on each platform, and `home` only another example.
	os.write_file(os.join_path(dir, 'a_nix.c.v'), "module a\n\n// sep is '/' on Unix.\n// Example: assert sep() == '/'\npub fn sep() string {\n\treturn '/'\n}\n\n// home returns the home folder.\n// Example: assert home() == '/home'\npub fn home() string {\n\treturn '/home'\n}\n")!
	os.write_file(os.join_path(dir, 'a_windows.c.v'), "module a\n\n// sep is a backslash on Windows.\n// Example: assert sep(0) == 'win'\npub fn sep(i int) string {\n\treturn 'win'\n}\n\n// home returns the home folder.\n// Example: assert home(0) == 'C:'\npub fn home(i int) string {\n\treturn 'C:'\n}\n")!
	res := os.exec_opt([vdoc_exe, 'doc', '-os', 'cross', '-f', 'html', '-o', '-', '-html-only-contents',
		dir])!
	assert res.exit_code == 0, res.output
	for name, values in {
		'sep':  ["'/'", "'win'"]
		'home': ["'/home'", "'C:'"]
	} {
		section := res.output.all_after('<section id="${name}"').all_before('\t\t<section ')
		// The comment and the example of each declaration are in its element, which the platform
		// selector hides with it, and nothing of a declaration is outside of these elements.
		chunks := section.split('<div class="declaration"')
		assert chunks.len == 3, section
		assert !chunks[0].contains('<p>') && !chunks[0].contains('Example'), section
		assert section.trim_space().ends_with('</div>\n</section>'), section
		unix := chunks.filter(it.starts_with(' data-platforms="linux '))
		windows := chunks.filter(it.starts_with(' data-platforms="windows"'))
		assert unix.len == 1 && windows.len == 1, section
		assert unix[0].contains('Example') && unix[0].contains(values[0])
			&& !unix[0].contains(values[1]), section
		assert windows[0].contains('Example') && windows[0].contains(values[1])
			&& !windows[0].contains(values[0]), section
		if name == 'sep' {
			assert unix[0].contains("sep is '/' on Unix.") && !unix[0].contains('backslash')
			assert windows[0].contains('sep is a backslash on Windows.')
				&& !windows[0].contains('on Unix')
		}
	}
}

fn test_readme_plaintext_preserves_unformatted_terminal_output() {
	assert readme_plaintext('# Title\n\nA [link](https://vlang.io), **bold**, and `code`.\n\n```v\nfn main() {}\n```') == 'Title\nA link, bold, and code.\nfn main() {}'
}

fn test_ignore_rules_match_whole_components() {
	rules := IgnoreRules{
		patterns: {
			'src/a': ['old', 'foo*', 'net/http', '*.gen.v']
		}
	}
	for file in ['old', 'foo', 'foobar', 'net/http', 'x/net/http', 'abc.gen.v'] {
		assert rules.is_ignored('src/a/' + file), file
	}
	for file in ['src/ab/old', 'src/a2/old', 'src/a/badfoo', 'src/a/net/http2', 'src/a/internet/http'] {
		assert !rules.is_ignored(file), file
	}
	assert parse_arguments(['..']).input_path == '..'
}

module document

import os
import v.pref
import x.json2

const cross_test_files = {
	'plat.v':            '// File is an open file.\npub struct File {}\n\npub fn everywhere() {}\n\npub const version = 1\n'
	'plat_nix.c.v':      "pub const sep = '/'\n\npub fn (f File) close() {}\n\npub fn on_unix() {}\n\n@[flag]\npub enum Mode {\n\tread\n\twrite\n}\n"
	'plat_windows.c.v':  "pub const sep = '\\\\'\n\npub fn (f File) close() {}\n\npub fn on_windows() {}\n\n@[flag]\npub enum Mode {\n\tread\n\twrite\n}\n"
	'plat_linux.c.v':    'pub fn on_linux() {}\n'
	'flags_nix.c.v':     'pub const flag_a = C.FLAG_A\npub const flag_b = C.FLAG_B\n\n// Flags with a comment.\npub const flag_c = C.FLAG_C\npub const flag_d = C.FLAG_D\n\n// flag_e has a comment.\npub const flag_e = C.FLAG_E\n'
	'flags_windows.c.v': 'pub const flag_a = 0\npub const flag_b = 0\n'
	'plat_darwin.c.v':   'pub fn on_macos() {}\n'
	'plat_bsd.c.v':      'pub fn on_bsd() {}\n'
	'plat_android.c.v':  'pub fn on_android() {}\n'
	'fb_default.c.v':    'pub fn fallback() {}\n'
	'fb_linux.c.v':      'pub fn fallback() {}\n'
}

fn cross_test_module(name string) !string {
	dir := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	for file, source in cross_test_files {
		os.write_file(os.join_path(dir, file), 'module plat\n\n' + source)!
	}
	return dir
}

fn test_cross_documents_the_symbols_of_all_platforms_with_their_platforms() {
	dir := cross_test_module('vdoc_cross')!
	defer { os.rmdir_all(dir) or {} }
	d := generate(dir, true, true, .cross)!
	// The symbols of files that are compiled for all platforms have no platforms.
	assert d.contents['everywhere']!.platforms == []
	// A `_default` file is compiled where no other file replaces it.
	assert d.contents['fallback']!.platforms == []
	assert d.contents['on_linux']!.platforms == [.linux]
	assert d.contents['on_macos']!.platforms == [.macos]
	assert d.contents['on_windows']!.platforms == [.windows]
	assert d.contents['on_android']!.platforms == [.android, .termux]
	// The compiler builds `_bsd` files for macOS too.
	assert d.contents['on_bsd']!.platforms == [.macos, .freebsd, .openbsd, .netbsd, .dragonfly]
	plain := fn (name string) string {
		return name
	}
	assert platforms_note(d.contents['on_windows']!.platforms, plain) == 'Available on Windows only.'
	assert platforms_note(d.contents['on_unix']!.platforms, plain) == 'Available on Unix only.'
	assert platforms_note(d.contents['on_android']!.platforms, plain) == 'Available on Android and Termux only.'
	assert platforms_note(d.contents['on_bsd']!.platforms, plain) == 'Available on macOS, FreeBSD, OpenBSD, NetBSD and DragonFly BSD only.'
	assert platforms_note(cross_platforms.filter(it !in [.ios, .haiku]), plain) == 'Available on all platforms except iOS and Haiku.'
	assert platforms_note(d.contents['everywhere']!.platforms, plain) == ''
	// Each output format emphasizes the platform names in its own way.
	assert platforms_note([.windows], fn (name string) string {
		return '<strong>${name}</strong>'
	}) == 'Available on <strong>Windows</strong> only.'
}

fn test_cross_documents_a_symbol_of_several_platforms_once() {
	dir := cross_test_module('vdoc_cross_merge')!
	defer { os.rmdir_all(dir) or {} }
	d := generate(dir, true, true, .cross)!
	// `_nix` and `_windows` together are all platforms.
	file_methods := d.contents['File']!.children.filter(it.name == 'close')
	assert file_methods.len == 1
	assert file_methods[0].platforms == []
	// A constant with a different value on each platform is documented with each value, like
	// the variants of a function.
	consts := d.contents['Constants']!.children.filter(child_key(it) == 'sep')
	assert consts.map(it.content) == ["pub const sep = '/'"]
	assert platforms_note(consts[0].platforms, fn (name string) string {
		return name
	}) == 'Available on Unix only.'
	assert consts[0].variants.map(it.content) == [r"pub const sep = '\\'"]
	assert consts[0].variants[0].platforms == [.windows]
	mode := d.contents['Mode']!
	assert mode.platforms == []
	assert mode.children.filter(it.name == 'has').len == 1
	assert d.contents['Mode.from']!.platforms == []
	assert d.contents['Mode.zero']!.platforms == []
}

fn test_cross_groups_the_constants_of_the_same_platforms() {
	dir := cross_test_module('vdoc_cross_groups')!
	defer { os.rmdir_all(dir) or {} }
	d := generate(dir, true, true, .cross)!
	consts := d.contents['Constants']!.children.filter(child_key(it).starts_with('flag_'))
	// A constant with a doc comment starts a new group, which the constants after it join. A
	// constant with a value for each platform is not in a group, so it has all its values.
	assert consts.map(it.content) == [
		'pub const flag_a = C.FLAG_A',
		'pub const flag_b = C.FLAG_B',
		'pub const flag_c = C.FLAG_C\npub const flag_d = C.FLAG_D',
		'pub const flag_e = C.FLAG_E',
	]
	assert consts.map(it.variants.map(it.content)) == [
		['pub const flag_a = 0'],
		['pub const flag_b = 0'],
		[]string{},
		[]string{},
	]
	assert consts.map(it.comments.len) == [0, 0, 1, 1]
	unix := cross_platforms.len - 1
	assert consts.map(it.platforms.len) == [unix, unix, unix, unix]
}

fn test_cross_documents_each_different_declaration_of_a_symbol() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_cross_variants_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	files := {
		// The methods come before the types in these files.
		'a_nix.c.v':     'module v\n\npub fn (c Ctx) size() int {\n\treturn 0\n}\n'
		'a_windows.c.v': 'module v\n\npub fn (c Ctx) size() int {\n\treturn 0\n}\n'
		// Ctx has another field on Windows, and run() only differs in how it is written.
		'b_nix.c.v':     'module v\n\n// Ctx is a context.\npub struct Ctx {\npub:\n\tfd int // the file\n}\n\n@[inline]\npub fn run(mut s Ctx, n int) {}\n'
		'b_windows.c.v': 'module v\n\n// Ctx is a context.\npub struct Ctx {\npub:\n\tfd     int\n\thandle voidptr\n}\n\npub fn run(mut ctx Ctx, count int) {}\n'
	}
	for file, source in files {
		os.write_file(os.join_path(dir, file), source)!
	}
	d := generate(dir, true, true, .cross)!
	ctx := d.contents['Ctx']!
	assert ctx.kind == .struct
	assert ctx.platforms.len == cross_platforms.len - 1
	assert ctx.variants.len == 1
	assert ctx.variants[0].platforms == [.windows]
	assert ctx.variants[0].content.contains('handle voidptr')
	assert ctx.children.map(it.name) == ['size']
	assert ctx.children[0].platforms == []
	run := d.contents['run']!
	assert run.variants == []
	assert run.platforms == []
}

fn test_declaration_shape_leaves_out_what_does_not_change_a_declaration() {
	assert declaration_shape('@[inline]\npub fn run(mut s Server, n int) !') == declaration_shape('fn run(mut server Server, count int) !')
	assert declaration_shape('pub fn (mut s Sem) destroy()') != declaration_shape('pub fn (s Sem) destroy()')
	assert declaration_shape('struct A {\n\tx int // the x\n}') == declaration_shape('struct A {\n\tx   int\n}')
	assert declaration_shape('struct A {\n\tx int\n}') != declaration_shape('struct A {\n\tx u8\n}')
	assert without_parameter_names('fn (mut s Server) map[T](f fn (int) int, shared m Map) (int, string)') == 'fn (mut Server) map[T](fn (int) int, shared Map) (int, string)'
	assert without_parameter_names('fn f(int, string)') == 'fn f(int, string)'
	assert declaration_shape('union U {\n\ttype int\n}') == declaration_shape('union U {\n\t@type int\n}')
	// A `//` inside of a string does not start a comment.
	assert declaration_shape("struct A {\n\turl string = 'https://vlang.io' // the site\n}") == declaration_shape("struct A {\n\turl string = 'https://vlang.io'\n}")
	assert declaration_shape("struct A {\n\turl string = 'https://a'\n}") != declaration_shape("struct A {\n\turl string = 'https://b'\n}")
	// An unused parameter is named `_`.
	assert declaration_shape('fn f(pid int, mut m Map)') == declaration_shape('fn f(_ int, mut _ Map)')
}

fn test_a_single_platform_has_no_platform_labels() {
	dir := cross_test_module('vdoc_cross_single')!
	defer { os.rmdir_all(dir) or {} }
	d := generate(dir, true, true, .windows)!
	assert 'on_windows' in d.contents
	assert 'on_linux' !in d.contents
	for _, node in d.contents {
		assert node.platforms == []
	}
}

fn test_child_key_of_a_constant_is_its_name() {
	assert child_key(DocNode{
		kind:    .const_group
		content: "pub const sep = '/'"
	}) == 'sep'
	assert child_key(DocNode{
		kind:    .const_group
		content: '@[markused]\nconst max = 10'
	}) == 'max'
	assert child_key(DocNode{
		name: 'close'
		kind: .method
	}) == 'close'
}

fn test_the_compiler_supports_all_cross_platforms() {
	// The files of a platform that the compiler does not know would be the ones of the host.
	for platform in cross_platforms {
		pref.target_from('${platform}', 'amd64') or { assert false, '${platform}: ${err}' }
	}
}

fn test_a_doc_comment_on_one_platform_documents_the_symbol() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_cross_one_comment_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'a_nix.c.v'), 'module a\n\npub fn run() {}\n')!
	os.write_file(os.join_path(dir, 'a_windows.c.v'), 'module a\n\n// run runs.\npub fn run() {}\n')!
	d := generate(dir, true, true, .cross)!
	assert d.contents['run']!.platforms == []
	assert d.contents['run']!.merge_comments().trim_space() == 'run runs.'
}

fn test_cross_documents_apart_the_declarations_with_other_comments() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_cross_other_comments_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'a_nix.c.v'), 'module a\n\n// run runs.\npub fn run() {}\n\n// stop stops.\npub fn stop() {}\n\n// wait waits.\n// Example: assert true\npub fn wait() {}\n')!
	os.write_file(os.join_path(dir, 'a_windows.c.v'), 'module a\n\n// run does nothing on Windows.\npub fn run() {}\n\n// stop stops.\npub fn stop() {}\n\n// wait waits.\n// Example: assert false\npub fn wait() {}\n')!
	d := generate(dir, true, true, .cross)!
	// The same declaration with another comment, or other examples, is not documented with the
	// comment of another platform.
	for name in ['run', 'wait'] {
		node := d.contents[name]!
		assert node.platforms.len > 0 && node.variants.len == 1, name
		assert node.variants[0].content == node.content, name
		assert node.variants[0].platforms != node.platforms, name
	}
	assert d.contents['run']!.merge_comments().trim_space() != d.contents['run']!.variants[0].merge_comments().trim_space()
	// The same comment documents all the platforms once.
	assert d.contents['stop']!.platforms == []
	assert d.contents['stop']!.variants.len == 0
}

fn test_available_on_host() {
	host := host_platform()
	assert available_on_host(DocNode{})
	assert available_on_host(DocNode{
		platforms: [host]
	})
	other := if host == .windows { Platform.linux } else { Platform.windows }
	assert !available_on_host(DocNode{
		platforms: [other]
	})
	// A variant for the host makes the symbol available.
	assert available_on_host(DocNode{
		platforms: [other]
		variants:  [DocNode{
			platforms: [host]
		}]
	})
}

fn test_merge_platforms() {
	assert merge_platforms([.linux], [.windows]) == [.linux, .windows]
	assert merge_platforms([.windows], [.linux, .windows]) == [.linux, .windows]
	// No platforms means all of them.
	assert merge_platforms([], [.linux]) == []
	assert merge_platforms(cross_platforms.filter(it != .windows), [.windows]) == []
}

fn test_cross_preserves_distinct_string_values_of_platform_constants() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_cross_string_constants_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'value_nix.c.v'), "module value\n\npub const text = 'two  spaces'\n")!
	os.write_file(os.join_path(dir, 'value_windows.c.v'), "module value\n\npub const text = 'two spaces'\n")!
	d := generate(dir, true, true, .cross)!
	values := d.contents['Constants']!.children
	assert values.len == 1
	assert values[0].platforms.len == cross_platforms.len - 1
	assert values[0].variants.map(it.content) == ["pub const text = 'two spaces'"]
	assert values[0].variants[0].platforms == [.windows]
}

fn test_declaration_shape_preserves_string_literal_contents() {
	assert declaration_shape("pub const text = 'two  spaces'") != declaration_shape("pub const text = 'two spaces'")
	assert declaration_shape("pub const text = 'word @type'") != declaration_shape("pub const text = 'word type'")
	assert declaration_shape("pub const text = 'two\tspaces'") != declaration_shape("pub const text = 'two spaces'")
	assert declaration_shape("pub const text = 'one\n  two'") != declaration_shape("pub const text = 'one\n two'")
	assert declaration_shape("pub const text = r'one\\' // ignored") == declaration_shape("pub const text = r'one\\'")
}

fn test_cross_selects_the_host_variants_examples() {
	host := host_platform()
	if host == .cross {
		return
	}
	other := if host == .windows { Platform.linux } else { Platform.windows }
	host_suffix := if host == .macos { 'darwin' } else { host.str() }
	dir := os.join_path(os.vtmp_dir(), 'vdoc_cross_host_examples_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'a_${other}.c.v'), 'module demo\n\n// shared is the other form.\n// Example: assert false\npub fn shared() int { return 1 }\n')!
	os.write_file(os.join_path(dir, 'b_${host_suffix}.c.v'), "module demo\n\n// shared is the host form.\n// Example: assert true\npub fn shared() string { return '' }\n")!
	d := generate(dir, true, true, .cross)!
	node := d.contents['shared']!
	assert node.platforms == [other]
	assert available_on_host(node)
	declarations := declarations_on_host(node)
	assert declarations.len == 1
	assert declarations[0].platforms == [host]
	assert declarations[0].examples().map(it.trim_space()) == ['assert true']
	assert declarations_on_host(DocNode{
		content: 'pub fn everywhere()'
	}).len == 1
	assert declarations_on_host(DocNode{
		platforms: [other]
	}) == []
}

fn test_cross_selects_host_examples_when_identical_declarations_are_merged() {
	host := host_platform()
	if host == .cross {
		return
	}
	other := if host == .windows { Platform.linux } else { Platform.windows }
	host_suffix := if host == .macos { 'darwin' } else { host.str() }
	dir := os.join_path(os.vtmp_dir(), 'vdoc_cross_merged_host_examples_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	other_file := os.join_path(dir, 'a_${other}.c.v')
	host_file := os.join_path(dir, 'b_${host_suffix}.c.v')
	os.write_file(other_file, 'module demo\n\n// shared is the other form.\n// Example: assert false\npub fn shared() {}\n\n// undocumented has no host comment.\n// Example: assert false\npub fn undocumented() {}\n')!
	os.write_file(host_file, 'module demo\n\n// shared is the host form.\n// Example: assert true\npub fn shared() {}\n\npub fn undocumented() {}\n')!
	d := generate(dir, true, true, .cross)!
	node := d.contents['shared']!
	// With other comments, the declarations are documented apart, each with its examples.
	assert node.variants.len == 1
	assert !json2.encode(node).contains('host_example_source')
	declarations := declarations_on_host(node)
	assert declarations.len == 1
	assert declarations[0].examples().map(it.trim_space()) == ['assert true']
	assert declarations[0].file_path == os.real_path(host_file)
	assert declarations_on_host(d.contents['undocumented']!)[0].examples().len == 0
}

fn test_cross_keeps_the_hosts_empty_examples_after_all_platforms_are_merged() {
	host := host_platform()
	if host == .cross {
		return
	}
	mut node := DocNode{
		name:      'shared'
		content:   'pub fn shared()'
		platforms: [host]
		file_path: 'host.v'
	}
	for platform in cross_platforms.filter(it != host) {
		node = merge_declaration(node, DocNode{
			name:      'shared'
			content:   node.content
			platforms: [platform]
			comments:  [DocComment{
				text: '\x01 Example: assert false'
			}]
		})
	}
	assert node.platforms.len == 0
	assert node.examples().len == 1
	declarations := declarations_on_host(node)
	assert declarations.len == 1
	assert declarations[0].examples().len == 0
	assert declarations[0].file_path == 'host.v'
}

fn test_get_parent_mod_stops_at_current_vmod_issue_14224() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'vdoc_get_parent_mod_issue_14224_${os.getpid()}')
	os.rmdir_all(tmp_dir) or {}
	defer {
		os.rmdir_all(tmp_dir) or {}
	}
	project_dir := os.join_path(tmp_dir, 'project')
	os.mkdir_all(project_dir)!
	os.write_file(os.join_path(tmp_dir, 'test.v'), 'l := []fn')!
	os.write_file(os.join_path(project_dir, 'v.mod'), '')!
	os.write_file(os.join_path(project_dir, 'project.v'), 'module project')!
	assert get_parent_mod(project_dir)! == ''
}

fn test_lookup_module_with_path_finds_current_project_root_issue_9170() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'vdoc_lookup_module_issue_9170_${os.getpid()}')
	os.rmdir_all(tmp_dir) or {}
	defer {
		os.rmdir_all(tmp_dir) or {}
	}
	project_dir := os.join_path(tmp_dir, 'issue9170')
	os.mkdir_all(project_dir)!
	os.write_file(os.join_path(project_dir, 'v.mod'), "Module {\n\tname: 'issue9170'\n}\n")!
	os.write_file(os.join_path(project_dir, 'main.v'), 'module main\n')!
	assert lookup_module_with_path('issue9170', project_dir)! == os.real_path(project_dir)
}

fn test_lookup_module_with_path_uses_vmod_source_root_issue_9170() {
	tmp_dir := os.join_path(os.vtmp_dir(),
		'vdoc_lookup_module_source_root_issue_9170_${os.getpid()}')
	os.rmdir_all(tmp_dir) or {}
	defer {
		os.rmdir_all(tmp_dir) or {}
	}
	project_dir := os.join_path(tmp_dir, 'project_dir')
	source_root := os.join_path(project_dir, 'src')
	os.mkdir_all(source_root)!
	os.write_file(os.join_path(project_dir, 'v.mod'),
		"Module {\n\tname: 'issue9170'\n\tbase_url: 'src'\n}\n")!
	os.write_file(os.join_path(source_root, 'main.v'), 'module main\n')!
	assert lookup_module_with_path('issue9170', project_dir)! == os.real_path(source_root)
	assert lookup_module_with_path('issue9170', source_root)! == os.real_path(source_root)
}

fn test_lookup_module_with_path_stops_at_module_search_boundary() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'vdoc_lookup_boundary_${os.getpid()}')
	os.rmdir_all(tmp_dir) or {}
	defer {
		os.rmdir_all(tmp_dir) or {}
	}
	parent_dir := os.join_path(tmp_dir, 'parent')
	project_dir := os.join_path(parent_dir, 'project')
	mod_name := 'vdoc_boundary_${os.getpid()}'
	mod_dir := os.join_path(parent_dir, mod_name)
	os.mkdir_all(project_dir)!
	os.mkdir_all(mod_dir)!
	os.write_file(os.join_path(mod_dir, 'module.v'), 'module ${mod_name}\n')!
	assert lookup_module_with_path(mod_name, project_dir)! == os.real_path(mod_dir)
	os.write_file(os.join_path(project_dir, '.v.mod.stop'), '')!
	if path := lookup_module_with_path(mod_name, project_dir) {
		assert false, 'vdoc found a module above the boundary: ${path}'
	} else {
		assert err.msg().contains('not found')
	}
}

fn test_module_parent_for_docs_stops_at_module_search_boundary() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'vdoc_module_name_boundary_${os.getpid()}')
	os.rmdir_all(tmp_dir) or {}
	defer {
		os.rmdir_all(tmp_dir) or {}
	}
	parent_dir := os.join_path(tmp_dir, 'parent')
	project_dir := os.join_path(parent_dir, 'project')
	mod_dir := os.join_path(project_dir, 'foo')
	os.mkdir_all(mod_dir)!
	os.write_file(os.join_path(parent_dir, 'main.v'), 'module main\nfn main() {}\n')!
	os.write_file(os.join_path(mod_dir, 'foo.v'), 'module foo\npub fn value() int { return 1 }\n')!
	assert module_parent_for_docs(mod_dir, 'foo') == 'project'
	doc_before := generate(mod_dir, false, true, .auto) or { panic(err) }
	assert doc_before.head.name == 'project.foo'
	os.write_file(os.join_path(project_dir, '.v.mod.stop'), '')!
	assert module_parent_for_docs(mod_dir, 'foo') == ''
	doc_after := generate(mod_dir, false, true, .auto) or { panic(err) }
	assert doc_after.head.name == 'foo'
}

fn test_module_parent_for_docs_vlib_shortcut_stops_at_module_search_boundary() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'vdoc_vlib_module_name_boundary_${os.getpid()}')
	os.rmdir_all(tmp_dir) or {}
	defer {
		os.rmdir_all(tmp_dir) or {}
	}
	project_dir := os.join_path(tmp_dir, 'vlib', 'project')
	mod_dir := os.join_path(project_dir, 'foo')
	os.mkdir_all(mod_dir)!
	os.write_file(os.join_path(mod_dir, 'foo.v'), 'module foo\npub fn value() int { return 1 }\n')!
	assert module_parent_for_docs(mod_dir, 'foo') == 'project'
	os.write_file(os.join_path(project_dir, '.v.mod.stop'), '')!
	assert module_parent_for_docs(mod_dir, 'foo') == ''
	doc := generate(mod_dir, false, true, .auto) or { panic(err) }
	assert doc.head.name == 'foo'
}

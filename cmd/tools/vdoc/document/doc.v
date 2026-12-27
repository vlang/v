module document

import os
import time
import v.flat
import v.parser
import v.pref
import v.token
import v.types
import v.util
import v.vmod

// SymbolKind categorizes the symbols it documents.
pub enum SymbolKind {
	none
	const_group
	constant
	variable
	function
	method
	interface
	typedef
	enum
	enum_field
	struct
	struct_field
}

pub enum Platform {
	auto
	ios
	macos
	linux
	windows
	freebsd
	openbsd
	netbsd
	dragonfly
	js
	android
	termux
	solaris
	serenity
	plan9
	vinix
	haiku
	raw
	cross
}

// Position is the source position retained by vdoc.
pub struct Position {
pub:
	line_nr   int
	last_line int
	offset    int
}

// platform_from_string converts a command-line platform name.
pub fn platform_from_string(platform_str string) !Platform {
	return match platform_str {
		'all', 'cross' { .cross }
		'linux', 'nix' { .linux }
		'windows' { .windows }
		'ios' { .ios }
		'macos' { .macos }
		'freebsd' { .freebsd }
		'openbsd' { .openbsd }
		'netbsd' { .netbsd }
		'dragonfly' { .dragonfly }
		'js' { .js }
		'solaris' { .solaris }
		'serenity' { .serenity }
		'plan9' { .plan9 }
		'vinix' { .vinix }
		'android' { .android }
		'termux' { .termux }
		'haiku' { .haiku }
		'raw' { .raw }
		'' { .auto }
		else { return error('vdoc: invalid platform `${platform_str}`') }
	}
}

// platform_from_filename returns the platform suffix of a V source file.
pub fn platform_from_filename(filename string) Platform {
	stem := filename.all_before_last('.v').all_before_last('.c')
	suffix := stem.all_after_last('_')
	mut platform := platform_from_string(suffix) or { Platform.cross }
	if platform == .auto {
		platform = .cross
	}
	return platform
}

// cross_platforms are the platforms that `v doc -os cross` documents together.
pub const cross_platforms = [Platform.linux, .macos, .windows, .freebsd, .openbsd, .netbsd, .dragonfly,
	.android, .termux, .ios, .solaris, .haiku, .serenity, .vinix]

// display_name returns the name of a platform as it is written in prose, like `macOS`.
pub fn (p Platform) display_name() string {
	return match p {
		.ios { 'iOS' }
		.macos { 'macOS' }
		.linux { 'Linux' }
		.windows { 'Windows' }
		.freebsd { 'FreeBSD' }
		.openbsd { 'OpenBSD' }
		.netbsd { 'NetBSD' }
		.dragonfly { 'DragonFly BSD' }
		.js { 'JavaScript' }
		.android { 'Android' }
		.termux { 'Termux' }
		.solaris { 'Solaris' }
		.serenity { 'SerenityOS' }
		.plan9 { 'Plan 9' }
		.vinix { 'Vinix' }
		.haiku { 'Haiku' }
		.raw { 'raw' }
		.auto, .cross { 'all platforms' }
	}
}

// platforms_note returns a sentence that tells which platforms a symbol is available on, like
// `Available on Windows only.` or `Available on all platforms except iOS and Haiku.`. Each
// platform name is passed through `emphasize`, like `<strong>Windows</strong>` for HTML.
// It is empty for a symbol that is available on all platforms.
pub fn platforms_note(platforms []Platform, emphasize fn (string) string) string {
	if platforms.len == 0 {
		return ''
	}
	missing := cross_platforms.filter(it !in platforms)
	// The `_nix` files are compiled for all platforms but Windows.
	if missing == [Platform.windows] {
		return 'Available on ${emphasize('Unix')} only.'
	}
	if missing.len < platforms.len {
		return 'Available on all platforms except ${join_names(missing, emphasize)}.'
	}
	return 'Available on ${join_names(platforms, emphasize)} only.'
}

// join_names joins the names of `platforms` like `Linux, macOS and Windows`.
fn join_names(platforms []Platform, emphasize fn (string) string) string {
	names := platforms.map(emphasize(it.display_name()))
	if names.len == 1 {
		return names[0]
	}
	return names[..names.len - 1].join(', ') + ' and ' + names.last()
}

// child_key returns what tells a child of a symbol apart from its other children: its name, or
// for a constant, which has no name of its own in the docs, the name that it declares.
pub fn child_key(node DocNode) string {
	if node.kind != .const_group {
		return node.name
	}
	lines := node.content.split('\n')
	mut i := 0
	for i < lines.len && lines[i].starts_with('@[') {
		i++
	}
	if i == lines.len {
		return node.content
	}
	return lines[i].trim_string_left('pub ').trim_string_left('const ').all_before('=').trim_space()
}

// merge_platforms returns the platforms of a symbol that is declared for both `a` and `b`.
// No platforms means all of them.
fn merge_platforms(a []Platform, b []Platform) []Platform {
	if a.len == 0 || b.len == 0 {
		return []
	}
	merged := cross_platforms.filter(it in a || it in b)
	if merged.len == cross_platforms.len {
		return []
	}
	return merged
}

// str returns the display label of a symbol kind.
pub fn (sk SymbolKind) str() string {
	return match sk {
		.const_group { 'Constants' }
		.function, .method { 'fn' }
		.interface { 'interface' }
		.typedef { 'type' }
		.enum { 'enum' }
		.struct { 'struct' }
		else { '' }
	}
}

pub struct Doc {
pub mut:
	base_path           string
	filename            string
	pos                 int
	pub_only            bool = true
	with_comments       bool = true
	with_pos            bool
	with_head           bool = true
	is_vlib             bool
	time_generated      time.Time
	head                DocNode
	contents            map[string]DocNode
	scoped_contents     map[string]DocNode
	parent_mod_name     string
	orig_mod_name       string
	extract_vars        bool
	filter_symbol_names []string
	common_symbols      []string
	platform            Platform
	// keep_subdir_file, when set, selects which files of the v.mod `subdirs` get documented
	// (vdoc uses it to apply `.vdocignore`). It receives their path as declared in `subdirs`.
	keep_subdir_file fn (path string) bool = unsafe { nil }
mut:
	// generated_names are the names in `contents` of the static methods that the compiler
	// generates for enums. A declaration with the same name replaces them, like a `Color.from`
	// that is declared after the enum `Color`.
	generated_names map[string]bool
	// Declared static methods replace generated helpers even when they are private.
	declared_static_names map[string]bool
	// file_platforms are the platforms that each file is compiled for, with `-os cross`.
	// Files that are compiled for all of them are not listed.
	file_platforms map[string][]Platform
	// child_indices are the indices of the children of a parent, by the parent's name and the
	// child's `child_key`, so that a child that is declared again is found without a scan.
	child_indices map[string][]int
}

pub struct DocNode {
pub mut:
	name        string
	content     string
	comments    []DocComment
	pos         Position
	file_path   string
	kind        SymbolKind
	tags        []string
	parent_name string
	return_type string
	children    []DocNode
	attrs       map[string]string @[json: attributes]
	from_scope  bool
	is_pub      bool @[json: public]
	platform    Platform
	// platforms are the platforms that the symbol is available on, with `-os cross`.
	// It is empty for a symbol that is available on all of them.
	platforms []Platform @[omitempty]
	// variants are the other declarations of the symbol, with `-os cross`, when it is declared
	// differently for some platforms, like a struct with other fields on Windows.
	variants    []DocNode @[omitempty]
	is_readme   bool
	frontmatter map[string]string
mut:
	// Identical declarations share their displayed comment, but examples must use the host's
	// original comment and location, including when that declaration has no examples.
	host_example_source ?HostExampleSource @[json: '-']
}

struct HostExampleSource {
	comments  []DocComment
	file_path string
	pos       Position
}

struct FlatScopeMatch {
mut:
	id        flat.NodeId = flat.empty_node
	ancestors []flat.NodeId
	depth     int = -1
}

// new_vdoc_preferences creates permissive parser preferences for vdoc.
pub fn new_vdoc_preferences() &pref.Preferences {
	mut prefs := pref.new_preferences()
	prefs.enable_globals = true
	prefs.is_fmt = true
	return prefs
}

// new creates a documentation collector rooted at input_path.
pub fn new(input_path string) Doc {
	return Doc{
		base_path:       os.real_path(input_path)
		head:            DocNode{}
		contents:        map[string]DocNode{}
		scoped_contents: map[string]DocNode{}
		time_generated:  time.now()
	}
}

fn (mut d Doc) add_node(mut node DocNode) {
	if node.parent_name != '' {
		parent_name := node.parent_name
		if parent_name !in d.contents {
			d.contents[parent_name] = DocNode{
				name: parent_name
				kind: if parent_name == 'Constants' { .const_group } else { .typedef }
			}
		}
		if parent_name == 'Constants' {
			node.parent_name = ''
		}
		// A child that is declared for several platforms, like a method in `_nix.c.v` and
		// `_windows.c.v`, is documented once, for all of them. A constant whose value differs,
		// like `rtld_now = C.RTLD_NOW` on Unix and `rtld_now = 0` on Windows, is documented with
		// each of its values, like the variants of a function.
		index_key := parent_name + '\n' + child_key(node)
		children := d.contents[parent_name].children
		for i in d.child_indices[index_key] {
			child := children[i]
			if child.kind == node.kind {
				d.contents[parent_name].children[i] = merge_declaration(child, node)
				return
			}
		}
		d.child_indices[index_key] << children.len
		d.contents[parent_name].children << node
		return
	}
	if node.name !in d.contents || node.name in d.generated_names {
		d.generated_names.delete(node.name)
		d.contents[node.name] = node
		return
	}
	existing := d.contents[node.name]
	// The methods of a type can come before it, in an empty node that the type replaces.
	if existing.kind == .typedef && existing.content == '' && node.kind != .none {
		children := existing.children.clone()
		d.contents[node.name] = node
		d.contents[node.name].children = children
		return
	}
	d.contents[node.name] = merge_declaration(existing, node)
}

// merge_declaration returns `main`, a documented symbol, with another declaration of it,
// `node`, added. With `-os cross`, a symbol can be declared for several platforms, and is
// documented once for each different declaration, or doc comment, as `variants` of the first one.
fn merge_declaration(main DocNode, node DocNode) DocNode {
	mut merged := main
	// Without platforms, like for a single platform, the first declaration is documented.
	if main.platforms.len == 0 || node.platforms.len == 0 {
		merged.platforms = []
		merged.host_example_source = merged_host_example_source(main, node)
		return merged
	}
	shape := declaration_shape(node.content)
	if declaration_shape(main.content) == shape && same_doc(main, node) {
		merged.platforms = merge_platforms(main.platforms, node.platforms)
		merged.host_example_source = merged_host_example_source(main, node)
		// The doc comment can be written on only one of the platforms.
		if merged.comments.len == 0 {
			merged.comments = node.comments
		}
		return merged
	}
	for i, variant in main.variants {
		if declaration_shape(variant.content) == shape && same_doc(variant, node) {
			merged.variants[i].platforms = merge_platforms(variant.platforms, node.platforms)
			merged.variants[i].host_example_source = merged_host_example_source(variant, node)
			if variant.comments.len == 0 {
				merged.variants[i].comments = node.comments
			}
			return merged
		}
	}
	merged.variants << DocNode{
		...node
		children: []
	}
	return merged
}

// same_doc reports whether the declarations `a` and `b` of a symbol have the same doc comment
// and examples, or one of them has none, so that they can be documented together. Otherwise, a
// platform would show the comment of another one.
fn same_doc(a DocNode, b DocNode) bool {
	return a.comments.len == 0 || b.comments.len == 0
		|| (a.merge_comments_without_examples() == b.merge_comments_without_examples()
			&& a.examples() == b.examples())
}

fn host_example_source(node DocNode) ?HostExampleSource {
	if source := node.host_example_source {
		return source
	}
	if node.platforms.len > 0 && host_platform() !in node.platforms {
		return none
	}
	return HostExampleSource{
		comments:  node.comments
		file_path: node.file_path
		pos:       node.pos
	}
}

fn merged_host_example_source(main DocNode, node DocNode) ?HostExampleSource {
	if source := host_example_source(main) {
		return source
	}
	return host_example_source(node)
}

// host_platform returns the platform that vdoc runs on, or `.cross` for another one.
pub fn host_platform() Platform {
	return $if windows { Platform.windows } $else $if macos { Platform.macos } $else $if linux { Platform.linux } $else $if freebsd { Platform.freebsd } $else $if openbsd { Platform.openbsd } $else $if netbsd { Platform.netbsd } $else { Platform.cross }
}

// available_on_host reports whether the symbol `node` can be used on the platform that vdoc runs
// on, like to run its examples.
pub fn available_on_host(node DocNode) bool {
	platforms := all_platforms(node)
	return platforms.len == 0 || host_platform() in platforms
}

// declarations_on_host returns the declarations of node whose examples can run on this host.
// Each declaration is checked separately because its variants can have different examples.
pub fn declarations_on_host(node DocNode) []DocNode {
	mut declarations := []DocNode{}
	if node.platforms.len == 0 || host_platform() in node.platforms {
		if source := node.host_example_source {
			declarations << DocNode{
				...node
				comments:  source.comments
				file_path: source.file_path
				pos:       source.pos
			}
		} else {
			declarations << node
		}
	}
	for variant in node.variants {
		declarations << declarations_on_host(variant)
	}
	return declarations
}

// all_platforms returns the platforms that a symbol is available on, with all its variants.
// The group of all the constants of a module is available wherever one of them is.
pub fn all_platforms(node DocNode) []Platform {
	if node.kind == .const_group && node.children.len > 0 {
		mut platforms := all_platforms(node.children[0])
		for child in node.children[1..] {
			platforms = merge_platforms(platforms, all_platforms(child))
		}
		return platforms
	}
	mut platforms := node.platforms.clone()
	for variant in node.variants {
		platforms = merge_platforms(platforms, variant.platforms)
	}
	return platforms
}

// declaration_shape returns what a declaration declares, without what does not change it:
// its attributes, comments and layout, and the names of the parameters of a function.
// Two declarations of a symbol with the same shape are documented as one.
fn declaration_shape(content string) string {
	mut code := []u8{}
	mut quote := u8(0)
	mut raw_string := false
	mut attribute_depth := 0
	mut pending_space := false
	for i := 0; i < content.len; i++ {
		c := content[i]
		if quote != 0 {
			if attribute_depth == 0 {
				code << c
			}
			if c == `\\` && !raw_string && i + 1 < content.len {
				i++
				if attribute_depth == 0 {
					code << content[i]
				}
			} else if c == quote {
				quote = 0
			}
			continue
		}
		if c == `/` && i + 1 < content.len && content[i + 1] == `/` {
			for i < content.len && content[i] != `\n` {
				i++
			}
			pending_space = true
			continue
		}
		if c == `@` && i + 1 < content.len && content[i + 1] == `[` {
			attribute_depth++
			i++
			continue
		}
		if c in [`'`, `"`, `\``] {
			quote = c
			raw_string = i > 0 && content[i - 1] == `r`
		}
		if attribute_depth > 0 {
			if c == `[` {
				attribute_depth++
			} else if c == `]` {
				attribute_depth--
			}
			continue
		}
		if c.is_space() {
			pending_space = true
			continue
		}
		// A keyword used as a name can have an `@` prefix, like `@type`.
		if c == `@` {
			continue
		}
		if pending_space && code.len > 0 {
			code << ` `
		}
		pending_space = false
		code << c
	}
	shape := code.bytestr().trim_string_left('pub ')
	if shape.starts_with('fn ') {
		return without_parameter_names(shape)
	}
	return shape
}

// without_parameter_names removes the names of the receiver and the parameters of the function
// signature `sig`, like `fn (mut s Server) run(a int)` -> `fn (mut Server) run(int)`.
fn without_parameter_names(sig string) string {
	mut result := 'fn '
	mut rest := sig['fn '.len..]
	if rest.starts_with('(') {
		end := closing_index(rest, 0)
		result += '(' + without_names(rest[1..end]) + ') '
		rest = rest[end + 1..].trim_space()
	}
	mut start := 0
	for start < rest.len && rest[start] != `(` {
		if rest[start] == `[` {
			start = closing_index(rest, start)
		}
		start++
	}
	if start >= rest.len {
		return result + rest
	}
	end := closing_index(rest, start)
	return result + rest[..start] + '(' + without_names(rest[start + 1..end]) + ')' + rest[end + 1..]
}

// without_names removes the names from the comma separated parameters in `params`, like
// `mut a int, b fn (int) int` -> `mut int, fn (int) int`.
fn without_names(params string) string {
	mut param_types := []string{}
	mut depth := 0
	mut start := 0
	for i := 0; i <= params.len; i++ {
		if i < params.len {
			c := params[i]
			if c in [`(`, `[`, `{`] {
				depth++
			} else if c in [`)`, `]`, `}`] {
				depth--
			}
			if c != `,` || depth > 0 {
				continue
			}
		}
		words := params[start..i].trim_space().split(' ')
		param_types << if words.len >= 3 && words[0] in ['mut', 'shared'] {
			words[0] + ' ' + words[2..].join(' ')
		} else if words.len >= 2 && words[0] != 'fn'
			&& (words[0][0].is_letter() || words[0][0] == `_`) {
			words[1..].join(' ')
		} else {
			words.join(' ')
		}
		start = i + 1
	}
	return param_types.filter(it != '').join(', ')
}

// closing_index returns the index of the bracket that closes the one at `start` in `s`, or the
// end of `s` if it is not closed.
fn closing_index(s string, start int) int {
	mut depth := 0
	for i := start; i < s.len; i++ {
		if s[i] in [`(`, `[`, `{`] {
			depth++
		} else if s[i] in [`)`, `]`, `}`] {
			depth--
			if depth == 0 {
				return i
			}
		}
	}
	return s.len - 1
}

fn (mut d Doc) parse_file(path string) ! {
	source := os.read_file(path)!
	mut assigned_comments := map[int]bool{}
	mut parser_ := parser.Parser.new(new_vdoc_preferences())
	// The digests of the sources are only read by the compiler's cache.
	parser_.no_source_digests = true
	a := parser_.parse_file(path)
	mut file_node := &flat.Node(unsafe { nil })
	for raw_id in a.file_node_ids {
		candidate := a.node(flat.NodeId(raw_id))
		if candidate.kind == .file && candidate.value == path && candidate.children_count > 0 {
			file_node = candidate
			break
		}
	}
	if isnil(file_node) {
		return
	}
	// Record declarations before filtering visibility or adding enums. This also removes a
	// generated helper when its private replacement is declared in a later file.
	for id in a.children_of(file_node) {
		node := a.node(id)
		if node.kind == .fn_decl || (node.kind == .c_fn_decl && node.value.starts_with('V:')) {
			raw_name := if node.kind == .c_fn_decl { node.value[2..] } else { node.value }
			if receiver, method := flat.decode_static_type_method_name(raw_name) {
				name := '${receiver}.${method}'
				d.declared_static_names[name] = true
				if name in d.generated_names {
					d.contents.delete(name)
					d.generated_names.delete(name)
				}
			}
		}
	}
	mut module_name := 'main'
	mut first_declaration_line := int(1 << 30)
	end_lines := if d.with_comments { comment_end_lines(a) } else { []int{} }
	// Collect the top-level nodes to document. Top-level `$if` blocks that are
	// taken (their condition evaluated to true) are stored by the parser as a
	// single `.block` node whose children are the declarations of that branch;
	// unwrap them so their declarations are documented too (issue: vdoc
	// previously skipped every symbol guarded by `$if`).
	mut top_level_ids := []flat.NodeId{}
	for id in a.children_of(file_node) {
		node := a.node(id)
		if node.kind == .module_decl {
			module_name = node.value
			continue
		}
		if node.kind == .block {
			block_node := a.node(id)
			for bid in a.children_of(block_node) {
				top_level_ids << bid
			}
			continue
		}
		top_level_ids << id
	}
	for id in top_level_ids {
		node := a.node(id)
		if node.kind == .module_decl {
			if module_name == 'main' {
				module_name = node.value
			}
			continue
		}
		if !is_documentable(node.kind) {
			continue
		}
		anchor_line := declaration_anchor_line(a, source, node)
		if anchor_line < first_declaration_line {
			first_declaration_line = anchor_line
		}
		mut doc_node := d.node_from_flat(a, source, id, path) or {
			// The comments of a symbol that is not documented, like a private one, or one that
			// a symbol filter leaves out, are about it, not about the module.
			if d.with_comments {
				comments_before(a, source, end_lines, anchor_line, mut assigned_comments)
			}
			continue
		}
		if d.with_comments {
			doc_node.comments = comments_before(a, source, end_lines, anchor_line, mut assigned_comments)
		}
		d.add_node(mut doc_node)
		if node.kind == .enum_decl {
			d.add_enum_helpers(doc_node)
		}
	}
	if d.orig_mod_name == '' {
		d.orig_mod_name = module_name
		d.parent_mod_name = module_parent_for_docs(d.base_path, module_name)
		qualified := if d.parent_mod_name != '' {
			'${d.parent_mod_name}.${module_name}'
		} else {
			module_name
		}
		d.orig_mod_name = qualified
		if d.with_head {
			d.head = DocNode{
				name:      qualified
				content:   'module ${qualified}'
				file_path: path
			}
		}
	}
	if d.with_comments && d.head.comments.len == 0 {
		d.head.comments = module_comments(a, source, first_declaration_line, mut assigned_comments)
	}
}

fn is_flat_scope(kind flat.NodeKind) bool {
	return kind in [.file, .fn_decl, .fn_literal, .lambda_expr, .block, .for_stmt, .for_in_stmt,
		.match_branch, .select_branch]
}

fn flat_scope_contains(a &flat.FlatAst, id flat.NodeId, node &flat.Node, file_id int, pos int) bool {
	if node.pos.id != file_id || node.pos.offset > pos {
		return false
	}
	end := if node.kind == .file {
		file := a.source_files[file_id] or { return false }
		file.size
	} else if node.kind == .fn_decl {
		a.formatter_node_ends[int(id)] or { int(node.pos.end) }
	} else {
		int(node.pos.end)
	}
	return pos <= end
}

fn find_innermost_flat_scope(a &flat.FlatAst, id flat.NodeId, file_id int, pos int, depth int, mut ancestors []flat.NodeId, mut best FlatScopeMatch) {
	node := a.node(id)
	if is_flat_scope(node.kind) && flat_scope_contains(a, id, node, file_id, pos)
		&& depth > best.depth {
		best.id = id
		best.ancestors = ancestors.clone()
		best.depth = depth
	}
	ancestors << id
	for child_id in a.children_of(node) {
		find_innermost_flat_scope(a, child_id, file_id, pos, depth + 1, mut ancestors, mut best)
	}
	ancestors.delete_last()
}

fn innermost_flat_scope(a &flat.FlatAst, file_id flat.NodeId, pos int) FlatScopeMatch {
	mut best := FlatScopeMatch{}
	mut ancestors := []flat.NodeId{}
	file_node := a.node(file_id)
	mut source_id := file_node.pos.id
	for child_id in a.children_of(file_node) {
		child := a.node(child_id)
		if child.pos.id > 0 {
			source_id = child.pos.id
			break
		}
	}
	find_innermost_flat_scope(a, file_id, source_id, pos, 0, mut ancestors, mut best)
	return best
}

fn enclosing_flat_fn_name(a &flat.FlatAst, scope FlatScopeMatch) string {
	for id in scope.ancestors {
		node := a.node(id)
		if node.kind == .fn_decl {
			return node.value
		}
	}
	if int(scope.id) >= 0 {
		node := a.node(scope.id)
		if node.kind == .fn_decl {
			return node.value
		}
	}
	return ''
}

fn flat_file_module_name(a &flat.FlatAst, file_id flat.NodeId) string {
	file_node := a.node(file_id)
	for child_id in a.children_of(file_node) {
		child := a.node(child_id)
		if child.kind == .module_decl {
			return child.value
		}
	}
	return ''
}

fn flat_decl_lhs_count(node &flat.Node) int {
	mut count_text := node.value
	if count_text.contains(':') {
		count_text = count_text.all_after_last(':')
	}
	if count_text.is_int() {
		count := count_text.int()
		if count > 0 && count <= int(node.children_count) {
			return count
		}
	}
	return if node.children_count <= 2 {
		if node.children_count > 0 { 1 } else { 0 }
	} else {
		int(node.children_count) - 1
	}
}

fn flat_decl_lhs_id(a &flat.FlatAst, node &flat.Node, index int) flat.NodeId {
	lhs_count := flat_decl_lhs_count(node)
	rhs_count := int(node.children_count) - lhs_count
	child_index := if index < rhs_count { index * 2 } else { rhs_count + index }
	return a.child(node, child_index)
}

fn flat_decl_rhs_id(a &flat.FlatAst, node &flat.Node, index int) flat.NodeId {
	lhs_count := flat_decl_lhs_count(node)
	rhs_count := int(node.children_count) - lhs_count
	if rhs_count <= 0 {
		return flat.empty_node
	}
	child_index := if rhs_count == 1 || index >= rhs_count { 1 } else { index * 2 + 1 }
	return a.child(node, child_index)
}

fn scoped_type_name(a &flat.FlatAst, checker &types.TypeChecker, id flat.NodeId, fallback flat.NodeId, module_name string) string {
	node := a.node(id)
	mut name := if node.kind == .param && node.typ_text() != '' {
		node.typ_text()
	} else {
		checker.resolve_type(id).name()
	}
	if name in ['', 'unknown'] && int(fallback) >= 0 {
		name = checker.resolve_type(fallback).name()
	}
	if name in ['', 'unknown'] && node.typ_text() != '' {
		name = node.typ_text()
	}
	name = name.all_after('&')
	if module_name != '' {
		name = name.replace('${module_name}.', '')
	}
	return name
}

fn add_scoped_variable(a &flat.FlatAst, checker &types.TypeChecker, id flat.NodeId, fallback flat.NodeId, path string, module_name string, mut contents map[string]DocNode) {
	if int(id) < 0 {
		return
	}
	node := a.node(id)
	if node.kind !in [.ident, .param] || node.value in ['', '_'] || node.value in contents {
		return
	}
	contents[node.value] = DocNode{
		name:        node.value
		pos:         doc_position(a, node.pos)
		file_path:   path
		kind:        .variable
		return_type: scoped_type_name(a, checker, id, fallback, module_name)
		from_scope:  true
	}
}

fn add_scoped_decl(a &flat.FlatAst, checker &types.TypeChecker, node &flat.Node, path string, module_name string, mut contents map[string]DocNode) {
	for i in 0 .. flat_decl_lhs_count(node) {
		add_scoped_variable(a, checker, flat_decl_lhs_id(a, node, i), flat_decl_rhs_id(a, node, i), path, module_name, mut contents)
	}
}

fn add_direct_scoped_decls(a &flat.FlatAst, checker &types.TypeChecker, node &flat.Node, start int, path string, module_name string, mut contents map[string]DocNode) {
	for i in start .. int(node.children_count) {
		child := a.node(a.child(node, i))
		if child.kind == .decl_assign {
			add_scoped_decl(a, checker, child, path, module_name, mut contents)
		}
	}
}

fn scoped_contents_from_flat(a &flat.FlatAst, checker &types.TypeChecker, scope FlatScopeMatch, path string, module_name string) map[string]DocNode {
	mut contents := map[string]DocNode{}
	if int(scope.id) < 0 {
		return contents
	}
	node := a.node(scope.id)
	match node.kind {
		.file {
			add_direct_scoped_decls(a, checker, node, 0, path, module_name, mut contents)
		}
		.fn_decl, .fn_literal {
			mut body_started := false
			for i in 0 .. int(node.children_count) {
				child_id := a.child(node, i)
				child := a.node(child_id)
				if !body_started && child.kind in [.ident, .param] {
					add_scoped_variable(a, checker, child_id, flat.empty_node, path, module_name, mut contents)
					continue
				}
				body_started = true
				if child.kind == .decl_assign {
					add_scoped_decl(a, checker, child, path, module_name, mut contents)
				}
			}
		}
		.lambda_expr {
			for i in 0 .. int(node.children_count) - 1 {
				child_id := a.child(node, i)
				add_scoped_variable(a, checker, child_id, flat.empty_node, path, module_name, mut contents)
			}
		}
		.block {
			add_direct_scoped_decls(a, checker, node, 0, path, module_name, mut contents)
		}
		.for_in_stmt {
			header_count := node.value.int()
			if header_count >= 3 {
				add_scoped_variable(a, checker, a.child(node, 0), flat.empty_node, path, module_name, mut contents)
				add_scoped_variable(a, checker, a.child(node, 1), flat.empty_node, path, module_name, mut contents)
			}
			add_direct_scoped_decls(a, checker, node, header_count, path, module_name, mut contents)
		}
		.for_stmt {
			if node.children_count > 0 {
				init := a.node(a.child(node, 0))
				if init.kind == .decl_assign {
					add_scoped_decl(a, checker, init, path, module_name, mut contents)
				}
			}
			add_direct_scoped_decls(a, checker, node, 3, path, module_name, mut contents)
		}
		.match_branch {
			condition_count := if node.value == 'else' { 0 } else { node.value.int() }
			add_direct_scoped_decls(a, checker, node, condition_count, path, module_name, mut contents)
		}
		.select_branch {
			condition_count := if node.value == 'else' { 0 } else { 1 }
			if node.value == 'recv' && node.children_count > 1 {
				add_scoped_variable(a, checker, a.child(node, 0), a.child(node, 1), path, module_name, mut contents)
			}
			add_direct_scoped_decls(a, checker, node, condition_count, path, module_name, mut contents)
		}
		else {}
	}
	if scope.ancestors.len == 0 {
		return contents
	}
	parent := a.node(scope.ancestors.last())
	if node.kind == .block && parent.kind == .if_expr && parent.children_count > 1
		&& a.child(parent, 1) == scope.id {
		condition := a.node(a.child(parent, 0))
		if condition.kind == .decl_assign {
			add_scoped_decl(a, checker, condition, path, module_name, mut contents)
		}
	} else if node.kind == .for_stmt && parent.kind == .block
		&& parent.value == 'for_c_style_multi' && parent.children_count > 0 {
		init := a.node(a.child(parent, 0))
		if init.kind == .decl_assign {
			add_scoped_decl(a, checker, init, path, module_name, mut contents)
		}
	}
	return contents
}

fn (mut d Doc) populate_scoped_contents(paths []string) {
	if !d.with_pos || d.filename == '' {
		return
	}
	mut target_path := ''
	for path in paths {
		if path.contains(d.filename) {
			target_path = path
			break
		}
	}
	if target_path == '' {
		return
	}
	d.filename = target_path
	mut parser_ := parser.Parser.new(new_vdoc_preferences())
	parser_.no_source_digests = true
	a := parser_.parse_files(paths)
	mut file_id := flat.empty_node
	for raw_id in a.file_node_ids {
		candidate_id := flat.NodeId(raw_id)
		candidate := a.node(candidate_id)
		if candidate.kind == .file && candidate.value == target_path && candidate.children_count > 0 {
			file_id = candidate_id
			break
		}
	}
	if int(file_id) < 0 {
		return
	}
	scope := innermost_flat_scope(a, file_id, d.pos)
	if int(scope.id) < 0 {
		return
	}
	mut checker := types.TypeChecker.new(a)
	checker.enable_globals = true
	checker.suppress_dump_output = true
	checker.collect(a)
	fn_name := enclosing_flat_fn_name(a, scope)
	if fn_name != '' {
		checker.check_semantics_selected({
			fn_name: true
		})
	}
	d.scoped_contents = scoped_contents_from_flat(a, &checker, scope, target_path, flat_file_module_name(a, file_id))
}

fn is_documentable(kind flat.NodeKind) bool {
	return kind in [.const_decl, .enum_decl, .interface_decl, .struct_decl, .type_decl, .fn_decl,
		.c_fn_decl]
}

// qualified_symbol_name is the name a symbol filter can use for a child declaration,
// like `File.read` for the method `read` of the struct `File`.
fn qualified_symbol_name(parent_name string, name string, kind SymbolKind) string {
	if parent_name == '' || kind == .const_group {
		return name
	}
	return '${parent_name}.${name}'
}

fn (d &Doc) node_from_flat(a &flat.FlatAst, source string, id flat.NodeId, path string) !DocNode {
	node := a.node(id)
	is_pub := node.op == .arrow
	if d.pub_only && !is_pub {
		return error('symbol not public')
	}
	mut name := node.value
	mut parent_name := ''
	mut kind := SymbolKind.none
	match node.kind {
		.const_decl {
			name = ''
			parent_name = 'Constants'
			kind = .const_group
		}
		.enum_decl { kind = .enum }
		.interface_decl { kind = .interface }
		.struct_decl { kind = .struct }
		.type_decl { kind = .typedef }
		.fn_decl, .c_fn_decl {
			kind = .function
			// Formatter mode tags bodyless V declarations and foreign bindings separately.
			if node.kind == .c_fn_decl {
				if !name.starts_with('V:') {
					return error('foreign declaration')
				}
				name = name[2..]
			}
			if receiver, method := flat.decode_static_type_method_name(name) {
				name = '${receiver}.${method}'
				kind = .method
			} else if name.contains('.') {
				parent_name = name.all_before_last('.')
				name = name.all_after_last('.')
				kind = .method
			}
		}
		else { return error('invalid node') }
	}
	attributes := declaration_attributes(a, source, node)
	content := declaration_content(a, source, id, attributes)
	// A constant has no name of its own in the docs: the name it declares is in its content.
	declared_name := if kind == .const_group {
		child_key(DocNode{
			kind:    .const_group
			content: content
		})
	} else {
		name
	}
	included := declared_name in d.filter_symbol_names || parent_name in d.filter_symbol_names
		|| qualified_symbol_name(parent_name, declared_name, kind) in d.filter_symbol_names
	if d.filter_symbol_names.len > 0 && !included {
		return error('filtered')
	}
	mut attrs := map[string]string{}
	mut tags := []string{}
	for attribute in attributes {
		group := attribute.trim_string_left('@[').trim_string_right(']')
		for item in split_attributes(group) {
			key := item.all_before(':').trim_space()
			if key != '' {
				attrs[key] = attribute
			}
		}
		tags << attribute
	}
	return DocNode{
		name:        name
		content:     content
		pos:         doc_position(a, node.pos)
		file_path:   path
		kind:        kind
		tags:        tags
		parent_name: parent_name
		return_type: if node.kind in [.fn_decl, .c_fn_decl] { node.typ_text() } else { '' }
		attrs:       attrs
		is_pub:      is_pub
		platform:    platform_from_filename(path)
		platforms:   d.file_platforms[path] or { []Platform{} }
	}
}

// EnumHelper is a method that the compiler generates for enums.
struct EnumHelper {
	name      string
	signature string
	comment   string
}

// add_enum_helpers documents the methods that the compiler generates for the enum `enum_node`:
// `from` for all enums, and `zero` plus the flag methods for `@[flag]` enums.
fn (mut d Doc) add_enum_helpers(enum_node DocNode) {
	name := enum_node.name
	mut static_helpers := [
		EnumHelper{'from', 'fn ${name}.from[W](input W) !${name}', 'from returns the `${name}` value of an integer or of a field name, or an error if there is none.'},
	]
	if 'flag' in enum_node.attrs {
		static_helpers << EnumHelper{'zero', 'fn ${name}.zero() ${name}', 'zero returns a `${name}` value with no flags set.'}
		flag_helpers := [
			EnumHelper{'is_empty', 'fn (e &${name}) is_empty() bool', 'is_empty returns true if no flags are set.'},
			EnumHelper{'has', 'fn (e &${name}) has(flag ${name}) bool', 'has returns true if any of the flags in `flag` are set.'},
			EnumHelper{'all', 'fn (e &${name}) all(flag ${name}) bool', 'all returns true if all the flags in `flag` are set.'},
			EnumHelper{'set', 'fn (mut e ${name}) set(flag ${name})', 'set sets the flags in `flag`.'},
			EnumHelper{'set_all', 'fn (mut e ${name}) set_all()', 'set_all sets all the flags.'},
			EnumHelper{'clear', 'fn (mut e ${name}) clear(flag ${name})', 'clear clears the flags in `flag`.'},
			EnumHelper{'clear_all', 'fn (mut e ${name}) clear_all()', 'clear_all clears all the flags.'},
			EnumHelper{'toggle', 'fn (mut e ${name}) toggle(flag ${name})', 'toggle flips the flags in `flag`.'},
		]
		for helper in flag_helpers {
			mut node := d.enum_helper_node(enum_node, helper, helper.name)
			node.parent_name = name
			d.add_node(mut node)
		}
	}
	for helper in static_helpers {
		full_name := '${name}.${helper.name}'
		if full_name in d.contents || full_name in d.declared_static_names {
			// A declaration that comes before the enum replaces the generated method.
			continue
		}
		mut node := d.enum_helper_node(enum_node, helper, full_name)
		d.add_node(mut node)
		d.generated_names[full_name] = true
	}
}

// enum_helper_node returns the node of the generated method `helper`, placed at its enum.
fn (d &Doc) enum_helper_node(enum_node DocNode, helper EnumHelper, name string) DocNode {
	pub_prefix := if enum_node.is_pub { 'pub ' } else { '' }
	return DocNode{
		name:      name
		kind:      .method
		content:   pub_prefix + helper.signature
		comments:  if d.with_comments {
			[DocComment{
				text: '\x01 ' + helper.comment
				pos:  enum_node.pos
			}]
		} else {
			[]DocComment{}
		}
		pos:       enum_node.pos
		file_path: enum_node.file_path
		is_pub:    enum_node.is_pub
		platform:  enum_node.platform
		platforms: enum_node.platforms
	}
}

fn declaration_content(a &flat.FlatAst, source string, id flat.NodeId, attributes []string) string {
	node := a.node(id)
	mut content := if node.kind in [.fn_decl, .c_fn_decl] {
		function_signature(a, source, node)
	} else {
		declaration_source(a, source, id)
	}
	if node.op == .arrow && !content.starts_with('pub ') {
		content = 'pub ' + content
	}
	if attributes.len > 0 {
		content = attributes.join('\n') + '\n' + content
	}
	return content
}

fn declaration_source(a &flat.FlatAst, source string, id flat.NodeId) string {
	node := a.node(id)
	position := a.source_position(node.pos) or { return source_span(source, node.pos).trim_space() }
	file := a.source_files[node.pos.id] or { return source_span(source, node.pos).trim_space() }
	mut start := file.line_start(position.line)
	for start < node.pos.offset && source[start].is_space() {
		start++
	}
	end := a.formatter_node_ends[int(id)] or { int(node.pos.end) }
	if end <= start || end > source.len {
		return source_span(source, node.pos).trim_space()
	}
	return source[start..end].trim_space()
}

fn function_signature(a &flat.FlatAst, source string, node &flat.Node) string {
	position := a.source_position(node.pos) or { return '' }
	file := a.source_files[node.pos.id] or { return '' }
	mut start := file.line_start(position.line)
	for start < node.pos.offset && source[start].is_space() {
		start++
	}
	mut paren_depth := 0
	mut bracket_depth := 0
	mut quote := u8(0)
	mut escaped := false
	mut i := start
	for i < source.len {
		ch := source[i]
		if quote != 0 {
			if escaped {
				escaped = false
			} else if ch == `\\` {
				escaped = true
			} else if ch == quote {
				quote = 0
			}
			i++
			continue
		}
		if ch in [`'`, `"`] || ch == 96 {
			quote = ch
		} else if ch == `(` {
			paren_depth++
		} else if ch == `)` {
			paren_depth--
		} else if ch == `[` {
			bracket_depth++
		} else if ch == `]` {
			bracket_depth--
		} else if ch == `{` && paren_depth == 0 && bracket_depth == 0 {
			return source[start..i].trim_space()
		} else if ch == `=` && i + 1 < source.len && source[i + 1] == `>`
			&& paren_depth == 0 && bracket_depth == 0 {
			return source[start..i].trim_space()
		} else if node.kind == .c_fn_decl && paren_depth == 0 && bracket_depth == 0
			&& (ch in [`\n`, `;`] || (ch == `/` && i + 1 < source.len && source[i + 1] == `/`)) {
			return source[start..i].trim_space()
		}
		i++
	}
	if node.kind == .c_fn_decl {
		return source[start..].trim_space()
	}
	return source[start..int(node.pos.end)].trim_space()
}

// split_attributes splits the attributes of an attribute group, like `inline; deprecated: 'use x'`,
// at the semicolons that are not in a string, like the one of `deprecated: 'use x; or y'`.
pub fn split_attributes(group string) []string {
	mut result := []string{}
	mut quote := u8(0)
	mut escaped := false
	mut start := 0
	for i, c in group {
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
		} else if c in [`'`, `"`] {
			quote = c
		} else if c == `;` {
			result << group[start..i]
			start = i + 1
		}
	}
	result << group[start..]
	return result
}

fn declaration_attributes(a &flat.FlatAst, source string, node &flat.Node) []string {
	position := a.source_position(node.pos) or { return [] }
	file := a.source_files[node.pos.id] or { return [] }
	mut attributes := []string{}
	for line := position.line - 1; line > 0; line-- {
		start := file.line_start(line)
		end := if line < file.line_count() { file.line_start(line + 1) } else { source.len }
		text := source[start..end].trim_space()
		if text.starts_with('@[') && text.ends_with(']') {
			attributes << text
			continue
		}
		break
	}
	return attributes.reverse()
}

fn declaration_anchor_line(a &flat.FlatAst, source string, node &flat.Node) int {
	line := source_line(a, node.pos)
	return line - declaration_attributes(a, source, node).len
}

fn source_line(a &flat.FlatAst, pos token.Pos) int {
	position := a.source_position(pos) or { return 1 }
	return position.line
}

fn doc_position(a &flat.FlatAst, pos token.Pos) Position {
	file := a.source_files[pos.id] or { return Position{} }
	return Position{
		line_nr:   file.position_at(pos.offset).line - 1
		last_line: file.position_at(pos.end).line - 1
		offset:    pos.offset
	}
}

fn source_span(source string, pos token.Pos) string {
	if pos.offset < 0 || pos.end < pos.offset || pos.end > source.len {
		return ''
	}
	return source[pos.offset..pos.end]
}

fn module_parent_for_docs(base_path string, module_name string) string {
	if module_name == 'main' || os.file_name(base_path) != module_name {
		return ''
	}
	normalized := os.real_path(base_path)
	vlib_marker := os.path_separator + 'vlib' + os.path_separator
	if normalized.contains(vlib_marker) {
		vlib_dir := normalized.all_before(vlib_marker) + os.path_separator + 'vlib'
		mut current := normalized
		for current != vlib_dir && !pref.is_module_search_stop_dir(current) {
			current = os.dir(current)
		}
		if current == vlib_dir {
			parts := normalized.all_after(vlib_marker).split(os.path_separator)
			return if parts.len > 1 { parts[..parts.len - 1].join('.') } else { '' }
		}
	}
	mut boundary := normalized
	for {
		if pref.is_module_search_stop_dir(boundary) {
			break
		}
		parent := os.dir(boundary)
		if parent == boundary {
			break
		}
		for entry in os.ls(parent) or { []string{} } {
			if !entry.ends_with('.v') || entry.ends_with('_test.v') {
				continue
			}
			source := os.read_file(os.join_path(parent, entry)) or { continue }
			if module_name_from_source(source) == 'main' {
				relative := normalized.trim_string_left(parent).trim(os.path_separator)
				parts := relative.split(os.path_separator)
				return if parts.len > 1 { parts[..parts.len - 1].join('.') } else { '' }
			}
		}
		if os.is_file(os.join_path(parent, 'v.mod')) {
			return ''
		}
		boundary = parent
	}
	return ''
}

// comment_end_lines returns the line that each comment of `a` ends on, in the order of the
// comments, which is their order in the source.
fn comment_end_lines(a &flat.FlatAst) []int {
	mut lines := []int{cap: a.comments.len}
	for comment in a.comments {
		lines << doc_position(a, comment.pos).last_line + 1
	}
	return lines
}

fn comments_before(a &flat.FlatAst, source string, end_lines []int, anchor_line int, mut assigned map[int]bool) []DocComment {
	mut result := []DocComment{}
	mut expected_line := anchor_line - 1
	// Start at the last comment that ends on the line before the declaration, or earlier.
	mut low, mut high := 0, end_lines.len
	for low < high {
		mid := (low + high) / 2
		if end_lines[mid] > expected_line {
			high = mid
		} else {
			low = mid + 1
		}
	}
	for i := low - 1; i >= 0; i-- {
		comment := a.comments[i]
		end_line := end_lines[i]
		if end_line < expected_line {
			break
		}
		if end_line > expected_line || i in assigned {
			continue
		}
		position := doc_position(a, comment.pos)
		text := source_span(source, comment.pos)
		// A comment after code on its line, like `const a = 1 // one`, is about that code, not
		// about the declaration on the next line.
		if !text.starts_with('//') || follows_code(source, int(comment.pos.offset)) {
			break
		}
		result << DocComment{
			text:     '\x01' + text[2..]
			pos:      position
			is_multi: false
		}
		assigned[i] = true
		expected_line = position.line_nr
	}
	return result.reverse()
}

// follows_code reports whether there is code before `offset` on its line in `source`.
fn follows_code(source string, offset int) bool {
	for i := offset - 1; i >= 0 && source[i] != `\n`; i-- {
		if !source[i].is_space() {
			return true
		}
	}
	return false
}

fn module_comments(a &flat.FlatAst, source string, first_decl_line int, mut assigned map[int]bool) []DocComment {
	mut result := []DocComment{}
	for i, comment in a.comments {
		if i in assigned {
			continue
		}
		position := doc_position(a, comment.pos)
		line := position.line_nr + 1
		if line >= first_decl_line {
			continue
		}
		text := source_span(source, comment.pos)
		if !text.starts_with('//') || follows_code(source, int(comment.pos.offset)) {
			continue
		}
		result << DocComment{
			text:     '\x01' + text[2..]
			pos:      position
			is_multi: false
		}
		assigned[i] = true
	}
	return result
}

fn file_matches_platform(name string, platform Platform) bool {
	if name.ends_with('.js.v') || name.ends_with('.native.v') || name.ends_with('.wasm.v') {
		return false
	}
	file_platform := platform_from_filename(name)
	if file_platform == .cross {
		return true
	}
	if platform == .cross {
		return true
	}
	if platform != .auto {
		return file_platform == platform
	}
	return file_platform == host_platform()
}

fn source_files_for_platform(dir string, entries []string, platform Platform) []string {
	if platform in [.plan9, .raw] {
		mut files := entries.filter((it.ends_with('.v') || it.ends_with('.vsh'))
			&& !it.ends_with('_test.v') && file_matches_platform(it, platform))
		files.sort()
		return files
	}
	target_os := if platform == .auto { pref.host_os_name() } else { '${platform}' }
	target := pref.target_from(target_os, pref.host_arch()) or { pref.host_target() }
	return pref.get_v_files_from_dir_for_target(dir, [], target).map(os.file_name(it)).filter(!it.ends_with('.native.v')
		&& !it.ends_with('.wasm.v'))
}

// group_platform_constants joins the constants that follow each other and are available on
// the same platforms, like the ones of a `_windows.c.v` file, so that they are documented
// together, with one note about their platforms. A constant with a doc comment starts a new
// group, since its comment is often the heading of the constants after it, like
// `// Windows Registry Constants`.
fn (mut d Doc) group_platform_constants() {
	consts := d.contents['Constants'] or { return }
	mut grouped := []DocNode{cap: consts.children.len}
	for child in consts.children {
		// A constant with a value for each platform is documented with all its values.
		if grouped.len > 0 && child.platforms.len > 0 && child.comments.len == 0
			&& child.variants.len == 0 {
			last := grouped.last()
			if last.platforms == child.platforms && last.variants.len == 0 {
				grouped[grouped.len - 1].content += '\n' + child.content
				continue
			}
		}
		grouped << child
	}
	d.contents['Constants'].children = grouped
}

// source_files returns the files in `dir` that are documented for the platform of the Doc.
// With `-os cross`, those are the files of all `cross_platforms`, and each file's
// platforms are kept in `file_platforms`.
fn (mut d Doc) source_files(dir string, entries []string) []string {
	if d.platform != .cross {
		return source_files_for_platform(dir, entries, d.platform)
	}
	mut platforms_of := map[string][]Platform{}
	for platform in cross_platforms {
		for file in source_files_for_platform(dir, entries, platform) {
			mut platforms := platforms_of[file] or { []Platform{} }
			platforms << platform
			platforms_of[file] = platforms
		}
	}
	mut files := platforms_of.keys()
	files.sort()
	for file in files {
		platforms := platforms_of[file] or { []Platform{} }
		if platforms.len < cross_platforms.len {
			d.file_platforms[os.join_path(dir, file)] = platforms
		}
	}
	return files
}

// module_source_dirs returns the directories whose files make up the module in `dir`:
// `dir` itself, followed by the directories selected by the `subdirs` field of the
// v.mod that owns `dir` (i.e. whose source root is `dir`). Like the compiler, each
// subdir is walked recursively, stopping at folders that have their own v.mod.
// Subdirs keep their declared path (symlinks are not resolved), so a folder reached
// through several paths is listed for each of them.
pub fn module_source_dirs(dir string) []string {
	root := os.real_path(dir)
	mut dirs := [root]
	vmod_root := util.nearest_vmod_root(root) or { return dirs }
	manifest := vmod.from_file(os.join_path_single(vmod_root, 'v.mod')) or { return dirs }
	if os.real_path(manifest.source_root(vmod_root)) != root {
		return dirs
	}
	mut active := map[string]bool{}
	for subdir in manifest.unknown['subdirs'] or { []string{} } {
		collect_module_subdirs(root, os.norm_path(os.join_path_single(root, subdir)), mut
			active, mut dirs)
	}
	return dirs
}

// collect_module_subdirs lists `dir` and its descendants. `active` holds the real paths
// of the folders being walked, to break symlink cycles.
fn collect_module_subdirs(root string, dir string, mut active map[string]bool, mut dirs []string) {
	if !os.is_dir(dir) {
		return
	}
	real_dir := os.real_path(dir)
	if active[real_dir] {
		return
	}
	// The module root is already listed, but `subdirs: ['.']` still walks its children.
	if real_dir != root {
		if os.is_file(os.join_path_single(real_dir, 'v.mod')) {
			return
		}
		dirs << dir
	}
	active[real_dir] = true
	mut entries := os.ls(real_dir) or { []string{} }
	entries.sort()
	for entry in entries {
		collect_module_subdirs(root, os.join_path_single(dir, entry), mut active, mut dirs)
	}
	active.delete(real_dir)
}

// generate populates this Doc from its input directory.
pub fn (mut d Doc) generate() ! {
	d.base_path = if os.is_dir(d.base_path) {
		d.base_path
	} else {
		os.real_path(os.dir(d.base_path))
	}
	d.is_vlib = d.base_path.contains('vlib')
	// Root files are listed first, so that the module head and its comments
	// keep coming from the module root, then the files of any v.mod `subdirs`.
	mut paths := []string{}
	mut seen_files := map[string]bool{}
	for i, dir in module_source_dirs(d.base_path) {
		entries := if i == 0 { os.ls(dir)! } else { os.ls(dir) or { continue } }
		for filename in d.source_files(dir, entries) {
			path := os.join_path(dir, filename)
			real_path := os.real_path(path)
			if i > 0 && d.keep_subdir_file != unsafe { nil } && !d.keep_subdir_file(path) {
				continue
			}
			if !seen_files[real_path] {
				seen_files[real_path] = true
				paths << path
			}
		}
	}
	if paths.len == 0 {
		eprintln('vdoc: No valid V files were found. Skipping folder: ${d.base_path}.')
		return
	}
	for path in paths {
		d.parse_file(path)!
	}
	// A generated static method is available wherever its enum is, which can be declared
	// for several platforms.
	for name, _ in d.generated_names {
		if enum_node := d.contents[name.all_before_last('.')] {
			d.contents[name].platforms = all_platforms(enum_node)
		}
	}
	// Validate while each platform constant still has its own declaration.
	if d.filter_symbol_names.len > 0 {
		available := d.filterable_symbol_names()
		for filter_name in d.filter_symbol_names {
			if filter_name !in available {
				return error('vdoc: `${filter_name}` symbol in module `${d.orig_mod_name}` not found')
			}
		}
	}
	d.group_platform_constants()
	d.populate_scoped_contents(paths)
	d.time_generated = time.now()
}

// filterable_symbol_names lists the names a symbol filter can select: the name of a
// top level declaration, and the short and qualified names of its children, like
// `read` and `File.read` for a method of `File`.
fn (d &Doc) filterable_symbol_names() []string {
	mut names := []string{}
	for name, node in d.contents {
		if name !in names {
			names << name
		}
		for child in node.children {
			child_name := if child.kind == .const_group { child_key(child) } else { child.name }
			if child_name !in names {
				names << child_name
			}
			qualified := qualified_symbol_name(name, child_name, child.kind)
			if qualified !in names {
				names << qualified
			}
		}
	}
	return names
}

// generate documents a file or directory.
pub fn generate(input_path string, pub_only bool, with_comments bool, platform Platform, filter_symbol_names ...string) !Doc {
	return generate_with_subdir_filter(input_path, unsafe { nil }, pub_only, with_comments,
		platform, ...filter_symbol_names)
}

// generate_with_subdir_filter documents a file or directory, like `generate`, but only
// includes the files of the v.mod `subdirs` for which `keep_subdir_file` returns true.
pub fn generate_with_subdir_filter(input_path string, keep_subdir_file fn (path string) bool, pub_only bool, with_comments bool, platform Platform, filter_symbol_names ...string) !Doc {
	if platform == .js {
		return error('vdoc: Platform `${platform}` is not supported.')
	}
	mut d := new(input_path)
	d.keep_subdir_file = keep_subdir_file
	d.pub_only = pub_only
	d.with_comments = with_comments
	d.platform = platform
	d.filter_symbol_names = filter_symbol_names.filter(it.len != 0)
	d.generate()!
	return d
}

// generate_with_pos generates documentation and retains the requested source position.
pub fn generate_with_pos(input_path string, filename string, pos int) !Doc {
	mut d := new(input_path)
	d.pub_only = false
	d.with_comments = true
	d.with_pos = true
	d.filename = filename
	d.pos = pos
	d.generate()!
	return d
}

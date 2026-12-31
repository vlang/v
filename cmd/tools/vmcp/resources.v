// The resources this server publishes.
//
// Resources are the read side of the same ground the tools cover: the compiler's
// own help topics and documentation, the documents of the workspace, and the
// bundled skills, served without an agent having to shell out to `v help` or
// guess a path into a source tree.
//
// The catalog is fixed at startup, but a document's body is read when it is
// requested, so edits are served without a restart. What `--resource` and
// `--docs` select is described in the usage text of `v mcp serve`.
module main

import mcp
import os
import v.skills

// resource_defaults is what the server exposes when `--resource` is not given:
// exactly the set it published before selection existed.
const resource_defaults = ['v://version', 'v://help/*', 'v://docs/language']

// project_doc_prefix is the namespace of the workspace's own documents.
const project_doc_prefix = 'v://project/'

// max_project_docs caps how many workspace documents one server lists. It is a
// refusal, not a truncation: a pattern that matches more must be narrowed.
const max_project_docs = 1024

// max_project_doc_bytes is the largest workspace document a read returns.
const max_project_doc_bytes = 4 * 1024 * 1024

// binary_probe_bytes is how much of a workspace document is checked for NUL
// bytes before it is served as text.
const binary_probe_bytes = 8192

// ResourceSelection is what the command line chose to publish.
struct ResourceSelection {
	// patterns are URI globs, matched against every built-in candidate.
	patterns []string
	// docs are workspace-relative file, directory or glob specs.
	docs []string
	// explicit is set when --resource was given, so an unmatched pattern is an
	// error rather than the silent default.
	explicit bool
}

// ResourceCandidate is one resource the server could publish.
struct ResourceCandidate {
	uri         string
	name        string
	title       string
	description string
	path        string
}

// ProjectDoc is one workspace document selected as a resource.
struct ProjectDoc {
	uri      string
	name     string
	title    string
	path     string
	relative string
}

// help_root is where `v help <topic>` finds its topics.
fn help_root(ws &Workspace) string {
	return os.join_path(ws.vroot, 'vlib', 'v', 'help')
}

// docs_root is where the compiler's documentation lives.
fn docs_root(ws &Workspace) string {
	return os.join_path(ws.vroot, 'doc')
}

// parse_resource_selection turns the command line values into a selection.
//
// `--resource` repeats; a value without `://` names a help topic. `all` and
// `none` are the whole set and the empty set, and `none` cannot be mixed with
// anything else. `--no-resources` is the same as `--resource none`.
fn parse_resource_selection(resource_values []string, doc_values []string,
	no_resources bool) !ResourceSelection {
	if no_resources && resource_values.len > 0 {
		return error('--no-resources cannot be combined with --resource')
	}
	if no_resources {
		return ResourceSelection{
			docs: doc_values
		}
	}
	if resource_values.len == 0 {
		return ResourceSelection{
			patterns: resource_defaults
			docs:     doc_values
		}
	}
	mut patterns := []string{}
	mut nothing := false
	for value in resource_values {
		spec := value.trim_space()
		if spec == '' {
			return error('--resource needs a URI pattern')
		}
		if spec == 'none' {
			nothing = true
			continue
		}
		if spec == 'all' {
			patterns << '*'
			continue
		}
		patterns << if spec.contains('://') { spec } else { 'v://help/${spec}' }
	}
	if nothing && patterns.len > 0 {
		return error('--resource none cannot be combined with other --resource values')
	}
	return ResourceSelection{
		patterns: if nothing { []string{} } else { patterns }
		docs:     doc_values
		explicit: true
	}
}

// matches_resource reports whether any pattern selects `uri`.
fn matches_resource(patterns []string, uri string) bool {
	for pattern in patterns {
		if glob_match(pattern, uri, 0, false) {
			return true
		}
	}
	return false
}

// glob_match matches `text` against a glob with `*`, `**` and `?`.
//
// `separator` is the path separator when the text is a path, and 0 for opaque
// strings such as URIs: `*` then matches everything. In path mode `*` stays
// inside one segment while `**` crosses them, a `**` followed by a separator may
// drop that separator (so `a/**/b` matches `a/b`), and `period` makes a wildcard
// refuse a leading-dot segment, the same rule a shell uses.
fn glob_match(pattern string, text string, separator u8, period bool) bool {
	mut memo := map[string]bool{}
	return glob_match_from(pattern.bytes(), text.bytes(), 0, 0, separator, period, mut memo)
}

// glob_match_from is glob_match at one position pair, remembering what it has
// already decided so a pattern full of stars stays polynomial.
fn glob_match_from(pattern []u8, text []u8, pattern_index int, text_index int,
	separator u8, period bool, mut memo map[string]bool) bool {
	key := '${pattern_index}:${text_index}'
	if key in memo {
		return memo[key]
	}
	mut result := false
	if pattern_index == pattern.len {
		result = text_index == text.len
	} else if pattern[pattern_index] == `*` {
		mut after_stars := pattern_index
		mut crosses := separator == 0
		for after_stars < pattern.len && pattern[after_stars] == `*` {
			after_stars++
		}
		if after_stars - pattern_index >= 2 {
			crosses = true
		}
		// Matching zero characters.
		result = glob_match_from(pattern, text, after_stars, text_index, separator,
			period, mut memo)
		// A `**` directly before a separator may also stand for zero whole
		// segments, dropping the separator that follows it.
		if !result && crosses && separator != 0 {
			if after_stars < pattern.len && pattern[after_stars] == separator {
				result = glob_match_from(pattern, text, after_stars + 1, text_index,
					separator, period, mut memo)
			}
		}
		if !result && text_index < text.len {
			current := text[text_index]
			allowed := crosses || current != separator
			leading_dot := period && current == `.` && (text_index == 0 || text[text_index - 1] == separator)
			if allowed && !leading_dot {
				result = glob_match_from(pattern, text, pattern_index, text_index + 1,
					separator, period, mut memo)
			}
		}
	} else if text_index < text.len {
		current := text[text_index]
		if pattern[pattern_index] == `?` {
			leading_dot := period && current == `.` && (text_index == 0 || text[text_index - 1] == separator)
			if (separator == 0 || current != separator) && !leading_dot {
				result = glob_match_from(pattern, text, pattern_index + 1, text_index + 1,
					separator, period, mut memo)
			}
		} else if pattern[pattern_index] == current {
			result = glob_match_from(pattern, text, pattern_index + 1, text_index + 1,
				separator, period, mut memo)
		}
	}
	memo[key] = result
	return result
}

// resource_candidates is every built-in resource the server could publish.
//
// The compiler's docs are all here, but only the language reference is in the
// default selection; the rest are opted into with `--resource 'v://docs/*'`.
fn resource_candidates(ws &Workspace) []ResourceCandidate {
	mut candidates := []ResourceCandidate{}
	candidates << ResourceCandidate{
		uri:         'v://version'
		name:        'compiler_version'
		title:       'V compiler version'
		description: 'The version and commit of the compiler this server runs.'
	}
	mut help_paths := os.walk_ext(help_root(ws), '.txt')
	help_paths.sort()
	for path in help_paths {
		topic := os.file_name(path).all_before_last('.txt')
		candidates << ResourceCandidate{
			uri:         'v://help/${encode_uri_path(topic)}'
			name:        'v_help_${topic}'
			title:       if topic == 'default' { 'v help' } else { 'v help ${topic}' }
			description: if topic == 'default' {
				'The top level V command line help.'
			} else {
				'The V command line help for `${topic}`.'
			}
			path:        path
		}
	}
	mut seen := map[string]bool{}
	for candidate in candidates {
		seen[candidate.uri] = true
	}
	for path in doc_paths(ws) {
		stem := os.file_name(path).all_before_last('.md')
		uri := if stem == 'docs' {
			'v://docs/language'
		} else {
			'v://docs/${encode_uri_path(stem)}'
		}
		if uri in seen {
			eprintln('v mcp: doc/${stem}.md is not exposed because `${uri}` is already taken')
			continue
		}
		seen[uri] = true
		candidates << ResourceCandidate{
			uri:         uri
			name:        if stem == 'docs' { 'v_language_reference' } else { 'v_doc_${stem}' }
			title:       if stem == 'docs' {
				'V language reference'
			} else {
				'V documentation: ${stem}'
			}
			description: if stem == 'docs' {
				'The V language specification, the document the language rules come from.'
			} else {
				'The V documentation file `doc/${stem}.md`.'
			}
			path:        path
		}
	}
	return candidates
}

// doc_paths lists the top-level Markdown files of the compiler's doc directory.
fn doc_paths(ws &Workspace) []string {
	mut paths := []string{}
	dir := docs_root(ws)
	entries := os.ls(dir) or { return paths }
	for entry in entries {
		path := os.join_path(dir, entry)
		if entry.ends_with('.md') && os.is_file(path) {
			paths << path
		}
	}
	paths.sort()
	return paths
}

// register_selected_resources publishes the documents `selection` asks for, and
// always the bundled skills.
fn register_selected_resources(mut server mcp.Server, ws &Workspace,
	selection ResourceSelection) ! {
	candidates := resource_candidates(ws)
	if selection.explicit {
		for pattern in selection.patterns {
			mut matched := false
			for candidate in candidates {
				if glob_match(pattern, candidate.uri, 0, false) {
					matched = true
					break
				}
			}
			if !matched {
				return error('--resource `${pattern}` matched no built-in resource; workspace documents are selected with --docs')
			}
		}
	}
	mut help_exposed := false
	for candidate in candidates {
		if !matches_resource(selection.patterns, candidate.uri) {
			continue
		}
		if candidate.uri == 'v://version' {
			server.add_resource(mcp.Resource{
				uri:         candidate.uri
				name:        candidate.name
				title:       candidate.title
				description: candidate.description
				mime_type:   'text/plain'
			}, version_resource_handler(ws))!
		} else {
			register_text_resource(mut server, candidate.uri, candidate.name,
				candidate.title, candidate.description, candidate.path,
				text_resource_handler(candidate.uri, candidate.path))!
		}
		if candidate.uri.starts_with('v://help/') {
			help_exposed = true
		}
	}
	for doc in discover_project_docs(ws, selection.docs)! {
		register_text_resource(mut server, doc.uri, doc.name, doc.title,
			'A document of the workspace, served at its path under the workspace root.',
			doc.path, project_doc_handler(ws.root, doc.uri, doc.relative, doc.path))!
	}
	if help_exposed {
		server.add_resource_template(mcp.ResourceTemplate{
			uri_template: 'v://help/{topic}'
			name:         'v_help_topic'
			title:        'v help topic'
			description:  'An exposed help topic from `resources/list`, for example `v://help/test`.'
			mime_type:    'text/plain'
		})!
	}
	register_skills(mut server, ws)!
}

// register_text_resource publishes a resource whose body is one file on disk.
//
// The URI and the path are bound when the handler is built, so a caller cannot
// reach another file by sending a different URI.
fn register_text_resource(mut server mcp.Server, uri string, name string, title string,
	description string, path string, handler mcp.ResourceHandler) ! {
	server.add_resource(mcp.Resource{
		uri:         uri
		name:        name
		title:       title
		description: description
		mime_type:   mime_of(path)
	}, handler)!
}

// discover_project_docs resolves the --docs specs into resources.
//
// A spec that matches nothing is a warning, because a project tree changes
// while a command line is written once. More than the cap is an error, so a
// runaway pattern is never silently cut.
fn discover_project_docs(ws &Workspace, specs []string) ![]ProjectDoc {
	mut docs := []ProjectDoc{}
	mut seen := map[string]bool{}
	for spec in specs {
		matches := project_doc_matches(ws, spec)!
		if matches.len == 0 {
			eprintln('v mcp: --docs `${spec}` matched no file under `${ws.root}`')
		}
		for path in matches {
			relative := ws.relative(path)
			uri := project_doc_prefix + encode_uri_path(relative)
			if uri in seen {
				continue
			}
			if docs.len >= max_project_docs {
				return error('--docs matched more than ${max_project_docs} files; narrow the patterns')
			}
			seen[uri] = true
			docs << ProjectDoc{
				uri:      uri
				name:     'project_${relative}'
				title:    relative
				path:     path
				relative: relative
			}
		}
	}
	docs.sort_with_compare(fn (a &ProjectDoc, b &ProjectDoc) int {
		if a.uri < b.uri {
			return -1
		}
		if a.uri > b.uri {
			return 1
		}
		return 0
	})
	return docs
}

// project_doc_matches resolves one --docs spec to files inside the workspace.
//
// It is a file, a directory (everything below it), or a glob. Absolute specs
// and `..` segments are refused: the workspace root is the boundary every
// document must stay in.
fn project_doc_matches(ws &Workspace, raw string) ![]string {
	spec := raw.trim_space()
	if spec == '' {
		return error('--docs needs a path or glob')
	}
	normalized := spec.replace('\\', '/')
	if os.is_abs_path(spec) || os.is_abs_path(normalized) {
		return error('--docs `${spec}` must be relative to the workspace root')
	}
	for segment in normalized.split('/') {
		if segment == '..' {
			return error('--docs `${spec}` must stay inside the workspace root')
		}
	}
	if !normalized.contains('*') && !normalized.contains('?') {
		full := ws.resolve(normalized)!
		if os.is_file(full) {
			return [full]
		}
		if os.is_dir(full) {
			// A directory is the same as `dir/**`: hidden entries are skipped
			// unless the caller names them (an explicit file or `dir/.*`).
			prefix := if normalized == '.' { '' } else { normalized.trim_right('/') + '/' }
			pattern := prefix + '**'
			mut matches := []string{}
			for path in contained_files(ws, full) {
				if glob_match(pattern, ws.relative(path), `/`, true) {
					matches << path
				}
			}
			return matches
		}
		return []string{}
	}
	base := ws.resolve(non_glob_prefix(normalized))!
	if !os.is_dir(base) {
		return []string{}
	}
	mut matches := []string{}
	for path in contained_files(ws, base) {
		relative := ws.relative(path)
		if glob_match(normalized, relative, `/`, true) {
			matches << path
		}
	}
	return matches
}

// contained_files walks `dir` and returns the regular files whose real path is
// still inside the workspace root. A symlink that leads out is skipped.
fn contained_files(ws &Workspace, dir string) []string {
	mut walked := []string{}
	walk_project_files(ws, dir, mut walked)
	mut files := []string{}
	for path in walked {
		ws.resolve(ws.relative(path)) or { continue }
		files << path
	}
	return files
}

// walk_project_files collects the regular files below `dir`, in lexical order,
// never entering an ignored directory or following a directory link.
fn walk_project_files(ws &Workspace, dir string, mut out []string) {
	entries := os.ls(dir) or { return }
	mut names := entries.clone()
	names.sort()
	for name in names {
		path := os.join_path(dir, name)
		if ws.is_ignored(path) {
			continue
		}
		if os.is_dir(path) && !os.is_link(path) {
			walk_project_files(ws, path, mut out)
		} else if os.is_file(path) {
			out << path
		}
	}
}

// non_glob_prefix is the longest literal directory a glob starts with.
fn non_glob_prefix(pattern string) string {
	mut kept := []string{}
	for segment in pattern.split('/') {
		if segment.contains('*') || segment.contains('?') {
			break
		}
		kept << segment
	}
	if kept.len == 0 {
		return '.'
	}
	return kept.join('/')
}

// encode_uri_path percent-encodes everything but unreserved URI characters and
// the path separator, so a URI stays readable and cannot contain a raw space,
// `#` or `?`.
fn encode_uri_path(relative string) string {
	mut encoded := ''
	for b in relative.bytes() {
		if is_uri_path_safe(b) {
			encoded += b.ascii_str()
		} else {
			encoded += '%' + b.hex().to_upper()
		}
	}
	return encoded
}

// is_uri_path_safe reports whether `b` may appear literally in a URI path.
fn is_uri_path_safe(b u8) bool {
	if (b >= `a` && b <= `z`) || (b >= `A` && b <= `Z`) || (b >= `0` && b <= `9`) {
		return true
	}
	return b == `-` || b == `.` || b == `_` || b == `~` || b == `/`
}

// register_skills publishes the skills bundled with this compiler through the
// MCP Skills extension, so a host can discover them with `skills/list` and read
// them as `skill://<name>/...` resources.
fn register_skills(mut server mcp.Server, ws &Workspace) ! {
	for skill in skills.catalog(ws.vroot) {
		server.add_skill_dir('', skill.directory)!
	}
}

// version_resource_handler serves the compiler version.
fn version_resource_handler(ws &Workspace) mcp.ResourceHandler {
	return fn [ws] (_ mcp.Context, _ string) !mcp.ReadResourceResult {
		run := run_compiler(ws, ['version'])
		if !run.started() {
			return error(run.launch_error)
		}
		version := compiler_version_value_for(run)
		if run.exit_code != 0 || version == '' {
			return error('could not read the V compiler version')
		}
		return read_resource_result('v://version', 'text/plain', version)
	}
}

// text_resource_handler serves one file from disk under a fixed URI.
fn text_resource_handler(uri string, path string) mcp.ResourceHandler {
	return fn [uri, path] (_ mcp.Context, _ string) !mcp.ReadResourceResult {
		contents := os.read_file(path) or {
			return error('`${path}` could not be read: ${err.msg()}')
		}
		return read_resource_result(uri, mime_of(path), contents)
	}
}

// project_doc_handler serves one workspace document.
//
// The path was resolved when the resource was registered, but the file can be
// replaced afterwards: it is resolved again here, so a symlink swapped in later
// cannot read outside the workspace. The size and text checks keep a mistaken
// glob from returning a huge or binary file.
fn project_doc_handler(root string, uri string, relative string,
	path string) mcp.ResourceHandler {
	return fn [root, uri, relative, path] (_ mcp.Context, _ string) !mcp.ReadResourceResult {
		real := os.real_path(path)
		if !is_inside(root, real) {
			return error('`${relative}` is outside the workspace root')
		}
		info := os.stat(real) or {
			return error('`${relative}` could not be read: ${err.msg()}')
		}
		if info.size > u64(max_project_doc_bytes) {
			return error('`${relative}` is ${info.size} bytes, over the ${max_project_doc_bytes} byte limit')
		}
		contents := os.read_file(real) or {
			return error('`${relative}` could not be read: ${err.msg()}')
		}
		if contents.len > max_project_doc_bytes {
			return error('`${relative}` is over the ${max_project_doc_bytes} byte limit')
		}
		probe := if contents.len < binary_probe_bytes { contents.len } else { binary_probe_bytes }
		if contents[..probe].contains('\0') {
			return error('`${relative}` is not a text file')
		}
		return read_resource_result(uri, mime_of(path), contents)
	}
}

// read_resource_result wraps one text document as an MCP resource result.
fn read_resource_result(uri string, mime_type string, text string) mcp.ReadResourceResult {
	return mcp.ReadResourceResult{
		contents: [
			mcp.ResourceContents{
				uri:       uri
				mime_type: mime_type
				text:      text
			},
		]
	}
}

// mime_of picks the content type a path is served as.
fn mime_of(path string) string {
	return match path.all_after_last('.').to_lower() {
		'md' { 'text/markdown' }
		'json' { 'application/json' }
		'html', 'htm' { 'text/html' }
		'xml' { 'application/xml' }
		else { 'text/plain' }
	}
}

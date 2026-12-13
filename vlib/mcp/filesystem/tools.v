module filesystem

import encoding.base64
import json2 as json
import mcp
import os

// directory_tree_default_depth is the depth used when `directory_tree` gets no
// positive `max_depth`.
const directory_tree_default_depth = 4

// max_tree_entries bounds the lines a single `directory_tree` call produces.
const max_tree_entries = 10_000

// search_default_limit is the number of matches returned when `search_files`
// gets no positive `max_results`.
const search_default_limit = 200

// tools returns the tool declarations this filesystem exposes. Read-only
// tools always come first; the tools that change the filesystem are only
// advertised when `read_only` is false.
fn (f &FileSystem) tools() []mcp.Tool {
	mut tools := [
		read_file_tool(),
		list_directory_tool(),
		directory_tree_tool(),
		search_files_tool(),
		get_file_info_tool(),
	]
	if !f.config.read_only {
		tools << write_file_tool()
		tools << edit_file_tool()
		tools << create_directory_tool()
		tools << move_file_tool()
	}
	return tools
}

// call_tool runs one tool by name with raw JSON arguments.
pub fn (f &FileSystem) call_tool(name string, arguments string) !mcp.ToolResult {
	return match name {
		'read_file' { f.tool_read_file(arguments) }
		'list_directory' { f.tool_list_directory(arguments) }
		'directory_tree' { f.tool_directory_tree(arguments) }
		'search_files' { f.tool_search_files(arguments) }
		'get_file_info' { f.tool_get_file_info(arguments) }
		'write_file' { f.tool_write_file(arguments) }
		'edit_file' { f.tool_edit_file(arguments) }
		'create_directory' { f.tool_create_directory(arguments) }
		'move_file' { f.tool_move_file(arguments) }
		else { return error('filesystem: unknown tool `${name}`') }
	}
}

// object_schema renders a tool input schema from property JSON and the names
// of the required properties.
fn object_schema(properties string, required []string) string {
	return '{"type":"object","properties":{${properties}},"required":${json.encode(required)},"additionalProperties":false}'
}

fn read_file_tool() mcp.Tool {
	return mcp.Tool{
		name:         'read_file'
		description:  'Read a file below the filesystem root. Binary files are returned as base64.'
		input_schema: object_schema('"path":{"type":"string","description":"File path relative to the filesystem root."}',
			['path'])
		annotations:  mcp.ToolAnnotations{
			read_only_hint:  true
			open_world_hint: false
		}
	}
}

fn list_directory_tool() mcp.Tool {
	return mcp.Tool{
		name:         'list_directory'
		description:  'List the entries of one directory as a JSON array of names, kinds and sizes.'
		input_schema: object_schema('"path":{"type":"string","description":"Directory path relative to the root. Defaults to \\".\\"."}',
			[]string{})
		annotations:  mcp.ToolAnnotations{
			read_only_hint:  true
			open_world_hint: false
		}
	}
}

fn directory_tree_tool() mcp.Tool {
	return mcp.Tool{
		name:         'directory_tree'
		description:  'Render a directory and its subdirectories as an indented tree.'
		input_schema: object_schema('"path":{"type":"string","description":"Directory path relative to the root. Defaults to \\".\\"."},' +
			'"max_depth":{"type":"integer","description":"Levels to descend. Defaults to ${directory_tree_default_depth}."}',
			[]string{})
		annotations:  mcp.ToolAnnotations{
			read_only_hint:  true
			open_world_hint: false
		}
	}
}

fn search_files_tool() mcp.Tool {
	return mcp.Tool{
		name:         'search_files'
		description:  'Search file names with a `*`/`?` glob, or file contents when `match_content` is true.'
		input_schema: object_schema('"path":{"type":"string","description":"Directory to search. Defaults to \\".\\"."},' +
			'"pattern":{"type":"string","description":"Glob for file names, or text to find in contents."},' +
			'"match_content":{"type":"boolean","description":"Search file contents instead of names."},' +
			'"max_results":{"type":"integer","description":"Maximum matches to return. Defaults to ${search_default_limit}."}',
			['pattern'])
		annotations:  mcp.ToolAnnotations{
			read_only_hint:  true
			open_world_hint: false
		}
	}
}

fn get_file_info_tool() mcp.Tool {
	return mcp.Tool{
		name:         'get_file_info'
		description:  'Return type, size, permission bits and modification time of a path.'
		input_schema: object_schema('"path":{"type":"string","description":"Path relative to the filesystem root."}',
			['path'])
		annotations:  mcp.ToolAnnotations{
			read_only_hint:  true
			open_world_hint: false
		}
	}
}

fn write_file_tool() mcp.Tool {
	return mcp.Tool{
		name:         'write_file'
		description:  'Write a file, creating parent directories. Replaces existing content.'
		input_schema: object_schema('"path":{"type":"string","description":"File path relative to the root."},' +
			'"content":{"type":"string","description":"Full file content."}', ['path', 'content'])
		annotations:  mcp.ToolAnnotations{
			read_only_hint:   false
			destructive_hint: false
			open_world_hint:  false
		}
	}
}

fn edit_file_tool() mcp.Tool {
	return mcp.Tool{
		name:         'edit_file'
		description:  'Replace text in a file. `old_text` must occur exactly once unless `replace_all` is set.'
		input_schema: object_schema('"path":{"type":"string","description":"File path relative to the root."},' +
			'"old_text":{"type":"string","description":"Text to replace."},' +
			'"new_text":{"type":"string","description":"Replacement text."},' +
			'"replace_all":{"type":"boolean","description":"Replace every occurrence."}',
			['path', 'old_text', 'new_text'])
		annotations:  mcp.ToolAnnotations{
			read_only_hint:   false
			destructive_hint: true
			open_world_hint:  false
		}
	}
}

fn create_directory_tool() mcp.Tool {
	return mcp.Tool{
		name:         'create_directory'
		description:  'Create a directory and any missing parents.'
		input_schema: object_schema('"path":{"type":"string","description":"Directory path relative to the root."}',
			['path'])
		annotations:  mcp.ToolAnnotations{
			read_only_hint:   false
			destructive_hint: false
			idempotent_hint:  true
			open_world_hint:  false
		}
	}
}

fn move_file_tool() mcp.Tool {
	return mcp.Tool{
		name:         'move_file'
		description:  'Move or rename a file or directory.'
		input_schema: object_schema('"source":{"type":"string","description":"Existing path relative to the root."},' +
			'"destination":{"type":"string","description":"New path relative to the root."}',
			['source', 'destination'])
		annotations:  mcp.ToolAnnotations{
			read_only_hint:   false
			destructive_hint: true
			open_world_hint:  false
		}
	}
}

struct ReadFileArgs {
	path string @[json: path]
}

struct ListDirectoryArgs {
	path string = '.' @[json: path]
}

struct DirectoryTreeArgs {
	path      string = '.' @[json: path]
	max_depth int          @[json: max_depth]
}

struct SearchFilesArgs {
	path          string = '.' @[json: path]
	pattern       string       @[json: pattern]
	match_content bool         @[json: match_content]
	max_results   int          @[json: max_results]
}

struct GetFileInfoArgs {
	path string @[json: path]
}

struct WriteFileArgs {
	path    string @[json: path]
	content string @[json: content]
}

struct EditFileArgs {
	path        string @[json: path]
	old_text    string @[json: old_text]
	new_text    string @[json: new_text]
	replace_all bool   @[json: replace_all]
}

struct CreateDirectoryArgs {
	path string @[json: path]
}

struct MoveFileArgs {
	source      string @[json: source]
	destination string @[json: destination]
}

// decode_args decodes raw tool arguments, treating '' and `null` as `{}` so
// every field keeps its declared default.
fn decode_args[T](arguments string) !T {
	trimmed := arguments.trim_space()
	input := if trimmed == '' || trimmed == 'null' { '{}' } else { trimmed }
	return json.decode_standard[T](input) or {
		return error('filesystem: invalid arguments: ${err.msg()}')
	}
}

// require_writable refuses a writing tool on a read-only filesystem.
fn (f &FileSystem) require_writable() ! {
	if f.config.read_only {
		return error('filesystem: `${f.root}` is mounted read-only')
	}
}

fn (f &FileSystem) tool_read_file(arguments string) !mcp.ToolResult {
	args := decode_args[ReadFileArgs](arguments)!
	if args.path == '' {
		return error('filesystem: path is required')
	}
	data := f.read_file(args.path)!
	if is_text_data(data) {
		return mcp.tool_text_result(data.bytestr())
	}
	return mcp.tool_text_result('binary file (${data.len} bytes), base64:\n${base64.encode(data)}')
}

struct DirectoryEntry {
	name string
	kind string @[json: type]
	size i64
}

fn (f &FileSystem) tool_list_directory(arguments string) !mcp.ToolResult {
	args := decode_args[ListDirectoryArgs](arguments)!
	full := f.resolve(args.path)!
	if !os.is_dir(full) {
		return error('filesystem: `${args.path}` is not a directory')
	}
	entries := f.os_fs.read_dir(args.path)!
	mut items := []DirectoryEntry{cap: entries.len}
	for entry in entries {
		info := entry.info() or { continue }
		items << DirectoryEntry{
			name: entry.name()
			kind: if entry.is_dir() { 'directory' } else { 'file' }
			size: i64(info.size())
		}
	}
	return mcp.tool_text_result(json.encode(items))
}

fn (f &FileSystem) tool_directory_tree(arguments string) !mcp.ToolResult {
	args := decode_args[DirectoryTreeArgs](arguments)!
	full := f.resolve(args.path)!
	if !os.is_dir(full) {
		return error('filesystem: `${args.path}` is not a directory')
	}
	depth := if args.max_depth <= 0 { directory_tree_default_depth } else { args.max_depth }
	mut lines := []string{}
	f.collect_tree(args.path, '', 0, depth, mut lines)
	if lines.len == 0 {
		return mcp.tool_text_result('(empty directory)')
	}
	return mcp.tool_text_result(lines.join('\n'))
}

// collect_tree appends the indented tree of `rel` to `lines`, descending at
// most `max_depth` levels and never into symlinks.
fn (f &FileSystem) collect_tree(rel string, indent string, depth int, max_depth int, mut lines []string) {
	if lines.len >= max_tree_entries {
		return
	}
	entries := f.os_fs.read_dir(rel) or { return }
	for entry in entries {
		if lines.len >= max_tree_entries {
			lines << '${indent}... (truncated)'
			return
		}
		if entry.typ() == .directory {
			lines << '${indent}${entry.name()}/'
			if depth + 1 < max_depth {
				f.collect_tree(join_rel(rel, entry.name()), indent + '  ', depth + 1, max_depth,
					mut lines)
			}
		} else {
			info := entry.info() or { continue }
			lines << '${indent}${entry.name()} (${info.size()} bytes)'
		}
	}
}

fn (f &FileSystem) tool_search_files(arguments string) !mcp.ToolResult {
	args := decode_args[SearchFilesArgs](arguments)!
	if args.pattern == '' {
		return error('filesystem: pattern is required')
	}
	limit := if args.max_results <= 0 { search_default_limit } else { args.max_results }
	full := f.resolve(args.path)!
	if !os.exists(full) {
		return error('filesystem: `${args.path}` does not exist')
	}
	mut matches := []string{}
	if os.is_dir(full) {
		f.search_dir(args.path, args.pattern, args.match_content, limit, mut matches)
	} else {
		f.search_file(args.path, args.pattern, args.match_content, limit, mut matches)
	}
	if matches.len == 0 {
		return mcp.tool_text_result('no matches')
	}
	return mcp.tool_text_result(matches.join('\n'))
}

// search_dir searches the entries of `rel`, skipping symlinks.
fn (f &FileSystem) search_dir(rel string, pattern string, match_content bool, limit int, mut matches []string) {
	if matches.len >= limit {
		return
	}
	entries := f.os_fs.read_dir(rel) or { return }
	for entry in entries {
		if matches.len >= limit {
			return
		}
		child := join_rel(rel, entry.name())
		match entry.typ() {
			.directory { f.search_dir(child, pattern, match_content, limit, mut matches) }
			.regular { f.search_file(child, pattern, match_content, limit, mut matches) }
			else {}
		}
	}
}

// search_file matches one file by name, or greps its text contents.
fn (f &FileSystem) search_file(rel string, pattern string, match_content bool, limit int, mut matches []string) {
	if matches.len >= limit {
		return
	}
	if !match_content {
		if glob_match(pattern, os.file_name(rel)) {
			matches << rel
		}
		return
	}
	size := os.file_size(f.absolute_path(rel))
	if i64(size) > f.config.max_file_size {
		return
	}
	data := f.read_file(rel) or { return }
	if !is_text_data(data) {
		return
	}
	for i, line in data.bytestr().split_into_lines() {
		if line.contains(pattern) {
			matches << '${rel}:${i + 1}: ${line}'
			if matches.len >= limit {
				return
			}
		}
	}
}

// glob_match reports whether `name` matches a `*`/`?` glob pattern.
fn glob_match(pattern string, name string) bool {
	pbytes := pattern.bytes()
	nbytes := name.bytes()
	mut p := 0
	mut n := 0
	mut star := -1
	mut mark := 0
	for n < nbytes.len {
		if p < pbytes.len && (pbytes[p] == nbytes[n] || pbytes[p] == `?`) {
			p++
			n++
		} else if p < pbytes.len && pbytes[p] == `*` {
			star = p
			mark = n
			p++
		} else if star != -1 {
			p = star + 1
			mark++
			n = mark
		} else {
			return false
		}
	}
	for p < pbytes.len && pbytes[p] == `*` {
		p++
	}
	return p == pbytes.len
}

struct FileInfoSummary {
	path     string
	name     string
	kind     string @[json: type]
	size     i64
	mode     int
	modified i64
}

fn (f &FileSystem) tool_get_file_info(arguments string) !mcp.ToolResult {
	args := decode_args[GetFileInfoArgs](arguments)!
	if args.path == '' {
		return error('filesystem: path is required')
	}
	info := f.os_fs.stat(args.path)!
	kind := match info.mode().typ {
		.directory { 'directory' }
		.symbolic_link { 'symlink' }
		.regular { 'file' }
		else { 'other' }
	}
	summary := FileInfoSummary{
		path:     args.path
		name:     info.name()
		kind:     kind
		size:     i64(info.size())
		mode:     int(info.mode().bitmask())
		modified: info.mod_time()
	}
	return mcp.tool_text_result(json.encode(summary))
}

fn (f &FileSystem) tool_write_file(arguments string) !mcp.ToolResult {
	f.require_writable()!
	args := decode_args[WriteFileArgs](arguments)!
	if args.path == '' {
		return error('filesystem: path is required')
	}
	if i64(args.content.len) > f.config.max_file_size {
		return error('filesystem: content is larger than max_file_size ${f.config.max_file_size}')
	}
	full := f.resolve(args.path)!
	if os.is_dir(full) {
		return error('filesystem: `${args.path}` is a directory')
	}
	parent := os.dir(full)
	if !os.exists(parent) {
		os.mkdir_all(parent)!
	}
	os.write_file(full, args.content)!
	return mcp.tool_text_result('wrote ${args.content.len} bytes to ${args.path}')
}

fn (f &FileSystem) tool_edit_file(arguments string) !mcp.ToolResult {
	f.require_writable()!
	args := decode_args[EditFileArgs](arguments)!
	if args.path == '' {
		return error('filesystem: path is required')
	}
	if args.old_text == '' {
		return error('filesystem: old_text is required')
	}
	full := f.resolve(args.path)!
	if os.is_dir(full) {
		return error('filesystem: `${args.path}` is a directory')
	}
	data := f.read_file(args.path)!
	text := data.bytestr()
	occurrences := text.count(args.old_text)
	if occurrences == 0 {
		return error('filesystem: old_text was not found in `${args.path}`')
	}
	if occurrences > 1 && !args.replace_all {
		return error('filesystem: old_text occurs ${occurrences} times in `${args.path}`; set replace_all')
	}
	updated := if args.replace_all {
		text.replace(args.old_text, args.new_text)
	} else {
		text.replace_once(args.old_text, args.new_text)
	}
	if i64(updated.len) > f.config.max_file_size {
		return error('filesystem: edited content is larger than max_file_size ${f.config.max_file_size}')
	}
	os.write_file(full, updated)!
	return mcp.tool_text_result('replaced ${occurrences} occurrence(s) in ${args.path}')
}

fn (f &FileSystem) tool_create_directory(arguments string) !mcp.ToolResult {
	f.require_writable()!
	args := decode_args[CreateDirectoryArgs](arguments)!
	if args.path == '' {
		return error('filesystem: path is required')
	}
	full := f.resolve(args.path)!
	if os.exists(full) {
		if !os.is_dir(full) {
			return error('filesystem: `${args.path}` exists and is not a directory')
		}
		return mcp.tool_text_result('directory ${args.path} already exists')
	}
	os.mkdir_all(full)!
	return mcp.tool_text_result('created directory ${args.path}')
}

fn (f &FileSystem) tool_move_file(arguments string) !mcp.ToolResult {
	f.require_writable()!
	args := decode_args[MoveFileArgs](arguments)!
	if args.source == '' || args.destination == '' {
		return error('filesystem: source and destination are required')
	}
	source := f.resolve(args.source)!
	if !os.exists(source) {
		return error('filesystem: `${args.source}` does not exist')
	}
	destination := f.resolve(args.destination)!
	if source == destination {
		return error('filesystem: source and destination are the same path')
	}
	parent := os.dir(destination)
	if !os.exists(parent) {
		os.mkdir_all(parent)!
	}
	os.mv(source, destination)!
	return mcp.tool_text_result('moved ${args.source} to ${args.destination}')
}

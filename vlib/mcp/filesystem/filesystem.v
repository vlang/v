module filesystem

import encoding.utf8.validate
import mcp
import net.urllib
import os

// Config controls a `FileSystem` provider.
pub struct Config {
pub:
	// root is the directory every request path resolves inside.
	root string
	// read_only hides the tools that change the filesystem. It defaults to
	// true, so a provider is safe unless writes are asked for.
	read_only bool = true
	// max_file_size is the largest file, in bytes, the provider reads.
	max_file_size i64 = 16 << 20
	// follow_symlinks allows relative paths to resolve outside root through a
	// symlink. Absolute file URIs are listed and read only if they resolve inside root.
	follow_symlinks bool
}

// FileSystem serves one directory tree over MCP with root confinement.
pub struct FileSystem {
pub:
	// config is the configuration the filesystem was created from, with
	// `root` replaced by its resolved real path.
	config Config
	// root is the real path of the configured root.
	root string
	// os_fs is the OS-backed filesystem implementation over root.
	os_fs OsFS
}

// new validates `config.root` and returns a filesystem confined to it.
pub fn new(config Config) !FileSystem {
	if config.root.trim_space() == '' {
		return error('filesystem: root is required')
	}
	if !os.exists(config.root) {
		return error('filesystem: root `${config.root}` does not exist')
	}
	if !os.is_dir(config.root) {
		return error('filesystem: root `${config.root}` is not a directory')
	}
	root := os.real_path(config.root)
	resolved := Config{
		root:            root
		read_only:       config.read_only
		max_file_size:   config.max_file_size
		follow_symlinks: config.follow_symlinks
	}
	return FileSystem{
		config: resolved
		root:   root
		os_fs:  OsFS{
			root:            root
			follow_symlinks: config.follow_symlinks
		}
	}
}

// resolve maps a request path to an absolute path inside the root.
pub fn (f &FileSystem) resolve(path string) !string {
	return f.os_fs.resolve(path)
}

// read_file reads a file under the root after enforcing `max_file_size`.
pub fn (f &FileSystem) read_file(path string) ![]u8 {
	full := f.resolve(path)!
	if os.is_dir(full) {
		return error('filesystem: `${path}` is a directory')
	}
	size := os.file_size(full)
	if i64(size) > f.config.max_file_size {
		return error('filesystem: `${path}` is ${size} bytes, larger than max_file_size ${f.config.max_file_size}')
	}
	data := f.os_fs.read_file(path)!
	if i64(data.len) > f.config.max_file_size {
		return error('filesystem: `${path}` grew past max_file_size ${f.config.max_file_size} while being read')
	}
	return data
}

// register adds the tools, resources and resource templates of this
// filesystem to `server`. When writes are enabled, `write_file` advertises
// `destructiveHint: true` because it can replace existing content.
pub fn (mut f FileSystem) register(mut server mcp.Server) ! {
	filesystem := &FileSystem{
		config: f.config
		root:   f.root
		os_fs:  f.os_fs
	}
	for tool in f.tools() {
		name := tool.name
		server.add_tool(tool, fn [filesystem, name] (ctx mcp.Context,
			arguments string) !mcp.ToolResult {
			if ctx.is_cancelled() {
				return mcp.tool_text_result('${name} was cancelled before it started')
			}
			return filesystem.call_tool(name, arguments)
		})!
	}
	for resource in f.resources() {
		uri := resource.uri
		server.add_resource(resource, fn [filesystem, uri] (_ mcp.Context,
			_ string) !mcp.ReadResourceResult {
			return filesystem.read_resource(uri)
		})!
	}
	for template in f.resource_templates() {
		server.add_resource_template_handler(template, fn [filesystem] (_ mcp.Context,
			uri string) !mcp.ReadResourceResult {
			return filesystem.read_resource(uri)
		})!
	}
}

// max_walk_depth bounds directory recursion even when the caller asks for no
// depth limit, so a junction loop cannot hang a walk.
const max_walk_depth = 64

// join_rel joins two slash-separated relative paths.
fn join_rel(base string, name string) string {
	if base == '' || base == '.' {
		return name
	}
	return '${base}/${name}'
}

// absolute_path joins a slash-separated relative path with the root, without
// resolving symlinks.
fn (f &FileSystem) absolute_path(rel string) string {
	if rel == '' || rel == '.' {
		return f.root
	}
	return os.norm_path(os.join_path(f.root, rel))
}

// walk_relative returns the relative paths below `rel`, depth first, at most
// `limit` entries. A negative `max_depth` means no limit besides max_walk_depth.
fn (f &FileSystem) walk_relative(rel string, max_depth int, limit int) []string {
	mut result := []string{}
	f.collect_relative(rel, 0, max_depth, limit, mut result)
	return result
}

// collect_relative appends the entries below `rel` to `result`. It only
// recurses into real directories, never into symlinks, so the walk cannot loop.
fn (f &FileSystem) collect_relative(rel string, depth int, max_depth int, limit int, mut result []string) {
	if result.len >= limit || depth >= max_walk_depth {
		return
	}
	entries := f.os_fs.read_dir(rel) or { return }
	for entry in entries {
		if result.len >= limit {
			return
		}
		child := join_rel(rel, entry.name())
		result << child
		if entry.typ() == .directory && (max_depth < 0 || depth + 1 < max_depth) {
			f.collect_relative(child, depth + 1, max_depth, limit, mut result)
		}
	}
}

// is_text_data reports whether `data` looks like UTF-8 text: it contains no
// NUL byte and every byte sequence is valid UTF-8.
pub fn is_text_data(data []u8) bool {
	if data.len == 0 {
		return true
	}
	for b in data {
		if b == 0 {
			return false
		}
	}
	return validate.utf8_data(data.data, data.len)
}

// mime_type_for returns the MIME type of a path, guessed from its extension.
pub fn mime_type_for(path string) string {
	return match os.file_ext(path).to_lower() {
		'.txt', '.text', '.log', '.ini', '.cfg', '.conf' { 'text/plain' }
		'.md', '.markdown' { 'text/markdown' }
		'.v', '.vsh' { 'text/x-v' }
		'.json' { 'application/json' }
		'.jsonl' { 'application/x-ndjson' }
		'.html', '.htm' { 'text/html' }
		'.css' { 'text/css' }
		'.js', '.mjs' { 'text/javascript' }
		'.xml' { 'application/xml' }
		'.csv' { 'text/csv' }
		'.tsv' { 'text/tab-separated-values' }
		'.yaml', '.yml' { 'application/yaml' }
		'.toml' { 'application/toml' }
		'.svg' { 'image/svg+xml' }
		'.png' { 'image/png' }
		'.jpg', '.jpeg' { 'image/jpeg' }
		'.gif' { 'image/gif' }
		'.webp' { 'image/webp' }
		'.ico' { 'image/x-icon' }
		'.pdf' { 'application/pdf' }
		'.zip' { 'application/zip' }
		'.gz' { 'application/gzip' }
		'.tar' { 'application/x-tar' }
		'.wasm' { 'application/wasm' }
		'.mp3' { 'audio/mpeg' }
		'.wav' { 'audio/wav' }
		'.mp4' { 'video/mp4' }
		'.ttf' { 'font/ttf' }
		'.otf' { 'font/otf' }
		'.woff' { 'font/woff' }
		'.woff2' { 'font/woff2' }
		'.sh' { 'text/x-shellscript' }
		'.py' { 'text/x-python' }
		'.c', '.h' { 'text/x-c' }
		'.rs' { 'text/x-rust' }
		'.go' { 'text/x-go' }
		'.java' { 'text/x-java' }
		else { 'application/octet-stream' }
	}
}

// file_uri renders an absolute path as a `file://` resource URI, escaping each
// path segment.
pub fn file_uri(path string) string {
	normalized := path.replace('\\', '/')
	mut segments := []string{}
	for segment in normalized.split('/') {
		segments << urllib.path_escape(segment)
	}
	mut joined := segments.join('/')
	if !joined.starts_with('/') {
		joined = '/' + joined
	}
	return 'file://' + joined
}

// path_from_uri extracts the path of a local `file://` resource URI.
// The authority must be empty or localhost (case-insensitive).
pub fn path_from_uri(uri string) !string {
	if !uri.starts_with('file://') {
		return error('filesystem: not a file:// URI: `${uri}`')
	}
	rest := uri['file://'.len..]
	slash := rest.index('/') or { return error('filesystem: missing absolute path in `${uri}`') }
	if slash > 0 && rest[..slash].to_lower() != 'localhost' {
		return error('filesystem: unsupported file URI host in `${uri}`')
	}
	mut path := urllib.path_unescape(rest[slash..])!
	$if windows {
		bytes := path.bytes()
		if bytes.len >= 3 && bytes[0] == `/` && bytes[2] == `:` {
			path = path[1..]
		}
		path = path.replace('/', '\\')
	}
	return path
}

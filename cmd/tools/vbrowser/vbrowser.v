// v browser - a small static file server for browser output.
// It sets COOP/COEP on every response, so SharedArrayBuffer and
// WebContainers work in the served pages.
module main

import net.http
import os
import strconv
import strings

const coop_value = 'same-origin'
const coep_value = 'require-corp'
const index_file_name = 'index.html'

const usage_text = 'Usage: v browser serve <dir> [--host <host>] [--port <port>]

Serve static files from <dir> for browser output.

Options:
  --host <host>  Interface to listen on (default: 127.0.0.1)
  --port <port>  Port to listen on (default: 3000, 0 picks a free port)

Every response carries:
  Cross-Origin-Opener-Policy: same-origin
  Cross-Origin-Embedder-Policy: require-corp
so SharedArrayBuffer and WebContainers work.'

struct ServeOptions {
mut:
	dir  string
	host string = '127.0.0.1'
	port int    = 3000
}

// StaticFileHandler serves files from `root` with COOP/COEP headers.
struct StaticFileHandler {
	root string
}

fn (h StaticFileHandler) handle(req http.Request) http.Response {
	if req.method !in [.get, .head] {
		return new_response(405, 'text/plain; charset=utf-8', 'method not allowed\n')
	}
	file := resolve_request_path(h.root, req.url) or {
		return new_response(404, 'text/plain; charset=utf-8', 'not found\n')
	}
	path := req.url.all_before('?').all_before('#')
	if !path.ends_with('/') {
		index := resolve_request_path(h.root, path + '/' + index_file_name) or { '' }
		if index == file {
			// The path is a directory. Without the slash at the end, the browser
			// would resolve the relative links of its index file from the parent.
			// More than one slash at the start would name another host.
			mut resp := new_response(301, 'text/plain; charset=utf-8', '')
			resp.header.set(.location, '/' + path.trim_left('/\\') + '/' + req.url[path.len..])
			return resp
		}
	}
	body := os.read_file(file) or {
		return new_response(500, 'text/plain; charset=utf-8', 'cannot read file\n')
	}
	mut resp := new_response(200, mime_type_for(file), body)
	if req.method == .head {
		resp.header.set(.content_length, '${body.len}')
		resp.body = ''
	}
	return resp
}

// new_response builds a response that always carries the COOP/COEP headers.
fn new_response(status int, content_type string, body string) http.Response {
	mut resp := http.Response{
		body:   body
		header: http.new_header_from_map({
			http.CommonHeader.content_type:                 content_type
			http.CommonHeader.cross_origin_opener_policy:   coop_value
			http.CommonHeader.cross_origin_embedder_policy: coep_value
		})
	}
	resp.status_code = status
	return resp
}

// mime_type_for returns the Content-Type for a file path, based on its extension.
fn mime_type_for(path string) string {
	return match os.file_ext(path).to_lower() {
		'.html', '.htm' { 'text/html; charset=utf-8' }
		'.js', '.mjs' { 'text/javascript; charset=utf-8' }
		'.wasm' { 'application/wasm' }
		'.css' { 'text/css; charset=utf-8' }
		'.json', '.map' { 'application/json' }
		'.webmanifest' { 'application/manifest+json' }
		'.svg' { 'image/svg+xml' }
		'.png' { 'image/png' }
		'.jpg', '.jpeg' { 'image/jpeg' }
		'.woff2' { 'font/woff2' }
		'.data' { 'application/octet-stream' }
		'.txt', '.md' { 'text/plain; charset=utf-8' }
		'.ico' { 'image/x-icon' }
		'.gif' { 'image/gif' }
		'.webp' { 'image/webp' }
		'.woff' { 'font/woff' }
		'.ttf' { 'font/ttf' }
		'.xml' { 'application/xml' }
		'.pdf' { 'application/pdf' }
		'.mp4' { 'video/mp4' }
		else { 'application/octet-stream' }
	}
}

// percent_decode decodes %XX escapes in a URL path. `+` is kept as is,
// since it only means space in query strings.
fn percent_decode(path string) string {
	if !path.contains('%') {
		return path
	}
	mut sb := strings.new_builder(path.len)
	mut i := 0
	for i < path.len {
		if path[i] == `%` && i + 2 < path.len {
			hi := hex_value(path[i + 1])
			lo := hex_value(path[i + 2])
			if hi >= 0 && lo >= 0 {
				sb.write_u8(u8(hi * 16 + lo))
				i += 3
				continue
			}
		}
		sb.write_u8(path[i])
		i++
	}
	return sb.str()
}

fn hex_value(c u8) int {
	return match c {
		`0`...`9` { int(c - `0`) }
		`a`...`f` { int(c - `a`) + 10 }
		`A`...`F` { int(c - `A`) + 10 }
		else { -1 }
	}
}

// resolve_request_path maps a request URL path to a file below `root`.
// It returns an error for malformed paths, missing files, and any path that
// would escape the root, including through `..` or a symlink.
fn resolve_request_path(root string, request_path string) !string {
	root_real := os.real_path(root)
	if !os.is_dir(root_real) {
		return error('web root is not a directory: `${root}`')
	}
	raw := request_path.all_before('?').all_before('#')
	if raw.contains_u8(0) {
		return error('invalid path: NUL byte')
	}
	decoded := percent_decode(raw)
	if decoded.contains_u8(0) {
		return error('invalid path: NUL byte')
	}
	mut segments := []string{}
	// Both separators are treated as path separators, so a Windows style
	// `..\` cannot smuggle a traversal past the checks below.
	for segment in decoded.replace('\\', '/').split('/') {
		if segment == '' || segment == '.' {
			continue
		}
		if segment == '..' {
			if segments.len == 0 {
				return error('path escapes the web root: `${request_path}`')
			}
			segments.pop()
			continue
		}
		// A drive prefix (`C:`) or an alternate stream name (`file:stream`)
		// must not select anything outside the root.
		if segment.contains(':') {
			return error('invalid path segment: `${segment}`')
		}
		segments << segment
	}
	mut candidate := root_real
	if segments.len > 0 {
		candidate = os.join_path(root_real, segments.join('/'))
	}
	if os.is_dir(candidate) {
		candidate = os.join_path(candidate, index_file_name)
	}
	if !os.is_file(candidate) {
		return error('not found: `${request_path}`')
	}
	resolved := os.real_path(candidate)
	if !path_is_within(root_real, resolved) {
		return error('path escapes the web root: `${request_path}`')
	}
	return resolved
}

// path_is_within reports whether `path` is `root` or a descendant of it.
fn path_is_within(root string, path string) bool {
	mut r := root
	mut p := path
	$if windows {
		// Windows paths are case-insensitive.
		r = r.to_lower()
		p = p.to_lower()
	}
	for r.len > 0 && (r.ends_with('/') || r.ends_with('\\')) {
		r = r[..r.len - 1]
	}
	return p == r || p.starts_with(r + os.path_separator)
}

fn parse_serve_args(args []string) !ServeOptions {
	mut opts := ServeOptions{}
	mut has_dir := false
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg in ['-h', '--help'] {
			return error(usage_text)
		}
		mut key := arg
		mut value := ''
		mut has_inline_value := false
		if eq := arg.index('=') {
			key = arg[..eq]
			value = arg[eq + 1..]
			has_inline_value = true
		}
		if !has_inline_value && key in ['--host', '-host', '--port', '-port'] {
			i++
			if i >= args.len {
				return error('option `${arg}` needs a value')
			}
			value = args[i]
		}
		match key {
			'--host', '-host' {
				if value == '' {
					return error('option `${key}` needs a value')
				}
				opts.host = value
			}
			'--port', '-port' {
				opts.port = strconv.atoi(value) or {
					return error('invalid port: `${value}`')
				}
				if opts.port < 0 || opts.port > 65535 {
					return error('port must be between 0 and 65535: `${value}`')
				}
			}
			else {
				if arg.starts_with('-') {
					return error('unknown option `${arg}`')
				}
				if has_dir {
					return error('unexpected argument `${arg}`')
				}
				opts.dir = arg
				has_dir = true
			}
		}
		i++
	}
	if !has_dir {
		return error('missing <dir>')
	}
	return opts
}

fn print_usage() {
	println(usage_text)
}

fn new_static_server(root string, addr string) &http.Server {
	return &http.Server{
		addr:                 addr
		handler:              StaticFileHandler{ root: root }
		show_startup_message: false
	}
}

fn serve(opts ServeOptions) ! {
	root := os.real_path(opts.dir)
	if !os.is_dir(root) {
		return error('not a directory: `${opts.dir}`')
	}
	mut server := new_static_server(root, '${opts.host}:${opts.port}')
	println('v browser: serving `${root}` at http://${opts.host}:${opts.port}/')
	println('v browser: Cross-Origin-Opener-Policy: ${coop_value}')
	println('v browser: Cross-Origin-Embedder-Policy: ${coep_value} (SharedArrayBuffer enabled)')
	server.listen_and_serve()
}

fn main() {
	mut args := os.args[1..].clone()
	// `v browser ...` launches this tool with the command name as its first
	// argument; running the binary directly does not.
	if args.len > 0 && args[0] == 'browser' {
		args = args[1..]
	}
	if args.len == 0 || args[0] in ['help', '-h', '--help'] {
		print_usage()
		return
	}
	if args[0] != 'serve' {
		eprintln('v browser: unknown subcommand `${args[0]}`')
		print_usage()
		exit(1)
	}
	opts := parse_serve_args(args[1..]) or {
		eprintln('v browser serve: ${err.msg()}')
		exit(1)
	}
	serve(opts) or {
		eprintln('v browser serve: ${err.msg()}')
		exit(1)
	}
}

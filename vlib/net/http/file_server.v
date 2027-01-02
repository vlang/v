// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module http

import encoding.html
import io.fs
import net.urllib
import strings

// FileServerOptions configures a FileServer.
pub struct FileServerOptions {
pub:
	// index is the file served for a directory request when it exists.
	index string = 'index.html'
	// spa serves the index file for paths that do not exist, instead of a 404.
	spa bool
	// listing renders a directory listing when a directory has no index file.
	listing bool
	// cache_max_age adds `Cache-Control: public, max-age=N` when it is positive.
	cache_max_age int
	// precompressed serves `foo.gz`, `foo.zst` or `foo.br` when the client accepts it.
	precompressed bool
	// mime_types overrides the Content-Type of an extension, e.g. `'.wasm': 'application/wasm'`.
	// Keys are matched case-insensitively, with or without the leading dot.
	mime_types map[string]string
	// etag returns the entity tag of a served path, when the caller can compute
	// one more cheaply than hashing the bytes (for example from a compile time
	// content hash). Returning none falls back to hashing the served bytes.
	etag fn (string) ?string = unsafe { nil }
}

// FileServer serves a filesystem over HTTP. It implements Handler.
pub struct FileServer {
pub:
	root fs.FS
pub mut:
	options FileServerOptions
}

// file_server returns a FileServer that serves `root` with `options`.
pub fn file_server(root fs.FS, options FileServerOptions) FileServer {
	mut mime_types := map[string]string{}
	for ext, content_type in options.mime_types {
		key := if ext.starts_with('.') { ext.to_lower() } else { '.' + ext.to_lower() }
		mime_types[key] = content_type
	}
	return FileServer{
		root:    root
		options: FileServerOptions{
			index:         options.index
			spa:           options.spa
			listing:       options.listing
			cache_max_age: options.cache_max_age
			precompressed: options.precompressed
			mime_types:    mime_types
			etag:          options.etag
		}
	}
}

// handle serves GET and HEAD requests from the filesystem, and answers any
// other method with 405.
pub fn (mut s FileServer) handle(req Request) Response {
	mut resp := s.handle_request(req)
	if req.method == .head && resp.body != '' {
		// A HEAD response keeps the headers of the GET response, not its body.
		resp.body = ''
	}
	return resp
}

fn (s &FileServer) handle_request(req Request) Response {
	if req.method !in [.get, .head] {
		mut resp := error_response('405 Method Not Allowed', 405)
		resp.header.set(.allow, file_server_methods)
		return resp
	}
	url := urllib.parse_request_uri(req.url) or { return not_found() }
	path := if url.path == '' { '/' } else { url.path }
	name := file_server_path(path) or { return not_found() }
	info := fs.stat(s.root, name) or { return s.serve_spa_or_not_found(req) }
	if info.is_dir() {
		if !path.ends_with('/') && name != '.' {
			return directory_redirect(url)
		}
		return s.serve_directory(req, name)
	}
	return s.serve_file(req, name)
}

const file_server_methods = 'GET, HEAD'

// file_server_path maps a decoded request path to a filesystem path. The root
// path maps to '.', one leading and one trailing slash are dropped, and a path
// with any element `fs.valid_path` rejects (an empty one, '.', '..') is refused.
fn file_server_path(path string) ?string {
	mut name := path
	if name.starts_with('/') {
		name = name[1..]
	}
	if name.ends_with('/') {
		name = name[..name.len - 1]
	}
	if name == '' {
		if path == '/' {
			return '.'
		}
		return none
	}
	if !fs.valid_path(name) {
		return none
	}
	return name
}

// directory_redirect sends a directory request without its trailing slash to
// the slash form, so that relative links in an index or a listing resolve.
fn directory_redirect(url urllib.URL) Response {
	mut location := url.escaped_path()
	if !location.ends_with('/') {
		location += '/'
	}
	if url.raw_query != '' {
		location += '?' + url.raw_query
	}
	return redirect(location, 301)
}

fn (s &FileServer) serve_directory(req Request, name string) Response {
	if index_name := s.index_file(name) {
		return s.serve_file(req, index_name)
	}
	if s.options.listing {
		return s.serve_listing(name)
	}
	return not_found()
}

// index_file returns the index file of directory `name`, when one is
// configured, is a valid path and is present as a non-directory.
fn (s &FileServer) index_file(name string) ?string {
	if s.options.index == '' {
		return none
	}
	index_name := if name == '.' { s.options.index } else { name + '/' + s.options.index }
	if !fs.valid_path(index_name) {
		return none
	}
	info := fs.stat(s.root, index_name) or { return none }
	if info.is_dir() {
		return none
	}
	return index_name
}

fn (s &FileServer) serve_spa_or_not_found(req Request) Response {
	if s.options.spa {
		if index_name := s.index_file('.') {
			return s.serve_file(req, index_name)
		}
	}
	return not_found()
}

fn (s &FileServer) serve_listing(name string) Response {
	entries := fs.read_dir(s.root, name) or { return file_server_internal_error() }
	display := if name == '.' { '/' } else { '/${name}/' }
	mut sb := strings.new_builder(1024 + entries.len * 80)
	sb.writeln('<!DOCTYPE html>')
	sb.writeln('<html>')
	sb.writeln('<head><meta charset="utf-8"><title>Index of ${html.escape(display)}</title></head>')
	sb.writeln('<body>')
	sb.writeln('<h1>Index of ${html.escape(display)}</h1>')
	sb.writeln('<ul>')
	if name != '.' {
		sb.writeln('<li><a href="../">../</a></li>')
	}
	for entry in entries {
		suffix := if entry.is_dir() { '/' } else { '' }
		href := html.escape(urllib.path_escape(entry.name()) + suffix)
		label := html.escape(entry.name() + suffix)
		sb.writeln('<li><a href="${href}">${label}</a></li>')
	}
	sb.writeln('</ul>')
	sb.writeln('</body>')
	sb.writeln('</html>')
	body := sb.str()
	mut resp := new_response(status: .ok, body: body)
	resp.header.set(.content_type, 'text/html; charset=utf-8')
	resp.header.set(.content_length, body.len.str())
	return resp
}

// serve_file answers one regular file. The bytes are read whole with
// `fs.read_file`; a seek-based path for very large files can replace that read
// without changing the response construction below.
fn (s &FileServer) serve_file(req Request, name string) Response {
	mut served_name := name
	mut content_encoding := ''
	if s.options.precompressed {
		accept := req.header.values(.accept_encoding).join(', ')
		if variant := precompressed_variant(s.root, name, accept) {
			served_name += variant.suffix
			content_encoding = variant.encoding
		}
	}
	data := fs.read_file(s.root, served_name) or { return file_server_internal_error() }
	etag := if s.options.etag != unsafe { nil } {
		s.options.etag(served_name) or { file_etag(data) }
	} else {
		file_etag(data)
	}
	mut header := new_header()
	header.set(.etag, etag)
	if content_encoding != '' {
		header.set(.content_encoding, content_encoding)
	}
	if s.options.precompressed {
		header.set(.vary, 'Accept-Encoding')
	}
	if s.options.cache_max_age > 0 {
		header.set(.cache_control, 'public, max-age=${s.options.cache_max_age}')
	}
	if_none_match := req.header.get(.if_none_match) or { '' }
	if if_none_match != '' && etag_matches(if_none_match, etag) {
		mut resp := new_response(status: .not_modified, header: header)
		// The server fills an absent Content-Length with the body length, which
		// a 304 must not report as 0: describe the representation instead.
		resp.header.set(.content_length, data.len.str())
		return resp
	}
	header.set(.content_type, s.content_type_for(name))
	header.set(.accept_ranges, 'bytes')
	mut status := Status.ok
	mut byte_range := ParsedByteRange{
		status: .full
	}
	range_value := req.header.get(.range) or { '' }
	if range_value != '' && if_range_holds(req.header.get(.if_range) or { '' }, etag) {
		byte_range = parse_range_header(range_value, u64(data.len))
		match byte_range.status {
			.unsatisfiable {
				header.set(.content_range, 'bytes */${data.len}')
				mut resp := new_response(status: .requested_range_not_satisfiable, header: header)
				resp.header.set(.content_length, '0')
				return resp
			}
			.partial {
				status = .partial_content
				header.set(.content_range, 'bytes ${byte_range.start}-${byte_range.end}/${data.len}')
			}
			.full {}
		}
	}
	body := if byte_range.status == .partial {
		data[int(byte_range.start)..int(byte_range.end) + 1]
	} else {
		data
	}
	header.set(.content_length, body.len.str())
	mut resp := new_response(status: status, header: header)
	if req.method != .head {
		resp.body = body.bytestr()
	}
	return resp
}

fn file_server_internal_error() Response {
	return error_response('500 Internal Server Error', 500)
}

// file_server_mime_type returns the Content-Type of `ext`, which includes the
// leading dot, or '' when the extension is unknown. The table is local to this
// file so that net.http keeps its module dependencies unchanged; an application
// can add more through FileServerOptions.mime_types.
fn file_server_mime_type(ext string) string {
	return file_server_mime_types[ext]
}

const file_server_mime_types = {
	'.avif':  'image/avif'
	'.css':   'text/css'
	'.csv':   'text/csv'
	'.gif':   'image/gif'
	'.gz':    'application/gzip'
	'.htm':   'text/html'
	'.html':  'text/html'
	'.ico':   'image/x-icon'
	'.jpeg':  'image/jpeg'
	'.jpg':   'image/jpeg'
	'.js':    'text/javascript'
	'.json':  'application/json'
	'.map':   'application/json'
	'.mjs':   'text/javascript'
	'.md':    'text/markdown'
	'.mp3':   'audio/mpeg'
	'.mp4':   'video/mp4'
	'.ogg':   'audio/ogg'
	'.otf':   'font/otf'
	'.pdf':   'application/pdf'
	'.png':   'image/png'
	'.svg':   'image/svg+xml'
	'.tar':   'application/x-tar'
	'.ttf':   'font/ttf'
	'.txt':   'text/plain'
	'.wasm':  'application/wasm'
	'.webm':  'video/webm'
	'.webp':  'image/webp'
	'.woff':  'font/woff'
	'.woff2': 'font/woff2'
	'.xml':   'text/xml'
	'.zip':   'application/zip'
}

// content_type_for returns the Content-Type of `name`: an options override
// first, then the local MIME table, then application/octet-stream.
fn (s &FileServer) content_type_for(name string) string {
	ext := file_extension(name)
	if content_type := s.options.mime_types[ext] {
		return content_type
	}
	mime_type := file_server_mime_type(ext)
	if mime_type != '' {
		return mime_type
	}
	return 'application/octet-stream'
}

// file_extension returns the lowercased extension of the last element of a
// slash-separated path, including the dot, or '' when there is none.
fn file_extension(name string) string {
	base := name.all_after_last('/')
	pos := base.last_index_u8(`.`)
	if pos <= 0 {
		return ''
	}
	return base[pos..].to_lower()
}

const file_server_hash_offset = u64(0xcbf29ce484222325)

const file_server_hash_prime = u64(0x100000001b3)

// content_hash returns the 64-bit FNV-1a hash of `data` that an ETag is derived
// from. It hashes at request time; a filesystem that knows its content at
// compile time can later supply a precomputed value here instead.
fn content_hash(data []u8) u64 {
	mut hash := file_server_hash_offset
	for b in data {
		hash ^= u64(b)
		hash *= file_server_hash_prime
	}
	return hash
}

// file_etag returns the strong entity tag of `data`.
fn file_etag(data []u8) string {
	return '"${content_hash(data).hex_full()}"'
}

// etag_matches reports whether an If-None-Match value lists `etag`. It uses the
// weak comparison of RFC 9110 section 13.1.2, so `W/` prefixes are ignored.
fn etag_matches(if_none_match string, etag string) bool {
	if if_none_match.trim_space() == '*' {
		return true
	}
	opaque := etag_opaque(etag)
	for candidate in if_none_match.split(',') {
		if etag_opaque(candidate.trim_space()) == opaque {
			return true
		}
	}
	return false
}

// if_range_holds reports whether a Range header applies. An If-Range value must
// be the current strong entity tag. Dates never match, because this server sends
// no Last-Modified header.
fn if_range_holds(if_range string, etag string) bool {
	value := if_range.trim_space()
	return value == '' || (value == etag && !etag.starts_with('W/'))
}

fn etag_opaque(etag string) string {
	trimmed := etag.trim_space()
	return if trimmed.starts_with('W/') { trimmed[2..].trim_space() } else { trimmed }
}

const precompressed_suffixes = ['.gz', '.zst', '.br']

fn precompressed_encoding(suffix string) string {
	return match suffix {
		'.gz' { 'gzip' }
		'.zst' { 'zstd' }
		'.br' { 'br' }
		else { '' }
	}
}

struct PrecompressedVariant {
	suffix   string
	encoding string
}

// precompressed_variant returns the first stored variant of `name` that the
// Accept-Encoding value allows.
fn precompressed_variant(filesystem fs.FS, name string, accept string) ?PrecompressedVariant {
	for suffix in precompressed_suffixes {
		encoding := precompressed_encoding(suffix)
		if !accepts_encoding(accept, encoding) {
			continue
		}
		info := fs.stat(filesystem, name + suffix) or { continue }
		if info.is_dir() {
			continue
		}
		return PrecompressedVariant{
			suffix:   suffix
			encoding: encoding
		}
	}
	return none
}

// accepts_encoding reports whether an Accept-Encoding value allows `encoding`.
// A token with q=0 refuses it, an explicit token takes precedence over `*`, and
// a missing header advertises nothing.
fn accepts_encoding(accept string, encoding string) bool {
	mut wildcard := false
	mut explicit := false
	mut accepted := false
	for raw in accept.split(',') {
		parts := raw.split(';')
		token := parts[0].trim_space().to_lower()
		if token == '' {
			continue
		}
		q := encoding_quality(parts)
		if token == encoding {
			explicit = true
			accepted = q > 0
		} else if token == '*' && q > 0 {
			wildcard = true
		}
	}
	if explicit {
		return accepted
	}
	return wildcard
}

// encoding_quality reduces an Accept-Encoding q parameter to 0 or 1: only a
// zero quality matters, since any positive one is acceptable.
fn encoding_quality(parts []string) int {
	for param in parts[1..] {
		p := param.trim_space().to_lower()
		if p.starts_with('q=') {
			return if p[2..].trim_space().trim('0.') == '' { 0 } else { 1 }
		}
	}
	return 1
}

enum RangeStatus {
	full
	partial
	unsatisfiable
}

struct ParsedByteRange {
	status RangeStatus
	start  u64
	end    u64 // inclusive
}

// parse_range_header parses a single `bytes=` range against a representation
// of `total` bytes. A malformed or multi-range value is answered whole, as the
// RFC permits; a well formed range outside the representation is unsatisfiable.
fn parse_range_header(value string, total u64) ParsedByteRange {
	full := ParsedByteRange{
		status: .full
	}
	trimmed := value.trim_space()
	if trimmed.len < 6 || trimmed[..5].to_lower() != 'bytes' || trimmed[5] != `=` {
		return full
	}
	spec := trimmed[6..].trim_space()
	if spec.contains(',') {
		// Only a single range is supported; serve the whole representation.
		return full
	}
	dash := spec.index_u8(`-`)
	if dash < 0 {
		return full
	}
	first := spec[..dash].trim_space()
	last := spec[dash + 1..].trim_space()
	if first == '' {
		suffix_len := parse_range_number(last) or { return full }
		if suffix_len == 0 || total == 0 {
			return ParsedByteRange{
				status: .unsatisfiable
			}
		}
		start := if suffix_len >= total { u64(0) } else { total - suffix_len }
		return ParsedByteRange{
			status: .partial
			start:  start
			end:    total - 1
		}
	}
	start := parse_range_number(first) or { return full }
	if start >= total {
		return ParsedByteRange{
			status: .unsatisfiable
		}
	}
	mut end := total - 1
	if last != '' {
		last_pos := parse_range_number(last) or { return full }
		if last_pos < start {
			return full
		}
		if last_pos < end {
			end = last_pos
		}
	}
	return ParsedByteRange{
		status: .partial
		start:  start
		end:    end
	}
}

fn parse_range_number(text string) ?u64 {
	if text.len == 0 {
		return none
	}
	mut value := u64(0)
	for c in text {
		if c < `0` || c > `9` {
			return none
		}
		digit := u64(c - `0`)
		if value > (max_u64 - digit) / 10 {
			return none
		}
		value = value * 10 + digit
	}
	return value
}

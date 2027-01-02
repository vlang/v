module http

import io.fs
import os

// MemFileServerInfo is the fs.FileInfo that MemFileServerFS reports.
pub struct MemFileServerInfo {
	name_ string
	size_ u64
	dir   bool
}

pub fn (info MemFileServerInfo) name() string {
	return info.name_
}

pub fn (info MemFileServerInfo) size() u64 {
	return info.size_
}

pub fn (info MemFileServerInfo) mode() os.FileMode {
	return os.FileMode{
		typ: if info.dir { .directory } else { .regular }
	}
}

pub fn (info MemFileServerInfo) mod_time() i64 {
	return 0
}

pub fn (info MemFileServerInfo) is_dir() bool {
	return info.dir
}

// MemFileServerFS is a small in-memory fs.FS for the file server tests. The
// server only reaches a filesystem through fs.read_file, fs.stat and fs.read_dir,
// so those are the interfaces it implements; `open` is required by fs.FS but is
// never called.
pub struct MemFileServerFS {
pub:
	files     map[string]string
	dirs      map[string]bool
	fail_read map[string]bool
}

pub fn (m MemFileServerFS) open(_name string) !fs.File {
	return error('MemFileServerFS does not support open')
}

pub fn (m MemFileServerFS) read_file(name string) ![]u8 {
	fails := m.fail_read[name] or { false }
	if fails {
		return error('simulated read failure')
	}
	content := m.files[name] or { return error('no such file: ${name}') }
	return content.bytes()
}

pub fn (m MemFileServerFS) stat(name string) !fs.FileInfo {
	if content := m.files[name] {
		return MemFileServerInfo{
			name_: name.all_after_last('/')
			size_: u64(content.len)
		}
	}
	is_dir := m.dirs[name] or { false }
	if is_dir {
		return MemFileServerInfo{
			name_: name.all_after_last('/')
			dir:   true
		}
	}
	return error('no such path: ${name}')
}

pub fn (m MemFileServerFS) read_dir(name string) ![]fs.DirEntry {
	known_dir := m.dirs[name] or { false }
	if !known_dir {
		return error('not a directory: ${name}')
	}
	prefix := if name == '.' { '' } else { name + '/' }
	mut entries := []fs.DirEntry{}
	for child in m.child_names(prefix) {
		child_path := if name == '.' { child } else { name + '/' + child }
		is_dir := m.dirs[child_path] or { false }
		entries << fs.file_info_to_dir_entry(MemFileServerInfo{
			name_: child
			dir:   is_dir
		})
	}
	return entries
}

fn (m MemFileServerFS) child_names(prefix string) []string {
	mut names := []string{}
	mut seen := map[string]bool{}
	for path in m.files.keys() {
		child := immediate_child(prefix, path)
		if child != '' && child !in seen {
			seen[child] = true
			names << child
		}
	}
	for path in m.dirs.keys() {
		child := immediate_child(prefix, path)
		if child != '' && child !in seen {
			seen[child] = true
			names << child
		}
	}
	names.sort()
	return names
}

fn immediate_child(prefix string, path string) string {
	if path == '.' || path.len <= prefix.len || !path.starts_with(prefix) {
		return ''
	}
	return path[prefix.len..].all_before('/')
}

fn file_server_test_fs() MemFileServerFS {
	return MemFileServerFS{
		files: {
			'index.html':               '<h1>root index</h1>'
			'hello.txt':                'hello world'
			'page.css':                 'body{}'
			'blob.zzz':                 'blob'
			'app/index.html':           '<html>app</html>'
			'sub/index.html':           '<h1>sub index</h1>'
			'sub/deep.txt':             'deep'
			'noindex/file.txt':         'listed'
			'noindex/nested/inner.txt': 'inner'
			'compressed.txt':           'plain body'
			'compressed.txt.gz':        'gzip body'
			'compressed.txt.br':        'br body'
		}
		dirs:  {
			'.':              true
			'app':            true
			'sub':            true
			'noindex':        true
			'noindex/nested': true
		}
	}
}

fn file_server_request(method Method, url string, headers ...HeaderConfig) Request {
	mut req := Request{
		method: method
		url:    url
	}
	for header in headers {
		req.header.add(header.key, header.value)
	}
	return req
}

fn test_file_server_serves_get_and_head() {
	mut s := file_server(file_server_test_fs(), FileServerOptions{})
	get := s.handle(file_server_request(.get, '/hello.txt'))
	assert get.status_code == 200
	assert get.body == 'hello world'
	assert (get.header.get(.content_type) or { '' }) == 'text/plain'
	assert (get.header.get(.content_length) or { '' }) == '11'
	assert get.header.contains(.etag)
	assert (get.header.get(.accept_ranges) or { '' }) == 'bytes'

	head := s.handle(file_server_request(.head, '/hello.txt'))
	assert head.status_code == 200
	assert head.body == ''
	assert (head.header.get(.content_length) or { '' }) == '11'
	assert (head.header.get(.etag) or { '' }) == (get.header.get(.etag) or { '' })
}

fn test_file_server_missing_path_is_404() {
	mut s := file_server(file_server_test_fs(), FileServerOptions{})
	resp := s.handle(file_server_request(.get, '/missing.txt'))
	assert resp.status_code == 404
	assert resp.body == '404 page not found'
}

fn test_file_server_read_error_is_500() {
	filesystem := MemFileServerFS{
		files:     {
			'hello.txt': 'hello world'
		}
		dirs:      {
			'.': true
		}
		fail_read: {
			'hello.txt': true
		}
	}
	mut s := file_server(filesystem, FileServerOptions{})
	resp := s.handle(file_server_request(.get, '/hello.txt'))
	assert resp.status_code == 500
	assert resp.body == '500 Internal Server Error'
	// The filesystem error, which may name a host path, is not echoed.
	assert !resp.body.contains('hello.txt')
}

fn test_file_server_rejects_other_methods() {
	mut s := file_server(file_server_test_fs(), FileServerOptions{})
	for method in [Method.post, .put, .delete, .options] {
		resp := s.handle(file_server_request(method, '/hello.txt'))
		assert resp.status_code == 405
		assert (resp.header.get(.allow) or { '' }) == 'GET, HEAD'
	}
}

fn test_file_server_serves_directory_index() {
	mut s := file_server(file_server_test_fs(), FileServerOptions{})
	root_body := '<h1>root index</h1>'
	root := s.handle(file_server_request(.get, '/'))
	assert root.status_code == 200
	assert root.body == root_body
	assert (root.header.get(.content_type) or { '' }) == 'text/html'
	app := s.handle(file_server_request(.get, '/app/'))
	assert app.status_code == 200
	assert app.body == '<html>app</html>'
	sub := s.handle(file_server_request(.get, '/sub/'))
	assert sub.status_code == 200
	assert sub.body == '<h1>sub index</h1>'
	head := s.handle(file_server_request(.head, '/'))
	assert head.body == ''
	assert (head.header.get(.content_length) or { '' }) == root_body.len.str()
}

fn test_file_server_redirects_directory_to_slash() {
	mut s := file_server(file_server_test_fs(), FileServerOptions{})
	resp := s.handle(file_server_request(.get, '/sub'))
	assert resp.status_code == 301
	assert (resp.header.get(.location) or { '' }) == '/sub/'
	with_query := s.handle(file_server_request(.get, '/sub?x=1'))
	assert with_query.status_code == 301
	assert (with_query.header.get(.location) or { '' }) == '/sub/?x=1'
}

fn test_file_server_spa_fallback() {
	root := file_server_test_fs()
	mut spa := file_server(root, FileServerOptions{
		spa: true
	})
	resp := spa.handle(file_server_request(.get, '/client/route'))
	assert resp.status_code == 200
	assert resp.body == '<h1>root index</h1>'
	mut plain := file_server(root, FileServerOptions{})
	assert plain.handle(file_server_request(.get, '/client/route')).status_code == 404
}

fn test_file_server_etag_and_if_none_match() {
	mut s := file_server(file_server_test_fs(), FileServerOptions{})
	first := s.handle(file_server_request(.get, '/hello.txt'))
	etag := first.header.get(.etag) or { '' }
	assert etag.starts_with('"')
	assert etag.ends_with('"')
	not_modified := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .if_none_match
		value: etag
	}))
	assert not_modified.status_code == 304
	assert not_modified.body == ''
	assert (not_modified.header.get(.etag) or { '' }) == etag
	weak := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .if_none_match
		value: 'W/${etag}'
	}))
	assert weak.status_code == 304
	listed := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .if_none_match
		value: '"other", ${etag}'
	}))
	assert listed.status_code == 304
	other := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .if_none_match
		value: '"other"'
	}))
	assert other.status_code == 200
	assert other.body == 'hello world'
}

fn test_file_server_uses_a_custom_etag() {
	mut s := file_server(file_server_test_fs(), FileServerOptions{
		etag: fn (name string) ?string {
			if name == 'hello.txt' {
				return '"from-hash"'
			}
			return none
		}
	})
	custom := s.handle(file_server_request(.get, '/hello.txt'))
	assert (custom.header.get(.etag) or { '' }) == '"from-hash"'
	not_modified := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .if_none_match
		value: '"from-hash"'
	}))
	assert not_modified.status_code == 304
	fallback := s.handle(file_server_request(.get, '/page.css'))
	assert fallback.header.contains(.etag)
	assert (fallback.header.get(.etag) or { '' }) != '"from-hash"'
}

fn test_file_server_cache_control() {
	root := file_server_test_fs()
	mut cached := file_server(root, FileServerOptions{
		cache_max_age: 60
	})
	resp := cached.handle(file_server_request(.get, '/hello.txt'))
	assert (resp.header.get(.cache_control) or { '' }) == 'public, max-age=60'
	not_modified := cached.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .if_none_match
		value: resp.header.get(.etag) or { '' }
	}))
	assert (not_modified.header.get(.cache_control) or { '' }) == 'public, max-age=60'
	mut uncached := file_server(root, FileServerOptions{})
	assert uncached.handle(file_server_request(.get, '/hello.txt')).header.get(.cache_control) == none
}

fn test_file_server_range_requests() {
	mut s := file_server(file_server_test_fs(), FileServerOptions{})
	partial := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .range
		value: 'bytes=0-4'
	}))
	assert partial.status_code == 206
	assert partial.body == 'hello'
	assert (partial.header.get(.content_range) or { '' }) == 'bytes 0-4/11'
	assert (partial.header.get(.content_length) or { '' }) == '5'

	suffix := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .range
		value: 'bytes=-5'
	}))
	assert suffix.status_code == 206
	assert suffix.body == 'world'

	open_ended := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .range
		value: 'bytes=6-'
	}))
	assert open_ended.status_code == 206
	assert open_ended.body == 'world'

	multi := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .range
		value: 'bytes=0-1,3-4'
	}))
	assert multi.status_code == 200
	assert multi.body == 'hello world'

	unsatisfiable := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .range
		value: 'bytes=100-200'
	}))
	assert unsatisfiable.status_code == 416
	assert (unsatisfiable.header.get(.content_range) or { '' }) == 'bytes */11'

	head := s.handle(file_server_request(.head, '/hello.txt', HeaderConfig{
		key:   .range
		value: 'bytes=0-4'
	}))
	assert head.status_code == 206
	assert head.body == ''
	assert (head.header.get(.content_length) or { '' }) == '5'
}

fn test_file_server_directory_listing() {
	root := file_server_test_fs()
	mut listed := file_server(root, FileServerOptions{
		listing: true
	})
	resp := listed.handle(file_server_request(.get, '/noindex/'))
	assert resp.status_code == 200
	assert (resp.header.get(.content_type) or { '' }) == 'text/html; charset=utf-8'
	assert resp.body.contains('<a href="../">../</a>')
	assert resp.body.contains('<a href="file.txt">file.txt</a>')
	assert resp.body.contains('<a href="nested/">nested/</a>')
	head := listed.handle(file_server_request(.head, '/noindex/'))
	assert head.body == ''
	assert (head.header.get(.content_length) or { '' }).int() == resp.body.len

	mut unlisted := file_server(root, FileServerOptions{})
	assert unlisted.handle(file_server_request(.get, '/noindex/')).status_code == 404
}

fn test_file_server_precompressed_negotiation() {
	root := file_server_test_fs()
	mut pre := file_server(root, FileServerOptions{
		precompressed: true
	})
	gzip := pre.handle(file_server_request(.get, '/compressed.txt', HeaderConfig{
		key:   .accept_encoding
		value: 'gzip'
	}))
	assert gzip.status_code == 200
	assert gzip.body == 'gzip body'
	assert (gzip.header.get(.content_encoding) or { '' }) == 'gzip'
	assert (gzip.header.get(.vary) or { '' }) == 'Accept-Encoding'
	// The MIME type and the name come from the uncompressed path.
	assert (gzip.header.get(.content_type) or { '' }) == 'text/plain'
	assert (gzip.header.get(.content_length) or { '' }) == '9'

	br := pre.handle(file_server_request(.get, '/compressed.txt', HeaderConfig{
		key:   .accept_encoding
		value: 'br'
	}))
	assert br.body == 'br body'
	assert (br.header.get(.content_encoding) or { '' }) == 'br'

	refused := pre.handle(file_server_request(.get, '/compressed.txt', HeaderConfig{
		key:   .accept_encoding
		value: 'gzip;q=0'
	}))
	assert refused.body == 'plain body'
	assert !refused.header.contains(.content_encoding)
	assert (refused.header.get(.vary) or { '' }) == 'Accept-Encoding'

	mut plain := file_server(root, FileServerOptions{})
	uncompressed := plain.handle(file_server_request(.get, '/compressed.txt', HeaderConfig{
		key:   .accept_encoding
		value: 'gzip'
	}))
	assert uncompressed.body == 'plain body'
	assert !uncompressed.header.contains(.content_encoding)
}

fn test_file_server_mime_types() {
	root := file_server_test_fs()
	mut overridden := file_server(root, FileServerOptions{
		mime_types: {
			'.txt': 'text/x-custom'
		}
	})
	txt := overridden.handle(file_server_request(.get, '/hello.txt'))
	assert (txt.header.get(.content_type) or { '' }) == 'text/x-custom'
	css := overridden.handle(file_server_request(.get, '/page.css'))
	assert (css.header.get(.content_type) or { '' }) == 'text/css'

	mut without_dot := file_server(root, FileServerOptions{
		mime_types: {
			'CSS': 'text/x-style'
		}
	})
	assert (without_dot.handle(file_server_request(.get, '/page.css')).header.get(.content_type) or {
		''
	}) == 'text/x-style'

	mut plain := file_server(root, FileServerOptions{})
	unknown := plain.handle(file_server_request(.get, '/blob.zzz'))
	assert (unknown.header.get(.content_type) or { '' }) == 'application/octet-stream'
}

fn test_file_server_strips_query_and_rejects_invalid_paths() {
	mut s := file_server(file_server_test_fs(), FileServerOptions{})
	query := s.handle(file_server_request(.get, '/hello.txt?download=1'))
	assert query.status_code == 200
	assert query.body == 'hello world'
	for path in ['/../hello.txt', '/%2e%2e/hello.txt', '/sub/../hello.txt', '//hello.txt',
		'/sub//deep.txt'] {
		resp := s.handle(file_server_request(.get, path))
		assert resp.status_code == 404, path
	}
}

fn test_file_server_implements_handler() {
	mut server := file_server(file_server_test_fs(), FileServerOptions{})
	mut handler := Handler(server)
	resp := handler.handle(file_server_request(.get, '/hello.txt'))
	assert resp.status_code == 200
	assert resp.body == 'hello world'
}

fn test_file_server_if_range() {
	mut s := file_server(file_server_test_fs(), FileServerOptions{})
	etag := s.handle(file_server_request(.get, '/hello.txt')).header.get(.etag) or { panic('no etag') }
	for range in ['bytes=6-', 'bytes=100-200'] {
		for value in ['"old"', 'W/${etag}', 'Wed, 21 Oct 2015 07:28:00 GMT'] {
			resp := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
				key:   .range
				value: range
			}, HeaderConfig{
				key:   .if_range
				value: value
			}))
			assert resp.status_code == 200, '${range} ${value}'
			assert resp.body == 'hello world'
			assert resp.header.get(.content_range) == none
		}
	}
	current := s.handle(file_server_request(.get, '/hello.txt', HeaderConfig{
		key:   .range
		value: 'bytes=6-'
	}, HeaderConfig{
		key:   .if_range
		value: etag
	}))
	assert current.status_code == 206
	assert current.body == 'world'
}

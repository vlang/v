// static_fs_test.v - static files served from an io.fs filesystem.
import io
import io.fs
import net.http
import os
import veb

// MemoryFileInfo implements fs.FileInfo for MemoryFS.
struct MemoryFileInfo {
	name_   string
	size_   u64
	is_dir_ bool
}

fn (info MemoryFileInfo) name() string {
	return info.name_
}

fn (info MemoryFileInfo) size() u64 {
	return info.size_
}

fn (info MemoryFileInfo) mode() os.FileMode {
	return os.FileMode{
		typ: if info.is_dir_ { os.FileType.directory } else { os.FileType.regular }
	}
}

fn (info MemoryFileInfo) mod_time() i64 {
	return 0
}

fn (info MemoryFileInfo) is_dir() bool {
	return info.is_dir_
}

// MemoryDirEntry implements fs.DirEntry for MemoryFS.
struct MemoryDirEntry {
	name_   string
	is_dir_ bool
}

fn (entry MemoryDirEntry) name() string {
	return entry.name_
}

fn (entry MemoryDirEntry) is_dir() bool {
	return entry.is_dir_
}

fn (entry MemoryDirEntry) typ() os.FileType {
	return if entry.is_dir_ { os.FileType.directory } else { os.FileType.regular }
}

fn (entry MemoryDirEntry) info() !fs.FileInfo {
	return fs.FileInfo(MemoryFileInfo{
		name_:   entry.name_
		is_dir_: entry.is_dir_
	})
}

// MemoryFS is a read-only in-memory filesystem used to test FS-backed static
// files. It implements the higher-level fs interfaces (read_file, read_dir,
// stat); the static handler never opens file handles.
struct MemoryFS {
	files map[string]string
}

pub fn (m MemoryFS) open(name string) !fs.File {
	content := m.files[name] or { return error('memory fs: no file `${name}`') }
	return fs.File(MemoryFile{
		name:    name
		content: content.bytes()
	})
}

pub fn (m MemoryFS) read_file(name string) ![]u8 {
	content := m.files[name] or { return error('memory fs: no file `${name}`') }
	return content.bytes()
}

pub fn (m MemoryFS) stat(name string) !fs.FileInfo {
	if m.is_dir(name) {
		return fs.FileInfo(MemoryFileInfo{
			name_:   os.base(name)
			is_dir_: true
		})
	}
	content := m.files[name] or { return error('memory fs: no such file `${name}`') }
	return fs.FileInfo(MemoryFileInfo{
		name_: os.base(name)
		size_: u64(content.len)
	})
}

pub fn (m MemoryFS) read_dir(name string) ![]fs.DirEntry {
	if !m.is_dir(name) {
		return error('memory fs: not a directory `${name}`')
	}
	prefix := if name == '.' { '' } else { name + '/' }
	mut children := map[string]bool{}
	for path in m.files.keys() {
		if !path.starts_with(prefix) {
			continue
		}
		rest := path[prefix.len..]
		child := rest.all_before('/')
		seen_dir := children[child] or { false }
		children[child] = seen_dir || rest.contains('/')
	}
	mut entries := []fs.DirEntry{}
	for child, is_dir in children {
		entries << fs.DirEntry(MemoryDirEntry{
			name_:   child
			is_dir_: is_dir
		})
	}
	return entries
}

fn (m MemoryFS) is_dir(name string) bool {
	if name == '.' {
		return true
	}
	for path in m.files.keys() {
		if path.starts_with(name + '/') {
			return true
		}
	}
	return false
}

// MemoryFile is an open handle to one file of MemoryFS.
struct MemoryFile {
	name    string
	content []u8
mut:
	offset int
	closed bool
}

fn (mut f MemoryFile) read(mut buf []u8) !int {
	if f.closed {
		return error('memory fs: file `${f.name}` is closed')
	}
	if f.offset >= f.content.len {
		return io.Eof{}
	}
	remaining := f.content.len - f.offset
	n := if buf.len < remaining { buf.len } else { remaining }
	for i in 0 .. n {
		buf[i] = f.content[f.offset + i]
	}
	f.offset += n
	return n
}

fn (mut f MemoryFile) close() {
	f.closed = true
}

fn (f MemoryFile) stat() !fs.FileInfo {
	return fs.FileInfo(MemoryFileInfo{
		name_: os.base(f.name)
		size_: u64(f.content.len)
	})
}

fn memory_fs() MemoryFS {
	return MemoryFS{
		files: map[string]string{
			'.hidden.txt':       'hidden'
			'docs/index.html':   '<h1>docs</h1>'
			'docs/style.css':    'body { color: red; }'
			'docs/style.css.gz': 'fake-gzip'
			'index.html':        '<h1>root</h1>'
			'logo.png':          'png-bytes'
			'plain':             'no extension'
		}
	}
}

struct FsStaticApp {
	veb.StaticHandler
}

struct FsStaticContext {
	veb.Context
}

fn fs_static_response(mut app FsStaticApp, raw string) http.Response {
	out := veb.handle_raw[FsStaticApp, FsStaticContext](mut app, raw.bytes())
	return http.parse_response(out.bytestr()) or { panic(err) }
}

fn fs_static_get(mut app FsStaticApp, path string) http.Response {
	return fs_static_response(mut app, 'GET ${path} HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n')
}

fn test_handle_static_fs_mounts_at_root() {
	mut app := FsStaticApp{}
	app.handle_static_fs(memory_fs(), true) or { panic(err) }
	assert app.static_fs_files['/index.html'].path == 'index.html'
	assert app.static_fs_files['/docs/style.css'].path == 'docs/style.css'
	// Dotfiles and extension-less files are skipped, like a directory scan.
	if _ := app.static_fs_files['/.hidden.txt'] {
		assert false, 'dotfiles must not be mounted'
	}
	if _ := app.static_fs_files['/plain'] {
		assert false, 'extension-less files must not be mounted'
	}
	// A file at '/' resolves to the root index.
	resp := fs_static_get(mut app, '/')
	assert resp.status_code == 200
	assert resp.body == '<h1>root</h1>'
	assert resp.header.get(.content_type) or { '' }.starts_with('text/html')
	// A nested directory serves its own index.
	docs := fs_static_get(mut app, '/docs')
	assert docs.status_code == 200
	assert docs.body == '<h1>docs</h1>'
}

fn test_mount_static_fs_at_prefix() {
	mut app := FsStaticApp{}
	app.mount_static_fs_at(memory_fs(), '/assets') or { panic(err) }
	assert app.static_fs_files['/assets/docs/style.css'].path == 'docs/style.css'
	css := fs_static_get(mut app, '/assets/docs/style.css')
	assert css.status_code == 200
	assert css.body == 'body { color: red; }'
	assert css.header.get(.content_type) or { '' }.starts_with('text/css')
	index := fs_static_get(mut app, '/assets/')
	assert index.status_code == 200
	assert index.body == '<h1>root</h1>'
}

fn test_mount_static_fs_at_rejects_a_mount_path_without_a_leading_slash() {
	mut app := FsStaticApp{}
	app.mount_static_fs_at(memory_fs(), 'assets') or {
		assert err.msg() == 'invalid mount path! The path should start with `/`'
		return
	}
	assert false, 'a mount path without a leading slash must be rejected'
}

fn test_handle_static_fs_without_root_needs_a_mount_path() {
	mut app := FsStaticApp{}
	app.handle_static_fs(memory_fs(), false) or {
		assert err.msg().contains('mount_static_fs_at')
		return
	}
	assert false, 'a filesystem mount without root must be rejected'
}

fn test_serve_static_fs_registers_a_custom_url() {
	mut app := FsStaticApp{}
	app.serve_static_fs('/custom.css', memory_fs(), 'docs/style.css') or { panic(err) }
	assert app.static_fs_files['/custom.css'].path == 'docs/style.css'
	resp := fs_static_get(mut app, '/custom.css')
	assert resp.status_code == 200
	assert resp.body == 'body { color: red; }'
}

fn test_static_fs_missing_file_is_404() {
	mut app := FsStaticApp{}
	app.handle_static_fs(memory_fs(), true) or { panic(err) }
	resp := fs_static_get(mut app, '/missing.txt')
	assert resp.status_code == 404
}

fn test_static_fs_head_has_headers_but_no_body() {
	mut app := FsStaticApp{}
	app.handle_static_fs(memory_fs(), true) or { panic(err) }
	resp := fs_static_response(mut app,
		'HEAD /index.html HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n')
	assert resp.status_code == 200
	assert resp.body == ''
	assert resp.header.get(.content_length) or { '' } == '<h1>root</h1>'.len.str()
}

fn test_static_fs_serves_a_precompressed_sibling() {
	mut app := FsStaticApp{}
	app.enable_static_gzip = true
	app.handle_static_fs(memory_fs(), true) or { panic(err) }
	resp := fs_static_response(mut app,
		'GET /docs/style.css HTTP/1.1\r\nHost: localhost\r\nAccept-Encoding: gzip\r\nConnection: close\r\n\r\n')
	assert resp.status_code == 200
	assert resp.header.get(.content_encoding) or { '' } == 'gzip'
	assert resp.body == 'fake-gzip'
}

// embedded_static is the real use case: an EmbeddedFS from $embed_dir.
const embedded_static = $embed_dir('testdata/sub_folder')

fn test_handle_static_fs_serves_an_embedded_dir() {
	mut app := FsStaticApp{}
	app.handle_static_fs(embedded_static, true) or { panic(err) }
	resp := fs_static_get(mut app, '/sub.txt')
	assert resp.status_code == 200
	assert resp.body == $embed_file('testdata/sub_folder/sub.txt').to_string()
}

fn test_new_static_registration_replaces_the_previous_source_and_host() {
	mut app := FsStaticApp{}
	disk_path := os.join_path(os.dir(@FILE), 'testdata', 'sub_folder', 'sub.txt')
	app.host_serve_static('old.example', '/page.html', disk_path)!
	app.host_serve_static_fs('localhost', '/page.html', memory_fs(), 'index.html')!
	assert '/page.html' !in app.static_files
	assert fs_static_get(mut app, '/page.html').body == '<h1>root</h1>'
	app.serve_static('/page.html', disk_path)!
	assert '/page.html' !in app.static_fs_files
	assert fs_static_get(mut app, '/page.html').body == os.read_file(disk_path)!
}

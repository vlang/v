module filesystem

import json2 as json
import mcp
import net.http
import os

// TextBlock is one MCP text content block of a tool result.
struct TextBlock {
	text string
}

// text_of joins the text blocks of a tool result.
fn text_of(result mcp.ToolResult) string {
	blocks := json.decode_standard[[]TextBlock](result.content) or { panic(err.msg()) }
	return blocks.map(it.text).join('')
}

// fixture_root creates an empty, unique directory for one test and returns its real path.
// The provider resolves its root (macOS's /tmp is a link to /private/tmp), so URIs and
// paths built from the fixture must use the resolved path to match the provider's.
fn fixture_root(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'mcp_filesystem_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir(root)!
	return os.real_path(root)
}

fn test_reads_listing_and_info() ! {
	root := fixture_root('reads')!
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir(os.join_path(root, 'nested'))!
	os.mkdir(os.join_path(root, 'nested', 'deeper'))!
	os.write_file(os.join_path(root, 'hello.txt'), 'hello world')!
	os.write_file(os.join_path(root, 'nested', 'note.md'), '# note')!
	mut fs := new(Config{ root: root })!
	assert fs.root == os.real_path(root)

	// The io.fs surface.
	data := fs.os_fs.read_file('hello.txt')!
	assert data.bytestr() == 'hello world'
	entries := fs.os_fs.read_dir('nested')!
	assert entries.len == 2
	assert entries[0].name() == 'deeper'
	assert entries[0].is_dir()
	assert !entries[1].is_dir()
	stat := fs.os_fs.stat('hello.txt')!
	assert stat.name() == 'hello.txt'
	assert stat.size() == 11
	assert !stat.is_dir()
	assert fs.os_fs.valid_path('nested/note.md')
	assert !fs.os_fs.valid_path('../hello.txt')

	// FS.open returns a readable io.fs.File.
	mut opened := fs.os_fs.open('hello.txt')!
	mut buf := []u8{len: 5}
	read_bytes := opened.read(mut buf)!
	assert read_bytes == 5
	assert buf.bytestr() == 'hello'
	opened.close()

	// The tools.
	read := text_of(fs.call_tool('read_file', '{"path":"hello.txt"}')!)
	assert read == 'hello world'
	list := text_of(fs.call_tool('list_directory', '{"path":"nested"}')!)
	assert list.contains('"note.md"')
	assert list.contains('"deeper"')
	tree := text_of(fs.call_tool('directory_tree', '{"path":".","max_depth":3}')!)
	assert tree.contains('nested/')
	assert tree.contains('note.md')
	info := text_of(fs.call_tool('get_file_info', '{"path":"hello.txt"}')!)
	assert info.contains('"type":"file"')
	assert info.contains('"size":11')
}

fn test_file_uri_authority() ! {
	local := path_from_uri('file:///srv/a%20b.txt')!
	assert path_from_uri('file://localhost/srv/a%20b.txt')! == local
	assert path_from_uri('file://LOCALHOST/srv/a%20b.txt')! == local
	assert path_from_uri('file:///localhost/srv/a.txt')! == os.join_path(os.path_separator, 'localhost', 'srv', 'a.txt')
	for uri in ['file://remote/srv/a.txt', 'file://localhost.example/a', 'file://localhost'] {
		if path := path_from_uri(uri) {
			assert false, 'unexpected path ${path} for ${uri}'
		}
	}
}

fn test_binary_and_text_resources() ! {
	root := os.real_path(os.join_path(@DIR, 'testdata', 'files'))
	text_path := os.join_path(root, 'text.txt')
	binary_path := os.join_path(root, 'data.bin')
	mut fs := new(Config{ root: root })!

	text := fs.read_resource(file_uri(text_path))!
	assert text.contents[0].text == 'plain text'
	assert text.contents[0].blob == ''
	assert text.contents[0].mime_type == 'text/plain'

	binary := fs.read_resource(file_uri(binary_path))!
	assert binary.contents[0].text == ''
	assert binary.contents[0].blob == 'AAEC/w=='

	tool_binary := text_of(fs.call_tool('read_file', '{"path":"data.bin"}')!)
	assert tool_binary.contains('base64')
	assert tool_binary.contains('AAEC/w==')
}

fn test_max_file_size_refusal() ! {
	root := os.real_path(os.join_path(@DIR, 'testdata', 'files'))
	mut fs := new(Config{ root: root, max_file_size: 4 })!
	fs.call_tool('read_file', '{"path":"text.txt"}') or {
		assert err.msg().contains('max_file_size')
		return
	}
	assert false, 'reading a file over max_file_size should fail'
}

fn test_traversal_and_absolute_escape_rejected() ! {
	base := fixture_root('escape')!
	defer {
		os.rmdir_all(base) or {}
	}
	root := os.join_path(base, 'root')
	os.mkdir(root)!
	os.write_file(os.join_path(base, 'secret.txt'), 'secret')!
	mut fs := new(Config{ root: root })!

	mut bad_paths := ['../secret.txt', 'nested/../../secret.txt', '..\\secret.txt', '/etc/passwd',
		'////etc/passwd', os.join_path(base, 'secret.txt')]
	$if windows {
		bad_paths << 'C:\\Windows\\win.ini'
		bad_paths << 'C:relative.txt'
	}
	for bad in bad_paths {
		fs.os_fs.resolve(bad) or {
			continue
		}
		assert false, 'expected `${bad}` to be rejected'
	}
	fs.call_tool('read_file', '{"path":"../secret.txt"}') or {
		assert err.msg().contains('..')
		return
	}
	assert false, 'the read_file tool should reject `..`'
}

fn test_symlink_escape_rejected() ! {
	base := fixture_root('symlink')!
	defer {
		os.rmdir_all(base) or {}
	}
	root := os.join_path(base, 'root')
	os.mkdir(root)!
	outside := os.join_path(base, 'outside.txt')
	os.write_file(outside, 'outside')!
	link := os.join_path(root, 'link.txt')
	os.symlink(outside, link) or {
		eprintln('skipping symlink escape test: ${err.msg()}')
		return
	}
	mut fs := new(Config{ root: root })!
	mut rejected := false
	fs.os_fs.resolve('link.txt') or {
		rejected = true
	}
	assert rejected, 'symlink escape should be rejected'
	if _ := fs.call_tool('read_file', '{"path":"link.txt"}') {
		assert false, 'reading through an escaping symlink should fail'
	} else {
		assert err.msg().contains('symlink')
	}

	// With follow_symlinks the link target may be read.
	mut permissive := new(Config{ root: root, follow_symlinks: true })!
	allowed := permissive.os_fs.resolve('link.txt')!
	assert os.real_path(allowed) == os.real_path(outside)

	// Escaping entries are not advertised as resources.
	assert file_uri(link) !in fs.resources().map(it.uri)
	inside := os.join_path(root, 'inside.txt')
	os.write_file(inside, 'inside')!
	alias := os.join_path(root, 'alias.txt')
	os.symlink(inside, alias)!
	uris := permissive.resources().map(it.uri)
	assert file_uri(link) !in uris
	assert file_uri(alias) in uris
	read := permissive.read_resource(file_uri(alias))!
	assert read.contents[0].text == 'inside'
}

fn test_read_only_gates_write_tools() ! {
	root := fixture_root('readonly')!
	defer {
		os.rmdir_all(root) or {}
	}
	mut read_only := new(Config{ root: root })!
	ro_names := read_only.tools().map(it.name)
	assert 'read_file' in ro_names
	assert 'list_directory' in ro_names
	assert 'directory_tree' in ro_names
	assert 'search_files' in ro_names
	assert 'get_file_info' in ro_names
	assert 'write_file' !in ro_names
	assert 'edit_file' !in ro_names
	assert 'create_directory' !in ro_names
	assert 'move_file' !in ro_names

	mut writable := new(Config{ root: root, read_only: false })!
	rw_tools := writable.tools()
	rw_names := rw_tools.map(it.name)
	assert 'write_file' in rw_names
	write := rw_tools[rw_names.index('write_file')]
	assert write.annotations.destructive_hint or { false }
	assert 'edit_file' in rw_names
	assert 'create_directory' in rw_names
	assert 'move_file' in rw_names

	mut server := mcp.new_server(name: 'filesystem-test', version: '1.0.0')
	read_only.register(mut server)!
	mut write_server := mcp.new_server(name: 'filesystem-test-write', version: '1.0.0')
	writable.register(mut write_server)!
}

fn test_write_tools_when_enabled() ! {
	root := fixture_root('write')!
	defer {
		os.rmdir_all(root) or {}
	}
	mut fs := new(Config{ root: root, read_only: false })!
	fs.call_tool('write_file', '{"path":"a/b.txt","content":"hello"}')!
	assert os.read_file(os.join_path(root, 'a', 'b.txt'))! == 'hello'
	fs.call_tool('edit_file', '{"path":"a/b.txt","old_text":"hello","new_text":"world"}')!
	assert os.read_file(os.join_path(root, 'a', 'b.txt'))! == 'world'
	fs.call_tool('create_directory', '{"path":"c/d"}')!
	assert os.is_dir(os.join_path(root, 'c', 'd'))
	fs.call_tool('move_file', '{"source":"a/b.txt","destination":"c/d/moved.txt"}')!
	assert !os.exists(os.join_path(root, 'a', 'b.txt'))
	assert os.read_file(os.join_path(root, 'c', 'd', 'moved.txt'))! == 'world'

	mut read_only := new(Config{ root: root })!
	read_only.call_tool('write_file', '{"path":"x.txt","content":"x"}') or {
		assert err.msg().contains('read-only')
		return
	}
	assert false, 'write_file should be refused on a read-only filesystem'
}

fn test_search_files() ! {
	root := fixture_root('search')!
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir(os.join_path(root, 'src'))!
	os.write_file(os.join_path(root, 'src', 'main.v'), 'fn main() {}\n')!
	os.write_file(os.join_path(root, 'notes.md'), 'hello v mcp\n')!
	mut fs := new(Config{ root: root })!
	by_name := text_of(fs.call_tool('search_files', '{"pattern":"*.v"}')!)
	assert by_name == 'src/main.v'
	by_content := text_of(fs.call_tool('search_files', '{"pattern":"mcp","match_content":true}')!)
	assert by_content == 'notes.md:1: hello v mcp'
	no_matches := text_of(fs.call_tool('search_files', '{"pattern":"*.zzz"}')!)
	assert no_matches == 'no matches'
}

fn test_is_inside_rejects_prefix_siblings() {
	root := @DIR
	assert is_inside(root, root)
	assert is_inside(root, os.join_path(root, 'child'))
	assert !is_inside(root, root + '_sibling')
	$if windows {
		assert is_inside(root, os.join_path(root, 'Child').to_upper())
	}
}

fn test_resources_and_template() ! {
	root := os.real_path(os.join_path(@DIR, 'testdata', 'resources'))
	mut fs := new(Config{ root: root })!
	resources := fs.resources()
	// root, a.txt, sub, sub/b.json
	assert resources.len == 4
	uris := resources.map(it.uri)
	assert file_uri(root) in uris
	assert file_uri(os.join_path(root, 'a.txt')) in uris
	assert file_uri(os.join_path(root, 'sub')) in uris
	assert file_uri(os.join_path(root, 'sub', 'b.json')) in uris
	for resource in resources {
		if resource.uri == file_uri(os.join_path(root, 'a.txt')) {
			assert resource.mime_type == 'text/plain'
		} else if resource.uri == file_uri(os.join_path(root, 'sub', 'b.json')) {
			assert resource.mime_type == 'application/json'
		} else if resource.uri == file_uri(os.join_path(root, 'sub')) {
			assert resource.mime_type == directory_mime_type
		}
	}
	templates := fs.resource_templates()
	assert templates.len == 1
	assert templates[0].uri_template == 'file://{+path}'

	listing := fs.read_resource(file_uri(os.join_path(root, 'sub')))!
	assert listing.contents[0].mime_type == directory_mime_type
	assert listing.contents[0].text.contains('b.json')
}

// post_mcp sends one JSON-RPC message to a server through its HTTP entry
// point, which is the public way to drive registered handlers.
fn post_mcp(mut server mcp.Server, header http.Header, body string) http.Response {
	return server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		header: header
		data:   body
	})
}

fn test_registered_handlers_serve_tools_resources_and_templates() ! {
	root := fixture_root('register')!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'hello.txt'), 'hello')!
	mut server := mcp.new_server(name: 'filesystem-register', version: '1.0.0')
	mut fs := new(Config{ root: root })!
	fs.register(mut server)!

	init_response := post_mcp(mut server, http.new_header(),
		'{"jsonrpc":"2.0","id":1,"method":"initialize","params":' +
			'{"protocolVersion":"${mcp.protocol_version}","capabilities":{},' +
			'"clientInfo":{"name":"c","version":"0"}}}')
	assert init_response.status_code == 200
	session_id := init_response.header.get_custom('MCP-Session-Id') or { '' }
	assert session_id != ''
	mut header := http.new_header()
	header.set_custom('MCP-Session-Id', session_id)!
	notified := post_mcp(mut server, header,
		'{"jsonrpc":"2.0","method":"notifications/initialized"}')
	assert notified.status_code == 202

	// The registered tool closure reads through the provider.
	tool := post_mcp(mut server, header,
		'{"jsonrpc":"2.0","id":2,"method":"tools/call",' +
			'"params":{"name":"read_file","arguments":{"path":"hello.txt"}}}')
	assert tool.status_code == 200
	assert tool.body.contains('hello')

	// The registered resource closure serves an enumerated resource.
	enumerated := post_mcp(mut server, header,
		'{"jsonrpc":"2.0","id":3,"method":"resources/read",' +
			'"params":{"uri":"${file_uri(os.join_path(root, 'hello.txt'))}"}}')
	assert enumerated.status_code == 200
	assert enumerated.body.contains('hello')

	// A file created after registration is served by the template closure.
	late_path := os.join_path(root, 'late.txt')
	os.write_file(late_path, 'late')!
	template := post_mcp(mut server, header,
		'{"jsonrpc":"2.0","id":4,"method":"resources/read",' +
			'"params":{"uri":"${file_uri(late_path)}"}}')
	assert template.status_code == 200
	assert template.body.contains('late')
}

fn test_new_os_fs_validates_its_root_and_file_stat() ! {
	base := fixture_root('osfs')!
	defer {
		os.rmdir_all(base) or {}
	}
	root := os.join_path(base, 'root')
	os.mkdir(root)!
	fs := new_os_fs(root, false)!
	assert fs.root == os.real_path(root)
	if _ := new_os_fs('', false) {
		assert false, 'an empty root must be rejected'
	} else {
		assert err.msg().contains('root is required')
	}
	if _ := new_os_fs(os.join_path(base, 'missing'), false) {
		assert false, 'a missing root must be rejected'
	} else {
		assert err.msg().contains('does not exist')
	}
	plain := os.join_path(base, 'plain.txt')
	os.write_file(plain, 'x')!
	if _ := new_os_fs(plain, false) {
		assert false, 'a file root must be rejected'
	} else {
		assert err.msg().contains('not a directory')
	}

	path := os.join_path(root, 'a.txt')
	os.write_file(path, 'abc')!
	mut file := OsFile{
		file: os.open(path)!
		path: path
	}
	info := file.stat()!
	assert info.name() == 'a.txt'
	assert info.size() == 3
	assert !info.is_dir()
	file.close()
}

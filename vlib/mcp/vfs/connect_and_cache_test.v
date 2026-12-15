module vfs

import crypto.sha256
import encoding.base64
import io
import io.fs
import json2 as json
import mcp
import net.http
import os

fn new_test_cache(max_entries int, max_bytes int, ttl_ms i64) Cache {
	mut cache := new_cache(CacheConfig{
		max_entries: max_entries
		max_bytes:   max_bytes
		ttl_ms:      ttl_ms
	}) or { panic(err.msg()) }
	cache.now_override = 1000
	return cache
}

fn must_get(mut cache Cache, uri string) CacheEntry {
	return cache.get(uri) or { panic('missing ${uri}') }
}

fn assert_missing(mut cache Cache, uri string) {
	if entry := cache.get(uri) {
		assert false, 'expected ${uri} to be missing, got ${entry.data.len} bytes'
	}
}

fn test_put_and_get() {
	mut cache := new_test_cache(4, 1024, 100)
	assert cache.put('a', 'alpha'.bytes())
	entry := must_get(mut cache, 'a')
	assert entry.data.bytestr() == 'alpha'
	assert entry.stored_at == 1000
}

fn test_expiry() {
	mut cache := new_test_cache(4, 1024, 100)
	assert cache.put('a', 'alpha'.bytes())
	cache.now_override = 1099
	must_get(mut cache, 'a')
	cache.now_override = 1100
	assert_missing(mut cache, 'a')
	stats := cache.stats()
	assert stats.expired == 1
	assert stats.entries == 0
}

fn test_per_entry_ttl_takes_precedence() {
	mut cache := new_test_cache(4, 1024, 1000)
	// Zero expires immediately even though the default is a full second.
	assert cache.put_entry(CacheEntry{
		uri:    'zero'
		data:   'x'.bytes()
		ttl_ms: 0
	})
	assert_missing(mut cache, 'zero')
	// A shorter per-entry TTL wins.
	assert cache.put_entry(CacheEntry{
		uri:    'short'
		data:   'x'.bytes()
		ttl_ms: 10
	})
	cache.now_override = 1009
	must_get(mut cache, 'short')
	cache.now_override = 1010
	assert_missing(mut cache, 'short')
	// A longer per-entry TTL loses to the shorter cache default.
	assert cache.put_entry(CacheEntry{
		uri:    'long'
		data:   'x'.bytes()
		ttl_ms: 5000
	})
	// Stored at 1010, so the 1000 ms default expires it at 2010.
	cache.now_override = 2009
	must_get(mut cache, 'long')
	cache.now_override = 2010
	assert_missing(mut cache, 'long')
}

fn test_lru_eviction_by_bytes() {
	mut cache := new_test_cache(10, 10, 1000)
	assert cache.put('a', 'aaaa'.bytes())
	assert cache.put('b', 'bbbb'.bytes())
	must_get(mut cache, 'a')
	// b is now the least recently used entry and the only one that can go.
	assert cache.put('c', 'cccc'.bytes())
	assert cache.stats().entries == 2
	assert_missing(mut cache, 'b')
	must_get(mut cache, 'a')
	must_get(mut cache, 'c')
}

fn test_entry_capacity() {
	mut cache := new_test_cache(2, 1024, 1000)
	assert cache.put('a', [u8(1)])
	assert cache.put('b', [u8(2)])
	assert cache.put('c', [u8(3)])
	assert cache.stats().entries == 2
	assert_missing(mut cache, 'a')
	must_get(mut cache, 'b')
	must_get(mut cache, 'c')
}

fn test_oversized_entry_is_not_cached() {
	mut cache := new_test_cache(4, 4, 1000)
	assert !cache.put('big', '12345'.bytes())
	stats := cache.stats()
	assert stats.entries == 0
	assert stats.evictions == 0
}

fn test_invalidate() {
	mut cache := new_test_cache(4, 1024, 1000)
	assert cache.put('a', 'x'.bytes())
	cache.invalidate('a')
	assert_missing(mut cache, 'a')
	cache.invalidate('missing')
	assert cache.stats().entries == 0
}

fn test_clear_keeps_counters() {
	mut cache := new_test_cache(4, 1024, 1000)
	assert cache.put('a', 'x'.bytes())
	entry := must_get(mut cache, 'a')
	assert entry.uri == 'a'
	cache.clear()
	stats := cache.stats()
	assert stats.entries == 0
	assert stats.bytes == 0
	assert stats.hits == 1
}

fn test_stats() {
	mut cache := new_test_cache(1, 100, 1000)
	assert cache.put('a', 'aaa'.bytes())
	assert cache.put('b', 'bb'.bytes())
	entry := must_get(mut cache, 'b')
	assert entry.data.bytestr() == 'bb'
	assert_missing(mut cache, 'a')
	stats := cache.stats()
	assert stats.entries == 1
	assert stats.bytes == 2
	assert stats.evictions == 1
	assert stats.hits == 1
	assert stats.misses == 1
}

fn test_put_replaces_existing_entry() {
	mut cache := new_test_cache(4, 1024, 1000)
	assert cache.put('a', 'old'.bytes())
	cache.now_override = 1001
	assert cache.put('a', 'new'.bytes())
	entry := must_get(mut cache, 'a')
	assert entry.data.bytestr() == 'new'
	assert entry.stored_at == 1001
	assert cache.stats().entries == 1
	assert cache.stats().bytes == 3
}

fn test_entry_metadata_roundtrip() {
	mut cache := new_test_cache(4, 1024, 1000)
	assert cache.put_entry(CacheEntry{
		uri:       'res://a'
		data:      'body'.bytes()
		mime_type: 'text/plain'
		digest:    'sha256:abc'
	})
	entry := must_get(mut cache, 'res://a')
	assert entry.mime_type == 'text/plain'
	assert entry.digest == 'sha256:abc'
	assert entry.data.bytestr() == 'body'
}

fn test_invalid_config() {
	new_cache(CacheConfig{}) or {
		assert err.msg().contains('max_entries')
		return
	}
	assert false, 'an empty config should be rejected'
}

const fixture_skill_md = '---\nname: demo\ndescription: A demo skill\n---\n# Demo\n'
const fixture_skill_bad = 'these bytes do not match the advertised digest\n'
const fixture_alpha = 'alpha contents'
const fixture_guide = 'nested guide'
const filler_resources = 60

// FixtureCounters records server-side reads and calls so a test can prove a
// cache hit did not reach the server.
struct FixtureCounters {
mut:
	reads map[string]int
	calls map[string]int
}

// read counts one resources/read.
fn (mut c FixtureCounters) read(uri string) {
	c.reads[uri] = (c.reads[uri] or { 0 }) + 1
}

// call counts one tools/call.
fn (mut c FixtureCounters) call(name string) {
	c.calls[name] = (c.calls[name] or { 0 }) + 1
}

// read_count returns how often a URI was read.
fn (c &FixtureCounters) read_count(uri string) int {
	return c.reads[uri] or { 0 }
}

// EchoArguments is the input of the echo tool.
struct EchoArguments {
	text string
}

// MemoryTransport is one half of an in-memory transport pair. `send` feeds the
// message to the fixture server's HTTP handler and queues the reply, so the
// client sees the real server behavior without a process or a socket.
struct MemoryTransport {
mut:
	server   &mcp.Server
	incoming []string
	sent     []string
}

// send dispatches one JSON-RPC message and queues the response body.
fn (mut t MemoryTransport) send(message string) ! {
	t.sent << message
	request := memory_http_request(message)
	response := t.server.handle_http_request(request)
	if response.body != '' {
		t.incoming << response.body
	}
}

// receive pops the next queued response.
fn (mut t MemoryTransport) receive() !string {
	if t.incoming.len == 0 {
		return error('memory transport has no queued response')
	}
	message := t.incoming[0]
	t.incoming.delete(0)
	return message
}

// close is a no-op: the server lives in the test.
fn (mut t MemoryTransport) close() {}

// memory_target extracts the Mcp-Name value a 2026-07-28 request must declare.
struct MemoryTarget {
	name string
	uri  string
}

// memory_target returns the tool, resource or prompt a method addresses.
fn memory_target(method string, params string) string {
	match method {
		'tools/call', 'prompts/get' {
			target := json.decode_standard[MemoryTarget](params) or { return '' }
			return target.name
		}
		'resources/read' {
			target := json.decode_standard[MemoryTarget](params) or { return '' }
			return target.uri
		}
		else {
			return ''
		}
	}
}

// memory_http_request wraps one stateless JSON-RPC message as the HTTP request
// the server's stateless path expects, including the mirrored headers.
fn memory_http_request(message string) http.Request {
	mut header := http.new_header()
	header.set(.accept, 'application/json')
	header.set(.content_type, 'application/json')
	header.set_custom('MCP-Protocol-Version', mcp.protocol_version_2026_07_28) or {}
	request := mcp.decode_request(message) or {
		return http.Request{
			method: .post
			url:    '/mcp'
			header: header
			data:   message
		}
	}
	header.set_custom('Mcp-Method', request.method) or {}
	target := memory_target(request.method, request.params)
	if target != '' {
		header.set_custom('Mcp-Name', target) or {}
	}
	return http.Request{
		method: .post
		url:    '/mcp'
		header: header
		data:   message
	}
}

// fixture_spec is the single server of the fixture mount.
fn fixture_spec() ServerSpec {
	return ServerSpec{
		name: 'fixture'
	}
}

// fixture_client_config speaks 2026-07-28 statelessly, the revision the HTTP
// connection layer prefers.
fn fixture_client_config() mcp.ClientConfig {
	return mcp.ClientConfig{
		stateless_2026:   true
		protocol_version: mcp.protocol_version_2026_07_28
		client_info:      mcp.Implementation{
			name:    'vfs-test'
			version: '0.0.1'
		}
	}
}

// echo_text decodes the echo tool's text argument.
fn echo_text(arguments string) string {
	decoded := json.decode_standard[EchoArguments](arguments) or { return '' }
	return decoded.text
}

// read_text wraps text in a one-block resource result.
fn read_text(uri string, mime_type string, text string) mcp.ReadResourceResult {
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

// register_fixture fills a server with two tools, two named resources at
// nested paths, filler resources that force pagination, and one skill with two
// files, one of which advertises a wrong digest.
fn register_fixture(server &mcp.Server, counters &FixtureCounters) ! {
	server.add_tool(mcp.Tool{
		name:         'echo'
		description:  'Echo the text argument'
		input_schema: '{"type":"object","properties":{"text":{"type":"string"}}}'
	}, fn [counters] (_ mcp.Context, arguments string) !mcp.ToolResult {
		counters.call('echo')
		text := echo_text(arguments)
		if text == 'fail' {
			return mcp.ToolResult{
				content:  '[${mcp.text_content('boom')}]'
				is_error: true
			}
		}
		return mcp.tool_text_result(text)
	})!
	server.add_tool(mcp.Tool{
		name:        'structured'
		description: 'Return structured content'
	}, fn [counters] (_ mcp.Context, _ string) !mcp.ToolResult {
		counters.call('structured')
		return mcp.ToolResult{
			content:            '[${mcp.text_content('ignored')}]'
			structured_content: '{"answer":42}'
		}
	})!
	server.add_resource(mcp.Resource{
		uri:         'notes://alpha'
		name:        'alpha notes'
		description: 'The first note'
		mime_type:   'text/plain'
		size:        fixture_alpha.len
	}, fn [counters] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		counters.read(uri)
		return read_text(uri, 'text/plain', fixture_alpha)
	})!
	server.add_resource(mcp.Resource{
		uri:         'notes://team/docs/guide'
		name:        'team guide'
		description: 'A nested note'
		mime_type:   'text/markdown'
		size:        fixture_guide.len
	}, fn [counters] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		counters.read(uri)
		return read_text(uri, 'text/markdown', fixture_guide)
	})!
	server.add_resource(mcp.Resource{
		uri:       'multi://blocks'
		name:      'blocks'
		mime_type: 'application/json'
	}, fn [counters] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		counters.read(uri)
		return mcp.ReadResourceResult{
			contents: [
				mcp.ResourceContents{
					uri:       uri
					mime_type: 'text/plain'
					text:      'first block'
				},
				mcp.ResourceContents{
					uri:       uri
					mime_type: 'text/plain'
					text:      'second block'
				},
			]
		}
	})!
	server.add_resource(mcp.Resource{
		uri:       'blob://data'
		name:      'binary'
		mime_type: 'application/octet-stream'
	}, fn [counters] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		counters.read(uri)
		return mcp.ReadResourceResult{
			contents: [
				mcp.ResourceContents{
					uri:       uri
					mime_type: 'application/octet-stream'
					blob:      base64.encode_str('binary\x00data')
				},
			]
		}
	})!
	for i in 0 .. filler_resources {
		uri := 'page://item/${i}'
		text := 'item ${i}'
		server.add_resource(mcp.Resource{
			uri:       uri
			name:      'item ${i}'
			mime_type: 'text/plain'
			size:      text.len
		}, fn [counters, uri, text] (_ mcp.Context, _ string) !mcp.ReadResourceResult {
			counters.read(uri)
			return read_text(uri, 'text/plain', text)
		})!
	}
	server.add_skill(mcp.Skill{
		uri:         'skill://demo/SKILL.md'
		frontmatter: '{"name":"demo","description":"A demo skill"}'
		resources:   json.encode([
			mcp.SkillResource{
				uri:    'skill://demo/SKILL.md'
				digest: 'sha256:${sha256.hexhash(fixture_skill_md)}'
				size:   fixture_skill_md.len
			},
			mcp.SkillResource{
				uri:    'skill://demo/references/bad.txt'
				digest: 'sha256:${'0'.repeat(64)}'
				size:   fixture_skill_bad.len
			},
		])
	}, fn [counters] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		counters.read(uri)
		text := match uri {
			'skill://demo/SKILL.md' { fixture_skill_md }
			'skill://demo/references/bad.txt' { fixture_skill_bad }
			else { return error('unknown skill file ${uri}') }
		}
		return read_text(uri, 'text/markdown', text)
	})!
}

// mount_fixture connects the in-memory client and mounts the fixture server.
// The caller keeps `server` alive for as long as the Vfs is used.
fn mount_fixture(server &mcp.Server, config Config) !&Vfs {
	mut transport := &MemoryTransport{
		server: server
	}
	slot := &ClientSlot{
		client: mcp.new_client(transport, fixture_client_config())
	}
	return mount_clients([fixture_spec()], [&slot.client], config)
}

// new_fixture_server creates and fills the fixture server.
fn new_fixture_server(counters &FixtureCounters) !mcp.Server {
	mut server := mcp.new_server(
		name:          'fixture'
		version:       '1.0.0'
		enable_skills: true
	)
	register_fixture(&server, counters)!
	return server
}

fn test_namespace_paths_and_pagination() {
	counters := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server := new_fixture_server(counters)!
	mounted := mount_fixture(&server, Config{})!
	defer {
		mounted.close()
	}

	root := mounted.read_dir('')!
	names := root.map(it.name())
	assert 'tools' in names
	assert 'resources' in names
	assert 'skills' in names
	assert 'search' in names

	_ := mounted.stat('tools/echo')!
	_ := mounted.stat('resources/notes/alpha')!
	_ := mounted.stat('resources/notes/team/docs/guide')!
	_ := mounted.stat('skills/demo/SKILL.md')!
	// The skill file is reachable from both namespaces.
	_ := mounted.stat('resources/skill/demo/SKILL.md')!
	// The last filler resource is only on the second resources/list page.
	_ := mounted.stat('resources/page/item/${filler_resources - 1}')!
	filler := mounted.read_dir('resources/page/item')!
	assert filler.len == filler_resources
}

fn test_resource_read_and_cache() {
	counters := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server := new_fixture_server(counters)!
	mounted := mount_fixture(&server, Config{})!
	defer {
		mounted.close()
	}

	// stat uses the advertised metadata and never reads the server.
	info := mounted.stat('resources/notes/alpha')!
	assert info.size() == u64(fixture_alpha.len)
	assert counters.read_count('notes://alpha') == 0

	first := mounted.read_file('resources/notes/alpha')!
	assert first.bytestr() == fixture_alpha
	second := mounted.read_file('resources/notes/alpha')!
	assert second.bytestr() == fixture_alpha
	assert counters.read_count('notes://alpha') == 1

	// A tool call clears the server's cache, so the next read goes out again.
	out := mounted.invoke('tools/echo', {
		'text': json.Any('hello')
	})!
	assert out.status == ToolStatus.text
	assert out.bytes.bytestr() == '"hello"'
	third := mounted.read_file('resources/notes/alpha')!
	assert third.bytestr() == fixture_alpha
	assert counters.read_count('notes://alpha') == 2

	guide := mounted.read_file('resources/notes/team/docs/guide')!
	assert guide.bytestr() == fixture_guide
}

fn test_multipart_and_blob_resource_reads() {
	counters := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server := new_fixture_server(counters)!
	mounted := mount_fixture(&server, Config{})!
	defer {
		mounted.close()
	}

	// A multipart reply stays the raw JSON array of content blocks.
	multipart := mounted.read_file('resources/multi/blocks')!
	blocks := json.decode_standard[[]json.Any](multipart.bytestr())!
	assert blocks.len == 2
	assert multipart.bytestr().contains('first block')
	assert multipart.bytestr().contains('second block')

	// A single blob block is base64-decoded to its bytes.
	blob := mounted.read_file('resources/blob/data')!
	assert blob.bytestr() == 'binary\x00data'
}

fn test_skill_digest_mismatch() {
	counters := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server := new_fixture_server(counters)!
	mounted := mount_fixture(&server, Config{})!
	defer {
		mounted.close()
	}

	good := mounted.read_file('skills/demo/SKILL.md')!
	assert good.bytestr() == fixture_skill_md
	mut mismatch := ''
	if _ := mounted.read_file('skills/demo/references/bad.txt') {
		assert false, 'corrupt skill file must not read'
	} else {
		mismatch = err.msg()
	}
	assert mismatch.contains('digest mismatch')
}

fn test_tool_result_selection() {
	counters := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server := new_fixture_server(counters)!
	mounted := mount_fixture(&server, Config{})!
	defer {
		mounted.close()
	}

	text := mounted.invoke('tools/echo', {
		'text': json.Any('hello')
	})!
	assert text.status == ToolStatus.text
	assert text.bytes.bytestr() == '"hello"'

	structured := mounted.invoke('tools/structured', map[string]json.Any{})!
	assert structured.status == ToolStatus.json
	assert structured.bytes.bytestr() == '{"answer":42}'

	failed := mounted.invoke('tools/echo', {
		'text': json.Any('fail')
	})!
	assert failed.status == ToolStatus.error
	assert failed.bytes.bytestr().contains('"isError":true')
}

fn test_io_fs_interfaces() {
	counters := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server := new_fixture_server(counters)!
	mounted := mount_fixture(&server, Config{})!
	defer {
		mounted.close()
	}

	info := fs.stat(mounted, 'resources/notes/alpha')!
	assert !info.is_dir()
	assert info.size() == u64(fixture_alpha.len)
	data := fs.read_file(mounted, 'resources/notes/alpha')!
	assert data.bytestr() == fixture_alpha
	entries := fs.read_dir(mounted, 'resources')!
	assert entries.any(it.name() == 'notes')
	assert entries.any(it.name() == 'page')

	mut file := mounted.open('tools/echo')!
	mut reader := file as io.Reader
	mut buffer := []u8{len: 1024}
	read := reader.read(mut buffer)!
	assert read > 0
	assert buffer[..read].bytestr().contains('Echo the text argument')
	file.close()
}

fn test_search_hits() {
	counters := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server := new_fixture_server(counters)!
	mounted := mount_fixture(&server, Config{})!
	defer {
		mounted.close()
	}

	skill_hits := mounted.search('demo', SearchFilter{
		skills: true
	})
	assert skill_hits.any(it.path == 'skills/demo/SKILL.md')
	resource_hits := mounted.search('alpha', SearchFilter{
		resources: true
	})
	assert resource_hits.any(it.path == 'resources/notes/alpha')
	tool_hits := mounted.search('echo', SearchFilter{
		tools: true
	})
	assert tool_hits.any(it.path == 'tools/echo')
}

fn test_handle_table_limits() {
	mut table := &HandleTable{
		open:   map[string]int{}
		limits: HandleLimits{
			handles: 1
			bytes:   4
		}
	}
	first := table.reserve(3)!
	mut handle_error := ''
	if _ := table.reserve(1) {
		assert false, 'second handle must not be admitted'
	} else {
		handle_error = err.msg()
	}
	assert handle_error.contains('open handle limit')
	table.release(first)
	second := table.reserve(3)!
	table.release(second)
	mut byte_error := ''
	if _ := table.reserve(5) {
		assert false, 'oversized snapshot must not be admitted'
	} else {
		byte_error = err.msg()
	}
	assert byte_error.contains('snapshot byte limit')
}

fn test_multi_server_routing() {
	counters_a := &FixtureCounters{
		reads: map[string]int{}
	}
	counters_b := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server_a := new_fixture_server(counters_a)!
	mut server_b := new_fixture_server(counters_b)!
	mut transport_a := &MemoryTransport{
		server: &server_a
	}
	mut transport_b := &MemoryTransport{
		server: &server_b
	}
	mut client_a := mcp.new_client(transport_a, fixture_client_config())
	mut client_b := mcp.new_client(transport_b, fixture_client_config())
	mounted := mount_clients([ServerSpec{
		name: 'a'
	}, ServerSpec{
		name: 'b'
	}], [&client_a, &client_b], Config{})!
	defer {
		mounted.close()
	}

	// The merged colliding name carries the server prefix and routes to a.
	_ := mounted.read_file('resources/notes/a:alpha')!
	assert counters_a.read_count('notes://alpha') == 1
	assert counters_b.read_count('notes://alpha') == 0

	// Each per-server view routes to its own backend; a's view is a cache hit.
	_ := mounted.read_file('b/resources/notes/alpha')!
	assert counters_a.read_count('notes://alpha') == 1
	assert counters_b.read_count('notes://alpha') == 1
	_ := mounted.read_file('a/resources/notes/alpha')!
	assert counters_a.read_count('notes://alpha') == 1

	// Tool routing follows the same inode map, and the call clears a's cache.
	_ := mounted.invoke('tools/a:echo', {
		'text': json.Any('hi')
	})!
	assert counters_a.calls['echo'] == 1
	assert counters_b.calls['echo'] == 0
	_ := mounted.read_file('resources/notes/a:alpha')!
	assert counters_a.read_count('notes://alpha') == 2
	assert counters_b.read_count('notes://alpha') == 1
}

fn test_child_env_hides_the_bearer_token() {
	os.setenv('VFS_TEST_TOKEN', 'secret', true)
	os.setenv('VFS_TEST_EXTRA', 'old', true)
	defer {
		os.unsetenv('VFS_TEST_TOKEN')
		os.unsetenv('VFS_TEST_EXTRA')
	}
	spec := ServerSpec{
		env:              {
			'VFS_TEST_EXTRA': 'new'
		}
		bearer_token_env: 'VFS_TEST_TOKEN'
	}
	saved := apply_child_env(spec)
	assert os.getenv('VFS_TEST_TOKEN') == ''
	assert os.getenv('VFS_TEST_EXTRA') == 'new'
	restore_child_env(saved)
	assert os.getenv('VFS_TEST_TOKEN') == 'secret'
	assert os.getenv('VFS_TEST_EXTRA') == 'old'
}

fn test_connect_spec_rejects_bad_specs() {
	mut uri_error := ''
	if _ := connect_spec(ServerSpec{
		uri: 'ftp://example.com/mcp'
	}) {
		assert false, 'unsupported uri must fail'
	} else {
		uri_error = err.msg()
	}
	assert uri_error.contains('http(s) uri or a stdio command')

	mut stdio_error := ''
	if _ := connect_spec(ServerSpec{
		uri: 'stdio://'
	}) {
		assert false, 'stdio without a command must fail'
	} else {
		stdio_error = err.msg()
	}
	assert stdio_error.contains('stdio needs a command')

	mut mixed_error := ''
	if _ := connect_spec(ServerSpec{
		uri:     'http://example.com/mcp'
		command: ['server']
	}) {
		assert false, 'a command is only valid for stdio'
	} else {
		mixed_error = err.msg()
	}
	assert mixed_error.contains('only valid for a stdio server')
}

fn test_connect_requires_a_server() {
	mut empty_error := ''
	if mounted, clients := connect([]ServerSpec{}, Config{}) {
		_ = mounted
		_ = clients
		assert false, 'connect without servers must fail'
	} else {
		empty_error = err.msg()
	}
	assert empty_error.contains('at least one server')
}

fn test_multi_server_parent_resource_routing() {
	counters_a := &FixtureCounters{
		reads: map[string]int{}
	}
	counters_b := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server_a := new_fixture_server(counters_a)!
	mut server_b := new_fixture_server(counters_b)!
	server_a.add_resource(mcp.Resource{
		uri:       'notes://team/docs'
		name:      'parent a'
		mime_type: 'text/plain'
	}, fn [counters_a] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		counters_a.read(uri)
		return read_text(uri, 'text/plain', 'parent from a')
	})!
	server_b.add_resource(mcp.Resource{
		uri:       'notes://team/docs'
		name:      'parent b'
		mime_type: 'text/plain'
	}, fn [counters_b] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		counters_b.read(uri)
		return read_text(uri, 'text/plain', 'parent from b')
	})!
	mut transport_a := &MemoryTransport{
		server: &server_a
	}
	mut transport_b := &MemoryTransport{
		server: &server_b
	}
	mut client_a := mcp.new_client(transport_a, fixture_client_config())
	mut client_b := mcp.new_client(transport_b, fixture_client_config())
	mounted := mount_clients([ServerSpec{
		name: 'a'
	}, ServerSpec{
		name: 'b'
	}], [&client_a, &client_b], Config{})!
	defer {
		mounted.close()
	}

	// The existing guide child moves each parent resource below ~value.
	parent_b := mounted.read_file('b/resources/notes/team/docs/~value')!
	assert parent_b.bytestr() == 'parent from b'
	assert counters_a.read_count('notes://team/docs') == 0
	assert counters_b.read_count('notes://team/docs') == 1

	// The merged alias shares the same owner and cache entry.
	merged_b := mounted.read_file('resources/notes/team/docs/b:~value')!
	assert merged_b.bytestr() == 'parent from b'
	assert counters_b.read_count('notes://team/docs') == 1
	parent_a := mounted.read_file('resources/notes/team/docs/a:~value')!
	assert parent_a.bytestr() == 'parent from a'
	assert counters_a.read_count('notes://team/docs') == 1
}

fn test_open_reports_the_fetched_size() {
	counters := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server := new_fixture_server(counters)!
	mounted := mount_fixture(&server, Config{})!
	defer {
		mounted.close()
	}
	// multi://blocks advertises no size.
	assert mounted.stat('resources/multi/blocks')!.size() == 0
	mut file := mounted.open('resources/multi/blocks')!
	info := file.stat()!
	file.close()
	assert info.size() > 0, 'an open handle must report the snapshot it serves'
	// The observed size stays on the tree after the handle closes.
	assert mounted.stat('resources/multi/blocks')!.size() == info.size()
}

fn test_read_does_not_retain_resource_bytes_in_the_tree() {
	counters := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server := new_fixture_server(counters)!
	mounted := mount_fixture(&server, Config{})!
	defer {
		mounted.close()
	}
	_ := mounted.read_file('resources/notes/alpha')!
	attr := mounted.resolve('resources/notes/alpha')!
	node := mounted.tree.nodes[int(attr.ino) - 1]
	assert node.entry.content.len == 0, 'the tree must not keep a second copy of the bytes'
	assert node.entry.size == i64(fixture_alpha.len)
}

fn test_child_env_overlapping_keys_restore() {
	key := 'VFS_TEST_OVERLAP_${os.getpid()}'
	os.setenv(key, 'original', true)
	defer {
		os.unsetenv(key)
	}
	saved := apply_child_env(ServerSpec{
		env:              {
			key: 'child'
		}
		bearer_token_env: key
	})
	assert os.getenv(key) == '', 'the bearer variable must be hidden from the child'
	assert saved[key] == 'original', 'the original value must be saved once'
	restore_child_env(saved)
	assert os.getenv(key) == 'original'
}

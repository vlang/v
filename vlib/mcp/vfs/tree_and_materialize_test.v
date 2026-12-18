module vfs

import crypto.sha256
import json2 as json
import mcp
import net.http
import os
import encoding.base64
import io
import io.fs

const materialized_resource = 'hello materialized'

// MaterializeCounters records server-side reads.
struct MaterializeCounters {
mut:
	reads map[string]int
}

// read counts one resources/read.
fn (mut c MaterializeCounters) read(uri string) {
	c.reads[uri] = (c.reads[uri] or { 0 }) + 1
}

// read_count returns how often a URI was read.
fn (c &MaterializeCounters) read_count(uri string) int {
	return c.reads[uri] or { 0 }
}

// MaterializeTransport is the in-memory client transport of the materialize
// fixture. It feeds each message to the real server and queues the reply.
struct MaterializeTransport {
mut:
	server   &mcp.Server
	incoming []string
}

// send dispatches one JSON-RPC message and queues the response body.
fn (mut t MaterializeTransport) send(message string) ! {
	request := materialize_http_request(message)
	response := t.server.handle_http_request(request)
	if response.body != '' {
		t.incoming << response.body
	}
}

// receive pops the next queued response.
fn (mut t MaterializeTransport) receive() !string {
	if t.incoming.len == 0 {
		return error('materialize transport has no queued response')
	}
	message := t.incoming[0]
	t.incoming.delete(0)
	return message
}

// close is a no-op: the server lives in the test.
fn (mut t MaterializeTransport) close() {}

// MaterializeTarget extracts the Mcp-Name of a stateless request.
struct MaterializeTarget {
	name string
	uri  string
}

// materialize_target returns the tool, resource or prompt a method addresses.
fn materialize_target(method string, params string) string {
	match method {
		'tools/call', 'prompts/get' {
			target := json.decode_standard[MaterializeTarget](params) or { return '' }
			return target.name
		}
		'resources/read' {
			target := json.decode_standard[MaterializeTarget](params) or { return '' }
			return target.uri
		}
		else {
			return ''
		}
	}
}

// materialize_http_request wraps a stateless JSON-RPC message as the HTTP
// request the server's 2026-07-28 path expects.
fn materialize_http_request(message string) http.Request {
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
	target := materialize_target(request.method, request.params)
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

// read_text wraps text in a one-block resource result.
fn read_plain_text(uri string, text string) mcp.ReadResourceResult {
	return mcp.ReadResourceResult{
		contents: [
			mcp.ResourceContents{
				uri:       uri
				mime_type: 'text/plain'
				text:      text
			},
		]
	}
}

// mount_materialize_fixture registers a tool, a resource with a colon in its
// URI, a device-named resource, and a skill with two files, then mounts it.
// The caller keeps `server` alive while the Vfs is used.
fn mount_materialize_fixture(server &mcp.Server, counters &MaterializeCounters) !&Vfs {
	server.add_tool(mcp.Tool{
		name:         'echo'
		description:  'Echo text'
		input_schema: '{"type":"object","properties":{"text":{"type":"string"}}}'
	}, fn (_ mcp.Context, _ string) !mcp.ToolResult {
		return mcp.tool_text_result('ok')
	})!
	server.add_resource(mcp.Resource{
		uri:         'notes://team/a:b/c'
		name:        'colon note'
		description: 'A note whose URI has a colon'
		mime_type:   'text/plain'
		size:        materialized_resource.len
	}, fn [counters] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		counters.read(uri)
		return read_plain_text(uri, materialized_resource)
	})!
	server.add_resource(mcp.Resource{
		uri:       'con://device/file'
		name:      'device named'
		mime_type: 'text/plain'
	}, fn [counters] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		counters.read(uri)
		return read_plain_text(uri, 'device')
	})!
	server.add_skill(mcp.Skill{
		uri:         'skill://demo/SKILL.md'
		frontmatter: '{"name":"demo","description":"A demo skill"}'
		resources:   json.encode([
			mcp.SkillResource{
				uri:    'skill://demo/SKILL.md'
				digest: 'sha256:${sha256.hexhash('skill content')}'
				size:   'skill content'.len
			},
			mcp.SkillResource{
				uri:    'skill://demo/references/guide.txt'
				digest: 'sha256:${sha256.hexhash('guide content')}'
				size:   'guide content'.len
			},
		])
	}, fn [counters] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		counters.read(uri)
		text := if uri.ends_with('guide.txt') { 'guide content' } else { 'skill content' }
		return read_plain_text(uri, text)
	})!
	mut transport := &MaterializeTransport{
		server: server
	}
	slot := &ClientSlot{
		client: mcp.new_client(transport, mcp.ClientConfig{
			stateless_2026:   true
			protocol_version: mcp.protocol_version_2026_07_28
			client_info:      mcp.Implementation{
				name:    'materialize-test'
				version: '0.0.1'
			}
		})
	}
	return mount_clients([ServerSpec{
		name: 'fixture'
	}], [&slot.client], Config{})
}

// materialize_dir is a fresh directory under the test temp dir.
fn materialize_dir() string {
	return os.join_path(os.vtmp_dir(), 'vfs-materialize-${os.getpid()}')
}

fn test_materialize_mirrors_the_tree() {
	counters := &MaterializeCounters{
		reads: map[string]int{}
	}
	mut server := mcp.new_server(
		name:          'fixture'
		version:       '1.0.0'
		enable_skills: true
	)
	mounted := mount_materialize_fixture(&server, counters)!
	defer {
		mounted.close()
	}
	dir := materialize_dir()
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}

	report := mounted.materialize(dir, MaterializeOptions{})!
	assert report.files > 0
	assert report.directories > 0
	assert report.bytes > 0
	assert report.skipped.len == 0

	// Resource bytes round-trip through the tree names.
	note := os.read_file(os.join_path(dir, 'resources', 'notes', 'team', 'a%253Ab', 'c'))!
	assert note == materialized_resource
	skill := os.read_file(os.join_path(dir, 'skills', 'demo', 'SKILL.md'))!
	assert skill == 'skill content'
	guide := os.read_file(os.join_path(dir, 'skills', 'demo', 'references', 'guide.txt'))!
	assert guide == 'guide content'

	// Escape the projected percent sign and prefix Windows device names.
	entries := os.ls(os.join_path(dir, 'resources', 'notes', 'team'))!
	assert entries == ['a%253Ab']
	device := os.ls(os.join_path(dir, 'resources'))!
	assert '%con' in device

	// The manifest recovers every original identity.
	manifest_text := os.read_file(os.join_path(dir, '.mcpfs.json'))!
	manifest := json.decode_standard[Manifest](manifest_text)!
	colon := manifest.entries['resources/notes/team/a%253Ab/c']
	assert colon.kind == 'resource'
	assert colon.target == 'notes://team/a:b/c'
	device_entry := manifest.entries['resources/%con/device/file']
	assert device_entry.target == 'con://device/file'
	skill_entry := manifest.entries['skills/demo/SKILL.md']
	assert skill_entry.target == 'skill://demo/SKILL.md'
	search_entry := manifest.entries['search']
	assert search_entry.kind == 'search'

	// The tool descriptor carries the help and the input schema.
	tool := os.read_file(os.join_path(dir, 'tools', 'echo'))!
	assert tool.contains('# echo')
	assert tool.contains('Echo text')
	assert tool.contains('"type":"object"')

	// The search index lists materialized paths.
	index := os.read_file(os.join_path(dir, 'search'))!
	assert index.contains('resources/notes/team/a%253Ab/c')
}

fn test_materialize_uses_the_cache_and_refresh_bypasses_it() {
	counters := &MaterializeCounters{
		reads: map[string]int{}
	}
	mut server := mcp.new_server(
		name:    'fixture'
		version: '1.0.0'
	)
	mounted := mount_materialize_fixture(&server, counters)!
	defer {
		mounted.close()
	}
	dir := materialize_dir()
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}

	mounted.materialize(dir, MaterializeOptions{})!
	assert counters.read_count('notes://team/a:b/c') == 1
	mounted.materialize(dir, MaterializeOptions{})!
	assert counters.read_count('notes://team/a:b/c') == 1
	mounted.materialize(dir, MaterializeOptions{
		refresh: true
	})!
	assert counters.read_count('notes://team/a:b/c') == 2
}

fn test_materialize_can_skip_tools() {
	counters := &MaterializeCounters{
		reads: map[string]int{}
	}
	mut server := mcp.new_server(
		name:    'fixture'
		version: '1.0.0'
	)
	mounted := mount_materialize_fixture(&server, counters)!
	defer {
		mounted.close()
	}
	dir := materialize_dir()
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}

	report := mounted.materialize(dir, MaterializeOptions{
		include_tools: false
	})!
	assert 'tools/echo' in report.skipped
	assert !os.exists(os.join_path(dir, 'tools', 'echo'))
}

fn test_materialize_keeps_merged_and_literal_colon_names_distinct() {
	tree := build([
		Catalog{
			server: 'a'
			tools:  [
				ToolDesc{
					name:        'x'
					description: 'tool from a'
				},
				ToolDesc{
					name:        'a:x'
					description: 'literal colon tool'
				},
			]
		},
		Catalog{
			server: 'b'
			tools:  [
				ToolDesc{
					name:        'x'
					description: 'tool from b'
				},
			]
		},
	], 4096)!
	mounted := &Vfs{
		tree:  tree
		table: &HandleTable{
			open: map[string]int{}
		}
	}
	dir := materialize_dir()
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}

	report := mounted.materialize(dir, MaterializeOptions{})!
	assert report.skipped.len == 0
	merged := os.read_file(os.join_path(dir, 'tools', 'a%3Ax'))!
	literal := os.read_file(os.join_path(dir, 'tools', 'a%253Ax'))!
	assert merged.contains('tool from a')
	assert literal.contains('literal colon tool')
	manifest_text := os.read_file(os.join_path(dir, '.mcpfs.json'))!
	manifest := json.decode_standard[Manifest](manifest_text)!
	assert manifest.entries['tools/a%3Ax'].target == 'x'
	assert manifest.entries['tools/a%253Ax'].target == 'a:x'
	index := os.read_file(os.join_path(dir, 'search'))!
	assert 'tools/a%3Ax' in index.split_into_lines()
	assert 'tools/a%253Ax' in index.split_into_lines()
}

fn test_portable_hashes_do_not_alias_projected_hashes() {
	colons := encode_component(':'.repeat(64))
	percents := encode_component('%3A'.repeat(64))
	assert colons != percents
	assert portable_component(colons) != portable_component(percents)
}

fn must_build(catalogs []Catalog, limit int) Tree {
	return build(catalogs, limit) or { panic(err.msg()) }
}

fn must_attr(tree &Tree, path string) Attr {
	mut ino := u64(1)
	mut result := Attr{
		ino: 1
	}
	for part in path.split('/') {
		result = tree.lookup(ino, part) or { panic('missing ${path}: ${err.msg()}') }
		ino = result.ino
	}
	return result
}

fn must_inode(tree &Tree, path string) u64 {
	return must_attr(tree, path).ino
}

fn must_readdir(tree &Tree, ino u64) []DirEntry {
	return tree.readdir(ino) or { panic(err.msg()) }
}

fn must_read(tree &Tree, ino u64) []u8 {
	return tree.read(ino) or { panic(err.msg()) }
}

fn read_error(tree &Tree, ino u64) string {
	tree.read(ino) or { return err.msg() }
	return ''
}

fn readme_catalog() Catalog {
	return Catalog{
		server:    'docs'
		resources: [
			ResourceDesc{
				uri: 'foo://a/b/c'
			},
			ResourceDesc{
				uri:         'skill://demo/SKILL.md'
				name:        'demo skill'
				description: 'A demo skill'
				mime_type:   'text/markdown'
			},
		]
		tools:     [
			ToolDesc{
				name:         'do_stuff'
				description:  'Does stuff'
				input_schema: '{"type":"object"}'
			},
		]
	}
}

fn test_readme_golden_paths() {
	tree := must_build([readme_catalog()], 65536)
	assert must_attr(&tree, 'resources/foo/a/b/c').kind == .resource
	assert must_attr(&tree, 'resources/skill/demo/SKILL.md').kind == .resource
	assert must_attr(&tree, 'skills/demo/SKILL.md').kind == .resource
	assert must_attr(&tree, 'tools/do_stuff').kind == .tool
	assert must_attr(&tree, 'search').kind == .search
}

fn test_skill_mirror_is_a_hard_link() {
	tree := must_build([readme_catalog()], 65536)
	resource := must_inode(&tree, 'resources/skill/demo/SKILL.md')
	skill := must_inode(&tree, 'skills/demo/SKILL.md')
	assert resource == skill
	assert must_attr(&tree, 'skills/demo/SKILL.md').nlink == 2
}

fn test_skill_files_from_manifest() {
	catalog := Catalog{
		server: 'docs'
		skills: [
			SkillDesc{
				uri:         'skill://demo'
				frontmatter: '# Demo'
				files:       [
					SkillFileDesc{
						uri:    'skill://demo/SKILL.md'
						digest: 'sha256:def'
						size:   42
					},
					SkillFileDesc{
						uri:    'skill://demo/references/guide.txt'
						digest: 'sha256:abc'
						size:   12
					},
				]
			},
		]
	}
	tree := must_build([catalog], 4096)
	manifest := must_inode(&tree, 'skills/demo/SKILL.md')
	assert manifest == must_inode(&tree, 'resources/skill/demo/SKILL.md')
	assert must_attr(&tree, 'skills/demo/SKILL.md').nlink == 2
	assert must_attr(&tree, 'skills/demo/SKILL.md').size == 42
	assert must_read(&tree, manifest).len == 0
	guide := must_inode(&tree, 'skills/demo/references/guide.txt')
	assert guide == must_inode(&tree, 'resources/skill/demo/references/guide.txt')
	assert must_attr(&tree, 'skills/demo/references/guide.txt').size == 12
	assert must_attr(&tree, 'skills/demo/references/guide.txt').kind == .resource
}

fn test_skill_manifest_placeholder_never_serves_frontmatter() {
	catalog := Catalog{
		server: 'docs'
		skills: [
			SkillDesc{
				uri:         'skill://demo'
				frontmatter: '# Demo\nThis is metadata.'
			},
		]
	}
	tree := must_build([catalog], 4096)
	ino := must_inode(&tree, 'skills/demo/SKILL.md')
	assert ino == must_inode(&tree, 'resources/skill/demo/SKILL.md')
	assert must_attr(&tree, 'skills/demo/SKILL.md').size == 0
	assert must_read(&tree, ino).len == 0
	// The frontmatter survives as an attribute, never as the file's bytes.
	assert tree.nodes[int(ino) - 1].entry.attrs[attr_frontmatter] == '# Demo\nThis is metadata.'
}

fn test_empty_opaque_and_suffix_segments() {
	catalog := Catalog{
		server:    'docs'
		resources: [
			ResourceDesc{
				uri: 'foo://a//b'
			},
			ResourceDesc{
				uri: 'foo:bar/baz'
			},
			ResourceDesc{
				uri: 'foo://a/b?x=1#frag'
			},
			ResourceDesc{
				uri: 'no_colon'
			},
		]
	}
	tree := must_build([catalog], 4096)
	assert must_attr(&tree, 'resources/foo/a/~empty/b').kind == .resource
	assert must_attr(&tree, 'resources/foo/~opaque/bar/baz').kind == .resource
	assert must_attr(&tree, 'resources/foo/a/b~suffix%3Fx%3D1%23frag').kind == .resource
	assert must_attr(&tree, 'resources/~raw/no_colon').kind == .resource
}

fn test_literal_tilde_percent_and_dot_segments() {
	assert encode_component('') == '~empty'
	assert encode_component('a/b') == 'a%2Fb'
	assert encode_component('a~b') == 'a%7Eb'
	assert encode_component('a%b') == 'a%25b'
	assert encode_component('.') == '%2E'
	assert encode_component('..') == '%2E%2E'
	assert encode_component('a.b') == 'a.b'
	assert encode_component('~empty') == '%7Eempty'
	// A literal ~value stays distinct from the ~value marker.
	assert uri_path('foo://a/../b') == ['foo', 'a', '%2E%2E', 'b']
	assert uri_path('foo://a/~value') == ['foo', 'a', '%7Evalue']
	assert uri_path('foo://a/b/c') == ['foo', 'a', 'b', 'c']
	assert uri_path('foo:////a') == ['foo', '~empty', '~empty', 'a']
	assert uri_path('foo://a/b/') == ['foo', 'a', 'b', '~empty']
}

fn test_prefix_file_moves_to_value() {
	catalog := Catalog{
		server:    'docs'
		resources: [
			ResourceDesc{
				uri: 'foo://a/b'
			},
			ResourceDesc{
				uri: 'foo://a/b/c'
			},
			ResourceDesc{
				uri: 'foo://a/b/~value'
			},
		]
	}
	tree := must_build([catalog], 4096)
	assert must_attr(&tree, 'resources/foo/a/b').kind == .directory
	assert must_attr(&tree, 'resources/foo/a/b/~value').kind == .resource
	assert must_attr(&tree, 'resources/foo/a/b/c').kind == .resource
	names := must_readdir(&tree, must_inode(&tree, 'resources/foo/a/b')).map(it.name)
	assert names == ['%7Evalue', 'c', '~value']
}

fn test_parent_child_coexistence() {
	catalog := Catalog{
		server:    'docs'
		resources: [
			ResourceDesc{
				uri: 'foo://a/b/c'
			},
			ResourceDesc{
				uri: 'foo://a/b'
			},
		]
	}
	tree := must_build([catalog], 4096)
	assert must_attr(&tree, 'resources/foo/a/b').kind == .directory
	assert must_attr(&tree, 'resources/foo/a/b/~value').kind == .resource
	assert must_attr(&tree, 'resources/foo/a/b/c').kind == .resource
}

fn test_collision_prefixes_in_merged_view() {
	docs := Catalog{
		server:    'docs'
		tools:     [
			ToolDesc{
				name: 'search'
			},
		]
		resources: [
			ResourceDesc{
				uri: 'foo://a/b'
			},
		]
	}
	local := Catalog{
		server:    'local'
		tools:     [
			ToolDesc{
				name: 'search'
			},
		]
		resources: [
			ResourceDesc{
				uri: 'foo://a/b'
			},
		]
	}
	tree := must_build([docs, local], 65536)
	assert must_attr(&tree, 'tools/docs:search').kind == .tool
	assert must_attr(&tree, 'tools/local:search').kind == .tool
	assert must_attr(&tree, 'docs/tools/search').kind == .tool
	assert must_attr(&tree, 'local/tools/search').kind == .tool
	assert must_attr(&tree, 'resources/foo/a/docs:b').kind == .resource
	assert must_attr(&tree, 'resources/foo/a/local:b').kind == .resource
}

fn test_server_named_tools_gets_reserved_prefix() {
	catalog := Catalog{
		server: 'tools'
		tools:  [
			ToolDesc{
				name: 'x'
			},
		]
	}
	other := Catalog{
		server: 'other'
	}
	tree := must_build([catalog, other], 65536)
	assert must_attr(&tree, '~server-tools/tools/x').kind == .tool
	assert must_attr(&tree, 'tools/x').kind == .tool
}

fn test_skill_directory_collisions_keep_each_skill() {
	first := Catalog{
		server: 'docs'
		skills: [
			SkillDesc{
				uri:         'skill://demo'
				frontmatter: '# Docs demo'
			},
		]
	}
	second := Catalog{
		server: 'local'
		skills: [
			SkillDesc{
				uri:         'skill://demo'
				frontmatter: '# Local demo'
			},
		]
	}
	tree := must_build([first, second], 65536)
	assert must_attr(&tree, 'skills/docs:demo/SKILL.md').kind == .resource
	assert must_attr(&tree, 'skills/local:demo/SKILL.md').kind == .resource
	docs_ino := must_inode(&tree, 'skills/docs:demo/SKILL.md')
	local_ino := must_inode(&tree, 'skills/local:demo/SKILL.md')
	assert must_read(&tree, docs_ino).len == 0
	assert must_read(&tree, local_ino).len == 0
	assert tree.nodes[int(docs_ino) - 1].entry.attrs[attr_frontmatter] == '# Docs demo'
	assert tree.nodes[int(local_ino) - 1].entry.attrs[attr_frontmatter] == '# Local demo'
}

fn test_plain_directories_merge_without_prefix() {
	first := Catalog{
		server:    'docs'
		resources: [
			ResourceDesc{
				uri: 'foo://a/x'
			},
		]
	}
	second := Catalog{
		server:    'local'
		resources: [
			ResourceDesc{
				uri: 'foo://a/y'
			},
		]
	}
	tree := must_build([first, second], 65536)
	assert must_attr(&tree, 'resources/foo/a/x').kind == .resource
	assert must_attr(&tree, 'resources/foo/a/y').kind == .resource
	names := must_readdir(&tree, must_inode(&tree, 'resources/foo/a')).map(it.name)
	assert names == ['x', 'y']
}

fn test_readdir_rejects_file() {
	tree := must_build([readme_catalog()], 65536)
	tree.readdir(must_inode(&tree, 'tools/do_stuff')) or {
		assert err.msg().contains('not a directory')
		return
	}
	assert false, 'readdir on a file should fail'
}

fn test_overlong_component_uses_sha256() {
	long := 'x'.repeat(300)
	name := encode_component(long)
	assert name.starts_with('~sha256-')
	assert name.len == 8 + 64
	assert encode_component('y'.repeat(300)) != name
	// Percent encoding cannot shorten a name, so 255 unsafe bytes hash too.
	assert encode_component('~'.repeat(255)).starts_with('~sha256-')
}

fn test_overlong_path_uses_uri_hash() {
	uri := 'x://' + 'abc/'.repeat(1000)
	parts := uri_path(uri)
	assert parts.len == 2
	assert parts[0] == 'x'
	assert parts[1].starts_with('~uri-')
}

fn tree_signature(tree &Tree) string {
	mut out := []string{}
	for i := 1; i <= tree.node_count(); i++ {
		entries := tree.readdir(u64(i)) or { continue }
		for entry in entries {
			out << '${i}/${entry.name}=${entry.ino}'
		}
	}
	return out.join(';')
}

fn test_deterministic_order_and_rebuild() {
	first := Catalog{
		server:    'docs'
		resources: [
			ResourceDesc{
				uri: 'foo://z/1'
			},
			ResourceDesc{
				uri: 'foo://a/2'
			},
		]
		tools:     [
			ToolDesc{
				name: 'b_tool'
			},
			ToolDesc{
				name: 'a_tool'
			},
		]
	}
	second := Catalog{
		server:    'docs'
		resources: [
			ResourceDesc{
				uri: 'foo://a/2'
			},
			ResourceDesc{
				uri: 'foo://z/1'
			},
		]
		tools:     [
			ToolDesc{
				name: 'a_tool'
			},
			ToolDesc{
				name: 'b_tool'
			},
		]
	}
	tree := must_build([first], 65536)
	again := must_build([first], 65536)
	reordered := must_build([second], 65536)
	assert tree_signature(&tree) == tree_signature(&again)
	assert tree_signature(&tree) == tree_signature(&reordered)
	names := must_readdir(&tree, 1).map(it.name)
	assert names == ['resources', 'search', 'tools']
}

fn test_read_search_index() {
	tree := must_build([readme_catalog()], 65536)
	index := must_read(&tree, must_inode(&tree, 'search')).bytestr()
	assert index.contains('tools/do_stuff')
	assert index.contains('resources/foo/a/b/c')
	assert index.contains('skills/demo/SKILL.md')
	lines := index.split_into_lines()
	mut sorted := lines.clone()
	sorted.sort()
	assert lines == sorted
}

fn test_read_tool_script() {
	tree := must_build([readme_catalog()], 65536)
	script := must_read(&tree, must_inode(&tree, 'tools/do_stuff')).bytestr()
	assert script.contains('# do_stuff')
	assert script.contains('Does stuff')
	assert script.contains('{"type":"object"}')
}

fn test_read_rejects_directory() {
	tree := must_build([readme_catalog()], 65536)
	assert read_error(&tree, 1).contains('directory')
}

fn test_lookup_missing() {
	tree := must_build([readme_catalog()], 65536)
	tree.lookup(1, 'nope') or {
		assert err.msg().contains('no entry')
		return
	}
	assert false, 'lookup should fail for a missing name'
}

fn test_node_limit() {
	build([readme_catalog()], 3) or {
		assert err.msg().contains('limit')
		return
	}
	assert false, 'the node limit should be enforced'
}

fn test_zero_limit_means_unlimited() {
	tree := must_build([readme_catalog()], 0)
	assert tree.node_count() > 1
}

fn test_empty_catalog_has_only_search() {
	tree := must_build([
		Catalog{
			server: 'docs'
		},
	], 100)
	entries := must_readdir(&tree, 1)
	assert entries.len == 1
	assert entries[0].name == 'search'
	assert entries[0].kind == .search
}

fn test_duplicate_server_names_are_rejected() {
	a := Catalog{
		server: 'docs'
	}
	b := Catalog{
		server: 'docs'
	}
	build([a, b], 100) or {
		assert err.msg().contains('duplicate')
		return
	}
	assert false, 'duplicate server names should be rejected'
}

fn test_dynamic_skill_manifest_keeps_its_uri() {
	catalog := Catalog{
		server: 'fixture'
		skills: [
			SkillDesc{
				uri:          'skill://dynamic'
				manifest_uri: 'skill://dynamic/SKILL.md'
				frontmatter:  '{"name":"dynamic","description":"Generated"}'
				files:        []
			},
		]
	}
	tree := build([catalog], 0)!
	skills_dir := tree.lookup(1, 'skills')!
	dynamic_dir := tree.lookup(skills_dir.ino, 'dynamic')!
	manifest := tree.lookup(dynamic_dir.ino, 'SKILL.md')!
	node := tree.nodes[int(manifest.ino) - 1]
	assert node.entry.attrs[attr_uri] or { '' } == 'skill://dynamic/SKILL.md'
}

fn search_catalog() Catalog {
	return Catalog{
		server:    'docs'
		resources: [
			ResourceDesc{
				uri:         'notes://alpha'
				name:        'Alpha notes'
				description: 'Streaming responses'
			},
			ResourceDesc{
				uri:         'notes://beta'
				name:        'Beta'
				description: 'Unrelated'
			},
		]
		tools:     [
			ToolDesc{
				name:        'search_docs'
				description: 'Search the OpenAPI documentation'
			},
			ToolDesc{
				name:        'do_stuff'
				description: 'Does stuff'
			},
		]
		skills:    [
			SkillDesc{
				uri:         'skill://demo'
				frontmatter: '# Demo\nHandles streaming demos.'
			},
		]
	}
}

fn hit_paths(hits []SearchHit) []string {
	return hits.map(it.path)
}

fn test_search_all_namespaces() {
	tree := must_build([search_catalog()], 65536)
	paths := hit_paths(search(&tree, 'streaming', SearchFilter{}))
	assert paths == ['resources/notes/alpha', 'skills/demo/SKILL.md']
}

fn test_search_scope_flags() {
	tree := must_build([search_catalog()], 65536)
	assert hit_paths(search(&tree, 'streaming', SearchFilter{ tools: true })) == []
	assert hit_paths(search(&tree, 'openapi', SearchFilter{ tools: true })) == [
		'tools/search_docs',
	]
	assert hit_paths(search(&tree, 'openapi', SearchFilter{ resources: true })) == []
	assert hit_paths(search(&tree, 'streaming', SearchFilter{ resources: true })) == [
		'resources/notes/alpha',
	]
	assert hit_paths(search(&tree, 'streaming', SearchFilter{ skills: true })) == [
		'skills/demo/SKILL.md',
	]
	combined := hit_paths(search(&tree, 'streaming', SearchFilter{ resources: true, skills: true }))
	assert combined == ['resources/notes/alpha', 'skills/demo/SKILL.md']
}

fn test_search_case_insensitive() {
	tree := must_build([search_catalog()], 65536)
	lower := hit_paths(search(&tree, 'openapi', SearchFilter{}))
	upper := hit_paths(search(&tree, 'OpenAPI', SearchFilter{}))
	mixed := hit_paths(search(&tree, 'OpEnApI', SearchFilter{}))
	assert lower == upper
	assert lower == mixed
	assert lower.len == 1
}

fn test_search_skill_resolves_to_skill_md() {
	tree := must_build([search_catalog()], 65536)
	paths := hit_paths(search(&tree, 'demo', SearchFilter{ skills: true }))
	assert paths == ['skills/demo/SKILL.md']
}

fn test_search_no_match() {
	tree := must_build([search_catalog()], 65536)
	assert search(&tree, 'zzz-not-there', SearchFilter{}).len == 0
	// An empty query matches every searched file.
	assert search(&tree, '', SearchFilter{}).len > 0
}

fn test_search_uses_merged_views_only() {
	first := Catalog{
		server: 'a'
		tools:  [
			ToolDesc{
				name: 't'
			},
		]
	}
	second := Catalog{
		server: 'b'
		tools:  [
			ToolDesc{
				name: 't'
			},
		]
	}
	tree := must_build([first, second], 65536)
	paths := hit_paths(search(&tree, 't', SearchFilter{ tools: true }))
	assert paths == ['tools/a:t', 'tools/b:t']
}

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

@[manualfree]
fn assert_vfs_bytes(data []u8, expected string) {
	// Borrow the caller's buffer for this comparison, including any embedded zero bytes.
	actual := if data.len == 0 {
		''
	} else {
		unsafe { tos(data.data, data.len) }
	}
	assert actual == expected
}

fn assert_missing(mut cache Cache, uri string) {
	if entry := cache.get(uri) {
		assert false, 'expected ${uri} to be missing, got ${entry.data.len} bytes'
	}
}

fn fixture_bytes(text string) []u8 {
	// String literals outlive the cache, and these tests never mutate the stored bytes.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_put_and_get() {
	mut cache := new_test_cache(4, 1024, 100)
	assert cache.put('a', fixture_bytes('alpha'))
	entry := must_get(mut cache, 'a')
	assert_vfs_bytes(entry.data, 'alpha')
	assert entry.stored_at == 1000
}

fn test_expiry() {
	mut cache := new_test_cache(4, 1024, 100)
	assert cache.put('a', fixture_bytes('alpha'))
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
	assert cache.put('a', fixture_bytes('aaaa'))
	assert cache.put('b', fixture_bytes('bbbb'))
	must_get(mut cache, 'a')
	// b is now the least recently used entry and the only one that can go.
	assert cache.put('c', fixture_bytes('cccc'))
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
	assert !cache.put('big', fixture_bytes('12345'))
	stats := cache.stats()
	assert stats.entries == 0
	assert stats.evictions == 0
}

fn test_invalidate() {
	mut cache := new_test_cache(4, 1024, 1000)
	assert cache.put('a', fixture_bytes('x'))
	cache.invalidate('a')
	assert_missing(mut cache, 'a')
	cache.invalidate('missing')
	assert cache.stats().entries == 0
}

fn test_clear_keeps_counters() {
	mut cache := new_test_cache(4, 1024, 1000)
	assert cache.put('a', fixture_bytes('x'))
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
	assert cache.put('a', fixture_bytes('aaa'))
	assert cache.put('b', fixture_bytes('bb'))
	entry := must_get(mut cache, 'b')
	assert_vfs_bytes(entry.data, 'bb')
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
	assert_vfs_bytes(entry.data, 'new')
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
	assert_vfs_bytes(entry.data, 'body')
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
	assert_vfs_bytes(first, fixture_alpha)
	second := mounted.read_file('resources/notes/alpha')!
	assert_vfs_bytes(second, fixture_alpha)
	assert counters.read_count('notes://alpha') == 1

	// A tool call clears the server's cache, so the next read goes out again.
	out := mounted.invoke('tools/echo', {
		'text': json.Any('hello')
	})!
	assert out.status == ToolStatus.text
	assert_vfs_bytes(out.bytes, '"hello"')
	third := mounted.read_file('resources/notes/alpha')!
	assert_vfs_bytes(third, fixture_alpha)
	assert counters.read_count('notes://alpha') == 2

	guide := mounted.read_file('resources/notes/team/docs/guide')!
	assert_vfs_bytes(guide, fixture_guide)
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
	raw := multipart.bytestr()
	blocks := json.decode_standard[[]json.Any](raw)!
	assert blocks.len == 2
	assert raw.contains('first block')
	assert raw.contains('second block')

	// A single blob block is base64-decoded to its bytes.
	blob := mounted.read_file('resources/blob/data')!
	assert_vfs_bytes(blob, 'binary\x00data')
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
	assert_vfs_bytes(good, fixture_skill_md)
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
	assert_vfs_bytes(text.bytes, '"hello"')

	structured := mounted.invoke('tools/structured', map[string]json.Any{})!
	assert structured.status == ToolStatus.json
	assert_vfs_bytes(structured.bytes, '{"answer":42}')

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
	assert_vfs_bytes(data, fixture_alpha)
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
	assert_vfs_bytes(parent_b, 'parent from b')
	assert counters_a.read_count('notes://team/docs') == 0
	assert counters_b.read_count('notes://team/docs') == 1

	// The merged alias shares the same owner and cache entry.
	merged_b := mounted.read_file('resources/notes/team/docs/b:~value')!
	assert_vfs_bytes(merged_b, 'parent from b')
	assert counters_b.read_count('notes://team/docs') == 1
	parent_a := mounted.read_file('resources/notes/team/docs/a:~value')!
	assert_vfs_bytes(parent_a, 'parent from a')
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

fn test_io_fs_entry_adapters_expose_names_types_and_times() {
	counters := &FixtureCounters{
		reads: map[string]int{}
	}
	mut server := new_fixture_server(counters)!
	mounted := mount_fixture(&server, Config{})!
	defer {
		mounted.close()
	}

	info := fs.stat(mounted, 'tools/echo')!
	assert info.name() == 'echo'
	assert info.mode().typ == os.FileType.regular
	assert info.mode().owner.read
	assert info.mod_time() == 0
	assert !info.is_dir()

	dirs := fs.read_dir(mounted, '')!
	tools_entries := dirs.filter(it.name() == 'tools')
	assert tools_entries.len == 1
	tools_entry := tools_entries[0]
	assert tools_entry.is_dir()
	assert tools_entry.typ() == os.FileType.directory
	dir_info := tools_entry.info()!
	assert dir_info.is_dir()
	assert dir_info.name() == 'tools'

	files := fs.read_dir(mounted, 'tools')!
	file_entry := files[0]
	assert !file_entry.is_dir()
	assert file_entry.typ() == os.FileType.regular
	file_info := file_entry.info()!
	assert !file_info.is_dir()
}

fn test_connect_closes_connected_clients_when_a_later_spec_fails() ! {
	mounted, clients := connect([
		ServerSpec{
			uri: 'http://127.0.0.1:1/mcp'
		},
		ServerSpec{
			uri: 'ftp://example.com/mcp'
		},
	], Config{}) or {
		assert err.msg().contains('http(s) uri or a stdio command')
		return
	}
	_ = mounted
	_ = clients
	assert false, 'the second spec must fail the mount'
}

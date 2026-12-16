module vfs

import crypto.sha256
import json2 as json
import mcp
import net.http
import os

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
fn read_text(uri string, text string) mcp.ReadResourceResult {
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
		return read_text(uri, materialized_resource)
	})!
	server.add_resource(mcp.Resource{
		uri:       'con://device/file'
		name:      'device named'
		mime_type: 'text/plain'
	}, fn [counters] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		counters.read(uri)
		return read_text(uri, 'device')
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
		return read_text(uri, text)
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

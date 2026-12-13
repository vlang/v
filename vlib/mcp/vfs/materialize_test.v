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

module mcp

import crypto.sha256
import os
import io
import strings

// skills_test_skill_md is the SKILL.md of the fixture skill. Its frontmatter
// exercises string fields and a nested mapping.
const skills_test_skill_md = '---
name: pdf-processing
description: Extract, fill, and assemble PDF documents
license: Apache-2.0
metadata:
  owner: docs-team
---

# PDF processing

Choose the matching template from `references/`.
'

// skills_test_files is the fixture's file tree, keyed by path relative to the
// skill directory.
const skills_test_files = {
	'SKILL.md':                   skills_test_skill_md
	'references/FORMS.md':        '# Forms\n\nUse the invoice template.\n'
	'references/nested/deep.txt': 'deep\n'
	'scripts/extract.py':         "print('extract')\n"
}

// skills_test_handler serves a skill resource from memory.
fn skills_test_handler(_ Context, uri string) !ReadResourceResult {
	return ReadResourceResult{
		contents: [
			ResourceContents{
				uri:       uri
				mime_type: 'text/markdown'
				text:      'served ${uri}'
			},
		]
	}
}

// skills_create_fixture writes the fixture skill directory and returns it.
fn skills_create_fixture() !string {
	dir := os.join_path(os.temp_dir(), 'mcp_skills_fixture_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(os.join_path(dir, 'references', 'nested'))!
	os.mkdir_all(os.join_path(dir, 'scripts'))!
	for relative, content in skills_test_files {
		os.write_file(os.join_path(dir, relative), content)!
	}
	return dir
}

// skills_initialize performs the 2025-11-25 handshake and returns the
// InitializeResult.
fn skills_initialize(mut server Server) !InitializeResult {
	init_request := Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'skills-test'
				version: '0.0.1'
			}
		})
	}
	dispatch := server.dispatch_message(init_request.encode(), stdio_session_id, .stdio)!
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!
	return decode_response(dispatch.response)!.decode_result[InitializeResult]()!
}

// skills_request_2026 builds a 2026-07-28 request with the required `_meta`.
fn skills_request_2026(id int, method string, fields string) string {
	mut members := []string{}
	if fields != '' {
		members << fields
	}
	members << '"_meta":{"io.modelcontextprotocol/protocolVersion":"${protocol_version_2026_07_28}",' +
		'"io.modelcontextprotocol/clientCapabilities":{}}'
	return Request{
		id:     encode_id(id)
		method: method
		params: '{${members.join(',')}}'
	}.encode()
}

// skills_dispatch_2026 sends a 2026-07-28 request over the stdio session.
fn skills_dispatch_2026(mut server Server, id int, method string, fields string) !Response {
	dispatch := server.dispatch_message(skills_request_2026(id, method, fields),
		stdio_session_id, .stdio)!
	return decode_response(dispatch.response)!
}

// skills_register_demo registers one dynamic skill served by the in-memory
// handler.
fn skills_register_demo(mut server Server) ! {
	server.add_skill(Skill{
		uri:         'skill://demo/SKILL.md'
		frontmatter: '{"name":"demo","description":"A demo skill"}'
		resources:   '"dynamic"'
	}, skills_test_handler)!
}

fn test_skills_capabilities_are_advertised_for_2026_only() {
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	skills_register_demo(mut server)!
	init_result := skills_initialize(mut server)!
	assert init_result.capabilities.contains('"resources":')
	// `extensions` was only added to the capabilities schema in 2026-07-28,
	// and the Skills extension is specified against that revision.
	assert !init_result.capabilities.contains('extensions')

	mut stateless := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	skills_register_demo(mut stateless)!
	discover := skills_dispatch_2026(mut stateless, 2, 'server/discover', '')!
	assert discover.error.code == 0
	assert discover.result.contains('"extensions":{"io.modelcontextprotocol/skills":{"directoryRead":true}}')
	assert discover.result.contains('"resources":')
}

fn test_skills_capabilities_absent_when_disabled() {
	mut server := new_server(name: 'plain', version: '1.0.0')
	init_result := skills_initialize(mut server)!
	assert !init_result.capabilities.contains('extensions')
	assert !init_result.capabilities.contains('skills')

	mut no_directory := new_server(
		name:          'skills-server'
		version:       '1.0.0'
		enable_skills: true
	)
	skills_register_demo(mut no_directory)!
	no_directory_init := skills_initialize(mut no_directory)!
	// The extension is only advertised on the 2026-07-28 revision.
	assert !no_directory_init.capabilities.contains('extensions')
	no_directory_discover := skills_dispatch_2026(mut no_directory, 2, 'server/discover', '')!
	assert no_directory_discover.result.contains('"extensions":{"io.modelcontextprotocol/skills":{}}')
	assert !no_directory_discover.result.contains('directoryRead')
}

fn test_add_skill_dir_registers_nested_files_with_digests() {
	dir := skills_create_fixture()!
	defer {
		os.rmdir_all(dir) or {}
	}
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	server.add_skill_dir('acme', dir)!
	skills_initialize(mut server)!

	get_dispatch := server.dispatch_message(new_request(2, 'skills/get', GetSkillParams{
		uri: 'skill://acme/pdf-processing/SKILL.md'
	}).encode(), stdio_session_id, .stdio)!
	get_result := decode_response(get_dispatch.response)!.decode_result[GetSkillResult]()!
	skill := get_result.skill
	assert skill.uri == 'skill://acme/pdf-processing/SKILL.md'
	assert !skill.is_dynamic()
	assert skill.frontmatter.contains('"name":"pdf-processing"')
	assert skill.frontmatter.contains('"license":"Apache-2.0"')
	assert skill.frontmatter.contains('"owner":"docs-team"')
	resources := skill.resources_array() or { panic('resources must be the array form') }
	assert resources.len == skills_test_files.len
	for resource in resources {
		relative := resource.uri.all_after('skill://acme/pdf-processing/')
		assert relative in skills_test_files
		content := skills_test_files[relative]
		assert resource.size == content.len
		assert resource.digest == 'sha256:${sha256.hexhash(content)}'
		assert resource.digest.len == 'sha256:'.len + 64
	}

	read_dispatch := server.dispatch_message(new_request(3, 'resources/read', ReadResourceParams{
		uri: 'skill://acme/pdf-processing/references/FORMS.md'
	}).encode(), stdio_session_id, .stdio)!
	read_result := decode_response(read_dispatch.response)!.decode_result[ReadResourceResult]()!
	assert read_result.contents.len == 1
	assert read_result.contents[0].text == skills_test_files['references/FORMS.md']
	assert read_result.contents[0].mime_type == 'text/markdown'

	// Skill files are ordinary resources too.
	list_dispatch := server.dispatch_message(new_request(4, 'resources/list', empty).encode(),
		stdio_session_id, .stdio)!
	list_result := decode_response(list_dispatch.response)!.decode_result[ListResourcesResult]()!
	assert list_result.resources.len == skills_test_files.len
	for resource in list_result.resources {
		assert resource.uri.starts_with('skill://acme/pdf-processing/')
	}
}

fn test_skills_directory_read_lists_children_and_directories() {
	dir := skills_create_fixture()!
	defer {
		os.rmdir_all(dir) or {}
	}
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	server.add_skill_dir('', dir)!
	skills_initialize(mut server)!

	root_dispatch := server.dispatch_message(new_request(2, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://pdf-processing'
		}).encode(), stdio_session_id, .stdio)!
	root := decode_response(root_dispatch.response)!.decode_result[ReadResourceDirectoryResult]()!
	mut root_uris := root.resources.map(it.uri)
	assert root_uris == [
		'skill://pdf-processing/SKILL.md',
		'skill://pdf-processing/references',
		'skill://pdf-processing/scripts',
	]
	for resource in root.resources {
		if resource.uri.ends_with('/references') || resource.uri.ends_with('/scripts') {
			assert resource.mime_type == directory_mime_type
		}
	}
	assert root.next_cursor == ''

	refs_dispatch := server.dispatch_message(new_request(3, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://pdf-processing/references'
		}).encode(), stdio_session_id, .stdio)!
	refs := decode_response(refs_dispatch.response)!.decode_result[ReadResourceDirectoryResult]()!
	mut refs_uris := refs.resources.map(it.uri)
	assert refs_uris == [
		'skill://pdf-processing/references/FORMS.md',
		'skill://pdf-processing/references/nested',
	]
	nested := refs.resources[1]
	assert nested.mime_type == directory_mime_type

	not_a_directory := server.dispatch_message(new_request(4, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://pdf-processing/SKILL.md'
		}).encode(), stdio_session_id, .stdio)!
	assert decode_response(not_a_directory.response)!.error.code == invalid_params.code
}

fn test_skills_list_paginates() {
	mut server := new_server(
		name:          'skills-server'
		version:       '1.0.0'
		enable_skills: true
	)
	for i in 0 .. 51 {
		server.add_skill(Skill{
			uri:         'skill://page-skill-${i}/SKILL.md'
			frontmatter: '{"name":"page-skill-${i}","description":"d"}'
			resources:   '"dynamic"'
		}, skills_test_handler)!
	}
	skills_initialize(mut server)!

	first_dispatch := server.dispatch_message(new_request(2, 'skills/list', empty).encode(),
		stdio_session_id, .stdio)!
	first := decode_response(first_dispatch.response)!.decode_result[ListSkillsResult]()!
	assert first.skills.len == default_list_page_size
	assert first.next_cursor == default_list_page_size.str()

	second_dispatch := server.dispatch_message(new_request(3, 'skills/list', ListSkillsParams{
		cursor: first.next_cursor
	}).encode(), stdio_session_id, .stdio)!
	second := decode_response(second_dispatch.response)!.decode_result[ListSkillsResult]()!
	assert second.skills.len == 51 - default_list_page_size
	assert second.next_cursor == ''
	assert second.skills[0].uri == 'skill://page-skill-50/SKILL.md'
}

fn test_skills_get_unknown_uri_is_invalid_params() {
	mut server := new_server(
		name:          'skills-server'
		version:       '1.0.0'
		enable_skills: true
	)
	skills_register_demo(mut server)!
	skills_initialize(mut server)!

	unknown_dispatch := server.dispatch_message(new_request(2, 'skills/get', GetSkillParams{
		uri: 'skill://missing/SKILL.md'
	}).encode(), stdio_session_id, .stdio)!
	unknown := decode_response(unknown_dispatch.response)!
	assert unknown.error.code == invalid_params.code
	assert unknown.error.code == -32602
	assert unknown.error.message.contains('skill://missing/SKILL.md')
}

fn test_skills_dynamic_resources_and_handler_reads() {
	mut server := new_server(
		name:          'skills-server'
		version:       '1.0.0'
		enable_skills: true
	)
	skills_register_demo(mut server)!
	skills_initialize(mut server)!

	get_dispatch := server.dispatch_message(new_request(2, 'skills/get', GetSkillParams{
		uri: 'skill://demo/SKILL.md'
	}).encode(), stdio_session_id, .stdio)!
	get_result := decode_response(get_dispatch.response)!.decode_result[GetSkillResult]()!
	assert get_result.skill.is_dynamic()
	assert get_result.skill.resources_array() == none

	read_dispatch := server.dispatch_message(new_request(3, 'resources/read', ReadResourceParams{
		uri: 'skill://demo/anything.md'
	}).encode(), stdio_session_id, .stdio)!
	read_result := decode_response(read_dispatch.response)!.decode_result[ReadResourceResult]()!
	assert read_result.contents[0].text == 'served skill://demo/anything.md'
}

fn test_skills_2026_results_carry_result_type_and_cache_fields() {
	dir := skills_create_fixture()!
	defer {
		os.rmdir_all(dir) or {}
	}
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	server.add_skill_dir('acme', dir)!

	list := skills_dispatch_2026(mut server, 1, 'skills/list', '')!
	assert list.error.code == 0
	assert list.result.contains('"skills":[')
	assert list.result.contains('"resultType":"complete"')
	assert list.result.contains('"ttlMs":300000')
	assert list.result.contains('"cacheScope":"private"')

	get := skills_dispatch_2026(mut server, 2, 'skills/get',
		'"uri":"skill://acme/pdf-processing/SKILL.md"')!
	assert get.error.code == 0
	assert get.result.contains('"skill":{')
	assert get.result.contains('"resultType":"complete"')
	assert get.result.contains('"ttlMs":300000')
	assert get.result.contains('"cacheScope":"private"')

	directory := skills_dispatch_2026(mut server, 3, 'resources/directory/read',
		'"uri":"skill://acme/pdf-processing"')!
	assert directory.error.code == 0
	assert directory.result.contains('"resources":[')
	assert directory.result.contains('"resultType":"complete"')
	assert directory.result.contains('"ttlMs":300000')
	assert directory.result.contains('"cacheScope":"private"')
}

fn test_skills_methods_require_enabling() {
	mut server := new_server(name: 'plain', version: '1.0.0')
	skills_initialize(mut server)!

	list := server.dispatch_message(new_request(2, 'skills/list', empty).encode(),
		stdio_session_id, .stdio)!
	assert decode_response(list.response)!.error.code == method_not_found.code

	directory := server.dispatch_message(new_request(3, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://demo'
		}).encode(), stdio_session_id, .stdio)!
	assert decode_response(directory.response)!.error.code == method_not_found.code
}

fn test_skill_resource_limits_are_enforced() {
	mut server := new_server(name: 'skills-server', version: '1.0.0', enable_skills: true)
	mut entries := []string{}
	for i in 0 .. max_skill_resources + 1 {
		entries << '{"uri":"skill://big/f${i}.txt","digest":"sha256:${'0'.repeat(64)}","size":1}'
	}
	mut rejected := false
	server.add_skill(Skill{
		uri:         'skill://big/SKILL.md'
		frontmatter: '{"name":"big","description":"d"}'
		resources:   '[${entries.join(',')}]'
	}, skills_test_handler) or { rejected = true }
	assert rejected

	mut oversized := false
	server.add_skill(Skill{
		uri:         'skill://huge/SKILL.md'
		frontmatter: '{"name":"huge","description":"d"}'
		resources:   '[{"uri":"skill://huge/big.bin","digest":"sha256:${'0'.repeat(64)}","size":${max_skill_bytes + 1}}]'
	}, skills_test_handler) or { oversized = true }
	assert oversized
}

// SkillsMockTransport is a scripted transport for client-side tests.
struct SkillsMockTransport {
mut:
	incoming []string
	sent     []string
}

fn (mut transport SkillsMockTransport) send(message string) ! {
	transport.sent << message
}

fn (mut transport SkillsMockTransport) receive() !string {
	if transport.incoming.len == 0 {
		return error('no messages queued in SkillsMockTransport')
	}
	message := transport.incoming[0]
	transport.incoming = transport.incoming[1..].clone()
	return message
}

fn (mut transport SkillsMockTransport) close() {}

fn skills_test_skill() Skill {
	return Skill{
		uri:         'skill://demo/SKILL.md'
		frontmatter: '{"name":"demo","description":"A demo skill"}'
		resources:   '"dynamic"'
	}
}

fn test_client_skill_helpers() {
	mut transport := &SkillsMockTransport{
		incoming: [
			// Capabilities are raw JSON on the wire, and json2 does not honor
			// `@[raw]` when encoding a struct, so the handshake frame is written
			// by hand the way a server writes it.
			'{"jsonrpc":"2.0","id":1,"result":{"protocolVersion":"${protocol_version}","capabilities":{"extensions":{"io.modelcontextprotocol/skills":{"directoryRead":true}}},"serverInfo":{"name":"mock-server","version":"1.0.0"}}}',
			new_response(2, ListSkillsResult{
				skills: [skills_test_skill()]
			}, ResponseError{}).encode(),
			new_response(3, GetSkillResult{
				skill: skills_test_skill()
			}, ResponseError{}).encode(),
			new_response(4, ReadResourceDirectoryResult{
				resources: [
					Resource{
						uri:       'skill://demo/references'
						name:      'references'
						mime_type: directory_mime_type
					},
				]
			}, ResponseError{}).encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{})
	client.initialize()!

	declared := client.extension(skills_extension) or { 'MISSING' }
	assert declared == '{"directoryRead":true}', 'unexpected extension capability: ${declared}'
	missing := client.extension('io.example/unknown')
	if _ := missing {
		assert false
	}

	list := client.list_skills()!
	assert list.skills.len == 1
	assert list.skills[0].uri == 'skill://demo/SKILL.md'
	assert decode_request(transport.sent[2])!.method == 'skills/list'

	get := client.get_skill('skill://demo/SKILL.md')!
	assert get.skill.uri == 'skill://demo/SKILL.md'
	assert decode_request(transport.sent[3])!.method == 'skills/get'

	directory := client.read_resource_directory('skill://demo')!
	assert directory.resources.len == 1
	assert directory.resources[0].mime_type == directory_mime_type
	assert decode_request(transport.sent[4])!.method == 'resources/directory/read'

	// 2026-07-28 discovery fills the same capabilities field as a handshake.
	mut stateless_transport := &SkillsMockTransport{
		incoming: [
			'{"jsonrpc":"2.0","id":1,"result":{"supportedVersions":["${protocol_version_2026_07_28}"],"capabilities":{"extensions":{"io.modelcontextprotocol/skills":{}}}}}',
		]
	}
	mut stateless_client := new_client(stateless_transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
	})
	stateless_client.initialize()!
	stateless_declared := stateless_client.extension(skills_extension) or { 'MISSING' }
	assert stateless_declared == '{}', 'unexpected discovery extension: ${stateless_declared}'
}

fn test_nested_skill_registrations_may_share_files() {
	parent := os.join_path(os.vtmp_dir(), 'mcp_nested_skill_${os.getpid()}')
	os.rmdir_all(parent) or {}
	defer {
		os.rmdir_all(parent) or {}
	}
	child := os.join_path(parent, 'child')
	os.mkdir_all(child)!
	os.write_file(os.join_path(parent, 'SKILL.md'),
		'---\nname: parent\ndescription: parent skill\n---\n')!
	os.write_file(os.join_path(parent, 'shared.txt'), 'shared\n')!
	os.write_file(os.join_path(child, 'SKILL.md'),
		'---\nname: child\ndescription: child skill\n---\n')!
	os.write_file(os.join_path(child, 'shared.txt'), 'shared\n')!
	mut server := new_server(
		name:          'skills-server'
		version:       '1.0.0'
		enable_skills: true
	)
	server.add_skill_dir('', parent)!
	// The prefix puts the child's files at the paths the parent already
	// projected; equal digests allow the overlap.
	server.add_skill_dir('parent', child)!
	skills_initialize(mut server)!
	list := server.dispatch_message(new_request(2, 'skills/list', empty).encode(),
		stdio_session_id, .stdio)!
	result := decode_response(list.response)!.decode_result[ListSkillsResult]()!
	assert result.skills.len == 2
}

fn test_empty_skill_directories_are_addressable() {
	dir := os.join_path(os.vtmp_dir(), 'mcp_empty_skill_${os.getpid()}')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}
	os.mkdir_all(os.join_path(dir, 'empty'))!
	os.write_file(os.join_path(dir, 'SKILL.md'),
		'---\nname: empty-skill\ndescription: has an empty directory\n---\n')!
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	server.add_skill_dir('', dir)!
	skills_initialize(mut server)!
	read := server.dispatch_message(new_request(2, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://empty-skill/empty'
		}).encode(), stdio_session_id, .stdio)!
	response := decode_response(read.response)!
	assert response.error.code == 0, 'an empty directory must be a directory resource'
	result := response.decode_result[ReadResourceDirectoryResult]()!
	assert result.resources.len == 0
}

fn test_skill_manifest_refreshes_after_disk_edit() {
	dir := skills_create_fixture()!
	defer {
		os.rmdir_all(dir) or {}
	}
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	server.add_skill_dir('', dir)!
	skills_initialize(mut server)!
	os.rmdir_all(os.join_path(dir, 'references', 'nested'))!
	os.write_file(os.join_path(dir, 'references', 'FORMS.md'), '# Changed\n')!
	os.write_file(os.join_path(dir, 'references', 'new.md'), '# New\n')!
	get := server.dispatch_message(new_request(2, 'skills/get', GetSkillParams{
		uri: 'skill://pdf-processing/SKILL.md'
	}).encode(), stdio_session_id, .stdio)!
	result := decode_response(get.response)!.decode_result[GetSkillResult]()!
	resources := result.skill.resources_array() or { panic('resources must be the array form') }
	mut changed := false
	mut added := false
	for resource in resources {
		if resource.uri == 'skill://pdf-processing/references/FORMS.md' {
			changed = resource.digest == 'sha256:${sha256.hexhash('# Changed\n')}'
		}
		if resource.uri == 'skill://pdf-processing/references/new.md' {
			added = true
		}
	}
	assert changed, 'an edited file kept its old digest'
	assert added, 'a new file was not discovered'
	read := server.dispatch_message(new_request(3, 'resources/read', ReadResourceParams{
		uri: 'skill://pdf-processing/references/FORMS.md'
	}).encode(), stdio_session_id, .stdio)!
	read_result := decode_response(read.response)!.decode_result[ReadResourceResult]()!
	assert read_result.contents[0].text == '# Changed\n'
	removed := server.dispatch_message(new_request(4, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://pdf-processing/references/nested'
		}).encode(), stdio_session_id, .stdio)!
	assert decode_response(removed.response)!.error.code == invalid_params.code
	assert 'skill://pdf-processing/references' in server.skill_dirs
}

fn test_extension_is_not_advertised_for_directory_reads_alone() {
	mut server := new_server(
		name:                  'directory-only'
		version:               '1.0.0'
		enable_directory_read: true
	)
	discover := skills_dispatch_2026(mut server, 2, 'server/discover', '')!
	assert !discover.result.contains('io.modelcontextprotocol/skills'), discover.result
}

// ClosedStdin is an input that is already at end of file.
struct ClosedStdin {}

fn (mut r ClosedStdin) read(mut _buf []u8) !int {
	return io.Eof{}
}

// test_serve_stdio_transport_compiles_after_monomorphize serves an empty input through
// the transport serve_stdio uses. The regression is a compile-time crash in the scoped
// monomorphize pass, reached from this function's callees.
fn test_serve_stdio_transport_compiles_after_monomorphize() {
	mut server := new_server(
		name:    'graphify'
		version: '0.0.1'
	)
	mut reader := ClosedStdin{}
	mut writer := strings.new_builder(0)
	server.serve_stdio_transport(mut reader, mut writer, stdio_session_id, .stdio) or {
		assert false, 'serve_stdio_transport failed: ${err}'
		return
	}
	assert writer.len == 0
}

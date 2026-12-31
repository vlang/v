module main

import json2 as json
import mcp
import mcp.vfs
import os
import time

// The mount commands parse a server selection out of the same flags, so the
// parser is tested on its own: a live server is not needed to see where an
// argument lands.

const fs_probe = '--vmcp-test-fs-serve'
const stdio_review_probe = '--vmcp-test-stdio-serve'

// Run the requested server in a child copy of this test executable.
fn testsuite_begin() {
	if os.args.len > 1 && os.args[1] == fs_probe {
		fs_command(os.args[2..])
		exit(0)
	}
	if os.args.len > 1 && os.args[1] == stdio_review_probe {
		serve(os.args[2..])
		exit(0)
	}
}

fn test_parse_target_http_flags() {
	target := parse_target(['--http', 'https://example.com/mcp', '--name', 'docs', '--resource',
		'file://a', '--bearer-token-env', 'TOKEN', 'extra'])
	assert target.spec.uri == 'https://example.com/mcp'
	assert target.spec.name == 'docs'
	assert target.spec.resources == ['file://a']
	assert target.spec.bearer_token_env == 'TOKEN'
	assert target.rest == ['extra']
}

fn test_parse_target_stdio_keeps_the_rest_for_the_command() {
	target := parse_target(['resources/x', '--stdio', '--', 'npx', '-y', 'server', '--flag'])
	assert target.spec.uri == 'stdio://'
	assert target.spec.command == ['npx', '-y', 'server', '--flag']
	// Everything before `--stdio --` is left for the command's own options.
	assert target.rest == ['resources/x']
}

fn test_parse_target_without_a_server() {
	target := parse_target(['a'])
	assert target.spec.uri == ''
	assert target.spec.command == []
	assert target.rest == ['a']
}

fn test_mount_reads_and_calls_a_stdio_server() {
	root := os.join_path(os.vtmp_dir(), 'v_mcp_mount_roundtrip_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'hello.txt'), 'hello mcpfs')!
	spec := vfs.ServerSpec{
		uri:     'stdio://'
		command: [os.executable(), fs_probe, '--root', root]
	}
	mounted, _ := vfs.connect([spec], vfs.Config{})!
	defer {
		mounted.close()
	}
	// Search finds the projected path, so the test does not have to know how the
	// temp directory's real path is spelled on this machine.
	hits := mounted.search('hello', vfs.SearchFilter{})
	assert hits.len > 0, 'hello.txt was not projected'
	path := hits[0].path
	assert mounted.read_file(path)! == 'hello mcpfs'.bytes()

	arguments := json.decode[map[string]json.Any]('{"path":"hello.txt"}')!
	output := mounted.invoke('tools/read_file', arguments)!
	assert output.bytes.bytestr().contains('hello mcpfs'), output.bytes.bytestr()
}

fn test_run_receives_stdin_eof_without_hanging_the_mcp_server() {
	root := os.join_path(os.vtmp_dir(), 'mcp stdin EOF review ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'module main\nimport os\nfn main() {\n\tprintln("read: " + os.input(""))\n}\n')!
	input := os.join_path(root, 'requests.jsonl')
	os.write_file(input, '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${mcp.protocol_version}","capabilities":{},"clientInfo":{"name":"stdin-eof-test","version":"1"}}}\n' +
		'{"jsonrpc":"2.0","method":"notifications/initialized"}\n' +
		'{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"v_run","arguments":{"target":"main.v"}}}\n')!
	mut process := os.new_process(os.executable())
	process.set_args([stdio_review_probe, '--root', root])
	mut environment := os.environ()
	environment['VEXE'] = @VEXE
	process.set_environment(environment)
	process.set_redirect_stdio_merged()
	process.set_stdin_path(input)
	process.use_pgroup = true
	process.run()
	watch := time.new_stopwatch()
	mut timed_out := false
	for process.is_alive() {
		if watch.elapsed() > 30 * time.second {
			timed_out = true
			process.signal_pgkill()
			break
		}
		time.sleep(10 * time.millisecond)
	}
	process.wait()
	if timed_out {
		process.close()
		assert false, 'stdin read hung for 30 seconds'
		return
	}
	output := process.stdout_slurp()
	exit_code := process.code
	process.close()
	assert exit_code == 0, output
	mut received := false
	for line in output.trim_space().split_into_lines() {
		response := json.decode[map[string]json.Any](line, strict: true)!
		if response['id']!.int() != 2 { continue }
		received = true
		result := response['result']!.as_map()
		content := result['content']!.as_array()[0].as_map()
		payload := json.decode[map[string]json.Any](content['text']!.str(), strict: true)!
		assert payload['exit_code']!.int() == 0, line
		assert payload['output']!.str() == 'read: <EOF>', line
	}
	assert received, output
}

fn test_help_resource_template_topics_can_be_read_over_stdio() {
	root := os.join_path(os.vtmp_dir(), 'mcp help resources review ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	topics := ['default', 'test', 'fmt', 'build-c', 'install']
	help_paths := os.walk_ext(os.join_path(@VEXEROOT, 'vlib', 'v', 'help'), '.txt')
	mut expected_text := map[string]string{}
	for topic in topics {
		path := help_paths.filter(os.file_name(it) == '${topic}.txt')[0]
		expected_text[topic] = os.read_file(path)!
	}
	mut requests := '{"jsonrpc":"2.0","id":2,"method":"resources/list"}\n' +
		'{"jsonrpc":"2.0","id":3,"method":"resources/templates/list"}\n'
	for i, topic in topics {
		requests += '{"jsonrpc":"2.0","id":${i + 4},"method":"resources/read","params":{"uri":"v://help/${topic}"}}\n'
	}
	requests += '{"jsonrpc":"2.0","id":99,"method":"resources/read","params":{"uri":"v://help/../../outside"}}\n'
	for read_only in [false, true] {
		mut output := run_help_resource_requests(root, requests, read_only, []string{})!
		mut listed := []string{}
		mut cursors := []string{}
		mut cursor := ''
		mut received := []int{}
		// Help topics span multiple pages; follow the server's opaque cursor.
		for {
			for line in output.trim_space().split_into_lines() {
				response := json.decode[map[string]json.Any](line, strict: true)!
				id := response['id']!.int()
				received << id
				if id == 99 {
					assert 'error' in response, line
					continue
				}
				result := response['result']!.as_map()
				if id == 2 {
					for resource in result['resources']!.as_array() {
						listed << resource.as_map()['uri']!.str()
					}
					cursor = if next := result['nextCursor'] { next.str() } else { '' }
				} else if id == 3 {
					templates := result['resourceTemplates']!.as_array()
					assert templates.any(it.as_map()['uriTemplate']!.str() == 'v://help/{topic}'), line
				} else if id >= 4 && id < 4 + topics.len {
					contents := result['contents']!.as_array()
					assert contents.len == 1, line
					content := contents[0].as_map()
					topic := topics[id - 4]
					assert content['uri']!.str() == 'v://help/${topic}', line
					assert content['text']!.str() == expected_text[topic], line
				}
			}
			if cursor == '' { break }
			assert cursor !in cursors, 'resource pagination repeated cursor ${cursor}'
			cursors << cursor
			output = run_help_resource_requests(root,
				'{"jsonrpc":"2.0","id":2,"method":"resources/list","params":{"cursor":${json.encode(cursor)}}}\n',
				read_only, []string{})!
		}
		for topic in topics {
			assert 'v://help/${topic}' in listed, listed.str()
		}
		for id in [2, 3, 4, 5, 6, 7, 8, 99] {
			assert id in received, output
		}
	}
}

fn test_selected_resources_expose_only_the_selection() {
	root := os.join_path(os.vtmp_dir(), 'mcp selected resources review ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	extra := ['--resource', 'v://version', '--resource', 'v://help/test']
	requests := '{"jsonrpc":"2.0","id":2,"method":"resources/templates/list"}\n' +
		'{"jsonrpc":"2.0","id":3,"method":"resources/read","params":{"uri":"v://version"}}\n' +
		'{"jsonrpc":"2.0","id":4,"method":"resources/read","params":{"uri":"v://help/test"}}\n' +
		'{"jsonrpc":"2.0","id":5,"method":"resources/read","params":{"uri":"v://help/fmt"}}\n'
	output := run_help_resource_requests(root, requests, false, extra)!
	mut received := []int{}
	for line in output.trim_space().split_into_lines() {
		response := json.decode[map[string]json.Any](line, strict: true)!
		id := response['id']!.int()
		received << id
		if id == 5 {
			assert 'error' in response, line
			continue
		}
		result := response['result']!.as_map()
		if id == 2 {
			templates := result['resourceTemplates']!.as_array()
			assert templates.any(it.as_map()['uriTemplate']!.str() == 'v://help/{topic}'), line
		} else if id == 3 {
			contents := result['contents']!.as_array()
			assert contents.len == 1, line
			assert contents[0].as_map()['text']!.str().len > 0, line
		} else if id == 4 {
			contents := result['contents']!.as_array()
			assert contents.len == 1, line
			assert contents[0].as_map()['uri']!.str() == 'v://help/test', line
		}
	}
	for id in [2, 3, 4, 5] {
		assert id in received, output
	}
	listed := list_all_resource_uris(root, extra)!
	assert 'v://version' in listed, listed.str()
	assert 'v://help/test' in listed, listed.str()
	assert 'v://help/fmt' !in listed, listed.str()
}

fn test_no_resources_leaves_only_skill_resources() {
	root := os.join_path(os.vtmp_dir(), 'mcp no resources review ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	extra := ['--no-resources']
	requests := '{"jsonrpc":"2.0","id":2,"method":"resources/templates/list"}\n' +
		'{"jsonrpc":"2.0","id":3,"method":"resources/read","params":{"uri":"v://help/test"}}\n'
	output := run_help_resource_requests(root, requests, false, extra)!
	mut received := []int{}
	for line in output.trim_space().split_into_lines() {
		response := json.decode[map[string]json.Any](line, strict: true)!
		id := response['id']!.int()
		received << id
		if id == 3 {
			assert 'error' in response, line
			continue
		}
		if id == 2 {
			templates := response['result']!.as_map()['resourceTemplates']!.as_array()
			assert !templates.any(it.as_map()['uriTemplate']!.str() == 'v://help/{topic}'), line
		}
	}
	for id in [2, 3] {
		assert id in received, output
	}
	listed := list_all_resource_uris(root, extra)!
	for uri in listed {
		assert !uri.starts_with('v://'), '${uri} was listed with --no-resources: ${listed.str()}'
	}
	assert listed.any(it.starts_with('skill://')), 'no skill resource was listed: ' + listed.str()
}

fn test_project_docs_are_listed_and_read() {
	root := os.join_path(os.vtmp_dir(), 'mcp project docs review ${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'docs', 'sub'))!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'README.md'), '# readme')!
	os.write_file(os.join_path(root, 'docs', 'a.md'), '# A')!
	os.write_file(os.join_path(root, 'docs', 'sub', 'b.md'), '# B')!
	os.write_file(os.join_path(root, 'docs', '.hidden.md'), '# hidden')!
	extra := ['--docs', 'docs/**/*.md']
	requests := '{"jsonrpc":"2.0","id":2,"method":"resources/read","params":{"uri":"v://project/docs/a.md"}}\n' +
		'{"jsonrpc":"2.0","id":3,"method":"resources/read","params":{"uri":"v://project/README.md"}}\n' +
		'{"jsonrpc":"2.0","id":4,"method":"resources/read","params":{"uri":"v://project/docs/../../outside.md"}}\n'
	output := run_help_resource_requests(root, requests, false, extra)!
	mut received := []int{}
	for line in output.trim_space().split_into_lines() {
		response := json.decode[map[string]json.Any](line, strict: true)!
		id := response['id']!.int()
		received << id
		if id == 2 {
			contents := response['result']!.as_map()['contents']!.as_array()
			assert contents.len == 1, line
			assert contents[0].as_map()['uri']!.str() == 'v://project/docs/a.md', line
			assert contents[0].as_map()['text']!.str() == '# A', line
		} else if id != 1 {
			assert 'error' in response, line
		}
	}
	for id in [2, 3, 4] {
		assert id in received, output
	}
	listed := list_all_resource_uris(root, extra)!
	mut project := listed.filter(it.starts_with('v://project/'))
	project.sort()
	assert project == ['v://project/docs/a.md', 'v://project/docs/sub/b.md'], project.str()
}

fn test_help_template_absent_when_no_help_topic_is_exposed() {
	root := os.join_path(os.vtmp_dir(), 'mcp no help template review ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	output := run_help_resource_requests(root,
		'{"jsonrpc":"2.0","id":2,"method":"resources/templates/list"}\n', false,
		['--resource', 'v://version'])!
	mut received := false
	for line in output.trim_space().split_into_lines() {
		response := json.decode[map[string]json.Any](line, strict: true)!
		if response['id']!.int() != 2 {
			continue
		}
		received = true
		templates := response['result']!.as_map()['resourceTemplates']!.as_array()
		assert !templates.any(it.as_map()['uriTemplate']!.str() == 'v://help/{topic}'), line
	}
	assert received, output
}

fn run_help_resource_requests(root string, requests string, read_only bool,
	extra_args []string) !string {
	input := os.join_path(root, 'requests.jsonl')
	os.write_file(input, '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${mcp.protocol_version}","capabilities":{},"clientInfo":{"name":"help-resource-test","version":"1"}}}\n' +
		'{"jsonrpc":"2.0","method":"notifications/initialized"}\n' + requests)!
	mut args := [stdio_review_probe, '--root', root]
	if read_only { args << '--read-only' }
	args << extra_args
	mut process := os.new_process(os.executable())
	process.set_args(args)
	process.set_redirect_stdio_merged()
	process.set_stdin_path(input)
	process.run()
	output := process.stdout_slurp()
	process.wait()
	code := process.code
	process.close()
	assert code == 0, output
	return output
}

// list_all_resource_uris runs `resources/list` page by page and returns every
// listed resource URI.
fn list_all_resource_uris(root string, extra_args []string) ![]string {
	mut listed := []string{}
	mut cursors := []string{}
	mut cursor := ''
	for {
		params := if cursor == '' { '' } else { ',"params":{"cursor":${json.encode(cursor)}}' }
		output := run_help_resource_requests(root,
			'{"jsonrpc":"2.0","id":2,"method":"resources/list"${params}}\n', false, extra_args)!
		mut next := ''
		for line in output.trim_space().split_into_lines() {
			response := json.decode[map[string]json.Any](line, strict: true)!
			if response['id']!.int() != 2 {
				continue
			}
			result := response['result']!.as_map()
			for resource in result['resources']!.as_array() {
				listed << resource.as_map()['uri']!.str()
			}
			next = if value := result['nextCursor'] { value.str() } else { '' }
		}
		if next == '' {
			break
		}
		assert next !in cursors, 'resource pagination repeated cursor ${next}'
		cursors << next
		cursor = next
	}
	return listed
}

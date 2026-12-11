module main

import json2 as json
import mcp.vfs
import os

// The mount commands parse a server selection out of the same flags, so the
// parser is tested on its own: a live server is not needed to see where an
// argument lands.

const fs_probe = '--vmcp-test-fs-serve'

// testsuite_begin turns this test binary into a stdio filesystem server when it
// is started with the probe flag, so the round-trip test below has a real peer
// without shelling out to the `v` compiler.
fn testsuite_begin() {
	if os.args.len > 1 && os.args[1] == fs_probe {
		fs_command(os.args[2..])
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

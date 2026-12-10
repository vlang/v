// `v mcp mount` and its query commands: an MCP server as a local filesystem.
//
// Every command connects to one server for the length of one invocation. There
// is no daemon: `mount` mirrors the namespace into a directory, while `ls`,
// `cat`, `search` and `call` query the live catalog and exit. The filesystem
// logic lives in `mcp.vfs`; this file parses the target and prints results.
module main

import json2 as json
import mcp.vfs

// mount_usage documents the mount family of commands.
const mount_usage = 'Usage: v mcp mount [--dir DIR] [--refresh] (--http URL | --stdio -- CMD ARGS...)\n' +
	'       v mcp ls [PATH] (--http URL | --stdio -- CMD ARGS...)\n' +
	'       v mcp cat PATH (--http URL | --stdio -- CMD ARGS...)\n' +
	'       v mcp search QUERY [--tools] [--resources] [--skills] (--http URL | --stdio -- CMD ARGS...)\n' +
	'       v mcp call --tool TOOL [--json JSON | --arg KEY=VALUE]... (--http URL | --stdio -- CMD ARGS...)\n' +
	'\n' +
	'Server selection (shared by every command):\n' +
	'  --http <url>             connect to a Streamable HTTP endpoint\n' +
	'  --stdio -- <cmd ...>     launch a stdio server; put all client arguments before this\n' +
	'  --name <name>            server name, used when several servers are mounted\n' +
	'  --resource <uri>         add a concrete resource URI to the catalog\n' +
	'  --bearer-token-env <var>  read the HTTP bearer token from <var>\n' +
	'\n' +
	'mount options:\n' +
	'  --dir <dir>   target directory (default: .mcpfs)\n' +
	'  --refresh     drop cached resource bytes before mirroring\n'

// Target is one parsed server selection plus the positional arguments that
// were not part of it.
struct Target {
	spec vfs.ServerSpec
	rest []string
}

// parse_target reads the server-selection flags out of `args`. `--stdio --`
// consumes everything after it, so all client options and paths must precede it.
fn parse_target(args []string) Target {
	mut uri := ''
	mut name := ''
	mut resources := []string{}
	mut bearer := ''
	mut command := []string{}
	mut rest := []string{}
	mut i := 0
	for i < args.len {
		match args[i] {
			'--http' {
				i++
				if i >= args.len {
					fail('--http needs a URL')
				}
				uri = args[i]
			}
			'--name' {
				i++
				if i >= args.len {
					fail('--name needs a value')
				}
				name = args[i]
			}
			'--resource' {
				i++
				if i >= args.len {
					fail('--resource needs a URI')
				}
				resources << args[i]
			}
			'--bearer-token-env' {
				i++
				if i >= args.len {
					fail('--bearer-token-env needs a variable name')
				}
				bearer = args[i]
			}
			'--stdio' {
				if i + 2 >= args.len || args[i + 1] != '--' {
					fail('--stdio takes the server command after --')
				}
				uri = 'stdio://'
				command = args[i + 2..].clone()
				return Target{
					spec: vfs.ServerSpec{
						uri:              uri
						name:             name
						resources:        resources
						bearer_token_env: bearer
						command:          command
					}
					rest: rest
				}
			}
			else {
				rest << args[i]
			}
		}
		i++
	}
	return Target{
		spec: vfs.ServerSpec{
			uri:              uri
			name:             name
			resources:        resources
			bearer_token_env: bearer
			command:          command
		}
		rest: rest
	}
}

// mount_vfs connects the selected server and returns the mounted namespace.
// The connection stays open until `Vfs.close` is called.
fn mount_vfs(spec vfs.ServerSpec) !&vfs.Vfs {
	if spec.uri == '' && spec.command.len == 0 {
		return error('name a server with --http URL or --stdio -- CMD')
	}
	mounted, _ := vfs.connect([spec], vfs.Config{})!
	return mounted
}

// mount_command runs `v mcp mount`: mirror a server into a directory.
fn mount_command(args []string) {
	target := parse_target(args)
	mut dir := '.mcpfs'
	mut refresh := false
	mut i := 0
	for i < target.rest.len {
		match target.rest[i] {
			'--dir' {
				i++
				if i >= target.rest.len {
					fail('--dir needs a directory')
				}
				dir = target.rest[i]
			}
			'--refresh' {
				refresh = true
			}
			'-h', '--help' {
				print(mount_usage)
				return
			}
			else {
				fail('unknown option `${target.rest[i]}`')
			}
		}
		i++
	}
	mounted := mount_vfs(target.spec) or { fail(err.msg()) }
	defer {
		mounted.close()
	}
	report := mounted.materialize(dir, vfs.MaterializeOptions{
		refresh: refresh
	}) or { fail(err.msg()) }
	println('${report.files} files, ${report.directories} directories, ${report.bytes} bytes in `${dir}`')
	if report.skipped.len > 0 {
		eprintln('skipped ${report.skipped.len}: ${report.skipped.join(', ')}')
	}
}

// ls_command runs `v mcp ls`: list a directory of the mounted namespace.
fn ls_command(args []string) {
	target := parse_target(args)
	mut path := '.'
	for arg in target.rest {
		if arg.starts_with('-') {
			fail('unknown option `${arg}`')
		}
		path = arg
	}
	mounted := mount_vfs(target.spec) or { fail(err.msg()) }
	defer {
		mounted.close()
	}
	entries := mounted.read_dir(path) or { fail(err.msg()) }
	for entry in entries {
		marker := if entry.is_dir() { '/' } else { '' }
		println('${entry.name()}${marker}')
	}
}

// cat_command runs `v mcp cat`: print one file of the mounted namespace.
fn cat_command(args []string) {
	target := parse_target(args)
	mut path := ''
	mut i := 0
	for i < target.rest.len {
		match target.rest[i] {
			'--path' {
				i++
				if i >= target.rest.len {
					fail('--path needs a value')
				}
				path = target.rest[i]
			}
			else {
				if target.rest[i].starts_with('-') {
					fail('unknown option `${target.rest[i]}`')
				}
				if path != '' {
					fail('cat takes one PATH')
				}
				path = target.rest[i]
			}
		}
		i++
	}
	if path == '' {
		fail('cat needs one PATH')
	}
	mounted := mount_vfs(target.spec) or { fail(err.msg()) }
	defer {
		mounted.close()
	}
	data := mounted.read_file(path) or { fail(err.msg()) }
	print(data.bytestr())
}

// search_command runs `v mcp search`: match a query against the catalog.
fn search_command(args []string) {
	target := parse_target(args)
	mut query := ''
	mut want_tools := false
	mut want_resources := false
	mut want_skills := false
	mut i := 0
	for i < target.rest.len {
		match target.rest[i] {
			'--tools' {
				want_tools = true
			}
			'--resources' {
				want_resources = true
			}
			'--skills' {
				want_skills = true
			}
			'--query' {
				i++
				if i >= target.rest.len {
					fail('--query needs a value')
				}
				if query != '' {
					fail('search takes one QUERY')
				}
				query = target.rest[i]
			}
			else {
				if target.rest[i].starts_with('-') {
					fail('unknown option `${target.rest[i]}`')
				}
				if query != '' {
					fail('search takes one QUERY')
				}
				query = target.rest[i]
			}
		}
		i++
	}
	if query == '' {
		fail('search needs a QUERY')
	}
	mounted := mount_vfs(target.spec) or { fail(err.msg()) }
	defer {
		mounted.close()
	}
	filter := vfs.SearchFilter{
		tools:     want_tools
		resources: want_resources
		skills:    want_skills
	}
	for hit in mounted.search(query, filter) {
		println(hit.path)
	}
}

// call_command runs `v mcp call`: invoke one tool of the mounted server.
fn call_command(args []string) {
	target := parse_target(args)
	mut name := ''
	mut json_text := ''
	mut fields := []string{}
	mut i := 0
	for i < target.rest.len {
		match target.rest[i] {
			'--tool' {
				i++
				if i >= target.rest.len {
					fail('--tool needs a tool name')
				}
				name = target.rest[i]
			}
			'--json' {
				i++
				if i >= target.rest.len {
					fail('--json needs a JSON object')
				}
				json_text = target.rest[i]
			}
			'--arg' {
				i++
				if i >= target.rest.len {
					fail('--arg needs KEY=VALUE')
				}
				pair := target.rest[i]
				index := pair.index('=') or { fail('--arg needs KEY=VALUE, got `${pair}`') }
				fields << '${json.encode(pair[..index])}:${json.encode(pair[index + 1..])}'
			}
			else {
				fail('unknown option `${target.rest[i]}`')
			}
		}
		i++
	}
	if name == '' {
		fail('call needs --tool TOOL')
	}
	mut tool_args := map[string]json.Any{}
	if json_text != '' {
		tool_args = json.decode[map[string]json.Any](json_text) or {
			fail('--json is not a JSON object: ${err.msg()}')
		}
	} else if fields.len > 0 {
		tool_args = json.decode[map[string]json.Any]('{${fields.join(',')}}') or {
			fail('arguments could not be encoded: ${err.msg()}')
		}
	}
	mounted := mount_vfs(target.spec) or { fail(err.msg()) }
	defer {
		mounted.close()
	}
	output := mounted.invoke('tools/${vfs.encode_component(name)}', tool_args) or {
		fail(err.msg())
	}
	print(output.bytes.bytestr())
	if output.bytes.len == 0 || output.bytes[output.bytes.len - 1] != `\n` {
		println('')
	}
	if output.status == .error {
		exit(1)
	}
}

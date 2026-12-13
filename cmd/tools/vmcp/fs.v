// `v mcp fs` serves a directory over MCP as tools and resources.
//
// It is the filesystem provider from `mcp.filesystem` behind a command line:
// any directory can be exposed to an agent, not only a V project, and the
// provider confines every request to that directory.
module main

import mcp
import mcp.filesystem
import os

// fs_usage documents `v mcp fs`.
const fs_usage = 'Usage: v mcp fs [options]\n' +
	'\n' +
	'Options:\n' +
	'  --root <dir>   serve <dir> (default: cwd)\n' +
	'  --http <addr>  serve over Streamable HTTP instead of stdio\n' +
	'  --read-write   register the tools that change files (default: read-only)\n' +
	'  -h, --help     show this help and exit\n'

// fs_command runs `v mcp fs` with the options in `args`.
fn fs_command(args []string) {
	mut http_addr := ''
	mut root := os.getwd()
	mut read_only := true
	mut i := 0
	for i < args.len {
		match args[i] {
			'--http' {
				i++
				if i >= args.len {
					fail('--http needs an address, for example 127.0.0.1:8080')
				}
				http_addr = args[i]
			}
			'--root' {
				i++
				if i >= args.len {
					fail('--root needs a directory')
				}
				root = args[i]
			}
			'--read-write' {
				read_only = false
			}
			'-h', '--help' {
				print(fs_usage)
				return
			}
			else {
				fail('unknown option `${args[i]}`')
			}
		}
		i++
	}
	mut provider := filesystem.new(filesystem.Config{
		root:      root
		read_only: read_only
	}) or { fail(err.msg()) }
	mut server := mcp.new_server(mcp.ServerConfig{
		name:           'v.filesystem'
		version:        server_version
		title:          'V filesystem'
		description:    'A directory tree served as MCP tools and resources.'
		enable_logging: false
	})
	provider.register(mut server) or { fail(err.msg()) }
	if http_addr != '' {
		eprintln('v mcp fs serving on http://${http_addr}/mcp')
		server.serve_http(http_addr) or { fail(err.msg()) }
	} else {
		server.serve_stdio() or { fail(err.msg()) }
	}
}

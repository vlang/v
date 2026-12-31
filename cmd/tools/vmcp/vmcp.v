// `v mcp` is the Model Context Protocol server for the V compiler.
//
// It gives a coding agent the compiler's own view of a V project: what the code
// declares, what does not compile, what a symbol refers to, and the bundled
// skills that describe the language. Everything that can be answered from the
// AST is answered in process, so no compiler run is needed for a question about
// one file; only the tools that genuinely compile or run code start the
// compiler.
//
// Usage:
//   v mcp serve                     serve over stdio (what an MCP client launches)
//   v mcp serve --http 127.0.0.1:0  serve over Streamable HTTP
//   v mcp serve --root DIR          resolve relative paths against DIR
//   v mcp serve --read-only         register no tool that writes a file
//   v mcp serve --resource SPEC     expose only the matching built-in resources
//   v mcp serve --docs SPEC         expose workspace documents as resources
//   v mcp serve --instructions      print the model instructions and exit
//   v mcp tools                     list the tools this server exposes
module main

// Winsock, for the `--http` transport.
//
// `vlib/net` asks for this itself through `#flag -lws2_32` in
// `net_windows.c.v`, but a `#flag` that comes from an imported module is emitted
// on the link line *before* the object files, and GNU ld only pulls symbols out of
// an archive for the objects it has already seen. Winsock's import library is
// therefore never searched for the objects that actually call into it, and the
// link fails with `undefined reference to __imp_getsockopt`.
//
// A `#flag` in the main module is emitted after the objects instead, which is what
// GNU ld needs. Repeating it here is therefore what makes this tool linkable with
// `-cc gcc` on Windows, rather than requiring every caller to pass
// `-cflags -lws2_32`.
// Upstream report: https://github.com/vlang/v/issues/29293
#flag windows -lws2_32

import mcp
import os

const usage = 'Usage: v mcp serve [options]\n' +
	'       v mcp fs [options]\n' +
	'       v mcp tools\n' +
	'       v mcp card [--url URL | --public-url URL]\n' +
	'       v mcp mount|ls|cat|search|call [options] (--http URL | --stdio -- CMD ARGS...)\n' +
	'       v mcp install [client] [--project] [--print]\n' +
	'       v mcp uninstall [client|--all] [--project]\n' +
	'\n' +
	'Options:\n' +
	'  --http <addr>    serve over Streamable HTTP instead of stdio\n' +
	'  --root <dir>     resolve relative paths against <dir> (default: cwd)\n' +
	'  --protocol-version <rev>\n' +
	'                   preferred revision: 2026-07-28 or 2025-11-25 (default)\n' +
	'  --public-url <url>\n' +
	"                   publish this server's Server Card at <url>/mcp/server-card\n" +
	'  --read-only      register no tool that writes a file\n' +
	'  --compact        expose only v_check and v_stdlib_doc\n' +
	'  --resource <spec>\n' +
	'                   expose only the built-in resources matching <spec>, a URI\n' +
	'                   glob (repeatable). A bare name means v://help/<name>;\n' +
	'                   `all` and `none` select everything or nothing. Default:\n' +
	'                   v://version, v://help/*, v://docs/language\n' +
	'  --no-resources   expose no document resources (same as --resource none)\n' +
	'  --docs <spec>    expose workspace documents matching <spec>, a file,\n' +
	'                   directory or glob relative to the root (repeatable)\n' +
	'  --instructions   print the model instructions and exit\n' +
	'  -h, --help       show this help and exit\n' +
	'\n' +
	'Mount commands read one MCP server as a filesystem; run\n' +
	'`v mcp mount --help` for their options.\n'

fn main() {
	// `v mcp ...` reaches this program as `argv = ['mcp', 'serve', ...]`, the same
	// shape every other `cmd/tools` program sees. A leading `--` is dropped so the
	// binary also works when run directly; later `--` tokens belong to a child
	// command (`--stdio -- CMD`) and are kept.
	raw := os.args[1..]
	passed := if raw.len > 0 && raw[0] == '--' { raw[1..] } else { raw }
	args := if passed.len > 0 && passed[0] == 'mcp' { passed[1..] } else { passed }
	if args.len == 0 || args[0] in ['-h', '--help', 'help'] {
		print(usage)
		exit(if args.len == 0 { 1 } else { 0 })
	}
	match args[0] {
		'serve' {
			serve(args[1..])
		}
		'fs' {
			fs_command(args[1..])
		}
		'mount' {
			mount_command(args[1..])
		}
		'ls' {
			ls_command(args[1..])
		}
		'cat' {
			cat_command(args[1..])
		}
		'search' {
			search_command(args[1..])
		}
		'call' {
			call_command(args[1..])
		}
		'tools' {
			list_tools()
		}
		'card' {
			card_command(args[1..])
		}
		'install' {
			install(args[1..])
		}
		'uninstall' {
			uninstall(args[1..])
		}
		else {
			eprintln('v mcp: unknown subcommand `${args[0]}`')
			eprint(usage)
			exit(1)
		}
	}
}

// serve runs the server with the options in `args`.
fn serve(args []string) {
	mut http_addr := ''
	mut root := os.getwd()
	mut read_only := false
	mut compact := false
	mut show_instructions := false
	mut protocol_version := ''
	mut public_url := ''
	mut resource_values := []string{}
	mut doc_values := []string{}
	mut no_resources := false
	mut i := 0
	for i < args.len {
		match args[i] {
			'--protocol-version' {
				i++
				if i >= args.len {
					fail('--protocol-version needs a revision, for example 2026-07-28')
				}
				protocol_version = args[i]
				if protocol_version !in [mcp.protocol_version_2025_11_25,
					mcp.protocol_version_2026_07_28] {
					fail('unsupported protocol version `${protocol_version}`; use ${mcp.protocol_version_2025_11_25} or ${mcp.protocol_version_2026_07_28}')
				}
			}
			'--public-url' {
				i++
				if i >= args.len || args[i].trim_space() == '' {
					fail('--public-url needs a URL')
				}
				public_url = args[i]
			}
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
			'--read-only' {
				read_only = true
			}
			'--compact' {
				compact = true
			}
			'--resource' {
				i++
				if i >= args.len {
					fail('--resource needs a URI pattern')
				}
				resource_values << args[i]
			}
			'--no-resources' {
				no_resources = true
			}
			'--docs' {
				i++
				if i >= args.len {
					fail('--docs needs a path or glob')
				}
				doc_values << args[i]
			}
			'--instructions' {
				show_instructions = true
			}
			else {
				fail('unknown option `${args[i]}`')
			}
		}
		i++
	}
	workspace := new_workspace(find_vroot(os.executable()) or { @VEXEROOT }, root, read_only)
	ws := Workspace{
		...workspace
		compact: compact
	}
	if show_instructions {
		print(instructions(ws))
		return
	}
	mut server := mcp.new_server(server_config(ws, protocol_version))
	if public_url != '' {
		if http_addr == '' {
			fail('--public-url requires --http')
		}
		card := card_for(public_url) or { fail(err.msg()) }
		server.set_server_card(card) or { fail(err.msg()) }
	}
	register_all(mut server, ws) or { fail(err.msg()) }
	selection := parse_resource_selection(resource_values, doc_values, no_resources) or {
		fail(err.msg())
	}
	register_selected_resources(mut server, ws, selection) or { fail(err.msg()) }
	if http_addr != '' {
		eprintln('v mcp serving on http://${http_addr}/mcp')
		server.serve_http(http_addr) or { fail(err.msg()) }
	} else {
		server.serve_stdio() or { fail(err.msg()) }
	}
}

// server_config describes this server in the MCP handshake.
//
// The instructions are what a client shows its model, so they are the same text
// `v mcp serve --instructions` prints.
fn server_config(ws &Workspace, protocol_version string) mcp.ServerConfig {
	preferred := if protocol_version != '' { protocol_version } else { mcp.protocol_version }
	return mcp.ServerConfig{
		name:                  server_name
		version:               server_version
		title:                 'V language server'
		description:           'The V compiler, exposed as tools: the AST, the declarations, the
diagnostics, the standard library documentation and the bundled agent skills.'
		website_url:           'https://vlang.io'
		instructions:          instructions(ws)
		protocol_version:      preferred
		enable_logging:        false
		enable_skills:         true
		enable_directory_read: true
	}
}

// list_tools prints the registered tools, for documentation and for a human
// checking what an agent will be able to do.
fn list_tools() {
	for spec in tool_specs() {
		println('${spec.tool.name}\t${spec.read_only()}\t${spec.tool.description.replace('\n', ' ')}')
	}
}

// card_command runs `v mcp card`: print this server's Server Card, or fetch
// the card a remote server publishes.
fn card_command(args []string) {
	mut public_url := ''
	mut fetch_url := ''
	mut i := 0
	for i < args.len {
		match args[i] {
			'--url' {
				i++
				if i >= args.len || args[i].trim_space() == '' {
					fail('--url needs a server URL')
				}
				fetch_url = args[i]
			}
			'--public-url' {
				i++
				if i >= args.len || args[i].trim_space() == '' {
					fail('--public-url needs a URL')
				}
				public_url = args[i]
			}
			else {
				fail('unknown option `${args[i]}`')
			}
		}
		i++
	}
	if fetch_url != '' {
		if public_url != '' {
			fail('use only one of --url and --public-url')
		}
		println(mcp.fetch_server_card(fetch_url) or { fail(err.msg()) })
		return
	}
	if public_url == '' {
		public_url = 'http://127.0.0.1:8080'
	}
	card := card_for(public_url) or { fail(err.msg()) }
	println(card.encode())
}

// card_for builds the Server Card this server publishes for `public_url`, the
// public base URL a client reaches it at.
fn card_for(public_url string) !mcp.ServerCard {
	if public_url.contains('?') || public_url.contains('#') || public_url.starts_with('{') {
		return error('--public-url must be an HTTP(S) base URL without a query or fragment')
	}
	card := mcp.ServerCard{
		schema:      mcp.server_card_schema_url
		name:        'io.vlang/v-mcp'
		version:     server_version
		description: 'The V compiler as MCP tools and resources.'
		title:       'V language server'
		website_url: 'https://vlang.io'
		remotes:     [
			mcp.ServerCardRemote{
				type_:                       'streamable-http'
				url:                         public_url.trim_right('/') + '/mcp'
				supported_protocol_versions: [mcp.protocol_version_2025_11_25,
					mcp.protocol_version_2026_07_28]
			},
		]
	}
	card.validate()!
	return card
}

// find_vroot walks up from an executable to the V source tree it belongs to.
fn find_vroot(exe_path string) ?string {
	mut dir := os.dir(os.real_path(exe_path))
	for dir.len > 0 {
		if os.is_file(os.join_path_single(dir, 'v.mod')) && os.is_dir(os.join_path(dir,
			'vlib', 'v'))
		{
			return dir
		}
		dir = os.parent_dir(dir)
	}
	return none
}

// fail reports a command line problem and exits.
@[noreturn]
fn fail(message string) {
	eprintln('v mcp: ${message}')
	eprint(usage)
	exit(1)
}

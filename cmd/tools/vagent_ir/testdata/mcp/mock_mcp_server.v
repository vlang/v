// A tiny MCP server used by vagent_ir_test. It speaks just enough of the
// protocol for the client handshake, tool discovery and one tool call.
module main

import json2
import os

fn main() {
	mut out := os.stdout()
	for {
		line := os.get_line()
		if line.trim_space() == '' {
			break
		}
		message := json2.decode[map[string]json2.Any](line) or { continue }
		method_any := message['method'] or { continue }
		if method_any !is string {
			continue
		}
		method := method_any as string
		id := message['id'] or { continue }
		match method {
			'initialize' {
				respond(mut out, id, '{"protocolVersion":"2025-06-18","capabilities":{},"serverInfo":{"name":"mock","version":"0.1"}}')
			}
			'tools/list' {
				respond(mut out, id, '{"tools":[{"name":"rewrite","description":"returns fixed residual code"}]}')
			}
			'tools/call' {
				// Only the matching numeric ID belongs to the pending call.
				out.writeln('{"jsonrpc":"2.0","method":"notifications/tools/list_changed"}')!
				out.writeln('{"jsonrpc":"2.0","id":0,"result":{}}')!
				out.writeln('{"jsonrpc":"2.0","id":"${id.str()}","result":{}}')!
				respond(mut out, id, '{"content":[{"type":"text","text":"module main\\n\\nfn main() {}\\n"}],"isError":false}')
			}
			else {}
		}
	}
}

fn respond(mut out os.File, id json2.Any, result string) {
	out.writeln('{"jsonrpc":"2.0","id":${json2.encode(id)},"result":${result}}') or { return }
	out.flush()
}

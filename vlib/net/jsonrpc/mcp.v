module jsonrpc

import io
import mcp
import strings

struct JsonrpcDummyRw {
mut:
	data []u8
}

fn (mut d JsonrpcDummyRw) read(mut buf []u8) !int {
	return io.Eof{}
}

fn (mut d JsonrpcDummyRw) write(buf []u8) !int {
	d.data << buf
	return buf.len
}

// register_mcp_tools exposes every method registered on `router` as an MCP tool.
//
// The original JSON-RPC handler is invoked with a synthetic request whose
// `params` are the tool arguments (as a raw JSON value), and its response is
// captured into the tool result. No input schema is inferred; callers that need
// one can register tools manually with mcp.Server.add_tool.
pub fn register_mcp_tools(mut server mcp.Server, router &Router, task_support string) ! {
	for method_name, h in router.methods {
		tool := mcp.Tool{
			name:         method_name
			description:  'JSON-RPC method ${method_name}'
			input_schema: '{"type":"object"}'
			execution:    mcp.ToolExecution{ task_support: task_support }
		}
		handler := fn [method_name, h] (ctx mcp.Context, arguments string) !mcp.ToolResult {
			mut sb := strings.new_builder(4096)
			mut dummy := JsonrpcDummyRw{}
			mut srv := Server{ handler: unsafe { nil }, stream: &dummy }
			mut rw := ResponseWriter{
				writer:   &dummy
				sb:       sb
				server:   &srv
				req_id:   '1'
				is_batch: true
			}
			req := Request{
				method: method_name
				params: if arguments.len > 0 { arguments } else { 'null' }
				id:     '1'
			}
			h(&req, mut rw)
			mut body := rw.sb.str()
			if body.ends_with(', ') {
				body = body[..body.len - 2]
			}
			if body.len == 0 {
				body = 'null'
			}
			return mcp.tool_text_result(body)
		}
		server.add_tool(tool, handler)!
	}
}
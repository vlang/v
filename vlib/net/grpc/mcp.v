module grpc

import encoding.base64
import json2
import mcp

// register_mcp_tool exposes one unary procedure of `svc` (identified by `path`) as an
// MCP tool. Because gRPC messages are protobuf-encoded, the tool takes a single
// base64-encoded request message in its `input` argument and returns the
// base64-encoded reply message. Callers that need typed JSON can register tools
// manually with mcp.Server.add_tool and their own converters.
pub fn register_mcp_tool(mut server mcp.Server, mut svc GrpcService, path string, name string, description string, input_schema string, task_support string) ! {
	schema := if input_schema != '' {
		input_schema
	} else {
		'{"type":"object","properties":{"input":{"type":"string","description":"base64-encoded request message"}},"required":["input"]}'
	}
	tool := mcp.Tool{
		name:         name
		description:  description
		input_schema: schema
		execution:    mcp.ToolExecution{ task_support: task_support }
	}
	handler := fn [mut svc, path] (ctx mcp.Context, arguments string) !mcp.ToolResult {
		parsed := json2.decode_standard[map[string]string](arguments, strict: true) or {
			return error('invalid tool arguments')
		}
		input_b64 := parsed['input'] or {
			return error('missing required argument `input`')
		}
		input_bytes := base64.decode_strict(input_b64)!
		mut grpc_ctx := ServerContext{}
		replies, found := svc.grpc_call(path, [input_bytes], mut grpc_ctx) or {
			return error(err.msg())
		}
		if !found {
			return error('no such procedure: ${path}')
		}
		if replies.len != 1 {
			return error('expected one unary reply, got ${replies.len}')
		}
		return mcp.tool_text_result(base64.encode(replies[0]))
	}
	server.add_tool(tool, handler)!
}

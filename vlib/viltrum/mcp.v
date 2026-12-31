module viltrum

import json2
import mcp
import strings

// McpTool marks a method on a viltrum controller as an MCP tool.
//
// Unlike veb, viltrum routes are registered with plain calls, so this attribute
// is applied to a method whose first parameter is `mut ctx viltrum.Ctx`. The
// route may still be registered separately as an HTTP handler; the method is
// invoked directly when the tool is called, with its non-context parameters
// bound from the tool arguments. Middleware does not run.
@[attribute]
pub struct McpTool {
pub:
	value            string = ''
	name             string = ''
	title            string = ''
	description      string = ''
	read_only_hint   bool   = false
	destructive_hint bool   = false
	idempotent_hint  bool   = false
	open_world_hint  bool   = false
	task_support     string = ''
	headers          string = ''
}

type McpArgument = McpNumber | []json2.Any | bool | json2.Null | map[string]json2.Any | string

struct McpNumber {
mut:
	raw string
}

fn (mut n McpNumber) from_json_number(raw string) ! {
	n.raw = raw
}

// register_mcp_tools exposes annotated controller methods and propagates handler errors.
pub fn register_mcp_tools[A, X](mut server mcp.Server, app &A) ! {
	$for method in A.methods {
		$for attr in method.attributes {
			$if attr is McpTool {
				mut header_map := map[string]string{}
				for pair in attr.headers.split(',') {
					parts := pair.trim_space().split(':')
					if parts.len == 2 {
						header_map[parts[0].trim_space()] = parts[1].trim_space()
					}
				}
				mut schema := strings.new_builder(128)
				schema.write_string('{"type":"object","properties":{')
				mut first := true
				$for param in method.params {
					$if param.typ !is $pointer {
						if !first {
							schema.write_string(',')
						}
						first = false
						schema.write_string('"')
						schema.write_string(param.name)
						schema.write_string('":')
						$if param.typ is string {
							schema.write_string('{"type":"string"')
						} $else $if param.typ is int {
							schema.write_string('{"type":"integer"')
						} $else $if param.typ is bool {
							schema.write_string('{"type":"boolean"')
						} $else {
							schema.write_string('{"type":"string"')
						}
						if h := header_map[param.name] {
							schema.write_string(',"x-mcp-header":"')
							schema.write_string(h)
							schema.write_string('"')
						}
						schema.write_string('}')
					}
				}
				schema.write_string('},"required":[')
				mut first_req := true
				$for param in method.params {
					$if param.typ !is $pointer {
						param_optional := typeof(param.typ).name.starts_with('?')
						if !param_optional {
							if !first_req {
								schema.write_string(',')
							}
							first_req = false
							schema.write_string('"')
							schema.write_string(param.name)
							schema.write_string('"')
						}
					}
				}
				schema.write_string(']}')
				tool_name := if attr.name != '' { attr.name } else { method.name }
				tool_description := if attr.description != '' {
					attr.description
				} else {
					attr.value
				}
				tool := mcp.Tool{
					name:         tool_name
					title:        attr.title
					description:  tool_description
					input_schema: schema.str()
					execution:    mcp.ToolExecution{ task_support: attr.task_support }
					annotations:  mcp.ToolAnnotations{
						title:            attr.title
						read_only_hint:   if attr.read_only_hint { true } else { none }
						destructive_hint: if attr.destructive_hint { true } else { none }
						idempotent_hint:  if attr.idempotent_hint { true } else { none }
						open_world_hint:  if attr.open_world_hint { true } else { none }
					}
				}
				handler := fn [app] [A, X](mcp_ctx mcp.Context, arguments string) !mcp.ToolResult {
					mut args := []string{}
					parsed := json2.decode_standard[map[string]McpArgument](arguments) or {
						return error('invalid tool arguments')
					}
					$for param in method.params {
						$if param.typ !is $pointer {
							param_optional := typeof(param.typ).name.starts_with('?')
							value := parsed[param.name] or {
								if param_optional {
									McpArgument(json2.Null{})
								} else {
									return error('missing required argument `${param.name}`')
								}
							}
							if value is json2.Null && param_optional && param.name !in parsed {
								$if param.typ is int {
									args << '0'
								} $else $if param.typ is bool {
									args << 'false'
								} $else {
									args << ''
								}
							} else {
								$if param.typ is int {
									if value !is McpNumber {
										return error('expected integer argument `${param.name}`')
									}
									number := json2.decode_standard[i64](value.raw) or {
										return error('expected integer argument `${param.name}`')
									}
									if number < min_int || number > max_int {
										return error('argument `${param.name}` is out of range')
									}
									args << number.str()
								} $else $if param.typ is bool {
									if value !is bool {
										return error('expected boolean argument `${param.name}`')
									}
									args << value.str()
								} $else {
									if value !is string {
										return error('expected string argument `${param.name}`')
									}
									args << value
								}
							}
						}
					}
					mut vctx := X{}
					vctx.capture = true
					$if method.args.len > 1 || (method.args.len == 1 && method.args[0].typ !is $pointer) {
						app.$method(mut vctx, ...args)!
					} $else {
						app.$method(mut vctx)!
					}
					result := mcp.tool_text_result(vctx.captured_body().bytestr())
					return mcp.ToolResult{
						...result
						is_error: vctx.status >= 400
					}
				}
				server.add_tool(tool, handler)!
			}
		}
	}
}

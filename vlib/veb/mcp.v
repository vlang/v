module veb

import json2
import mcp
import strings

// McpTool marks a veb route handler as an MCP tool.
//
// The route keeps serving HTTP; `register_mcp_tools` additionally exposes it
// as a tool on an `mcp.Server`. The tool name defaults to the handler name,
// the description to the positional `value` when `description` is empty, and
// the input schema to one property per non-context handler parameter, all
// required. Only handlers returning `veb.Result` or `!veb.Result` are
// registered. A hint set to `true` is advertised; `false` omits it, so an
// explicit `false` hint cannot be expressed.
//
// `headers` is a comma-separated list of `param:Header` pairs (e.g.
// "region:Region, priority:Priority"). Each listed parameter gets an
// `x-mcp-header` annotation in the generated input schema, so the MCP runtime
// mirrors the argument into the `Mcp-Param-{Header}` header (SEP-2243).
//
// `task_support` advertises MCP Tasks support: '', 'forbidden', 'optional' or 'required'.
//
// ```v
// @['/users/:id'; get; McpTool('Fetch a user by id', name: 'get_user')]
// pub fn (mut app App) user(mut ctx Context, id string) veb.Result {
// 	return ctx.json(User{id: id})
// }
// ```
@[attribute]
pub struct McpTool {
pub:
	// value is the positional description, used when `description` is empty.
	value            string = ''
	name             string = ''
	title            string = ''
	description      string = ''
	read_only_hint   bool   = false
	destructive_hint bool   = false
	idempotent_hint  bool   = false
	open_world_hint  bool   = false
	task_support     string = ''
	// headers maps a handler parameter name to an HTTP header name, written as
	// comma-separated `param:Header` pairs (e.g. "region:Region, priority:Priority").
	// The generated input schema annotates the corresponding property with
	// `x-mcp-header`, so the MCP runtime mirrors the argument into the
	// `Mcp-Param-{Header}` header (SEP-2243). An empty value (the default)
	// emits no annotations.
	headers string = ''
}

// Keep the original number token until binding so large integers never round through f64.
struct McpNumber {
mut:
	raw string
}

fn (mut n McpNumber) from_json_number(raw string) ! {
	n.raw = raw
}

type McpArgument = McpNumber | []json2.Any | bool | json2.Null | map[string]json2.Any | string

// register_mcp_tools exposes every route handler marked with @[McpTool] as a
// tool on `server`.
//
// The handler is invoked directly with a zero-value `X` context and the
// `tools/call` arguments bound to its non-context parameters by name, so veb
// middleware does not run. A handler response with status >= 400 is reported
// as `is_error`. `X` must embed `veb.Context`.
pub fn register_mcp_tools[A, X](mut server mcp.Server, app &A) ! {
	$for method in A.methods {
		$if method.return_type is Result || method.return_type is !Result {
			$for attr in method.attributes {
				$if attr is McpTool {
					// Parse the `headers` mapping (comma-separated `param:Header`
					// pairs) into a lookup table so each property can carry an
					// `x-mcp-header` annotation when applicable.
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
								// If an optional argument is missing, append a zero placeholder.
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
						mut veb_ctx := &X{}
						$if method.return_type is Result {
							$if method.args.len > 1 || (method.args.len == 1 && method.args[0].typ !is $pointer) {
								app.$method(mut veb_ctx, ...args)
							} $else {
								app.$method(mut veb_ctx)
							}
						} $else $if method.return_type is !Result {
							$if method.args.len > 1 || (method.args.len == 1 && method.args[0].typ !is $pointer) {
								app.$method(mut veb_ctx, ...args) or {
									if err is mcp.RunAsTask {
										return err
									}
									veb_ctx.error_with(err)
								}
							} $else {
								app.$method(mut veb_ctx) or {
									if err is mcp.RunAsTask {
										return err
									}
									veb_ctx.error_with(err)
								}
							}
						}
						mut result := mcp.tool_text_result(veb_ctx.res.body)
						if veb_ctx.res.status_code >= 400 {
							result.is_error = true
						}
						return result
					}
					server.add_tool(tool, handler)!
				}
			}
		} $else {
			$for attr in method.attributes {
				$if attr is McpTool {
					return error('method `${method.name}` is marked with @[McpTool] but does not return veb.Result or !veb.Result')
				}
			}
		}
	}
}

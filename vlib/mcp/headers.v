module mcp

import encoding.base64
import json2 as json
import math
import strconv

// header_base64_prefix and header_base64_suffix wrap a header value that the
// 2026-07-28 Streamable HTTP transport sends Base64-encoded: a value that is
// not plain ASCII, has leading or trailing whitespace, or looks like the
// sentinel itself. The markers are case-sensitive.
const header_base64_prefix = '=?base64?'
const header_base64_suffix = '?='

// encode_header_value renders `value` as an `Mcp-Name` or `Mcp-Param-*` header
// value: as is when it is plain ASCII, as `=?base64?...?=` otherwise.
fn encode_header_value(value string) string {
	if is_plain_header_value(value) {
		return value
	}
	return header_base64_prefix + base64.encode_str(value) + header_base64_suffix
}

// is_plain_header_value reports whether `value` can go in a header unencoded:
// only printable ASCII (0x20-0x7E), no leading or trailing space, and not
// shaped like the Base64 sentinel, which would make it ambiguous. The shape
// test is the spec's literal one, a value that starts with `=?base64?` and
// ends with `?=`, so `=?base64?=`, whose markers overlap, is encoded too.
fn is_plain_header_value(value string) bool {
	for ch in value {
		if ch < 0x20 || ch > 0x7e {
			return false
		}
	}
	if value.len > 0 && (value[0] == ` ` || value[value.len - 1] == ` `) {
		return false
	}
	return !(value.starts_with(header_base64_prefix) && value.ends_with(header_base64_suffix))
}

// is_base64_sentinel reports whether a header value is wrapped in the
// `=?base64?...?=` markers.
fn is_base64_sentinel(value string) bool {
	return value.len >= header_base64_prefix.len + header_base64_suffix.len
		&& value.starts_with(header_base64_prefix) && value.ends_with(header_base64_suffix)
}

// decode_header_value reads an `Mcp-Name` or `Mcp-Param-*` value as received,
// its surrounding whitespace already trimmed. A value wrapped in the sentinel
// is decoded, and must be canonical Base64: wrong padding or a character
// outside the alphabet is an error, as is a raw value holding a character a
// header cannot carry (anything but HTAB, SP and visible ASCII). Any other
// value is taken literally.
fn decode_header_value(raw string) !string {
	for ch in raw {
		if ch != `\t` && (ch < 0x20 || ch > 0x7e) {
			return error('holds a character outside visible ASCII, space and tab')
		}
	}
	if !is_base64_sentinel(raw) {
		return raw
	}
	payload := raw[header_base64_prefix.len..raw.len - header_base64_suffix.len]
	if payload.len % 4 != 0 {
		return error('is not valid Base64: wrong length or padding')
	}
	decoded := base64.decode(payload)
	// The decoder skips what it cannot read: only a value that encodes back to
	// the same text is valid.
	if base64.encode(decoded) != payload {
		return error('is not valid Base64')
	}
	return decoded.bytestr()
}

// trim_header_ows removes the optional whitespace (SP and HTAB) that RFC 9110
// excludes from a field value.
fn trim_header_ows(value string) string {
	return value.trim(' \t')
}

// mcp_param_header_prefix starts the name of every header mirroring a tool
// parameter annotated with `x-mcp-header`.
const mcp_param_header_prefix = 'Mcp-Param-'

// max_safe_integer bounds the integers an `Mcp-Param-*` header can carry: the
// ones an IEEE 754 double represents exactly.
const max_safe_integer = f64(9007199254740991)

// ParamHeader is one `x-mcp-header` annotation of a tool input schema: the
// argument at `path`, a chain of `properties` keys, is mirrored into the
// `Mcp-Param-{name}` header.
struct ParamHeader {
	name string
	path []string
	// kind is the JSON Schema type of the property: `string`, `integer` or
	// `boolean`.
	kind string
}

// header returns the full name of the header the annotation designates.
fn (p ParamHeader) header() string {
	return mcp_param_header_prefix + p.name
}

// parse_param_headers reads the `x-mcp-header` annotations of a tool input
// schema, and fails with the reason when one breaks a 2026-07-28 rule: the
// name must be a non-empty HTTP token, unique regardless of case, and sit on a
// `string`, `integer` or `boolean` property reached from the root through
// `properties` keys only, never through `items`, a composition, a condition
// or a `$ref`.
fn parse_param_headers(input_schema string) ![]ParamHeader {
	schema := json.decode_standard[json.Any](input_schema) or {
		return error('the input schema is not valid JSON')
	}
	mut headers := []ParamHeader{}
	mut seen := map[string]bool{}
	scan_param_headers(schema, []string{}, true, mut headers, mut seen)!
	return headers
}

// schema_data_keywords hold instance data or property names rather than
// subschemas, so an `x-mcp-header` key inside them is not an annotation.
const schema_data_keywords = ['const', 'default', 'enum', 'examples', 'dependentRequired']

// schema_map_keywords map names to subschemas that no argument path reaches.
// Draft-07 `dependencies` also maps names to arrays of property names, which
// hold no annotation.
const schema_map_keywords = ['patternProperties', '\$defs', 'definitions', 'dependentSchemas',
	'dependencies']

// scan_param_headers walks a schema node. `reachable` tells whether the node
// is reached from the root through `properties` keys only, `path` being those
// keys.
fn scan_param_headers(node json.Any, path []string, reachable bool, mut headers []ParamHeader, mut seen map[string]bool) ! {
	if node is []json.Any {
		for item in node {
			scan_param_headers(item, path, false, mut headers, mut seen)!
		}
		return
	}
	if node !is map[string]json.Any {
		return
	}
	members := node.as_map()
	if annotation := members['x-mcp-header'] {
		headers << check_param_header(annotation, members, path, reachable, mut seen)!
	}
	for key, child in members {
		if key == 'x-mcp-header' || key in schema_data_keywords {
			continue
		}
		if key == 'properties' || key in schema_map_keywords {
			if child is map[string]json.Any {
				for name, property in child.as_map() {
					if key == 'properties' {
						mut property_path := path.clone()
						property_path << name
						scan_param_headers(property, property_path, reachable, mut headers, mut
							seen)!
					} else {
						scan_param_headers(property, path, false, mut headers, mut seen)!
					}
				}
			}
			continue
		}
		scan_param_headers(child, path, false, mut headers, mut seen)!
	}
}

// check_param_header validates one `x-mcp-header` annotation found on the
// schema `members` at `path`.
fn check_param_header(annotation json.Any, members map[string]json.Any, path []string, reachable bool, mut seen map[string]bool) !ParamHeader {
	if annotation !is string {
		return error('an `x-mcp-header` value must be a string')
	}
	name := annotation.str()
	if path.len == 0 || !reachable {
		return error('`x-mcp-header` `${name}` is not on a property reached through `properties` only')
	}
	property := path.join('.')
	if name == '' {
		return error('`x-mcp-header` of property `${property}` is empty')
	}
	for ch in name {
		if !is_http_tchar(ch) {
			return error('`x-mcp-header` `${name}` of property `${property}` is not an HTTP token')
		}
	}
	kind := members['type'] or { json.Any('') }
	if kind !is string || kind.str() !in ['string', 'integer', 'boolean'] {
		return error('`x-mcp-header` `${name}` of property `${property}` needs a `string`, `integer` or `boolean` type')
	}
	folded := name.to_lower()
	if folded in seen {
		return error('`x-mcp-header` `${name}` is used twice')
	}
	seen[folded] = true
	return ParamHeader{
		name: name
		path: path.clone()
		kind: kind.str()
	}
}

// is_http_tchar reports whether `ch` may appear in an HTTP token (RFC 9110,
// section 5.6.2).
fn is_http_tchar(ch u8) bool {
	return ch.is_letter() || ch.is_digit() || ch in [`!`, `#`, `$`, `%`, `&`, `'`, `*`, `+`, `-`,
		`.`, `^`, `_`, `\``, `|`, `~`]
}

// argument_at returns the value at `path` in the decoded tool `arguments`, or
// none when a step is missing or the value is null: the header is then
// omitted.
fn argument_at(arguments json.Any, path []string) ?json.Any {
	if path.len == 0 {
		if arguments is json.Null {
			return none
		}
		return arguments
	}
	if arguments is map[string]json.Any {
		child := arguments[path[0]] or { return none }
		return argument_at(child, path[1..])
	}
	return none
}

// decode_tool_arguments decodes the raw `arguments` of a `tools/call`. An
// absent or null value is an empty object, as for the dispatcher, which runs
// the handler with `{}`: any `Mcp-Param-*` header is then rejected.
fn decode_tool_arguments(arguments string) !json.Any {
	trimmed := arguments.trim_space()
	if trimmed == '' || trimmed == 'null' {
		return json.Any(map[string]json.Any{})
	}
	return json.decode_standard[json.Any](arguments)
}

// any_number returns the value of a JSON number.
fn any_number(value json.Any) ?f64 {
	return match value {
		f64 { value }
		f32 { f64(value) }
		i64 { f64(value) }
		int { f64(value) }
		i32 { f64(value) }
		i16 { f64(value) }
		i8 { f64(value) }
		u64 { f64(value) }
		u32 { f64(value) }
		u16 { f64(value) }
		u8 { f64(value) }
		else { none }
	}
}

// is_json_number reports whether `text` follows the JSON number grammar
// (RFC 8259, section 6): an optional minus, an integer part without leading
// zeros, then an optional fraction and exponent.
fn is_json_number(text string) bool {
	mut i := 0
	if i < text.len && text[i] == `-` {
		i++
	}
	if i < text.len && text[i] == `0` {
		i++
	} else if i < text.len && text[i] >= `1` && text[i] <= `9` {
		for i < text.len && text[i].is_digit() {
			i++
		}
	} else {
		return false
	}
	if i < text.len && text[i] == `.` {
		i++
		start := i
		for i < text.len && text[i].is_digit() {
			i++
		}
		if i == start {
			return false
		}
	}
	if i < text.len && (text[i] == `e` || text[i] == `E`) {
		i++
		if i < text.len && (text[i] == `+` || text[i] == `-`) {
			i++
		}
		start := i
		for i < text.len && text[i].is_digit() {
			i++
		}
		if i == start {
			return false
		}
	}
	return i == text.len
}

// param_header_mismatch compares the `Mcp-Param-*` header of an annotation,
// given as the values of its field lines, with the argument it mirrors, and
// returns why they disagree: a header must be present exactly when the
// argument is set and not null, sent once, hold valid characters, and once
// decoded equal the argument. Numbers are compared numerically, so `42.0`
// matches `42`, but only in JSON number syntax.
fn param_header_mismatch(p ParamHeader, arguments json.Any, lines []string) ?string {
	header := p.header()
	property := p.path.join('.')
	value := argument_at(arguments, p.path)
	if lines.len == 0 {
		if _ := value {
			return '`${header}` is missing while argument `${property}` is set'
		}
		return none
	}
	// Repeated field lines combine into `first, second` (RFC 9110), a value an
	// intermediary may read differently from the one checked here.
	if lines.len > 1 {
		return '`${header}` is sent more than once'
	}
	raw := lines[0]
	body := value or { return '`${header}` is set while argument `${property}` is absent' }
	decoded := decode_header_value(trim_header_ows(raw)) or { return '`${header}` ${err.msg()}' }
	agrees := match body {
		string {
			decoded == body
		}
		bool {
			decoded == if body { 'true' } else { 'false' }
		}
		else {
			number := any_number(body) or {
				return 'argument `${property}` cannot be mirrored into `${header}`'
			}
			if math.abs(number) > max_safe_integer {
				return 'argument `${property}` is outside the safe integer range'
			}
			// strconv also reads V literals such as `4_2`, which no
			// intermediary takes for a number.
			is_json_number(decoded) && (strconv.atof64(decoded) or { math.nan() }) == number
		}
	}
	if !agrees {
		return '`${header}` contradicts argument `${property}`'
	}
	return none
}

// is_unsafe_integer reports whether `value` is a number beyond ±(2^53 - 1),
// which no `Mcp-Param-*` header may carry.
fn is_unsafe_integer(value json.Any) bool {
	number := any_number(value) or { return false }
	return math.abs(number) > max_safe_integer
}

// param_header_text renders an argument as the text of its `Mcp-Param-*`
// header, before encoding: a string as is, a boolean as `true` or `false`, an
// integer in decimal. Any other value has no header form.
fn param_header_text(value json.Any) ?string {
	match value {
		string {
			return value
		}
		bool {
			return if value { 'true' } else { 'false' }
		}
		else {
			number := any_number(value)?
			if number == math.trunc(number) && math.abs(number) <= max_safe_integer {
				return i64(number).str()
			}
			return number.str()
		}
	}
}

// ListedTool reads the name and raw input schema of a tool in a `tools/list`
// result.
struct ListedTool {
	name         string
	input_schema string @[json: inputSchema; raw]
}

// ListedToolsPage reads the raw `tools` array and the cursor of a
// `tools/list` result.
struct ListedToolsPage {
	tools       string @[raw]
	next_cursor string @[json: nextCursor]
}

// split_json_array returns the raw text of each element of a JSON array, or
// none when `raw` is not an array.
fn split_json_array(raw string) ?[]string {
	trimmed := raw.trim_space()
	if trimmed.len < 2 || trimmed[0] != json_open_bracket
		|| trimmed[trimmed.len - 1] != json_close_bracket {
		return none
	}
	body := trimmed[1..trimmed.len - 1]
	mut elements := []string{}
	mut depth := 0
	mut in_string := false
	mut escaped := false
	mut start := 0
	for i := 0; i < body.len; i++ {
		ch := body[i]
		if in_string {
			if escaped {
				escaped = false
			} else if ch == json_backslash {
				escaped = true
			} else if ch == json_quote {
				in_string = false
			}
			continue
		}
		if ch == json_quote {
			in_string = true
		} else if ch == json_open_brace || ch == json_open_bracket {
			depth++
		} else if ch == json_close_brace || ch == json_close_bracket {
			depth--
		} else if ch == json_comma && depth == 0 {
			elements << body[start..i].trim_space()
			start = i + 1
		}
	}
	last := body[start..].trim_space()
	if last != '' || elements.len != 0 {
		elements << last
	}
	return elements
}

// tool_param_headers parses the annotations of a listed tool, whose input
// schema may be missing.
fn tool_param_headers(tool ListedTool) ![]ParamHeader {
	if tool.input_schema.trim_space() == '' {
		return []ParamHeader{}
	}
	return parse_param_headers(tool.input_schema)
}

// Reading the routes a veb web application registers.
//
// In veb, a route is a method on an app or controller struct that returns
// `veb.Result` or `!veb.Result`:
//
//	pub fn (mut app App) index(mut ctx Context) veb.Result { ... }
//
//	@['/foo']
//	pub fn (app &App) foo(mut ctx Context) veb.Result { ... }
//
//	@[post; /submit]
//	pub fn (mut app App) submit(mut ctx Context) veb.Result { ... }
//
// When a handler omits an HTTP method attribute (or has no attributes at all),
// veb registers it as `get` at `/<method>` unless a path attribute overrides it.
//
// The parser keeps the attribute list in a `.directive` node whose value names the
// node it belongs to (`@attributes:<node index>`), and the attribute text itself in
// the node payload. That link is what this file walks: it is how a route is tied
// to the handler it serves without re-parsing the source text.
module main

import net.http
import v.astjson
import v.astquery
import v.flat

// Route is one registered web route.
pub struct Route {
pub mut:
	// method is the HTTP method, lowercase. veb registers `get` when the attribute
	// names no method, so an answer always has one.
	method string
	// path is the URL path, always starting with `/`.
	path string
	// handler is the qualified name of the method that serves the route.
	handler string
	// line and column are where the handler's name sits.
	line   int
	column int
}

// route_json renders one route.
fn route_json(route Route) string {
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('method')
	w.string(route.method)
	w.key('path')
	w.string(route.path)
	w.key('handler')
	w.string(route.handler)
	w.key('line')
	w.number(route.line)
	w.key('column')
	w.number(route.column)
	w.end_object()
	return w.str()
}

// routes_json renders a list of routes as a JSON array.
fn routes_json(routes []Route) string {
	mut w := astjson.Writer{}
	w.begin_array()
	for route in routes {
		w.array_raw(route_json(route))
	}
	w.end_array()
	return w.str()
}

// veb_routes returns every route registered in `path`, in source order.
//
// The file is parsed once: the same AST answers both which functions exist and
// which attributes each one carries.
fn veb_routes(path string) []Route {
	a := astquery.parse(path)
	result_types, context_types := veb_type_names(a)
	if result_types.len == 0 {
		return []Route{}
	}
	attributes := attributes_by_target(a)
	mut out := []Route{}
	for decl in astquery.declarations(a) {
		if decl.kind != .method {
			continue
		}
		if decl.receiver.all_before('[') in context_types {
			continue
		}
		if !is_veb_result_type(decl.type_name, result_types) {
			continue
		}
		index := fn_node_index(a, decl) or { continue }
		list := attributes[index] or { []string{} }
		out << routes_from_attributes(list, decl)
	}
	return out
}

// is_veb_result_type reports whether `type_name` is `veb.Result` or `!veb.Result`
// under the imports and module declaration in the file.
fn is_veb_result_type(type_name string, result_types []string) bool {
	base := if type_name.starts_with('!') { type_name[1..] } else { type_name }
	return base in result_types
}

// veb_type_names returns the spellings of `veb.Result` and `veb.Context` (plus
// structs that embed `veb.Context`, directly or transitively) used in `a`.
fn veb_type_names(a &flat.FlatAst) ([]string, []string) {
	mut result_types := []string{}
	mut context_types := []string{}
	mut shadowed_aliases := []string{}
	for node in a.nodes {
		if node.kind == .import_decl && node.value != 'veb' {
			alias := node.typ_text()
			if alias != '' && alias !in shadowed_aliases {
				shadowed_aliases << alias
			}
		}
	}
	for node in a.nodes {
		if node.kind == .module_decl && node.value == 'veb' {
			if 'Result' !in result_types {
				result_types << 'Result'
			}
			if 'Context' !in context_types {
				context_types << 'Context'
			}
			continue
		}
		if node.kind != .import_decl || node.value != 'veb' {
			continue
		}
		alias := if node.typ_text() != '' { node.typ_text() } else { 'veb' }
		if alias !in shadowed_aliases {
			res := '${alias}.Result'
			if res !in result_types {
				result_types << res
			}
			ctx := '${alias}.Context'
			if ctx !in context_types {
				context_types << ctx
			}
		}
		for child_id in a.children_of(node) {
			child := a.node(child_id)
			if child.kind != .ident {
				continue
			}
			if child.value == 'Result' && 'Result' !in result_types {
				result_types << 'Result'
			} else if child.value == 'Context' && 'Context' !in context_types {
				context_types << 'Context'
			}
		}
	}
	if result_types.len == 0 {
		return result_types, context_types
	}
	mut changed := true
	for changed {
		changed = false
		for node in a.nodes {
			if node.kind != .struct_decl {
				continue
			}
			struct_name := node.value.all_before('[')
			if struct_name in context_types {
				continue
			}
			for child_id in a.children_of(node) {
				child := a.node(child_id)
				if child.kind != .field_decl {
					continue
				}
				params := child.generic_params()
				if params.len > 0 && params[0].contains('e')
					&& child.typ_text().all_before('[') in context_types {
					context_types << struct_name
					changed = true
					break
				}
			}
		}
	}
	return result_types, context_types
}

// fn_node_index returns the node index of the function declaration `decl`
// describes, matched on both its AST name and source position.
fn fn_node_index(a &flat.FlatAst, decl astquery.Declaration) ?int {
	target := if decl.receiver != '' { '${decl.receiver}.${decl.name}' } else { decl.name }
	for index, node in a.nodes {
		if node.kind != .fn_decl || node.value != target {
			continue
		}
		if file := a.source_files[node.pos.id] {
			position := file.position(node.pos)
			if file.name == decl.file && position.line == decl.line
				&& position.column == decl.column {
				return index
			}
		} else if decl.line == 0 && decl.column == 0 {
			return index
		}
	}
	return none
}

// is_http_method reports whether an attribute names an HTTP method.
fn is_http_method(entry string) bool {
	upper := entry.to_upper()
	return upper == 'GET' || http.method_from_str(upper) != .get
}

// attributes_by_target maps a declaration's node index to its attribute text.
//
// Only the parser's own `@attributes:<index>` directives are considered, so an
// unrelated attribute cannot be mistaken for a route.
fn attributes_by_target(a &flat.FlatAst) map[int][]string {
	mut out := map[int][]string{}
	for node in a.nodes {
		if node.kind != .directive || !node.value.starts_with('@attributes:') {
			continue
		}
		target := node.value['@attributes:'.len..].int()
		mut list := []string{}
		for entry in node.generic_params() {
			list << entry.trim('\'"')
		}
		out[target] = list
	}
	return out
}

// routes_from_attributes emits one route per method in attribute order.
// All methods on the declaration share a path, defaulting to `/<name>`.
fn routes_from_attributes(attributes []string, decl astquery.Declaration) []Route {
	mut methods := []string{}
	mut path := ''
	for entry in attributes {
		lower := entry.to_lower()
		if is_http_method(entry) {
			methods << lower
			continue
		}
		if entry.starts_with('/') {
			if path == '' {
				path = entry
			}
			continue
		}
		attr_name := entry.all_before(':').all_after_last('.').to_lower()
		if attr_name == 'mcptool' || attr_name.starts_with('mcptool_') {
			continue
		}
		if attr_name in ['openapi', 'openapi_handler', 'openapisummary', 'openapisummary_value',
			'openapioperationid', 'openapioperationid_value'] {
			continue
		}
		if lower == 'unsafe' || lower.starts_with('if ') || lower.starts_with('description:')
			|| lower.starts_with('host:') || entry.contains(': ') {
			continue
		}
		if path == '' {
			path = '/' + entry
		}
	}
	if methods.len == 0 {
		methods = ['get']
	}
	if path == '' {
		path = '/' + decl.name.all_after_last('.')
	}
	mut routes := []Route{cap: methods.len}
	for method in methods {
		routes << Route{
			method:  method
			path:    path
			handler: if decl.receiver != '' { '${decl.receiver}.${decl.name}' } else { decl.name }
			line:    decl.line
			column:  decl.column
		}
	}
	return routes
}

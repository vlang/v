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
// veb registers the methods of the app and controller structs, but a file does not
// say which structs those are. The request context has methods returning
// `veb.Result` too, for example `not_found`; those are not routes.
fn veb_routes(path string) []Route {
	a := astquery.parse(path)
	handlers := veb_result_methods(a)
	attributes := attributes_by_target(a)
	contexts := context_types(a, handlers, attributes)
	mut out := []Route{}
	for index in handlers {
		if receiver_name(a.nodes[index]) !in contexts {
			out << routes_from_attributes(a, attributes[index], a.nodes[index])
		}
	}
	return out
}

// veb_result_methods returns the node indexes of the methods in `a` that return
// `veb.Result` or `!veb.Result`, under any name the file has for that type.
fn veb_result_methods(a &flat.FlatAst) []int {
	mut result_types := []string{}
	for node in a.nodes {
		if node.kind == .module_decl && node.value == 'veb' {
			result_types << ['Result', 'veb.Result']
		} else if node.kind == .import_decl && node.value == 'veb' {
			result_types << '${node.typ_text()}.Result'
			if a.children_of(node).any(a.node(it).value == 'Result') {
				result_types << 'Result'
			}
		}
	}
	mut out := []int{}
	for index, node in a.nodes {
		// The parser marks a method receiver with `.dot`; a static method has none.
		if node.kind == .fn_decl && a.child_node(node, 0).op == .dot
			&& node.typ_text().trim_string_left('!') in result_types {
			out << index
		}
	}
	return out
}

// context_types returns the structs that are request contexts and not also apps.
fn context_types(a &flat.FlatAst, handlers []int, attributes map[int][]string) []string {
	mut contexts := ['Context']
	// A context embeds `veb.Context`, or another context declared before or after it.
	for known := 0; known < contexts.len; {
		known = contexts.len
		for node in a.nodes {
			if node.kind == .struct_decl && struct_name(node.value) !in contexts
				&& a.children_of(node).any(is_embed_of(a.node(it), contexts)) {
				contexts << struct_name(node.value)
			}
		}
	}
	mut apps := []string{}
	for index in handlers {
		receiver := receiver_name(a.nodes[index])
		// An app can embed `veb.Context` too. Its route attributes tell it apart, but
		// the compiler never takes a struct named `Context` for an app by itself.
		if receiver != 'Context'
			&& attributes[index].any(is_http_method(it) || it.starts_with('/')) {
			apps << receiver
		}
		// The context is the first parameter after the receiver, and always `mut`.
		param := a.child_node(a.nodes[index], 1)
		if param.kind != .param || !param.is_mut {
			continue
		}
		context := struct_name(param.typ_text())
		if context == receiver || context in contexts {
			apps << receiver
		} else if receiver !in contexts {
			// The context struct is declared in another file.
			contexts << context
		}
	}
	return contexts.filter(it !in apps)
}

// is_embed_of reports whether `field` embeds one of the structs in `names`.
fn is_embed_of(field &flat.Node, names []string) bool {
	flags := field.generic_params()
	return field.kind == .field_decl && flags.len > 0 && flags[0].contains('e')
		&& struct_name(field.typ_text()) in names
}

// receiver_name returns the name of the struct that `method` belongs to.
fn receiver_name(method &flat.Node) string {
	return struct_name(method.value.all_before_last('.'))
}

// struct_name returns the name in `typ`, without `&`, type arguments and module.
fn struct_name(typ string) string {
	return typ.trim_left('&').all_before('[').all_after_last('.')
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
// All methods on the handler share a path, defaulting to `/<name>`.
fn routes_from_attributes(a &flat.FlatAst, attributes []string, handler &flat.Node) []Route {
	mut methods := []string{}
	mut path := ''
	for entry in attributes {
		if is_http_method(entry) {
			methods << entry.to_lower()
		} else if path == '' && entry.starts_with('/') {
			path = entry
		}
	}
	if methods.len == 0 {
		methods << 'get'
	}
	if path == '' {
		path = '/' + handler.value.all_after_last('.')
	}
	file := a.source_files[handler.pos.id] or { return [] }
	position := file.position(handler.pos)
	return methods.map(Route{
		method:  it
		path:    path
		handler: handler.value
		line:    position.line
		column:  position.column
	})
}

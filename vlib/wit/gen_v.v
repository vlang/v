module wit

// to_v generates V declarations for the document: types, and functions with stub bodies that
// panic. All interfaces and worlds share one V namespace. A name that is already used gets the
// name of its interface as a prefix, and reserved names get a trailing `_`.
//
// The document is validated first, like with `validate(doc, partial: true)`. Types of
// interfaces that are not in the document become empty structs, and so do the types that
// have no V counterpart: `future`, `stream` and `error-context`.
// Errors are of type `WitError`.
pub fn (d WitDoc) to_v() !string {
	mut g := VGen{
		r: resolve(d, true)!
	}
	g.name_types()
	g.name_functions()
	if d.package.name != '' {
		g.out << '// package: ${d.package.namespace}:${d.package.name}'
		if d.package.version != '' {
			g.out << '// version: ${d.package.version}'
		}
	}
	for i, iface in d.interfaces {
		g.out << ''
		g.out << '// interface ${iface.name}'
		g.items(i)!
	}
	for i, w in d.worlds {
		g.out << ''
		g.out << '// world ${w.name}'
		for inc in w.includes {
			g.out << '// include ${inc.path}'
		}
		g.items(g.r.world_scopes[i])!
		g.externs(i, false, w.imports)!
		g.externs(i, true, w.exports)!
	}
	if g.helpers.len > 0 {
		g.out << ''
		g.out << '// helper types'
		g.out << g.helpers
	}
	g.out << ''
	return g.out.join('\n')
}

// max_helper_name limits the length of the names of helper types.
const max_helper_name = 60

struct VGen {
	r Resolver
mut:
	out          []string
	names        Names             // names of the generated file
	type_names   []string          // V names of `Resolver.decls`
	func_names   map[string]string // V names of functions, by `func_key`
	opaque       map[string]string // V names of external types
	helpers      []string          // declarations of the helper types
	helper_names map[string]string // V names of the helper types, by their V type arguments
}

fn func_key(scope int, resource string, f WitFunc) string {
	return if f.is_constructor { '${scope}/${resource}/' } else { '${scope}/${resource}/${f.name}' }
}

// name_types names all types before any code is generated, as types can be used before
// their declaration.
fn (mut g VGen) name_types() {
	g.type_names = []string{len: g.r.decls.len}
	for i, decl in g.r.decls {
		if !decl.is_use {
			g.type_names[i] = g.names.add(.type, g.r.scopes[decl.scope].name, decl.name)
		}
	}
	for i, decl in g.r.decls {
		if decl.is_use && g.is_renamed(decl) {
			g.type_names[i] = g.names.add(.type, g.r.scopes[decl.scope].name, decl.name)
		}
	}
	// An imported type without an alias is the type of the other interface.
	for i in g.r.order {
		decl := g.r.decls[i]
		if decl.is_use && !g.is_renamed(decl) {
			g.type_names[i] = g.imported_type(decl)
		}
	}
}

fn (g &VGen) is_renamed(decl TypeDecl) bool {
	return decl.name != decl.imported
}

// imported_type returns the V name of the type that a `use` imports.
fn (mut g VGen) imported_type(decl TypeDecl) string {
	used := g.r.used_decl(decl) or { -1 }
	if used >= 0 {
		return g.type_names[used]
	}
	path := decl.target.external
	key := '${path}.${decl.imported}'
	if name := g.opaque[key] {
		return name
	}
	iface := path.all_before('@').all_after_last('/').trim_left('%')
	name := g.names.add(.type, iface, decl.imported)
	g.opaque[key] = name
	g.helpers << [
		'',
		'// ${name} is opaque: `${decl.imported}` of `${path}` is not in the document.',
		'pub struct ${name} {}',
	]
	return name
}

// name_functions names the functions before the constants, so that functions keep their names.
fn (mut g VGen) name_functions() {
	for i, scope in g.r.scopes {
		for item in scope.items {
			if f := item.func {
				g.func_names[func_key(i, '', f)] = g.names.add(.function, scope.name, f.name)
			}
		}
	}
	for i, w in g.r.doc.worlds {
		for is_export, externs in [w.imports, w.exports] {
			for e in externs {
				if f := e.func {
					g.func_names[extern_key(i, is_export == 1, f.name)] = g.names.add(.function, w.name, f.name)
				}
			}
		}
	}
	for i, scope in g.r.scopes {
		for item in scope.items {
			r := item.resource or { continue }
			mut methods := Names{}
			for f in r.methods {
				g.func_names[func_key(i, r.name, f)] = if f.is_constructor {
					g.names.add(.function, scope.name, 'new', r.name)
				} else if f.is_static {
					g.names.add(.function, scope.name, r.name, f.name)
				} else {
					methods.add(.method, '', f.name)
				}
			}
		}
	}
}

fn (mut g VGen) items(scope int) ! {
	for item in g.r.scopes[scope].items {
		if u := item.use_ {
			g.out << '// use ${u.path}.{${u.items.map(it.str()).join(', ')}}'
			for imported in u.items {
				i := g.r.scopes[scope].types[imported.local_name()]
				if g.is_renamed(g.r.decls[i]) {
					g.out << 'pub type ${g.type_names[i]} = ${g.imported_type(g.r.decls[i])}'
				}
			}
			continue
		}
		if f := item.func {
			g.function(scope, f, '', g.func_names[func_key(scope, '', f)], '')
			continue
		}
		g.type_decl(scope, item, g.type_names[g.r.scopes[scope].types[item.name()]])!
	}
}

fn (mut g VGen) externs(world int, is_export bool, externs []WitExtern) ! {
	direction := if is_export { 'export' } else { 'import' }
	for e in externs {
		g.out << ''
		if path := e.path {
			g.out << '// ${direction} ${path}'
			continue
		}
		key := extern_key(world, is_export, e.name)
		g.out << '// ${direction} ${e.name}'
		if f := e.func {
			g.function(g.r.world_scopes[world], f, '', g.func_names[key], '')
		} else {
			g.items(g.r.inline[key])!
		}
	}
}

// struct_decl returns a struct with public fields, which are `name type` strings.
fn struct_decl(name string, fields []string) []string {
	if fields.len == 0 {
		return ['pub struct ${name} {}']
	}
	mut lines := ['pub struct ${name} {', 'pub mut:']
	for f in fields {
		lines << '\t${f}'
	}
	lines << '}'
	return lines
}

fn (mut g VGen) type_decl(scope int, item WitItem, name string) ! {
	iface := g.r.scopes[scope].name
	mut members := Names{}
	if r := item.record {
		mut fields := []string{}
		for f in r.fields {
			fields << '${members.add(.value, '', f.name)} ${g.optional_type(scope, f.typ)}'
		}
		g.out << struct_decl(name, fields)
	} else if e := item.enum_ {
		g.out << 'pub enum ${name} {'
		for c in e.cases {
			g.out << '\t${members.add(.value, '', c.name)}'
		}
		g.out << '}'
	} else if f := item.flags {
		if f.flags.len > 64 {
			return wit_error(f.flags[64].pos, 'error_unsupported', 'flags with more than 64 members have no V representation')
		}
		bits := match true {
			f.flags.len <= 8 { 8 }
			f.flags.len <= 16 { 16 }
			f.flags.len <= 32 { 32 }
			else { 64 }
		}
		g.out << 'pub type ${name} = u${bits}'
		for i, flag in f.flags {
			constant := g.names.add(.function, iface, f.name, flag.name)
			g.out << 'pub const ${constant} = ${name}(0x${u64(1) << i:x})'
		}
	} else if v := item.variant {
		mut cases := []string{}
		for c in v.cases {
			case := g.names.add(.type, iface, v.name, c.name)
			cases << case
			fields := if t := c.typ { ['value ${g.optional_type(scope, t)}'] } else { []string{} }
			g.out << struct_decl(case, fields)
		}
		g.out << 'pub type ${name} = ${cases.join(' | ')}'
	} else if t := item.type_def {
		g.out << 'pub type ${name} = ${g.plain_type(scope, t.typ)}'
	} else if r := item.resource {
		g.out << 'pub struct ${name} {}'
		for f in r.methods {
			receiver := if f.is_static || f.is_constructor { '' } else { '(mut self ${name}) ' }
			constructed := if f.is_constructor { name } else { '' }
			g.function(scope, f, receiver, g.func_names[func_key(scope, r.name, f)], constructed)
		}
	}
}

// function generates a stub. `constructed` is the V name of the resource for constructors.
fn (mut g VGen) function(scope int, f WitFunc, receiver string, name string, constructed string) {
	mut params := Names{}
	mut ps := []string{}
	for p in f.params {
		ps << '${params.add(.value, '', p.name)} ${g.optional_type(scope, p.typ)}'
	}
	if f.is_async {
		g.out << '// ${name} is an async function in WIT.'
	}
	mut result := constructed
	if f.results.len > 0 {
		result = g.result_type(scope, f.results[0], name)
	}
	signature := '${receiver}${name}(${ps.join(', ')}) ${result}'.trim_space()
	g.out << 'pub fn ${signature} {'
	g.out << "\tpanic('TODO: implement')"
	g.out << '}'
}

// result_type returns the V type of a function result. Results use the error handling of V.
fn (mut g VGen) result_type(scope int, t WitType, function string) string {
	mut typ := t
	mut typ_scope := scope
	if i := g.r.scopes[scope].types[t.name] {
		// an alias of a result is a result too
		decl := g.r.decls[g.r.origin(i)]
		if alias := decl.item.type_def {
			if alias.typ.kind == .result {
				typ = alias.typ
				typ_scope = decl.scope
			}
		}
	}
	if typ.kind != .result {
		return g.optional_type(typ_scope, typ)
	}
	if typ.items.len == 2 {
		g.out << '// ${function} fails with a `${g.error_wrapper(typ_scope, typ.items[1])}`.'
	}
	if typ.items.len == 0 || typ.items[0].kind == .absent {
		return '!'
	}
	return '!${g.plain_type(typ_scope, typ.items[0])}'
}

// optional_type returns the V type for a place that can hold a V option.
fn (mut g VGen) optional_type(scope int, t WitType) string {
	if t.kind == .option {
		return '?${g.plain_type(scope, t.items[0])}'
	}
	return g.plain_type(scope, t)
}

// plain_type returns the V type without using V options and results, which cannot be
// nested and cannot be aliased.
fn (mut g VGen) plain_type(scope int, t WitType) string {
	match t.kind {
		.prim {
			return match t.prim {
				's8' { 'i8' }
				's16' { 'i16' }
				's32' { 'i32' }
				's64' { 'i64' }
				'char' { 'rune' }
				'error-context' { g.opaque_type(t, '') }
				else { t.prim }
			}
		}
		.named, .own {
			return g.type_names[g.r.scopes[scope].types[t.name]]
		}
		.borrow {
			return '&${g.type_names[g.r.scopes[scope].types[t.name]]}'
		}
		.list {
			size := if n := t.size { n.str() } else { '' }
			return '[${size}]${g.optional_type(scope, t.items[0])}'
		}
		.map {
			return 'map[${g.plain_type(scope, t.items[0])}]${g.optional_type(scope, t.items[1])}'
		}
		.option {
			inner := g.plain_type(scope, t.items[0])
			return g.struct_helper('option', [inner], ['value ?${inner}'])
		}
		.tuple {
			types := t.items.map(g.optional_type(scope, it))
			mut fields := []string{}
			for i, typ in types {
				fields << 'f${i} ${typ}'
			}
			return g.struct_helper('tuple', types, fields)
		}
		.result {
			mut payloads := []string{}
			for item in t.items {
				payloads << if item.kind == .absent { '' } else { g.optional_type(scope, item) }
			}
			return g.result_helper(payloads)
		}
		.future, .stream {
			payload := if t.items.len > 0 { g.optional_type(scope, t.items[0]) } else { '' }
			return g.opaque_type(t, payload)
		}
		.absent {
			return ''
		}
	}
}

// type_words turns a V type like `[]?u32` into a part of a name.
fn type_words(typ string) string {
	return typ.replace_each(['[]', 'list_', 'map[', 'map_', '[', 'array_', ']', '_', '?', 'option_',
		'&', 'borrow_']).trim('_')
}

// helper returns the name of the helper type `key`, and whether it has to be declared.
fn (mut g VGen) helper(key string, kind string, types []string) (string, bool) {
	if name := g.helper_names[key] {
		return name, false
	}
	mut words := [kind]
	words << types.map(type_words(it))
	if words.join('_').len > max_helper_name {
		words = [kind]
	}
	name := g.names.add(.type, '', ...words)
	g.helper_names[key] = name
	return name, true
}

// struct_helper returns the name of a struct with the given `name type` fields.
// It is named after `kind` and `types`.
fn (mut g VGen) struct_helper(kind string, types []string, fields []string) string {
	name, is_new := g.helper('${kind}(${types.join(', ')})', kind, types)
	if is_new {
		g.helpers << ''
		g.helpers << struct_decl(name, fields)
	}
	return name
}

// result_helper returns the name of a sum type for a result that is not a function result.
fn (mut g VGen) result_helper(payloads []string) string {
	mut words := payloads.clone()
	if words.len == 2 && words[0] == '' {
		words[0] = 'void'
	}
	name, is_new := g.helper('result(${words.join(', ')})', 'result', words)
	if is_new {
		g.helpers << ''
		mut cases := []string{}
		for i, case in ['ok', 'err'] {
			cases << g.names.add(.type, '', name, case)
			payload := payloads[i] or { '' }
			fields := if payload == '' { []string{} } else { ['value ${payload}'] }
			g.helpers << struct_decl(cases[i], fields)
		}
		g.helpers << 'pub type ${name} = ${cases.join(' | ')}'
	}
	return name
}

// opaque_type returns the name of an empty struct for a type that V does not have.
fn (mut g VGen) opaque_type(t WitType, payload string) string {
	kind := if t.kind == .prim { t.prim } else { t.kind.str() }
	types := if payload == '' { []string{} } else { [payload] }
	name, is_new := g.helper('${kind}(${payload})', kind, types)
	if is_new {
		g.helpers << ['', '// ${name} is opaque: V has no counterpart for `${t}`.',
			'pub struct ${name} {}']
	}
	return name
}

// error_wrapper returns the name of a V error that carries the error of a WIT result.
fn (mut g VGen) error_wrapper(scope int, t WitType) string {
	payload := g.optional_type(scope, t)
	key := 'error(${payload})'
	if name := g.helper_names[key] {
		return name
	}
	mut words := [type_words(payload), 'error']
	if words[0].len > max_helper_name {
		words = ['wit', 'error']
	}
	name := g.names.add(.type, '', ...words)
	g.helper_names[key] = name
	g.helpers << ['', 'pub struct ${name} {', '\tError', 'pub mut:', '\tvalue ${payload}', '}',
		'', 'pub fn (e ${name}) msg() string {', "\treturn '\${e.value}'", '}']
	return name
}

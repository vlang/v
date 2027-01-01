module wit

// Name resolution that is shared by `validate` and `WitDoc.to_v`.

// Target is the interface or world that a path names.
struct Target {
	scope    int = -1 // index into `Resolver.scopes` for interfaces of the document
	external string // the path of an interface that is not in the document
}

// Scope is an interface, an inline interface or a world. Types are only visible in the
// scope that declares them or imports them with `use`.
struct Scope {
	name  string
	title string // for messages
	items []WitItem
	pos   WitPos
mut:
	types map[string]int // indices into `Resolver.decls`
	funcs map[string]bool
}

// TypeDecl is a type declaration, or a type that is imported by a `use`.
struct TypeDecl {
	name     string
	scope    int
	item     WitItem // for declarations
	is_use   bool
	target   Target // the interface of a `use`
	imported string // the name of the type in `target`
	pos      WitPos
}

struct Resolver {
	doc WitDoc
	// partial accepts references to interfaces and worlds that the document does not
	// declare. A package can have several files, and a document is only one of them.
	partial bool
mut:
	scopes []Scope
	decls  []TypeDecl
	// order has the indices of `decls`, each after those it depends on
	order        []int
	ifaces       map[string]int // scopes of the named interfaces
	worlds       map[string]int // indices into `doc.worlds`
	world_scopes []int
	inline       map[string]int     // scopes of inline interfaces, by `extern_key`
	aliases      map[string]WitPath // file level `use`
}

fn extern_key(world int, is_export bool, name string) string {
	return if is_export { '${world} export ${name}' } else { '${world} import ${name}' }
}

// new_resolver declares and links all types of the document. It fails for names that are
// declared twice, for unknown names and for cyclic dependencies.
fn new_resolver(doc WitDoc, partial bool) !Resolver {
	mut r := Resolver{
		doc:     doc
		partial: partial
	}
	r.declare_file_names()!
	for iface in doc.interfaces {
		r.scopes << Scope{
			name:  iface.name
			title: 'interface `${iface.name}`'
			items: iface.items
			pos:   iface.pos
		}
	}
	for i, w in doc.worlds {
		r.world_scopes << r.scopes.len
		r.scopes << Scope{
			name:  w.name
			title: 'world `${w.name}`'
			items: w.items
			pos:   w.pos
		}
		r.add_inline_scopes(i, false, w.imports)
		r.add_inline_scopes(i, true, w.exports)
	}
	for i in 0 .. r.scopes.len {
		r.declare_items(i)!
	}
	r.check_interface_cycles()!
	r.order_types()!
	return r
}

fn duplicate_name(pos WitPos, name string, where string) IError {
	return wit_error(pos, 'error_duplicate_name', 'duplicate name `${name}` in ${where}')
}

// declare_file_names collects the names of interfaces, worlds and file level `use`.
// Names that differ only in case are duplicates, as component export names.
fn (mut r Resolver) declare_file_names() ! {
	mut seen := map[string]bool{}
	for i, iface in r.doc.interfaces {
		if iface.name.to_lower() in seen {
			return duplicate_name(iface.pos, iface.name, 'the file')
		}
		seen[iface.name.to_lower()] = true
		r.ifaces[iface.name] = i
	}
	for i, w in r.doc.worlds {
		if w.name.to_lower() in seen {
			return duplicate_name(w.pos, w.name, 'the file')
		}
		seen[w.name.to_lower()] = true
		r.worlds[w.name] = i
	}
	for u in r.doc.uses {
		r.interface_at(u.path)!
		name := u.local_name()
		if name.to_lower() in seen {
			return duplicate_name(u.path.pos, name, 'the file')
		}
		seen[name.to_lower()] = true
	}
	// The path of a file level `use` cannot refer to another one.
	for u in r.doc.uses {
		r.aliases[u.local_name()] = u.path
	}
}

fn (mut r Resolver) add_inline_scopes(world int, is_export bool, externs []WitExtern) {
	direction := if is_export { 'export' } else { 'import' }
	for e in externs {
		if iface := e.inline {
			r.inline[extern_key(world, is_export, e.name)] = r.scopes.len
			r.scopes << Scope{
				name:  e.name
				title: '${direction} `${e.name}` of world `${r.doc.worlds[world].name}`'
				items: iface.items
				pos:   e.pos
			}
		}
	}
}

// local_name returns the name of an interface or world of the document's own package.
fn (r Resolver) local_name(path WitPath) ?string {
	if path.namespace == '' {
		return path.name
	}
	pkg := r.doc.package
	if path.namespace == pkg.namespace && path.package == pkg.name && path.version == pkg.version {
		return path.name
	}
	return none
}

// interface_at returns the interface that `path` names.
fn (r Resolver) interface_at(path WitPath) !Target {
	mut full := path
	if path.namespace == '' {
		full = r.aliases[path.name] or { path }
	}
	name := r.local_name(full) or {
		return Target{
			external: full.str()
		}
	}
	if scope := r.ifaces[name] {
		return Target{
			scope: scope
		}
	}
	if name in r.worlds {
		return wit_error(path.pos, 'error_unknown_interface', '`${path}` is a world, not an interface')
	}
	if r.partial {
		return Target{
			external: full.str()
		}
	}
	return wit_error(path.pos, 'error_unknown_interface', 'unknown interface `${path}`')
}

fn (mut r Resolver) declare_items(scope int) ! {
	mut seen := map[string]bool{}
	title := r.scopes[scope].title
	for item in r.scopes[scope].items {
		if u := item.use_ {
			target := r.interface_at(u.path)!
			for imported in u.items {
				name := imported.local_name()
				if name.to_lower() in seen {
					return duplicate_name(imported.pos, name, title)
				}
				seen[name.to_lower()] = true
				r.declare_type(TypeDecl{
					name:     name
					scope:    scope
					is_use:   true
					target:   target
					imported: imported.name
					pos:      imported.pos
				})
			}
			continue
		}
		name := item.name()
		if name.to_lower() in seen {
			return duplicate_name(item.pos, name, title)
		}
		seen[name.to_lower()] = true
		if item.kind == .func {
			r.scopes[scope].funcs[name] = true
			continue
		}
		r.declare_type(TypeDecl{
			name:  name
			scope: scope
			item:  item
			pos:   item.pos
		})
	}
}

fn (mut r Resolver) declare_type(decl TypeDecl) {
	r.scopes[decl.scope].types[decl.name] = r.decls.len
	r.decls << decl
}

// lookup returns the declaration that a type name refers to in a scope.
fn (r Resolver) lookup(scope int, name string, pos WitPos) !int {
	if i := r.scopes[scope].types[name] {
		return i
	}
	title := r.scopes[scope].title
	if name in r.scopes[scope].funcs {
		return wit_error(pos, 'error_not_a_type', '`${name}` is a function in ${title}, not a type')
	}
	return wit_error(pos, 'error_unknown_type', 'unknown type `${name}` in ${title}')
}

// used_decl returns the declaration a `use` refers to, or -1 if it is external.
fn (r Resolver) used_decl(decl TypeDecl) !int {
	if decl.target.scope < 0 {
		return -1
	}
	target := r.scopes[decl.target.scope]
	if i := target.types[decl.imported] {
		return i
	}
	if decl.imported in target.funcs {
		return wit_error(decl.pos, 'error_not_a_type', '`${decl.imported}` is a function in ${target.title}; `use` can only import types')
	}
	return wit_error(decl.pos, 'error_unresolved_use', '`${decl.imported}` is not declared in ${target.title}')
}

// origin follows `use` items and aliases of other names to the type they stand for.
fn (r Resolver) origin(index int) int {
	mut i := index
	for {
		decl := r.decls[i]
		if decl.is_use {
			used := r.used_decl(decl) or { -1 }
			if used < 0 {
				return i
			}
			i = used
			continue
		}
		if t := decl.item.type_def {
			if t.typ.kind == .named {
				i = r.lookup(decl.scope, t.typ.name, t.typ.pos) or { return i }
				continue
			}
		}
		return i
	}
	return i
}

// named_types returns the references to declared types in `t`.
fn named_types(t WitType) []WitType {
	mut types := []WitType{}
	if t.kind in [.named, .own, .borrow] {
		types << t
	}
	for item in t.items {
		types << named_types(item)
	}
	return types
}

// component_types returns the types that a type declaration is made of.
// The members of a resource are not part of its type.
fn component_types(item WitItem) []WitType {
	if r := item.record {
		return r.fields.map(it.typ)
	}
	if t := item.type_def {
		return [t.typ]
	}
	mut types := []WitType{}
	if v := item.variant {
		for c in v.cases {
			if t := c.typ {
				types << t
			}
		}
	}
	return types
}

fn (mut r Resolver) order_types() ! {
	mut deps := [][]int{cap: r.decls.len}
	for decl in r.decls {
		mut d := []int{}
		if decl.is_use {
			used := r.used_decl(decl)!
			if used >= 0 {
				d << used
			}
		}
		for typ in component_types(decl.item) {
			for t in named_types(typ) {
				d << r.lookup(decl.scope, t.name, t.pos)!
			}
		}
		deps << d
	}
	order, cyclic := dependency_order(deps)
	if cyclic >= 0 {
		decl := r.decls[cyclic]
		return wit_error(decl.pos, 'error_cyclic_type', 'type `${decl.name}` depends on itself')
	}
	r.order = order
}

fn (r Resolver) check_interface_cycles() ! {
	mut deps := [][]int{cap: r.doc.interfaces.len}
	for iface in r.doc.interfaces {
		mut d := []int{}
		for item in iface.items {
			if u := item.use_ {
				target := r.interface_at(u.path)!
				if target.scope >= 0 {
					d << target.scope
				}
			}
		}
		deps << d
	}
	_, cyclic := dependency_order(deps)
	if cyclic >= 0 {
		iface := r.doc.interfaces[cyclic]
		return wit_error(iface.pos, 'error_cyclic_dependency', 'interface `${iface.name}` depends on itself')
	}
}

// dependency_order returns the indices of `deps` so that each one comes after the indices
// it depends on. If that is not possible, the second result is a node of a cycle, and
// otherwise it is -1. It does not recurse, as chains of declarations can be long.
fn dependency_order(deps [][]int) ([]int, int) {
	mut dependents := [][]int{len: deps.len}
	mut missing := []int{len: deps.len}
	for i, ds in deps {
		missing[i] = ds.len
		for d in ds {
			dependents[d] << i
		}
	}
	mut order := []int{cap: deps.len}
	for i, m in missing {
		if m == 0 {
			order << i
		}
	}
	for done := 0; done < order.len; done++ {
		for i in dependents[order[done]] {
			missing[i]--
			if missing[i] == 0 {
				order << i
			}
		}
	}
	if order.len == deps.len {
		return order, -1
	}
	// Every remaining node has a remaining dependency, so following them ends in a cycle.
	mut node := 0
	for missing[node] == 0 {
		node++
	}
	for _ in 0 .. deps.len {
		for d in deps[node] {
			if missing[d] > 0 {
				node = d
				break
			}
		}
	}
	return order, node
}

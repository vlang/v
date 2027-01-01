module wit

import semver

// ValidateParams are the options of `validate`.
@[params]
pub struct ValidateParams {
pub:
	// partial is for a single file of a package that has several files. References to
	// interfaces and worlds that the document does not declare are then accepted, and the
	// package declaration can be missing.
	partial bool
}

// validate checks the meaning of a document: names have to resolve, be unique and refer to
// the right kind of declaration. Interfaces of other packages are not checked.
// Errors are of type `WitError`.
pub fn validate(doc WitDoc, params ValidateParams) ! {
	resolve(doc, params.partial)!
}

// resolve validates a document and returns its resolved names.
fn resolve(doc WitDoc, partial bool) !Resolver {
	check_versions(doc, partial)!
	r := new_resolver(doc, partial)!
	has_borrow := r.types_with_borrow()
	for i, scope in r.scopes {
		for item in scope.items {
			r.check_item(i, item, has_borrow)!
		}
	}
	for i, w in doc.worlds {
		for e in w.imports {
			if f := e.func {
				r.check_func(r.world_scopes[i], f, has_borrow)!
			}
		}
		for e in w.exports {
			if f := e.func {
				r.check_func(r.world_scopes[i], f, has_borrow)!
			}
		}
	}
	r.check_worlds()!
	return r
}

fn check_versions(doc WitDoc, partial bool) ! {
	pkg := doc.package
	if pkg.name == '' && !partial {
		return wit_error(pkg.pos, 'error_invalid_package', 'the document has no package declaration')
	}
	if pkg.version != '' {
		semver.from(pkg.version) or {
			return wit_error(pkg.pos, 'error_invalid_package_version', 'the package version `${pkg.version}` is not a semantic version')
		}
	}
	for u in doc.uses {
		check_path(u.path)!
	}
	for iface in doc.interfaces {
		check_attrs(iface.attrs, pkg)!
		check_item_versions(iface.items, pkg)!
	}
	for w in doc.worlds {
		check_attrs(w.attrs, pkg)!
		check_item_versions(w.items, pkg)!
		for inc in w.includes {
			check_attrs(inc.attrs, pkg)!
			check_path(inc.path)!
		}
		for externs in [w.imports, w.exports] {
			for e in externs {
				check_attrs(e.attrs, pkg)!
				if path := e.path {
					check_path(path)!
				}
				if iface := e.inline {
					check_item_versions(iface.items, pkg)!
				}
			}
		}
	}
}

fn check_item_versions(items []WitItem, pkg WitPackage) ! {
	for item in items {
		check_attrs(item.attrs, pkg)!
		if u := item.use_ {
			check_path(u.path)!
		}
		if r := item.resource {
			for m in r.methods {
				check_attrs(m.attrs, pkg)!
			}
		}
	}
}

fn check_path(path WitPath) ! {
	if path.version != '' {
		semver.from(path.version) or {
			return wit_error(path.pos, 'error_invalid_version', '`${path.version}` is not a semantic version')
		}
	}
}

// check_attrs checks that there is at most one of each attribute, that `@deprecated` comes
// with `@since` or `@unstable`, and that `@since` names a released version.
fn check_attrs(attrs []WitAttr, pkg WitPackage) ! {
	names := attrs.map(it.name)
	for i, a in attrs {
		if a.name in names[..i] || (a.name == 'unstable' && 'since' in names) {
			return wit_error(a.pos, 'error_invalid_attribute', '`@${a.name}` cannot be combined with the other attributes')
		}
		if a.name == 'unstable' {
			continue
		}
		if a.name == 'deprecated' && names.len == 1 {
			return wit_error(a.pos, 'error_invalid_attribute', '`@deprecated` needs a `@since` or an `@unstable` attribute')
		}
		version := semver.from(a.value) or {
			return wit_error(a.pos, 'error_invalid_version', '`${a.value}` is not a semantic version')
		}
		if a.name != 'since' || pkg.name == '' {
			continue
		}
		current := semver.from(pkg.version) or {
			return wit_error(a.pos, 'error_invalid_attribute', '`@since` needs a package with a version')
		}
		if version > current {
			return wit_error(a.pos, 'error_invalid_attribute', '`@since` names version ${a.value}, which is newer than the package version ${pkg.version}')
		}
	}
}

// types_with_borrow returns for each type declaration whether it contains a `borrow`.
fn (r Resolver) types_with_borrow() []bool {
	mut has_borrow := []bool{len: r.decls.len}
	for i in r.order {
		decl := r.decls[i]
		if decl.is_use {
			used := r.used_decl(decl) or { -1 }
			has_borrow[i] = used >= 0 && has_borrow[used]
			continue
		}
		for t in component_types(decl.item) {
			if r.contains_borrow(decl.scope, t, has_borrow) {
				has_borrow[i] = true
				break
			}
		}
	}
	return has_borrow
}

fn (r Resolver) contains_borrow(scope int, t WitType, has_borrow []bool) bool {
	for named in named_types(t) {
		if named.kind == .borrow {
			return true
		}
		if i := r.scopes[scope].types[named.name] {
			if has_borrow[i] {
				return true
			}
		}
	}
	return false
}

// UniqueNames finds duplicates in one list of names.
struct UniqueNames {
	where string
mut:
	seen map[string]bool
}

fn (mut u UniqueNames) add(name string, pos WitPos) ! {
	if name.to_lower() in u.seen {
		return duplicate_name(pos, name, u.where)
	}
	u.seen[name.to_lower()] = true
}

fn (r Resolver) check_item(scope int, item WitItem, has_borrow []bool) ! {
	mut names := UniqueNames{
		where: '`${item.name()}`'
	}
	for t in component_types(item) {
		r.check_type(scope, t)!
	}
	match item.kind {
		.func {
			if f := item.func {
				r.check_func(scope, f, has_borrow)!
			}
		}
		.record {
			if rec := item.record {
				for f in rec.fields {
					names.add(f.name, f.pos)!
				}
			}
		}
		.variant {
			if v := item.variant {
				if v.cases.len == 0 {
					return wit_error(item.pos, 'error_empty_type', 'the variant `${v.name}` has no cases')
				}
				for c in v.cases {
					names.add(c.name, c.pos)!
				}
			}
		}
		.enum_ {
			if e := item.enum_ {
				if e.cases.len == 0 {
					return wit_error(item.pos, 'error_empty_type', 'the enum `${e.name}` has no cases')
				}
				for c in e.cases {
					names.add(c.name, c.pos)!
				}
			}
		}
		.flags {
			if f := item.flags {
				for flag in f.flags {
					names.add(flag.name, flag.pos)!
				}
			}
		}
		.resource {
			if res := item.resource {
				r.check_resource(scope, res, has_borrow)!
			}
		}
		.type_alias, .use {}
	}
}

fn (r Resolver) check_resource(scope int, res WitResource, has_borrow []bool) ! {
	mut names := map[string]bool{}
	mut has_constructor := false
	for m in res.methods {
		if m.is_constructor {
			if has_constructor {
				return wit_error(m.pos, 'error_duplicate_constructor', 'duplicate constructor in resource `${res.name}`')
			}
			has_constructor = true
			for t in m.results {
				ok := if t.kind == .result && t.items.len > 0 { t.items[0] } else { WitType{} }
				if ok.kind !in [.named, .own] || ok.name != res.name {
					return wit_error(t.pos, 'error_invalid_constructor', 'the constructor of `${res.name}` can only return `result<${res.name}>` or `result<${res.name}, E>`')
				}
			}
		} else {
			if m.name in names {
				return duplicate_name(m.pos, m.name, 'resource `${res.name}`')
			}
			names[m.name] = true
			if !m.is_static {
				for p in m.params {
					if p.name == 'self' {
						return duplicate_name(p.pos, p.name, 'the parameters of `${m.name}`; methods have an implicit `self`')
					}
				}
			}
		}
		r.check_func(scope, m, has_borrow)!
	}
}

fn (r Resolver) check_func(scope int, f WitFunc, has_borrow []bool) ! {
	mut names := UniqueNames{
		where: 'the parameters of `${f.name}`'
	}
	for p in f.params {
		names.add(p.name, p.pos)!
		r.check_type(scope, p.typ)!
	}
	for t in f.results {
		r.check_type(scope, t)!
		if r.contains_borrow(scope, t, has_borrow) {
			return wit_error(t.pos, 'error_borrow_in_result', 'the result of `${f.name}` contains a `borrow`')
		}
	}
}

fn (r Resolver) check_type(scope int, t WitType) ! {
	if (t.items.len != 1 && t.kind in [.list, .option]) || (t.items.len != 2 && t.kind == .map) {
		// only possible for types that were not created by the parser
		return wit_error(t.pos, 'error_invalid_type', 'wrong number of type arguments')
	}
	match t.kind {
		.named {
			r.lookup(scope, t.name, t.pos)!
		}
		.own, .borrow {
			origin := r.decls[r.origin(r.lookup(scope, t.name, t.pos)!)]
			// The kind of external types is not known.
			if !origin.is_use && origin.item.kind != .resource {
				return wit_error(t.pos, 'error_not_a_resource', '`${t}` needs a resource, but `${t.name}` is not one')
			}
		}
		.list {
			if size := t.size {
				if size == 0 {
					return wit_error(t.pos, 'error_empty_type', 'a fixed-length list cannot be empty')
				}
			}
		}
		.map {
			key := t.items[0]
			if key.kind != .prim || key.prim in ['f32', 'f64', 'error-context'] {
				return wit_error(key.pos, 'error_invalid_map_key', 'map keys have to be integers, `bool`, `char` or `string`')
			}
		}
		else {}
	}

	for item in t.items {
		r.check_type(scope, item)!
	}
}

// WorldNames are the imports or the exports of a world. Included names are part of them.
struct WorldNames {
mut:
	names  map[string]bool // functions, inline interfaces and types, in lowercase
	ifaces map[string]bool // interfaces that are named by a path
}

fn (r Resolver) check_worlds() ! {
	mut deps := [][]int{cap: r.doc.worlds.len}
	for w in r.doc.worlds {
		mut d := []int{}
		for inc in w.includes {
			included := r.included_world(inc)!
			if included >= 0 {
				d << included
			}
		}
		deps << d
	}
	order, cyclic := dependency_order(deps)
	if cyclic >= 0 {
		w := r.doc.worlds[cyclic]
		return wit_error(w.pos, 'error_cyclic_dependency', 'world `${w.name}` depends on itself')
	}
	mut imports := []WorldNames{len: deps.len}
	mut exports := []WorldNames{len: deps.len}
	for i in order {
		w := r.doc.worlds[i]
		for name, _ in r.scopes[r.world_scopes[i]].types {
			imports[i].names[name.to_lower()] = true
		}
		r.add_externs(mut imports[i], w.imports, 'the imports of world `${w.name}`')!
		r.add_externs(mut exports[i], w.exports, 'the exports of world `${w.name}`')!
		for inc in w.includes {
			included := r.included_world(inc)!
			if included < 0 {
				continue
			}
			mut renames := map[string]string{}
			for rename in inc.renames {
				name := rename.name.to_lower()
				if name !in imports[included].names && name !in exports[included].names {
					return wit_error(rename.pos, 'error_unresolved_include', '`${inc.path}` has no function, inline interface or type `${rename.name}`')
				}
				renames[name] = rename.alias.to_lower()
			}
			imports[i].include(imports[included], renames, inc, 'imports')!
			exports[i].include(exports[included], renames, inc, 'exports')!
		}
	}
}

// included_world returns the index of an included world, or -1 if it is external.
fn (r Resolver) included_world(inc WitInclude) !int {
	name := r.local_name(inc.path) or { return -1 }
	if i := r.worlds[name] {
		return i
	}
	if name in r.ifaces {
		return wit_error(inc.path.pos, 'error_unknown_include', '`${inc.path}` is an interface, not a world')
	}
	if r.partial {
		return -1
	}
	return wit_error(inc.path.pos, 'error_unknown_include', 'include of the unknown world `${inc.path}`')
}

fn (r Resolver) add_externs(mut names WorldNames, externs []WitExtern, where string) ! {
	for e in externs {
		if path := e.path {
			target := r.interface_at(path)!
			key := if target.scope >= 0 { r.scopes[target.scope].name } else { target.external }
			if key in names.ifaces {
				return duplicate_name(e.pos, path.str(), where)
			}
			names.ifaces[key] = true
			continue
		}
		if e.name.to_lower() in names.names {
			return duplicate_name(e.pos, e.name, where)
		}
		names.names[e.name.to_lower()] = true
	}
}

fn (mut w WorldNames) include(other WorldNames, renames map[string]string, inc WitInclude, kind string) ! {
	for name, _ in other.names {
		new_name := renames[name] or { name }
		if new_name in w.names {
			return wit_error(inc.path.pos, 'error_duplicate_name', 'the ${kind} of `${inc.path}` have the name `${new_name}`, which is already used')
		}
		w.names[new_name] = true
	}
	for path, _ in other.ifaces {
		w.ifaces[path] = true
	}
}

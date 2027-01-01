module wit

// escape_id returns `name` as a WIT identifier, with a `%` if it is a keyword.
fn escape_id(name string) string {
	// `map` is a keyword only in newer versions of WIT
	return if name in wit_keywords || name == 'map' { '%${name}' } else { name }
}

// str returns the type in WIT syntax.
pub fn (t WitType) str() string {
	args := t.items.map(it.str()).join(', ')
	match t.kind {
		.prim {
			return t.prim
		}
		.named {
			return escape_id(t.name)
		}
		.absent {
			return '_'
		}
		.own {
			return 'own<${escape_id(t.name)}>'
		}
		.borrow {
			return 'borrow<${escape_id(t.name)}>'
		}
		.list {
			if size := t.size {
				return 'list<${args}, ${size}>'
			}
			return 'list<${args}>'
		}
		.option {
			return 'option<${args}>'
		}
		.tuple {
			return 'tuple<${args}>'
		}
		.map {
			return 'map<${args}>'
		}
		.result {
			return if t.items.len == 0 { 'result' } else { 'result<${args}>' }
		}
		.future {
			return if t.items.len == 0 { 'future' } else { 'future<${args}>' }
		}
		.stream {
			return if t.items.len == 0 { 'stream' } else { 'stream<${args}>' }
		}
	}
}

// str returns the path in WIT syntax.
pub fn (p WitPath) str() string {
	if p.namespace == '' {
		return escape_id(p.name)
	}
	version := if p.version != '' { '@${p.version}' } else { '' }
	return '${escape_id(p.namespace)}:${escape_id(p.package)}/${escape_id(p.name)}${version}'
}

// str returns the attribute in WIT syntax.
pub fn (a WitAttr) str() string {
	if a.name == 'unstable' {
		return '@unstable(feature = ${escape_id(a.value)})'
	}
	return '@${a.name}(version = ${a.value})'
}

// str returns the item in WIT syntax.
pub fn (u WitUseItem) str() string {
	return if u.alias != '' {
		'${escape_id(u.name)} as ${escape_id(u.alias)}'
	} else {
		escape_id(u.name)
	}
}

// signature_str returns the part of the function after its name and modifiers.
fn (f WitFunc) signature_str() string {
	params := f.params.map('${escape_id(it.name)}: ${it.typ}').join(', ')
	return if f.results.len > 0 { '(${params}) -> ${f.results[0]}' } else { '(${params})' }
}

// str returns the function in WIT syntax, without its attributes.
pub fn (f WitFunc) str() string {
	if f.is_constructor {
		return 'constructor${f.signature_str()};'
	}
	static_ := if f.is_static { 'static ' } else { '' }
	async := if f.is_async { 'async ' } else { '' }
	return '${escape_id(f.name)}: ${static_}${async}func${f.signature_str()};'
}

struct Printer {
mut:
	lines  []string
	indent string
}

fn (mut p Printer) line(s string) {
	p.lines << if s == '' { '' } else { p.indent + s }
}

fn (mut p Printer) open(s string) {
	p.line('${s} {')
	p.indent += '\t'
}

fn (mut p Printer) close() {
	p.indent = p.indent[1..]
	p.line('}')
}

fn (mut p Printer) attrs(attrs []WitAttr) {
	for a in attrs {
		p.line(a.str())
	}
}

fn (mut p Printer) items(items []WitItem) {
	for it in items {
		p.attrs(it.attrs)
		name := escape_id(it.name())
		match it.kind {
			.func {
				if f := it.func {
					p.line(f.str())
				}
			}
			.use {
				if u := it.use_ {
					p.line('use ${u.path}.{${u.items.map(it.str()).join(', ')}};')
				}
			}
			.type_alias {
				if t := it.type_def {
					p.line('type ${name} = ${t.typ};')
				}
			}
			.record {
				if r := it.record {
					p.open('record ${name}')
					for f in r.fields {
						p.line('${escape_id(f.name)}: ${f.typ},')
					}
					p.close()
				}
			}
			.enum_ {
				if e := it.enum_ {
					p.line('enum ${name} { ${e.cases.map(escape_id(it.name)).join(', ')} }')
				}
			}
			.flags {
				if f := it.flags {
					p.line('flags ${name} { ${f.flags.map(escape_id(it.name)).join(', ')} }')
				}
			}
			.variant {
				if v := it.variant {
					mut cases := []string{}
					for c in v.cases {
						cases << if t := c.typ {
							'${escape_id(c.name)}(${t})'
						} else {
							escape_id(c.name)
						}
					}
					p.line('variant ${name} { ${cases.join(', ')} }')
				}
			}
			.resource {
				if r := it.resource {
					if r.methods.len == 0 {
						p.line('resource ${name};')
						continue
					}
					p.open('resource ${name}')
					for m in r.methods {
						p.attrs(m.attrs)
						p.line(m.str())
					}
					p.close()
				}
			}
		}
	}
}

fn (mut p Printer) externs(keyword string, externs []WitExtern) {
	for e in externs {
		p.attrs(e.attrs)
		if f := e.func {
			p.line('${keyword} ${f}')
		} else if iface := e.inline {
			p.open('${keyword} ${escape_id(e.name)}: interface')
			p.items(iface.items)
			p.close()
		} else if path := e.path {
			p.line('${keyword} ${path};')
		}
	}
}

// str returns the document as WIT source. Parsing it gives an equal document.
// Comments are not part of the document, so they are not printed.
pub fn (d WitDoc) str() string {
	mut p := Printer{}
	if d.package.name != '' {
		version := if d.package.version != '' { '@${d.package.version}' } else { '' }
		p.line('package ${escape_id(d.package.namespace)}:${escape_id(d.package.name)}${version};')
	}
	for u in d.uses {
		alias := if u.alias != '' { ' as ${escape_id(u.alias)}' } else { '' }
		p.line('use ${u.path}${alias};')
	}
	for iface in d.interfaces {
		p.line('')
		p.attrs(iface.attrs)
		p.open('interface ${escape_id(iface.name)}')
		p.items(iface.items)
		p.close()
	}
	for w in d.worlds {
		p.line('')
		p.attrs(w.attrs)
		p.open('world ${escape_id(w.name)}')
		for inc in w.includes {
			p.attrs(inc.attrs)
			if inc.renames.len > 0 {
				p.line('include ${inc.path} with { ${inc.renames.map(it.str()).join(', ')} }')
			} else {
				p.line('include ${inc.path};')
			}
		}
		p.items(w.items)
		p.externs('import', w.imports)
		p.externs('export', w.exports)
		p.close()
	}
	p.line('')
	return p.lines.join('\n')
}

module wit

import strconv

// max_type_depth limits the nesting of types like `list<list<u8>>`, because the parser,
// the validator and the generators are recursive.
const max_type_depth = 128

// Parser builds a document from tokens.
pub struct Parser {
pub:
	toks []Token
mut:
	idx        int
	type_depth int
}

// new_parser returns a parser for the result of `Lexer.tokenize`.
pub fn new_parser(toks []Token) Parser {
	return Parser{
		toks: toks
	}
}

// parse parses a WIT file. Errors are of type `WitError`.
// It only checks the syntax, use `validate` to check the meaning of the document.
pub fn parse(src string) !WitDoc {
	mut l := new_lexer(src)
	toks := l.tokenize()!
	mut p := new_parser(toks)
	return p.parse_doc()
}

fn (p Parser) peek() Token {
	return if p.idx < p.toks.len { p.toks[p.idx] } else { Token{} }
}

fn (mut p Parser) next() Token {
	t := p.peek()
	if p.idx < p.toks.len {
		p.idx++
	}
	return t
}

fn (t Token) describe() string {
	return match t.kind {
		.eof { 'the end of the file' }
		.ident {
			if t.escaped { '`%${t.val}`' } else { '`${t.val}`' }
		}
		else { '`${t.val}`' }
	}
}

fn (p Parser) expected(what string) IError {
	return wit_error(p.peek().pos, 'error_syntax', 'expected ${what}, found ${p.peek().describe()}')
}

fn (p Parser) unsupported(pos WitPos, what string) IError {
	return wit_error(pos, 'error_unsupported', '${what} are not supported')
}

fn (p Parser) at_punct(v string) bool {
	t := p.peek()
	return t.kind == .punct && t.val == v
}

// at_word reports whether the next token is the unescaped word `v`.
fn (p Parser) at_word(v string) bool {
	t := p.peek()
	return t.kind == .ident && !t.escaped && t.val == v
}

fn (mut p Parser) accept_punct(v string) bool {
	if p.at_punct(v) {
		p.idx++
		return true
	}
	return false
}

fn (mut p Parser) accept_word(v string) bool {
	if p.at_word(v) {
		p.idx++
		return true
	}
	return false
}

fn (mut p Parser) expect_punct(v string) ! {
	if !p.accept_punct(v) {
		return p.expected('`${v}`')
	}
}

fn (mut p Parser) expect_word(v string) ! {
	if !p.accept_word(v) {
		return p.expected('`${v}`')
	}
}

// identifier parses a name. Keywords have to be escaped with `%`.
fn (mut p Parser) identifier() !string {
	t := p.peek()
	if t.kind != .ident {
		return p.expected('an identifier')
	}
	if !t.escaped && t.val in wit_keywords {
		return wit_error(t.pos, 'error_syntax', 'expected an identifier, found the keyword `${t.val}`; write `%${t.val}` to use it as a name')
	}
	p.idx++
	return t.val
}

// more_items reports whether the list that ends with `close` has another item, and skips
// `close` otherwise. `first` is true before the first item. A trailing comma is allowed.
fn (mut p Parser) more_items(close string, first bool) !bool {
	if p.accept_punct(close) {
		return false
	}
	if !first {
		if !p.accept_punct(',') {
			return p.expected('`,` or `${close}`')
		}
		return !p.accept_punct(close)
	}
	return true
}

fn (mut p Parser) parse_doc() !WitDoc {
	mut doc := WitDoc{}
	attrs := p.attributes()!
	if p.at_word('package') {
		pos := p.next().pos
		if attrs.len > 0 {
			return wit_error(attrs[0].pos, 'error_syntax', 'a package cannot have attributes')
		}
		doc.package = p.package_name()!
		if p.at_punct('{') {
			return p.unsupported(pos, 'nested packages')
		}
		p.expect_punct(';')!
	} else if attrs.len > 0 {
		p.idx = 0
	}
	for p.peek().kind != .eof {
		item_attrs := p.attributes()!
		pos := p.peek().pos
		if p.accept_word('interface') {
			mut iface := WitInterface{
				pos:   p.peek().pos
				name:  p.identifier()!
				attrs: item_attrs
			}
			iface.items = p.interface_body()!
			doc.interfaces << iface
		} else if p.accept_word('world') {
			doc.worlds << p.parse_world(item_attrs)!
		} else if p.accept_word('use') {
			if item_attrs.len > 0 {
				return wit_error(item_attrs[0].pos, 'error_syntax', 'a file level `use` cannot have attributes')
			}
			mut u := WitTopUse{
				path: p.path()!
			}
			if p.accept_word('as') {
				u.alias = p.identifier()!
			}
			p.expect_punct(';')!
			doc.uses << u
		} else if p.at_word('package') {
			return p.unsupported(pos, 'nested packages')
		} else {
			return p.expected('`interface`, `world` or `use`')
		}
	}
	return doc
}

// attributes parses feature gates.
fn (mut p Parser) attributes() ![]WitAttr {
	mut attrs := []WitAttr{}
	for p.accept_punct('@') {
		t := p.peek()
		key := match t.val {
			'since', 'deprecated' { 'version' }
			'unstable' { 'feature' }
			else { return wit_error(t.pos, 'error_syntax', 'unknown attribute ${t.describe()}') }
		}

		p.idx++
		p.expect_punct('(')!
		p.expect_word(key)!
		p.expect_punct('=')!
		value := if key == 'feature' {
			p.identifier()!
		} else {
			p.version()!
		}
		p.expect_punct(')')!
		attrs << WitAttr{
			name:  t.val
			value: value
			pos:   t.pos
		}
	}
	return attrs
}

fn (mut p Parser) version() !string {
	if p.peek().kind != .version {
		return p.expected('a version')
	}
	return p.next().val
}

// package_name parses `namespace:name` and an optional version.
fn (mut p Parser) package_name() !WitPackage {
	pos := p.peek().pos
	namespace := p.identifier()!
	p.expect_punct(':')!
	name := p.identifier()!
	if p.at_punct(':') || p.at_punct('/') {
		return p.unsupported(p.peek().pos, 'nested package names')
	}
	version := if p.accept_punct('@') { p.version()! } else { '' }
	return WitPackage{
		namespace: namespace
		name:      name
		version:   version
		pos:       pos
	}
}

// path parses `name` or `namespace:package/name`, which can have a version.
fn (mut p Parser) path() !WitPath {
	pos := p.peek().pos
	first := p.identifier()!
	if !p.accept_punct(':') {
		return WitPath{
			name: first
			pos:  pos
		}
	}
	package := p.identifier()!
	p.expect_punct('/')!
	name := p.identifier()!
	if p.at_punct('/') {
		return p.unsupported(p.peek().pos, 'nested package names')
	}
	version := if p.accept_punct('@') { p.version()! } else { '' }
	return WitPath{
		namespace: first
		package:   package
		name:      name
		version:   version
		pos:       pos
	}
}

fn (mut p Parser) interface_body() ![]WitItem {
	mut items := []WitItem{}
	p.expect_punct('{')!
	for !p.accept_punct('}') {
		attrs := p.attributes()!
		if p.at_type_item() {
			items << p.type_item(attrs)!
			continue
		}
		f := p.named_func(false)!
		items << WitItem{
			kind:  .func
			func:  f
			attrs: attrs
			pos:   f.pos
		}
	}
	return items
}

// at_type_item reports whether a `use` or a type declaration follows.
fn (p Parser) at_type_item() bool {
	return ['use', 'type', 'record', 'variant', 'enum', 'flags', 'resource'].any(p.at_word(it))
}

// type_item parses a `use` or a type declaration.
fn (mut p Parser) type_item(attrs []WitAttr) !WitItem {
	keyword := p.next()
	pos := p.peek().pos
	if keyword.val == 'use' {
		return WitItem{
			kind:  .use
			use_:  p.parse_use()!
			attrs: attrs
			pos:   pos
		}
	}
	name := p.identifier()!
	mut item := WitItem{
		attrs: attrs
		pos:   pos
	}
	match keyword.val {
		'type' {
			p.expect_punct('=')!
			item.kind = .type_alias
			item.type_def = WitTypeDef{
				name: name
				typ:  p.parse_type()!
			}
			p.expect_punct(';')!
		}
		'record' {
			item.kind = .record
			item.record = WitRecord{
				name:   name
				fields: p.record_fields()!
			}
		}
		'variant' {
			item.kind = .variant
			item.variant = WitVariant{
				name:  name
				cases: p.variant_cases()!
			}
		}
		'enum' {
			item.kind = .enum_
			item.enum_ = WitEnum{
				name:  name
				cases: p.names()!
			}
		}
		'flags' {
			item.kind = .flags
			item.flags = WitFlags{
				name:  name
				flags: p.names()!
			}
		}
		else {
			item.kind = .resource
			item.resource = WitResource{
				name:    name
				methods: p.resource_members()!
			}
		}
	}

	return item
}

fn (mut p Parser) parse_use() !WitUse {
	mut u := WitUse{
		path: p.path()!
	}
	p.expect_punct('.')!
	p.expect_punct('{')!
	u.items = p.renames(false)!
	p.expect_punct(';')!
	return u
}

// renames parses the `a, b as c }` of a `use` or `include`.
fn (mut p Parser) renames(need_alias bool) ![]WitUseItem {
	mut items := []WitUseItem{}
	for p.more_items('}', items.len == 0)! {
		mut item := WitUseItem{
			pos:  p.peek().pos
			name: p.identifier()!
		}
		if need_alias && !p.at_word('as') {
			return p.expected('`as`')
		}
		if p.accept_word('as') {
			item.alias = p.identifier()!
		}
		items << item
	}
	return items
}

fn (mut p Parser) names() ![]WitName {
	mut names := []WitName{}
	p.expect_punct('{')!
	for p.more_items('}', names.len == 0)! {
		names << WitName{
			pos:  p.peek().pos
			name: p.identifier()!
		}
	}
	return names
}

fn (mut p Parser) record_fields() ![]WitField {
	mut fields := []WitField{}
	p.expect_punct('{')!
	for p.more_items('}', fields.len == 0)! {
		pos := p.peek().pos
		name := p.identifier()!
		p.expect_punct(':')!
		fields << WitField{
			name: name
			typ:  p.parse_type()!
			pos:  pos
		}
	}
	return fields
}

fn (mut p Parser) variant_cases() ![]WitVariantCase {
	mut cases := []WitVariantCase{}
	p.expect_punct('{')!
	for p.more_items('}', cases.len == 0)! {
		mut case := WitVariantCase{
			pos:  p.peek().pos
			name: p.identifier()!
		}
		if p.accept_punct('(') {
			case.typ = p.parse_type()!
			p.expect_punct(')')!
		}
		cases << case
	}
	return cases
}

fn (mut p Parser) resource_members() ![]WitFunc {
	mut members := []WitFunc{}
	if p.accept_punct(';') {
		return members
	}
	p.expect_punct('{')!
	for !p.accept_punct('}') {
		attrs := p.attributes()!
		pos := p.peek().pos
		mut f := WitFunc{}
		if p.accept_word('constructor') {
			f = p.signature()!
			f.name = 'constructor'
			f.is_constructor = true
			f.pos = pos
			p.expect_punct(';')!
		} else {
			f = p.named_func(true)!
		}
		f.attrs = attrs
		members << f
	}
	return members
}

// named_func parses `name: [static] [async] func(...) -> T;`.
fn (mut p Parser) named_func(in_resource bool) !WitFunc {
	pos := p.peek().pos
	name := p.identifier()!
	p.expect_punct(':')!
	is_static := in_resource && p.accept_word('static')
	return p.func_type(name, pos, is_static)
}

// func_type parses `[async] func(...) -> T;`.
fn (mut p Parser) func_type(name string, pos WitPos, is_static bool) !WitFunc {
	is_async := p.accept_word('async')
	p.expect_word('func')!
	mut f := p.signature()!
	p.expect_punct(';')!
	f.name = name
	f.pos = pos
	f.is_static = is_static
	f.is_async = is_async
	return f
}

fn (mut p Parser) signature() !WitFunc {
	mut f := WitFunc{}
	p.expect_punct('(')!
	for p.more_items(')', f.params.len == 0)! {
		pos := p.peek().pos
		name := p.identifier()!
		p.expect_punct(':')!
		f.params << WitParam{
			name: name
			typ:  p.parse_type()!
			pos:  pos
		}
	}
	if p.accept_punct('->') {
		f.results << p.parse_type()!
	}
	return f
}

fn (mut p Parser) parse_type() !WitType {
	p.type_depth++
	defer {
		p.type_depth--
	}
	t := p.peek()
	if p.type_depth > max_type_depth {
		return wit_error(t.pos, 'error_nesting_too_deep', 'types are nested more than ${max_type_depth} levels deep')
	}
	if t.kind != .ident {
		return p.expected('a type')
	}
	if t.escaped || (t.val !in wit_keywords && t.val != 'map') {
		p.idx++
		return WitType{
			kind: .named
			name: t.val
			pos:  t.pos
		}
	}
	p.idx++
	if is_prim_name(t.val) || t.val == 'error-context' {
		return WitType{
			kind: .prim
			prim: t.val
			pos:  t.pos
		}
	}
	mut typ := WitType{
		pos: t.pos
	}
	match t.val {
		'result' {
			typ.kind = .result
			if p.accept_punct('<') {
				absent_pos := p.peek().pos
				if p.accept_punct('_') {
					typ.items << WitType{
						kind: .absent
						pos:  absent_pos
					}
					p.expect_punct(',')!
					typ.items << p.parse_type()!
				} else {
					typ.items << p.parse_type()!
					if p.accept_punct(',') {
						typ.items << p.parse_type()!
					}
				}
				p.expect_punct('>')!
			}
		}
		'future', 'stream' {
			typ.kind = if t.val == 'future' { WitTypeKind.future } else { .stream }
			if p.accept_punct('<') {
				typ.items << p.parse_type()!
				p.expect_punct('>')!
			}
		}
		'own', 'borrow' {
			typ.kind = if t.val == 'own' { WitTypeKind.own } else { .borrow }
			p.expect_punct('<')!
			typ.name = p.identifier()!
			p.expect_punct('>')!
		}
		'option' {
			typ.kind = .option
			p.expect_punct('<')!
			typ.items << p.parse_type()!
			p.expect_punct('>')!
		}
		'list' {
			typ.kind = .list
			p.expect_punct('<')!
			typ.items << p.parse_type()!
			if p.accept_punct(',') {
				size := p.peek()
				if size.kind != .integer {
					return p.expected('the length of the list')
				}
				typ.size = u32(strconv.parse_uint(size.val, 10, 32) or {
					return wit_error(size.pos, 'error_syntax', 'the list length `${size.val}` is too large')
				})
				p.idx++
			}
			p.expect_punct('>')!
		}
		'map' {
			if !p.at_punct('<') {
				// `map` is not a keyword
				typ.kind = .named
				typ.name = t.val
				return typ
			}
			p.idx++
			typ.kind = .map
			typ.items << p.parse_type()!
			p.expect_punct(',')!
			typ.items << p.parse_type()!
			p.expect_punct('>')!
		}
		'tuple' {
			typ.kind = .tuple
			p.expect_punct('<')!
			for p.more_items('>', typ.items.len == 0)! {
				typ.items << p.parse_type()!
			}
		}
		else {
			p.idx--
			return p.expected('a type')
		}
	}

	return typ
}

fn (mut p Parser) parse_world(attrs []WitAttr) !WitWorld {
	mut w := WitWorld{
		pos:   p.peek().pos
		name:  p.identifier()!
		attrs: attrs
	}
	p.expect_punct('{')!
	for !p.accept_punct('}') {
		item_attrs := p.attributes()!
		if p.accept_word('import') {
			w.imports << p.parse_extern(item_attrs)!
		} else if p.accept_word('export') {
			w.exports << p.parse_extern(item_attrs)!
		} else if p.accept_word('include') {
			w.includes << p.parse_include(item_attrs)!
		} else if p.at_type_item() {
			w.items << p.type_item(item_attrs)!
		} else {
			return p.expected('`import`, `export`, `include`, `use` or a type declaration')
		}
	}
	return w
}

// parse_extern parses what follows `import` or `export`.
fn (mut p Parser) parse_extern(attrs []WitAttr) !WitExtern {
	pos := p.peek().pos
	mut e := WitExtern{
		attrs: attrs
		pos:   pos
	}
	if p.idx + 2 < p.toks.len && p.toks[p.idx + 1].kind == .punct && p.toks[p.idx + 1].val == ':' {
		kind := p.toks[p.idx + 2]
		if kind.kind == .ident && !kind.escaped && kind.val in ['interface', 'func', 'async'] {
			e.name = p.identifier()!
			p.expect_punct(':')!
			if p.accept_word('interface') {
				e.inline = WitInterface{
					name:  e.name
					items: p.interface_body()!
					pos:   pos
				}
			} else {
				e.func = p.func_type(e.name, pos, false)!
			}
			return e
		}
	}
	e.path = p.path()!
	p.expect_punct(';')!
	return e
}

// parse_include parses `path;` or `path with { a as b }`.
fn (mut p Parser) parse_include(attrs []WitAttr) !WitInclude {
	mut inc := WitInclude{
		path:  p.path()!
		attrs: attrs
	}
	if p.accept_word('with') {
		p.expect_punct('{')!
		inc.renames = p.renames(true)!
	} else {
		p.expect_punct(';')!
	}
	return inc
}

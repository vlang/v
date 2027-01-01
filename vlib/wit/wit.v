module wit

// The AST of a WIT (WebAssembly Interface Types) document.
//
// Identifiers are stored without the `%` that escapes keywords in WIT source;
// the printer adds it back where it is needed.

// WitPos is the 1-based line and byte column of a node in the source.
// It is zero for nodes that were not created by the parser.
pub struct WitPos {
pub:
	line   int
	column int
}

// == reports whether two positions are equal. Positions are not part of the meaning of
// a document, so all of them are equal: comparing two ASTs compares their contents.
pub fn (a WitPos) == (b WitPos) bool {
	return true
}

// WitError is the error returned by `parse`, `validate` and `WitDoc.to_v`.
pub struct WitError {
	Error
pub:
	code    string // a stable identifier, like `error_syntax` or `error_unknown_type`
	message string
	line    int // 1-based; 0 when the position is not known
	column  int // 1-based, in bytes; 0 when the position is not known
}

// msg returns the error as `line:column: code: message`.
pub fn (e WitError) msg() string {
	if e.line == 0 {
		return '${e.code}: ${e.message}'
	}
	return '${e.line}:${e.column}: ${e.code}: ${e.message}'
}

fn wit_error(pos WitPos, code string, message string) IError {
	return WitError{
		code:    code
		message: message
		line:    pos.line
		column:  pos.column
	}
}

// WitTypeKind is the kind of a type reference.
pub enum WitTypeKind {
	prim   // a primitive type or `error-context`, see `WitType.prim`
	list   // `list<T>`, or `list<T, N>` when `WitType.size` is set
	option // `option<T>`
	result // `result`, `result<T>`, `result<_, E>` or `result<T, E>`
	tuple  // `tuple<T, ...>`
	own    // `own<R>`; `WitType.name` is the resource
	borrow // `borrow<R>`; `WitType.name` is the resource
	future // `future` or `future<T>`
	stream // `stream` or `stream<T>`
	map    // `map<K, V>`
	named  // a reference to a declared type, see `WitType.name`
	absent // the `_` of `result<_, E>`
}

// WitType is a reference to a type.
pub struct WitType {
pub mut:
	kind  WitTypeKind
	prim  string
	items []WitType // type arguments
	name  string
	size  ?u32 // the length of a fixed-length list
	pos   WitPos
}

// prim_type returns a reference to the primitive type `s`.
pub fn prim_type(s string) WitType {
	return WitType{
		kind: .prim
		prim: s
	}
}

// named_type returns a reference to the declared type `s`.
pub fn named_type(s string) WitType {
	return WitType{
		kind: .named
		name: s
	}
}

// WitAttr is a feature gate: `@since(version = V)`, `@unstable(feature = F)`
// or `@deprecated(version = V)`.
pub struct WitAttr {
pub mut:
	name  string // `since`, `unstable` or `deprecated`
	value string // the version or the feature
	pos   WitPos
}

// WitName is a name without other data: an enum case or a flag.
pub struct WitName {
pub mut:
	name string
	pos  WitPos
}

// WitParam is a function parameter.
pub struct WitParam {
pub mut:
	name string
	typ  WitType
	pos  WitPos
}

// WitField is a record field.
pub struct WitField {
pub mut:
	name string
	typ  WitType
	pos  WitPos
}

// WitFunc is a function of an interface or a world, or a member of a resource.
pub struct WitFunc {
pub mut:
	name           string // `constructor` for constructors
	params         []WitParam
	results        []WitType // empty, or the single result type
	attrs          []WitAttr // only used for resource members
	is_static      bool
	is_async       bool
	is_constructor bool
	pos            WitPos
}

// WitRecord is a `record` declaration.
pub struct WitRecord {
pub mut:
	name   string
	fields []WitField
}

// WitVariantCase is a case of a variant, with its optional payload.
pub struct WitVariantCase {
pub mut:
	name string
	typ  ?WitType
	pos  WitPos
}

// WitVariant is a `variant` declaration.
pub struct WitVariant {
pub mut:
	name  string
	cases []WitVariantCase
}

// WitEnum is an `enum` declaration.
pub struct WitEnum {
pub mut:
	name  string
	cases []WitName
}

// WitFlags is a `flags` declaration.
pub struct WitFlags {
pub mut:
	name  string
	flags []WitName
}

// WitResource is a `resource` declaration.
pub struct WitResource {
pub mut:
	name    string
	methods []WitFunc // methods, static functions and the constructor
}

// WitTypeDef is a type alias: `type name = typ;`.
pub struct WitTypeDef {
pub mut:
	name string
	typ  WitType
}

// WitPath names an interface or a world: `name` or `namespace:package/name@version`.
pub struct WitPath {
pub mut:
	namespace string // empty for plain names
	package   string // empty for plain names
	name      string
	version   string
	pos       WitPos
}

// WitUseItem is one imported name of a `use`, with its optional `as` alias.
pub struct WitUseItem {
pub mut:
	name  string
	alias string
	pos   WitPos
}

// local_name returns the name the item is visible under in the importing interface.
pub fn (u WitUseItem) local_name() string {
	return if u.alias != '' { u.alias } else { u.name }
}

// WitUse imports types of another interface: `use path.{a, b as c};`.
pub struct WitUse {
pub mut:
	path  WitPath
	items []WitUseItem
}

// WitItemKind is the kind of an interface or world item.
pub enum WitItemKind {
	func
	record
	variant
	enum_
	flags
	resource
	type_alias
	use
}

// WitItem is an item of an interface, or a type declaration or `use` of a world.
// The field that corresponds to `kind` is set.
pub struct WitItem {
pub mut:
	kind     WitItemKind
	func     ?WitFunc
	record   ?WitRecord
	variant  ?WitVariant
	enum_    ?WitEnum
	flags    ?WitFlags
	resource ?WitResource
	type_def ?WitTypeDef
	use_     ?WitUse
	attrs    []WitAttr
	pos      WitPos
}

// name returns the name the item declares. It is empty for `use` items.
pub fn (it WitItem) name() string {
	match it.kind {
		.func {
			if f := it.func {
				return f.name
			}
		}
		.record {
			if r := it.record {
				return r.name
			}
		}
		.variant {
			if v := it.variant {
				return v.name
			}
		}
		.enum_ {
			if e := it.enum_ {
				return e.name
			}
		}
		.flags {
			if f := it.flags {
				return f.name
			}
		}
		.resource {
			if r := it.resource {
				return r.name
			}
		}
		.type_alias {
			if t := it.type_def {
				return t.name
			}
		}
		.use {}
	}

	return ''
}

// WitInterface is an interface. `name` is the import or export name for interfaces that
// are declared inline in a world.
pub struct WitInterface {
pub mut:
	name  string
	items []WitItem
	attrs []WitAttr
	pos   WitPos
}

// WitExtern is an import or an export of a world. Exactly one of `path`, `func` and
// `inline` is set.
pub struct WitExtern {
pub mut:
	name   string        // the name of a function or an inline interface
	path   ?WitPath      // `import path;`
	func   ?WitFunc      // `import name: func();`
	inline ?WitInterface // `import name: interface { ... }`
	attrs  []WitAttr
	pos    WitPos
}

// WitInclude includes another world: `include path with { old as new }`.
pub struct WitInclude {
pub mut:
	path    WitPath
	renames []WitUseItem
	attrs   []WitAttr
}

// WitWorld is a world.
pub struct WitWorld {
pub mut:
	name     string
	imports  []WitExtern
	exports  []WitExtern
	includes []WitInclude
	items    []WitItem // `use` items and type declarations
	attrs    []WitAttr
	pos      WitPos
}

// WitPackage is the package declaration. `name` is empty when a file has none.
pub struct WitPackage {
pub mut:
	namespace string
	name      string
	version   string
	pos       WitPos
}

// WitTopUse is a file level `use path as alias;`, which gives an interface a local name.
pub struct WitTopUse {
pub mut:
	path  WitPath
	alias string
}

// local_name returns the name the interface is visible under in the file.
pub fn (u WitTopUse) local_name() string {
	return if u.alias != '' { u.alias } else { u.path.name }
}

// WitDoc is a parsed WIT file.
pub struct WitDoc {
pub mut:
	package    WitPackage
	uses       []WitTopUse
	interfaces []WitInterface
	worlds     []WitWorld
}

// is_prim_name reports whether `s` is the name of a primitive type.
pub fn is_prim_name(s string) bool {
	return s in ['bool', 'u8', 'u16', 'u32', 'u64', 's8', 's16', 's32', 's64', 'f32', 'f64', 'char',
		'string']
}

// wit_keywords are the reserved words of WIT. They need a `%` prefix as identifiers.
const wit_keywords = ['use', 'type', 'func', 'u8', 'u16', 'u32', 'u64', 's8', 's16', 's32', 's64',
	'f32', 'f64', 'char', 'bool', 'string', 'resource', 'own', 'borrow', 'record', 'flags', 'variant',
	'enum', 'list', 'option', 'result', 'tuple', 'future', 'stream', 'error-context', 'as', 'from',
	'static', 'interface', 'import', 'export', 'world', 'package', 'constructor', 'include', 'with',
	'async']

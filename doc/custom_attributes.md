# Attribute schemas

A struct marked with `@[attribute]` declares a metadata schema. Schemas cannot be initialized,
embedded, or supplied as generic type arguments. This restriction covers generic types,
function and method calls, and generic functions taken as values.

An `@[attribute: 'target']` marker restricts a schema to declaration kinds. Supported
targets are `fn`, `method`, `struct`, `union`, `enum`, `field`, `value`, `interface`,
`module`, `const`, `global`, `type`, `alias`, and `sumtype`. Compatibility shims keep
Phase 0 validation stable: `fn` covers methods, `struct` covers unions, and `type`
covers `alias` and `sumtype`. A use on any other kind is a compile error.

## Repeatable attributes

Add `repeatable` to a schema declaration to allow more than one use on the same target.
Each use binds and checks its own arguments. Compile-time reflection visits the uses
in source order.

```v
@[attribute: 'fn'; repeatable]
struct Flag {
	param         string
	default_value bool
}

@[Flag(param: 'first', default_value: true)]
@[Flag(param: 'second', default_value: false)]
fn run(first bool, second bool) {}
```

The two calls can also go in a single `@[...]` group with a semicolon between them.
Without `repeatable`, a schema can appear once per target. Two import aliases for the
same schema count as the same type.

## Unknown attribute names

An attribute that is neither a builtin nor a registered schema causes a compile error
([vlang/rfcs#35](https://github.com/vlang/rfcs/pull/35)):

```text
unknown attribute `Rout`. Did you mean `Route`? Unvalidated attributes are not allowed;
declare a schema with `@[attribute]` or drop the attribute.
```

The checker suggests a qualified name when a schema with that name exists in another
module. It also suggests close matches among schema and builtin names. An attribute call
`@[Name(args)]` produces one error for the unknown name.

Whole-string metadata such as `@['legacy']` remains valid. Independently written names,
such as `@[foo; foo_bar]`, are checked separately, even when one name prefixes another.

Struct attributes such as `heap`, `minify`, and `autostr` are builtins and do not require schemas.

The standard `flag` module's metadata names, including `doc`, `xdoc`, `footer`, `name`,
`version`, and `ignore`, are recognized builtins and do not require a custom attribute schema.

The `viltrum.protobuf` field attribute `pb` selects a field number or omits the field with
`@[pb: '-']`.

The `veb` metadata names `description` and `example`, and its HTTP method attributes, including
`connect` and `trace`, are also recognized. Builtin names are case-sensitive.

## Structured reflection on fields and enum values

Struct fields and enum values expose the same typed `.attributes` view as
declarations, alongside the legacy `.attrs` (`[]string`), which is deprecated
and warns when read in a compile-time field loop:

```v
struct Cfg {
	user_name string @[json: 'userName'; required]
}

fn main() {
	$for field in Cfg.fields {
		$for a in field.attributes {
			// user_name: json|true|userName, then user_name: required|false|
			println('${field.name}: ${a.name}|${a.has_arg}|${a.arg}')
		}
	}
}
```

Each element is a `VAttribute` with `name`/`has_arg`/`arg`/`kind`, exactly
like `Type.attributes` on declarations: `@['x']` has the `.string` kind and
`@[x]` the `.plain` kind. A runtime `for a in field.attributes` reads the same
values.

## Reading attributes at compile time

An attribute whose name matches a registered schema exposes its fields when a
`$for attr in X.attributes` loop is unrolled.
Narrow with `$if attr is Schema` before touching schema fields; other names
keep the `VAttribute` view (`name`/`has_arg`/`arg`/`kind`) exactly as before:

```v
@[attribute]
struct Route {
	path   string
	method string
}

@[Route('/index', method: 'get')]
@[deprecated: 'old']
fn index() {}

fn main() {
	$for attr in index.attributes {
		$if attr is Route {
			println('route: ${attr.path} ${attr.method}')
		} $else {
			println('other: ${attr.name}')
		}
	}
}
```

Supported schema field types are `string`, integer types (including `uint` and `rune`),
`bool`, enums, and aliases of those types. Argument values may be literals or
const expressions: a bare or module-qualified const name whose type matches the
field is accepted, and an invalid const use is a compile error. Simple string,
integer, boolean, and enum consts resolve to literals for typed comptime
materialization; complex const expressions remain legacy where they cannot bind.

Attribute uses accept call syntax `@[Route('/index', method: 'get')]` and the
equivalent struct-literal spelling `@[Route{path: '/index', method: 'get'}]`.
Both desugar to the same flattened pieces, so the checker, comptime narrowing,
and `v fmt` treat them identically. A use the checker rejects (unknown field,
wrong arity) keeps the legacy pieces
so the checker diagnostic stays authoritative. Copies of the loop variable
(`r := attr`) keep the `VAttribute` view; narrowing applies to direct `attr`
uses. Inside that narrowed branch, schema fields named `name`, `arg`, `has_arg`, or
`kind` take precedence over the metadata members. Method calls such as `attr.str()`
keep the `VAttribute` method even when a schema declares a `str` field.
Outside narrowing, metadata members retain the `VAttribute` view.

## Defaults and methods on schema instances

An omitted argument uses the default declared on its schema field. An explicit
default of `0`, `false`, or `''` also makes that argument optional. The checker
rejects defaults it cannot evaluate faithfully, including integer expressions
that contain casts.

After narrowing the attribute with `$if`, you can call the schema's methods.
Here `label()` reads the supplied path and the default HTTP method.

```v
@[attribute]
struct Route {
	path   string
	method string = 'get'
}

@[Route('/index')]
fn index() {}

fn (r Route) label() string {
	return '${r.method.to_upper()} ${r.path}'
}

fn main() {
	$for attr in index.attributes {
		$if attr is Route {
			println(attr.label()) // GET /index
		}
	}
}
```

## Checking schema field access

Inside an `attributes` loop, read a schema field after narrowing the loop variable with
`$if attr is Schema`. The checker validates field access in initializers, assignments,
interpolations, calls, and runtime conditions. This also applies to chained field access.
The four metadata members `name`, `arg`, `has_arg`, and `kind` remain available without
narrowing. A narrowed schema's own field takes precedence over a metadata member of the same name.

Narrowing follows `&&`, `||`, parentheses, negation, and both branches of nested `$if`
conditions. A branch that can contain multiple schemas may read a field only when every
possible schema declares it with the same type. Compile-time conditions currently accept
the four metadata members; schema field values in those conditions require further work.

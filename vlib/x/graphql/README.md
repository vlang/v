# GraphQL

The `x.graphql` module provides parser and AST definitions for GraphQL queries,
mutations, subscriptions, and Schema Definition Language (SDL) documents.

Nested nullability assertions use `ListNullabilityOperatorNode.nullability_assertion`,
an optional pointer to `NullabilityAssertionNode`, to keep recursive AST nodes finite in size.
`ListTypeNode.node_type` likewise points to its nested `TypeNode`.

The parser retains schema directives and labels scalar definitions with
`Kind.scalar_type_definition`.
Selection sets require at least one selection. The names `true`, `false` and `null` are
reserved for enum values only, so they can still name enum types.

## Usage

### Parsing a query

```v
import x.graphql

doc := graphql.parse('{ hero { name } }', none)!
for def in doc.definitions {
	if def is graphql.OperationDefinitionNode {
		for sel in def.selection_set.selections {
			if sel is graphql.FieldNode {
				println('Field: ${sel.name.value}')
			}
		}
	}
}
```

### Parsing schema definition (SDL)

```v
import x.graphql

sdl := '
type User {
	id: ID!
	name: String!
}
'

doc := graphql.parse(sdl, none)!
for def in doc.definitions {
	if def is graphql.ObjectTypeDefinitionNode {
		println('Type: ${def.name.value}')
	}
}
```

### Parser options

You can control token limits, nesting depth and source location tracking via
`ParserOptions`:

```v
import x.graphql

options := graphql.ParserOptions{
	no_location: true
	max_tokens:  10_000
	max_depth:   128
}
doc := graphql.parse('{ ping }', options)!
```

`max_depth` (128 by default; nonpositive values use the default) caps recursive
nesting of selection sets, value literals and type references so deeply nested
documents return an error instead of exhausting the stack.

module graphql

import os
import strings

fn test_nested_nullability_assertion_nodes() {
	inner := &NullabilityAssertionNode(NonNullAssertionNode{})
	list := ListNullabilityOperatorNode{
		nullability_assertion: inner
	}
	outer := ErrorBoundaryNode{
		nullability_assertion: list
	}
	nested := outer.nullability_assertion or { panic('expected list assertion') }
	assertion := nested.nullability_assertion or { panic('expected non-null assertion') }
	assert *assertion is NonNullAssertionNode
	assert outer.kind == .error_boundary
}

fn test_nested_list_type_reference() ! {
	doc := parse('type Query { matrix: [[Int!]!]! }', none)!
	definition := doc.definitions[0] as ObjectTypeDefinitionNode
	field := definition.fields?[0]
	outer := field.@type as NonNullTypeNode
	list := outer.node_type as ListTypeNode
	inner := (*list.node_type) as NonNullTypeNode
	inner_list := inner.node_type as ListTypeNode
	element := (*inner_list.node_type) as NonNullTypeNode
	named := element.node_type as NamedTypeNode
	assert named.node_type.value == 'Int'
}

fn test_query_parse() ! {
	body := '{
        node(id: 4) {
          id,
          name
        }
	}'

	result := parse(body, none)!

	assert result.kind == Kind.document
	assert result.loc?.source.body == body
	assert result.definitions.len == 1

	def := result.definitions[0]
	assert def is OperationDefinitionNode
	op := def as OperationDefinitionNode
	assert op.selection_set.selections.len == 1

	sel0 := op.selection_set.selections[0]
	assert sel0 is FieldNode
	field := sel0 as FieldNode
	assert field.name.value == 'node'

	nested := field.selection_set or { panic('expected nested selection set') }
	assert nested.selections.len == 2

	sub0 := nested.selections[0]
	assert sub0 is FieldNode
	assert (sub0 as FieldNode).name.value == 'id'

	sub1 := nested.selections[1]
	assert sub1 is FieldNode
	assert (sub1 as FieldNode).name.value == 'name'
}

fn test_list_literals() ! {
	// Empty list
	doc1 := parse('{ users(ids: []) { id } }', none)!
	assert doc1.kind == Kind.document

	// Non-empty list
	doc2 := parse('{ users(ids: [1, 2]) { id } }', none)!
	def2 := doc2.definitions[0] as OperationDefinitionNode
	field2 := def2.selection_set.selections[0] as FieldNode
	args2 := field2.arguments or { panic('expected arguments') }
	assert args2.len == 1
	assert args2[0].name.value == 'ids'
	assert args2[0].value is ListValueNode
	list2 := args2[0].value as ListValueNode
	assert list2.values.len == 2
	assert (list2.values[0] as IntValueNode).value? == '1'
	assert (list2.values[1] as IntValueNode).value? == '2'

	// Nested list
	doc3 := parse('{ matrix(grid: [[1, 2], [3, 4]]) { id } }', none)!
	def3 := doc3.definitions[0] as OperationDefinitionNode
	field3 := def3.selection_set.selections[0] as FieldNode
	args3 := field3.arguments or { panic('expected arguments') }
	list3 := args3[0].value as ListValueNode
	assert list3.values.len == 2
	assert (list3.values[0] as ListValueNode).values.len == 2
	assert (list3.values[1] as ListValueNode).values.len == 2

	// List-valued variable default
	doc4 := parse('query getUserList(\$ids: [Int] = [1, 2]) { users(ids: \$ids) { id } }', none)!
	def4 := doc4.definitions[0] as OperationDefinitionNode
	var_defs := def4.variable_definitions or { panic('expected variable_definitions') }
	assert var_defs.len == 1
	var_def := var_defs[0]
	assert var_def.variable.name.value == 'ids'
	default_val := var_def.default_value or { panic('expected default value') }
	assert default_val is ListValueNode
	assert (default_val as ListValueNode).values.len == 2
}

fn test_fragments() ! {
	// Fragment spread
	doc1 := parse('{ user { ...UserFields } }', none)!
	def1 := doc1.definitions[0] as OperationDefinitionNode
	field1 := def1.selection_set.selections[0] as FieldNode
	nested1 := field1.selection_set or { panic('expected selection_set') }
	assert nested1.selections.len == 1
	assert nested1.selections[0] is FragmentSpreadNode
	spread := nested1.selections[0] as FragmentSpreadNode
	assert spread.name.value == 'UserFields'

	// Inline fragment with type condition
	doc2 := parse('{ user { ... on AdminUser { role } } }', none)!
	def2 := doc2.definitions[0] as OperationDefinitionNode
	field2 := def2.selection_set.selections[0] as FieldNode
	nested2 := field2.selection_set or { panic('expected selection_set') }
	assert nested2.selections.len == 1
	assert nested2.selections[0] is InlineFragmentNode
	inline := nested2.selections[0] as InlineFragmentNode
	tc := inline.type_condition or { panic('expected type condition') }
	assert tc.node_type.value == 'AdminUser'
	assert inline.selection_set.selections.len == 1
	assert (inline.selection_set.selections[0] as FieldNode).name.value == 'role'

	// Fragment definition
	doc3 := parse('fragment UserFields on User { id name }', none)!
	assert doc3.definitions.len == 1
	assert doc3.definitions[0] is FragmentDefinitionNode
	frag_def := doc3.definitions[0] as FragmentDefinitionNode
	assert frag_def.name.value == 'UserFields'
	assert frag_def.type_condition.node_type.value == 'User'
	assert frag_def.selection_set.selections.len == 2
}

fn test_string_escapes() ! {
	// Escaped newline at nonzero document offset
	doc1 := parse('{ f(s: "a\\nb") }', none)!
	def1 := doc1.definitions[0] as OperationDefinitionNode
	field1 := def1.selection_set.selections[0] as FieldNode
	args1 := field1.arguments or { panic('expected arguments') }
	assert (args1[0].value as StringValueNode).value? == 'a\nb'

	// Escaped quotes and backslash
	doc2 := parse('{ f(s: "hello \\"world\\" \\\\ path") }', none)!
	def2 := doc2.definitions[0] as OperationDefinitionNode
	field2 := def2.selection_set.selections[0] as FieldNode
	args2 := field2.arguments or { panic('expected arguments') }
	assert (args2[0].value as StringValueNode).value? == 'hello "world" \\ path'

	// Multiple escapes in one string
	doc3 := parse('{ f(s: "line1\\nline2\\ttab\\r\\n") }', none)!
	def3 := doc3.definitions[0] as OperationDefinitionNode
	field3 := def3.selection_set.selections[0] as FieldNode
	args3 := field3.arguments or { panic('expected arguments') }
	assert (args3[0].value as StringValueNode).value? == 'line1\nline2\ttab\r\n'

	// Unicode fixed width escapes
	doc4 := parse('{ f(s: "\\u0041\\u0042") }', none)!
	def4 := doc4.definitions[0] as OperationDefinitionNode
	field4 := def4.selection_set.selections[0] as FieldNode
	args4 := field4.arguments or { panic('expected arguments') }
	assert (args4[0].value as StringValueNode).value? == 'AB'

	// Unicode variable width escape
	doc5 := parse('{ f(s: "\\u{1F600}") }', none)!
	def5 := doc5.definitions[0] as OperationDefinitionNode
	field5 := def5.selection_set.selections[0] as FieldNode
	args5 := field5.arguments or { panic('expected arguments') }
	assert (args5[0].value as StringValueNode).value? == '😀'
}

fn test_error_propagation() {
	// Malformed character does not panic, returns error
	if _ := parse('%', none) {
		assert false
	} else {
		assert true
	}

	// Incomplete selection set does not panic, returns error
	if _ := parse('{ user {', none) {
		assert false
	} else {
		assert true
	}

	// Exceeded max tokens returns error via or block
	if _ := parse('{ a b c d e f g h }', ParserOptions{ max_tokens: 5 }) {
		assert false
	} else {
		assert true
	}

	// Unterminated string returns error
	if _ := parse('{ user(name: "unterminated) }', none) {
		assert false
	} else {
		assert true
	}
}

fn test_github_parse() ! {
	path := os.join_path(@DIR, 'testdata', 'github.graphql')

	body := os.read_file(path)!

	result := parse(body, none)!

	assert result.kind == Kind.document
	assert result.token_count == 19_882
}

fn test_simple_parse() ! {
	path := os.join_path(@DIR, 'testdata', 'simple.graphql')

	body := os.read_file(path)!

	result := parse(body, none)!

	assert result.kind == Kind.document
	assert result.token_count == 175
}

fn test_pokeapi_parse() ! {
	path := os.join_path(@DIR, 'testdata', 'pokeapi.graphql')

	body := os.read_file(path)!

	result := parse(body, none)!

	assert result.kind == Kind.document
	assert result.token_count == 27
}

fn test_variable_definition_parse() ! {
	body := 'query getUser(\$id: ID! = "default") {
		user(id: \$id) {
			name
		}
	}'

	result := parse(body, none)!

	assert result.kind == Kind.document
	assert result.token_count == 23
}

fn test_sdl_parse() ! {
	body := '
		type User {
			id: ID!
			name: String!
			age: Int
		}

		type Query {
			me: User
		}
	'

	result := parse(body, none)!
	assert result.kind == Kind.document
	assert result.definitions.len == 2

	user_def := result.definitions[0]
	assert user_def is ObjectTypeDefinitionNode
	user_type := user_def as ObjectTypeDefinitionNode
	assert user_type.name.value == 'User'

	fields := user_type.fields or { panic('expected fields') }
	assert fields.len == 3
	assert fields[0].name.value == 'id'
	assert fields[1].name.value == 'name'
	assert fields[2].name.value == 'age'

	query_def := result.definitions[1]
	assert query_def is ObjectTypeDefinitionNode
	query_type := query_def as ObjectTypeDefinitionNode
	assert query_type.name.value == 'Query'
}

fn test_trailing_carriage_return() ! {
	for ending in ['\r', '\r\n', '\n\r'] {
		document := parse('{ a }' + ending, none)!
		assert document.definitions.len == 1
	}
}

fn test_truncated_tokens_return_errors() {
	for input in ['.', '..', '"', '"""', '-', '1.', '1e', '1e+', '1e-', '-0.'] {
		mut lexer := Lexer.new(Source.new(input, none, none))
		if token := lexer.advance() {
			assert false, '${input}: unexpected ${token.kind}'
		} else {
			assert err.msg().len > 0
		}
		if _ := parse(input, none) {
			assert false, '${input}: expected a parse error'
		}
	}
}

fn test_numbers_at_end_of_input() ! {
	for input in ['0', '-0', '123', '-123', '1.25', '1e3', '-0.5e-2', '2E+3'] {
		mut lexer := Lexer.new(Source.new(input, none, none))
		token := lexer.advance()!
		assert token.kind in [.integer, .float]
		assert token.value? == input
		end := lexer.advance()!
		assert end.kind == .eof
	}
}

fn test_leading_whitespace_counts_all_indent_chars() {
	assert leading_whitespace('') == 0
	assert leading_whitespace('abc') == 0
	assert leading_whitespace('    abc') == 4
	assert leading_whitespace(' \t  abc') == 4
}

fn test_dedent_block_string_lines_removes_common_indent() {
	assert dedent_block_string_lines(['', '    a', '      b']) == ['a', '  b']
}

fn test_print_block_string_splits_on_actual_line_endings() ! {
	for ending in ['\n', '\r\n', '\r'] {
		assert print_block_string('a${ending}b', BlockStringOptions{})? == '"""\na${ending}b\n"""'
	}
	assert print_block_string('  \r\n  b', BlockStringOptions{ minimize: true })? == '"""\n  \r\n  b"""'
}

fn test_print_block_string_handles_empty_value() ! {
	assert print_block_string('', BlockStringOptions{})? == '""""""'
	assert print_block_string('', BlockStringOptions{ minimize: true })? == '""""""'
}

fn test_deeply_nested_selection_sets_are_rejected() {
	mut query := strings.new_builder(0)
	query.write_string('{ a')
	for _ in 0 .. 200 {
		query.write_string(' { a')
	}
	for _ in 0 .. 201 {
		query.write_string(' }')
	}
	if _ := parse(query.str(), ParserOptions{ max_tokens: 100000 }) {
		assert false, 'accepted a 200-level nested selection set'
	} else {
		assert err.msg().to_lower().contains('depth'), 'unexpected error: ${err}'
	}
	// A modest document well within the default limit still parses.
	moderate := '{ a' + ' { a'.repeat(8) + ' }'.repeat(9)
	parse(moderate, none) or { assert false, 'rejected a shallow document: ${err}' }
}

fn test_deeply_nested_value_literals_and_types_are_rejected() {
	mut nested_list := strings.new_builder(0)
	nested_list.write_string('{ f(v: ')
	nested_list.write_string('['.repeat(200))
	nested_list.write_string('1')
	nested_list.write_string(']'.repeat(200))
	nested_list.write_string(') { id } }')
	if _ := parse(nested_list.str(), ParserOptions{ max_tokens: 100000 }) {
		assert false, 'accepted a 200-level nested list literal'
	} else {
		assert err.msg().to_lower().contains('depth'), 'unexpected error: ${err}'
	}

	mut nested_object := strings.new_builder(0)
	nested_object.write_string('{ f(v: ')
	nested_object.write_string('{ k: '.repeat(200))
	nested_object.write_string('1')
	nested_object.write_string(' }'.repeat(200))
	nested_object.write_string(') { id } }')
	if _ := parse(nested_object.str(), ParserOptions{ max_tokens: 100000 }) {
		assert false, 'accepted a 200-level nested object literal'
	} else {
		assert err.msg().to_lower().contains('depth'), 'unexpected error: ${err}'
	}

	mut nested_type := strings.new_builder(0)
	nested_type.write_string('type Query { f: ')
	nested_type.write_string('['.repeat(200))
	nested_type.write_string('Int')
	nested_type.write_string(']'.repeat(200))
	nested_type.write_string(' }')
	if _ := parse(nested_type.str(), ParserOptions{ max_tokens: 100000 }) {
		assert false, 'accepted a 200-level nested type reference'
	} else {
		assert err.msg().to_lower().contains('depth'), 'unexpected error: ${err}'
	}
}

fn test_get_location_with_lf_crlf_and_cr() ! {
	source := Source{ body: 'abc\ndef' }
	assert get_location(source, 0)! == SourceLocation{ line: 1, column: 1 }
	assert get_location(source, 3)! == SourceLocation{ line: 1, column: 4 }
	assert get_location(source, 4)! == SourceLocation{ line: 2, column: 1 }
	assert get_location(source, 7)! == SourceLocation{ line: 2, column: 4 }

	crlf := Source{ body: 'abc\r\ndef' }
	assert get_location(crlf, 3)! == SourceLocation{ line: 1, column: 4 }
	assert get_location(crlf, 4)! == SourceLocation{ line: 2, column: 1 }
	assert get_location(crlf, 5)! == SourceLocation{ line: 2, column: 1 }

	cr := Source{ body: 'abc\rdef' }
	assert get_location(cr, 4)! == SourceLocation{ line: 2, column: 1 }

	multi := Source{ body: 'a\nb\nc' }
	assert get_location(multi, 4)! == SourceLocation{ line: 3, column: 1 }
}

fn test_dedent_preserves_only_the_first_lines_indent() {
	assert dedent_block_string_lines(['first', '  second']) == ['first', 'second']
	assert dedent_block_string_lines(['  same', '', '  same']) == ['  same', '', 'same']
	assert dedent_block_string_lines(['', '   ']) == []
}

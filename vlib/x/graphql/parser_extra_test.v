module graphql

fn test_object_value_literals() ! {
	doc := parse('{ f(input: {a: 1, b: "x", c: [true, null]}) }', none)!
	def := doc.definitions[0] as OperationDefinitionNode
	field := def.selection_set.selections[0] as FieldNode
	args := field.arguments?
	obj := args[0].value as ObjectValueNode
	assert obj.fields.len == 3
	assert obj.fields[0].name.value == 'a'
	assert obj.fields[0].value is IntValueNode
	assert obj.fields[1].value is StringValueNode
	list := obj.fields[2].value as ListValueNode
	assert list.values[0] is BooleanValueNode
	assert list.values[1] is NullValueNode
}

fn test_float_value_literal() ! {
	doc := parse('{ f(x: 1.5) }', none)!
	def := doc.definitions[0] as OperationDefinitionNode
	field := def.selection_set.selections[0] as FieldNode
	args := field.arguments?
	assert args[0].value is FloatValueNode
	assert (args[0].value as FloatValueNode).value? == '1.5'
}

fn test_schema_definition() ! {
	doc := parse('schema { query: Query mutation: Mutation }', none)!
	schema := doc.definitions[0] as SchemaDefinitionNode
	assert schema.operation_types.len == 2
	assert schema.operation_types[0].operation == .query
	assert schema.operation_types[0].@type.node_type.value == 'Query'
	assert schema.operation_types[1].operation == .mutation
	assert schema.operation_types[1].@type.node_type.value == 'Mutation'
}

fn test_unexpected_value_token_is_an_error() {
	if _ := parse('{ f(x: ?) }', none) {
		assert false, 'a question mark is not a value literal'
	} else {
		assert err.msg().contains('Unexpected token')
	}
}

fn test_operation_type_gql_str() {
	assert OperationTypeNode.query.gql_str() == 'query'
	assert OperationTypeNode.subscription.gql_str() == 'subscription'
}

fn test_kind_gql_str() {
	assert Kind.object.gql_str() == 'ObjectValue'
	assert Kind.schema_definition.gql_str() == 'SchemaDefinition'
	assert DirectiveLocation.query.gql_str() == 'QUERY'
	assert DirectiveLocation.input_field_definition.gql_str() == 'INPUT_FIELD_DEFINITION'
}

fn test_interface_definition_kind() ! {
	doc := parse('interface Node { id: ID! }', none)!
	node := doc.definitions[0] as InterfaceTypeDefinitionNode
	assert node.kind == .interface_type_definition
}

fn test_scalar_type_definition_kind() ! {
	doc := parse('scalar Date', none)!
	def := doc.definitions[0] as ScalarTypeDefinitionNode
	assert def.kind == Kind.scalar_type_definition
}

fn test_schema_definition_with_directive() ! {
	doc := parse('schema @auth { query: Query }', none)!
	schema := doc.definitions[0] as SchemaDefinitionNode
	directives := schema.directives?
	assert directives.len == 1
	assert directives[0].name.value == 'auth'
}

fn test_empty_selection_set_is_error() {
	for source in ['{ }', 'query { user { } }'] {
		if _ := parse(source, none) {
			assert false, 'empty selection set should be rejected'
		}
	}
}

fn test_enum_reserved_names_apply_only_to_values() ! {
	for name in ['true', 'false', 'null'] {
		doc := parse('enum ${name} { OK }', none)!
		node := doc.definitions[0] as EnumTypeDefinitionNode
		assert node.name.value == name
		if _ := parse('enum E { ${name} }', none) {
			assert false, '${name} is reserved for enum values'
		} else {
			assert err.msg().contains('reserved')
		}
	}
}

fn test_variable_in_const_value_is_an_error() ! {
	for source in [
		'type Q { a(x: Int = \$foo): Int }',
		'type Q { a(x: [Int] = [\$foo]): Int }',
		'type Q { a(x: In = { k: \$foo }): Int }',
		'type Q @dir(x: \$foo) { a: Int }',
	] {
		if _ := parse(source, none) {
			assert false, 'variable should not be allowed in constant value: ${source}'
		} else {
			assert err.msg().contains('Unexpected variable')
			assert err.msg().contains('foo')
			assert !err.msg().contains('Expected \$')
		}
	}

	if _ := parse('query (\$v: Int = \$w) { a(x: \$v) }', none) {
		assert false, 'variable should not be allowed as variable default value'
	} else {
		assert err.msg().contains('Unexpected variable')
		assert err.msg().contains('w')
		assert !err.msg().contains('Expected \$')
	}

	if _ := parse('type Q { a(x: Int = \$): Int }', none) {
		assert false, 'bare dollar sign should not be allowed in constant value'
	} else {
		assert err.msg().contains('Unexpected token')
	}

	doc := parse('query (\$v: Int) { a(x: \$v, y: [\$v], z: { k: \$v }) @dir(w: \$v) }', none)!
	op := doc.definitions[0] as OperationDefinitionNode
	field := op.selection_set.selections[0] as FieldNode
	args := field.arguments?
	assert args.len == 3
	assert args[0].value is VariableNode
	assert (args[0].value as VariableNode).name.value == 'v'
	assert args[1].value is ListValueNode
	assert args[2].value is ObjectValueNode
	assert field.directives.len == 1
	assert field.directives[0].name.value == 'dir'
	dir_args := field.directives[0].arguments?
	assert dir_args.len == 1
	assert dir_args[0].value is VariableNode
	assert (dir_args[0].value as VariableNode).name.value == 'v'
}

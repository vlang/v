module transform

import v.flat

fn test_known_struct_selector_does_not_inherit_unrelated_field_type() {
	for receiver_type in ['Model', '&Model', 'Unregistered'] {
		mut a := flat.FlatAst.new()
		receiver := a.add_val(.ident, 'm')
		start := a.children.len
		a.children << receiver
		selector := a.add_node(flat.Node{
			kind:           .selector
			value:          'on_done'
			children_start: start
			children_count: 1
		})
		mut type_texts_17 := &flat.TypeTextTable{}
		t := Transformer{
			var_type_texts: type_texts_17
			a:              &a
			cur_module:     'main'
			var_types:      [
				VarTypeBinding{
					name: 'm'
					typ:  type_texts_17.intern(receiver_type)
				},
			]
			structs:        {
				flat.source_type_id('Model'): StructInfo{}
			}
			unique_fields:  flat.TypeTextBindings.from_names({
				'on_done': '?fn ()'
			})
		}
		// Model has no on_done field: a method selector must not acquire the
		// optional callback type belonging to another struct. Keep the fallback
		// for receivers whose struct information is unavailable.
		expected := if receiver_type == 'Unregistered' { '?fn ()' } else { '' }
		assert flat.source_type_name(t.resolve_selector_type(a.nodes[int(selector)])) == expected
	}
}

fn test_known_struct_selector_resolves_nested_promoted_fields_without_checker() {
	for receiver_type in ['Baz', '&Baz'] {
		for prefix in ['', '&'] {
			for field_type in ['int', '[]int', '?string'] {
				mut a := flat.FlatAst.new()
				receiver := a.add_val(.ident, 'baz')
				start := a.children.len
				a.children << receiver
				selector := a.add_node(flat.Node{
					kind:           .selector
					value:          'x'
					children_start: start
					children_count: 1
				})
				foo_embed := FieldInfo{
					name:        'Foo'
					typ:         flat.source_type_id('${prefix}Foo')
					is_embedded: true
				}
				bar_embed := FieldInfo{
					name:        'Bar'
					typ:         flat.source_type_id('${prefix}Bar')
					is_embedded: true
				}
				mut type_texts_65 := &flat.TypeTextTable{}
				mut t := Transformer{
					var_type_texts: type_texts_65
					a:              &a
					cur_module:     'main'
					var_types:      [
						VarTypeBinding{
							name: 'baz'
							typ:  type_texts_65.intern(receiver_type)
						},
					]
					structs:        {
						flat.source_type_id('Foo'): StructInfo{
							name:   flat.source_type_id('Foo')
							fields: [FieldInfo{
								name: 'x'
								typ:  flat.source_type_id(field_type)
							}]
						}
						flat.source_type_id('Bar'): StructInfo{
							name:   flat.source_type_id('Bar')
							fields: [foo_embed]
						}
						flat.source_type_id('Baz'): StructInfo{
							name:   flat.source_type_id('Baz')
							fields: [bar_embed]
						}
					}
					unique_fields:  flat.TypeTextBindings.from_names({
						'x': '?fn ()'
					})
				}
				// No checker or node annotations: Baz -> Bar -> Foo.x must resolve
				// through its owner, not the unrelated field-name fallback.
				assert flat.source_type_name(t.resolve_selector_type(a.nodes[int(selector)])) == field_type
				assert flat.source_type_name(t.raw_expr_type_without_smartcast(selector)) == field_type

				// A nearer declaration shadows the field in a deeper embed.
				t.structs[flat.source_type_id('Bar')] = StructInfo{
					name:   flat.source_type_id('Bar')
					fields: [foo_embed, FieldInfo{
						name: 'x'
						typ:  flat.source_type_string
					}]
				}
				assert t.resolve_selector_type(a.nodes[int(selector)]) == flat.source_type_string
				assert t.raw_expr_type_without_smartcast(selector) == flat.source_type_string

				// The receiver's own field still wins over all promoted fields.
				t.structs[flat.source_type_id('Baz')] = StructInfo{
					name:   flat.source_type_id('Baz')
					fields: [bar_embed, FieldInfo{
						name: 'x'
						typ:  flat.source_type_bool
					}]
				}
				assert t.resolve_selector_type(a.nodes[int(selector)]) == flat.source_type_bool
				assert t.raw_expr_type_without_smartcast(selector) == flat.source_type_bool
			}
		}
	}
}

fn array_selector_test_node(mut a flat.FlatAst, receiver flat.NodeId, field string) flat.NodeId {
	start := a.children.len
	a.children << receiver
	return a.add_node(flat.Node{
		kind:           .selector
		value:          field
		children_start: start
		children_count: 1
	})
}

fn test_builtin_array_fields_do_not_inherit_unrelated_struct_field_types() {
	for receiver_type in ['[]u8', '&[]u8', 'array', '&array'] {
		mut a := flat.FlatAst.new()
		receiver := a.add_val(.ident, 'items')
		mut type_texts_20 := &flat.TypeTextTable{}
		t := Transformer{
			var_type_texts: type_texts_20
			a:              &a
			var_types:      [VarTypeBinding{ name: 'items', typ: type_texts_20.intern(receiver_type) }]
			unique_fields:  flat.TypeTextBindings.from_names({
				'data':         'int'
				'offset':       'bool'
				'len':          'string'
				'cap':          'string'
				'flags':        'string'
				'element_size': 'bool'
			})
		}
		for field, expected in {
			'data':         'voidptr'
			'offset':       'int'
			'len':          'int'
			'cap':          'int'
			'flags':        'ArrayFlags'
			'element_size': 'int'
		} {
			selector := array_selector_test_node(mut a, receiver, field)
			assert flat.source_type_name(t.node_type(selector)) == expected
		}
	}
}

fn test_builtin_array_data_is_passed_as_a_pointer_value_to_v_functions() {
	mut a := flat.FlatAst.new()
	receiver := a.add_val(.ident, 'items')
	selector := array_selector_test_node(mut a, receiver, 'data')
	mut type_texts_50 := &flat.TypeTextTable{}
	mut t := Transformer{
		var_type_texts: type_texts_50
		a:              &a
		var_types:      [VarTypeBinding{ name: 'items', typ: type_texts_50.intern('[]u8') }]
		unique_fields:  flat.TypeTextBindings.from_names({
			'data': 'int'
		})
	}
	argument := t.transform_call_arg_for_param(selector, flat.source_type_voidptr)
	assert a.node(argument).kind == .selector
	assert a.node(argument).value == 'data'
}

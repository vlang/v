import v.tests.generics.comptime_zero_collision as callee

// callee.Doc has other fields.
struct Doc {
	title string = 'untitled'
}

fn test_new_keeps_the_callers_type_and_its_defaults() {
	assert callee.new_value[Doc]().title == 'untitled'
	docs := callee.new_array_with_default[Doc]()
	assert (*docs)[0].title == 'untitled'
}

fn test_zero_of_a_type_with_the_parameter_in_it_keeps_the_callers_type() {
	assert callee.zero_fixed_array[Doc]()[1].title == 'untitled'
	assert callee.zero_array_with_default[Doc]()[0].title == 'untitled'
	docs := callee.zero_map_with_value(Doc{'x'})
	assert docs['a'].title == 'x'
	if _ := callee.zero_option[Doc]() {
		assert false
	}
}

fn test_zero_of_a_member_of_the_parameter_keeps_the_callers_type() {
	assert callee.zero_pointee_is[&Doc, Doc](Doc{})
	assert callee.zero_element_is[[]Doc, Doc](Doc{})
}

fn test_zero_of_a_type_that_the_operand_names_is_the_one_of_its_module() {
	own, other := callee.zero_own_doc[Doc]()
	assert own.title == 'untitled'
	assert other.root == 7
	assert callee.zero_pair_own_root[Doc]() == 7
}

fn test_a_generic_struct_of_the_module_keeps_the_callers_type() {
	assert callee.zero_wrap[Doc]().value.title == 'untitled'
	assert callee.new_wrap[Doc]().value.title == 'untitled'
	assert callee.wrap_literal[Doc]().value.title == 'untitled'
	pair := callee.zero_pair[Doc]()
	assert pair.a.title == 'untitled'
	assert pair.b.root == 7
}

fn test_a_typeof_operand_keeps_the_callers_type() {
	assert callee.zero_typeof[Doc]().title == 'untitled'
	assert callee.new_typeof[Doc]().title == 'untitled'
	assert callee.zero_typeof_array_with_zero[Doc]()[0].title == 'untitled'
	assert callee.zero_typeof_wrap[Doc]().value.title == 'untitled'
	pair := callee.zero_typeof_pair[Doc]()
	assert pair.a.title == 'untitled'
	assert pair.b.root == 7
}

fn test_a_generic_struct_of_the_module_in_the_program() {
	wrap := callee.Wrap[Doc]{}
	assert wrap.value.title == 'untitled'
	assert wrap == callee.wrap_literal[Doc]()
	assert wrap != callee.Wrap[Doc]{Doc{'x'}}
	assert '${wrap}'.contains("title: 'untitled'")
	assert !'${wrap}'.contains('main.')
}

fn test_text_of_the_callers_type_in_the_module() {
	assert callee.text(Doc{'x'}) == '${Doc{'x'}}'
	assert callee.text(callee.Doc{}).contains('root: 7')
	assert callee.map_text(Doc{'x'}).contains("title: 'x'")
	wrap := callee.Wrap[Doc]{Doc{'x'}}
	assert callee.wrap_text(Doc{'x'}) == '${wrap}'
	docs := callee.Wrap[map[string]Doc]{{
		'a': Doc{'x'}
	}}
	assert callee.map_text(Doc{'x'}) == '${docs}'
	assert '${docs}'.contains("title: 'x'")
}

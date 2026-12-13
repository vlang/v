// Note: this test should be able to run without warnings/errors

type SumType = bool | int | string

fn test_reading_from_a_map_of_sumtype_values() {
	mut values := map[string]SumType{}
	values['abc'] = 'xyz'
	values['xyz'] = 123
	values['xxx'] = true
	missing := values['abcz'] or { false }
	assert missing is bool
	if value := values['abc'] {
		eprintln('existing key `abc` is present, value: ${value}')
		assert true
	}
	if (values['abc'] or { 'zzzz' }) is string {
		eprintln('existing key `abc` is present, value is a string')
		assert true
	}
	if (values['abc'] or { 123 }) is int {
		eprintln('the existing keyed value is an int')
		assert false
	}
	if (values['something else'] or { 'zzzz' }) is string {
		eprintln('default value for non existing key is a string')
		assert true
	}
	if (values['something else'] or { 123 }) is int {
		eprintln('default value for non existing key is an int')
		assert true
	}
}

type Child = Tree | string

type RecursiveChild = int | []RecursiveChild

struct Tree {
	name  string
	child map[string]Child
}

struct RecursiveFields {
	a int
	b []int
}

fn test_map_sumtype_value_init() {
	tree := Tree{
		name:  'foo'
		child: {
			'a': 'value'
		}
	}
	println(tree)
	ret := tree.child['a'] or { Child('') }
	assert ret == Child('value')
}

fn test_recursive_sumtype_array_variant_assignment_in_map() {
	ints := [1, 2, 3]
	mut got := map[string]RecursiveChild{}
	got['nums'] = ints
	assert got == {
		'nums': RecursiveChild([RecursiveChild(1), RecursiveChild(2), RecursiveChild(3)])
	}
}

fn test_recursive_sumtype_array_variant_comptime_selector_assignment_in_map() {
	data := RecursiveFields{120, [130, 140]}
	mut got := map[string]RecursiveChild{}
	$for field in RecursiveFields.fields {
		$if field.typ is int {
			got[field.name] = data.$(field.name)
		} $else $if field.typ is []int {
			got[field.name] = data.$(field.name)
		}
	}
	assert got == {
		'a': RecursiveChild(120)
		'b': RecursiveChild([RecursiveChild(130), RecursiveChild(140)])
	}
}

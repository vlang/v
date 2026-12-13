fn abc(a ?map[string]string) ?string {
	return a?['foo']
}

fn abc_2(a ?map[string]string) ?string {
	return a?['foo']
}

fn test_option_map() {
	mut var4 := ?map[string]string{}
	assert var4 == none
	var4 = {
		'': ''
	}
	var4?['foo'] = 'foo'
	assert abc(var4)? == 'foo'
	assert abc_2(var4)? == 'foo'
	assert var4 != none
	assert var4? == {
		'':    ''
		'foo': 'foo'
	}
}

fn opt() ?map[string]string {
	return {}
}

fn test_option_empty_map() {
	x := opt() or {
		assert false
		return
	}

	dump(x)
	assert '${x}' == '{}'
}

struct Config {
	values ?map[string]int
}

fn test_option_map_struct_field_init_with_literal() {
	cfg := Config{
		values: {
			'one': 1
			'two': 2
		}
	}
	assert cfg.values?['one']! == 1
	assert cfg.values?['two']! == 2
}

fn test_array_of_optional_map_equality() {
	none_map := ?map[string]int(none)
	some_map := ?map[string]int({
		'answer': 42
	})

	assert [none_map] == [none_map]
	assert [none_map] != [some_map]
	assert [some_map] == [some_map]
}

fn test_fixed_array_of_optional_map_equality() {
	none_map := ?map[string]int(none)
	some_map := ?map[string]int({
		'answer': 42
	})

	assert [none_map]! == [none_map]!
	assert [none_map]! != [some_map]!
	assert [some_map]! == [some_map]!
}

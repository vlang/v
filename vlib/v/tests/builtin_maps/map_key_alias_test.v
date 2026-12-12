type String = string
type Rune = rune

fn test_map_key_alias() {
	mut str_data := map[string]map[String]string{}
	str_data['str'][String('String')] = 'test'
	assert '${str_data}' == "{'str': {'String': 'test'}}"

	mut i32_data := map[i32]string{}
	i32_data[23] = 'num'
	assert '${i32_data}' == "{23: 'num'}"

	mut rune_data := map[Rune]string{}
	rune_data[`A`] = 'rune'
	assert '${rune_data}' == "{`A`: 'rune'}"
}

type Type = int
type RType = rune

fn test_insert_alias_keys_into_inferred_maps() {
	mut m_int := {
		12: '12'
		2:  '2'
	}
	m_int[14] = '14'
	m_int[Type(15)] = '15'
	assert m_int.str() == "{12: '12', 2: '2', 14: '14', 15: '15'}"
	//// /// ///// //
	mut m_rune := {
		`a`: '12'
		`l`: '14'
	}
	m_rune[`g`] = '12'
	m_rune[RType(`$`)] = '16'
	assert m_rune.str() == "{`a`: '12', `l`: '14', `g`: '12', `$`: '16'}"
}

fn test_map_alias_key_init() {
	m_int := {
		Type(12): '12'
		Type(2):  '2'
	}
	assert m_int.str() == "{12: '12', 2: '2'}"
	//// // ///// //
	m_rune := {
		RType(`a`): '12'
		RType(`l`): '14'
	}
	assert m_rune.str() == "{`a`: '12', `l`: '14'}"
}

type Test = map[string]string

fn test_index_map_type_alias() {
	t := Test({
		'c': 'abc'
	})
	assert t['c'] == 'abc'
}

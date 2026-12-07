fn test_map_items_map_interpolation() {
	m := {
		'a': '2'
		'b': '3'
	}
	assert '${m.values().map(it.int())}' == '[2, 3]'
	assert '${m.keys().map(it + '!')}' == "['a!', 'b!']"
	assert '${m.values().map(it)}' == "['2', '3']"
	assert '${m.values().map(it.int()).map(it * 2)}' == '[4, 6]'
	assert '${m.values().filter(it != '2').map(it.int())}' == '[3]'
	assert '${[1, 2].map(it * 2)}' == '[2, 4]'
	assert '${m.values()}' == "['2', '3']"
	assert '${map[string]string{}.values().map(it.int())}' == '[]'
}

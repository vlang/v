import net.urllib

fn test_set_replaces_all_values_of_a_repeated_key_with_one() {
	mut values := urllib.parse_query('a=1&b=2&a=3')!
	values.set('a', 'x')
	assert values.get_all('a') == ['x']
	assert values.get_all('b') == ['2']
	assert values.len == 2
	assert values.encode() == 'a=x&b=2'
}

fn test_set_keeps_the_position_of_the_first_value() {
	mut values := urllib.new_values()
	values.add('b', '1')
	values.add('a', '2')
	values.add('b', '3')
	values.add('c', '4')
	values.set('b', 'y')
	assert values.encode() == 'b=y&a=2&c=4'
}

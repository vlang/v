// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
import net.urllib { Values }

fn test_add_and_get_key_val() {
	mut values := Values{}
	values.add('key', 'value')
	present_val := values.get('key') or { '' }
	absent_val := values.get('key1') or { '' }
	assert present_val == 'value'
	assert absent_val == ''
}

fn test_get_all_with_key() {
	mut values := Values{}
	values.add('key', 'value1')
	values.add('key', 'value2')
	key_values := values.get_all('key')
	assert key_values == ['value1', 'value2']
}

fn test_set_with_key() {
	mut values := Values{}
	values.add('key', 'value1')
	values.add('key', 'value2')
	values.add('key1', 'value2')
	values.set('key1', 'vlang')
	key_values := values.get_all('key')
	key2_values := values.get_all('key1')
	assert key_values == ['value1', 'value2']
	assert key2_values == ['vlang']
}

fn test_set_missing_key() {
	mut values := Values{}
	values.set('err', 'err1')
	vals := values.get_all('err')
	assert vals == ['err1']
}

fn test_del_removes_every_value_of_the_key() {
	mut values := Values{}
	values.add('key', 'value1')
	values.add('key', 'value2')
	values.add('other', 'value3')
	values.add('key', 'value4')
	values.del('key')
	assert values.get_all('key') == []
	assert values.get_all('other') == ['value3']
	assert values.len == 1
	assert values.encode() == 'other=value3'
}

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

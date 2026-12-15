const cst3 = [[[cst1, cst2]]]
const cst1 = [11]
const cst2 = [22]

fn test_const_array_init_order() {
	println(cst3)
	assert cst3 == [[[[11], [22]]]]
}

const array1 = [1]
const array2 = [array1]
const array3 = array2[0]

fn test_const_array_index_dependency() {
	assert array3 == array1
}

const bit = f64(1)
const nibble = bit * 4
const bytes = bit * 8
const kb = bytes * 1000
const mb = kb * 1000

const units_map = {
	bit:    'bit'
	nibble: 'nibble'
	bytes:  'byte'
	kb:     'kB'
	mb:     'MB'
}

fn test_const_map_init_order() {
	println(units_map.len)
	println(units_map)
	assert units_map.len == 5
	assert units_map == {
		1.0:    'bit'
		4.0:    'nibble'
		8.0:    'byte'
		8000.0: 'kB'
		8.e+06: 'MB'
	}
}

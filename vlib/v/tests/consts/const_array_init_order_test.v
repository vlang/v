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

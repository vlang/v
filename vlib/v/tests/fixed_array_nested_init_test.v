module main

fn test_fixed_array_init_with_option_array() {
	z := [2][]?int{init: []?int{len: 3}}
	assert z.str() == '[[Option(none), Option(none), Option(none)], [Option(none), Option(none), Option(none)]]'
}

fn test_fixed_array_of_option_array() {
	x := [3]?[]int{}
	assert '${x}' == '[Option(none), Option(none), Option(none)]'
}

struct Structure1 {
	world [2]Structure2
}

struct Structure2 {
	liste []Structure3
}

struct Structure3 {
	coo []int
}

fn test_fixed_array_init_with_nested_arrays() {
	app := Structure1{
		world: [2]Structure2{init: Structure2{
			liste: []Structure3{len: 1, init: Structure3{}}
		}}
	}
	assert app.world.len == 2
}

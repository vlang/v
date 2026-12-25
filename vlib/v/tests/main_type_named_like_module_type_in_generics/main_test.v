import namelib

// https://github.com/vlang/v/issues/35222
// A main type named like a type in an imported module must keep its identity
// inside that module's generic functions, in the checker and in C codegen.
struct Json {
	x int
}

struct JGen {}

fn (g JGen) draw() !Json {
	return Json{7}
}

fn test_generic_fn_param_keeps_main_type_identity() {
	assert namelib.check[Json](namelib.Config[Json]{ n: 7 }) == 7
}

fn test_generic_interface_result_keeps_main_type_identity() {
	assert namelib.sample[Json](JGen{}).x == 7
}

fn test_generic_array_element_keeps_main_type_identity() {
	c := namelib.Config[Json]{
		list: [Json{3}]
	}
	assert c.index().x == 3
	assert c.index_local().x == 3
	assert c.iterate().x == 3
	assert c.forward().x == 3
	assert namelib.index_fn[Json](c).x == 3
	nested := namelib.Config[namelib.Config[Json]]{
		list: [c]
	}
	assert namelib.nested[Json](nested).x == 3
}

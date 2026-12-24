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

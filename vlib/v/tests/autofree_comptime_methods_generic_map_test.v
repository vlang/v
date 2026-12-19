// vtest vflags: -autofree -gc none
// Regression test for #34582: a generic map callback next to a
// `$for ... in T.methods` loop crashed the transform under -autofree.
struct App {}

fn (app &App) show() int {
	return 1
}

fn method_names() []string {
	mut names := []string{}
	$for method in App.methods {
		names << method.name
	}
	return names
}

fn encode[T](value T) string {
	return '${value}'
}

fn test_generic_map_callback_next_to_comptime_methods() {
	assert method_names() == ['show']
	arr := ['a', 'b']
	assert arr.map(encode(it)).join(',') == 'a,b'
}

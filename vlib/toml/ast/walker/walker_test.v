module walker

import toml.ast

struct Counter {
mut:
	count int
}

fn counting_inspector(value &ast.Value, data voidptr) ! {
	mut counter := unsafe { &Counter(data) }
	counter.count++
}

fn test_inspect_visits_every_leaf() {
	value := ast.Value([ast.Value(ast.Number{ text: '1' }), ast.Value(ast.Bool{ text: 'true' })])
	mut counter := Counter{}
	inspect(value, &counter, counting_inspector)!
	assert counter.count == 2
}

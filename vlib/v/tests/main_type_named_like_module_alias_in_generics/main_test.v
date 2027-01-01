import units

// https://github.com/vlang/v/issues/39217
// A main struct named like an alias of an imported module must keep its type
// inside that module's generic functions.
struct Name {
	x int
}

struct Point {
	x f64
	y f64
}

fn (a Point) + (b Point) Point {
	return Point{a.x + b.x, a.y + b.y}
}

fn test_generic_fn_keeps_main_struct_named_like_module_alias() {
	assert units.count(Name{1}, Name{2}) == 2
	a := Name{1}
	b := Name{2}
	assert units.count(a, b) == 2
	sum := units.sum(Point{1.5, 2.5}, Point{3, 4})
	assert sum.x == 4.5
	assert sum.y == 6.5
}

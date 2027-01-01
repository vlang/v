module main

struct Point {
	x int
	y int
}

struct Line {
	a Point
	b Point
}

fn test_implicit_struct_literals_in_array() {
	pts := [Point{0, 1}, {2, 3}, {4, 5}]
	assert pts.len == 3
	assert pts[0] == Point{0, 1}
	assert pts[1] == Point{2, 3}
	assert pts[2] == Point{4, 5}
}

fn test_implicit_keyed_struct_literals_in_array() {
	pts := [Point{ x: 0, y: 1 }, { x: 2, y: 3 }]
	assert pts[1] == Point{2, 3}
}

fn test_implicit_struct_literals_with_nested_struct_inits() {
	lines := [Line{ a: Point{1, 2}, b: Point{3, 4} }, {
		a: Point{5, 6}
		b: Point{7, 8}
	}]
	assert lines[1] == Line{Point{5, 6}, Point{7, 8}}
}

fn test_implicit_struct_literals_in_fixed_array() {
	pts := [Point{1, 2}, {3, 4}]!
	assert pts[1] == Point{3, 4}
}

fn test_implicit_struct_literals_without_commas() {
	pts := [Point{1, 2}, {3, 4}]
	assert pts[1] == Point{3, 4}
}

struct Named {
	x int
	y int
}

fn make_points() []Named {
	return [Named{1, 2}, {3, 4}]
}

fn test_implicit_struct_literals_in_return() {
	assert make_points()[1] == Named{3, 4}
}

struct Box[T] {
	v T
}

fn test_implicit_generic_struct_literals_in_array() {
	boxes := [Box[int]{1}, {2}]
	assert boxes[1].v == 2
}

fn test_implicit_struct_literals_after_struct_update() {
	base := Point{1, 2}
	pts := [Point{ ...base, x: 3 }, { x: 4, y: 5 }]
	assert pts[0] == Point{3, 2}
	assert pts[1] == Point{4, 5}
}

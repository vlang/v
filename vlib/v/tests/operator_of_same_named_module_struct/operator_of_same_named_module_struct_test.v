module main

import points

// This `Point` declares no `==`. The one of `points.Point` is not for it.
struct Point {
	x int
	y int
}

fn test_a_module_compares_a_struct_of_the_program_by_its_fields() {
	assert points.same(Point{1, 2}, Point{1, 2})
	assert !points.same(Point{1, 2}, Point{1, 3})
	assert points.differ(Point{1, 2}, Point{1, 3})
}

fn test_a_module_compares_its_own_struct_with_its_operator() {
	assert points.same(points.Point{1, 2}, points.Point{1, 3})
	assert !points.differ(points.Point{1, 2}, points.Point{1, 3})
	assert points.Point{1, 2} == points.Point{1, 3}
}

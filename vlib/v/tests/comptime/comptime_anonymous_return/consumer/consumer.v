module consumer

import producer

type Point = $comptime(producer.point_type())

// point_x reads a field through the local alias.
pub fn point_x(x int) int {
	p := Point{ x: x }
	return p.x
}

module consumer

import producer

type Point = $comptime(producer.point_type())

// point_x reads a field through the local alias.
pub fn point_x(x int) int {
	p := Point{ x: x }
	return p.x
}

type SmallBox = $comptime(producer.box_type[u16]())
type LargeBox = $comptime(producer.box_type[u64]())

// box_values constructs both layouts in the importing module.
pub fn box_values() (u16, u64) {
	small := SmallBox{ value: u16(7) }
	large := LargeBox{ value: u64(1) << 40 }
	assert sizeof(SmallBox) == sizeof(u16)
	assert sizeof(LargeBox) == sizeof(u64)
	return small.value, large.value
}

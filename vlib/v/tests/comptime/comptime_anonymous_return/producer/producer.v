module producer

// point_type returns a struct declared in this module.
@[comptime]
pub fn point_type() type {
	return struct {
	pub:
		x int
	}
}

// box_type exposes a generic anonymous layout to another module.
@[comptime]
pub fn box_type[T]() type {
	return struct {
	pub:
		value T
	}
}

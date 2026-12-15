module producer

// point_type returns a struct declared in this module.
@[comptime]
pub fn point_type() type {
	return struct {
	pub:
		x int
	}
}

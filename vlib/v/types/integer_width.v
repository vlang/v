module types

// is_custom_integer distinguishes nonstandard widths from the existing scalar and 128-bit paths.
@[inline]
pub fn (p Primitive) is_custom_integer() bool {
	return p.props.has(.integer) && p.size !in [u16(0), 8, 16, 32, 64, 128]
}

// storage_bytes rounds a primitive to a scalar carrier or an integral number of u64 limbs.
// The platform int keeps its zero size marker until the target is selected.
pub fn (p Primitive) storage_bytes() int {
	bits := int(p.size)
	if bits == 0 { return 0 }
	if bits <= 8 { return 1 }
	if bits <= 16 { return 2 }
	if bits <= 32 { return 4 }
	return ((bits + 63) / 64) * 8
}

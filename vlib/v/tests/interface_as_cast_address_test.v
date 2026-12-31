interface Shape {
	area() int
}

struct Square {
mut:
	side int
}

fn (s Square) area() int {
	return s.side * s.side
}

struct Holder {
	shape Shape
}

fn from_index(shapes []Shape) &Square {
	if shapes[0] is Square {
		return unsafe { &(shapes[0] as Square) }
	}
	panic('not a square')
}

fn from_param(shape Shape) &Square {
	if shape is Square {
		return unsafe { &(shape as Square) }
	}
	panic('not a square')
}

fn from_reference(shape &Shape) &Square {
	if shape is Square {
		return unsafe { &(shape as Square) }
	}
	panic('not a square')
}

fn from_field(holder &Holder) &Square {
	if holder.shape is Square {
		return unsafe { &(holder.shape as Square) }
	}
	panic('not a square')
}

fn from_match(shape Shape) &Square {
	match shape {
		Square { return unsafe { &(shape as Square) } }
		else { panic('not a square') }
	}
}

fn from_unchecked(shape Shape) &Square {
	return unsafe { &(shape as Square) }
}

// `&(x as T)` is the address of the object in the interface, also where `x is T` is known.
fn test_address_of_as_cast_is_the_boxed_object() {
	square := &Square{3}
	shapes := [Shape(square)]
	assert voidptr(from_index(shapes)) == voidptr(square)
	assert voidptr(from_param(shapes[0])) == voidptr(square)
	assert voidptr(from_reference(&shapes[0])) == voidptr(square)
	assert voidptr(from_match(shapes[0])) == voidptr(square)
	assert voidptr(from_unchecked(shapes[0])) == voidptr(square)
	assert from_index(shapes).side == 3
}

fn test_address_of_as_cast_of_a_field() {
	square := &Square{4}
	holder := &Holder{
		shape: square
	}
	assert voidptr(from_field(holder)) == voidptr(square)
}

fn test_write_through_the_address_of_as_cast() {
	square := &Square{3}
	shape := Shape(square)
	if shape is Square {
		mut p := unsafe { &(shape as Square) }
		p.side = 7
	}
	assert square.side == 7
	assert shape.area() == 49
}

fn test_as_cast_value_is_still_a_copy() {
	square := &Square{3}
	shape := Shape(square)
	if shape is Square {
		mut copy := shape as Square
		copy.side = 7
		assert copy.side == 7
		assert (shape as Square).side == 3
	}
	assert square.side == 3
}

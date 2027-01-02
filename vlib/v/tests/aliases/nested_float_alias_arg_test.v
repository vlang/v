type Meters = f64
type Height = Meters
type Altitude = Height

type SmallMeters = f32
type SmallHeight = SmallMeters
type SmallAltitude = SmallHeight

struct Measure {
	height f64
	alt    Altitude
}

fn (m Measure) add_f64(n f64) f64 {
	return m.height + n
}

fn take_f64(n f64) f64 {
	return n
}

fn take_meters(n Meters) f64 {
	return f64(n)
}

fn take_altitude(n Altitude) f64 {
	return f64(n)
}

fn take_f32(n f32) f32 {
	return n
}

fn take_small_meters(n SmallMeters) f32 {
	return f32(n)
}

fn take_small_altitude(n SmallAltitude) f32 {
	return f32(n)
}

fn forward_f64[T](x T) f64 {
	return take_f64(x)
}

fn forward_f32[T](x T) f32 {
	return take_f32(x)
}

fn return_f64_from_height() f64 {
	return Height(2.5)
}

fn return_altitude_from_f64() Altitude {
	return f64(3.5)
}

fn test_nested_f64_alias_arguments() {
	assert take_f64(Meters(1.5)) == 1.5
	assert take_f64(Height(2.5)) == 2.5
	assert take_f64(Altitude(3.5)) == 3.5

	assert take_meters(Altitude(4.5)) == 4.5
	assert take_altitude(Meters(5.5)) == 5.5
	assert take_altitude(f64(6.5)) == 6.5

	cb := take_f64
	assert cb(Height(2.5)) == 2.5
	anon := fn (n f64) f64 {
		return n * 2.0
	}
	assert anon(Height(2.5)) == 5.0

	m := Measure{
		height: Height(1.5)
		alt:    f64(2.5)
	}
	assert m.add_f64(Height(2.5)) == 4.0
	assert f64(m.alt) == 2.5

	assert forward_f64(Height(7.5)) == 7.5
	assert return_f64_from_height() == 2.5
	assert f64(return_altitude_from_f64()) == 3.5

	mut raw := f64(0.0)
	raw = Height(8.5)
	assert raw == 8.5
}

fn test_nested_f32_alias_arguments_and_widening() {
	assert take_f32(SmallMeters(1.5)) == f32(1.5)
	assert take_f32(SmallHeight(2.5)) == f32(2.5)
	assert take_f32(SmallAltitude(3.5)) == f32(3.5)

	assert take_small_meters(SmallAltitude(4.5)) == f32(4.5)
	assert take_small_altitude(SmallMeters(5.5)) == f32(5.5)
	assert take_small_altitude(f32(6.5)) == f32(6.5)

	assert take_f64(SmallHeight(2.5)) == 2.5
	assert take_altitude(SmallAltitude(3.5)) == 3.5
	assert forward_f32(SmallHeight(2.5)) == f32(2.5)
}

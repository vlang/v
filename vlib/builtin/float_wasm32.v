module builtin

import strconv

// These are the float methods that the WASM backend compiles from source. See
// float.c.v for the C backend, which an Emscripten build uses.
$if @BACKEND == 'wasm' {
	// str returns a string representation of the given `f64` in a suitable notation.
	pub fn (x f64) str() string {
		if x == 0 || (x >= 0.0001 && x < 1.0e6) || (x <= -0.0001 && x > -1.0e6) {
			return strconv.ftoa_long_64(x)
		}
		return strconv.ftoa_64(x)
	}

	// str returns a string representation of the given `f32` in a suitable notation.
	pub fn (x f32) str() string {
		if x == 0 || (x >= f32(0.0001) && x < f32(1.0e6)) || (x <= f32(-0.0001) && x > f32(-1.0e6)) {
			return strconv.ftoa_long_32(x)
		}
		return strconv.ftoa_32(x)
	}
}

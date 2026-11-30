module color

import math

// linear_srgb_to_oklab converts a linear (not gamma-encoded) sRGB triple to an
// Oklab triple (lightness, a, b), using Björn Ottosson's direct matrices:
// https://bottosson.github.io/posts/oklab/#converting-from-linear-srgb-to-oklab
// Channels are not clamped, so extended-range colors round-trip.
pub fn linear_srgb_to_oklab(r f64, g f64, b f64) (f64, f64, f64) {
	l := math.cbrt(0.4122214708 * r + 0.5363325363 * g + 0.0514459929 * b)
	m := math.cbrt(0.2119034982 * r + 0.6806995451 * g + 0.1073969566 * b)
	s := math.cbrt(0.0883024619 * r + 0.2817188376 * g + 0.6299787005 * b)
	ok_l := 0.2104542553 * l + 0.7936177850 * m - 0.0040720468 * s
	ok_a := 1.9779984951 * l - 2.4285922050 * m + 0.4505937099 * s
	ok_b := 0.0259040371 * l + 0.7827717662 * m - 0.8086757660 * s
	return ok_l, ok_a, ok_b
}

// oklab_to_linear_srgb converts an Oklab triple (lightness, a, b) to a linear
// sRGB triple. It is the inverse of `linear_srgb_to_oklab`; the result is not
// clamped to `0.0 .. 1.0`.
pub fn oklab_to_linear_srgb(lightness f64, a f64, b f64) (f64, f64, f64) {
	l_root := lightness + 0.3963377774 * a + 0.2158037573 * b
	m_root := lightness - 0.1055613458 * a - 0.0638541728 * b
	s_root := lightness - 0.0894841775 * a - 1.2914855480 * b
	l := l_root * l_root * l_root
	m := m_root * m_root * m_root
	s := s_root * s_root * s_root
	r := 4.0767416621 * l - 3.3077115913 * m + 0.2309699292 * s
	g := -1.2684380046 * l + 2.6097574011 * m - 0.3413193965 * s
	bb := -0.0041960863 * l - 0.7034186147 * m + 1.7076147010 * s
	return r, g, bb
}

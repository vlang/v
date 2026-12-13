// vtest build: !musl? // gx now transitively imports sokol, and that needs GL/gl.h, which is not installed on the musl CIs
module gg

fn test_hex() {
	// valid colors
	// a := gg.hex(0x6c5ce7ff)
	// b := gg.rgba(108, 92, 231, 255)
	assert hex(0xff6600) == rgb(255, 102, 0) // orange
	// doesn't give right value with short hex value
	short := hex(0xfff)
	assert short != white
	// assert short == gg.Color{0, 0, 15, 255}
}

fn test_color_from_string() {
	// 6 digit #RRGGBB
	assert color_from_string('#FF0000') == red
	assert color_from_string('#00FF00') == green
	assert color_from_string('#0000FF') == blue
	// 3 digit shorthand #RGB: every digit is doubled
	assert color_from_string('#F00') == red
	assert color_from_string('#0F0') == green
	assert color_from_string('#00F') == blue
	assert color_from_string('#FFF') == white
	assert color_from_string('#000') == black
	assert color_from_string('#ABC') == rgb(0xAA, 0xBB, 0xCC)
	// 4 digit shorthand #RGBA: every digit is doubled, the last two give the alpha
	assert color_from_string('#F008') == rgba(255, 0, 0, 0x88)
	// 8 digit #RRGGBBAA: the last two digits give the alpha
	assert color_from_string('#FF000080') == rgba(255, 0, 0, 0x80)
	// unrecognised forms are black, like unknown color names
	assert color_from_string('#ggg') == black
	assert color_from_string('#12zz34') == black
	assert color_from_string('#12345x78') == black
	assert color_from_string('#abcdef') == rgb(0xAB, 0xCD, 0xEF)
	assert color_from_string('#') == black
	assert color_from_string('#F') == black
	assert color_from_string('#12345') == black
	assert color_from_string('red') == red
	assert color_from_string('not-a-color') == black
}

fn test_add() {
	a := rgba(100, 100, 100, 100)
	b := rgba(100, 100, 100, 100)
	r := rgba(200, 200, 200, 200)
	assert (a + b) == r

	assert red + green == yellow
	assert red + blue == magenta
	assert green + blue == cyan
}

fn test_sub() {
	a := rgba(100, 100, 100, 50)
	b := rgba(100, 100, 100, 100)
	r := rgba(0, 0, 0, 50)
	assert (a - b) == r

	assert white - green == magenta
	assert white - blue == yellow
	assert white - red == cyan
}

fn test_mult() {
	// normalized channel-wise multiply with rounding: (c1 * c2 + 127) / 255
	a := rgba(10, 10, 10, 10)
	b := rgba(10, 10, 10, 10)
	assert (a * b) == rgba(0, 0, 0, 0)
	c := rgba(200, 200, 200, 200)
	assert (c * c) == rgba(157, 157, 157, 157)
	// white is the neutral element
	assert white * white == white
	assert red * white == red
	assert red * red == red
}

fn test_div() {
	a := rgba(100, 100, 100, 100)
	b := rgba(10, 10, 10, 10)
	r := rgba(10, 10, 10, 10)
	assert (a / b) == r
	// a zero divisor channel saturates instead of panicking
	z := rgba(0, 0, 0, 0)
	assert (a / z) == rgba(255, 255, 255, 255)
	assert (z / z) == rgba(0, 0, 0, 0)
}

fn test_rgba8() {
	assert white.rgba8() == -1
	assert black.rgba8() == 255
	assert red.rgba8() == -16776961
	assert green.rgba8() == 16711935
	assert blue.rgba8() == 65535
}

fn test_bgra8() {
	assert white.bgra8() == -1
	assert black.bgra8() == 255
	assert red.bgra8() == 65535
	assert green.bgra8() == 16711935
	assert blue.bgra8() == -16776961
}

fn test_abgr8() {
	assert white.abgr8() == -1
	assert black.abgr8() == -16777216
	assert red.abgr8() == -16776961
	assert green.abgr8() == -16711936
	assert blue.abgr8() == -65536
}

fn test_over() {
	// shorten names:
	r := red
	g := green
	b := blue
	y := yellow
	semi_r := Color{255, 0, 0, 128}
	semi_g := Color{0, 255, 0, 128}
	semi_b := Color{0, 0, 255, 128}
	// fully opaque colors, should be preserved when laid *over* any others:
	assert b.over(g) == b
	assert r.over(g) == r
	assert y.over(r) == y
	assert g.over(r) == g

	// half transparent pure colors, *over* pure colors, should preserve them correspondingly:
	assert semi_r.over(r) == Color{255, 0, 0, 255} // preserve pure red
	assert semi_r.over(g) == Color{128, 126, 0, 255}
	assert semi_r.over(b) == Color{128, 0, 126, 255}

	assert semi_g.over(r) == Color{126, 128, 0, 255}
	assert semi_g.over(g) == Color{0, 255, 0, 255} // preserve pure green
	assert semi_g.over(b) == Color{0, 128, 126, 255}

	assert semi_b.over(r) == Color{126, 0, 128, 255}
	assert semi_b.over(g) == Color{0, 126, 128, 255}
	assert semi_b.over(b) == Color{0, 0, 255, 255} // preserve pure blue

	// fully transparent over fully transparent stays transparent (no divide by zero)
	transparent := Color{
		r: 0
		g: 0
		b: 0
		a: 0
	}
	assert transparent.over(transparent) == transparent
}

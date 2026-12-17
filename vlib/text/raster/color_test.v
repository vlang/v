module raster

// Color pins: exact RGBA bytes for straight-alpha source-over, union boxes
// for offset layers, and nearest-neighbour scaling of a small checker.

fn test_color_qround_half_up() {
	assert qround(2.5) == 3
	assert qround(2.49) == 2
	assert qround(-2.5) == -3
	assert qround(-2.49) == -2
	assert qround(0.0) == 0
	assert qround(7.0) == 7
}

fn test_color_tint_multiplies_alpha() {
	src := GlyphBitmap{
		coverage: [u8(255), 128]
		width:    2
		height:   1
		left:     1
		top:      2
	}
	out := tint_bitmap(src, Rgba{10, 20, 30, 200})
	assert out.width == 2 && out.height == 1
	assert out.left == 1 && out.top == 2
	// Alpha is coverage * paint alpha / 255, rounded half up.
	assert out.pixels == [u8(10), 20, 30, 200, 10, 20, 30, 100]
	assert tint_bitmap(GlyphBitmap{}, Rgba{}).is_empty()
	short := GlyphBitmap{
		coverage: [u8(255)]
		width:    2
		height:   2
	}
	assert tint_bitmap(short, Rgba{}).is_empty()
}

fn test_color_union_box() {
	a := GlyphBitmap{
		coverage: [u8(0), 0, 0, 0]
		width:    2
		height:   2
		left:     1
		top:      3
	}
	b := GlyphBitmap{
		coverage: [u8(0), 0, 0, 0, 0, 0]
		width:    3
		height:   2
		left:     2
		top:      1
	}
	u := color_union_box([a, b])
	// a reaches pen x -1..1, y 1..3; b reaches x -2..1, y -1..1.
	assert u.width == 3 && u.height == 4
	assert u.left == 2 && u.top == 3
	assert color_union_box([]).is_empty()
	assert color_union_box([GlyphBitmap{}]).is_empty()
}

fn test_color_composite_over_exact() {
	dst := ColorBitmap{
		pixels: [u8(0), 0, 255, 255]
		width:  1
		height: 1
	}
	src := ColorBitmap{
		pixels: [u8(255), 0, 0, 128]
		width:  1
		height: 1
	}
	out := composite_over(dst, src)
	assert out.width == 1 && out.height == 1
	// 50% red over opaque blue, with the two documented roundings.
	assert out.pixel(0, 0) == Rgba{128, 0, 127, 255}
}

fn test_color_composite_empty_side() {
	src := ColorBitmap{
		pixels: [u8(1), 2, 3, 4]
		width:  1
		height: 1
	}
	assert composite_over(ColorBitmap{}, src).pixel(0, 0) == Rgba{1, 2, 3, 4}
	assert composite_over(src, ColorBitmap{}).pixel(0, 0) == Rgba{1, 2, 3, 4}
	assert composite_layers([]).is_empty()
}

fn test_color_composite_layers_union() {
	a := ColorBitmap{
		pixels: [u8(10), 0, 0, 255]
		width:  1
		height: 1
	}
	b := ColorBitmap{
		pixels: [u8(0), 20, 0, 255]
		width:  1
		height: 1
		left:   -1
	}
	out := composite_layers([a, b])
	assert out.width == 2 && out.height == 1
	assert out.left == 0 && out.top == 0
	assert out.pixel(0, 0) == Rgba{10, 0, 0, 255}
	assert out.pixel(1, 0) == Rgba{0, 20, 0, 255}
}

fn test_color_scale_nearest() {
	src := GlyphBitmap{
		coverage: [u8(1), 2, 3, 4]
		width:    2
		height:   2
		left:     1
		top:      1
	}
	up := scale_bitmap_nearest(src, 2.0)
	assert up.width == 4 && up.height == 4
	assert up.left == 2 && up.top == 2
	assert up.coverage == [u8(1), 1, 2, 2, 1, 1, 2, 2, 3, 3, 4, 4, 3, 3, 4, 4]
	frac := scale_bitmap_nearest(src, 1.5)
	assert frac.width == 3 && frac.height == 3
	// Output pixel samples floor(x / scale), so column 2 reads column 1.
	assert frac.coverage == [u8(1), 1, 2, 1, 1, 2, 3, 3, 4]
	half := scale_bitmap_nearest(src, 0.5)
	assert half.width == 1 && half.height == 1
	assert half.coverage == [u8(1)]
	assert half.left == 1 && half.top == 1
	assert scale_bitmap_nearest(src, 0.0).is_empty()
	assert scale_bitmap_nearest(GlyphBitmap{}, 2.0).is_empty()
	// A scale that rounds the output box to nothing answers empty.
	assert scale_bitmap_nearest(src, 0.01).is_empty()
	short := GlyphBitmap{
		coverage: [u8(1)]
		width:    2
		height:   2
	}
	assert scale_bitmap_nearest(short, 2.0).is_empty()
}

fn test_color_union_box_extends_right_up() {
	a := GlyphBitmap{
		coverage: [u8(0)]
		width:    1
		height:   1
	}
	c := GlyphBitmap{
		coverage: [u8(0), 0]
		width:    1
		height:   2
		left:     -2
		top:      5
	}
	u := color_union_box([a, c])
	// a reaches x 0..1, y -1..0; c reaches x 2..3, y 3..5.
	assert u.width == 3 && u.height == 6
	assert u.left == 0 && u.top == 5
}

fn test_color_composite_layers_extends() {
	// Each later layer extends the union on one more side.
	a := ColorBitmap{
		pixels: [u8(10), 0, 0, 255]
		width:  1
		height: 1
	}
	right := ColorBitmap{
		pixels: [u8(0), 20, 0, 255]
		width:  1
		height: 1
		left:   -1
	}
	left := ColorBitmap{
		pixels: [u8(0), 0, 30, 255]
		width:  1
		height: 1
		left:   1
	}
	up := ColorBitmap{
		pixels: [u8(40), 0, 0, 255]
		width:  1
		height: 1
		top:    1
	}
	down := ColorBitmap{
		pixels: [u8(0), 50, 0, 255]
		width:  1
		height: 1
		top:    -2
	}
	out := composite_layers([a, right, left, up, down])
	// x spans -1..2, y spans -3..1.
	assert out.width == 3 && out.height == 4
	assert out.left == 1 && out.top == 1
	assert out.pixel(1, 1) == Rgba{10, 0, 0, 255}
	assert out.pixel(2, 1) == Rgba{0, 20, 0, 255}
	assert out.pixel(0, 1) == Rgba{0, 0, 30, 255}
	assert out.pixel(1, 0) == Rgba{40, 0, 0, 255}
	assert out.pixel(1, 3) == Rgba{0, 50, 0, 255}
}

fn test_color_composite_skips_transparent() {
	dst := ColorBitmap{
		pixels: [u8(10), 20, 30, 255]
		width:  1
		height: 1
	}
	src := ColorBitmap{
		pixels: [u8(1), 2, 3, 0]
		width:  1
		height: 1
	}
	assert composite_over(dst, src).pixel(0, 0) == Rgba{10, 20, 30, 255}
	short := ColorBitmap{
		pixels: [u8(9)]
		width:  1
		height: 1
	}
	assert composite_over(dst, short).pixel(0, 0) == Rgba{10, 20, 30, 255}
}

fn test_color_flatten_alpha() {
	c := ColorBitmap{
		pixels: [u8(10), 20, 30, 40, 50, 60, 70, 80]
		width:  2
		height: 1
		left:   1
		top:    2
	}
	g := flatten_alpha(c)
	assert g.width == 2 && g.height == 1
	assert g.left == 1 && g.top == 2
	assert g.coverage == [u8(40), 80]
	assert flatten_alpha(ColorBitmap{}).is_empty()
	short := ColorBitmap{
		pixels: [u8(1)]
		width:  2
		height: 1
	}
	assert flatten_alpha(short).is_empty()
}

fn test_color_bitmap_accessors() {
	b := ColorBitmap{
		pixels: [u8(1), 2, 3, 4, 5, 6, 7, 8]
		width:  2
		height: 1
	}
	assert !b.is_empty()
	assert b.pixel(0, 0) == Rgba{1, 2, 3, 4}
	assert b.pixel(1, 0) == Rgba{5, 6, 7, 8}
	assert b.pixel(-1, 0) == Rgba{}
	assert b.pixel(0, 1) == Rgba{}
	assert b.pixel(2, 0) == Rgba{}
	assert b.alpha_sum() == 12
	short := ColorBitmap{
		pixels: [u8(1), 2, 3, 4]
		width:  2
		height: 1
	}
	assert short.alpha_sum() == 0
	assert short.pixel(1, 0) == Rgba{}
	assert ColorBitmap{}.is_empty()
}

// vtest build: !macos && !linux

module canvas

fn test_text_platform_reports_errors_without_drawing() {
	// Fonts parse on every platform now; unreadable data is still an error.
	if _ := Typeface.from_data([u8(1)]) {
		assert false, 'invalid font data was accepted'
	} else {
		assert err.msg().contains('cannot load the font data')
	}
	if _ := Typeface.from_file('font.ttf') {
		assert false, 'a missing font file was accepted'
	}
	if _ := Typeface.from_ct_font(unsafe { nil }) {
		assert false, 'CTFont wrapping succeeded without CoreText'
	} else {
		assert err.msg().contains('CoreText')
	}
	mut s := new_raster_surface(width: 4, height: 4)!
	s.clear(0xff123456)
	s.draw_glyphs(Font{}, [u16(1)], [Point{}], Point{}, Paint{}) or {
		assert err.msg().contains('without a typeface')
		assert s.pixels.all(it == 0xff123456)
		return
	}
	assert false, 'drawing without a typeface succeeded'
}

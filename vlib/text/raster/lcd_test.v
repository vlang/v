module raster

// LCD pins: gray coverage splits into three subpixels with green at the
// center, edges replicate, and the accessors address subpixels by channel.

fn test_lcd_to_lcd_interpolates() {
	src := GlyphBitmap{
		coverage: [u8(0), 255]
		width:    2
		height:   1
		left:     1
		top:      2
	}
	lcd := to_lcd(src)
	assert lcd.width == 6 && lcd.height == 1
	assert lcd.left == 1 && lcd.top == 2
	// Green repeats gray; red and blue average the neighbours a third of a
	// pixel either side, edges replicated.
	assert lcd.data == [u8(0), 0, 85, 170, 255, 255]
	single := to_lcd(GlyphBitmap{
		coverage: [u8(100)]
		width:    1
		height:   1
	})
	assert single.data == [u8(100), 100, 100]
}

fn test_lcd_degenerate() {
	assert to_lcd(GlyphBitmap{}).is_empty()
	short := GlyphBitmap{
		coverage: [u8(255)]
		width:    2
		height:   2
	}
	assert to_lcd(short).is_empty()
}

fn test_lcd_accessors() {
	b := LcdBitmap{
		data:   [u8(1), 2, 3, 4, 5, 6]
		width:  6
		height: 1
	}
	assert !b.is_empty()
	assert b.sub(0, 0) == 1
	assert b.sub(5, 0) == 6
	assert b.sub(-1, 0) == 0
	assert b.sub(6, 0) == 0
	assert b.sub(0, 1) == 0
	assert b.channel(0, 0, 0) == 1
	assert b.channel(0, 0, 1) == 2
	assert b.channel(0, 0, 2) == 3
	assert b.channel(1, 0, 0) == 4
	assert b.channel(0, 0, 3) == 0
	assert b.channel(0, 0, -1) == 0
	assert b.channel_sum(0) == 5
	assert b.channel_sum(1) == 7
	assert b.channel_sum(2) == 9
	assert b.channel_sum(3) == 0
	assert b.ink_sum() == 21
	assert LcdBitmap{}.is_empty()
}

fn test_lcd_render_with_options() {
	src := GlyphBitmap{
		coverage: [u8(0), 255]
		width:    2
		height:   1
	}
	plain := render_with_options(src, RenderOptions{})
	assert !plain.has_lcd
	assert plain.lcd.is_empty()
	assert plain.gray.coverage == src.coverage
	both := render_with_options(src, RenderOptions{ lcd: true })
	assert both.has_lcd
	assert both.lcd.data == [u8(0), 0, 85, 170, 255, 255]
	bold := render_with_options(src, RenderOptions{
		lcd:   true
		synth: SynthOptions{
			embolden:    true
			strength_px: 1
		}
	})
	assert bold.gray.width == 4 && bold.gray.height == 3
	assert bold.has_lcd
	assert bold.lcd.width == 12 && bold.lcd.height == 3
}

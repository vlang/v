// vtest build: !musl? && !self_ubuntu_musl_ci? // needs X11/GL headers
module gg

fn test_color_eq_compares_every_channel() {
	assert red.eq(red)
	assert !red.eq(green)
	assert !rgba(1, 2, 3, 4).eq(rgba(1, 2, 3, 5))
	assert !rgba(1, 2, 3, 4).eq(rgba(1, 2, 4, 4))
	assert !rgba(1, 2, 3, 4).eq(rgba(1, 3, 3, 4))
	assert !rgba(1, 2, 3, 4).eq(rgba(2, 2, 3, 4))
	// The default alpha is opaque, so a 3-channel color equals its rgba form.
	assert rgb(1, 2, 3).eq(rgba(1, 2, 3, 255))
}

fn test_text_cfg_to_css_string_lists_the_set_styles() {
	assert TextCfg{ size: 16, family: 'serif' }.to_css_string() == ' 16px serif'
	assert TextCfg{
		size:   14
		bold:   true
		family: 'sans-serif'
	}.to_css_string() == 'bold  14px sans-serif'
	assert TextCfg{
		size:   12
		mono:   true
		italic: true
		family: 'monospace'
	}.to_css_string() == 'mono italic  12px monospace'
}

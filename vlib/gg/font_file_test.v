// vtest build: !musl? && !self_ubuntu_musl_ci? // gg needs host X11/GL headers
module main

import gg

fn test_add_font_file_reuses_the_registered_font_set() {
	mut ft := &gg.FT{}
	path := @VEXEROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'
	id := ft.add_font_file(path) or { panic('failed to register font') }
	assert id > 0
	assert ft.font_sets[id].len() == 1
	assert ft.fonts_map[path] == id
	count := ft.font_sets.len
	again := ft.add_font_file(path) or { panic('failed to reuse font') }
	assert again == id
	assert ft.font_sets.len == count
	assert ft.add_font_file(path + '.missing') == none
	assert ft.font_sets.len == count
}

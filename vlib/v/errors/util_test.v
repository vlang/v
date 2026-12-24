module errors

import v.ansi

fn test_kind_str_names_each_kind() {
	assert Kind.warning.str() == 'warning'
	assert Kind.notice.str() == 'notice'
	assert Kind.error.str() == 'error'
}

fn test_kind_color_wraps_text_only_when_colors_are_enabled() {
	defer {
		ansi.set_colors_enabled(true)
	}
	ansi.set_colors_enabled(false)
	for kind in [Kind.warning, Kind.notice, Kind.error] {
		assert kind.color('text') == 'text'
	}
	ansi.set_colors_enabled(true)
	assert Kind.warning.color('text') == ansi.yellow('text')
	assert Kind.notice.color('text') == ansi.blue('text')
	assert Kind.error.color('text') == ansi.red('text')
}

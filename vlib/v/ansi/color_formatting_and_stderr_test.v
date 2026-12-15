module ansi

import os

fn test_color_formatting_and_stderr_override() {
	set_colors_enabled(true)
	assert bold('x') == '\x1b[1mx\x1b[22m'
	assert red('x') == '\x1b[31mx\x1b[39m'
	assert yellow('x') == '\x1b[33mx\x1b[39m'
	assert blue('x') == '\x1b[34mx\x1b[39m'
	old_colors := os.getenv_opt('VCOLORS')
	defer {
		set_colors_enabled(true)
		if value := old_colors {
			os.setenv('VCOLORS', value, true)
		} else {
			os.unsetenv('VCOLORS')
		}
	}
	os.setenv('VCOLORS', 'always', true)
	assert bright_blue_stderr('x') == '\x1b[94mx\x1b[39m'
	set_colors_enabled(false)
	assert bold('x') == 'x'
	assert red('x') == 'x'
	assert yellow('x') == 'x'
	assert blue('x') == 'x'
	assert bright_blue_stderr('x') == 'x'
	set_colors_enabled(true)
	os.setenv('VCOLORS', 'never', true)
	assert bright_blue_stderr('x') == 'x'
}

// `VCOLORS` is the escape hatch, so it must win over whatever the terminal
// reports, in both directions.
fn test_stderr_supports_escape_sequences_honours_the_vcolors_override() {
	previous := os.getenv_opt('VCOLORS')
	defer {
		if value := previous {
			os.setenv('VCOLORS', value, true)
		} else {
			os.unsetenv('VCOLORS')
		}
	}
	os.setenv('VCOLORS', 'always', true)
	assert stderr_supports_escape_sequences()
	os.setenv('VCOLORS', 'never', true)
	assert !stderr_supports_escape_sequences()
	// Only those two values are an override; anything else falls through.
	os.setenv('VCOLORS', 'auto', true)
	assert stderr_supports_escape_sequences() == (!is_dumb_terminal() && is_terminal())
	os.unsetenv('VCOLORS')
	assert stderr_supports_escape_sequences() == (!is_dumb_terminal() && is_terminal())
}

// A dumb terminal never gets escapes, whatever the override-free answer would be.
fn test_stderr_supports_escape_sequences_refuses_a_dumb_terminal() {
	previous_colors := os.getenv_opt('VCOLORS')
	previous_term := os.getenv_opt('TERM')
	defer {
		if value := previous_colors {
			os.setenv('VCOLORS', value, true)
		} else {
			os.unsetenv('VCOLORS')
		}
		if value := previous_term {
			os.setenv('TERM', value, true)
		} else {
			os.unsetenv('TERM')
		}
	}
	os.unsetenv('VCOLORS')
	os.setenv('TERM', 'dumb', true)
	assert !stderr_supports_escape_sequences()
	// The override still wins over the terminal, so `always` is not suppressed here.
	os.setenv('VCOLORS', 'always', true)
	assert stderr_supports_escape_sequences()
}

fn is_dumb_terminal() bool {
	return os.getenv('TERM') == 'dumb'
}

fn is_terminal() bool {
	$if windows {
		return (os.is_atty(2) & 0x0004) > 0
	} $else {
		return os.is_atty(2) > 0
	}
}

module slog

import log
import term

// Level is the log level type shared with the `log` module.
pub type Level = log.Level

// TimeFormat is the time format type shared with the `log` module.
pub type TimeFormat = log.TimeFormat

// tag_to_console returns the tag for log level `l` as a colored string.
// It matches the tags written by the `log` module.
fn tag_to_console(l Level, short_tag bool) string {
	if short_tag {
		return match l {
			.disabled { ' ' }
			.fatal { term.red('F') }
			.error { term.red('E') }
			.warn { term.yellow('W') }
			.info { term.white('I') }
			.debug { term.magenta('D') }
		}
	}
	return match l {
		.disabled { '' }
		.fatal { term.red('FATAL') }
		.error { term.red('ERROR') }
		.warn { term.yellow('WARN ') }
		.info { term.white('INFO ') }
		.debug { term.magenta('DEBUG') }
	}
}

// tag_to_file returns the tag for log level `l` as a plain string.
fn tag_to_file(l Level, short_tag bool) string {
	if short_tag {
		return match l {
			.disabled { ' ' }
			.fatal { 'F' }
			.error { 'E' }
			.warn { 'W' }
			.info { 'I' }
			.debug { 'D' }
		}
	}
	return match l {
		.disabled { '     ' }
		.fatal { 'FATAL' }
		.error { 'ERROR' }
		.warn { 'WARN ' }
		.info { 'INFO ' }
		.debug { 'DEBUG' }
	}
}

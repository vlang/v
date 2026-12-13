import os

// Regression test: rune constants holding control characters must be emitted
// as valid C char literals. Previously they were written verbatim into the
// generated `#define`, so a `\r` produced a raw carriage return that split the
// macro across two lines and broke C compilation (e.g. vlang/coreutils `fold`).
const nul_char = `\0`
const bell_char = `\a`
const back_char = `\b`
const tab_char = `\t`
const newline_char = `\n`
const vtab_char = `\v`
const formfeed_char = `\f`
const return_char = `\r`
const escape_char = `\e`
const del_char = rune(127)

fn test_control_char_rune_consts() {
	assert int(nul_char) == 0
	assert int(bell_char) == 7
	assert int(back_char) == 8
	assert int(tab_char) == 9
	assert int(newline_char) == 10
	assert int(vtab_char) == 11
	assert int(formfeed_char) == 12
	assert int(return_char) == 13
	assert int(escape_char) == 27
	assert int(del_char) == 127
}

fn test_control_char_consts_usable_in_expr() {
	// exercise the consts in real expressions, matching the coreutils `fold` usage
	mut column := 5
	column = if return_char == `\r` { 0 } else { column + 1 }
	assert column == 0
	assert back_char == `\b`
	assert tab_char != newline_char
}

fn test_escape_rune_in_runtime_expression() {
	mut value := `\e`
	assert int(value) == 27
	value = `x`
	assert int(value) == 120
}

const shdc_exe_name = 'sokol-shdc.exe'
const tool_name = os.file_name(os.executable())
const cache_dir = os.join_path(os.cache_dir(), 'v', tool_name)
const shdc = shdc_exe()

fn test_const_call_expr_order() {
	dump(cache_dir)
	dump(shdc)
	assert shdc.contains(cache_dir)
	assert shdc.contains(tool_name)
	assert shdc.ends_with(shdc_exe_name)
}

fn shdc_exe() string {
	return os.join_path(cache_dir, shdc_exe_name)
}

fn test_const_order() {
	// Ensures that cache_dir is initialised *first*, and *then* shdc
	// even though `shdc` is initialised with the "simpler" call expression `shdc_exe()`,
	// that seemingly does not use any other consts:
	assert cache_dir.len > 1
	assert shdc != '/sokol-shdc.exe'
}

const exe_path = os.executable()
const exe_old_path = '${exe_path}.old'

fn test_main() {
	assert exe_path == os.executable()
	assert exe_old_path == '${os.executable()}.old'
}

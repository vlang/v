module builtinfiles

// Shared with the device request in device/builtins.v.
pub const scope = 1 << 30
pub const last_group = 8

// path returns the source file requested by a device/builtins.v group bit.
pub fn path(group int) string {
	if group == 1 { return 'vlib/builtin/chan_option_result.v' }
	if group == 2 { return 'vlib/builtin/meta_attribute.v' }
	if group == 4 { return 'vlib/builtin/string_interpolation.v' }
	if group == 8 { return 'vlib/builtin/array.v' }
	return ''
}

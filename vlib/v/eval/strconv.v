module eval

import strconv
import v.flat

// atof64 reinterprets IEEE 754 bits through a union. Use the deterministic host
// parser so its flags, rounding, and errors agree with ordinary V execution.
fn (e &Eval) call_float_parser(args []Value) !MaybeValue {
	if args.len < 1 || args.len > 2 {
		return error('v.eval: strconv.atof64 expects a string and optional parsing parameters')
	}
	input := e.expect_string_arg(args, 0)!
	mut allow_extra_chars := false
	mut allow_overflow := false
	if args.len == 2 {
		param := args[1]
		if param !is StructValue {
			return error('v.eval: strconv.atof64 expects AtoF64Param parsing parameters')
		}
		allow_extra_chars = e.value_as_bool(param.fields['allow_extra_chars'] or { Value(false) })!
		allow_overflow = e.value_as_bool(param.fields['allow_overflow'] or { Value(false) })!
	}
	parsed := strconv.atof64(input,
		allow_extra_chars: allow_extra_chars
		allow_overflow:    allow_overflow
	) or {
		return signed_parser_error(err, e.comptime_mode)
	}
	return MaybeValue{
		found: true
		value: e.adapt_value_to_type_name(Value(parsed), flat.source_type_id('!f64'))
	}
}

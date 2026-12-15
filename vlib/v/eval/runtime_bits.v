module eval

import math.bits

fn (e &Eval) maybe_call_runtime_bits_builtin(fn_name string, args []Value) !MaybeValue {
	if fn_name !in ['__builtin_clz', '__builtin_clzll', '__builtin_ctz', '__builtin_ctzll',
		'__builtin_popcount', '__builtin_popcountll'] {
		return MaybeValue{}
	}
	if e.comptime_mode {
		return error('vmeta: native bit operations are not available at compile time')
	}
	if args.len != 1 {
		return error('v.eval: C.${fn_name} expects one integer argument')
	}
	if args[0] !is i64 && args[0] !is EnumValue {
		return error('v.eval: C.${fn_name} expects one integer argument')
	}
	wide := fn_name.ends_with('ll')
	raw := u64(e.value_as_int(args[0])!)
	value := if wide { raw } else { u64(u32(raw)) }
	// The V wrappers handle zero before calling clz/ctz. Their native C
	// intrinsics leave this input undefined, so direct calls must reject it.
	if value == 0 && !fn_name.starts_with('__builtin_popcount') {
		return error('v.eval: C.${fn_name} requires a nonzero argument')
	}
	count := match fn_name {
		'__builtin_clz' { bits.leading_zeros_32(u32(value)) }
		'__builtin_clzll' { bits.leading_zeros_64(value) }
		'__builtin_ctz' { bits.trailing_zeros_32(u32(value)) }
		'__builtin_ctzll' { bits.trailing_zeros_64(value) }
		'__builtin_popcount' { bits.ones_count_32(u32(value)) }
		else { bits.ones_count_64(value) }
	}
	return MaybeValue{ found: true, value: Value(i64(count)) }
}

type ReadI32Fn = fn (values &[]i32)
type AppendI32Fn = fn (mut values []i32)
type AppendF32Fn = fn (mut values []f32)

type ArrayFn = ReadI32Fn | AppendI32Fn | AppendF32Fn

fn append_i32(mut values []i32) {
	values << 10
}

fn append_f32(mut values []f32) {
	values << 2.5
}

fn test_cast_function_to_sum_and_call_narrowed_variant() {
	callback := ArrayFn(append_i32)
	if callback is AppendI32Fn {
		mut values := [i32(1)]
		callback(mut values)
		assert values == [i32(1), 10]
		// vfmt off
		(callback)(mut values)
		// vfmt on
		assert values == [i32(1), 10, 10]
	} else {
		assert false
	}
}

fn test_call_explicit_function_alias_variant_after_match() {
	callback := ArrayFn(AppendF32Fn(append_f32))
	match callback {
		AppendF32Fn {
			mut values := [f32(1)]
			callback(mut values)
			assert values == [f32(1), 2.5]
		}
		else {
			assert false
		}
	}
}

fn test_cast_function_to_optional_sum() {
	callback := ?ArrayFn(append_i32) or { panic('expected a callback') }
	assert callback is AppendI32Fn
}

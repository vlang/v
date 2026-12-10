module eval

import v.flat

fn (e &Eval) maybe_call_runtime_string_method(value string, name string, args []Value) !MaybeValue {
	mut result := void_value()
	match name {
		'bytes' {
			result = ArrayValue{ elem_type_name: flat.source_type_u8, values: value.bytes().map(Value(i64(it))) }
		}
		'clone' { result = Value(value.clone()) }
		'contains' { result = Value(value.contains(e.expect_string_arg(args, 0)!)) }
		'contains_any' { result = Value(value.contains_any(e.expect_string_arg(args, 0)!)) }
		'contains_only' { result = Value(value.contains_only(e.expect_string_arg(args, 0)!)) }
		'starts_with' { result = Value(value.starts_with(e.expect_string_arg(args, 0)!)) }
		'ends_with' { result = Value(value.ends_with(e.expect_string_arg(args, 0)!)) }
		'contains_u8' { result = Value(value.contains_u8(u8(e.value_as_int(args[0])!))) }
		'index_u8' { result = Value(i64(value.index_u8(u8(e.value_as_int(args[0])!)))) }
		'last_index_u8' { result = Value(i64(value.last_index_u8(u8(e.value_as_int(args[0])!)))) }
		'to_lower' { result = Value(value.to_lower()) }
		'to_lower_ascii' { result = Value(value.to_lower_ascii()) }
		'to_upper' { result = Value(value.to_upper()) }
		'to_upper_ascii' { result = Value(value.to_upper_ascii()) }
		'trim_space' { result = Value(value.trim_space()) }
		'trim_space_left' { result = Value(value.trim_space_left()) }
		'trim_space_right' { result = Value(value.trim_space_right()) }
		'trim' { result = Value(value.trim(e.expect_string_arg(args, 0)!)) }
		'trim_left' { result = Value(value.trim_left(e.expect_string_arg(args, 0)!)) }
		'trim_right' { result = Value(value.trim_right(e.expect_string_arg(args, 0)!)) }
		'trim_string_left' { result = Value(value.trim_string_left(e.expect_string_arg(args, 0)!)) }
		'trim_string_right' {
			result = Value(value.trim_string_right(e.expect_string_arg(args, 0)!))
		}
		'all_before', 'before' { result = Value(value.all_before(e.expect_string_arg(args, 0)!)) }
		'all_after', 'after' { result = Value(value.all_after(e.expect_string_arg(args, 0)!)) }
		'all_before_last' { result = Value(value.all_before_last(e.expect_string_arg(args, 0)!)) }
		'all_after_last' { result = Value(value.all_after_last(e.expect_string_arg(args, 0)!)) }
		'all_after_first' { result = Value(value.all_after_first(e.expect_string_arg(args, 0)!)) }
		'replace' {
			result = Value(value.replace(e.expect_string_arg(args, 0)!, e.expect_string_arg(args, 1)!))
		}
		'replace_once' {
			result = Value(value.replace_once(e.expect_string_arg(args, 0)!, e.expect_string_arg(args, 1)!))
		}
		'split' { result = runtime_os_strings(value.split(e.expect_string_arg(args, 0)!)) }
		'split_any' { result = runtime_os_strings(value.split_any(e.expect_string_arg(args, 0)!)) }
		'split_into_lines' { result = runtime_os_strings(value.split_into_lines()) }
		'split_by_space' { result = runtime_os_strings(value.split_by_space()) }
		'fields' { result = runtime_os_strings(value.fields()) }
		'index', 'last_index', 'index_after' {
			needle := e.expect_string_arg(args, 0)!
			index := if name == 'index' {
				value.index(needle) or { return MaybeValue{ found: true, value: void_value() } }
			} else if name == 'last_index' {
				value.last_index(needle) or { return MaybeValue{ found: true, value: void_value() } }
			} else {
				value.index_after(needle, int(e.value_as_int(args[1])!)) or { return MaybeValue{ found: true, value: void_value() } }
			}
			result = e.adapt_value_to_type_name(Value(i64(index)), flat.source_type_id('?int'))
		}
		else { return MaybeValue{} }
	}
	return MaybeValue{ found: true, value: result }
}

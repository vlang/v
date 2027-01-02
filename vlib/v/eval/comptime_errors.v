module eval

import v.flat
import v.types as vtypes

const comptime_builtin_message_error = flat.source_type_id('builtin.MessageError')

fn (mut e Eval) prepare_comptime_types() {
	// Error results use the same interface and payload compatibility as runtime
	// compilation. Collect declarations only; the original program is checked by
	// the normal compiler after early compile-time values have been materialized.
	mut checker := vtypes.TypeChecker.new(e.a)
	checker.collect(e.a)
	e.comptime_type_checker = &checker
}

fn (e &Eval) result_value_is_error(value Value, payload_type u32) bool {
	actual := comptime_nominal_value_type(value)
	if actual == 0 {
		return false
	}
	if !e.comptime_mode || isnil(e.comptime_type_checker) {
		return actual == flat.source_type_id('MessageError')
	}
	mut checker := *e.comptime_type_checker
	checker.cur_module = e.current_module_name()
	checker.cur_file = e.current_file_name()
	// The evaluator's error() builtin can also be used by a parsed unit fixture
	// without the builtin module's declarations. Its qualified identity must not
	// resolve to an unrelated MessageError declared in the current module.
	is_builtin_error := actual == comptime_builtin_message_error
	if !is_builtin_error && !checker.named_type_compatible_with_ierror(actual) {
		return false
	}
	expected := e.comptime_bound_type(payload_type)
	if is_builtin_error && expected in [eval_type_ierror, flat.source_type_id('builtin.IError')] {
		return false
	}
	// A value that implements IError can still be the successful payload of !T.
	// For example, returning ProbeError from !ProbeError or from another interface
	// it implements is a success; returning it from !int is an error.
	if (!is_builtin_error || actual in e.structs)
		&& e.comptime_unaliased_type(expected) != flat.source_type_string
		&& checker.slot_value_compatible(checker.parse_type(actual), checker.parse_type(expected)) {
		return false
	}
	return true
}

fn comptime_nominal_value_type(value Value) u32 {
	return match value {
		StructValue { value.type_name }
		EnumValue { value.type_name }
		SumValue { value.type_name }
		InterfaceValue { comptime_nominal_value_type(*value.payload) }
		else { u32(0) }
	}
}

fn (e &Eval) comptime_check_error_interface_conversion(source_type u32, target_type u32) ! {
	if !e.comptime_mode || isnil(e.comptime_type_checker) || source_type == 0 || target_type == 0 {
		return
	}
	actual := e.comptime_bound_type(source_type)
	if e.type_alias_info_in_module(actual, e.current_module_name()) == none {
		return
	}
	mut checker := *e.comptime_type_checker
	checker.cur_module = e.current_module_name()
	checker.cur_file = e.current_file_name()
	if !checker.named_type_compatible_with_ierror(actual) {
		return
	}
	target := e.comptime_bound_type(target_type)
	is_result := flat.source_type_shape(target).has(.result_type)
	expected := if is_result { flat.source_type_syntax(target).raw_base() } else { target }
	underlying := e.comptime_unaliased_type(expected)
	if checker.parse_type(underlying) is vtypes.Interface
		|| (is_result && (underlying == flat.source_type_string
			|| !checker.slot_value_compatible(checker.parse_type(actual), checker.parse_type(expected)))) {
		return error('vmeta: error alias `${flat.source_type_name(actual)}` cannot be converted to an interface at compile time')
	}
}

fn (e &Eval) comptime_is_intrinsic_error_result(id flat.NodeId, expected_type u32, value Value) bool {
	if !e.comptime_mode || comptime_nominal_value_type(value) != comptime_builtin_message_error
		|| !flat.source_type_shape(e.comptime_bound_type(expected_type)).has(.result_type) {
		return false
	}
	node := e.node(id)
	if node.kind != .call || node.children_count == 0 { return false }
	callee := e.child_node(node, 0)
	return callee.kind == .ident && callee.value_text() in ['error', 'error_with_code']
		&& !e.lookup_var(callee.value_text()).found
}

fn comptime_error_result(value Value) Value {
	return StructValue{
		type_name: eval_type_result
		wrapper:   .result
		fields:    {
			'is_error': Value(true)
			'err':      value
			'data':     void_value()
		}
	}
}

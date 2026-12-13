module eval

import v.parser

const comptime_error_declarations = '
interface IError {
	msg() string
	code() int
}
struct ProbeError {
	detail string
	status int
}
fn (value ProbeError) msg() string { return value.detail }
fn (value ProbeError) code() int { return value.status }
fn fail() !int { return ProbeError{detail: "probe failed", status: 7} }
'

fn comptime_error_value(source string) !Value {
	mut runner := create()
	mut p := parser.Parser.new(&runner.prefs)
	a := p.parse_text('comptime_errors_test.v', comptime_error_declarations + source)
	defer { a.free_parents() }
	assert p.diagnostics.len == 0, p.diagnostics.str()
	runner.prepare_comptime(a)!
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			return runner.evaluate_comptime(a.child(&node, 0), 'main', 'comptime_errors_test.v', 0)
		}
	}
	return error('test has no answer constant')
}

fn test_comptime_custom_errors_select_or_handler() {
	assert comptime_error_value('
fn recover() int { fail() or { return 1 }; return 2 }
const answer = recover()
')! == Value(i64(1))
	assert comptime_error_value('
fn recover() int {
	fail() or {
		if err.msg() != "probe failed" { return -1 }
		return err.code()
	}
	return 2
}
const answer = recover()
')! == Value(i64(7))
}

fn test_comptime_custom_errors_propagate_through_results_and_interfaces() {
	for source in [
		'fn forward() !int { return fail()! }',
		'fn error_value() IError { return ProbeError{status: 7} }\nfn forward() !int { return error_value() }',
	] {
		assert comptime_error_value(source + '
fn recover() int { forward() or { return err.code() }; return 2 }
const answer = recover()
')! == Value(i64(7))
	}
}

fn test_comptime_error_implementations_can_be_successful_result_payloads() {
	for payload_type in ['ProbeError', 'IError', 'Described'] {
		assert comptime_error_value('
interface Described { msg() string }
fn payload() !${payload_type} { return ProbeError{detail: "success", status: 7} }
fn recover() string {
	value := payload() or { return "wrong error branch" }
	return value.msg()
}
const answer = recover()
')! == Value('success'), payload_type
	}
}

fn test_comptime_user_fields_do_not_masquerade_as_result_storage() {
	assert comptime_error_value('
struct Data { data int; is_error bool }
fn payload() !Data { return Data{data: 42, is_error: true} }
fn recover() int {
	value := payload() or { return -1 }
	return value.data
}
const answer = recover()
')! == Value(i64(42))
}

fn test_comptime_imported_error_interfaces_use_the_declaring_scope() {
	mut runner := create()
	mut p := parser.Parser.new(&runner.prefs)
	p.parse_text('builtin.v', 'module builtin\npub interface IError { msg() string; code() int }')
	p.parse_text('faults.v', 'module faults
struct ProbeError {}
fn (value ProbeError) msg() string { return "probe" }
fn (value ProbeError) code() int { return 7 }
pub fn payload() !IError { return ProbeError{} }
pub fn fail() !int { return ProbeError{} }
')
	p.parse_text('main.v', 'import faults
fn recover() int {
	value := faults.payload() or { return -1 }
	faults.fail() or { return value.code() + err.code() }
	return -2
}
const answer = recover()
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	defer { p.a.free_parents() }
	runner.prepare_comptime(p.a)!
	for node in p.a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			assert runner.evaluate_comptime(p.a.child(&node, 0), 'main', 'main.v', 0)! == Value(i64(14))
			return
		}
	}
	assert false, 'missing answer constant'
}

fn test_comptime_builtin_errors_keep_their_identity_when_the_name_is_shadowed() {
	assert comptime_error_value('
struct MessageError {}
fn shadowed_fail() !int { return error_with_code("builtin provenance", 19) }
fn recover() int {
	shadowed_fail() or {
		if err.msg() != "builtin provenance" { return -1 }
		return err.code()
	}
	return -2
}
const answer = recover()
')! == Value(i64(19))
}

fn test_comptime_direct_builtin_error_calls_remain_errors_for_interface_payloads() {
	for payload_type in ['IError', 'Described'] {
		assert comptime_error_value('
interface Described { msg() string }
fn payload() !${payload_type} { return error("expected failure") }
fn recover() string {
	payload() or { return err.msg() }
	return "wrong success branch"
}
const answer = recover()
')! == Value('expected failure'), payload_type
	}
}

fn test_comptime_nominal_enum_and_sum_errors_dispatch_their_own_methods() {
	for error_type, initializer in {
		'EnumError': 'EnumError.failed'
		'SumError':  'SumError(FirstError{})'
	} {
		assert comptime_error_value('
enum EnumError { failed }
fn (value EnumError) msg() string { return "nominal error" }
fn (value EnumError) code() int { return 11 }
struct FirstError {}
struct SecondError {}
type SumError = FirstError | SecondError
fn (value SumError) msg() string { return "nominal error" }
fn (value SumError) code() int { return 11 }
fn error_value() IError { value := ${initializer}; return value }
fn nominal_fail() !int { return error_value() }
fn payload() !${error_type} { value := ${initializer}; return value }
fn recover() int {
	value := payload() or { return -1 }
	nominal_fail() or {
		if err.msg() != "nominal error" { return -2 }
		return err.code() + value.code()
	}
	return -3
}
const answer = recover()
')! == Value(i64(22)), error_type
	}
}

fn test_comptime_scalar_error_alias_interface_conversion_is_explicitly_unsupported() {
	for source in [
		'fn alias_fail() !string { return IError(AliasError(33)) }',
		'fn error_value() IError { return AliasError(33) }\nfn alias_fail() !string { return error_value() }',
	] {
		comptime_error_value('
type AliasError = int
fn (value AliasError) msg() string { return "alias failure" }
fn (value AliasError) code() int { return int(value) }
' + source + '
fn recover() int { alias_fail() or { return 1 }; return 2 }
const answer = recover()
') or {
			assert err.msg().contains('error alias'), err.msg()
			assert err.msg().contains('cannot be converted to an interface at compile time'), err.msg()
			continue
		}
		assert false, 'scalar aliases must retain nominal identity or report the unsupported conversion'
	}
}

fn test_comptime_option_wrapping_preserves_a_payload_named_option() {
	assert comptime_error_value('
struct Option { data int; state int }
fn get() ?Option { return Option{data: 42, state: 1} }
fn read() int {
	value := get() or { return -1 }
	return value.data
}
const answer = read()
')! == Value(i64(42))
}

fn test_comptime_missing_map_defaults_preserve_option_wrapper_identity() {
	assert comptime_error_value('
struct Payload { data int; state int; is_error bool }
struct Defaults {
	value ?Payload = Payload{data: 42, state: 1, is_error: true}
}
fn read() int {
	values := map[string]Defaults{}
	missing := values["missing"]
	payload := missing.value or { return -1 }
	return payload.data
}
const answer = read()
')! == Value(i64(42))
}

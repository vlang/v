module eval

import strings
import v.flat
import v.parser

fn comptime_string_test_value(source string, budget u64) !Value {
	mut runner := create()
	mut p := parser.Parser.new(&runner.prefs)
	a := p.parse_text('comptime_string_test.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	runner.prepare_comptime(a)!
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			return runner.evaluate_comptime(a.child(&node, 0), 'main', 'comptime_string_test.v', budget)
		}
	}
	return error('test has no answer constant')
}

fn test_comptime_aggregate_string_conversion_quotes_and_preserves_widths() {
	for source, expected in {
		'const answer = ["a", "b"].str()':                  "['a', 'b']"
		'const answer = [u64(18446744073709551615)].str()': '[18446744073709551615]'
		'const answer = {"b": 2, "a": 1}.str()':            "{'b': 2, 'a': 1}"
		'const answer = [rune(65)].str()':                  '[`A`]'
		'const answer = [u8(255), 0]!.str()':               '[255, 0]'
	} {
		assert comptime_string_test_value(source, 0)! == Value(expected), source
	}
}

fn test_comptime_default_struct_string_preserves_field_order_and_custom_methods() {
	value := comptime_string_test_value('
struct Label { name string }
fn (value Label) str() string { return "label:" + value.name }
struct Sample {
	second int
	first string
	label Label
	hidden string @[str: skip]
}
const answer = Sample{second: 2, first: "one", label: Label{name: "ok"}, hidden: "secret"}.str()
', 0)!
	assert value == Value("Sample{\n    second: 2\n    first: 'one'\n    label: label:ok\n}")
}

fn test_comptime_explicit_custom_string_method_retains_receiver_mutation() {
	value := comptime_string_test_value('
struct Counter {
mut:
	value int
}
fn (mut counter Counter) str() string { counter.value++; return "changed" }
fn run() int {
	mut counter := Counter{}
	text := counter.str()
	assert text == "changed"
	return counter.value
}
const answer = run()
', 0)!
	assert value == Value(i64(1))
}

fn test_comptime_string_conversion_charges_each_collection_element() {
	mut runner := create()
	runner.comptime_mode = true
	runner.comptime_limit = 3
	value := ArrayValue{
		elem_type_name: flat.source_type_int
		values:         [Value(i64(1)), Value(i64(2)), Value(i64(3))]
	}
	runner.comptime_display_string(value, 0) or {
		assert err.msg().contains('exceeded 3 steps'), err.msg()
		return
	}
	assert false, 'string conversion bypassed the evaluation budget'
}

fn test_comptime_string_conversion_limits_depth() {
	mut runner := create()
	runner.comptime_mode = true
	runner.comptime_limit = 1000
	mut value := Value(i64(1))
	for _ in 0 .. comptime_max_depth {
		value = ArrayValue{ values: [value] }
	}
	runner.comptime_display_string(value, 0) or {
		assert err.msg().contains('string conversion depth exceeded 64'), err.msg()
		return
	}
	assert false, 'nested string conversion bypassed its depth limit'
}

fn test_comptime_string_append_checks_size_before_growing() {
	mut out := strings.new_builder(8)
	comptime_string_append(mut out, 'prefix')!
	comptime_string_append(mut out, 'x'.repeat(comptime_string_max_len)) or {
		assert err.msg().contains('16 MiB value limit'), err.msg()
		assert out.str() == 'prefix'
		return
	}
	assert false, 'oversized string was appended'
}

fn test_comptime_sum_strings_preserve_unique_declared_aliases() {
	value := comptime_string_test_value('
type Code = int
type Choice = Code | string
const answer = Choice(Code(7)).str()
', 0)!
	assert value == Value('Choice(Code(7))')
}

fn test_comptime_enum_array_strings_keep_shorthand_element_identity() {
	value := comptime_string_test_value('
enum Shade { red = 3 blue = 7 }
const answer = [Shade.red, .blue].str()
', 0)!
	assert value == Value('[red, blue]')
}

fn test_comptime_sum_string_rejects_lost_variant_identity() {
	comptime_string_test_value('
type Choice = int | u64
const answer = Choice(u64(7)).str()
', 0) or {
		assert err.msg().contains('sum variant identity is ambiguous'), err.msg()
		return
	}
	assert false, 'ambiguous scalar variant was rendered with a guessed type'
}

fn test_comptime_string_conversion_rejects_target_dependent_char_signedness() {
	comptime_string_test_value('const answer = [char(255)].str()', 0) or {
		assert err.msg().contains('target C char signedness'), err.msg()
		return
	}
	assert false, 'non-ASCII char was rendered using a guessed signedness'
}

fn test_comptime_implicit_mutable_string_method_is_diagnosed() {
	comptime_string_test_value('
struct Counter {
mut:
	value int
}
fn (mut counter Counter) str() string { counter.value++; return "changed" }
fn show() string {
	mut counter := Counter{}
	return "\${counter}"
}
const answer = show()
', 0) or {
		assert err.msg().contains('mutable str receiver'), err.msg()
		assert err.msg().contains('call .str() explicitly'), err.msg()
		return
	}
	assert false, 'implicit conversion silently discarded a mutable receiver'
}

fn test_comptime_string_reads_mutated_map_alias_storage() {
	value := comptime_string_test_value('
fn show_alias() string {
	mut values := {"first": 1, "second": 2}
	alias := values
	values["first"] = 9
	values["third"] = 3
	before := alias.str()
	values.delete("second")
	return before + "|" + alias.str()
}
const answer = show_alias()
', 0)!
	assert value == Value("{'first': 9, 'second': 2, 'third': 3}|{'first': 9, 'third': 3}")
}

fn test_comptime_string_preserves_generic_attributes_in_embedding() ! {
	mut runner := create()
	runner.run_text('
@[autostr: allowrecurse]
struct GenericStringNode[T] {
	value T
	hidden string @[str: skip]
	children []GenericStringNode[T]
}
fn sample() GenericStringNode[int] {
	return GenericStringNode[int]{
		value: 1
		hidden: "outer-secret"
		children: [GenericStringNode[int]{value: 2, hidden: "inner-secret"}]
	}
}
fn main() {}
')!
	value := runner.call_function('main', 'sample', [])!.values[0]
	text := runner.comptime_display_string(value, runner.runtime_type_id(value))!
	assert text.contains('value: 1'), text
	assert text.contains('value: 2'), text
	assert !text.contains('hidden'), text
	assert !text.contains('secret'), text
	assert !text.contains('<circular>'), text
}

fn test_comptime_string_dispatches_generic_custom_methods() {
	value := comptime_string_test_value('
struct GenericStringLabel[T] { value T }
fn (label GenericStringLabel[T]) str() string {
	return "custom:" + label.value.str()
}
fn show_label() string {
	label := GenericStringLabel[int]{value: 7}
	return label.str() + "|" + "\${label}"
}
const answer = show_label()
', 0)!
	assert value == Value('custom:7|custom:7')
}

fn test_comptime_string_reads_native_array_view_contents() ! {
	mut runner := create()
	owner := ArrayValue{
		elem_type_name: flat.source_type_int
		values:         [Value(i64(1)), Value(i64(2)), Value(i64(3))]
	}
	data := runner.array_data_reference(owner)!
	view := ArrayValue{
		elem_type_name:  flat.source_type_int
		has_native_data: true
		native_data:     runner.reference_offset(data, 1)!
		native_len:      2
		native_cap:      2
	}
	runner.reference_write(runner.reference_offset(data, 1)!, Value(i64(9)))!
	assert runner.comptime_display_string(view, flat.source_type_id('[]int'))! == '[9, 3]'
}

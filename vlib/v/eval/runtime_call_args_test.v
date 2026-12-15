module eval

fn test_eval_named_options_preserve_defaults_and_field_types() {
	mut e := create()
	e.run_text('
@[params]
struct Options {
	label string = "default"
	width u8 = 7
	count int = 3
}
fn describe(prefix string, options Options) string {
	assert sizeof(options.width) == 1
	return "\${prefix}:\${options.label}:\${options.width}:\${options.count}"
}
fn main() {
	assert describe("one", count: 9, label: "custom") == "one:custom:7:9"
	assert describe("two", width: u8(255)) == "two:default:255:3"
}
') or { panic(err) }
}

fn test_eval_named_options_evaluate_fields_once_and_skip_overridden_defaults() {
	mut e := create()
	e.run_text('
__global calls = 0
fn next(value int) int {
	calls = calls * 10 + value
	return value
}
@[params]
struct Options {
	first int = next(9)
	second int
}
fn consume(prefix int, options Options) int {
	return prefix + options.first + options.second
}
fn main() {
	assert consume(next(1), first: next(2), second: next(3)) == 6
	assert calls == 123
}
') or { panic(err) }
}

fn test_eval_named_options_propagate_return_from_field_expression() {
	mut e := create()
	e.run_text('
@[params]
struct Options { value int }
fn consume(options Options) int { return options.value }
fn missing() ?int { return none }
fn early() int {
	consume(value: missing() or { return 17 })
	return 0
}
fn main() { assert early() == 17 }
') or { panic(err) }
}

fn test_eval_named_options_work_for_methods_and_generic_fields() {
	mut e := create()
	e.run_text('
@[params]
struct Options[T] { value T }
struct Receiver { offset int }
fn (receiver Receiver) take(options Options[u16]) u16 {
	assert sizeof(options.value) == 2
	return options.value + u16(receiver.offset)
}
fn main() {
	receiver := Receiver{offset: 3}
	assert receiver.take(value: u16(400)) == u16(403)
}
') or { panic(err) }
}

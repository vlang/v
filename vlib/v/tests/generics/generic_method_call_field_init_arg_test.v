// https://github.com/vlang/v/issues/35172
// The trailing `field: value` args of a method-level generic call are packed
// when the call is rewritten, after the caller's body was transformed. The
// statements their values need (here the map literal) must stay in front of
// the call instead of leaking away.
struct Options {
	texts map[string]string
}

struct Context {}

fn (c Context) open[T](form T, opts Options) string {
	return '${form} ${opts.texts}'
}

struct Command {}

fn (c Command) run() string {
	return Context{}.open(1,
		texts: {
			'a': 'b'
		}
	)
}

struct Binding[T] {
	command T
}

fn (b Binding[T]) invoke() string {
	command := b.command
	return command.run()
}

fn test_field_init_arg_values_keep_their_statements_in_a_generic_method_call() {
	assert Binding[Command]{}.invoke() == "1 {'a': 'b'}"
}

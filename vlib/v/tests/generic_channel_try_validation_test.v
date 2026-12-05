import os

struct ChannelTryCase {
	body    string
	decl    string
	typ     string = 'int'
	message string
}

fn check_channel_try_cases(directory string, cases []ChannelTryCase) ! {
	source := os.join_path(directory, 'main.v')
	mut lines := []string{}
	mut calls := []string{}
	for i, case in cases {
		name := 'invalid_${i}'
		lines << [case.decl, 'fn ${name}[T](ch chan T) {', case.body, '}']
		calls << '\t${name}[${case.typ}](chan ${case.typ}{cap: 1})'
	}
	lines << 'fn main() {'
	lines << calls
	lines << '}'
	os.write_file(source, lines.join('\n') + '\n')!
	result := os.exec([@VEXE, '-o', os.join_path(directory, 'out.c'), source])
	assert result.exit_code != 0, result.output
	for case in cases {
		assert result.output.contains(case.message), '${case.body}\n${result.output}'
	}
}

fn test_generic_channel_try_methods_validate_specialized_arguments() {
	directory := os.join_path(os.vtmp_dir(), 'generic_channel_try_${os.getpid()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	// These push arguments are rejected before the specialization checks run.
	check_channel_try_cases(directory, [
		ChannelTryCase{
			body:    'ch.try_push(1.5)'
			typ:     'f64'
			message: 'cannot use `float literal` as `&f64`'
		},
		ChannelTryCase{
			body:    'value := 42\nch.try_push(value)'
			typ:     '&int'
			message: 'cannot use `int`'
		},
	])!
	// Specialization diagnostics carry no source location. Keep repeated messages
	// in separate builds so each case must emit its own diagnostic.
	mut batches := [][]ChannelTryCase{}
	mut next_batch := map[string]int{}
	for case in [
		ChannelTryCase{
			decl:    'type Value = int | string'
			typ:     'Value'
			body:    'mut value := 0\nch.try_pop(mut value)'
			message: 'cannot use `int`'
		},
		ChannelTryCase{
			body:    'shared shared_item := T{}\nch.try_pop(mut shared_item)'
			message: '`shared_item` is immutable'
		},
		ChannelTryCase{
			body:    'shared locked_item := T{}\nrlock locked_item { ch.try_pop(mut locked_item) }'
			message: '`locked_item` is immutable'
		},
		ChannelTryCase{
			body:    'mut value := i64(0)\nch.try_pop(mut value)'
			message: 'cannot use `i64`'
		},
		ChannelTryCase{
			body:    'value := i64(0)\nch.try_push(value)'
			message: 'cannot use `i64`'
		},
		ChannelTryCase{
			body:    'ch.try_pop()'
			message: 'argument count mismatch'
		},
		ChannelTryCase{
			body:    'mut value := T{}\nch.try_pop(value)'
			message: 'use a `mut` argument'
		},
		ChannelTryCase{
			body:    'mut value := 0\nch.try_pop(mut value)'
			typ:     '&int'
			message: 'cannot use `int`'
		},
		ChannelTryCase{
			body:    'mut value := 0\nmut pointer := &value\nch.try_pop(mut pointer)'
			typ:     '&int'
			message: 'cannot use `&int`'
		},
		ChannelTryCase{
			body:    'immutable_item := T{}\nch.try_pop(mut immutable_item)'
			message: '`immutable_item` is immutable'
		},
		ChannelTryCase{
			body:    'addressed_item := T{}\nch.try_pop(mut &addressed_item)'
			message: '`addressed_item` is immutable'
		},
		ChannelTryCase{
			decl:    'struct Holder[T] { mut: value T }'
			body:    'holder := Holder[T]{}\nch.try_pop(mut holder.value)'
			message: '`holder` is immutable'
		},
		ChannelTryCase{
			body:    'values := [T{}]\nch.try_pop(mut values[0])'
			message: '`values` is immutable'
		},
		ChannelTryCase{
			body:    'ch.try_pop(mut T{})'
			message: 'cannot pass expression as `mut`'
		},
		ChannelTryCase{
			body:    'ch.try_pop(mut &T{})'
			message: 'cannot pass expression as `mut`'
		},
		ChannelTryCase{
			body:    'ch.no_such_method()'
			message: 'unknown function'
		},
	] {
		batch := next_batch[case.message]
		if batch == batches.len {
			batches << []ChannelTryCase{}
		}
		batches[batch] << case
		next_batch[case.message] = batch + 1
	}
	for batch in batches {
		check_channel_try_cases(directory, batch)!
	}
}

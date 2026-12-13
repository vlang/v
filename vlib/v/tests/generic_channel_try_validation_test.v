import os

struct ChannelTryCase {
	body    string
	decl    string
	typ     string = 'int'
	message string
}

fn check_channel_try_cases(directory string, cases []ChannelTryCase, has_locations bool) ! {
	source := os.join_path(directory, 'main.v')
	mut fixture := []string{}
	mut calls := []string{}
	mut error_lines := []int{}
	for i, case in cases {
		name := 'invalid_${i}'
		fixture << [case.decl, 'fn ${name}[T](ch chan T) {']
		fixture << case.body.split_into_lines()
		error_lines << fixture.len
		fixture << '}'
		calls << '\t${name}[${case.typ}](chan ${case.typ}{cap: 1})'
	}
	fixture << 'fn main() {'
	fixture << calls
	fixture << '}'
	os.write_file(source, fixture.join('\n') + '\n')!
	// Channel methods are compiler-provided. Generating C exercises specialization.
	result := os.exec([@VEXE, '-no-builtin', '-o', os.join_path(directory, 'out.c'), source])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines()
	for i, case in cases {
		found := if has_locations {
			location := 'main.v:${error_lines[i]}:'
			diagnostics.any(it.contains(location) && it.contains(': error: ')
				&& it.contains(case.message))
		} else {
			diagnostics.any(it.contains(case.message))
		}
		assert found, '${case.body}: expected ${case.message}\n${result.output}'
	}
}

fn test_generic_channel_try_methods_validate_specialized_arguments() {
	directory := os.join_path(os.vtmp_dir(), 'generic_channel_try_${os.getpid()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	// These diagnostics point at the invalid call before specialization begins.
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
		ChannelTryCase{
			body:    'shared locked_item := T{}\nrlock locked_item { ch.try_pop(mut locked_item) }'
			message: '`locked_item` is immutable'
		},
		ChannelTryCase{
			body:    'ch.try_pop()'
			message: 'expected 1 argument, but got 0'
		},
		ChannelTryCase{
			body:    'immutable_item := T{}\nch.try_pop(mut immutable_item)'
			message: '`immutable_item` is immutable'
		},
	], true)!
	// Specialization diagnostics have no source location. Each message in this batch is distinct.
	check_channel_try_cases(directory, [
		ChannelTryCase{
			decl:    'type Value = int | string'
			typ:     'Value'
			body:    'mut value := 0\nch.try_pop(mut value)'
			message: 'cannot use `int` as argument to `try_pop`; expected `Value`'
		},
		ChannelTryCase{
			body:    'shared shared_item := T{}\nch.try_pop(mut shared_item)'
			message: '`shared_item` is immutable'
		},
		ChannelTryCase{
			body:    'mut value := i64(0)\nch.try_pop(mut value)'
			message: 'cannot use `i64` as argument to `try_pop`'
		},
		ChannelTryCase{
			body:    'value := i64(0)\nch.try_push(value)'
			message: 'cannot use `i64` as argument to `try_push`'
		},
		ChannelTryCase{
			body:    'mut value := T{}\nch.try_pop(value)'
			message: 'use a `mut` argument'
		},
		ChannelTryCase{
			body:    'mut value := 0\nch.try_pop(mut value)'
			typ:     '&int'
			message: 'cannot use `int` as argument to `try_pop`; expected `&int`'
		},
		ChannelTryCase{
			body:    'mut value := i64(0)\nmut pointer := &value\nch.try_pop(mut pointer)'
			typ:     '&int'
			message: 'cannot use `&i64`'
		},
		ChannelTryCase{
			decl:    'interface ChannelPointerInterface { value int }\nstruct ChannelPointerStruct { value int }'
			body:    'mut value := &ChannelPointerStruct{value: 7}\nch.try_pop(mut value)'
			typ:     '&ChannelPointerInterface'
			message: 'cannot use `&ChannelPointerStruct` as argument to `try_pop`; expected `&ChannelPointerInterface`'
		},
		ChannelTryCase{
			body:    'mut addressed_value := 0\nch.try_pop(mut &addressed_value)'
			typ:     '&int'
			message: 'cannot use `&int` as argument to `try_pop`; expected `&int`'
		},
		ChannelTryCase{
			body:    'mut value := 0\nmut pointer := &value\nmut storage := &pointer\nch.try_pop(mut storage)'
			message: 'cannot use `&&int`'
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
			decl:    'struct PointerHolder[T] { mut: value T }'
			body:    'pointer_holder := PointerHolder[T]{}\nch.try_pop(mut pointer_holder.value)'
			typ:     '&int'
			message: '`pointer_holder` is immutable'
		},
		ChannelTryCase{
			body:    'pointer_values := [T{}]\nch.try_pop(mut pointer_values[0])'
			typ:     '&int'
			message: '`pointer_values` is immutable'
		},
		ChannelTryCase{
			body:    'ch.try_pop(mut T{})'
			message: 'cannot pass expression as `mut`'
		},
		ChannelTryCase{
			body:    'ch.no_such_method()'
			message: 'unknown function'
		},
	], false)!
	// Check the address expression separately so its error cannot satisfy the other case.
	check_channel_try_cases(directory, [
		ChannelTryCase{
			body:    'ch.try_pop(mut &T{})'
			message: 'cannot pass expression as `mut`'
		},
	], false)!
	// Pointer values also need an addressable destination slot.
	check_channel_try_cases(directory, [
		ChannelTryCase{
			decl:    'struct TemporaryChannelValue {}\nfn temporary_channel_value() &TemporaryChannelValue { return &TemporaryChannelValue{} }'
			body:    'ch.try_pop(mut temporary_channel_value())'
			typ:     '&TemporaryChannelValue'
			message: 'cannot pass expression as `mut`'
		},
	], false)!
}

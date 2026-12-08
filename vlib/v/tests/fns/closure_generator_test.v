import strings
import os
import v.cmdexec

const max_params = get_max_params()
const max_string_params = get_max_string_params()
const all_param_names = []string{len: max_params, init: '${`a` + index}'}
const all_param_values = []string{len: max_params, init: '${index + 1}'}

fn get_max_params() int {
	return 16
}

fn get_max_string_params() int {
	return 16
}

struct ReturnType {
	name         string
	init         string
	assertion    string
	no_assert_kw bool
}

const return_types = [
	ReturnType{
		name:         ''
		init:         ''
		assertion:    ''
		no_assert_kw: true
	},
	ReturnType{
		name:      'int'
		init:      '-123'
		assertion: ' == -123'
	},
	ReturnType{
		name:      'u64'
		init:      '123'
		assertion: ' == 123'
	},
	ReturnType{
		name:      'voidptr'
		init:      'voidptr(123)'
		assertion: ' == voidptr(123)'
	},
	ReturnType{
		name:      'string'
		init:      "'hello'"
		assertion: " == 'hello'"
	},
	ReturnType{
		name:         '!'
		init:         "error('an error')"
		assertion:    " or { assert err.msg() == 'an error' return }\npanic('got no error')"
		no_assert_kw: true
	},
	ReturnType{
		name:      '?string'
		init:      "'hello'"
		assertion: "? == 'hello'"
	},
	ReturnType{
		name:      'BigStruct'
		init:      'BigStruct{ a3: 56, a27: 1234, a61: 5555 }'
		assertion: ' == BigStruct{ a3: 56, a27: 1234, a61: 5555 }'
	},
]

// test_closures_with_n_args generates a new V file containing closures of `i`
// and parameters of type `typ`, to makes sure that all combinations work correctly
fn test_closures_with_n_args() {
	// The current closure matrix emits about 79 kB.
	mut v_code := strings.new_builder(80_000)
	// Note: the type or value of the captured arg doesn't matter for this test,
	// as the entire closure context is always passed as one pointer anyways

	v_code.write_string('struct BigStruct {')
	for i in 0 .. 64 {
		v_code.write_string('\ta${i} int ')
	}
	v_code.writeln('}

fn assert_stack_values(first int, second int) {
	assert first == 123
	assert second == 234
}')

	numeric_sum_lines := all_param_names.map('\t\tsum += u64(${it})\n')
	numeric_sum_blocks := []string{len: max_params, init: numeric_sum_lines[..index].join('')}
	numeric_expected := []string{len: max_params, init: '127 + ${index * (index + 1) / 2}'}
	for typ in ['u8', 'u16', 'int', 'i64', 'voidptr'] {
		typed_params := all_param_names.map('${it} ${typ}')
		typed_values := all_param_values.map('${typ}(${it})')
		for i in 0 .. max_params {
			params := typed_params[..i]
			values := typed_values[..i]

			init_val := 'u64(127)'
			return_type := 'u64'

			// Note: the captured arg doesn't matter for this test, as closures always receive
			// a pointer to the entire closure context as their last argument anyways
			v_code.writeln("
fn test_big_closure_${typ}_${i}() {
	mut local := 123
	mut local_2 := 234
	mut z := ${init_val}
	c := fn [z] (${params.join(', ')}) ${return_type} {
		mut sum := z")
			v_code.write_string(numeric_sum_blocks[i])
			v_code.writeln("
		return sum
	}
	assert c(${values.join(', ')}) == ${numeric_expected[i]}
	assert_stack_values(local, local_2)
}")
		}
	}

	// handle string type separately
	string_params := all_param_names.map('${it} string')
	string_values := all_param_values.map("'${it}'")
	string_sum_lines := all_param_names.map('\t\tsum += ${it}\n')
	for i in 0 .. max_string_params {
		params := string_params[..i]
		values := string_values[..i]

		s := all_param_values[..i].join('')
		expected_val := "'127' + '${s}'"

		init_val := "'127'"
		return_type := 'string'

		// Note: the captured arg doesn't matter for this test, as closures always receive
		// a pointer to the entire closure context as their last argument anyways
		v_code.writeln("
fn test_big_closure_string_${i}() {
	mut local := 123
	mut local_2 := 234
	mut z := ${init_val}
	c := fn [z] (${params.join(', ')}) ${return_type} {
		mut sum := z")
		v_code.write_string(string_sum_lines[..i].join(''))
		v_code.writeln("
		return sum
	}
	assert c(${values.join(', ')}) == ${expected_val}
	assert_stack_values(local, local_2)
}")
	}

	int_params := all_param_names.map('${it} int')
	int_param_lists := []string{len: max_params, init: int_params[..index].join(', ')}
	int_arg_lists := []string{len: max_params, init: all_param_values[..index].join(', ')}
	for return_type in return_types {
		typ := return_type.name
		styp := typ.replace_each(['?', 'option_', '!', 'result_']).to_lower_ascii()
		init := return_type.init
		assertion := return_type.assertion

		for i in 0 .. max_params {
			args := int_arg_lists[i]
			assert_line := if !return_type.no_assert_kw {
				'assert c(${args}) ${assertion}'
			} else {
				'c(${args}) ${assertion}'
			}
			// Note: the captured arg doesn't matter for this test, as closures always receive
			// a pointer to the entire closure context as their last argument anyways
			v_code.writeln("
fn test_closure_return_${styp}_${i}() ! {
	mut local := 123
	mut local_2 := 234
	mut z := 1234
	c := fn [z] (${int_param_lists[i]}) ${typ} {
		return ${init}
	}
	${assert_line}
	assert_stack_values(local, local_2)
}")
		}
	}

	code := v_code.str()
	println('Compiling V code (${code.count('\n')} lines) ...')
	work_dir := os.join_path(os.vtmp_dir(), 'closure_generator_tests_${os.getpid()}')
	os.mkdir_all(work_dir)!
	defer { os.rmdir_all(work_dir) or {} }
	full_path_to_target := os.join_path(work_dir, 'closure_return_test.v')
	os.write_file(full_path_to_target, code)!
	vexe := os.getenv('VEXE')
	mut args := ['-showcc']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan := job == 'sanitize-address-clang-without-gc'
		asan_glibc := $if glibc ? { asan } $else { false }
		if job == 'sanitize-memory-clang' || asan {
			args << ['-gc', 'none']
		}
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Reuse the Ubuntu shard's libc selection.
			args << '-glibc'
		}
	}
	args << full_path_to_target
	// The generated cases have their own function names.
	res := cmdexec.run_in_merged_with_env(vexe, args, work_dir, {
		'VTEST_ONLY_FN': ''
	})
	cmd := [vexe, ...args].map(os.quoted_path(it)).join(' ')
	assert res.exit_code == 0, '${cmd}\n${res.output}'
}

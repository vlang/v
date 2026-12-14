import os

fn test_comptime_type_conditions_preserve_local_and_parameter_types() {
	directory := os.join_path(os.vtmp_dir(), 'comptime_local_type_${os.getpid()}')
	os.mkdir_all(os.join_path(directory, 'nums')) or { panic(err) }
	defer { os.rmdir_all(directory) or {} }
	os.write_file(os.join_path(directory, 'nums', 'nums.v'), 'module nums\npub struct Number {\npub:\n width f64\n}\n') or {
		panic(err)
	}
	main_path := os.join_path(directory, 'main.v')
	module_path := [directory, '@vlib', '@vmodules'].join(os.path_delimiter)
	// Every case is a function of one program, so a `$compile_error` in any of them fails it.
	mut declarations := []string{}
	mut calls := []string{}
	for value_type, value in {
		'string': "'name'"
		'bool':   'true'
		'int':    '12'
		'f64':    '1.5'
	} {
		other_type := if value_type == 'string' { 'bool' } else { 'string' }
		group_check := if value_type in ['int', 'f64'] {
			group := if value_type == 'int' { r'$int' } else { r'$float' }
			'\n$if local !is ${group} { $compile_error("lost numeric type group") }\n'
		} else {
			''
		}
		body := 'local := app.value\n$if local !is ${value_type} { $compile_error("lost local type") }\n$if local is ${other_type} { $compile_error("wrong local type") }\n$if local is ${value_type} {} $else { $compile_error("missing local type") }\n$if local !is ${other_type} {} $else { $compile_error("unexpected local type") }\n' + group_check
		for closure in [false, true] {
			statements := if closure {
				'read := fn [app] () ${value_type} {\n${body}return local\n}\nassert read() == app.value\n'
			} else {
				body + 'assert local == app.value\n'
			}
			app := 'App${calls.len}'
			declarations << 'struct ${app} { value ${value_type} }\nfn case_${calls.len}() {\napp := &${app}{value: ${value}}\n${statements}}'
			calls << 'case_${calls.len}()'
		}
	}
	declarations << 'interface Named { name() string }
struct Value {}
fn (value Value) name() string { return "value" }
fn inspect(mut value Named) string {
    $if value is $pointer { $compile_error("mutable interface became pointer") }
    $if value !is Named { $compile_error("mutable interface lost its type") }
    return value.name()
}
fn inspect_pointer(mut value &Value) string {
    $if value !is $pointer { $compile_error("explicit pointer lost its type") }
    return value.name()
}
fn inspect_array(mut values []int) int {
    $if values !is $array { $compile_error("mutable array lost its type") }
    $if values is $pointer { $compile_error("mutable array became pointer") }
    return values[0]
}
fn check_mut_parameters() {
    mut value := Named(Value{})
    assert inspect(mut value) == "value"
    mut pointer := &Value{}
    assert inspect_pointer(mut pointer) == "value"
    mut values := [17]
    assert inspect_array(mut values) == 17
}
'
	calls << 'check_mut_parameters()'
	declarations << 'struct IifeApp {
mut:
	count int
}
fn check_parenthesized_call() {
	mut app := &IifeApp{count: 12}
	value := ((fn [mut app] (offset int) f64 {
		app.count += offset
		return nums.Number{width: app.count}.width
	}))(3)
	assert value == 15.0
	assert app.count == 15
}
'
	calls << 'check_parenthesized_call()'
	os.write_file(main_path, 'module main\nimport nums\n${declarations.join('\n')}\nfn main() {\n${calls.join('\n')}\n}\n') or {
		panic(err)
	}
	mut compiler := [@VEXE]
	mut run_flags := ['-b', 'c', '-path', module_path]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		msan := job == 'sanitize-memory-clang'
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if msan || asan_glibc {
			// Match host inference's define order so the builds share the module cache.
			compiler << '-glibc'
		}
		if msan {
			// Use the cacheable default C backend and find nums beside main.v.
			run_flags = ['-gc', 'none']
		} else if job == 'sanitize-address-clang-without-gc' {
			run_flags << ['-gc', 'none']
		}
	}
	checked := os.exec([...compiler, '-b', 'c', '-no-builtin', '-check', '-path', module_path,
		main_path])
	assert checked.exit_code == 0, checked.output
	result := os.exec([...compiler, ...run_flags, 'run', main_path])
	assert result.exit_code == 0, result.output
}

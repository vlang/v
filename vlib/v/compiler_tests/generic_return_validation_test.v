import os

fn check_generic_return_source(name string, source string, run bool) os.Result {
	return check_generic_return_files(name, {
		'main.v': source
	}, run)
}

fn check_generic_return_files(name string, files map[string]string, run bool) os.Result {
	dir := os.join_path(os.vtmp_dir(), 'generic_return_validation_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	for file, source in files {
		os.write_file(os.join_path(dir, file), source) or { panic(err) }
	}
	path := if files.len == 1 { os.join_path(dir, 'main.v') } else { dir }
	mode := if run { 'run' } else { '-check' }
	return os.exec([@VEXE, '-nocolor', mode, path])
}

struct GenericReturnDiagnostics {
mut:
	by_file map[string][]string
	valid   ?os.Result
}

const generic_return_diagnostics = &GenericReturnDiagnostics{}

// Check both files on first use. The literal and the local produce the same error.
fn generic_return_errors(file string) []string {
	mut diagnostics := generic_return_diagnostics
	if diagnostics.by_file.len == 0 {
		files := {
			'main.v':        "fn returns_from_void[T]() {
	return T{}
}

fn returns_no_value[T]() T {
	return
}

fn returns_too_many[T]() T {
	return 1, '', T{}
}

fn returns_no_tuple[T]() (T, int) {
	return
}

fn returns_wrong_type[T]() int {
	return ''
}

fn main() {}
"
			'wrong_local.v': "fn wrong_local[T]() int {
	value := 'hello'
	return value
}
"
		}
		result := check_generic_return_files('invalid', files, false)
		assert result.exit_code == 1, result.output
		for line in result.output.split_into_lines() {
			location, message := line.split_once(': error: ') or { continue }
			path := location.all_before_last(':').all_before_last(':')
			name := os.file_name(path)
			assert name in files, result.output
			diagnostics.by_file[name] << message
		}
	}
	return diagnostics.by_file[file]
}

fn test_generic_declarations_check_explicit_returns_without_instantiation() {
	errors := generic_return_errors('main.v')
	assert errors.contains('unexpected argument, current function does not return anything'), errors.str()
	assert errors.contains('expected `T` argument'), errors.str()
	assert errors.contains('expected 1 argument, but got 3'), errors.str()
	assert errors.contains('expected `(T, int)` arguments'), errors.str()
	assert errors.contains('cannot use `string` as type `int` in return argument'), errors.str()
	assert errors.len == 5, errors.str()
}

const valid_return_source = 'fn zero[T]() T {
	return T{}
}

fn pair[T](value T) (T, int) {
	return value, 1
}

fn forward_pair[T](value T) (T, int) {
	return pair(value)
}

fn ignore[T](value T) {
	return
}

fn known[T]() int {
	return 42
}

fn optional[T](value T) ?T {
	return value
}

fn fallible[T](value T) !T {
	return value
}

fn main() {
	assert zero[int]() == 0
	value, count := forward_pair("ok")
	assert value == "ok"
	assert count == 1
	ignore(value)
	assert known[string]() == 42
	assert optional(3)? == 3
	assert fallible(4)! == 4
}
'

const inactive_return_source = r'struct Empty {}

fn inactive[T](value T) int {
	_ = value
	$for field in T.fields {
		return 1, 2
	}
	$if T is int {
		return 3, 4
	}
	return 0
}

fn main() {
	assert inactive(Empty{}) == 0
}
'

// Check both successful cases together, keeping the runtime fixture unchanged.
fn check_valid_generic_returns(file string) os.Result {
	mut diagnostics := generic_return_diagnostics
	result := diagnostics.valid or {
		checked := check_generic_return_files('valid_check', {
			'main.v':     valid_return_source.replace_once('fn main() {', 'fn main() {\n\tcheck_inactive()')
			'inactive.v': inactive_return_source.replace_once('fn main()', 'fn check_inactive()')
		}, false)
		diagnostics.valid = checked
		checked
	}
	if result.exit_code != 0 {
		// Retry separately if only the other file had errors. Both can have notices.
		other := if file == 'main.v' { 'inactive.v' } else { 'main.v' }
		errors := result.output.split_into_lines().filter(it.contains(': error: '))
		if errors.len > 0 && errors.all(it.contains('${other}:')) {
			source := if file == 'main.v' { valid_return_source } else { inactive_return_source }
			return check_generic_return_source('isolated', source, false)
		}
	}
	return result
}

fn test_valid_generic_returns_remain_valid() {
	run := spawn check_generic_return_source('valid_run', valid_return_source, true)
	checked := check_valid_generic_returns('main.v')
	ran := run.wait()
	assert checked.exit_code == 0, checked.output
	assert ran.exit_code == 0, ran.output
}

fn test_unused_generic_return_of_a_known_local() {
	errors := generic_return_errors('wrong_local.v')
	assert errors.contains('cannot use `string` as type `int` in return argument'), errors.str()
	assert errors.len == 1, errors.str()
}

fn test_inactive_generic_returns_are_not_diagnosed() {
	result := check_valid_generic_returns('inactive.v')
	assert result.exit_code == 0, result.output
}

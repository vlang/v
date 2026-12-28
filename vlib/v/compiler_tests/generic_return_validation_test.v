import os

fn check_generic_return_source(name string, source string, run bool) os.Result {
	dir := os.join_path(os.vtmp_dir(), 'generic_return_validation_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source) or { panic(err) }
	mode := if run { 'run' } else { '-check' }
	return os.exec([@VEXE, '-nocolor', mode, path])
}

fn test_generic_declarations_check_explicit_returns_without_instantiation() {
	source := "fn returns_from_void[T]() {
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
	result := check_generic_return_source('invalid', source, false)
	assert result.exit_code == 1, result.output
	assert result.output.contains('unexpected argument, current function does not return anything'), result.output
	assert result.output.contains('expected `T` argument'), result.output
	assert result.output.contains('expected 1 argument, but got 3'), result.output
	assert result.output.contains('expected `(T, int)` arguments'), result.output
	assert result.output.contains('cannot use `string` as type `int` in return argument'), result.output
	assert result.output.split_into_lines().filter(it.contains(': error: ')).len == 5, result.output
}

fn test_valid_generic_returns_remain_valid() {
	source := 'fn zero[T]() T {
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
	check := spawn check_generic_return_source('valid_check', source, false)
	ran := check_generic_return_source('valid_run', source, true)
	checked := check.wait()
	assert checked.exit_code == 0, checked.output
	assert ran.exit_code == 0, ran.output
}

fn test_unused_generic_return_of_a_known_local() {
	source := "fn wrong_local[T]() int {
	value := 'hello'
	return value
}

fn main() {}
"
	result := check_generic_return_source('wrong_local', source, false)
	assert result.exit_code == 1, result.output
	assert result.output.contains('cannot use `string` as type `int` in return argument'), result.output
}

fn test_inactive_generic_returns_are_not_diagnosed() {
	source := r'struct Empty {}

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
	result := check_generic_return_source('inactive', source, false)
	assert result.exit_code == 0, result.output
}

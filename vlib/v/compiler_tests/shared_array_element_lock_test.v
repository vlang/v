import os

const shared_element_lock_decls = 'struct Foo {
mut:
	x int
}

fn (f Foo) get() int {
	return f.x
}

fn (mut f Foo) bump() int {
	f.x++
	return f.x
}
'

fn check_shared_element_lock(name string, source string) os.Result {
	file := os.join_path(os.vtmp_dir(), 'shared_element_lock_${name}_${os.getpid()}.v')
	os.write_file(file, shared_element_lock_decls + source) or { panic(err) }
	defer {
		os.rm(file) or {}
	}
	return os.exec([@VEXE, '-check', file])
}

// An element of a `[]shared T` local or parameter is a `shared T` value. Its binding is
// tracked per scope, because the ident's canonical type has no `shared` element marker.
fn test_shared_array_elements_of_locals_and_parameters_can_be_locked() {
	result := check_shared_element_lock('accepted', '
fn query(items []shared Foo) int {
	rlock items[0] {
		return items[0].get()
	}
	return 0
}

fn main() {
	mut items := []shared Foo{}
	items << Foo{}
	rlock items[0] {
		println(items[0].get())
	}
	lock items[0] {
		println(items[0].bump())
	}
	println(query(items))
}
')
	assert result.exit_code == 0, result.output
}

const ordinary_lock_source = '
fn ordinary() {
	mut values := [Foo{}]
	lock values[0] {
		println(values[0].get())
	}
}
'

const receiver_lock_source = '
fn receivers() {
	mut items := []shared Foo{}
	items << Foo{}
	mut other := []shared Foo{}
	other << Foo{}
	println(items[0].get())
	println(items[0].bump())
	rlock items[0] {
		println(items[0].bump())
		println(other[0].get())
	}
	lock items[0] {
		println(items[0].bump())
		println(items[0].get())
	}
}
'

struct SharedElementLockCheck {
mut:
	result ?os.Result
}

const invalid_locks = &SharedElementLockCheck{}

// Share the check unless a diagnostic limit could hide errors in the second file.
fn check_invalid_locks(name string, source string) !os.Result {
	flags := os.getenv('VFLAGS')
	if flags.contains('-message-limit') || flags.contains('-Wfatal-errors') {
		return check_shared_element_lock(name, source + '\nfn main() { ${name}() }\n')
	}
	mut check := invalid_locks
	if result := check.result {
		return result
	}
	dir := os.join_path(os.vtmp_dir(), 'shared_element_locks_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'ordinary.v'), ordinary_lock_source)!
	os.write_file(os.join_path(dir, 'receivers.v'), receiver_lock_source)!
	os.write_file(os.join_path(dir, 'main.v'), shared_element_lock_decls + '
fn main() {
	ordinary()
	receivers()
}
')!
	result := os.exec([@VEXE, '-check', dir])
	check.result = result
	return result
}

fn test_elements_of_ordinary_arrays_cannot_be_locked() {
	result := check_invalid_locks('ordinary', ordinary_lock_source)!
	assert result.exit_code != 0, result.output
	assert result.output.contains('`values[0]` must be declared as `shared` struct element to be locked'), result.output
}

// As in V1, a method call on an element of a `[]shared T` array needs that element's lock:
// `rlock` or `lock` for a value receiver, `lock` for a `mut` receiver.
fn test_method_calls_on_shared_array_elements_need_their_lock() {
	result := check_invalid_locks('receivers', receiver_lock_source)!
	assert result.exit_code != 0, result.output
	errors := result.output.split_into_lines().filter(it.contains(' error: ') && !it.contains('ordinary.v:')).map(it.all_after(' error: '))
	assert errors == [
		'you have to create a handle and `rlock` it to use a `shared` element as non-mut receiver',
		'you have to create a handle and `lock` it to modify `shared` array element',
		'items[0] has an `rlock` but needs a `lock`',
		'`other[0]` is `shared` and must be `rlock`ed or `lock`ed to be used as non-mut receiver',
	], result.output
}

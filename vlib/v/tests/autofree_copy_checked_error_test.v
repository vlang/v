import os

// `if err is MyError { return err }` can return a copy of `err`.
const autofree_copy_checked_error_source = "struct LimitError {
	Error
	name string
}

fn (e &LimitError) msg() string {
	return 'limit ' + e.name
}

struct CodeError {
	Error
	number int
}

fn (e &CodeError) msg() string {
	return 'code ' + e.number.str()
}

struct Failure {
	err IError
}

fn check(err IError) IError {
	if err is LimitError {
		return err
	}
	if err is CodeError {
		return err
	}
	return error('other: ' + err.msg())
}

fn store(err IError) Failure {
	if err is LimitError {
		return Failure{err}
	}
	return Failure{error('stored: ' + err.msg())}
}

fn read(kind int, name string) !string {
	match kind {
		0 { return LimitError{ name: name + 'e' } }
		1 { return CodeError{ number: name.len } }
		2 { return error(name) }
		else { return name + 'value' }
	}
}

fn message(kind int, name string) string {
	return read(kind, name) or {
		checked := check(err)
		failure := store(checked)
		return checked.msg() + ', ' + failure.err.msg()
	}
}

fn main() {
	name := 'n'.repeat(arguments().len)
	for _ in 0 .. 2 {
		assert message(0, name) == 'limit ne, limit ne'
		assert message(1, name) == 'code 1, stored: code 1'
		assert message(2, name) == 'other: n, stored: other: n'
		assert message(3, name) == 'nvalue'
	}
	first := IError(LimitError{ name: name + 'f' })
	second := check(first)
	assert first.msg() == second.msg()
	println('ok')
}
"

fn test_autofree_copy_checked_error() {
	root := os.join_path(os.vtmp_dir(), 'autofree_copy_checked_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_copy_checked_error_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}

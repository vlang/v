import os

// Under -autofree, an or block that only reads `err` frees it. One that keeps it doesn't.
const or_block_err_source = 'struct DetailError {
	Error
	detail string
}

fn next(i int) !int {
	if i >= 3 {
		return error("stop")
	}
	return i
}

fn on_empty(i int) {
	next(i) or {}
}

fn on_break() int {
	mut n := 0
	for i in 0 .. 10 {
		x := next(i) or { break }
		n += x
	}
	return n
}

fn on_value(i int) int {
	return next(i) or { 7 }
}

fn on_is(i int) int {
	return next(i) or {
		if err is DetailError {
			1
		} else {
			2
		}
	}
}

fn on_print(i int) int {
	return next(i) or {
		println(err.msg())
		eprintln("failed: \${err}")
		err.code()
	}
}

fn on_wrap(i int) !int {
	return next(i) or { return error("wrapped: \${err}") }
}

fn on_return(i int) !int {
	return next(i) or { return err }
}

fn on_store(i int, mut errs []IError) int {
	return next(i) or {
		errs << err
		0
	}
}

fn on_field(i int) string {
	next(i) or {
		if err is DetailError {
			return err.detail
		}
	}
	return ""
}

fn on_alone(i int) string {
	x := next(i) or { return "\${err}" }
	return x.str()
}

fn main() {
	on_empty(5)
	mut errs := []IError{}
	println(on_break() + on_value(5) + on_is(5) + on_print(5) + on_store(5, mut errs))
	println(on_wrap(5) or { 0 })
	println(on_return(5) or { 0 })
	println(on_field(5) + on_alone(5))
}
'

fn fn_body(code string, name string) string {
	lines := code.split_into_lines()
	for i, line in lines {
		if line.contains(' main__${name}(') && line.ends_with(') {') {
			mut body := []string{}
			for j in i + 1 .. lines.len {
				if lines[j] == '}' {
					break
				}
				body << lines[j]
			}
			return body.join('\n')
		}
	}
	return ''
}

fn test_or_block_frees_an_error_it_only_reads() {
	dir := os.join_path(os.vtmp_dir(), 'autofree_or_block_err_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, or_block_err_source)!
	out := os.join_path(dir, 'main.c')
	res := os.exec([@VEXE, '-autofree', '-gc', 'none', '-o', out, source])
	assert res.exit_code == 0, res.output
	code := os.read_file(out)!
	for name in ['on_empty', 'on_break', 'on_value', 'on_is', 'on_print', 'on_wrap', 'on_store'] {
		assert fn_body(code, name).contains('_object_is_boxed = false'), name
	}
	// The array has its own copy of the error.
	assert fn_body(code, 'on_store').contains('_clone_ierror')
	for name in ['on_return', 'on_field', 'on_alone'] {
		body := fn_body(code, name)
		assert body.contains('IError err'), name
		assert !body.contains('_object_is_boxed = false'), name
	}
}

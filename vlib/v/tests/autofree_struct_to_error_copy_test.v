import os

// `x.err = value` copies the local struct `value` and makes an `IError` of the copy.
const autofree_struct_to_error_copy_source = "import os

struct TextError {
	Error
	text string
}

fn (e TextError) msg() string {
	return e.text
}

struct PlainError {
	Error
	n int
}

fn (e PlainError) msg() string {
	return 'plain'
}

struct Holder {
mut:
	err    IError = none
	list   []IError
	by_key map[int]IError
}

fn new_error(n int) TextError {
	return TextError{
		text: 'a'.repeat(n)
	}
}

fn set(mut h Holder, value TextError) {
	h.err = value
}

fn set_mut(mut h Holder, mut value TextError) {
	h.err = value
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
}

fn check(n int) {
	text := 'a'.repeat(n)
	mut h := Holder{}
	mut value := new_error(n)
	h.err = value
	reuse(n)
	assert h.err.msg() == text
	set(mut h, value)
	reuse(n)
	assert h.err.msg() == text
	set_mut(mut h, mut value)
	reuse(n)
	assert h.err.msg() == text

	h.list << value
	h.list << value
	h.list[1] = value
	h.by_key[n] = value
	other := Holder{
		err: value
	}
	mut local := IError(new_error(1))
	local = value
	reuse(n)
	assert h.list[0].msg() == text
	assert h.list[1].msg() == text
	assert (h.by_key[n] or { new_error(1) }).msg() == text
	assert other.err.msg() == text
	assert local.msg() == text
	assert value.text == text

	plain := PlainError{
		n: n
	}
	h.err = plain
	assert h.err.msg() == 'plain'
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_struct_to_error_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_to_error_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_to_error_copy_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}

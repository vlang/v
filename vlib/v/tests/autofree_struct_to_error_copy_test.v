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

// An error struct that is copied into its own type keeps its type, so its own `clone()` can
// copy the receiver without calling itself.
const autofree_error_struct_own_clone_source = "struct ReturnError {
	Error
	text string
}

fn (e ReturnError) msg() string {
	return e.text
}

fn (e ReturnError) clone() ReturnError {
	return e
}

struct UpdateError {
	Error
	text string
	n    int
}

fn (e UpdateError) msg() string {
	return e.text
}

fn (e UpdateError) clone() UpdateError {
	return UpdateError{
		...e
		n: e.n + 1
	}
}

struct Log {
mut:
	last IError = none
	all  []IError
	same []StoreError
}

struct StoreError {
	Error
	text string
	log  &Log = unsafe { nil }
}

fn (e StoreError) msg() string {
	return e.text
}

fn (e &StoreError) clone() StoreError {
	mut log := unsafe { e.log }
	log.last = *e
	log.all << *e
	log.same << *e
	return *e
}

fn main() {
	for n in 5 .. 8 {
		text := 'a'.repeat(n)
		returned := ReturnError{
			text: 'a'.repeat(n)
		}
		assert returned.clone().text == text
		assert returned.text == text
		updated := UpdateError{
			text: 'a'.repeat(n)
		}
		bumped := updated.clone()
		assert bumped.text == text
		assert bumped.n == 1
		assert updated.text == text
		log := &Log{}
		stored := StoreError{
			text: 'a'.repeat(n)
			log:  log
		}
		assert stored.clone().text == text
		assert log.last.msg() == text
		assert log.all.map(it.msg()) == [text]
		assert log.same.map(it.text) == [text]
		assert stored.text == text
	}
	println('ok')
}
"

// `list << param.field` copies the struct that the parameter still owns.
const autofree_struct_to_error_append_source = "import os

struct TextError {
	Error
	text string
}

fn (e TextError) msg() string {
	return e.text
}

type AliasError = TextError

struct Source {
	err   TextError
	alias AliasError
	errs  []TextError
}

struct Holder {
mut:
	list []IError
}

fn add(mut h Holder, s Source) {
	h.list << s.err
	h.list << s.alias
}

fn add_mut(mut h Holder, mut s Source) {
	h.list << s.err
}

fn (s Source) add_to(mut h Holder) {
	h.list << s.errs[0]
}

fn new_error(n int) TextError {
	return TextError{
		text: 'a'.repeat(n)
	}
}

fn fill(mut h Holder, n int) {
	mut s := Source{
		err:   new_error(n)
		alias: AliasError(new_error(n))
		errs:  [new_error(n)]
	}
	add(mut h, s)
	add_mut(mut h, mut s)
	s.add_to(mut h)
	assert s.err.text.len == n
	assert s.alias.text.len == n
	assert s.errs[0].text.len == n
}

fn main() {
	n := os.args.len + 3
	text := 'a'.repeat(n)
	for _ in 0 .. 3 {
		mut h := Holder{}
		fill(mut h, n)
		// This reuses storage that was freed by mistake.
		other := ['w'.repeat(n), 'x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
		assert other.len == 4
		assert h.list.map(it.msg()) == [text, text, text, text]
	}
	println('ok')
}
"

fn check_autofree_program(name string, code string) {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, code) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}

fn test_autofree_struct_to_error_copy() {
	check_autofree_program('autofree_struct_to_error_copy', autofree_struct_to_error_copy_source)
}

fn test_autofree_error_struct_own_clone() {
	check_autofree_program('autofree_error_struct_own_clone', autofree_error_struct_own_clone_source)
}

fn test_autofree_struct_to_error_append() {
	check_autofree_program('autofree_struct_to_error_append', autofree_struct_to_error_append_source)
}

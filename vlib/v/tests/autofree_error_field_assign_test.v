import os

const autofree_error_field_types = "import os

struct TextError {
	Error
	text string
}

fn (e TextError) msg() string {
	return e.text
}

struct Record {
	err ?IError
	n   int
}

struct Holder {
mut:
	err    ?IError
	last   IError = none
	record Record
	list   []IError
}

fn fail(n int) !int {
	return TextError{
		text: 'fail'.repeat(n)
	}
}

fn new_error(n int) IError {
	return TextError{
		text: 'made'.repeat(n)
	}
}
"

// Each assignment frees the error that it replaces.
const autofree_error_field_assign_source = autofree_error_field_types + "
fn (mut h Holder) keep(n int) {
	fail(n) or { h.err = err }
}

fn (mut h Holder) keep_last(n int) {
	fail(n) or { h.last = err }
}

fn (mut h Holder) keep_record(n int) {
	fail(n) or { h.record = Record{ err: err, n: n } }
}

fn (mut h Holder) take() int {
	if err := h.err {
		h.err = none
		text := err.msg()
		return text.len
	}
	return 0
}

fn check(n int) {
	mut h := Holder{}
	for i in 0 .. 4 {
		h.keep(n + i)
		h.keep_last(n + i)
		h.keep_record(n + i)
		h.list = [new_error(n), new_error(i)]
	}
	expected := 'fail'.repeat(n + 3)
	assert h.take() == expected.len
	assert h.err == none
	h.err = new_error(n)
	h.record = Record{}
	last := h.last.msg()
	assert last == expected
	h.last = none
	h.err = none
}

fn main() {
	n := os.args.len + 3
	eprintln('BEGIN')
	for _ in 0 .. 3 {
		check(n)
	}
	eprintln('END')
	println('ok')
}
"

// Something else uses the replaced error, or a copy of it.
const autofree_error_field_shared_source = autofree_error_field_types + "
fn (mut h Holder) reset() {
	h.err = none
}

fn (mut h Holder) keep_both(mut other Holder, n int) {
	fail(n) or {
		h.err = err
		other.err = err
	}
}

fn (mut h Holder) keep_and_return(n int) !int {
	fail(n) or {
		h.err = err
		return err
	}
	return n
}

fn (h &Holder) get() ?IError {
	return h.err
}

fn (h &Holder) check() !int {
	if err := h.err {
		return err
	}
	return 0
}

fn (mut h Holder) take() !int {
	if err := h.err {
		h.err = none
		return err
	}
	return 0
}

fn set(mut h Holder, err IError) {
	h.err = err
}

// These reuse storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(4 * n), 'y'.repeat(4 * n), 'z'.repeat(4 * n)]
	assert other.len == 3
}

fn check(n int) {
	text := 'made'.repeat(n)
	mut h := Holder{}
	mut other := Holder{}

	h.keep_both(mut other, n)
	h.err = none
	reuse(n)
	assert (other.err or { new_error(1) }).msg() == 'fail'.repeat(n)

	h.keep_and_return(n) or {
		h.err = none
		reuse(n)
		assert err.msg() == 'fail'.repeat(n)
	}

	h.err = new_error(n)
	if err := h.err {
		h.err = none
		reuse(n)
		assert err.msg() == text
	}
	h.err = new_error(n)
	if err := h.err {
		h.reset()
		reuse(n)
		assert err.msg() == text
	}
	h.err = new_error(n)
	if err := h.err {
		other.err = err
		h.list << err
	}
	h.err = none
	reuse(n)
	assert (other.err or { new_error(1) }).msg() == text
	assert h.list[0].msg() == text

	h.err = new_error(n)
	got := h.get()
	h.err = none
	reuse(n)
	assert (got or { new_error(1) }).msg() == text

	h.err = new_error(n)
	h.check() or {
		h.err = none
		reuse(n)
		assert err.msg() == text
	}

	h.err = new_error(n)
	h.take() or {
		reuse(n)
		assert err.msg() == text
	}
	assert h.err == none

	local := new_error(n)
	set(mut h, local)
	h.err = none
	reuse(n)
	assert local.msg() == text

	h.last = new_error(n)
	last := h.last
	h.last = h.last
	other.last = h.last
	h.last = none
	reuse(n)
	assert last.msg() == text
	assert other.last.msg() == text

	h.record = Record{ err: new_error(n) }
	record := h.record
	h.record = Record{ ...h.record, n: n }
	reuse(n)
	assert (h.record.err or { new_error(1) }).msg() == text
	h.record = Record{}
	reuse(n)
	assert (record.err or { new_error(1) }).msg() == text

	h.list = [new_error(n), new_error(1)]
	first := h.list[0]
	h.list = []
	reuse(n)
	assert first.msg() == text
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

// A loop, `unsafe`, a cast and a mutable guard use the field without a copy, so the previous
// error must not be freed.
const autofree_error_field_borrowed_source = autofree_error_field_types + "
struct Other {
mut:
	seen   IError = none
	made   IError = none
	errors []IError
	found  ?IError
}

fn reuse(n int) {
	other := ['x'.repeat(4 * n), 'y'.repeat(4 * n), 'z'.repeat(4 * n)]
	assert other.len == 3
}

fn check(n int) {
	text := 'made'.repeat(n)
	mut o := Other{}
	o.seen = new_error(n)
	seen := unsafe { o.seen }
	o.seen = none
	reuse(n)
	assert seen.msg() == text

	value := TextError{
		text: 'made'.repeat(n)
	}
	o.made = IError(value)
	o.made = none
	reuse(n)
	assert value.text == text

	o.errors = [new_error(n), new_error(1)]
	for err in o.errors {
		o.errors = []
		reuse(n)
		assert err.msg() == text
		break
	}

	o.found = new_error(n)
	if mut err := o.found {
		o.found = none
		reuse(n)
		assert err.msg() == text
	}
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_error_field_assign() {
	root := os.join_path(os.vtmp_dir(), 'autofree_error_field_assign_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_error_field_assign_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}

fn test_autofree_error_field_shared() {
	root := os.join_path(os.vtmp_dir(), 'autofree_error_field_shared_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	for text in [autofree_error_field_shared_source, autofree_error_field_borrowed_source] {
		os.write_file(source, text) or { panic(err) }
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, out.output
		assert out.output.contains('ok'), out.output
	}
}

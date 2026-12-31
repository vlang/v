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

// Each case reads or stores an error without a copy, so the previous error must not be freed. The
// decision is made by type, so each case has its own struct. `$for` stops it for the whole module.
const autofree_error_field_not_copied_source = autofree_error_field_types + "
struct AsCast { mut: last IError = none }
struct Matched { mut: last IError = none }
struct Sent { mut: last IError = none }
struct Global { mut: last IError = none }
struct Arg { mut: last IError = none }
struct ElemArg { mut: list []IError }
struct GenericRead { mut: last IError = none }
struct Cell[T] { mut: last T }
struct Tagged[T] {
mut:
	last IError = none
	tag   T
}
struct Variadic { mut: last IError = none }
struct Branches {
mut:
	last   IError = none
	option ?IError
}
struct Manual { mut: last ?IError }
struct Pointed { mut: last IError = none }
struct Base { mut: last IError = none }
struct Outer {
	Base
}
interface HasValue { last IError }
struct Boxed { mut: last IError = none }
struct Element { mut: list []IError }

__global global_holder = Global{}

fn (mut m Matched) reset() {
	m.last = none
}

fn (mut a Arg) fail(e IError, n int) string {
	a.last = none
	reuse(n)
	return e.msg().clone()
}

fn use(mut h ElemArg, e IError, n int) string {
	h.list = []
	reuse(n)
	return e.msg().clone()
}

fn read_generic[T](mut h GenericRead, _ T, n int) string {
	x := h.last
	h.last = none
	reuse(n)
	return x.msg().clone()
}

fn (mut c Cell[T]) set(value T) {
	c.last = value
}

fn (mut t Tagged[T]) set(e IError) {
	t.last = e
}

fn (mut v Variadic) set(errors ...IError) {
	v.last = errors[0]
}

fn pick(mut b Branches, x IError, y IError, first bool) {
	b.last = if first { x } else { y }
	b.option = match first {
		true { x }
		else { y }
	}
}

@[manualfree]
fn keep_manual(mut m Manual, e IError) {
	m.last = e
}

fn deref(e &IError) IError {
	return *e
}

fn (b &Base) get() IError {
	return b.last
}

fn get_boxed(h HasValue) IError {
	return h.last
}

fn (mut e Element) set(err IError) {
	e.list[0] = err
}

// reuse reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(4 * n), 'y'.repeat(4 * n), 'z'.repeat(4 * n)]
	assert other.len == 3
}

fn expect(name string, got string, n int) {
	if got != 'made'.repeat(n) {
		println('changed: ' + name)
	}
}

fn check_reads(n int) {
	mut as_cast := AsCast{ last: new_error(n) }
	x := as_cast.last as TextError
	as_cast.last = none
	reuse(n)
	expect('as', x.text, n)

	mut matched := Matched{ last: new_error(n) }
	match matched.last {
		TextError {
			y := matched.last
			matched.reset()
			reuse(n)
			expect('match', y.text, n)
		}
		else {}
	}

	mut sent := Sent{ last: new_error(n) }
	ch := chan IError{cap: 1}
	ch <- sent.last
	sent.last = none
	reuse(n)
	received := <-ch
	expect('channel', received.msg(), n)

	global_holder.last = new_error(n)
	from_global := global_holder.last
	global_holder.last = none
	reuse(n)
	expect('global', from_global.msg(), n)

	mut arg := Arg{ last: new_error(n) }
	expect('argument', arg.fail(arg.last, n), n)

	mut elem_arg := ElemArg{ list: [new_error(n)] }
	expect('element argument', use(mut elem_arg, elem_arg.list[0], n), n)

	mut generic_read := GenericRead{ last: new_error(n) }
	expect('generic read', read_generic(mut generic_read, 1, n), n)

	mut pointed := Pointed{ last: new_error(n) }
	by_pointer := unsafe { deref(&pointed.last) }
	pointed.last = none
	reuse(n)
	expect('pointer', by_pointer.msg(), n)

	mut outer := Outer{ Base: Base{ last: new_error(n) } }
	from_base := outer.get()
	outer.last = none
	reuse(n)
	expect('embedded', from_base.msg(), n)

	mut boxed := &Boxed{ last: new_error(n) }
	from_interface := get_boxed(boxed)
	boxed.last = none
	reuse(n)
	expect('interface', from_interface.msg(), n)
}

fn check_stores(n int) {
	e := new_error(n)
	mut cell := Cell[IError]{ last: new_error(1) }
	cell.set(e)
	cell.set(new_error(1))
	reuse(n)
	expect('generic field', e.msg(), n)

	e2 := new_error(n)
	mut tagged := Tagged[int]{}
	tagged.set(e2)
	tagged.set(e2)
	tagged.last = none
	reuse(n)
	expect('generic method', e2.msg(), n)

	e3 := new_error(n)
	mut variadic := Variadic{}
	variadic.set(e3)
	variadic.last = none
	reuse(n)
	expect('variadic', e3.msg(), n)

	a := new_error(n)
	b := new_error(n)
	mut branches := Branches{}
	pick(mut branches, a, b, true)
	pick(mut branches, a, b, false)
	branches.last = none
	branches.option = none
	reuse(n)
	expect('if', a.msg(), n)
	expect('match value', b.msg(), n)

	e4 := new_error(n)
	mut manual := Manual{}
	keep_manual(mut manual, e4)
	manual.last = none
	reuse(n)
	expect('manualfree', e4.msg(), n)

	e5 := new_error(n)
	mut element := Element{ list: [new_error(n)] }
	element.set(e5)
	element.list = []
	reuse(n)
	expect('element', e5.msg(), n)
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check_reads(n)
		check_stores(n)
	}
	println('ok')
}
"

const autofree_error_field_comptime_source = autofree_error_field_types + "
struct Named { mut: last IError = none }

fn read[T](mut h T, n int) string {
	\$for f in T.fields {
		\$if f.name == 'last' {
			x := h.\$(f.name)
			h.last = none
			other := ['x'.repeat(4 * n), 'y'.repeat(4 * n), 'z'.repeat(4 * n)]
			assert other.len == 3
			return x.msg()
		}
	}
	return ''
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		mut h := Named{ last: new_error(n) }
		text := read(mut h, n)
		assert text == 'made'.repeat(n), text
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
	for text in [autofree_error_field_shared_source, autofree_error_field_borrowed_source,
		autofree_error_field_not_copied_source, autofree_error_field_comptime_source] {
		os.write_file(source, text) or { panic(err) }
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'-enable-globals', 'run', source])
		assert out.exit_code == 0, out.output
		assert out.output.contains('ok') && !out.output.contains('changed:'), out.output
	}
}

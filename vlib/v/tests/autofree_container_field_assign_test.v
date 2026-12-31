import os

// Assigning to an array or map field frees the previous elements if their type declares its own
// `free`, as it does for a field of such a type.
const autofree_container_field_assign_source = "import os

struct Res {
mut:
	name string
}

fn (mut r Res) free() {
	unsafe { r.name.free() }
}

struct Holder {
mut:
	items []Res
	by    map[string]Res
}

// A constant without a pointer must not keep the fields of the same type from being freed.
const no_items = Holder{}

fn new_res(n int) Res {
	return Res{'r'.repeat(n)}
}

fn (mut h Holder) set(n int) {
	items := [new_res(n), new_res(n + 1)]
	h.items = items
}

fn (h &Holder) len() int {
	mut len := 0
	for item in h.items {
		len += item.name.len
	}
	return len
}

fn run(n int) int {
	mut h := Holder{}
	mut len := no_items.items.len
	mut kept := []Res{}
	for i in 1 .. 4 {
		h.set(n + i)
		old := h.items
		for item in h.items {
			kept << item
		}
		h.items = h.items.filter(it.name.len > n + i)
		len += h.len()
		h.items = [h.items[0], new_res(n)]
		h.items = h.items
		h.by = {
			'a'.repeat(n): new_res(n)
		}
		len += h.len() + old[0].name.len + h.by.len
	}
	h.items = []
	h.by = map[string]Res{}
	return len + kept.len
}

fn main() {
	n := os.args.len + 3
	run(n)
	eprintln('BEGIN')
	mut sum := 0
	for _ in 0 .. 3 {
		sum += run(n)
	}
	eprintln('END')
	assert sum == 3 * run(n)
	println('ok')
}
"

// The previous elements are kept if the program may still use them, or has already freed them. Each
// case has its own types, because one use decides for a whole type.
const autofree_shared_container_field_source = "module main

import os

fn reuse(n int) {
	// This reuses storage that was freed by mistake.
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
}

struct Boxed {
mut:
	text string
}

fn (mut v Boxed) free() {
	unsafe { v.text.free() }
}

fn new_boxed(n int) Boxed {
	return Boxed{'v'.repeat(n)}
}

struct BoxedHolder {
mut:
	items []Boxed
	by    map[string]Boxed
}

interface Getter { get() string }

fn (h BoxedHolder) get() string { return h.items[0].text }

fn check_boxed(n int) {
	mut h := BoxedHolder{ items: [new_boxed(n)] }
	getter := Getter(h)
	h.items = [new_boxed(5)]
	reuse(n)
	assert getter.get() == 'v'.repeat(n)
}

struct Sent {
mut:
	text string
}

fn (mut v Sent) free() {
	unsafe { v.text.free() }
}

fn new_sent(n int) Sent {
	return Sent{'v'.repeat(n)}
}

struct SentHolder {
mut:
	items []Sent
	by    map[string]Sent
}

fn check_sent(n int) {
	mut h := SentHolder{ items: [new_sent(n)] }
	ch := chan []Sent{cap: 1}
	ch <- h.items
	h.items = [new_sent(5)]
	reuse(n)
	items := <-ch
	assert items[0].text == 'v'.repeat(n)
}

struct Read {
mut:
	text string
}

fn (mut v Read) free() {
	unsafe { v.text.free() }
}

fn new_read(n int) Read {
	return Read{'v'.repeat(n)}
}

struct ReadHolder {
mut:
	items []Read
	by    map[string]Read
}

fn check_read(n int) {
	mut h := ReadHolder{ items: [new_read(n)] }
	old := unsafe { h.items[0] }
	h.items = [new_read(5)]
	reuse(n)
	assert old.text == 'v'.repeat(n)
}

struct Pointed {
mut:
	text string
}

fn (mut v Pointed) free() {
	unsafe { v.text.free() }
}

fn new_pointed(n int) Pointed {
	return Pointed{'v'.repeat(n)}
}

struct PointedHolder {
mut:
	items []Pointed
	by    map[string]Pointed
}

fn check_pointed(n int) {
	mut h := PointedHolder{ items: [new_pointed(n)] }
	old := unsafe { &h.items[0] }
	h.items = [new_pointed(5)]
	reuse(n)
	assert old.text == 'v'.repeat(n)
}

struct Looped {
mut:
	text string
}

fn (mut v Looped) free() {
	unsafe { v.text.free() }
}

fn new_looped(n int) Looped {
	return Looped{'v'.repeat(n)}
}

struct LoopedHolder {
mut:
	items []Looped
	by    map[string]Looped
}

fn check_looped(n int) {
	mut h := LoopedHolder{ items: [new_looped(n)] }
	for item in h.items {
		h.items = [new_looped(5)]
		reuse(n)
		assert item.text == 'v'.repeat(n)
	}
}

struct Called {
mut:
	text string
}

fn (mut v Called) free() {
	unsafe { v.text.free() }
}

fn new_called(n int) Called {
	return Called{'v'.repeat(n)}
}

struct CalledHolder {
mut:
	items []Called
	by    map[string]Called
}

fn (c &Called) reset(mut h CalledHolder) string {
	h.items = [new_called(5)]
	reuse(5)
	return c.text
}

fn check_called(n int) {
	mut h := CalledHolder{ items: [new_called(n)] }
	assert h.items[0].reset(mut h) == 'v'.repeat(n)
}

struct Mapped {
mut:
	text string
}

fn (mut v Mapped) free() {
	unsafe { v.text.free() }
}

fn new_mapped(n int) Mapped {
	return Mapped{'v'.repeat(n)}
}

struct MappedHolder {
mut:
	items []Mapped
	by    map[string]Mapped
}

fn check_mapped(n int) {
	mut h := MappedHolder{ items: [new_mapped(n)] }
	h.by['a'] = new_mapped(n)
	if item := h.by['a'] {
		h.by = map[string]Mapped{}
		reuse(n)
		assert item.text == 'v'.repeat(n)
	}
}

struct Raw {
	data &u8 = unsafe { nil }
}

fn (mut r Raw) free() {
	unsafe { free(r.data) }
}

struct RawHolder {
mut:
	items []Raw
}

// Freeing the element again would crash.
fn check_raw() {
	mut h := RawHolder{ items: [Raw{unsafe { malloc(8) }}] }
	unsafe { h.items[0].free() }
	h.items = [Raw{unsafe { malloc(8) }}]
	assert h.items.len == 1
}

fn main() {
	n := os.args.len + 7
	check_boxed(n)
	check_sent(n)
	check_read(n)
	check_pointed(n)
	check_looped(n)
	check_called(n)
	check_mapped(n)
	check_raw()
	println('ok')
}
"

fn test_autofree_container_field_assign() {
	root := os.join_path(os.vtmp_dir(), 'autofree_container_field_assign_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_container_field_assign_source) or { panic(err) }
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
		// Freeing nil does nothing. `%p` prints nil as `(nil)` with glibc, and `0x0` or `0` elsewhere.
		frees := lines.filter(it.contains('free ptr:') && !it.trim_space().ends_with(' 0x0')
			&& !it.trim_space().ends_with(' 0') && !it.trim_space().ends_with(' (nil)')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}

fn test_autofree_shared_container_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_shared_container_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_shared_container_field_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none', 'run',
		source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
}

// The loop variable is a shallow copy: `Res` has no `clone()`. The body replaces the error of the
// element through `alias`, so the previous error must not be freed.
const autofree_loop_error_field_source = "module main

import os

struct TextError {
	Error
	text string
}

fn (e TextError) msg() string {
	return e.text
}

fn new_error(n int) IError {
	return TextError{
		text: 'v'.repeat(n)
	}
}

fn reuse(n int) {
	// This reuses storage that was freed by mistake.
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
}

struct Res {
mut:
	fd int
}

fn (mut r Res) free() {
	r.fd = 0
}

struct Item {
mut:
	err ?IError
	res Res
}

struct Holder {
mut:
	items []Item
}

fn check_field(n int) {
	mut h := Holder{ items: [Item{}] }
	h.items[0].err = new_error(n)
	mut alias := &h
	for item in h.items {
		alias.items[0].err = none
		reuse(n)
		mut is_read := false
		if err := item.err {
			assert err.msg() == 'v'.repeat(n)
			is_read = true
		}
		assert is_read
	}
}

struct Record {
mut:
	err ?IError
}

struct RecordItem {
mut:
	record Record
	res    Res
}

struct RecordHolder {
mut:
	items []RecordItem
}

fn check_nested_field(n int) {
	mut h := RecordHolder{ items: [RecordItem{}] }
	h.items[0].record.err = new_error(n)
	mut alias := &h
	for i, item in h.items {
		alias.items[i].record.err = none
		reuse(n)
		mut is_read := false
		if err := item.record.err {
			assert err.msg() == 'v'.repeat(n)
			is_read = true
		}
		assert is_read
	}
}

struct ListItem {
mut:
	errs []IError
	res  Res
}

struct ListHolder {
mut:
	items []ListItem
}

fn check_list(n int) {
	mut h := ListHolder{ items: [ListItem{}] }
	h.items[0].errs = [new_error(n)]
	mut alias := &h
	for item in h.items {
		for _ in 0 .. 1 {
			alias.items[0].errs = []
		}
		reuse(n)
		assert item.errs[0].msg() == 'v'.repeat(n)
	}
}

struct ConstItem {
mut:
	err ?IError
	res Res
}

struct ConstHolder {
mut:
	items []ConstItem
}

const const_holder = &ConstHolder{ items: [ConstItem{}] }

fn set_const_error(n int) {
	mut holder := unsafe { const_holder }
	holder.items[0].err = new_error(n)
}

fn clear_const_error() {
	mut holder := unsafe { const_holder }
	holder.items[0].err = none
}

fn check_const(n int) {
	set_const_error(n)
	for item in const_holder.items {
		clear_const_error()
		reuse(n)
		mut is_read := false
		if err := item.err {
			assert err.msg() == 'v'.repeat(n)
			is_read = true
		}
		assert is_read
	}
}

fn main() {
	n := os.args.len + 7
	check_field(n)
	check_nested_field(n)
	check_list(n)
	check_const(n)
	println('ok')
}
"

fn test_autofree_loop_error_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_loop_error_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_loop_error_field_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none', 'run',
		source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
}

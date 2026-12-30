import os

// `err.msg()` returns a new string, so an `or` block that stores it can free the error.
const autofree_error_message_copy_source = "import os

struct TextError {
	Error
	text string
}

fn (e TextError) msg() string {
	return e.text
}

struct OtherError {
	Error
	text string
}

fn (e OtherError) msg() string {
	return e.text
}

fn fail(kind int, n int) !int {
	match kind {
		0 { return error('a'.repeat(n)) }
		1 { return TextError{ text: 'b'.repeat(n) } }
		2 { return OtherError{ text: 'c'.repeat(n) } }
		else { return n }
	}
}

struct Store {
mut:
	text   string
	texts  []string
	errors []IError
}

fn in_local(kind int, n int) int {
	fail(kind, n) or {
		text := err.msg()
		return text.len
	}
	return n
}

fn returned(kind int, n int) string {
	fail(kind, n) or { return err.msg() }
	return 'd'.repeat(n)
}

fn returned_str(kind int, n int) string {
	fail(kind, n) or {
		text := err.str()
		return text
	}
	return 'd'.repeat(n)
}

fn wrapped(kind int, n int) !int {
	fail(kind, n) or { return error('x ' + err.msg()) }
	return n
}

fn stored(mut s Store, kind int, n int) {
	fail(kind, n) or {
		text := err.msg()
		s.text = text
		s.texts << err.msg()
	}
}

fn collected(n int) []IError {
	mut errors := []IError{}
	for kind in 0 .. 4 {
		fail(kind, n) or { errors << err }
	}
	return errors
}

fn on_some_paths(kind int, n int) !int {
	fail(kind, n) or {
		if err.msg() == 'a'.repeat(n) {
			text := err.msg()
			return text.len
		}
		return err
	}
	return n
}

fn check(n int) {
	mut s := Store{}
	names := ['a', 'b', 'c', 'd']
	for kind in 0 .. 4 {
		text := names[kind].repeat(n)
		assert in_local(kind, n) == n
		message := returned(kind, n)
		str := returned_str(kind, n)
		stored(mut s, kind, n)
		fail(kind, n) or { s.errors << err }
		// These reuse storage that was freed by mistake.
		other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
		assert other.len == 3
		assert message == text
		assert str == text
		if kind < 3 {
			assert s.text == text
			assert s.texts[kind] == text
			assert s.errors[kind].msg() == text
		}
		wrapped(kind, n) or { assert err.msg() == 'x ' + text }
		result := on_some_paths(kind, n) or {
			assert err.msg() == text
			0
		}
		assert result == if kind in [0, 3] { n } else { 0 }
	}
	errors := collected(n)
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
	assert errors.len == 3 && errors[1].msg() == 'b'.repeat(n)
}

fn run(n int) int {
	mut s := Store{}
	mut len := 0
	for kind in 0 .. 4 {
		message := returned(kind, n)
		// str() of the other errors makes two copies.
		str := if kind == 0 { returned_str(kind, n) } else { '' }
		len += in_local(kind, n) + message.len + str.len
		stored(mut s, kind, n)
	}
	errors := collected(n)
	return len + s.text.len + s.texts.len + errors.len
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
	check(n)
	println('ok')
}
"

// These messages and errors still belong to the error, so it must not be freed.
const autofree_error_message_shared_source = "import os

struct TextError {
	Error
	text string
}

fn (e TextError) msg() string {
	return e.text
}

struct RefError {
	Error
	text string
}

fn (e &RefError) msg() string {
	return e.text
}

struct GenericError[T] {
	Error
	text  string
	value T
}

// -autofree does not copy the text here.
fn (e &GenericError[T]) msg() string {
	return e.text
}

// This error has no clone(), so `errors << err` does not copy it.
struct NestedError {
	Error
	inner IError
}

fn (e &NestedError) msg() string {
	return e.inner.msg()
}

fn fail(kind int, n int) !int {
	match kind {
		0 { return error('a'.repeat(n)) }
		1 { return TextError{ text: 'b'.repeat(n) } }
		2 { return RefError{ text: 'c'.repeat(n) } }
		3 { return GenericError[int]{ text: 'd'.repeat(n) } }
		4 { return NestedError{ inner: error('e'.repeat(n)) } }
		else { return n }
	}
}

struct Store {
mut:
	text   string
	texts  []string
	errors []IError
}

fn in_local(kind int, n int) int {
	fail(kind, n) or {
		text := err.msg()
		return text.len
	}
	return n
}

fn returned(kind int, n int) string {
	fail(kind, n) or { return err.msg() }
	return 'd'.repeat(n)
}

fn returned_str(kind int, n int) string {
	fail(kind, n) or {
		text := err.str()
		return text
	}
	return 'd'.repeat(n)
}

fn wrapped(kind int, n int) !int {
	fail(kind, n) or { return error('x ' + err.msg()) }
	return n
}

fn stored(mut s Store, kind int, n int) {
	fail(kind, n) or {
		text := err.msg()
		s.text = text
		s.texts << err.msg()
	}
}

fn collected(n int) []IError {
	mut errors := []IError{}
	for kind in [0, 1, 2, 4] {
		fail(kind, n) or { errors << err }
	}
	return errors
}

fn on_some_paths(kind int, n int) !int {
	fail(kind, n) or {
		if err.msg() == 'a'.repeat(n) {
			text := err.msg()
			return text.len
		}
		return err
	}
	return n
}

fn check(n int) {
	mut s := Store{}
	names := ['a', 'b', 'c', 'd', 'e', 'd']
	for kind in 0 .. 6 {
		text := names[kind].repeat(n)
		assert in_local(kind, n) == n
		if kind == 3 {
			assert returned(kind, n) == text
			continue
		}
		message := returned(kind, n)
		str := returned_str(kind, n)
		stored(mut s, kind, n)
		fail(kind, n) or { s.errors << err }
		// These reuse storage that was freed by mistake.
		other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
		assert other.len == 3
		assert message == text
		assert str == text
		if kind < 5 {
			assert s.text == text
			assert s.texts.last() == text
			assert s.errors[s.errors.len - 1].msg() == text
		}
		wrapped(kind, n) or { assert err.msg() == 'x ' + text }
		result := on_some_paths(kind, n) or {
			assert err.msg() == text
			0
		}
		assert result == if kind in [0, 5] { n } else { 0 }
	}
	errors := collected(n)
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
	assert errors.len == 4 && errors[1].msg() == 'b'.repeat(n)
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_error_message_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_error_message_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_error_message_copy_source) or { panic(err) }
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

fn test_autofree_error_message_shared() {
	root := os.join_path(os.vtmp_dir(), 'autofree_error_message_shared_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_error_message_shared_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none', 'run',
		source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
}

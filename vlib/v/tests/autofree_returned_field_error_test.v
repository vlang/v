import os

// The caller frees an error that a function returns from a field or a local variable.
const autofree_returned_field_error_source = "struct CodeErr {
	Error
	text string
}

fn (e CodeErr) msg() string {
	return e.text
}

struct Holder {
mut:
	err  ?IError
	errs []IError
	last IError
}

fn (h &Holder) guard() ! {
	if err := h.err {
		return err
	}
}

fn (h &Holder) field() !int {
	if h.errs.len > 0 {
		return h.last
	}
	return 1
}

fn (h &Holder) element() !int {
	if h.errs.len > 0 {
		return h.errs[0]
	}
	return 1
}

fn (h &Holder) wrapped() !int {
	h.guard()!
	return 1
}

fn (h &Holder) local() !int {
	e := h.last
	if h.errs.len > 0 {
		return e
	}
	return 1
}

fn message(n int) string {
	return 'failed ' + n.str()
}

fn holder(n int) Holder {
	return Holder{
		err:  error(message(n))
		errs: [error(message(n))]
		last: CodeErr{
			text: message(n)
		}
	}
}

fn check(h &Holder, got string, n int) {
	want := message(n)
	assert got == want
	other := message(n + 1)
	last := h.last.msg()
	assert last == want
	assert other != want
}

fn use_guard(n int) {
	h := holder(n)
	h.guard() or {
		got := err.msg()
		check(h, got, n)
	}
}

fn use_field(n int) {
	h := holder(n)
	h.field() or {
		got := err.msg()
		check(h, got, n)
		0
	}
}

fn use_element(n int) {
	h := holder(n)
	h.element() or {
		got := err.msg()
		check(h, got, n)
		0
	}
}

fn use_wrapped(n int) {
	h := holder(n)
	h.wrapped() or {
		got := err.msg()
		check(h, got, n)
		0
	}
}

fn use_local(n int) {
	h := holder(n)
	h.local() or {
		got := err.msg()
		check(h, got, n)
		0
	}
}

fn main() {
	eprintln('BEGIN guard')
	use_guard(3)
	eprintln('END guard')
	eprintln('BEGIN field')
	use_field(3)
	eprintln('END field')
	eprintln('BEGIN element')
	use_element(3)
	eprintln('END element')
	eprintln('BEGIN wrapped')
	use_wrapped(3)
	eprintln('END wrapped')
	eprintln('BEGIN local')
	use_local(3)
	eprintln('END local')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_field_error() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_field_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_field_error_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['guard', 'field', 'element', 'wrapped', 'local'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

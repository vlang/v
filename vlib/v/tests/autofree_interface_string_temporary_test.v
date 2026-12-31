import os

// The new string of an interface method, such as `err.msg()`, is freed if no variable holds it.
const autofree_interface_string_temporary_source = "interface Named {
	name() string
}

struct Text {
	text string
}

fn (t Text) name() string {
	return t.text
}

struct Number {
	n int
}

fn (n Number) name() string {
	return 'number \${n.n}'
}

interface Viewed {
	view() string
}

struct View {
	text string
}

// The result is not a new string, so the caller must not free it.
fn (v View) view() string {
	return unsafe { v.text }
}

struct Failure {
	Error
	text string
}

fn (f Failure) msg() string {
	return f.text
}

struct Kept {
mut:
	text string
}

fn (mut k Kept) set(text string) {
	k.text = text
}

fn size(text string) int {
	return text.len
}

fn fail(n int) !int {
	if n > 5 {
		return Failure{
			text: 'failure \${n}'
		}
	}
	return error('error \${n}')
}

fn use_argument(value Named) {
	count := size(value.name())
	assert count == 3
}

fn use_length(value Named) {
	count := value.name().len
	assert count == 8
}

fn use_compared(value Named) {
	same := value.name() == 'ttt'
	assert same
}

fn use_added(value Named) {
	text := 'a ' + value.name()
	assert text == 'a ttt'
}

fn (n Number) bytes() []u8 {
	return []u8{len: n.n, init: u8(65)}
}

fn use_mixed(value Named, n Number) {
	text := n.bytes().bytestr() + value.name()
	assert text == 'AAAttt'
	reverse := value.name() + n.bytes().bytestr()
	assert reverse == 'tttAAA'
}

fn use_interpolated(value Named) {
	text := '<\${value.name()}|\${value.name()}>'
	assert text == '<ttt|ttt>'
}

fn use_stored(value Named) {
	mut kept := Kept{}
	kept.set(value.name())
	assert kept.text == 'ttt'
}

fn use_error_message(n int) {
	fail(n) or {
		eprintln(err.msg())
		text := 'E: ' + err.msg()
		assert text == 'E: error 3'
	}
}

fn use_own_error(n int) {
	fail(n + 6) or {
		text := 'E: \${err.msg()}'
		assert text == 'E: failure 9'
	}
}

fn use_view(n int) {
	value := Viewed(View{'v'.repeat(n)})
	count := size(value.view())
	text := 'a ' + value.view()
	assert count == 3 && text == 'a vvv' && value.view() == 'vvv'
}

fn main() {
	text := Named(Text{'t'.repeat(3)})
	number := Named(Number{3})
	eprintln('BEGIN argument')
	use_argument(text)
	eprintln('END argument')
	eprintln('BEGIN length')
	use_length(number)
	eprintln('END length')
	eprintln('BEGIN compared')
	use_compared(text)
	eprintln('END compared')
	eprintln('BEGIN added')
	use_added(text)
	eprintln('END added')
	eprintln('BEGIN mixed')
	use_mixed(text, Number{3})
	eprintln('END mixed')
	eprintln('BEGIN interpolated')
	use_interpolated(text)
	eprintln('END interpolated')
	eprintln('BEGIN stored')
	use_stored(text)
	eprintln('END stored')
	eprintln('BEGIN error_message')
	use_error_message(3)
	eprintln('END error_message')
	eprintln('BEGIN own_error')
	use_own_error(3)
	eprintln('END own_error')
	use_view(3)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_interface_string_temporary() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interface_string_temporary_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interface_string_temporary_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['argument', 'length', 'compared', 'added', 'mixed', 'interpolated', 'stored',
			'error_message', 'own_error'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

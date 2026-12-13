// vtest ownership
import os

const autofree_interpolation_temporary_source = r"import time

struct Word {
	count int
}

fn (word Word) str() string {
	return 'c'.repeat(word.count)
}

struct View {
	text string
}

fn (view View) str() string {
	return view.text
}

fn cols(n int) string {
	return 'c'.repeat(n)
}

fn identity(text string) string {
	return text
}

fn copied(text string) string {
	return text.clone()
}

fn literal() string {
	return 'literal'
}

// Keep result cleanup separate from the temporary parts under test.
fn direct(n int) {
	eprintln('BEGIN direct')
	value := 'x ${cols(n)} y'
	eprintln('END direct')
	assert value == 'x ccc y'
	unsafe { value.free() }
}

fn two_parts(n int) {
	eprintln('BEGIN two_parts')
	value := 'x ${cols(n)}'
	eprintln('END two_parts')
	assert value == 'x ccc'
	unsafe { value.free() }
}

fn parenthesized(n int) {
	eprintln('BEGIN parenthesized')
	value := 'x ${(cols(n))} y'
	eprintln('END parenthesized')
	assert value == 'x ccc y'
	unsafe { value.free() }
}

fn converted(n int) {
	word := Word{n}
	eprintln('BEGIN converted')
	value := 'x ${word} y'
	eprintln('END converted')
	assert value == 'x ccc y'
	unsafe { value.free() }
}

fn duration(n int) {
	d := time.Duration(n)
	eprintln('BEGIN duration')
	value := 'x ${d} y'
	eprintln('END duration')
	assert value == 'x 3ns y'
	unsafe { value.free() }
}

fn cloned(text string) {
	eprintln('BEGIN cloned')
	value := 'x ${text.clone()} y'
	eprintln('END cloned')
	assert value == 'x cc y'
	assert text == 'cc'
	unsafe { value.free() }
}

fn borrowed(text string) {
	view := View{text}
	eprintln('BEGIN borrowed')
	a := 'x ${text} y'
	b := 'x ${identity(text)} y'
	c := 'x ${view} y'
	eprintln('END borrowed')
	assert a == 'x cc y'
	assert b == a
	assert c == a
	assert text == 'cc'
	unsafe {
		a.free()
		b.free()
		c.free()
	}
}

fn callback(copied fn (string) string, text string) {
	eprintln('BEGIN callback')
	value := 'x ${copied(text)} y'
	eprintln('END callback')
	assert value == 'x cc y'
	assert text == 'cc'
	unsafe { value.free() }
}

fn nonallocating(n int) {
	eprintln('BEGIN nonallocating')
	a := 'x ${n} y'
	b := 'x ${n:04} y'
	c := 'x ${literal()} y'
	eprintln('END nonallocating')
	assert a == 'x 3 y'
	assert b == 'x 0003 y'
	assert c == 'x literal y'
	unsafe {
		a.free()
		b.free()
		c.free()
	}
}

fn marked(label string, n int) string {
	eprintln(label)
	return cols(n)
}

fn ordered() {
	eprintln('BEGIN ordered')
	value := 'x ${marked('LEFT', 1)} ${marked('RIGHT', 2)} y'
	eprintln('END ordered')
	assert value == 'x c cc y'
	unsafe { value.free() }
}

fn main() {
	direct(3)
	two_parts(3)
	parenthesized(3)
	converted(3)
	duration(3)
	text := cols(2)
	cloned(text)
	borrowed(text)
	callback(identity, text)
	assert text == 'cc'
	nonallocating(3)
	ordered()
	unsafe { text.free() }
}
"

fn test_autofree_releases_owned_interpolation_parts_after_joining() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interpolation_temporary_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interpolation_temporary_source)!
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g']
	}
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, ...extra_args, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'direct':        1
			'two_parts':     1
			'parenthesized': 1
			'converted':     1
			'duration':      1
			'cloned':        1
			'borrowed':      0
			'callback':      0
			'nonallocating': 0
			'ordered':       2
		} {
			assert out.output.contains('BEGIN ${region}\n'), out.output
			assert out.output.contains('END ${region}\n'), out.output
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
			if region == 'ordered' {
				assert trace.starts_with('LEFT\nRIGHT\n'), '${mode}: ${out.output}'
			}
		}
	}
}

fn test_interpolation_part_cleanup_respects_manualfree_and_default_mode() {
	root := os.join_path(os.vtmp_dir(), 'interpolation_temporary_opt_out_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	output := os.join_path(root, 'main.c')
	body := r"fn cols(n int) string {
	return 'c'.repeat(n)
}

fn main() {
	n := 3
	value := 'x ${cols(n)} y'
	assert value == 'x ccc y'
}
"
	for manual in [false, true] {
		program := if manual { body.replace('fn main()', '@[manualfree]\nfn main()') } else { body }
		os.write_file(source, program)!
		flags := if manual { ['-autofree'] } else { []string{} }
		compiled := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
			'none', ...flags, '-o', output, source])
		assert compiled.exit_code == 0, compiled.output
		generated := os.read_file(output)!
		mut main_lines := []string{}
		mut in_main := false
		for line in generated.split_into_lines() {
			// The C `main` can contain the body of V's `main` instead of calling `main__main`.
			if (line.contains('main__main(') || line.starts_with('int main('))
				&& line.trim_space().ends_with('{') {
				in_main = true
			}
			if in_main {
				main_lines << line
				if line == '}' {
					break
				}
			}
		}
		assert main_lines.len > 0, generated
		main_body := main_lines.join('\n')
		assert !main_body.contains('v_free(__v3_internal_symbol_join_'), main_body
	}
}

fn test_autofree_releases_map_defaults_and_loop_copies() {
	root := os.join_path(os.vtmp_dir(), 'autofree_temporary_owners_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/autofree_temporary_owners.vv'),
		source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'track_heap', ...mode, '-o', os.join_path(root, 'program'), 'run',
			source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'ok', out.output
	}
}

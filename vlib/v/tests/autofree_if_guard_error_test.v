import os

// With -autofree, the error of a failed `if x := f()` guard is freed, unless the `else` block can
// keep it.
const autofree_if_guard_error_source = "struct Bad {
	Error
	text string
}

fn (b Bad) msg() string {
	return b.text
}

fn number(n int) !int {
	if n >= 0 {
		return error('bad \${n}')
	}
	return n
}

fn text(n int) !string {
	if n >= 0 {
		return Bad{ text: 'worse \${n}' }
	}
	return 'x\${n}'
}

fn returned(n int) int {
	return if y := number(n) { y } else { 4 }
}

fn returned_inside(n int) int {
	if y := number(n) {
		return y
	} else {
		return err.code() + 1
	}
}

// The caller gets the error, so it must stay valid.
fn passed_on(n int) !int {
	if y := number(n) {
		return y
	} else {
		return err
	}
}

fn main() {
	mut t := 0
	eprintln('BEGIN statement')
	for i in 0 .. 3 {
		if y := number(i) {
			t += y
		} else {
			t++
		}
	}
	eprintln('END statement')
	eprintln('BEGIN no_else')
	for i in 0 .. 3 {
		if y := text(i) {
			t += y.len
		}
	}
	eprintln('END no_else')
	eprintln('BEGIN blank')
	for i in 0 .. 3 {
		if _ := text(i) {
			t += 100
		} else {
			t++
		}
	}
	eprintln('END blank')
	eprintln('BEGIN else_if')
	for i in 0 .. 3 {
		if y := number(i) {
			t += y
		} else if z := text(i) {
			t += z.len
		} else {
			t += err.code() + 1
		}
	}
	eprintln('END else_if')
	eprintln('BEGIN value')
	for i in 0 .. 3 {
		t += if y := number(i) { y } else { 3 }
	}
	eprintln('END value')
	eprintln('BEGIN returned')
	for i in 0 .. 3 {
		t += returned(i) + returned_inside(i)
	}
	eprintln('END returned')
	eprintln('BEGIN left')
	for i in 0 .. 3 {
		if y := number(i) {
			t += y
		} else {
			if i == 2 {
				break
			}
			continue
		}
	}
	eprintln('END left')
	eprintln('BEGIN mixed')
	for i in 0 .. 3 {
		if y := text(i - 1) {
			t += y.len
		} else {
			t++
		}
	}
	eprintln('END mixed')
	assert t == 38
	mut kept := []IError{}
	for i in 0 .. 3 {
		passed_on(i) or { kept << err }
	}
	more := ['y'.repeat(5), 'z'.repeat(5), 'w'.repeat(5)]
	assert more.len == 3
	assert kept.map(it.msg()) == ['bad 0', 'bad 1', 'bad 2']
	println('ok')
}
"

fn test_autofree_frees_the_error_of_a_failed_if_guard() {
	root := os.join_path(os.vtmp_dir(), 'autofree_if_guard_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_if_guard_error_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['statement', 'no_else', 'blank', 'else_if', 'value', 'returned', 'left', 'mixed'] {
			lines := out.output.all_after('BEGIN ${name}').all_before('END ${name}').split_into_lines()
			allocations := lines.filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			frees := lines.filter(it.contains('free ptr:')).len
			assert allocations > 0, '${jobs} ${name}: ${out.output}'
			assert frees == allocations, '${jobs} ${name}: ${frees} of ${allocations} freed'
		}
	}
}

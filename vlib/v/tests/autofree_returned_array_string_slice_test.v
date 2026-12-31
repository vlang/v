import os

// With -autofree, the caller frees an array that a function returns and appended string
// slices to. `s[a..b]` of a string is a new string, unlike a slice of an array.
const autofree_returned_array_string_slice_source = "struct Line {
	text string
}

fn parts(s string) []string {
	mut out := []string{}
	out << s[3..5]
	out << s[..2]
	out << s[6..]
	return out
}

fn words(s string) []string {
	mut out := []string{}
	mut start := 0
	for i, c in s {
		if c == `,` {
			out << s[start..i]
			start = i + 1
		}
	}
	out << s[start..]
	return out
}

fn fields(line Line) []string {
	mut out := []string{}
	out << line.text[1..4]
	return out
}

fn rows(all [][]int) [][]int {
	mut out := [][]int{}
	for row in all {
		out << row[..1]
	}
	return out
}

fn main() {
	src := 'ab,cdefg,h'.repeat(1)
	line := Line{
		text: 'uvwxyz'.repeat(1)
	}
	table := [[1, 2], [3, 4]]
	mut n := 0
	eprintln('BEGIN parts')
	for _ in 0 .. 3 {
		k := parts(src)
		n += k[0].len + k[1].len + k[2].len
	}
	eprintln('END parts')
	eprintln('BEGIN words')
	for _ in 0 .. 3 {
		k := words(src)
		n += k[1].len
	}
	eprintln('END words')
	eprintln('BEGIN fields')
	for _ in 0 .. 3 {
		k := fields(line)
		n += k[0].len
	}
	eprintln('END fields')
	for _ in 0 .. 3 {
		k := rows(table)
		n += k[1][0]
	}
	assert n == 57
	assert src == 'ab,cdefg,h'
	assert line.text == 'uvwxyz'
	assert table == [[1, 2], [3, 4]]
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_array_string_slice() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_array_string_slice_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_array_string_slice_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['parts', 'words', 'fields'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

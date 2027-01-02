module main

import os

const vet_exe = os.executable()

fn testsuite_begin() {
	// Use the vet entry point already compiled into this test binary. Each
	// invocation still gets its own process, including its own exit status.
	if os.args.len > 1 && os.args[1] == 'vet' {
		main()
		exit(0)
	}
}

// Regression for #28692: diagnostics from earlier files must survive parsing
// later files, including result-returning functions with escaped newlines.
fn test_vet_multifile_diagnostics() {
	// Vet ignores paths inside VTMP, so use the system temporary directory.
	tmp := os.join_path(os.temp_dir(), 'vvet_multifile_${os.getpid()}')
	os.rmdir_all(tmp) or {}
	os.mkdir_all(tmp)!
	defer {
		os.rmdir_all(tmp) or {}
	}
	mut paths := []string{}
	mut warnings := []string{}
	mut errors := []string{}
	for i in 0 .. 64 {
		path := os.join_path(tmp, 'file_${i}.v')
		declaration := 'pub fn f${i}(args []string) !string'
		source := "module m\n\n${declaration} {\n\tif args.len == 0 {\n\t\treturn error('missing subcommand ${i}.\\nExample: mycli foo status')\n\t}\n\treturn args[0]\n}\n"
		os.write_file(path, source)!
		paths << path
		message := 'Function documentation seems to be missing for "${declaration}".'
		warnings << '${path}:3: warning: ${message}'
		errors << '${path}:3: error: ${message}'
		// Exercise the original two-file case and then force more parser allocations.
		if paths.len !in [2, 64] {
			continue
		}
		if paths.len == 2 {
			for j, file in paths {
				res := os.exec([vet_exe, 'vet', '-nocolor', file])
				assert res.exit_code == 0, res.output
				assert_vet_diagnostics(res.output, [warnings[j]])
			}
		}
		res := os.exec([vet_exe, 'vet', '-nocolor', tmp])
		assert res.exit_code == 0, res.output
		assert_vet_diagnostics(res.output, warnings)
		werror := os.exec([vet_exe, 'vet', '-nocolor', '-W', tmp])
		assert werror.exit_code == 1, werror.output
		assert_vet_diagnostics(werror.output, errors)
		hidden := os.exec([vet_exe, 'vet', '-nocolor', '-hide-warnings', tmp])
		assert hidden.exit_code == 0, hidden.output
		assert hidden.output.trim_space() == '', hidden.output
	}
}

fn test_vet_multifile_notices_and_errors() {
	tmp := os.join_path(os.temp_dir(), 'vvet_multifile_mixed_${os.getpid()}')
	os.rmdir_all(tmp) or {}
	os.mkdir_all(tmp)!
	defer {
		os.rmdir_all(tmp) or {}
	}
	mut expected := []string{}
	for i in 0 .. 32 {
		path := os.join_path(tmp, 'file_${i}.v')
		// A string-length notice and a trailing-space error, without doc warnings.
		source := 'module m\n\nfn f${i}(s string) bool {\n\treturn s.len == 0 \n}\n'
		os.write_file(path, source)!
		expected << "${path}:4: notice: Use `s == ''` instead of `s.len == 0`"
		expected << '${path}:4: error: Looks like you have trailing whitespace.'
	}
	res := os.exec([vet_exe, 'vet', '-nocolor', tmp])
	assert res.exit_code == 1, res.output
	assert_vet_diagnostics(res.output, expected)
}

fn test_vet_multifile_analysis_diagnostics() {
	tmp := os.join_path(os.temp_dir(), 'vvet_multifile_analysis_${os.getpid()}')
	os.rmdir_all(tmp) or {}
	os.mkdir_all(tmp)!
	defer {
		os.rmdir_all(tmp) or {}
	}
	mut expected := []string{}
	for i in 0 .. 16 {
		path := os.join_path(tmp, 'file_${i}.v')
		mut source := 'module m\n\nfn f${i}() {\n'
		for j in 0 .. 10 {
			source += '\tprintln(1)\n'
			expected << '${path}:${j + 4}: notice: println(1) occurs ${j + 1}/10 times in function scope (m.f${i}).'
		}
		source += '}\n'
		os.write_file(path, source)!
	}
	res := os.exec([vet_exe, 'vet', '-nocolor', '-r', '-I', tmp])
	assert res.exit_code == 0, res.output
	assert_vet_diagnostics(res.output, expected)
}

fn test_vet_line_diagnostics_with_mixed_line_endings() {
	path := os.join_path(os.temp_dir(), 'vvet_line_endings_${os.getpid()}.v')
	defer {
		os.rm(path) or {}
	}
	os.write_file(path, 'module main\r\n\nfn main() {\r\n\tprintln(1) \r\r\n} ')!
	result := os.exec([vet_exe, 'vet', '-nocolor', path])
	assert result.exit_code == 1, result.output
	assert_vet_diagnostics(result.output, [
		'${path}:4: error: Looks like you have trailing whitespace.',
		'${path}:6: error: Looks like you have trailing whitespace.',
	])
}

fn assert_vet_diagnostics(output string, expected []string) {
	assert !output.contains('\x00'), output
	mut actual := output.replace('\r\n', '\n').trim_right('\n').split_into_lines()
	mut sorted_expected := expected.clone()
	// Directory traversal order is platform dependent; check every complete line.
	actual.sort()
	sorted_expected.sort()
	assert actual == sorted_expected, output
}

// filter_test covers the line-filtering rules that `v vet` uses to suppress
// false positive trailing-whitespace and space-indentation diagnostics inside
// comments and multi line assignments.
// `Vet::vet_file`/`vet_line` and the whole diagnostics pipeline are not unit
// testable here without spawning a nested `v` process.

// new_filtered_lines mirrors the map that `vet_file` builds: both ErrorType
// keys start empty and are filled in as comments and assignments are scanned.
fn new_filtered_lines() FilteredLines {
	mut fl := FilteredLines{}
	fl[.space_indent] = map[int]bool{}
	fl[.trailing_space] = map[int]bool{}
	return fl
}

fn test_comments_single_line_comment_filters_nothing() {
	mut fl := new_filtered_lines()
	fl.comments(false, 1, 3)
	assert fl[.space_indent].len == 0
	assert fl[.trailing_space].len == 0
}

fn test_comments_multiline_comment_hides_the_indented_body() {
	mut fl := new_filtered_lines()
	// A `/* ... */` comment spanning lines 1..3 filters only the inner lines.
	fl.comments(true, 1, 3)
	assert fl[.space_indent].len == 2
	assert fl[.space_indent][2]
	assert fl[.space_indent][3]
	assert !fl[.space_indent].keys().any(it in [1, 4])
	assert fl[.trailing_space].len == 0
}

fn test_comments_adjacent_span_filters_only_the_last_line() {
	mut fl := new_filtered_lines()
	fl.comments(true, 5, 6)
	assert fl[.space_indent].len == 1
	assert fl[.space_indent][6]
	assert fl[.trailing_space].len == 0
}

fn test_assigns_single_line_assignment_filters_nothing() {
	mut fl := new_filtered_lines()
	fl.assigns(5, 5)
	assert fl[.space_indent].len == 0
	assert fl[.trailing_space].len == 0
}

fn test_assigns_multiline_marks_the_ends_and_the_continuations() {
	mut fl := new_filtered_lines()
	// start=5, end=9: the continuation lines 6..8 get both kinds, while the
	// first line keeps trailing_space and the last line space_indent.
	fl.assigns(5, 9)
	assert fl[.trailing_space].len == 4
	assert fl[.trailing_space][5]
	assert fl[.trailing_space][6]
	assert fl[.trailing_space][7]
	assert fl[.trailing_space][8]
	assert fl[.space_indent].len == 4
	assert fl[.space_indent][6]
	assert fl[.space_indent][7]
	assert fl[.space_indent][8]
	assert fl[.space_indent][9]
}

fn test_assigns_two_line_assignment_keeps_both_endpoints() {
	mut fl := new_filtered_lines()
	fl.assigns(5, 6)
	assert fl[.trailing_space].len == 1
	assert fl[.trailing_space][5]
	assert fl[.space_indent].len == 1
	assert fl[.space_indent][6]
}

fn test_vfmt_off_is_local_to_one_file() {
	root := os.join_path(os.temp_dir(), 'vvet_vfmt_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	first := os.join_path(root, 'first.v')
	second := os.join_path(root, 'second.v')
	os.write_file(first, '// vfmt off\nfn first() {\n    println(1)\n}\n')!
	os.write_file(second, 'fn second() {\n    println(2)\n}\n')!
	res := os.exec([vet_exe, 'vet', '-nocolor', first, second])
	assert res.exit_code == 1, res.output
	assert res.output.contains('${second}:2: error: Looks like you are using spaces for indentation.'), res.output
	assert !res.output.contains(first), res.output
}

fn test_documentation_ignores_function_text_in_strings_and_comments() {
	path := os.join_path(os.temp_dir(), 'vvet_docs_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, "const template = '\npub fn example() {}\n'\n/*\npub fn commented() {}\n*/\npub fn actual() {}\n")!
	res := os.exec([vet_exe, 'vet', '-nocolor', path])
	assert res.exit_code == 0, res.output
	assert_vet_diagnostics(res.output, ['${path}:7: warning: Function documentation seems to be missing for "pub fn actual()".'])
}

fn test_empty_string_notices_only_for_equivalent_comparisons() {
	path := os.join_path(os.temp_dir(), 'vvet_length_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	mut lines := ['fn f(s string) {']
	for expr in ['s.len <= 0', '0 >= s.len', 's.len >= 0', '0 <= s.len', 's.len + 0', '0 + s.len'] {
		lines << '\tprintln(${expr})'
	}
	lines << '}'
	os.write_file(path, lines.join('\n'))!
	res := os.exec([vet_exe, 'vet', '-nocolor', path])
	assert res.exit_code == 0, res.output
	assert_vet_diagnostics(res.output, [
		"${path}:2: notice: Use `s == ''` instead of `s.len <= 0`",
		"${path}:3: notice: Use `'' == s` instead of `0 >= s.len`",
	])
}

fn test_inlining_recognizes_grouped_and_stacked_attributes() {
	path := os.join_path(os.temp_dir(), 'vvet_inline_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	mut lines := ['@[inline; direct_array_access]', 'fn grouped(a []int) int { return a[0] }',
		'@[inline]', '@[direct_array_access]', 'fn stacked(a []int) int { return a[0] }',
		'fn plain(a []int) int { return a[0] }', 'fn main() {', '\ta := [1]']
	for _ in 0 .. 10 {
		lines << '\tprintln(grouped(a) + stacked(a) + plain(a))'
	}
	lines << '}'
	os.write_file(path, lines.join('\n'))!
	res := os.exec([vet_exe, 'vet', '-I', '-nocolor', path])
	assert res.exit_code == 0, res.output
	assert_vet_diagnostics(res.output, ['${path}:6: notice: plain fn might be inlined (possibly called at least 10 times)'])
}

fn test_a_list_of_one_type_is_an_is_check() {
	path := os.join_path(os.temp_dir(), 'vvet_one_type_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, 'struct Leaf {}\n\nstruct Pair {}\n\ntype Tree = Leaf | Pair\n\nenum Kind {\n\tleaf\n}\n\nfn f(t Tree, r &Tree, k Kind) {\n\tprintln(t in [Leaf])\n\tprintln(*r !in [Leaf])\n\tprintln(k in [Kind.leaf])\n}\n')!
	res := os.exec([vet_exe, 'vet', '-nocolor', path])
	assert res.exit_code == 1, res.output
	assert res.output.contains('${path}:12: notice: Use `t is Leaf` instead of `t in [Leaf]`'), res.output
	assert res.output.contains('${path}:13: notice: Use `*r !is Leaf` instead of `*r !in [Leaf]`'), res.output
	assert res.output.contains('${path}:14: error: Use `k == Kind.leaf` instead of `k in [Kind.leaf]`'), res.output
}

import os

const cone_root = os.join_path(os.vtmp_dir(), 'v_driver_cones_${os.getpid()}')
const cone_project = os.join_path(cone_root, 'project')
// A Windows file name cannot contain a tab.
const odd_dir = $if windows { 'with space and no tab' } $else { 'with space\tand tab' }

// ConeAnswer is the parsed output of `-print-v-files-manifest`, by manifest line.
struct ConeAnswer {
mut:
	cones   map[int][]string
	reasons map[int]string
}

fn testsuite_begin() {
	os.rmdir_all(cone_root) or {}
	write_cone_source('v.mod', "Module {\n\tname: 'project'\n}\n")
	write_cone_source('a/a.v', 'module a\n\nimport b\n\npub fn f() int {\n\treturn b.g()\n}\n')
	write_cone_source('b/b.v', 'module b\n\npub fn g() int {\n\treturn 1\n}\n')
	write_cone_source('b/b_windows.v', 'module b\n\npub fn os_part() {}\n')
	write_cone_source('b/b_d_extra.v', 'module b\n\npub fn extra() {}\n')
	write_cone_source('c/c.v', 'module c\n\npub fn h() int {\n\treturn 1\n}\n')
	write_cone_source('indirect_test.v', 'import a\n\nfn test_x() {\n\tassert a.f() == 1\n}\n')
	write_cone_source('inside/m.v',
		'module inside\n\nimport b\n\nfn hidden() int {\n\treturn b.g()\n}\n')
	write_cone_source('inside/m_test.v',
		'module inside\n\nfn test_x() {\n\tassert hidden() == 1\n}\n')
	write_cone_source('branches_test.v',
		'\$if windows {\n\timport a\n} \$else \$if some_flag ? {\n\timport c\n}\n\nfn test_x() {\n}\n')
	write_cone_source('text_test.v',
		"// import a\n/* import a\n/* */\nimport a\n*/\nconst text = '\nimport a\n'\n\nfn test_x() {\n\tassert c.h() == 1\n}\n\nimport c\n")
	write_cone_source('plain_test.v', 'fn test_x() {\n\tassert true\n}\n')
	write_cone_source('broken_test.v', 'import no_such_module\n\nfn test_x() {\n}\n')
	write_cone_source('data.txt', 'data')
	write_cone_source('embed_test.v',
		"fn test_x() {\n\tassert \$embed_file('data.txt').to_string() == 'data'\n}\n")
	write_cone_source('runtime_test.v',
		'fn test_x() {\n\tch := chan int{cap: 1}\n\tch <- 1\n\tx := <-ch\n\tf := fn [x] () int {\n\t\treturn x\n\t}\n\tassert f() == 1\n}\n')
	write_cone_source('${odd_dir}/d/d.v', 'module d\n\npub fn v() int {\n\treturn 1\n}\n')
	write_cone_source('${odd_dir}/d_test.v',
		'import d\n\nfn test_x() {\n\tassert d.v() == 1\n}\n')
	write_cone_source('search_test.v',
		'import outside\n\nfn test_x() {\n\tassert outside.v() == 1\n}\n')
	outside := 'module outside\n\npub fn v() int {\n\treturn 1\n}\n'
	write_cone_source('../vmodules/outside/outside.v', outside)
	write_cone_source('../elsewhere/outside/outside.v', outside)
}

fn testsuite_end() {
	os.rmdir_all(cone_root) or {}
}

fn write_cone_source(path string, text string) {
	full := os.norm_path(os.join_path(cone_project, path))
	os.mkdir_all(os.dir(full)) or { panic(err) }
	os.write_file(full, text) or { panic(err) }
}

fn cone_file(path string) string {
	return os.real_path(os.join_path(cone_project, path))
}

fn run_cone_batch(text string, flags []string) os.Result {
	manifest := os.join_path(cone_root, 'manifest.txt')
	os.write_file(manifest, text) or { panic(err) }
	// The flags come after the manifest: none of them may be lost.
	mut command := [@VEXE, '-print-v-files-manifest', manifest]
	command << flags
	return os.exec(command)
}

fn cone_answer(text string, flags []string) ConeAnswer {
	result := run_cone_batch(text, flags)
	assert result.exit_code == 0, result.output
	lines := result.output.split_into_lines()
	amount := text.split('\n').filter(it.trim_right('\r') != '').len
	assert lines.last() == 'end\t${amount}', result.output
	mut answer := ConeAnswer{}
	mut paths := []string{}
	for line in lines {
		if line.starts_with('file\t') {
			paths << line.all_after_first('\t')
			assert os.real_path(paths.last()) == paths.last()
		} else if line.starts_with('cone\t') {
			parts := line.split('\t')
			answer.cones[parts[1].int()] = parts[2].split(' ').map(paths[it.int() - 1])
		} else if line.starts_with('none\t') {
			parts := line.split_nth('\t', 3)
			answer.reasons[parts[1].int()] = parts[2]
		}
	}
	return answer
}

// assert_covers_exact_cones checks that the batch has a cone for each of `files`, and that
// it lacks nothing of what `-print-v-files` prints for that file with the same flags.
fn assert_covers_exact_cones(files []string, flags []string) ConeAnswer {
	answer := cone_answer(files.join('\n') + '\n', flags)
	assert answer.reasons.len == 0, answer.reasons.str()
	for i, file in files {
		mut command := [@VEXE, '-print-v-files']
		command << flags
		command << file
		exact := os.exec(command)
		assert exact.exit_code == 0, exact.output
		listed := exact.output.split_into_lines().filter(it != '')
		assert listed.len > 50, exact.output
		cone := answer.cones[i + 1]
		missing := listed.filter(os.real_path(it) !in cone)
		assert missing.len == 0, '${file} ${flags}: the batch misses ${missing}'
	}
	return answer
}

fn test_indirect_and_in_module_dependencies_are_in_the_cone() {
	answer := assert_covers_exact_cones([cone_file('indirect_test.v'), cone_file('inside/m_test.v'),
		cone_file('runtime_test.v'), cone_file('embed_test.v'), cone_file('plain_test.v')], [])
	assert cone_file('a/a.v') in answer.cones[1]
	assert cone_file('b/b.v') in answer.cones[1]
	assert cone_file('inside/m.v') in answer.cones[2]
	assert cone_file('b/b.v') in answer.cones[2]
	assert cone_file('b/b.v') !in answer.cones[5]
	for cone in answer.cones.values() {
		mut seen := map[string]bool{}
		for path in cone {
			assert !seen[path], 'duplicate ${path}'
			seen[path] = true
		}
	}
}

// The parser takes blanks, lines and comments between `$` and the name of a compile-time call.
fn test_spaced_compile_time_calls_import_their_runtimes() {
	mut files := []string{}
	mut runtimes := []string{}
	for i, gap in [' ', '\t', '\n\t', '/**/', ' /* a /* b */ */ ', ' // c\n\t'] {
		for call in ["embed_file('data.txt')", "embed_dir('b')", "embed_files('b/*.v')"] {
			name := 'spaced/embed${i}_${call.all_before('(')}_test.v'
			write_cone_source(name, 'const data = \$${gap}${call}\n\nfn test_x() {\n}\n')
			files << cone_file(name)
			runtimes << 'vlib/v/embed_file/embed_file.v'
		}
		name := 'spaced/dbg${i}_test.v'
		write_cone_source(name, 'fn test_x() {\n\t\$${gap}dbg\n}\n')
		files << cone_file(name)
		runtimes << 'vlib/v/debug/debug.v'
	}
	write_cone_source('spaced/data.txt', 'data')
	write_cone_source('spaced/b/b.v', 'module b\n')
	write_cone_source('spaced/page.txt', 'page')
	write_cone_source('spaced/tmpl_test.v',
		"fn test_x() {\n\tassert \$ tmpl('page.txt') != ''\n}\n")
	files << cone_file('spaced/tmpl_test.v')
	runtimes << 'vlib/v/embed_file/embed_file.v'
	write_cone_source('spaced/literal_test.v',
		'const data = embed_file . EmbedFileData{}\n\nfn test_x() {\n}\n')
	files << cone_file('spaced/literal_test.v')
	runtimes << 'vlib/v/embed_file/embed_file.v'
	answer := assert_covers_exact_cones(files, [])
	for i, runtime in runtimes {
		assert os.real_path(os.join_path(@VEXEROOT, runtime)) in answer.cones[i + 1], files[i]
	}
}

// A copy of the rest of the source for each `$` would take gigabytes here, which the memory
// limit of the compiler stops.
fn test_a_source_with_many_dollars_stays_cheap() {
	line := '\tprintln("${'x'.repeat(40)} \$ d \${1}")\n'
	write_cone_source('dollars_test.v',
		"const data = \$embed_file('data.txt')\n\nfn test_x() {\n" + line.repeat(12_000) + '}\n')
	answer := cone_answer(cone_file('dollars_test.v'), ['-memory-limit', '1024'])
	assert answer.reasons.len == 0
	assert answer.cones[1].any(it.ends_with(os.join_path('embed_file', 'embed_file.v')))
}

fn test_every_branch_counts_but_no_comment_or_string() {
	answer := assert_covers_exact_cones([cone_file('branches_test.v'), cone_file('text_test.v')], [])
	assert cone_file('a/a.v') in answer.cones[1]
	assert cone_file('b/b.v') in answer.cones[1]
	assert cone_file('c/c.v') in answer.cones[1]
	assert cone_file('a/a.v') !in answer.cones[2]
	assert cone_file('c/c.v') in answer.cones[2]
}

// Without its flag, such an import is no reason to refuse the cone of every importer.
fn test_an_unresolvable_import_only_counts_when_its_flag_is_defined() {
	write_cone_source('optional/optional.v',
		'module optional\n\n\$if some_flag ? {\n\timport no_such_module\n} \$else {\n\timport c\n}\n')
	write_cone_source('optional_test.v',
		'import optional as _\n\n\$if other_flag ? {\n\timport a\n}\n\nfn test_x() {\n}\n')
	write_cone_source('needed_test.v',
		'\$if some_flag ? {\n\timport c\n} \$else {\n\timport no_such_module\n}\n\nfn test_x() {\n}\n')
	write_cone_source('both_test.v',
		'\$if some_flag ? {\n\timport no_such_module\n}\n\nimport no_such_module\n\nfn test_x() {\n}\n')
	optional := cone_file('optional_test.v')
	answer := assert_covers_exact_cones([optional], [])
	assert cone_file('c/c.v') in answer.cones[1]
	assert cone_file('a/a.v') in answer.cones[1]
	assert cone_answer(optional, ['-d', 'some_flag']).reasons.len == 1
	for name in ['needed_test.v', 'both_test.v'] {
		assert cone_answer(cone_file(name), []).reasons.len == 1, name
	}
}

fn test_flags_after_the_manifest_select_sources() {
	file := cone_file('indirect_test.v')
	extra := cone_file('b/b_d_extra.v')
	windows := cone_file('b/b_windows.v')
	plain := assert_covers_exact_cones([file], [])
	assert extra !in plain.cones[1]
	defined := assert_covers_exact_cones([file, cone_file('branches_test.v')],
		['-d', 'extra', '-d', 'some_flag'])
	assert extra in defined.cones[1]
	other_os := assert_covers_exact_cones([file], ['-os', 'windows'])
	assert windows in other_os.cones[1]
	assert_covers_exact_cones([file], ['-b', 'c', '-gc', 'none', '-check-overflow'])
}

fn test_module_search_paths_are_those_of_the_resolver() {
	file := cone_file('search_test.v')
	old := os.getenv('VMODULES')
	defer {
		os.setenv('VMODULES', old, true)
		if old == '' {
			os.unsetenv('VMODULES')
		}
	}
	os.setenv('VMODULES', os.join_path(cone_root, 'vmodules'), true)
	installed := assert_covers_exact_cones([file], [])
	assert cone_file('../vmodules/outside/outside.v') in installed.cones[1]
	elsewhere := os.join_path(cone_root, 'elsewhere')
	searched := assert_covers_exact_cones([file], ['-path', '${elsewhere}|@vlib'])
	assert cone_file('../elsewhere/outside/outside.v') in searched.cones[1]
	assert cone_file('../vmodules/outside/outside.v') !in searched.cones[1]
}

fn test_relative_symlinked_and_odd_paths() {
	old := os.getwd()
	defer {
		os.chdir(old) or {}
	}
	os.chdir(cone_project)!
	relative := assert_covers_exact_cones(['indirect_test.v', os.join_path('inside', 'm_test.v'),
		'./${odd_dir}/d_test.v'], [])
	assert cone_file('b/b.v') in relative.cones[1]
	assert cone_file('inside/m.v') in relative.cones[2]
	assert cone_file('${odd_dir}/d/d.v') in relative.cones[3]
	link := os.join_path(cone_root, 'linked')
	os.symlink(cone_project, link) or { return }
	linked := assert_covers_exact_cones([os.join_path(link, 'indirect_test.v')], [])
	assert cone_file('b/b.v') in linked.cones[1]
}

fn test_an_input_without_an_answer_spoils_no_other() {
	good := cone_file('indirect_test.v')
	missing := os.join_path(cone_project, 'missing_test.v')
	text := '\r\n${missing}\r\n${cone_file('broken_test.v')}\r\n\r\n${good}\r\n${cone_project}\r\n${good}\r\n${cone_file('a/a.v')}'
	answer := cone_answer(text, [])
	assert answer.reasons.len == 4, answer.reasons.str()
	assert answer.reasons[3].contains('no_such_module'), answer.reasons.str()
	for line in [2, 6, 8] {
		assert answer.reasons[line] != '', answer.reasons.str()
	}
	assert answer.cones.len == 2
	assert cone_file('b/b.v') in answer.cones[5]
	assert answer.cones[5].len == answer.cones[7].len
}

fn test_manifests_without_usable_inputs() {
	assert run_cone_batch('', []).output.trim_space() == 'end\t0'
	answer := cone_answer(os.join_path(cone_root, 'nothing_test.v'), [])
	assert answer.cones.len == 0
	assert answer.reasons.len == 1
	unreadable := os.exec([@VEXE, '-print-v-files-manifest', os.join_path(cone_root, 'none.txt')])
	assert unreadable.exit_code != 0
	assert unreadable.output.contains('cannot read'), unreadable.output
	// What the batch does not model is refused instead of answered.
	traced := run_cone_batch(cone_file('indirect_test.v'), ['-trace-calls'])
	assert traced.exit_code != 0, traced.output
	assert !traced.output.contains('cone\t'), traced.output
}

fn test_cones_of_repository_tests() {
	files := [
		'vlib/builtin/string_test.v',
		'vlib/crypto/sha256/sha256_test.v',
		'vlib/encoding/csv/reader_and_writer_test.v',
		'vlib/net/http/http_test.v',
		'vlib/orm/orm_test.v',
		'vlib/sync/channel_close_test.v',
		'vlib/db/sqlite/sqlite_test.v',
		'vlib/v/tests/consts/const_embed_test.v',
		'vlib/veb/tests/veb_test.v',
		'vlib/context/lifecycle_test.v',
	].map(os.join_path(@VEXEROOT, it))
	assert_covers_exact_cones(files, [])
}

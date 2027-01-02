module find

import io
import os

struct ChunkSink {
mut:
	chunks []string
}

fn (mut s ChunkSink) write(buf []u8) !int {
	s.chunks << buf.bytestr()
	return buf.len
}

fn temp_root(name string) !string {
	dir := os.join_path(os.temp_dir(), 'v_find_test_${os.getpid()}_${name}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	return dir
}

fn put_file(root string, rel string, content string) ! {
	full := os.join_path(root, rel.replace('/', os.path_separator))
	os.mkdir_all(os.dir(full))!
	os.write_file(full, content)!
}

fn put_dir(root string, rel string) ! {
	os.mkdir_all(os.join_path(root, rel.replace('/', os.path_separator)))!
}

fn collect_paths(root string, opts Options) ![]string {
	mut out := []string{}
	mut out_ref := &out
	walk(root, opts, fn [mut out_ref] (e Entry) ! {
		*out_ref << e.path
	})!
	return out
}

fn collect_contents(root string, opts Options, needle string) ![]string {
	mut out := []string{}
	mut out_ref := &out
	walk(root, opts, fn [root, needle, mut out_ref] (e Entry) ! {
		if e.is_dir {
			return
		}
		data := os.read_file(os.join_path(root, e.path.replace('/', os.path_separator))) or {
			return
		}
		if data.contains(needle) {
			*out_ref << e.path
		}
	})!
	return out
}

// The expected values are the answers of `git check-ignore` for the same patterns.
fn test_ignore_rules_double_star_before_other_text_stays_in_its_directory() {
	for pattern in ['/logs/**.log', 'logs/**.log', 'logs/**[g]', 'logs/a**.log', 'logs/*.log'] {
		rules := parse_ignore(pattern)
		assert rules.ignored('logs/a.log', false), pattern
		assert !rules.ignored('logs/old/a.log', false), pattern
	}
	deep := parse_ignore('logs/**/*.log\ncache/**\n**/tmp/x')
	for path in ['logs/a.log', 'logs/old/a.log', 'logs/old/b/a.log', 'cache/a', 'cache/a/b', 'tmp/x',
		'a/b/tmp/x'] {
		assert deep.ignored(path, false), path
	}
}

// The expected values are the answers of `git check-ignore` for the same patterns.
fn test_ignore_rules_star_runs_cross_directories_only_where_git_allows() {
	for pattern, paths in {
		'a/?**/b':  ['a/xb/b']
		'a**/b':    ['a/x/b', 'a/x/y/b']
		'a/****/b': ['a/b', 'a/x/b', 'a/x/y/b']
		'***/b':    ['b', 'a/x/b']
		'/logs/*g': ['logs/a.log']
		'*~':       ['a~', 'a/b~']
	} {
		rules := parse_ignore(pattern)
		for path in paths {
			assert rules.ignored(path, false), '${pattern} ${path}'
		}
	}
	for pattern, paths in {
		'a/?**/b':   ['a/x/y/b', 'a/bb']
		'?**/b':     ['a/x/y/b']
		'*x**/b':    ['axb/c']
		'**/a**/b':  ['a/x/y/b']
		'?***/?b':   ['axb/c']
		'a/\\***/b': ['a/*x/y/b']
		'x**\n!xy':  ['xy/a.log']
		'/logs/*g':  ['logs/e.txt']
		'*~':        ['main.v']
	} {
		rules := parse_ignore(pattern)
		for path in paths {
			assert !rules.ignored(path, false), '${pattern} ${path}'
		}
	}
}

fn test_ignore_rules_glob_negation_anchored_dir_only() {
	rules := parse_ignore('
		# comment

		*.log
		!important.log
		/root_only.txt
		build/
		docs/**/tmp/
		file?.txt
		.[a-c].txt
		[!0-9].dat
		\\#hash.txt
		\\!bang.txt
	')
	assert rules.ignored('a.log', false)
	assert rules.ignored('sub/a.log', false)
	assert !rules.ignored('important.log', false)
	assert !rules.ignored('sub/important.log', false)
	assert rules.ignored('root_only.txt', false)
	assert !rules.ignored('sub/root_only.txt', false)
	assert rules.ignored('build', true)
	assert !rules.ignored('build', false)
	assert rules.ignored('sub/build', true)
	assert rules.ignored('docs/tmp', true)
	assert rules.ignored('docs/a/tmp', true)
	assert rules.ignored('docs/a/b/tmp', true)
	assert !rules.ignored('docs/a/tmp2', true)
	assert rules.ignored('file1.txt', false)
	assert !rules.ignored('file12.txt', false)
	assert !rules.ignored('file/.txt', false)
	assert rules.ignored('.a.txt', false)
	assert rules.ignored('.c.txt', false)
	assert !rules.ignored('.d.txt', false)
	assert rules.ignored('x.dat', false)
	assert !rules.ignored('7.dat', false)
	assert rules.ignored('#hash.txt', false)
	assert rules.ignored('!bang.txt', false)
	assert !rules.ignored('plain.txt', false)
	// Later rules override earlier ones.
	override := parse_ignore('*.tmp\n!keep.tmp\n*.tmp\n')
	assert override.ignored('keep.tmp', false)
	// Windows-style separators are normalized.
	assert rules.ignored('sub\\a.log', false)
}

fn test_ignore_git_default_and_override() {
	mut rules := parse_ignore('')
	rules.ignore_git = true
	assert rules.ignored('.git', true)
	assert rules.ignored('sub/.git', true)
	assert !rules.ignored('.git/config', false)
	assert !rules.ignored('gitignore', false)
	mut overridden := parse_ignore('!.git/\n')
	overridden.ignore_git = true
	assert !overridden.ignored('.git', true)
}

fn test_load_ignore_file() {
	root := temp_root('ignore_file')!
	defer {
		os.rmdir_all(root) or {}
	}
	put_file(root, '.myignore', '# note\n*.obj\n!keep.obj\n')!
	rules := load_ignore_file(os.join_path(root, '.myignore'))!
	assert rules.ignored('a.obj', false)
	assert !rules.ignored('keep.obj', false)
	assert !rules.ignored('a.txt', false)
}

fn build_sample_tree(root string) ! {
	put_file(root, 'b.txt', 'needle')!
	put_file(root, 'a.txt', 'other')!
	put_file(root, 'important.log', 'needle')!
	put_file(root, 'skip.log', 'needle')!
	put_file(root, 'build/junk.txt', 'needle')!
	put_file(root, 'dir_a/x.v', 'needle')!
	put_file(root, 'dir_a/nested/deep.txt', 'other')!
	put_file(root, 'dir_b/a.txt', 'other')!
	put_file(root, 'dir_b/c.md', 'needle')!
}

fn test_walk_deterministic_order_and_options() {
	root := temp_root('walk_options')!
	defer {
		os.rmdir_all(root) or {}
	}
	build_sample_tree(root)!

	all := collect_paths(root, Options{})!
	expected := [
		'a.txt',
		'b.txt',
		'build/junk.txt',
		'dir_a/nested/deep.txt',
		'dir_a/x.v',
		'dir_b/a.txt',
		'dir_b/c.md',
		'important.log',
		'skip.log',
	]
	assert all == expected
	// Order is deterministic across runs.
	assert collect_paths(root, Options{})! == expected

	with_dirs := collect_paths(root, Options{ include_dirs: true })!
	assert with_dirs == [
		'a.txt',
		'b.txt',
		'build',
		'build/junk.txt',
		'dir_a',
		'dir_a/nested',
		'dir_a/nested/deep.txt',
		'dir_a/x.v',
		'dir_b',
		'dir_b/a.txt',
		'dir_b/c.md',
		'important.log',
		'skip.log',
	]

	txt_only := collect_paths(root, Options{ extensions: ['.txt'] })!
	assert txt_only == ['a.txt', 'b.txt', 'build/junk.txt', 'dir_a/nested/deep.txt', 'dir_b/a.txt']

	depth1 := collect_paths(root, Options{ max_depth: 1, include_dirs: true })!
	assert depth1 == ['a.txt', 'b.txt', 'build', 'dir_a', 'dir_b', 'important.log', 'skip.log']

	depth2 := collect_paths(root, Options{ max_depth: 2 })!
	assert depth2 == [
		'a.txt',
		'b.txt',
		'build/junk.txt',
		'dir_a/x.v',
		'dir_b/a.txt',
		'dir_b/c.md',
		'important.log',
		'skip.log',
	]

	// Entry.size is the file size for files and 0 for directories.
	mut sizes := map[string]i64{}
	sizes_ref := &sizes
	walk(root, Options{ include_dirs: true }, fn [sizes_ref] (e Entry) ! {
		(*sizes_ref)[e.path] = e.size
	})!
	assert sizes['b.txt'] == 'needle'.len
	assert sizes['dir_a'] == 0
	assert sizes['important.log'] == 'needle'.len
}

fn test_walk_rejects_invalid_root() {
	mut err_msg := ''
	walk('', Options{}, fn (e Entry) ! {}) or { err_msg = err.msg() }
	assert err_msg.contains('root must not be empty')
}

fn test_shared_rules_reused_for_find_and_grep() {
	root := temp_root('shared_rules')!
	defer {
		os.rmdir_all(root) or {}
	}
	build_sample_tree(root)!
	put_dir(root, '.git')!
	put_file(root, '.git/config', 'needle')!
	put_file(root, '.git/objects/pack', 'needle')!

	mut rules := parse_ignore('*.log\n!important.log\nbuild/\n')
	rules.ignore_git = true

	// Find-like consumer: emit paths.
	found := collect_paths(root, Options{ rules: &rules })!
	// Grep-like consumer: read files and emit matches.
	matched := collect_contents(root, Options{ rules: &rules }, 'needle')!
	assert matched == ['b.txt', 'dir_a/x.v', 'dir_b/c.md', 'important.log']
	for path in matched {
		assert found.contains(path)
	}
	assert !found.contains('skip.log')
	assert !found.contains('build/junk.txt')
	assert found.contains('important.log')
	assert found.contains('dir_a/x.v')
	assert !found.contains('.git/config')
	assert !found.contains('.git/objects/pack')
}

fn make_dir_link(dest string, link string) ! {
	os.symlink(dest, link) or {
		$if windows {
			res := os.exec(['cmd', '/c', 'mklink', '/J', link, dest])
			if res.exit_code == 0 && os.is_link(link) {
				return
			}
			return error('cannot create directory link: ${res.output}')
		} $else {
			return err
		}
	}
}

fn test_symlink_non_descent_and_confinement() {
	root := temp_root('symlinks')!
	defer {
		os.rmdir_all(root) or {}
	}
	outside := temp_root('symlinks_outside')!
	defer {
		os.rmdir_all(outside) or {}
	}
	put_file(root, 'keep.txt', 'ok')!
	put_file(root, 'hidden/target/in.txt', 'ok')!
	put_file(outside, 'secret.txt', 'ok')!
	rules := parse_ignore('hidden/\n')

	link_dir := os.join_path(root, 'to_outside')
	link_inner := os.join_path(root, 'to_hidden')
	link_loop := os.join_path(root, 'to_root')
	link_file := os.join_path(root, 'to_file')
	defer {
		for link in [link_dir, link_inner, link_loop] {
			if os.is_link(link) {
				os.rmdir(link) or {}
			}
		}
	}
	make_dir_link(outside, link_dir) or {
		eprintln('skipped symlink tests: cannot create directory link: ${err}')
		return
	}
	make_dir_link(os.join_path(root, 'hidden', 'target'), link_inner)!
	make_dir_link(root, link_loop)!
	mut has_file_link := true
	os.symlink(os.join_path(root, 'keep.txt'), link_file) or { has_file_link = false }

	// Default: symlinks are reported but never descended into.
	paths := collect_paths(root, Options{ rules: &rules })!
	assert paths.contains('to_outside')
	assert paths.contains('to_hidden')
	assert paths.contains('to_root')
	assert !paths.contains('to_outside/secret.txt')
	assert !paths.contains('to_hidden/in.txt')
	assert !paths.contains('to_root/keep.txt')
	if has_file_link {
		assert paths.contains('to_file')
	} else {
		eprintln('skipped file symlink assertion: cannot create file symlink')
	}

	// When following symlinks, descent stays confined to root and avoids cycles.
	followed := collect_paths(root, Options{ follow_symlinks: true, rules: &rules })!
	assert followed.contains('to_hidden/in.txt')
	assert !followed.contains('hidden/target/in.txt')
	assert !followed.contains('to_outside/secret.txt')
	assert !followed.contains('to_root/keep.txt')
	assert followed.filter(it == 'keep.txt').len == 1
}

fn test_visitor_error_propagates() {
	root := temp_root('visitor_error')!
	defer {
		os.rmdir_all(root) or {}
	}
	put_file(root, 'a.txt', 'x')!
	put_file(root, 'b.txt', 'x')!
	mut seen := []string{}
	mut seen_ref := &seen
	mut got_err := ''
	walk(root, Options{}, fn [mut seen_ref] (e Entry) ! {
		*seen_ref << e.path
		if e.path == 'a.txt' {
			return error('stop here')
		}
	}) or { got_err = err.msg() }
	assert got_err == 'stop here'
	assert seen == ['a.txt']
}

fn test_chunk_writer_bounded_complete_records() {
	mut sink := ChunkSink{}
	mut c := new_chunk_writer(mut io.Writer(&sink), 10)
	c.write_record('ab')!
	c.write_record('cde')!
	c.write_record('fghi')!
	assert sink.chunks.len == 0
	c.write_record('jkl')!
	c.flush()!
	assert sink.chunks == ['abcdefghi', 'jkl']
	for chunk in sink.chunks {
		assert chunk.len <= 10
	}
	assert sink.chunks.join('') == 'abcdefghijkl'

	// An exact-fit record is complete on its own.
	mut exact_sink := ChunkSink{}
	mut exact := new_chunk_writer(mut io.Writer(&exact_sink), 4)
	exact.write_record('abcd')!
	assert exact_sink.chunks.len == 0
	exact.flush()!
	assert exact_sink.chunks == ['abcd']
	exact.write_record('ef')!
	exact.flush()!
	assert exact_sink.chunks == ['abcd', 'ef']

	// Oversized records are rejected instead of split; the writer stays usable.
	mut sink2 := ChunkSink{}
	mut big := new_chunk_writer(mut io.Writer(&sink2), 4)
	mut big_err := ''
	big.write_record('abcde') or { big_err = err.msg() }
	assert big_err.contains('exceeds chunk limit')
	big.write_record('a')!
	big.flush()!
	assert sink2.chunks == ['a']
	mut invalid_sink := ChunkSink{}
	mut invalid := new_chunk_writer(mut io.Writer(&invalid_sink), 0)
	mut invalid_err := ''
	invalid.write_record('a') or { invalid_err = err.msg() }
	assert invalid_err.contains('must be positive')
}

fn test_chunk_writer_streams_walk_results() {
	root := temp_root('chunk_stream')!
	defer {
		os.rmdir_all(root) or {}
	}
	for i := 0; i < 12; i++ {
		put_file(root, 'f${i:02}.txt', 'x')!
	}
	mut sink := ChunkSink{}
	mut c := new_chunk_writer(mut io.Writer(&sink), 20)
	c_ref := &c
	walk(root, Options{}, fn [c_ref] (e Entry) ! {
		return c_ref.write_record('${e.path}\n')
	})!
	c.flush()!
	// 12 records of 7 bytes each: total 84 bytes, at least 5 bounded chunks.
	assert sink.chunks.len >= 5
	mut joined := ''
	for chunk in sink.chunks {
		assert chunk.len <= 20
		assert chunk.ends_with('\n')
		joined += chunk
	}
	assert joined.split('\n').filter(it != '').len == 12
}

fn test_walk_recognizes_children_of_the_filesystem_root() {
	$if !windows {
		assert is_within('/', '/tmp')
		assert !is_within('/tmp', '/tmp2')
	}
}

struct FailingChunkSink {
mut:
	writes int
	short  bool
}

fn (mut s FailingChunkSink) write(buf []u8) !int {
	s.writes++
	if s.short {
		return buf.len - 1
	}
	return error('sink unavailable')
}

fn test_chunk_writer_does_not_silently_resume_after_failed_flush() ! {
	for short in [true, false] {
		mut sink := FailingChunkSink{
			short: short
		}
		mut writer := new_chunk_writer(mut io.Writer(&sink), 10)
		writer.write_record('abc')!
		mut failures := 0
		writer.flush() or { failures++ }
		writer.flush() or { failures++ }
		writer.write_record('def') or { failures++ }
		assert failures == 3
		assert sink.writes == 1
	}
}

fn test_ignore_class_stays_inside_a_path_segment() {
	rules := parse_ignore('a[!x]b')
	assert rules.ignored('acb', false)
	assert !rules.ignored('a/b', false)
}

fn test_ignore_patterns_are_bounded() {
	// Oversized patterns and too many rules are ignored rather than compiled.
	long := 'a'.repeat(4096)
	long_rules := parse_ignore('${long}\n')
	assert !long_rules.ignored(long, false)
	many_rules := parse_ignore('*.log\n'.repeat(5000))
	assert many_rules.rules.len <= 4096

	root := temp_root('ignore_limit')!
	defer {
		os.rmdir_all(root) or {}
	}
	big := os.join_path(root, '.bigignore')
	os.write_file(big, '*.log\n'.repeat(100000))!
	load_ignore_file(big) or {
		assert err.msg().contains('ignore')
		return
	}
	assert false, 'load_ignore_file must reject an oversized ignore file'
}

fn test_ignore_glob_match_depth_and_steps_are_bounded() {
	mut budget := &GlobBudget{ steps: max_glob_steps }
	assert !glob_match_depth([`*`, `*`, `/`], [`a`, `/`, `b`], max_glob_depth, mut budget)

	// Many `**/` segments must terminate quickly instead of backtracking exponentially.
	pat := ('**/'.repeat(100) + 'never').runes()
	txt := ('a/'.repeat(60) + 'b').runes()
	assert !glob_match(pat, txt)
}

fn test_walk_preserves_literal_backslashes() ! {
	$if windows {
		return
	}
	root := temp_root('backslash')!
	defer { os.rmdir(root) or {} }
	dir := root + '/a\\b'
	os.mkdir(dir)!
	defer { os.rmdir(dir) or {} }
	file := dir + '/c\\d.txt'
	os.write_file(file, 'ok')!
	defer { os.rm(file) or {} }
	rules := parse_ignore('/a/b/')
	assert collect_paths(root, rules: &rules)! == ['a\\b/c\\d.txt']
}

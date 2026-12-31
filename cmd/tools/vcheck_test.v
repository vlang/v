import os

// Avoid optimizing the checker for short-lived test fixtures.
const check_md_args = [@VEXE, '-no-prod-options', 'check-md', '-hide-warnings', '-silent']
const git_exe = os.find_abs_path_of_executable('git') or { '' }

fn test_check_md_respects_vcheckignore() {
	if git_exe == '' {
		eprintln('git is required for this test; skipping')
		return
	}
	original_wd := os.getwd()
	mut repo_dir := os.join_path(os.vtmp_dir(), 'vcheckignore_test_${os.getpid()}')
	os.rmdir_all(repo_dir) or {}
	os.mkdir_all(repo_dir)!
	defer {
		os.chdir(original_wd) or {}
		os.rmdir_all(repo_dir) or {}
	}
	os.exec_or_exit([git_exe, 'init', repo_dir])

	write_text_file(os.join_path(repo_dir, 'README.md'), '# Root\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'cwd_skip.md'), '# CWD skip\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'skip.md'), '# Skip me\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'sub', 'skip2.md'), '# Skip me too\n')!
	write_text_file(os.join_path(repo_dir, 'notes', 'keep2.md'), '# Keep 2\n')!

	write_text_file(os.join_path(repo_dir, '.vcheckignore'), 'docs/skip.md\ndocs/sub/*.md\n')!
	write_text_file(os.join_path(repo_dir, 'docs', '.vcheckignore'), 'cwd_skip.md\n')!

	root_res := run_in_dir(repo_dir, ['.'], true)!
	assert root_res.exit_code == 0, root_res.output
	assert root_res.output.contains('SKIP: docs/cwd_skip.md'), root_res.output
	assert root_res.output.contains('SKIP: docs/skip.md'), root_res.output
	assert root_res.output.contains('SKIP: docs/sub/skip2.md'), root_res.output
	assert root_res.output.contains('from docs/.vcheckignore: cwd_skip.md'), root_res.output
	assert root_res.output.contains('from .vcheckignore: docs/skip.md'), root_res.output
	assert root_res.output.contains('from .vcheckignore: docs/sub/*.md'), root_res.output
	assert root_res.output.contains('> Found: 2 .md files.'), root_res.output
	assert root_res.output.contains('Skipped by .vcheckignore: 3.'), root_res.output
	assert root_res.output.contains('Checked .md files: 2 |'), root_res.output
	root_non_verbose_res := run_in_dir(repo_dir, ['.'], false)!
	assert root_non_verbose_res.exit_code == 0, root_non_verbose_res.output
	assert !root_non_verbose_res.output.contains('SKIP:'), root_non_verbose_res.output

	docs_res := run_in_dir(os.join_path(repo_dir, 'docs'), ['.'], true)!
	assert docs_res.exit_code == 0, docs_res.output
	assert docs_res.output.contains('SKIP: docs/cwd_skip.md'), docs_res.output
	assert docs_res.output.contains('SKIP: docs/skip.md'), docs_res.output
	assert docs_res.output.contains('SKIP: docs/sub/skip2.md'), docs_res.output
	assert docs_res.output.contains('from docs/.vcheckignore: cwd_skip.md'), docs_res.output
	assert docs_res.output.contains('> Found: 0 .md files.'), docs_res.output
	assert docs_res.output.contains('Skipped by .vcheckignore: 3.'), docs_res.output
	assert docs_res.output.contains('Checked .md files: 0 |'), docs_res.output

	sub_res := run_in_dir(os.join_path(repo_dir, 'docs', 'sub'), ['.'], true)!
	assert sub_res.exit_code == 0, sub_res.output
	assert sub_res.output.contains('SKIP: docs/sub/skip2.md'), sub_res.output
	assert !sub_res.output.contains('SKIP: docs/cwd_skip.md'), sub_res.output
	assert sub_res.output.contains('from .vcheckignore: docs/sub/*.md'), sub_res.output
	assert sub_res.output.contains('> Found: 0 .md files.'), sub_res.output
	assert sub_res.output.contains('Skipped by .vcheckignore: 1.'), sub_res.output
	assert sub_res.output.contains('Checked .md files: 0 |'), sub_res.output
}

fn test_check_md_respects_vcheckignore_glob_in_scanned_dir() {
	if git_exe == '' {
		eprintln('git is required for this test; skipping')
		return
	}
	original_wd := os.getwd()
	repo_dir := os.join_path(os.vtmp_dir(), 'vcheckignore_glob_${os.getpid()}')
	os.rmdir_all(repo_dir) or {}
	os.mkdir_all(repo_dir)!
	defer {
		os.chdir(original_wd) or {}
		os.rmdir_all(repo_dir) or {}
	}
	os.exec_or_exit([git_exe, 'init', repo_dir])

	write_text_file(os.join_path(repo_dir, 'doc', 'plans', 'ignored1.md'), '# ignored\n')!
	write_text_file(os.join_path(repo_dir, 'doc', 'plans', 'ignored2.md'), '# ignored\n')!
	write_text_file(os.join_path(repo_dir, 'doc', 'plans', 'ignored3.md'), '# ignored\n')!
	write_text_file(os.join_path(repo_dir, 'doc', 'plans', 'keep1.md'), '# keep\n')!
	write_text_file(os.join_path(repo_dir, 'doc', 'plans', 'keep2.md'), '# keep\n')!
	write_text_file(os.join_path(repo_dir, 'doc', 'plans', 'keep3.md'), '# keep\n')!
	write_text_file(os.join_path(repo_dir, 'doc', 'plans', '.vcheckignore'), 'ignored*.md\n')!

	res := run_in_dir(repo_dir, ['doc/plans'], true)!
	assert res.exit_code == 0, res.output
	assert res.output.contains('SKIP: doc/plans/ignored1.md'), res.output
	assert res.output.contains('SKIP: doc/plans/ignored2.md'), res.output
	assert res.output.contains('SKIP: doc/plans/ignored3.md'), res.output
	assert res.output.contains('from doc/plans/.vcheckignore: ignored*.md'), res.output
	assert res.output.contains('> Found: 3 .md files.'), res.output
	assert res.output.contains('Skipped by .vcheckignore: 3.'), res.output
	assert res.output.contains('Checked .md files: 3 |'), res.output
}

fn test_check_md_respects_vcheckignore_anchored_pattern() {
	if git_exe == '' {
		eprintln('git is required for this test; skipping')
		return
	}
	original_wd := os.getwd()
	repo_dir := os.join_path(os.vtmp_dir(), 'vcheckignore_anchored_${os.getpid()}')
	os.rmdir_all(repo_dir) or {}
	os.mkdir_all(repo_dir)!
	defer {
		os.chdir(original_wd) or {}
		os.rmdir_all(repo_dir) or {}
	}
	os.exec_or_exit([git_exe, 'init', repo_dir])

	write_text_file(os.join_path(repo_dir, 'docs', 'root_only.md'), '# ignored by /root_only.md\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'sub', 'root_only.md'), '# should be kept\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'keep.md'), '# keep\n')!
	write_text_file(os.join_path(repo_dir, 'docs', '.vcheckignore'), '/root_only.md\n')!

	res :=
		run_in_dir(repo_dir, ['docs'], true)!
	assert res.exit_code == 0, res.output
	assert res.output.contains('SKIP: docs/root_only.md'), res.output
	assert res.output.contains('from docs/.vcheckignore: /root_only.md'), res.output
	assert !res.output.contains('SKIP: docs/sub/root_only.md'), res.output
	assert res.output.contains('> Found: 2 .md files.'), res.output
	assert res.output.contains('Skipped by .vcheckignore: 1.'), res.output
	assert res.output.contains('Checked .md files: 2 |'), res.output
}

fn test_check_md_respects_vcheckignore_anchored_directory_pattern() {
	if git_exe == '' {
		eprintln('git is required for this test; skipping')
		return
	}
	original_wd := os.getwd()
	repo_dir := os.join_path(os.vtmp_dir(), 'vcheckignore_anchored_dir_${os.getpid()}')
	os.rmdir_all(repo_dir) or {}
	os.mkdir_all(repo_dir)!
	defer {
		os.chdir(original_wd) or {}
		os.rmdir_all(repo_dir) or {}
	}
	os.exec_or_exit([git_exe, 'init', repo_dir])

	write_text_file(os.join_path(repo_dir, 'docs', 'sub', 'ignored.md'), '# ignored by /sub/\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'nested', 'sub', 'keep.md'), '# kept\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'keep.md'), '# keep\n')!
	write_text_file(os.join_path(repo_dir, 'docs', '.vcheckignore'), '/sub/\n')!

	res :=
		run_in_dir(repo_dir, ['docs'], true)!
	assert res.exit_code == 0, res.output
	assert res.output.contains('SKIP: docs/sub/ignored.md'), res.output
	assert res.output.contains('from docs/.vcheckignore: /sub/'), res.output
	assert !res.output.contains('SKIP: docs/nested/sub/keep.md'), res.output
	assert res.output.contains('> Found: 2 .md files.'), res.output
	assert res.output.contains('Skipped by .vcheckignore: 1.'), res.output
	assert res.output.contains('Checked .md files: 2 |'), res.output
}

fn test_check_md_respects_vcheckignore_non_anchored_directory_pattern() {
	if git_exe == '' {
		eprintln('git is required for this test; skipping')
		return
	}
	original_wd := os.getwd()
	repo_dir := os.join_path(os.vtmp_dir(), 'vcheckignore_non_anchored_dir_${os.getpid()}')
	os.rmdir_all(repo_dir) or {}
	os.mkdir_all(repo_dir)!
	defer {
		os.chdir(original_wd) or {}
		os.rmdir_all(repo_dir) or {}
	}
	os.exec_or_exit([git_exe, 'init', repo_dir])

	write_text_file(os.join_path(repo_dir, 'docs', 'sub', 'ignored1.md'), '# ignored 1\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'nested', 'sub', 'ignored2.md'), '# ignored 2\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'keep.md'), '# keep\n')!
	write_text_file(os.join_path(repo_dir, 'docs', '.vcheckignore'), 'sub/\n')!

	res :=
		run_in_dir(repo_dir, ['docs'], true)!
	assert res.exit_code == 0, res.output
	assert res.output.contains('SKIP: docs/sub/ignored1.md'), res.output
	assert res.output.contains('SKIP: docs/nested/sub/ignored2.md'), res.output
	assert res.output.contains('from docs/.vcheckignore: sub/'), res.output
	assert res.output.contains('> Found: 1 .md files.'), res.output
	assert res.output.contains('Skipped by .vcheckignore: 2.'), res.output
	assert res.output.contains('Checked .md files: 1 |'), res.output
}

fn test_check_md_respects_vcheckignore_anchored_directory_glob_pattern() {
	if git_exe == '' {
		eprintln('git is required for this test; skipping')
		return
	}
	original_wd := os.getwd()
	repo_dir := os.join_path(os.vtmp_dir(), 'vcheckignore_anchored_dir_glob_${os.getpid()}')
	os.rmdir_all(repo_dir) or {}
	os.mkdir_all(repo_dir)!
	defer {
		os.chdir(original_wd) or {}
		os.rmdir_all(repo_dir) or {}
	}
	os.exec_or_exit([git_exe, 'init', repo_dir])

	write_text_file(os.join_path(repo_dir, 'docs-a', 'sub', 'ignored1.md'), '# ignored 1\n')!
	write_text_file(os.join_path(repo_dir, 'docs-b', 'sub', 'ignored2.md'), '# ignored 2\n')!
	write_text_file(os.join_path(repo_dir, 'other', 'keep.md'), '# keep\n')!
	write_text_file(os.join_path(repo_dir, '.vcheckignore'), '/docs-*/\n')!

	res := run_in_dir(repo_dir, ['.'], true)!
	assert res.exit_code == 0, res.output
	assert res.output.contains('SKIP: docs-a/sub/ignored1.md'), res.output
	assert res.output.contains('SKIP: docs-b/sub/ignored2.md'), res.output
	assert res.output.contains('from .vcheckignore: /docs-*/'), res.output
	assert !res.output.contains('SKIP: other/keep.md'), res.output
	assert res.output.contains('> Found: 1 .md files.'), res.output
	assert res.output.contains('Skipped by .vcheckignore: 2.'), res.output
	assert res.output.contains('Checked .md files: 1 |'), res.output
}

fn test_check_md_respects_vcheckignore_comments_and_blank_lines() {
	if git_exe == '' {
		eprintln('git is required for this test; skipping')
		return
	}
	original_wd := os.getwd()
	repo_dir := os.join_path(os.vtmp_dir(), 'vcheckignore_comments_${os.getpid()}')
	os.rmdir_all(repo_dir) or {}
	os.mkdir_all(repo_dir)!
	defer {
		os.chdir(original_wd) or {}
		os.rmdir_all(repo_dir) or {}
	}
	os.exec_or_exit([git_exe, 'init', repo_dir])

	write_text_file(os.join_path(repo_dir, 'docs', 'ignored.md'), '# ignored\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'ignored2.md'), '# ignored2\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'keep.md'), '# keep\n')!
	write_text_file(os.join_path(repo_dir, 'docs', '.vcheckignore'), '# comment\n\nignored.md # inline comment\nignored2.md\n')!

	res :=
		run_in_dir(repo_dir, ['docs'], true)!
	assert res.exit_code == 0, res.output
	assert res.output.contains('SKIP: docs/ignored.md'), res.output
	assert res.output.contains('SKIP: docs/ignored2.md'), res.output
	assert res.output.contains('from docs/.vcheckignore: ignored.md'), res.output
	assert res.output.contains('from docs/.vcheckignore: ignored2.md'), res.output
	assert !res.output.contains('SKIP: docs/keep.md'), res.output
	assert res.output.contains('> Found: 1 .md files.'), res.output
	assert res.output.contains('Skipped by .vcheckignore: 2.'), res.output
	assert res.output.contains('Checked .md files: 1 |'), res.output
}

fn test_check_md_file_argument_does_not_use_vcheckignore_directory_filtering() {
	if git_exe == '' {
		eprintln('git is required for this test; skipping')
		return
	}
	original_wd := os.getwd()
	repo_dir := os.join_path(os.vtmp_dir(), 'vcheckignore_file_argument_${os.getpid()}')
	os.rmdir_all(repo_dir) or {}
	os.mkdir_all(repo_dir)!
	defer {
		os.chdir(original_wd) or {}
		os.rmdir_all(repo_dir) or {}
	}
	os.exec_or_exit([git_exe, 'init', repo_dir])

	write_text_file(os.join_path(repo_dir, 'docs', 'ignored.md'), '# ignored by dir scan\n')!
	write_text_file(os.join_path(repo_dir, 'docs', '.vcheckignore'), 'ignored.md\n')!

	res := run_in_dir(repo_dir, ['docs/ignored.md'], true)!
	assert res.exit_code == 0, res.output
	assert !res.output.contains('SKIP: docs/ignored.md'), res.output
	assert res.output.contains('> Found: 1 .md files.'), res.output
	assert res.output.contains('Skipped by .vcheckignore: 0.'), res.output
	assert res.output.contains('Checked .md files: 1 |'), res.output
}

fn test_check_md_uses_scanned_dir_repo_root_for_vcheckignore() {
	if git_exe == '' {
		eprintln('git is required for this test; skipping')
		return
	}
	original_wd := os.getwd()
	base_dir := os.join_path(os.vtmp_dir(), 'vcheckignore_repo_root_${os.getpid()}')
	repo_a := os.join_path(base_dir, 'repo_a')
	repo_b := os.join_path(base_dir, 'repo_b')
	os.rmdir_all(base_dir) or {}
	os.mkdir_all(os.join_path(repo_b, 'docs'))!
	defer {
		os.chdir(original_wd) or {}
		os.rmdir_all(base_dir) or {}
	}
	os.exec_or_exit([git_exe, 'init', '${repo_a}'])
	os.exec_or_exit([git_exe, 'init', '${repo_b}'])

	write_text_file(os.join_path(base_dir, '.vcheckignore'), 'outside*.md\n')!
	write_text_file(os.join_path(repo_b, 'docs', 'outside1.md'), '# outside but should not be skipped\n')!
	write_text_file(os.join_path(repo_b, 'docs', 'keep1.md'), '# keep\n')!

	res := run_in_dir(repo_a, [os.join_path(repo_b, 'docs')], true)!
	assert res.exit_code == 0, res.output
	assert !res.output.contains('SKIP: '), res.output
	assert res.output.contains('> Found: 2 .md files.'), res.output
	assert res.output.contains('Skipped by .vcheckignore: 0.'), res.output
	assert res.output.contains('Checked .md files: 2 |'), res.output
}

fn test_check_md_multiple_directories_accumulate_skipped_count() {
	if git_exe == '' {
		eprintln('git is required for this test; skipping')
		return
	}
	original_wd := os.getwd()
	repo_dir := os.join_path(os.vtmp_dir(), 'vcheckignore_multi_dirs_${os.getpid()}')
	os.rmdir_all(repo_dir) or {}
	os.mkdir_all(repo_dir)!
	defer {
		os.chdir(original_wd) or {}
		os.rmdir_all(repo_dir) or {}
	}
	os.exec_or_exit([git_exe, 'init', repo_dir])

	write_text_file(os.join_path(repo_dir, 'docs', 'ignored.md'), '# ignored\n')!
	write_text_file(os.join_path(repo_dir, 'docs', 'keep.md'), '# keep\n')!
	write_text_file(os.join_path(repo_dir, 'notes', 'ignored.md'), '# ignored\n')!
	write_text_file(os.join_path(repo_dir, 'notes', 'keep.md'), '# keep\n')!
	write_text_file(os.join_path(repo_dir, '.vcheckignore'), 'docs/ignored.md\nnotes/ignored.md\n')!

	res := run_in_dir(repo_dir, ['docs', 'notes'], true)!
	assert res.exit_code == 0, res.output
	assert res.output.contains('SKIP: docs/ignored.md'), res.output
	assert res.output.contains('SKIP: notes/ignored.md'), res.output
	assert res.output.contains('> Found: 2 .md files.'), res.output
	assert res.output.contains('Skipped by .vcheckignore: 2.'), res.output
	assert res.output.contains('Checked .md files: 2 |'), res.output
}

fn run_in_dir(path string, targets []string, verbose bool) !os.Result {
	original_wd := os.getwd()
	os.chdir(path)!
	if verbose {
		os.setenv('VERBOSE', '1', true)
	} else {
		os.unsetenv('VERBOSE')
	}
	res := os.exec([...check_md_args, ...targets])
	os.unsetenv('VERBOSE')
	os.chdir(original_wd)!
	return res
}

fn write_text_file(path string, content string) ! {
	os.mkdir_all(os.dir(path))!
	os.write_file(path, content)!
}

fn test_check_md_vml_fence_is_not_a_v_example() {
	md_dir := os.join_path(os.vtmp_dir(), 'vcheck_vml_fence_${os.getpid()}')
	os.rmdir_all(md_dir) or {}
	os.mkdir_all(md_dir)!
	defer {
		os.rmdir_all(md_dir) or {}
	}
	md_path := os.join_path(md_dir, 'vml.md')
	// VML markup is not V source, so a ```vml fence must not be extracted as a V example,
	// and the parser must still pick up the V example that follows it.
	write_text_file(md_path, '# VML fence

```vml
Screen {
    Column {
        Button { text: "Save" on_tap: app.save() }
    }
}
```

```v ignore
fn after_vml() {}
```
')!
	res :=
		os.exec([...check_md_args, md_path])
	assert res.exit_code == 0, res.output
	assert !res.output.contains('unrecognized command'), res.output
	assert res.output.contains('Checked .md files: 1 | Ex.: 1 |'), res.output
}

fn test_check_md_vml_fence_with_info_string_metadata_is_not_a_v_example() {
	md_dir := os.join_path(os.vtmp_dir(), 'vcheck_vml_fence_meta_${os.getpid()}')
	os.rmdir_all(md_dir) or {}
	os.mkdir_all(md_dir)!
	defer {
		os.rmdir_all(md_dir) or {}
	}
	md_path := os.join_path(md_dir, 'vml_meta.md')
	// Only the first word of a fence info string is the language (CommonMark); trailing
	// metadata such as `title=example` must not turn a ```vml block back into a V example.
	write_text_file(md_path, '# VML fence with metadata

```vml title=example
Screen {
    Button { text: "Save" on_tap: app.save() }
}
```

```v ignore
fn after_vml() {}
```
')!
	res :=
		os.exec([...check_md_args, md_path])
	assert res.exit_code == 0, res.output
	assert !res.output.contains('unrecognized command'), res.output
	assert res.output.contains('Checked .md files: 1 | Ex.: 1 |'), res.output
}

fn test_check_md_uses_vexe_from_environment() ! {
	root := os.join_path(os.vtmp_dir(), 'vcheck_md_vexe_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}

	tool := os.join_path(root, $if windows { 'vcheck-md.exe' } $else { 'vcheck-md' })
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools',
		'vcheck-md.v')])
	assert build.exit_code == 0, build.output

	marker := os.join_path(root, 'used')
	fake := os.join_path(root, $if windows { 'fake-v.bat' } $else { 'fake-v' })
	$if windows {
		os.write_file(fake, '@echo off\r\necho ok > ${os.quoted_path(marker)}\r\nexit /b 0\r\n')!
	} $else {
		os.write_file(fake, '#!/bin/sh\nprintf ok > ${os.quoted_path(marker)}\nexit 0\n')!
		os.chmod(fake, 0o755)!
	}

	fixture := os.join_path(root, 'test.md')
	os.write_file(fixture, '```v\nfn main() {}\n```\n')!

	old_vexe := os.getenv_opt('VEXE') or { '' }
	defer {
		if old_vexe == '' {
			os.unsetenv('VEXE')
		} else {
			os.setenv('VEXE', old_vexe, true)
		}
	}
	os.setenv('VEXE', fake, true)

	res := os.exec([tool, 'check-md', fixture])
	assert res.exit_code == 0, res.output
	assert os.exists(marker), 'check-md did not use VEXE from the environment'
}

fn test_check_md_indented_fences() {
	md_dir := os.join_path(os.vtmp_dir(), 'vcheck_indented_fences_${os.getpid()}')
	os.rmdir_all(md_dir) or {}
	os.mkdir_all(md_dir)!
	defer {
		os.rmdir_all(md_dir) or {}
	}

	// Indented fenced V block inside a list item must be checked (issue #38752).
	bad_path := os.join_path(md_dir, 'bad_list.md')
	write_text_file(bad_path, '1. First step:\n\n   ```v\n   this is not V code\n   ```\n')!
	bad_res := os.exec([...check_md_args, bad_path])
	assert bad_res.exit_code != 0, bad_res.output
	assert bad_res.output.contains('bad_list.md:3:1:'), bad_res.output
	assert bad_res.output.contains('example failed to compile'), bad_res.output
	assert bad_res.output.contains('Ex.: 1'), bad_res.output

	// Relative indentation inside an indented fence is preserved for vfmt checks.
	fmt_path := os.join_path(md_dir, 'bad_fmt.md')
	write_text_file(fmt_path, '1. Step:\n\n   ```v okfmt\n   fn main() {\n       println(1)\n   }\n   ```\n')!
	fmt_res := os.exec([...check_md_args, fmt_path])
	assert fmt_res.exit_code != 0, fmt_res.output
	assert fmt_res.output.contains('example is not formatted'), fmt_res.output

	// 1-3 leading spaces, tabs, blank lines, and longer closing fences all pass.
	good_path := os.join_path(md_dir, 'good.md')
	write_text_file(good_path, [
		' - One space:',
		' ```v',
		' fn main() {',
		" \tprintln('one')",
		' }',
		' ```',
		'',
		'- Two spaces:',
		'',
		'  ```v',
		'  fn main() {',
		'  \tx := 2',
		'',
		'  \tprintln(x)',
		'  }',
		'  ````',
		'',
		'1. Three spaces with inner backticks:',
		'',
		'   ````v',
		'   fn main() {',
		"   \ts := '",
		'   ```',
		"   '",
		'   \t_ = s',
		'   }',
		'   ````',
		'',
		'   ```v',
		'   fn main() {',
		"   \ts := '",
		'    ```',
		"   '",
		'   \t_ = s',
		'   }',
		'   ```',
		'',
		'   ```sh',
		'   # not a heading',
		'   ```',
		'',
		'   ```v okfmt',
		'   x := 1',
		'   ```',
		'',
	].join('\n'))!
	good_res := os.exec([...check_md_args, good_path])
	assert good_res.exit_code == 0, good_res.output
	assert good_res.output.contains('Checked .md files: 1 | Ex.: 5 |'), good_res.output

	// A 4-space indented block, tab-indented line, or inline code span is not a fence.
	not_fence_path := os.join_path(md_dir, 'not_fence.md')
	write_text_file(not_fence_path, [
		'Literal indented markdown:',
		'',
		'    ```v',
		'    this is not V code',
		'    ```',
		'',
		'\t```v',
		'\tthis is not V code',
		'\t```',
		'',
		'```v```',
		'',
	].join('\n'))!
	not_fence_res := os.exec([...check_md_args, not_fence_path])
	assert not_fence_res.exit_code == 0, not_fence_res.output
	assert not_fence_res.output.contains('Checked .md files: 1 | Ex.: 0 |'), not_fence_res.output
}

fn test_check_md_autofix_preserves_fence_indent() {
	md_dir := os.join_path(os.vtmp_dir(), 'vcheck_autofix_indent_${os.getpid()}')
	os.rmdir_all(md_dir) or {}
	os.mkdir_all(md_dir)!
	defer {
		os.rmdir_all(md_dir) or {}
	}
	md_path := os.join_path(md_dir, 'fix_indent.md')
	write_text_file(md_path, '1. Step:\n\n   ```v okfmt\n   fn main() {\n   \tx:=1+2\n\n   \tprintln(x)\n   }\n   ```\n')!
	res := os.exec([...check_md_args, '-fix', md_path])
	assert res.exit_code == 0, res.output
	expected := '1. Step:\n\n   ```v okfmt\n   fn main() {\n   \tx := 1 + 2\n\n   \tprintln(x)\n   }\n   ```\n'
	assert os.read_file(md_path)! == expected
}

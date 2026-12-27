import os
import v.cmdexec

fn doc_workflow_exec(args []string) os.Result {
	// Pass the flag through VFLAGS so check-md's nested formatter also uses it.
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VFLAGS': (os.getenv('VFLAGS') + ' -no-prod-options').trim_space()
	})
}

fn doc_workflow_run(args ...string) string {
	res := doc_workflow_exec(args)
	assert res.exit_code == 0, res.output
	return res.output
}

fn test_documentation_workflow() {
	root := os.join_path(os.vtmp_dir(), 'doc_workflow_${os.getpid()}')
	src := os.join_path(root, 'src')
	mod_dir := os.join_path(src, 'sample')
	out := os.join_path(root, 'docs')
	os.mkdir_all(mod_dir)!
	defer { os.rmdir_all(root) or {} }
	kinds := ['note', 'tip', 'warning', 'info', 'danger']
	blocks := kinds.map('// ::: ${it} Title\n// Example.\n// :::').join('\n//\n')
	os.write_file(os.join_path(mod_dir, 'sample.v'), '${blocks}
module sample

// twice doubles a number.
// Example: assert 1 + 1 == 2
pub fn twice(n int) int {
	return n * 2
}

pub fn undocumented() {}
fn hidden_func() {}
')!
	os.write_file(os.join_path(mod_dir, 'specific_windows.v'), 'module sample
pub fn on_windows() {}
')!
	readme := os.join_path(root, 'README.md')
	os.write_file(readme, '# Sample\n\n```v\nassert 1 + 1 == 2\n```\n')!
	// Build the three tools concurrently. Neither module check modifies the sample.
	examples_job := spawn doc_workflow_exec(['doc', '-check-examples', mod_dir])
	missing_job := spawn doc_workflow_exec(['missdoc', mod_dir])
	markdown := doc_workflow_exec(['check-md', readme])
	examples := examples_job.wait()
	missing := missing_job.wait()
	assert examples.exit_code == 0, examples.output
	assert examples.output.contains('1 ok examples'), examples.output
	assert missing.exit_code == 0, missing.output
	assert missing.output.contains('undocumented') && !missing.output.contains('hidden_func'), missing.output
	assert markdown.exit_code == 0, markdown.output
	assert doc_workflow_run('missdoc', '-p', mod_dir).contains('hidden_func')

	assert doc_workflow_run('doc', '-no-color', 'builtin', 'array.filter').contains('fn (a array) filter(')
	plain := doc_workflow_run('doc', '-no-color', mod_dir, 'twice')
	assert plain.contains('fn twice(n int) int') && !plain.contains('undocumented'), plain
	assert doc_workflow_run('doc', '-all', mod_dir).contains('hidden_func')
	assert doc_workflow_run('doc', '-os', 'cross', mod_dir).contains('on_windows')
	// vdoc can qualify a module with its parent directories.
	md := doc_workflow_run('doc', '-f', 'md', '-o', '-', mod_dir)
	assert md.contains('# module ') && md.contains('## twice'), md
	name := md.all_after('# module ').all_before('\n').trim_space()
	assert name.all_after_last('.') == 'sample', name
	json_text := doc_workflow_run('doc', '-f', 'json', '-o', '-', mod_dir)
	assert json_text.contains('"module_name":"${name}"'), json_text
	doc_workflow_run('doc', '-m', '-os', 'cross', '-f', 'html', '-o', out, src)
	index := os.read_file(os.join_path(out, 'search_index.js'))!
	assert index.contains('${name}.html#twice'), index
	assert index.contains('${name}.html#undocumented'), index
	page := os.read_file(os.join_path(out, '${name}.html'))!
	assert page.contains('id="twice"') && page.contains('id="undocumented"')
	for kind in kinds {
		assert page.contains('<div class="admonition ${kind}">')
	}
	assert page.contains('<p class="admonition-title">Title</p>')
}

fn test_check_md_heading_anchors() {
	root := os.join_path(os.vtmp_dir(), 'doc_anchors_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'anchors.md')
	os.write_file(path, '## Usage
## Usage
## Usage-1
## Usage
## See [the docs](https://vlang.io) and [more](guide_(v).md)
## Literal `[x](y)`
## Double ``[x](y)``
## Mixed ``a`[x](y)`` [z](url)

[a](#usage) [b](#usage-1) [c](#usage-1-1) [d](#usage-2)
[e](#see-the-docs-and-more) [f](#literal-xy)
[g](#double-xy) [h](#mixed-axy-z)
')!
	doc_workflow_run('check-md', path)
	os.write_file(path, '## Usage\n## Usage\n\n[missing](#usage-2)\n')!
	missing := doc_workflow_exec(['check-md', path])
	assert missing.exit_code != 0 && missing.output.contains('no link target found'), missing.output
}

fn check_md_fences(markdown string) string {
	root := os.join_path(os.vtmp_dir(), 'doc_fences_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'fences.md')
	os.write_file(path, markdown) or { panic(err) }
	return doc_workflow_run('check-md', path)
}

fn test_check_md_fence_length() {
	out := check_md_fences('````markdown
```v
assert false
```
[inside](#missing)
````text
[still inside](#missing)
`````
````v oksyntax
assert true
````
')
	assert out.contains('Ex.: 1 |') && out.contains('OKs: 1 |'), out
}

fn test_check_md_exact_fence_language() {
	out := check_md_fences('```vue title=example
<template/>
```
```vim
set number
```
```v ignore
...
```
')
	assert out.contains('Ex.: 1 |'), out
}

fn test_check_md_only_counts_requested_format_checks() {
	out := check_md_fences('```v badsyntax
fn {
```
```v play
x:=1
```
```v play-test
x:=1
```
```v mod
x:=1
```
')
	assert out.contains('OKs: 1 |') && out.contains('Fmt errors: 0'), out
	assert !out.contains('VAUTOFIX'), out
}

fn test_missdoc_verify_requires_existing_paths() {
	root := os.join_path(os.vtmp_dir(), 'missdoc_verify_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	missing := os.join_path(root, 'missing')
	for flag in ['--verify', '-verify'] {
		doc_workflow_run('missdoc', flag, root)
		res := doc_workflow_exec(['missdoc', flag, root, missing])
		assert res.exit_code == 1 && res.output.contains(missing), res.output
	}
	os.write_file(os.join_path(root, '-diff'), 'pub fn literal() {}')!
	literal := cmdexec.run_in_merged_with_env(@VEXE, ['-no-prod-options', 'missdoc', '--', '-diff'], root, {})
	assert literal.exit_code == 0 && literal.output.contains('pub fn literal()'), literal.output
}

fn test_missdoc_private_only_skips_exact_main() {
	path := os.join_path(os.vtmp_dir(), 'missdoc_private_${os.getpid()}.v')
	os.write_file(path, 'fn main() {}\nfn main_loop() {}\nfn mainly() {}\n')!
	defer { os.rm(path) or {} }
	out := doc_workflow_run('missdoc', '--private', path)
	assert out.contains('fn main_loop()') && out.contains('fn mainly()'), out
	assert !out.contains('fn main()'), out
}

fn test_missdoc_diff_checks_new_signatures_even_when_totals_drop() {
	root := os.join_path(os.vtmp_dir(), 'missdoc_diff_${os.getpid()}')
	old := os.join_path(root, 'old')
	new := os.join_path(root, 'new')
	os.mkdir_all(old)!
	os.mkdir_all(new)!
	defer { os.rmdir_all(root) or {} }
	source := 'pub fn same() {}\npub fn one() {}\n'
	os.write_file(os.join_path(old, 'a.v'), source)!
	os.write_file(os.join_path(new, 'a.v'), 'pub fn same() {}\n')!
	for flag in ['--diff', '-diff'] {
		doc_workflow_run('missdoc', flag, old, new)
	}
	os.write_file(os.join_path(new, 'a.v'), 'pub fn same() {}\n// one is documented.\npub fn one() {}\npub fn two() {}\n')!
	for extra in ['', 'pub fn three() {}\n'] {
		os.write_file(os.join_path(old, 'a.v'), source + extra)!
		for flag in ['--diff', '-diff'] {
			res := doc_workflow_exec(['missdoc', flag, old, new])
			assert res.exit_code == 1 && res.output.contains('pub fn two()'), res.output
			assert !res.output.contains('pub fn same()'), res.output
		}
	}
}

fn test_vdoc_markdown_contents() ! {
	root := os.join_path(os.vtmp_dir(), 'doc_contents_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'sample.v'), 'module sample

pub struct File {}
pub struct Process {}

pub fn (f File) read() {}
pub fn (p Process) read() {}
pub fn (f File) read_all() {}
pub fn fileread() {}
pub fn contents() {}
')!
	md := doc_workflow_run('doc', '-f', 'md', '-o', '-', root)
	assert md.contains('## File.read\n') && md.contains('## Process.read\n'), md
	assert md.contains('- [File](#file)'), md
	assert md.contains('- [fileread](#fileread)'), md
	assert md.contains('- [File.read](#fileread-1)'), md
	assert md.contains('- [File.read_all](#fileread_all)'), md
	assert md.contains('- [Process.read](#processread)'), md
	assert md.contains('- [contents](#contents-1)'), md
	assert md.contains('[[Return to contents]](#contents)'), md
}

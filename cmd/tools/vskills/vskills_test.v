// Tests for `v skills`, the CLI over the `v.skills` module.
//
// The module tests cover install, remove and the catalog. What is tested here is
// the command line on top of it: the subcommands, the flags, and what each one
// says, because that text is what a user and an agent read.

module main

import crypto.sha256
import json2 as json
import mcp
import os
import v.skills

// test_root is the throwaway tree the tests install into.
const test_root = os.join_path(os.vtmp_dir(), 'v_vskills_test_${os.getpid()}')

// bundle writes one skill directory under `root` and returns the tree root.
//
// The tests build their own bundle rather than using the compiler's, so a change
// to a shipped skill cannot break the command line tests.
fn bundle(root string, name string, description string) {
	dir := os.join_path(skills.bundled_root(root), name)
	os.mkdir_all(os.join_path_single(dir, 'references')) or {
		panic(err)
	}
	os.write_file(os.join_path_single(dir, skills.entry_file),
		'---\nname: ${name}\ndescription: ${description}\n---\n\n# ${name}\n') or {
		panic(err)
	}
	os.write_file(os.join_path(dir, 'references', 'note.md'), 'note\n') or {
		panic(err)
	}
}

// project builds a V source tree holding two skills and returns its root.
//
// The bundles go under `vlib/v/skills`, which is where `v skills` looks for them:
// the catalog is read from the source tree rather than embedded into the binary.
fn project() string {
	os.rmdir_all(test_root) or {}
	root := os.join_path(test_root, 'vroot')
	os.mkdir_all(root) or {
		panic(err)
	}
	os.write_file(os.join_path_single(root, 'v.mod'), "Module {\n\tname: 'vtest'\n}\n") or {
		panic(err)
	}
	bundle(root, 'alpha', 'The first skill.')
	bundle(root, 'beta', 'The second skill.')
	return root
}

// installed_dir is where a project install of `name` lands.
fn installed_dir(root string, name string) string {
	return os.join_path(skills.target_dir(.project_root, root), name)
}

// entry_of is the installed `SKILL.md` of `name`.
fn entry_of(root string, name string) string {
	return os.join_path_single(installed_dir(root, name), skills.entry_file)
}

// run calls the subcommand with `args` against the tree at `root`.
fn run(root string, args ...string) Output {
	return run_at(root, root, args)
}

// raw_bundle writes a skill directory whose SKILL.md holds exactly `front`, so a
// test can write front matter the helper above would not produce.
fn raw_bundle(root string, dir_name string, front string) {
	dir := os.join_path(skills.bundled_root(root), dir_name)
	os.mkdir_all(dir) or {
		panic(err)
	}
	os.write_file(os.join_path_single(dir, skills.entry_file), front) or {
		panic(err)
	}
}

fn test_catalog_of_the_compiler_tree_lists_the_shipped_skills() {
	catalog := skills.catalog(@VEXEROOT)
	assert catalog.len > 0, 'the compiler ships no skills'
	for skill in catalog {
		assert skill.description != '', '${skill.name} has no description'
		assert skill.files.len > 0, '${skill.name} has no files'
		assert skill.files[0] == skills.entry_file, skill.files.join(', ')
	}
	names := catalog.map(it.name)
	assert 'v-mcp' in names, names.join(', ')
}

fn test_list_prints_every_bundled_skill_with_its_files() {
	root := project()
	out := run(root, 'list')
	assert out.code == 0, out.text()
	assert out.lines.join('\n').contains('alpha'), out.text()
	assert out.lines.join('\n').contains('The first skill.'), out.text()
	assert out.lines.join('\n').contains('references/note.md'), out.text()
	assert out.lines.join('\n').contains('not installed'), out.text()
}

fn test_list_reports_where_a_skill_is_installed() {
	root := project()
	run(root, 'add', 'alpha')
	out := run(root, 'list')
	assert out.lines.join('\n').contains('status: project'), out.text()
}

fn test_list_fails_when_there_is_no_catalog() {
	root := os.join_path(test_root, 'empty')
	os.mkdir_all(root)!
	out := run(root, 'list')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('no bundled skills'), out.text()
}

fn test_list_status_advice_selects_the_installed_scope() {
	assert marker('alpha', ['alpha'], ['alpha'], [], ['alpha'], [], ['alpha']) ==
		'project (stale: v skills update refreshes it), global (edited or unrecorded: v skills update --global needs --force)'
	assert marker('alpha', [], [], [], ['alpha'], ['alpha'], []) ==
		'global (stale: v skills update --global refreshes it)'
}

fn test_add_installs_a_skill_into_the_project() {
	root := project()
	out := run(root, 'add', 'alpha')
	assert out.code == 0, out.text()
	assert os.read_file(entry_of(root, 'alpha'))!.contains('# alpha'), 'the entry file was not copied'
	extra := os.join_path(installed_dir(root, 'alpha'), 'references/note.md')
	assert os.is_file(extra), 'a nested file was not copied'
}

fn test_add_reports_a_second_install_instead_of_overwriting() {
	root := project()
	run(root, 'add', 'alpha')
	os.write_file(entry_of(root, 'alpha'), 'edited locally\n')!
	out := run(root, 'add', 'alpha')
	assert out.lines.join('\n').contains('already installed'), out.text()
	assert os.read_file(entry_of(root, 'alpha'))! == 'edited locally\n', 'a plain add overwrote a local edit'
}

fn test_add_force_overwrites_a_local_edit() {
	root := project()
	run(root, 'add', 'alpha')
	os.write_file(entry_of(root, 'alpha'), 'edited locally\n')!
	out := run(root, 'add', 'alpha', '--force')
	assert out.code == 0, out.text()
	assert out.lines.join('\n').contains('reinstalled'), out.text()
	assert os.read_file(entry_of(root, 'alpha'))!.contains('# alpha'), 'a forced add did not overwrite'
}

fn test_add_dry_run_writes_nothing() {
	root := project()
	out := run(root, 'add', 'alpha', '--dry-run')
	assert out.code == 0, out.text()
	assert out.lines.join('\n').contains('would write'), out.text()
	assert !os.is_dir(installed_dir(root, 'alpha')), 'a dry run created the directory'
}

fn test_add_rejects_an_unknown_skill() {
	root := project()
	out := run(root, 'add', 'nope')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('no bundled skill'), out.text()
}

fn test_add_needs_a_name() {
	root := project()
	out := run(root, 'add')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('name a skill'), out.text()
}

fn test_add_rejects_an_unknown_flag() {
	root := project()
	// A typo must not be read as a real install.
	out := run(root, 'add', 'alpha', '--dryrun')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('unknown option'), out.text()
	assert !os.is_dir(installed_dir(root, 'alpha')), 'a bad flag still installed'
}

fn test_add_accepts_several_names_at_once() {
	root := project()
	out := run(root, 'add', 'alpha', 'beta')
	assert out.code == 0, out.text()
	assert os.is_dir(installed_dir(root, 'alpha'))
	assert os.is_dir(installed_dir(root, 'beta'))
}

fn test_path_prints_where_a_skill_lives() {
	root := project()
	out := run(root, 'path', 'alpha')
	assert out.code == 0, out.text()
	assert out.lines.join('\n') == installed_dir(root, 'alpha'), out.text()
}

fn test_path_rejects_an_unknown_skill_and_a_second_name() {
	root := project()
	assert run(root, 'path', 'nope').code != 0
	assert run(root, 'path', 'alpha', 'beta').code != 0
}

fn test_the_global_scope_is_a_different_directory_than_the_project_one() {
	// The two scopes must not collide: a project install is committed, and a
	// global one is not.
	assert skills.target_dir(.project_root, '/tmp/proj') !=
		skills.target_dir(.home_dir, '/tmp/proj')
}

fn test_remove_deletes_the_installed_skill() {
	root := project()
	run(root, 'add', 'alpha')
	out := run(root, 'remove', 'alpha')
	assert out.code == 0, out.text()
	assert !os.is_dir(installed_dir(root, 'alpha')), 'the skill was not removed'
}

fn test_remove_says_when_there_was_nothing_to_remove() {
	root := project()
	out := run(root, 'remove', 'alpha')
	assert out.code == 0, out.text()
	assert out.lines.join('\n').contains('not installed'), out.text()
}

fn test_remove_needs_a_name() {
	root := project()
	out := run(root, 'remove')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('name a skill'), out.text()
}

fn test_remove_dry_run_preserves_the_directory_and_all_contents() {
	root := project()
	assert run(root, 'add', 'alpha').code == 0
	entry := os.read_file(entry_of(root, 'alpha'))!
	reference := os.join_path(installed_dir(root, 'alpha'), 'references', 'note.md')
	before := os.read_file(reference)!
	out := run(root, 'remove', 'alpha', '--dry-run')
	assert out.code == 0, out.text()
	assert out.text().contains('would remove'), out.text()
	assert os.read_file(entry_of(root, 'alpha'))! == entry
	assert os.read_file(reference)! == before
	assert run(root, 'remove', '../../victim', '--dry-run').code == 1
}

fn test_cached_skills_launcher_lists_and_safely_removes_custom_skills() {
	root := project()
	cache := os.join_path(test_root, 'tool-cache')
	previous_cache := os.getenv_opt('VTOOLS_CACHE_DIR')
	previous_dir := os.getwd()
	defer {
		os.chdir(previous_dir) or { panic(err) }
		if value := previous_cache {
			os.setenv('VTOOLS_CACHE_DIR', value, true)
		} else {
			os.unsetenv('VTOOLS_CACHE_DIR')
		}
	}
	os.setenv('VTOOLS_CACHE_DIR', cache, true)
	os.chdir(root)!
	custom := installed_dir(root, 'custom')
	os.mkdir_all(os.join_path(custom, 'references'))!
	os.write_file(os.join_path(custom, 'SKILL.md'), 'custom entry')!
	os.write_file(os.join_path(custom, 'references', 'keep.txt'), 'keep')!
	victim := os.join_path(root, 'victim')
	os.mkdir_all(victim)!
	os.write_file(os.join_path(victim, 'keep.txt'), 'unrelated')!
	// This fixture starts with an empty tool cache on every run.
	skills_cmd := [@VEXE, '-no-prod-options', 'skills']
	listed := os.exec([...skills_cmd, 'list'])
	assert listed.exit_code == 0, listed.output
	assert listed.output.contains('v-mcp'), listed.output
	assert os.is_dir(cache)
	preview := os.exec([...skills_cmd, 'remove', 'custom', '--dry-run'])
	assert preview.exit_code == 0, preview.output
	assert preview.output.contains('would remove'), preview.output
	assert os.read_file(os.join_path(custom, 'SKILL.md'))! == 'custom entry'
	assert os.read_file(os.join_path(custom, 'references', 'keep.txt'))! == 'keep'
	for name in ['..', '../../victim'] {
		bad := os.exec([...skills_cmd, 'remove', '${name}'])
		assert bad.exit_code == 1, bad.output
		assert os.read_file(os.join_path(victim, 'keep.txt'))! == 'unrelated'
		assert os.is_dir(custom)
	}
	removed := os.exec([...skills_cmd, 'remove', 'custom'])
	assert removed.exit_code == 0, removed.output
	assert !os.exists(custom)
	assert os.read_file(os.join_path(victim, 'keep.txt'))! == 'unrelated'
}

fn test_list_tells_a_local_edit_apart_from_a_bundle_that_moved_on() {
	edited := project()
	run(edited, 'add', 'alpha')
	os.write_file(entry_of(edited, 'alpha'), 'tampered\n')!
	out := run(edited, 'list')
	// A local edit is not work waiting to be done, and `update` refuses it without
	// `--force`, so `list` must not describe it as something to refresh. Telling
	// the reader to refresh, then deleting their file, is the harm this avoids.
	assert out.lines.join('\n').contains('project (edited or unrecorded:'), out.text()
	assert !out.lines.join('\n').contains('out of date'), out.text()

	moved := project()
	run(moved, 'add', 'alpha')
	rebundle(moved, 'alpha')
	out2 := run(moved, 'list')
	assert out2.lines.join('\n').contains('project (stale:'), out2.text()
}

// rebundle rewrites the bundled `SKILL.md` of `name`, so an installation made
// before it is behind its bundle rather than edited.
fn rebundle(root string, name string) {
	os.write_file(os.join_path_single(os.join_path(skills.bundled_root(root), name),
		skills.entry_file),
		'---\nname: ${name}\ndescription: The newer ${name}.\n---\n\n# ${name}\n\nNew body.\n') or {
		panic(err)
	}
}

fn test_update_refreshes_a_skill_whose_bundle_moved_on() {
	root := project()
	run(root, 'add', 'alpha')
	rebundle(root, 'alpha')
	out := run(root, 'update')
	assert out.code == 0, out.text()
	assert out.lines.join('\n').contains('alpha: updated'), out.text()
	assert os.read_file(entry_of(root, 'alpha'))!.contains('New body.')
	// And the record now describes the refreshed copy, so a second run is quiet.
	assert run(root, 'update').lines.join('\n').contains('already matches its bundle')
}

fn test_update_holds_back_a_skill_that_was_edited_here() {
	root := project()
	run(root, 'add', 'alpha')
	os.write_file(entry_of(root, 'alpha'), 'edited here\n')!
	out := run(root, 'update')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('was edited since it was installed'), out.text()
	assert out.errors.join('\n').contains('--force'), out.text()
	// The edit is still there: refusing is the whole point.
	assert os.read_file(entry_of(root, 'alpha'))! == 'edited here\n'
}

fn test_update_dry_run_reports_without_writing() {
	root := project()
	run(root, 'add', 'alpha')
	rebundle(root, 'alpha')
	out := run(root, 'update', '--dry-run')
	assert out.code == 0, out.text()
	assert out.lines.join('\n').contains('would update'), out.text()
	assert !os.read_file(entry_of(root, 'alpha'))!.contains('New body.')
}

fn test_update_force_overwrites_a_local_edit_and_warns_that_it_is_gone() {
	root := project()
	run(root, 'add', 'alpha')
	os.write_file(entry_of(root, 'alpha'), 'edited here\n')!
	out := run(root, 'update', '--force')
	// Doing what `--force` asks for is not a failure, so the exit code is 0 even
	// though the caution is on standard error.
	assert out.code == 0, out.text()
	assert out.errors.join('\n').contains('overwrote local changes in alpha'), out.text()
	assert !os.read_file(entry_of(root, 'alpha'))!.contains('edited here')
	assert os.read_file(entry_of(root, 'alpha'))!.contains('# alpha')
	assert skills.origin_state(root, skills.target_dir(.project_root, root), 'alpha') ==
		.current
}

fn test_update_holds_back_a_skill_with_no_record() {
	root := project()
	run(root, 'add', 'alpha')
	// An installation made before the record existed. Nothing says what was
	// installed, so `update` must not decide on its own to overwrite it.
	os.rm(os.join_path_single(skills.target_dir(.project_root, root), skills.origin_file)) or {
		panic(err)
	}
	out := run(root, 'update')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('has no record of what was installed'), out.text()
	rebundle(root, 'alpha')
	// Still refused without `--force`, even though it is plainly behind.
	assert run(root, 'update').code != 0
	assert run(root, 'update', '--force').code == 0
	assert skills.origin_state(root, skills.target_dir(.project_root, root), 'alpha') ==
		.current
}

fn test_update_can_be_limited_to_one_skill() {
	root := project()
	run(root, 'add', 'alpha')
	run(root, 'add', 'beta')
	rebundle(root, 'alpha')
	rebundle(root, 'beta')
	dir := skills.target_dir(.project_root, root)
	out := run(root, 'update', 'alpha')
	assert out.code == 0, out.text()
	assert out.lines.join('\n').contains('alpha: updated'), out.text()
	assert !out.text().contains('beta'), out.text()
	// beta was not touched, so it still carries the description its bundle had
	// before `rebundle` rewrote it.
	assert os.read_file(entry_of(root, 'beta'))!.contains('The second skill.')
	assert !os.read_file(entry_of(root, 'beta'))!.contains('The newer beta.')
	assert skills.origin_state(root, dir, 'beta') == .stale
}

fn test_update_rejects_a_skill_that_is_not_installed() {
	root := project()
	out := run(root, 'update', 'alpha')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('is not installed'), out.text()
}

fn test_update_needs_something_installed() {
	root := project()
	out := run(root, 'update')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('nothing is installed'), out.text()
}

fn test_update_rejects_an_unknown_flag() {
	root := project()
	run(root, 'add', 'alpha')
	out := run(root, 'update', '--overwrite')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('unknown option'), out.text()
}

fn test_the_usage_documents_update() {
	assert usage.contains('v skills update'), usage
	assert usage.contains('edited here'), usage
}

fn test_an_unknown_subcommand_is_rejected() {
	root := project()
	out := run(root, 'frobnicate')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('unknown subcommand'), out.text()
}

fn test_help_returns_the_usage_without_a_subcommand() {
	root := project()
	out := run(root, '--help')
	assert out.code == 0, out.text()
	assert out.lines.join('\n').contains('v skills add'), out.text()
}

fn test_list_reports_a_bundle_that_cannot_be_installed() {
	// `catalog` skips a bundle it cannot read, so without this the broken bundle
	// would simply not appear and nobody would learn why.
	root := project()
	raw_bundle(root, 'mismatched', '---\nname: other-name\ndescription: Broken.\n---\n\nBody.\n')
	out := run(root, 'list')
	assert out.code != 0, 'a catalog that cannot be fully installed must not read as clean'
	errors := out.errors.join('\n')
	assert errors.contains('mismatched'), errors
	// The message must name both sides of the disagreement, or it is not actionable.
	assert errors.contains('other-name'), 'the declared name should be named: ' + errors
	assert errors.contains('does not match the directory name'), errors
}

fn test_add_refuses_a_bundle_that_fails_validation() {
	root := project()
	raw_bundle(root, 'mismatched', '---\nname: other-name\ndescription: Broken.\n---\n\nBody.\n')
	out := run(root, 'add', 'mismatched')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('cannot be installed'), out.text()
	assert !os.is_dir(installed_dir(root, 'mismatched')), 'nothing may be written'
	// The valid bundles in the same catalog still install.
	assert run(root, 'add', 'alpha').code == 0
}

fn test_list_does_not_complain_about_the_shipped_bundles() {
	// Every bundle this compiler ships has to pass the rules it enforces.
	out := run(@VEXEROOT, 'list')
	assert out.errors.len == 0, out.errors.join('\n')
}

fn test_update_holds_back_an_unreadable_local_edit() {
	$if windows {
		return
	}
	$if !windows {
		if os.getuid() == 0 { return }
	}
	root := project()
	source := os.join_path(skills.bundled_root(root), 'alpha', 'references', 'note.md')
	os.write_file(source, '')!
	assert run(root, 'add', 'alpha').code == 0
	installed := os.join_path(skills.target_dir(.project_root, root), 'alpha', 'references', 'note.md')
	os.write_file(installed, 'local work')!
	os.chmod(installed, 0o000)!
	defer { os.chmod(installed, 0o600) or {} }
	rebundle(root, 'alpha')
	out := run(root, 'update')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('not updated'), out.text()
	os.chmod(installed, 0o600)!
	assert os.read_file(installed)! == 'local work'
}

// --- Reading skills from an MCP server ---

// serve_probe marks the child process the --from tests start: the test binary
// re-runs itself as a fake MCP server over stdio.
const serve_probe = '--vskills-test-serve'

// testsuite_begin serves the fake MCP server when this test binary is started
// as a child process; otherwise it does nothing and the tests run normally.
fn testsuite_begin() {
	if os.args.len < 4 || os.args[1] != serve_probe {
		return
	}
	serve_probe_command(os.args[2], os.args[3], os.args[4..])
	exit(0)
}

// serve_probe_command runs the fake server: `mode` picks what it advertises and
// `root` holds the skill directories it reads.
fn serve_probe_command(mode string, root string, names []string) {
	mut server := mcp.new_server(
		name:                  'vskills-test'
		version:               '0.0.1'
		enable_skills:         true
		enable_directory_read: true
	)
	match mode {
		'dir' {
			for name in names {
				server.add_skill_dir('', os.join_path_single(root, name)) or { panic(err) }
			}
		}
		'bad-digest', 'bad-size' {
			add_broken_skill(mut server, os.join_path_single(root, names[0]), mode == 'bad-size') or {
				panic(err)
			}
		}
		'empty' {}
		else {
			panic('unknown probe mode `${mode}`')
		}
	}
	server.serve_stdio() or { panic(err) }
}

// add_broken_skill registers one skill whose manifest disagrees with the
// content it serves, so the client's verification has something to reject.
fn add_broken_skill(mut server mcp.Server, dir string, bad_size bool) ! {
	name := os.file_name(dir)
	content := os.read_file(os.join_path_single(dir, skills.entry_file))!
	digest := 'sha256:${sha256.hexhash(content)}'
	server.add_skill(mcp.Skill{
		uri:         'skill://${name}/${skills.entry_file}'
		frontmatter: '{"name":"${name}","description":"A broken skill."}'
		resources:   json.encode([
			mcp.SkillResource{
				uri:    'skill://${name}/${skills.entry_file}'
				digest: if bad_size { digest } else { 'sha256:${'0'.repeat(64)}' }
				size:   if bad_size { content.len + 1 } else { content.len }
			},
		])
	}, fn [content] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		return mcp.ReadResourceResult{
			contents: [
				mcp.ResourceContents{
					uri:       uri
					mime_type: 'text/markdown'
					text:      content
				},
			]
		}
	}) or { panic(err) }
}

// remote_tree builds a project root plus a directory of skills a fake server
// can advertise, and returns both.
fn remote_tree() !(string, string) {
	root := project()
	remote := os.join_path(test_root, 'remote')
	for name in ['alpha', 'beta'] {
		dir := os.join_path_single(remote, name)
		os.mkdir_all(os.join_path_single(dir, 'references'))!
		os.write_file(os.join_path_single(dir, skills.entry_file),
			'---\nname: ${name}\ndescription: The remote ${name}.\n---\n\n# remote ${name}\n')!
		os.write_file(os.join_path(dir, 'references', 'remote-note.md'), 'remote note\n')!
	}
	return root, remote
}

// remote_args spells the server selection for the fake server.
fn remote_args(mode string, remote string, names []string) []string {
	mut args := ['--from', '--stdio', '--', os.executable(), serve_probe, mode, remote]
	args << names
	return args
}

// remote_run runs `command` against the fake server.
fn remote_run(root string, command []string, mode string, remote string, names []string) Output {
	mut args := command.clone()
	args << remote_args(mode, remote, names)
	return run_at(root, root, args)
}

fn test_list_from_a_stdio_server_prints_the_advertised_skills() {
	root, remote := remote_tree()!
	out := remote_run(root, ['list'], 'dir', remote, ['alpha'])
	assert out.code == 0, out.text()
	text := out.lines.join('\n')
	assert text.contains('remote: stdio server'), text
	assert text.contains('alpha'), text
	assert text.contains('The remote alpha.'), text
	assert text.contains('skill://alpha/SKILL.md'), text
	assert text.contains('status:'), text
}

fn test_add_from_a_stdio_server_installs_the_skill() {
	root, remote := remote_tree()!
	out := remote_run(root, ['add', 'alpha'], 'dir', remote, ['alpha'])
	assert out.code == 0, out.text()
	assert out.lines.join('\n').contains('alpha: installed 2 file(s)'), out.text()
	assert os.read_file(entry_of(root, 'alpha'))!.contains('# remote alpha')
	assert os.is_file(os.join_path(installed_dir(root, 'alpha'), 'references', 'remote-note.md'))
}

fn test_list_from_reports_an_installed_skill() {
	root, remote := remote_tree()!
	assert remote_run(root, ['add', 'alpha'], 'dir', remote, ['alpha']).code == 0
	out := remote_run(root, ['list'], 'dir', remote, ['alpha'])
	assert out.lines.join('\n').contains('status: project'), out.text()
}

fn test_add_from_refuses_a_digest_mismatch() {
	root, remote := remote_tree()!
	out := remote_run(root, ['add', 'alpha'], 'bad-digest', remote, ['alpha'])
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('digest mismatch'), out.text()
	assert !os.is_dir(installed_dir(root, 'alpha')), 'unverified bytes were installed'
}

fn test_add_from_refuses_a_size_mismatch() {
	root, remote := remote_tree()!
	out := remote_run(root, ['add', 'alpha'], 'bad-size', remote, ['alpha'])
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('size mismatch'), out.text()
	assert !os.is_dir(installed_dir(root, 'alpha')), 'unverified bytes were installed'
}

fn test_add_from_rejects_an_unadvertised_name() {
	root, remote := remote_tree()!
	out := remote_run(root, ['add', 'gamma'], 'dir', remote, ['alpha'])
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('does not advertise `gamma`'), out.text()
}

fn test_list_from_a_server_without_skills_says_so() {
	root, remote := remote_tree()!
	out := remote_run(root, ['list'], 'empty', remote, [])
	assert out.code == 0, out.text()
	assert out.lines.join('\n').contains('advertises no skills'), out.text()
}

fn test_from_needs_a_server_and_only_works_for_list_and_add() {
	root, _ := remote_tree()!
	missing := run(root, 'list', '--from')
	assert missing.code != 0, missing.text()
	assert missing.errors.join('\n').contains('--from needs a server'), missing.text()
	wrong := run(root, 'remove', 'alpha', '--from', '--http', 'http://example.com/mcp')
	assert wrong.code != 0, wrong.text()
	assert wrong.errors.join('\n').contains('only supported by list and add'), wrong.text()
}

fn test_from_reports_a_missing_target_value() {
	root, _ := remote_tree()!
	out := run(root, 'list', '--from', '--http')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('--http needs a URL'), out.text()
}

fn test_http_without_from_is_still_an_unknown_option() {
	root, _ := remote_tree()!
	out := run(root, 'list', '--http', 'http://example.com/mcp')
	assert out.code != 0, out.text()
	assert out.errors.join('\n').contains('unknown option `--http`'), out.text()
}

fn test_parse_options_reads_the_remote_selection() {
	http := parse_options(['--from', '--http', 'https://example.com/mcp', '--name', 'docs',
		'--bearer-token-env', 'TOKEN', 'alpha'], '/p')
	assert http.from
	assert http.server.uri == 'https://example.com/mcp'
	assert http.server.name == 'docs'
	assert http.server.bearer_token_env == 'TOKEN'
	assert http.names == ['alpha']
	stdio := parse_options(['alpha', '--from', '--stdio', '--', 'npx', '-y', 'server'], '/p')
	assert stdio.from
	assert stdio.server.uri == 'stdio://'
	assert stdio.server.command == ['npx', '-y', 'server']
	// Everything after `--` belongs to the server.
	assert stdio.names == ['alpha']
	// A separator that is not part of a stdio target is ignored, as before.
	local := parse_options(['--', '--global', 'alpha'], '/p')
	assert !local.from
	assert local.scope == .home_dir
	assert local.names == ['alpha']
}

fn test_remote_marker_names_each_scope() {
	assert remote_marker('alpha', [], []) == 'not installed'
	assert remote_marker('alpha', ['alpha'], []) == 'project'
	assert remote_marker('alpha', [], ['alpha']) == 'global'
	assert remote_marker('alpha', ['alpha'], ['alpha']) == 'project, global'
}

// MockTransport answers the client's requests from a scripted queue.
struct MockTransport {
mut:
	incoming []string
	sent     []string
}

fn (mut t MockTransport) send(message string) ! {
	t.sent << message
}

fn (mut t MockTransport) receive() !string {
	if t.incoming.len == 0 {
		return error('no scripted reply left')
	}
	message := t.incoming[0]
	t.incoming = t.incoming[1..].clone()
	return message
}

fn (mut t MockTransport) close() {}

fn test_a_dynamic_skill_is_walked_through_its_directories() {
	mut transport := &MockTransport{
		incoming: [
			'{"jsonrpc":"2.0","id":1,"result":{"protocolVersion":"${mcp.protocol_version}","capabilities":{},"serverInfo":{"name":"mock","version":"1"}}}',
			'{"jsonrpc":"2.0","id":2,"result":{"resources":[{"uri":"skill://demo/SKILL.md","name":"SKILL.md","size":9},{"uri":"skill://demo/references","name":"references","mimeType":"${mcp.directory_mime_type}"}]}}',
			'{"jsonrpc":"2.0","id":3,"result":{"resources":[{"uri":"skill://demo/references/note.md","name":"note.md","size":5}]}}',
		]
	}
	mut client := mcp.new_client(transport, mcp.ClientConfig{})
	client.initialize()!
	skill := mcp.Skill{
		uri:         'skill://demo/SKILL.md'
		frontmatter: '{"name":"demo","description":"A demo."}'
		resources:   '"dynamic"'
	}
	files := remote_manifest(mut client, skill)!
	assert files.len == 2, '${files.len}'
	assert files[0].uri == 'skill://demo/SKILL.md'
	assert files[0].has_size && files[0].size == 9
	assert files[1].uri == 'skill://demo/references/note.md'
}

fn test_relative_paths_that_could_escape_are_refused() {
	inside := remote_relative_path('skill://demo', 'skill://demo/references/note.md')!
	assert inside == 'references/note.md', inside
	for bad in ['skill://other/SKILL.md', 'skill://demo/../victim', 'skill://demo/a//b',
		'skill://demo/a\\b', 'skill://demo/C:/x'] {
		if relative := remote_relative_path('skill://demo', bad) {
			assert false, '`${bad}` was accepted as `${relative}`'
		}
	}
}

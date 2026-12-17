// vtest build: !windows
import os
import v.vmod

fn test_init_uses_existing_manifest_name_and_preserves_project_files() {
	root := os.join_path(os.vtmp_dir(), 'vcreate_existing_manifest_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	old_wd := os.getwd()
	defer {
		os.chdir(old_wd) or {}
	}
	manifest := "Module { name: 'manifest_name' version: '1.2.3' }\n"
	for library in [false, true] {
		folder := os.join_path(root, if library {
			'different_library_folder'
		} else {
			'different_bin_folder'
		})
		os.mkdir_all(folder) or { panic(err) }
		os.chdir(folder) or { panic(err) }
		os.write_file('v.mod', manifest) or { panic(err) }
		existing_main := 'module main\n\nfn main() { println("keep me") }\n'
		if !library {
			os.write_file('main.v', existing_main) or { panic(err) }
		}
		flag := if library { ' --lib' } else { '' }
		command := '${os.quoted_path(@VEXE)} -no-retry-compilation -cc clang -gc none init${flag} < /dev/null'
		result := os.exec(['sh', '-c', command])
		assert result.exit_code == 0, result.output
		assert result.output.contains('project `manifest_name`'), result.output
		assert os.read_file('v.mod') or { panic(err) } == manifest
		assert (os.read_file('.gitignore') or { panic(err) }).split_into_lines().contains('manifest_name')
		if library {
			assert os.is_file('manifest_name/manifest_name.v')
			assert (os.read_file('manifest_name/manifest_name.v') or { panic(err) }).starts_with('module manifest_name\n')
			assert os.is_file('tests/square_test.v')
			tests := os.exec(['sh', '-c',
				'${os.quoted_path(@VEXE)} -no-retry-compilation -cc clang -gc none test . < /dev/null'])
			assert tests.exit_code == 0, tests.output
		} else {
			assert os.read_file('main.v') or { panic(err) } == existing_main
		}
		files_before := os.walk_ext('.', '.v').map(os.read_file(it) or { panic(err) })
		repeated := os.exec(['sh', '-c', command])
		assert repeated.exit_code == 0, repeated.output
		assert os.read_file('v.mod') or { panic(err) } == manifest
		assert os.walk_ext('.', '.v').map(os.read_file(it) or { panic(err) }) == files_before
	}
}

fn test_init_falls_back_from_empty_or_invalid_manifest_names() {
	root := os.join_path(os.vtmp_dir(), 'vcreate_manifest_fallback_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	old_wd := os.getwd()
	defer {
		os.chdir(old_wd) or {}
	}
	mut projects := []string{}
	for i, manifest in ["Module { name: '' }\n", 'not a module\n'] {
		folder := os.join_path(root, 'fallback-project-${i}')
		name := 'fallback_project_${i}'
		os.mkdir_all(folder) or { panic(err) }
		os.chdir(folder) or { panic(err) }
		os.write_file('v.mod', manifest) or { panic(err) }
		command := '${os.quoted_path(@VEXE)} -no-retry-compilation -cc clang -gc none init --lib < /dev/null'
		result := os.exec(['sh', '-c', command])
		assert result.exit_code == 0, result.output
		assert result.output.contains('project `${name}`'), result.output
		assert os.read_file('v.mod') or { panic(err) } == manifest
		assert (os.read_file('${name}/${name}.v') or { panic(err) }).starts_with('module ${name}\n')
		assert (os.read_file('.gitignore') or { panic(err) }).split_into_lines().contains(name)
		assert os.is_file('tests/square_test.v')
		projects << folder
	}
	os.chdir(root) or { panic(err) }
	mut args := [@VEXE, '-no-retry-compilation', '-cc', 'clang', '-gc', 'none', 'test']
	args << projects
	tests := os.exec(args)
	assert tests.exit_code == 0, tests.output
}

fn test_init_normalizes_hyphenated_library_identifier_without_changing_manifest() {
	folder := os.join_path(os.vtmp_dir(), 'vcreate_hyphenated_library_${os.getpid()}')
	os.mkdir_all(folder) or { panic(err) }
	defer {
		os.rmdir_all(folder) or {}
	}
	old_wd := os.getwd()
	os.chdir(folder) or { panic(err) }
	defer {
		os.chdir(old_wd) or {}
	}
	manifest := "Module { name: 'foo-bar' version: '1.2.3' }\n"
	os.write_file('v.mod', manifest) or { panic(err) }
	strict := '${os.quoted_path(@VEXE)} -no-retry-compilation -cc clang -gc none'
	result := os.exec(['sh', '-c', '${strict} init --lib < /dev/null'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('project `foo-bar`'), result.output
	assert os.read_file('v.mod') or { panic(err) } == manifest
	assert (os.read_file('.gitignore') or { panic(err) }).split_into_lines().contains('foo-bar')
	assert !os.exists('foo-bar.v')
	assert (os.read_file('foo_bar/foo_bar.v') or { panic(err) }).starts_with('module foo_bar\n')
	assert (os.read_file('tests/square_test.v') or { panic(err) }).contains('import foo_bar\n')
	// Compile and run the generated import, not just the library declaration.
	tests := os.exec(['sh', '-c', '${strict} test . < /dev/null'])
	assert tests.exit_code == 0, tests.output
	assert os.read_file('v.mod') or { panic(err) } == manifest
}

const vexe = @VEXE

// Regression test for https://github.com/vlang/v/issues/28061
// `v new <name>` / `v init` used to block on interactive prompts even when stdin
// is not a terminal, so piping/redirecting stdin made them appear to hang. They
// must instead fall back to defaults for the metadata prompts.
fn test_new_non_interactive_uses_defaults() {
	tdir := os.join_path(os.vtmp_dir(), 'vcreate_noninteractive_${os.getpid()}')
	os.rmdir_all(tdir) or {}
	os.mkdir_all(tdir) or { panic(err) }
	defer {
		os.rmdir_all(tdir) or {}
	}
	old_wd := os.getwd()
	os.chdir(tdir) or { panic(err) }
	defer {
		os.chdir(old_wd) or {}
	}
	name := 'my_ni_project'
	// `< /dev/null` guarantees a non-terminal stdin that returns EOF immediately.
	res := os.exec(['sh', '-c', '"\${1}" new "\${2}" < /dev/null', 'v', '${vexe}', '${name}'])
	assert res.exit_code == 0, res.output
	mod := vmod.from_file(os.join_path(tdir, name, 'v.mod')) or {
		assert false, err.str()
		return
	}
	assert mod.name == name
	assert mod.description == ''
	assert mod.version == '0.0.0'
	assert mod.license == 'MIT'
}

fn run_agents_create(args []string) os.Result {
	mut command := [@VEXE, '-no-retry-compilation', '-cc', 'clang', '-gc', 'none']
	command << args
	return os.exec(['sh', '-c', command.map(os.quoted_path(it)).join(' ') + ' < /dev/null'])
}

fn test_agents_generation_is_opt_in_and_matches_each_template() {
	root := os.join_path(os.vtmp_dir(), 'vcreate_agents_templates_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	old_wd := os.getwd()
	os.chdir(root) or { panic(err) }
	defer {
		os.chdir(old_wd) or {}
	}
	default_result := run_agents_create(['new', 'without_agents'])
	assert default_result.exit_code == 0, default_result.output
	assert !os.exists(os.join_path(root, 'without_agents', 'AGENTS.md'))
	for template in ['bin', 'lib', 'web'] {
		name := 'agents_${template}'
		result := run_agents_create(['new', '--${template}', '--agents-md', name])
		assert result.exit_code == 0, result.output
		path := os.join_path(root, name, 'AGENTS.md')
		content := os.read_file(path) or { panic(err) }
		assert content.contains('# AGENTS.md - ${name}')
		assert content.contains('v test .')
		if template == 'lib' {
			assert !content.contains('v run .')
			assert content.contains('`${name}.v` is the module root')
		} else {
			assert content.contains('v run .')
		}
		checked := run_agents_create(['check-md', path])
		assert checked.exit_code == 0, checked.output
		if template == 'lib' {
			os.chdir(os.join_path(root, name)) or { panic(err) }
			tested := run_agents_create(['test', '.'])
			assert tested.exit_code == 0, tested.output
			os.chdir(root) or { panic(err) }
		}
	}
}

fn test_agents_init_preserves_existing_files_and_dangling_links() {
	root := os.join_path(os.vtmp_dir(), 'vcreate_agents_preservation_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	old_wd := os.getwd()
	os.chdir(root) or { panic(err) }
	defer {
		os.chdir(old_wd) or {}
	}
	contract := '# Keep this contributor contract\n'
	os.write_file('AGENTS.md', contract) or { panic(err) }
	result := run_agents_create(['init', '--agents-md'])
	assert result.exit_code == 0, result.output
	assert os.read_file('AGENTS.md') or { panic(err) } == contract
	os.rm('AGENTS.md') or { panic(err) }
	target := os.join_path(root, 'missing_contract.md')
	os.symlink(target, 'AGENTS.md') or { panic(err) }
	linked := run_agents_create(['init', '--agents-md'])
	assert linked.exit_code == 0, linked.output
	assert os.is_link('AGENTS.md')
	assert os.readlink('AGENTS.md') or { panic(err) } == target
	assert !os.exists(target)
}

fn test_agents_init_describes_existing_library_sources() {
	root := os.join_path(os.vtmp_dir(), 'vcreate_agents_existing_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	old_wd := os.getwd()
	os.chdir(root) or { panic(err) }
	defer {
		os.chdir(old_wd) or {}
	}
	manifest := "Module { name: 'stored_name' }\n"
	source := 'module stored_name\n\npub fn value() int { return 7 }\n'
	os.write_file('v.mod', manifest) or { panic(err) }
	os.write_file('custom_api.v', source) or { panic(err) }
	result := run_agents_create(['init', '--lib', '--agents-md'])
	assert result.exit_code == 0, result.output
	content := os.read_file('AGENTS.md') or { panic(err) }
	assert content.contains('# AGENTS.md - stored_name')
	assert content.contains('Library V sources define the public API.')
	assert !content.contains('`stored_name.v`')
	assert !content.contains('v run .')
	assert !os.exists('stored_name.v')
	assert os.read_file('v.mod') or { panic(err) } == manifest
	assert os.read_file('custom_api.v') or { panic(err) } == source
}

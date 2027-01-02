module main

import os
import v.cmdexec

// These tests hold the package skills to the CLI they describe. Agents read the
// skills as ground truth, so a subcommand, an option or a file the CLI does not
// have, or no longer has, is a wrong instruction rather than a stale comment.

const skills_dir = os.join_path(@VEXEROOT, 'vlib', 'v', 'skills')

const package_skill_files = [
	os.join_path(skills_dir, 'v-package', 'SKILL.md'),
	os.join_path(skills_dir, 'v-package', 'references', 'SUBCOMMANDS.md'),
	os.join_path(skills_dir, 'v-workflow', 'references', 'V-MOD.md'),
]

const subcommands_file = os.join_path(skills_dir, 'v-package', 'references', 'SUBCOMMANDS.md')

fn help_for(subcommand string) os.Result {
	return os.exec([@VEXE, 'help', subcommand])
}

// Keep checking every example, but launch the compiler only once per help topic.
fn cached_help_for(mut cache map[string]os.Result, subcommand string) os.Result {
	if subcommand !in cache {
		cache[subcommand] = help_for(subcommand)
	}
	return cache[subcommand]
}

// shell_commands returns the `v ...` lines of the bash blocks of a markdown file,
// without their trailing comments.
fn shell_commands(path string) []string {
	mut commands := []string{}
	mut in_bash := false
	for line in os.read_lines(path) or { panic(err) } {
		trimmed := line.trim_space()
		if trimmed.starts_with('```') {
			in_bash = !in_bash && trimmed == '```bash'
			continue
		}
		if in_bash && trimmed.starts_with('v ') {
			commands << trimmed.all_before('#').trim_space()
		}
	}
	return commands
}

// backticked_options returns the options quoted in backticks in a piece of text,
// such as `--locked` or `-p <module>`.
fn backticked_options(text string) []string {
	mut options := []string{}
	for i, part in text.split('`') {
		if i % 2 == 1 && part.starts_with('-') {
			options << part.all_before(' ')
		}
	}
	return options
}

fn test_package_skill_subcommands_and_options_match_help() {
	mut cache := map[string]os.Result{}
	for path in package_skill_files {
		for command in shell_commands(path) {
			fields := command.fields()
			subcommand := fields[1]
			assert !subcommand.starts_with('-'), '${path}: `${command}`'
			result := cached_help_for(mut cache, subcommand)
			assert result.exit_code == 0, '${path}: `${command}` names a subcommand `v help` does not know:\n${result.output}'
			for option in fields[2..].filter(it.starts_with('--')) {
				assert result.output.contains(option), '${path}: `${command}` uses `${option}`, which `v help ${subcommand}` does not mention'
			}
		}
	}

	text := os.read_file(subcommands_file)!
	for section in text.split('\n## ')[1..] {
		subcommand := section.all_before('\n').trim_space()
		if subcommand.contains(' ') {
			// A section about the command surface as a whole, not one subcommand.
			continue
		}
		help := cached_help_for(mut cache, subcommand)
		assert help.exit_code == 0, 'SUBCOMMANDS.md describes `${subcommand}`, which `v help` does not know'
		for option in backticked_options(section) {
			assert help.output.contains(option), 'SUBCOMMANDS.md gives `${subcommand}` the option `${option}`, which its help does not mention'
		}
	}
}

fn test_the_skills_describe_the_lockfile_the_installer_writes() {
	help := help_for('install').output
	assert help.contains('v.mod.lock')
	for path in [package_skill_files[0], package_skill_files[2]] {
		text := os.read_file(path)!
		assert text.contains('v.mod.lock'), '${path} does not mention the lockfile that `v install` writes'
		assert text.contains('--locked'), '${path} does not mention `v install --locked`'
	}
}

fn test_install_help_matches_install_topic() {
	topic := help_for('install')
	assert topic.exit_code == 0, topic.output
	assert topic.output.contains('--once')
	for option in ['--help', '-h'] {
		// With CI, VPM logs to the console.
		result := cmdexec.run_in_merged_with_env(@VEXE, ['-no-prod-options', 'install', option], '', {
			'CI':        ''
			'VPM_DEBUG': ''
		})
		assert result.exit_code == 0, result.output
		assert result.output == topic.output
	}
}

fn test_install_shows_manifest_parse_errors_by_default() {
	dir := os.join_path(os.vtmp_dir(), 'v_package_bad_manifest_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'v.mod'), "Module { name: 'x' dependencies: [broken }")!
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-no-prod-options', 'install'], dir, {
		'VPM_DEBUG': ''
	})
	assert result.exit_code == 1, result.output
	assert result.output.contains('vmod: invalid separator'), result.output
}

fn test_remove_reports_missing_modules_and_continues() ! {
	root := os.join_path(os.vtmp_dir(), 'v_package_remove_${os.getpid()}')
	store := os.join_path(root, 'modules')
	present := os.join_path(store, 'present')
	os.mkdir_all(present)!
	defer { os.rmdir_all(root) or {} }
	env := {
		'VMODULES': store
	}
	command := ['-no-prod-options', 'remove']
	missing := cmdexec.run_in_merged_with_env(@VEXE, [...command, 'missing'], root, env)
	assert missing.output.contains('failed to find `missing`'), missing.output
	assert missing.exit_code == 1, missing.output
	mixed := cmdexec.run_in_merged_with_env(@VEXE, [...command, 'missing', 'present'], root, env)
	assert mixed.exit_code == 1, mixed.output
	assert !os.exists(present), mixed.output
	os.mkdir(present)!
	success := cmdexec.run_in_merged_with_env(@VEXE, [...command, 'present'], root, env)
	assert success.exit_code == 0, success.output
	assert !os.exists(present), success.output
}

fn test_outdated_omits_only_local_commits() ! {
	root := os.join_path(os.vtmp_dir(), 'v_package_outdated_${os.getpid()}')
	store := os.join_path(root, 'modules')
	origin := os.join_path(root, 'origin')
	checkout := os.join_path(store, 'sample')
	os.mkdir_all(store)!
	defer { os.rmdir_all(root) or {} }
	os.exec_opt(['git', 'init', '-q', origin])!
	os.write_file(os.join_path(origin, 'v.mod'), "Module { name: 'sample' }\n")!
	os.exec_opt(['git', '-C', origin, 'add', 'v.mod'])!
	commit := ['-c', 'user.name=V CI', '-c', 'user.email=ci@vlang.io', 'commit', '-q', '--allow-empty',
		'-m']
	os.exec_opt(['git', '-C', origin, ...commit, 'initial'])!
	os.exec_opt(['git', 'clone', '-q', origin, checkout])!
	os.exec_opt(['git', '-C', checkout, ...commit, 'local'])!
	env := {
		'CI':        ''
		'VMODULES':  store
		'VPM_DEBUG': ''
	}
	args := ['-no-prod-options', 'outdated']
	ahead := cmdexec.run_in_merged_with_env(@VEXE, args, root, env)
	assert ahead.exit_code == 0, ahead.output
	assert ahead.output.contains('Modules are up to date.'), ahead.output
	assert !ahead.output.contains('sample'), ahead.output
	os.exec_opt(['git', '-C', origin, ...commit, 'remote'])!
	diverged := cmdexec.run_in_merged_with_env(@VEXE, args, root, env)
	assert diverged.exit_code == 0, diverged.output
	assert diverged.output.contains('sample'), diverged.output
}

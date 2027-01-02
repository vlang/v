// vtest batch: allowed
module main

import os
import rand
import test_utils { cmd_ok_args }

const audit_test_path = os.join_path(os.temp_dir(), 'vpm_audit_${rand.ulid()}')
const audit_original_dir = os.getwd()

fn testsuite_begin() {
	os.mkdir_all(audit_test_path)!
	os.chdir(audit_test_path)!
}

fn testsuite_end() {
	os.chdir(audit_original_dir) or {}
	os.rmdir_all(audit_test_path) or {}
}

fn audit_git(path string, args ...string) string {
	return cmd_ok_args(@LOCATION, ['git', '-C', path, '-c', 'user.email=ci@vlang.io', '-c',
		'user.name=V CI', ...args]).output.trim_space()
}

// install_audit_module writes a module the way an install leaves it: a VCS
// checkout holding a v.mod, here tagged at `version` so the version is found
// exactly as `v outdated` finds it.
fn install_audit_module(vmodules_path string, name string, version string) string {
	path := os.join_path(vmodules_path, name.replace('.', os.path_separator))
	os.mkdir_all(path) or { panic(err) }
	os.write_file(os.join_path(path, 'v.mod'), "Module {\n\tname: '${name}'\n}\n") or { panic(err) }
	audit_git(path, 'init', '-q')
	audit_git(path, 'add', 'v.mod')
	audit_git(path, 'commit', '-q', '-m', 'initial')
	audit_git(path, 'tag', version)
	return path
}

fn test_parse_advisories_reads_the_feed_shape() {
	feed := '[{"id":"V-2026-0001","module":"mymod","affected":">=1.0.0 <1.2.0","severity":"high","summary":"bad parser input","url":"https://example.com/V-2026-0001"}]'
	advisories := parse_advisories(feed)!
	assert advisories.len == 1
	assert advisories[0].id == 'V-2026-0001'
	assert advisories[0].module == 'mymod'
	assert advisories[0].affected == '>=1.0.0 <1.2.0'
	assert advisories[0].severity == 'high'
	assert advisories[0].summary == 'bad parser input'
	assert advisories[0].url == 'https://example.com/V-2026-0001'
}

// A malformed entry is refused rather than skipped: skipping it would stop
// reporting a real vulnerability without anyone noticing.
fn test_parse_advisories_rejects_malformed_feeds() {
	feeds := [
		'not json',
		'{"id": "V-1"}',
		'[{"id":"V-1","module":"m","affected":">=1 <"}]',
		'[{"id":"","module":"m","affected":"1.0.0"}]',
		'[{"id":"V-2","module":"","affected":"1.0.0"}]',
		'[{"id":"V-3","module":"m","affected":""}]',
	]
	for feed in feeds {
		if _ := parse_advisories(feed) {
			assert false, 'malformed feed accepted: ${feed}'
		}
	}
}

fn test_advisory_affects_matches_the_version_range() {
	advisory := Advisory{
		id:       'V-2026-0001'
		module:   'mymod'
		affected: '>=1.0.0 <1.2.0'
		severity: 'high'
		summary:  'bad parser input'
	}
	assert advisory_affects(advisory, 'v1.0.0')
	assert advisory_affects(advisory, '1.1.9')
	assert !advisory_affects(advisory, 'v1.2.0')
	assert !advisory_affects(advisory, 'v0.9.9')
	// A commit hash is not a release, so it cannot be claimed to match.
	assert !advisory_affects(advisory, 'a1b2c3d')
}

fn test_advisory_module_names_are_normalized() {
	advisory := Advisory{
		module: 'Author.My-Mod'
	}
	assert advisory_applies_to(advisory, 'author.my_mod')
	assert !advisory_applies_to(advisory, 'author.other')
}

fn test_load_advisories_reads_a_local_file() {
	path := os.join_path(audit_test_path, 'local_advisories.json')
	os.write_file(path, '[{"id":"V-1","module":"m","affected":"^1.0.0","severity":"low","summary":"s","url":""}]')!
	advisories := load_advisories(path)!
	assert advisories.len == 1
	assert advisories[0].id == 'V-1'
	if _ := load_advisories(os.join_path(audit_test_path, 'missing_advisories.json')) {
		assert false, 'a missing advisory file was accepted'
	}
}

fn test_audit_matches_multiple_advisories_and_sets_the_exit_code() {
	vmodules := os.join_path(audit_test_path, 'vmodules_report')
	install_audit_module(vmodules, 'author.vulnerable', 'v1.1.0')
	install_audit_module(vmodules, 'author.safe', 'v2.0.0')
	advisories := [
		Advisory{
			id:       'V-2026-0001'
			module:   'author.vulnerable'
			affected: '>=1.0.0 <1.2.0'
			severity: 'high'
			summary:  'bad parser input'
		},
		Advisory{
			id:       'V-2026-0002'
			module:   'author.vulnerable'
			affected: '1.1.x'
			severity: 'medium'
			summary:  'leaked handle'
		},
		Advisory{
			id:       'V-2026-0003'
			module:   'author.safe'
			affected: '>=3.0.0'
			severity: 'critical'
			summary:  'never matches'
		},
	]
	report := audit_modules(vmodules, []string{}, advisories)
	assert report.checked.len == 2
	assert report.matches.len == 2
	assert report.exit_code() == 1
	output := format_audit_report(report)
	assert output.contains('author.vulnerable')
	assert output.contains('v1.1.0')
	assert output.contains('V-2026-0001')
	assert output.contains('V-2026-0002')
	assert output.contains('high')
	assert output.contains('bad parser input')
	assert !output.contains('V-2026-0003')
	assert output.contains('2 advisory match(es) in 1 module(s), out of 2 checked.')
}

fn test_audit_exit_code_is_zero_when_nothing_matches() {
	vmodules := os.join_path(audit_test_path, 'vmodules_clean')
	install_audit_module(vmodules, 'author.clean', 'v1.0.0')
	advisories := [
		Advisory{
			id:       'V-1'
			module:   'author.clean'
			affected: '>=2.0.0'
			severity: 'low'
			summary:  'newer releases only'
		},
	]
	report := audit_modules(vmodules, []string{}, advisories)
	assert report.checked.len == 1
	assert report.matches.len == 0
	assert report.exit_code() == 0
	assert format_audit_report(report).contains('No known advisories affect 1 checked module(s).')
}

fn test_audit_checks_named_modules_and_reports_missing_ones() {
	vmodules := os.join_path(audit_test_path, 'vmodules_named')
	install_audit_module(vmodules, 'author.named', 'v1.0.0')
	install_audit_module(vmodules, 'author.ignored', 'v1.0.0')
	advisories := [
		Advisory{
			id:       'V-1'
			module:   'author.named'
			affected: '^1.0.0'
			severity: 'high'
			summary:  'named'
		},
		Advisory{
			id:       'V-2'
			module:   'author.ignored'
			affected: '^1.0.0'
			severity: 'high'
			summary:  'ignored'
		},
	]
	report := audit_modules(vmodules, ['author.named', 'author.absent'], advisories)
	assert report.checked.len == 1
	assert report.matches.len == 1
	assert report.matches[0].module == 'author.named'
	assert report.matches[0].advisory.id == 'V-1'
	assert report.missing == ['author.absent']
}

fn test_audit_reports_modules_without_a_known_version() {
	vmodules := os.join_path(audit_test_path, 'vmodules_unknown')
	path := os.join_path(vmodules, 'foo')
	os.mkdir_all(path)!
	os.write_file(os.join_path(path, 'v.mod'), "Module {\n\tname: 'foo'\n}\n")!
	// An empty checkout has neither an exact tag nor a commit to identify it.
	audit_git(path, 'init', '-q')
	for names in [['foo'], []string{}] {
		report := audit_modules(vmodules, names, []Advisory{})
		assert report.unchecked == ['foo']
		assert report.checked.len == 0
		assert report.missing.len == 0
		assert report.exit_code() == 0
		assert format_audit_report(report).contains('Could not check `foo` because its version is unknown.')
	}
}

fn test_audit_option_values_are_not_module_queries() {
	args := ['audit', '--advisories', 'feed.json', 'publisher.pkg']
	assert parse_vpm_command(args) == 'audit'
	assert parse_query_args(args, 'audit') == ['publisher.pkg']
}

fn test_audit_prints_matches_when_another_named_module_is_missing() {
	vmodules := os.join_path(audit_test_path, 'vmodules_missing_and_match')
	install_audit_module(vmodules, 'author.vulnerable', 'v1.1.0')
	feed_path := os.join_path(audit_test_path, 'missing_and_match_advisories.json')
	os.write_file(feed_path, '[{"id":"V-2026-0099","module":"author.vulnerable","affected":">=1.0.0 <1.2.0","severity":"high","summary":"bad parser input","url":""}]')!
	vpm_bin := os.join_path(audit_test_path, $if windows { 'vpm_audit_test.exe' } $else { 'vpm_audit_test' })
	cmd_ok_args(@LOCATION, [@VEXE, '-o', vpm_bin, os.dir(@FILE)])
	mut env := os.environ()
	env['VMODULES'] = vmodules
	env['VTMP'] = os.join_path(audit_test_path, 'tmp')
	env['VEXE'] = @VEXE
	env['VPM_NO_INCREMENT'] = '1'
	env['VPM_FAIL_ON_PROMPT'] = '1'
	mut proc := os.new_process(vpm_bin)
	proc.set_environment(env)
	proc.set_args(['audit', '--advisories', feed_path, 'author.vulnerable', 'author.missing'])
	proc.set_redirect_stdio()
	proc.run()
	stdout := proc.stdout_slurp()
	stderr := proc.stderr_slurp()
	proc.wait()
	exit_code := proc.code
	proc.close()
	assert exit_code == 1, 'stdout:\n${stdout}\nstderr:\n${stderr}'
	assert stderr.contains('failed to find `author.missing`'), 'stderr:\n${stderr}'
	assert stdout.contains('author.vulnerable'), 'stdout:\n${stdout}'
	assert stdout.contains('V-2026-0099'), 'stdout:\n${stdout}'
	assert stdout.contains('1 advisory match(es) in 1 module(s), out of 1 checked.'), 'stdout:\n${stdout}'
}

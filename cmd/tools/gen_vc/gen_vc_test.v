// vtest build: !windows
module main

import crypto.hmac
import crypto.sha256
import net.http
import os
import time

const test_sha = 'a'.repeat(40)

fn good_snapshot(commit string) (string, string) {
	body := '// Turned ON custom defines: no_backtrace,cross\n#define CUSTOM_DEFINE_cross\n' +
		'// filler\n'.repeat(snapshot_min_lines)
	v_c := commit_hash_line(commit) + body +
		'typedef i32 __v_int;\n#define __V_HEADERLESS_LIBC 0\nint main(void) { return 0; }\n'
	return v_c, commit_hash_line(commit) + body
}

fn test_check_snapshot_accepts_a_good_snapshot_and_names_each_defect() {
	v_c, v_win_c := good_snapshot(test_sha)
	check_snapshot(test_sha, v_c, v_win_c) or { panic(err) }
	cases := {
		'v.c does not start with':                      [
			v_c.replace_once(test_sha, 'b'.repeat(40)),
			v_win_c,
		]
		'v_win.c does not start with':                  [v_c, v_win_c.all_after('\n')]
		'v.c was not generated with `-cross`':          [
			v_c.replace_once('#define CUSTOM_DEFINE_cross', ''),
			v_win_c,
		]
		'v_win.c was not generated with `-cross`':      [
			v_c,
			v_win_c.replace_once('no_backtrace,cross', 'no_backtrace'),
		]
		'v_win.c contains the FastC backend':           [v_c, v_win_c + 'void fastc__gen(void);\n']
		'v_win.c has a non-portable include:':          [
			v_c,
			v_win_c + '#include "/runner/v/thirdparty/stdatomic/win/atomic.h"\n',
		]
		'v.c has only':                                 [
			v_c.replace('// filler\n', ''),
			v_win_c,
		]
		'v.c does not define `int`':                    [
			v_c.replace_once('typedef i32 __v_int;', 'typedef i64 __v_int;'),
			v_win_c,
		]
		'v.c does not merge in the system-header libc': [
			v_c.replace_once('#define __V_HEADERLESS_LIBC 0', '#define __V_HEADERLESS_LIBC 1'),
			v_win_c,
		]
	}
	for expected, files in cases {
		mut message := ''
		check_snapshot(test_sha, files[0], files[1]) or { message = err.msg() }
		assert message.starts_with(expected), '${expected}: got `${message}`'
	}
}

fn test_lock_and_unrelated_paths_never_trigger_a_snapshot() {
	for path in [
		'thirdparty/tccbin_automation/bootstrap/vc.lock',
		'thirdparty/tccbin_automation/tests/workflow_contract_test.v',
		'.github/workflows/update_tccbin.yml',
		'.github/workflows/tccbin_automation_contract.yml',
		'.github/workflows/gen_vc_ci.yml',
		'README.md',
		'doc/docs.md',
		'vlib/v/slow_tests/inout/x.vv',
		'vlib/v/slow_tests/inout/x.out',
		'cmd/tools/gen_vc/pipeline.v',
		'cmd/tools/vdoc/vdoc.v',
	] {
		assert path_is_ignored(path), path
	}
	for path in [
		'cmd/v/v.v',
		'vlib/builtin/array.v',
		'vlib/v/gen/c/cleanc.v',
		'cmd/tools/builders/c_builder.v',
		'cmd/tools/gen_vc/snapshot.v',
		'thirdparty/tccbin_automation/bootstrap/bootstrap.sh',
		'GNUmakefile',
	] {
		assert !path_is_ignored(path), path
	}
}

fn test_relocate_snapshot_includes_preserves_directives_and_leaves_nested_includes_to_cc() ! {
	path := 'vlib/v/driver/native_object_cache.h'
	root := '/runner/v with spaces'
	generated := '#include <stddef.h>\n#ifndef _WIN32\n  # include "${root}/${path}" // helper\n#endif\n'
	relocated := relocate_snapshot_includes(root, 'v.c', generated)!
	assert relocated == generated.replace_once('"${root}/${path}"', '"${path}"')
	temp := os.join_path(os.vtmp_dir(), 'gen_vc_native_includes_${os.getpid()}')
	os.mkdir_all(temp)!
	defer { os.rmdir_all(temp) or {} }
	source := os.join_path(temp, 'snapshot.c')
	os.write_file(source,
		relocated + 'int publish(const char *src, const char *dst) { return v_native_object_cache_publish(src, dst); }\n')!
	cc := os.getenv_opt('CC') or { 'cc' }
	result := os.exec([cc, '-std=gnu99', '-Werror', '-fsyntax-only', '-I', @VEXEROOT, source])
	assert result.exit_code == 0, result.output
}

fn test_snapshot_messages_name_their_source_commit() {
	assert parse_snapshot_source('[v:master] ${test_sha} - cgen: x (#1)') == test_sha
	assert parse_snapshot_source('[v:master] ${test_sha} - ') == test_sha
	for message in ['[v:main] ${test_sha} - x', '[v:master] ${test_sha[..12]} - x',
		'[v:master] ${test_sha.to_upper()} - x', '[v:master] ${test_sha}', 'regenerate v.c', ''] {
		assert parse_snapshot_source(message) == '', message
	}
}

fn test_webhook_signature_follows_github() {
	// The test vector from GitHub's "Validating webhook deliveries" documentation.
	secret := "It's a Secret to Everybody"
	assert valid_signature(secret, 'Hello, World!',
		'sha256=757107ea0eb2509fc211221cce984b8a37570b6d7586c22c46f4379c8b043e17')
	assert !valid_signature(secret, 'Hello, World!',
		'sha256=857107ea0eb2509fc211221cce984b8a37570b6d7586c22c46f4379c8b043e17')
	assert !valid_signature(secret, 'Hello, World?',
		'sha256=757107ea0eb2509fc211221cce984b8a37570b6d7586c22c46f4379c8b043e17')
	assert !valid_signature(secret, 'Hello, World!',
		'sha1=757107ea0eb2509fc211221cce984b8a37570b6d7586c22c46f4379c8b043e17')
	assert !valid_signature('', 'Hello, World!', 'sha256=')
}

fn signed_request(secret string, event string, body string) http.Request {
	mut header := http.new_header()
	header.add_custom('X-GitHub-Event', event) or { panic(err) }
	signature := hmac.new(secret.bytes(), body.bytes(), sha256.sum, sha256.block_size).hex()
	header.add_custom('X-Hub-Signature-256', 'sha256=${signature}') or { panic(err) }
	return http.Request{
		method: .post
		url:    '/genhook'
		header: header
		data:   body
	}
}

fn test_webhook_queues_one_run_only_for_signed_pushes_to_master() {
	secret := 'webhook secret'
	mut service := &Service{
		config: Config{
			mode:           .dry_run
			repository:     'vlang/v'
			webhook_secret: secret
		}
	}
	mut handler := WebHandler{
		service: service
	}
	master_push := '{"ref":"refs/heads/master","before":"x","repository":{"full_name":"vlang/v","id":1},"commits":[]}'
	mut forged := signed_request('another secret', 'push', master_push)
	assert handler.handle(forged).status() == .unauthorized
	mut unsigned := signed_request(secret, 'push', master_push)
	unsigned.header.delete_custom('X-Hub-Signature-256')
	assert handler.handle(unsigned).status() == .unauthorized
	assert handler.handle(signed_request(secret, 'ping', '{"zen":"x"}')).status() == .ok
	assert handler.handle(signed_request(secret, 'issues', master_push)).status() == .ok
	branch := handler.handle(signed_request(secret, 'push', master_push.replace('refs/heads/master',
		'refs/heads/feature')))
	assert branch.status() == .ok && branch.body.starts_with('ignored')
	fork := handler.handle(signed_request(secret, 'push', master_push.replace('vlang/v', 'evil/v')))
	assert fork.status() == .ok && fork.body.starts_with('ignored')
	assert handler.handle(signed_request(secret, 'push', '{"ref":')).status() == .bad_request
	select {
		reason := <-service.trigger {
			assert false, 'nothing may be queued yet, got ${reason}'
		}
		else {
		}
	}
	first := handler.handle(signed_request(secret, 'push', master_push))
	assert first.status() == .accepted && first.body == 'queued\n'
	second := handler.handle(signed_request(secret, 'push', master_push))
	assert second.status() == .accepted && second.body == 'a run is already queued\n'
	assert <-service.trigger == 'push'
	mut get := signed_request(secret, 'push', master_push)
	get.method = .get
	assert handler.handle(get).status() == .method_not_allowed
}

fn test_webhook_is_disabled_without_a_secret_and_status_pages_answer() {
	mut handler := WebHandler{
		service: &Service{
			config: Config{
				mode:       .push
				repository: 'vlang/v'
			}
		}
	}
	disabled := handler.handle(signed_request('', 'push', '{}'))
	assert disabled.status() == .service_unavailable
	status := handler.handle(http.Request{ url: '/' })
	assert status.status() == .ok
	assert status.body.contains('mode: push\nstate: idle\nruns: 0\n')
	json := handler.handle(http.Request{ url: '/status.json?x=1' })
	assert json.status() == .ok
	assert json.body.contains('"mode":"push"') && json.body.contains('"runs":0')
	assert handler.handle(http.Request{ url: '/log' }).status() == .ok
	assert handler.handle(http.Request{ url: '/.git/config' }).status() == .not_found
	assert handler.handle(http.Request{ method: .post, url: '/' }).status() == .method_not_allowed
}

fn test_config_defaults_are_a_dry_run_and_push_needs_a_token() {
	config, force := parse_config('serve', []) or { panic(err) }
	assert config.mode == .dry_run
	assert !force
	assert config.host == '127.0.0.1'
	assert config.v_dir == '/var/lib/vcgen/v'
	assert config.repository == 'vlang/v'
	assert github_repository('https://github.com/vlang/v.git') == 'vlang/v'
	assert github_repository('/srv/v') == ''
	saved_token := os.getenv('VCGEN_PUSH_TOKEN')
	defer {
		if saved_token != '' {
			os.setenv('VCGEN_PUSH_TOKEN', saved_token, true)
		}
	}
	os.unsetenv('VCGEN_PUSH_TOKEN')
	mut message := ''
	parse_config('serve', ['--mode', 'push']) or { message = err.msg() }
	assert message == 'push mode needs VCGEN_PUSH_TOKEN in the environment'
	pushed, _ := parse_config('run-once', ['--mode', 'push', '--vc-url', '/srv/vc.git']) or {
		panic(err)
	}
	assert pushed.mode == .push
	for args in [['--mode', 'publish'], ['--push-user', 'bot; rm -rf /'], ['--work-dir', 'relative'],
		['extra']] {
		mut rejected := false
		parse_config('serve', args) or { rejected = true }
		assert rejected, '${args}'
	}
}

// These tests run whole runs against local repositories. A fake `make` installs a fake `v` that
// writes snapshots with the markers check_snapshot needs, so no compiler is built.

const fake_makefile = 'all:\n\tcp fake_v.sh v\n\tchmod +x v\n'

const fake_v = '#!/bin/sh
# Stands in for `v -o <file> -cross [-os windows -cc msvc] cmd/v`, run at the checkout root.
out=
target=nix
while [ \$# -gt 0 ]; do
	case "\$1" in
	-o) out=\$2; shift ;;
	windows) target=windows ;;
	esac
	shift
done
{
	echo "// Turned ON custom defines: no_backtrace,cross"
	echo "#define CUSTOM_DEFINE_cross"
	if [ \$target = nix ]; then
		echo "typedef i32 __v_int;"
		echo "#define __V_HEADERLESS_LIBC 0"
	fi
	echo "// \$target"
	cat compiler.txt
	yes "// filler" | head -n 5001
} > "\$out"
'

struct Fixture {
	root       string
	v_upstream string
	vc_remote  string
	first      string
}

fn fx_git(args []string) string {
	mut command := ['git', '-c', 'user.name=Test', '-c', 'user.email=test@example.invalid', '-c',
		'init.defaultBranch=master', '-c', 'commit.gpgsign=false']
	command << args
	result := os.exec(command)
	assert result.exit_code == 0, '${args}: ${result.output}'
	return result.output.trim_space()
}

fn fx_commit(repo string, files map[string]string, message string) string {
	for path, content in files {
		full := os.join_path(repo, path)
		os.mkdir_all(os.dir(full)) or { panic(err) }
		os.write_file(full, content) or { panic(err) }
	}
	fx_git(['-C', repo, 'add', '--all'])
	fx_git(['-C', repo, 'commit', '--quiet', '-m', message])
	return fx_git(['-C', repo, 'rev-parse', 'HEAD'])
}

fn new_fixture(name string) Fixture {
	// Keep the user's Git configuration out of both the fixture and the runs.
	os.setenv('GIT_CONFIG_GLOBAL', os.path_devnull, true)
	os.setenv('GIT_CONFIG_NOSYSTEM', '1', true)
	root := os.join_path(os.vtmp_dir(), 'gen_vc_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	v_upstream := os.join_path(root, 'v-upstream')
	fx_git(['init', '--quiet', v_upstream])
	first := fx_commit(v_upstream, {
		'Makefile':     fake_makefile
		'fake_v.sh':    fake_v
		'compiler.txt': 'compiler 1\n'
		'README.md':    'V\n'
	}, 'first compiler')
	vc_work := os.join_path(root, 'vc-work')
	fx_git(['init', '--quiet', vc_work])
	fx_commit(vc_work, {
		'README.md': 'vc\n'
		'v.c':       'old\n'
		'v_win.c':   'old\n'
	}, '[v:master] ${first} - first compiler')
	vc_remote := os.join_path(root, 'vc.git')
	fx_git(['clone', '--quiet', '--bare', vc_work, vc_remote])
	return Fixture{
		root:       root
		v_upstream: v_upstream
		vc_remote:  vc_remote
		first:      first
	}
}

fn (f Fixture) runner(mode Mode, name string) Runner {
	return Runner{
		config: Config{
			work_dir:              os.join_path(f.root, name)
			v_dir:                 os.join_path(f.root, name, 'v')
			mode:                  mode
			v_url:                 f.v_upstream
			vc_url:                f.vc_remote
			push_user:             bot_name
			build_timeout_minutes: 5
			retry_failed_minutes:  60
		}
		log:    Log{
			echo: false
		}
	}
}

fn (f Fixture) vc_master() string {
	return fx_git(['-C', f.vc_remote, 'rev-parse', 'master'])
}

fn (f Fixture) vc_show(spec string) string {
	return fx_git(['-C', f.vc_remote, 'show', spec])
}

fn run_log(r Runner) string {
	return r.log.lines.join('\n')
}

fn test_dry_run_commits_locally_and_push_mode_publishes_once() {
	f := new_fixture('flow')
	defer {
		os.rmdir_all(f.root) or {}
	}
	initial := f.vc_master()
	target := fx_commit(f.v_upstream, {
		'compiler.txt': 'compiler 2\n'
	}, 'cgen: change the compiler (#2)')
	mut dry := f.runner(.dry_run, 'dry')
	planned := dry.run(false)
	assert planned.outcome == .would_publish, run_log(dry)
	assert planned.v_commit == target
	assert f.vc_master() == initial
	dry_vc := os.join_path(f.root, 'dry', 'vc.git')
	assert fx_git(['-C', dry_vc, 'log', '-1', '--format=%B', planned.vc_commit]) == '[v:master] ${target} - cgen: change the compiler (#2)'
	assert fx_git(['-C', dry_vc, 'log', '-1', '--format=%an <%ae> %P', planned.vc_commit]) == '${bot_name} <${bot_email}> ${initial}'
	assert dry.run(false).outcome == .unchanged
	mut push := f.runner(.push, 'push')
	published := push.run(false)
	assert published.outcome == .published, run_log(push)
	assert f.vc_master() == published.vc_commit
	assert f.vc_show('master^') == f.vc_show(initial)
	assert fx_git(['-C', f.vc_remote, 'ls-tree', '--name-only', 'master']) == 'README.md\nv.c\nv_win.c'
	assert f.vc_show('master:README.md') == 'vc'
	v_c := f.vc_show('master:v.c')
	v_win_c := f.vc_show('master:v_win.c')
	assert v_c.starts_with(commit_hash_line(target))
	assert v_win_c.starts_with(commit_hash_line(target))
	assert v_c.contains('\n// nix\ncompiler 2\n')
	assert v_win_c.contains('\n// windows\ncompiler 2\n')
	// The dry run and the published run built the same snapshot.
	assert fx_git(['-C', dry_vc, 'rev-parse', '${planned.vc_commit}^{tree}']) == fx_git([
		'-C',
		f.vc_remote,
		'rev-parse',
		'master^{tree}',
	])
	assert push.run(false).outcome == .up_to_date
	assert push.run(false).outcome == .unchanged
	// A lock update, docs, and workflows never cause a new snapshot.
	fx_commit(f.v_upstream, {
		'thirdparty/tccbin_automation/bootstrap/vc.lock':              'commit=x\n'
		'thirdparty/tccbin_automation/tests/workflow_contract_test.v': '// x\n'
		'.github/workflows/update_tccbin.yml':                         'x: 1\n'
		'README.md':                                                   'V 2\n'
	}, 'tccbin: update vc.lock')
	ignored := push.run(false)
	assert ignored.outcome == .ignored, run_log(push)
	assert f.vc_master() == published.vc_commit
	// The next compiler change is published on top.
	next := fx_commit(f.v_upstream, {
		'compiler.txt': 'compiler 3\n'
	}, 'checker: next')
	again := push.run(false)
	assert again.outcome == .published, run_log(push)
	assert f.vc_show('master:v.c').starts_with(commit_hash_line(next))
	assert fx_git(['-C', f.vc_remote, 'rev-list', '--count', 'master']) == '3'
}

fn test_dry_run_compares_with_the_published_snapshot_of_the_same_commit() {
	f := new_fixture('verify')
	defer {
		os.rmdir_all(f.root) or {}
	}
	target := fx_commit(f.v_upstream, {
		'compiler.txt': 'compiler 2\n'
	}, 'cgen: change the compiler')
	mut push := f.runner(.push, 'push')
	assert push.run(false).outcome == .published, run_log(push)
	mut dry := f.runner(.dry_run, 'dry')
	verified := dry.run(false)
	assert verified.outcome == .verified, run_log(dry)
	assert dry.run(false).outcome == .unchanged
	// A snapshot of the same commit published by hand, with other bytes in v.c only.
	hand := os.join_path(f.root, 'hand')
	fx_git(['clone', '--quiet', f.vc_remote, hand])
	v_win_c := os.read_file(os.join_path(hand, 'v_win.c')) or { panic(err) }
	fx_commit(hand, {
		'v.c': commit_hash_line(target) + '// by hand\n'
	}, '[v:master] ${target} - regenerate v.c')
	assert os.read_file(os.join_path(hand, 'v_win.c')) or { panic(err) } == v_win_c
	fx_git(['-C', hand, 'push', '--quiet', 'origin', 'HEAD:master'])
	differs := dry.run(false)
	assert differs.outcome == .differs, run_log(dry)
	assert differs.message.ends_with(' in v.c'), differs.message
}

fn test_publish_skips_a_snapshot_that_master_moved_past() {
	f := new_fixture('stale')
	defer {
		os.rmdir_all(f.root) or {}
	}
	initial := f.vc_master()
	target := fx_commit(f.v_upstream, {
		'compiler.txt': 'compiler 2\n'
	}, 'cgen: change the compiler')
	mut push := f.runner(.push, 'push')
	prepared := push.prepare(false) or { panic('${err}\n${run_log(push)}') }
	assert prepared.outcome == .would_publish
	assert prepared.v_commit == target
	newer := fx_commit(f.v_upstream, {
		'compiler.txt': 'compiler 3\n'
	}, 'cgen: change it again')
	stale := push.publish(prepared) or { panic('${err}\n${run_log(push)}') }
	assert stale.outcome == .stale
	assert stale.message.contains(newer)
	assert f.vc_master() == initial
	next := push.run(false)
	assert next.outcome == .published, run_log(push)
	assert next.v_commit == newer
	assert f.vc_show('master:v.c').starts_with(commit_hash_line(newer))
}

fn test_a_failed_build_waits_for_a_new_commit_or_the_retry_delay() {
	f := new_fixture('failed')
	defer {
		os.rmdir_all(f.root) or {}
	}
	initial := f.vc_master()
	fx_commit(f.v_upstream, {
		'Makefile': 'all:\n\tfalse\n'
	}, 'break the build')
	mut push := f.runner(.push, 'push')
	failed := push.run(false)
	assert failed.outcome == .failed
	assert failed.message.starts_with('building V failed'), failed.message
	waiting := push.run(false)
	assert waiting.outcome == .unchanged
	assert waiting.message.contains('failed at'), waiting.message
	// Polling during the backoff must not turn a failed key into a completed key.
	push.failed_at = push.failed_at.add(-61 * time.minute)
	retried := push.run(false)
	assert retried.outcome == .failed, run_log(push)
	assert retried.message.starts_with('building V failed'), retried.message
	assert push.run(true).outcome == .failed
	assert f.vc_master() == initial
	// Restoring the Makefile alone would leave nothing to regenerate since the published source.
	fixed := fx_commit(f.v_upstream, {
		'Makefile':     fake_makefile
		'compiler.txt': 'compiler 2\n'
	}, 'fix the build')
	published := push.run(false)
	assert published.outcome == .published, run_log(push)
	assert published.v_commit == fixed
}

fn test_a_failed_forced_run_retries_a_previously_completed_key() {
	f := new_fixture('forced_failed')
	saved_failure := os.getenv('VCGEN_TEST_FAIL_BUILD')
	os.unsetenv('VCGEN_TEST_FAIL_BUILD')
	defer {
		if saved_failure == '' {
			os.unsetenv('VCGEN_TEST_FAIL_BUILD')
		} else {
			os.setenv('VCGEN_TEST_FAIL_BUILD', saved_failure, true)
		}
		os.rmdir_all(f.root) or {}
	}
	initial := f.vc_master()
	fx_commit(f.v_upstream, {
		'Makefile':     fake_makefile.replace('all:\n', 'all:\n\t@test "\$\$VCGEN_TEST_FAIL_BUILD" != 1\n')
		'compiler.txt': 'compiler 2\n'
	}, 'allow a transient build failure')
	mut dry := f.runner(.dry_run, 'dry')
	assert dry.run(false).outcome == .would_publish, run_log(dry)
	os.setenv('VCGEN_TEST_FAIL_BUILD', '1', true)
	assert dry.run(true).outcome == .failed, run_log(dry)
	os.unsetenv('VCGEN_TEST_FAIL_BUILD')
	waiting := dry.run(false)
	assert waiting.outcome == .unchanged
	assert waiting.message.contains('failed at'), waiting.message
	dry.failed_at = dry.failed_at.add(-61 * time.minute)
	assert dry.run(false).outcome == .would_publish, run_log(dry)
	assert dry.run(false).outcome == .unchanged
	assert f.vc_master() == initial
}

module testing

import os
import rand

fn seed_test_root(name string) !string {
	root := os.join_path(os.temp_dir(), 'vtest-seed-${name}-${rand.ulid()}')
	os.mkdir_all(root)!
	return root
}

fn restore_test_seed_env(previous ?string) {
	if value := previous {
		os.setenv(test_seed_env, value, true)
	} else {
		os.unsetenv(test_seed_env)
	}
}

fn test_parse_test_seed_values() ! {
	assert parse_test_seed('')! == TestSeedRequest{}
	assert parse_test_seed('  ')! == TestSeedRequest{}
	assert parse_test_seed('42')! == TestSeedRequest{
		kind:  .fixed
		value: 42
	}
	assert parse_test_seed(' 42 ')!.value == 42
	assert parse_test_seed('random')!.kind == .random
	// 0 is the other spelling of a random seed.
	assert parse_test_seed('0')!.kind == .random
	assert parse_test_seed(max_u64.str())!.value == max_u64
	if _ := parse_test_seed('abc') {
		assert false, 'invalid seed text must be rejected'
	}
	if _ := parse_test_seed('18446744073709551616') {
		assert false, 'an overflowing seed must be rejected'
	}
	if _ := parse_test_seed('Random') {
		assert false, 'the random marker is lowercase'
	}
}

fn test_seed_option_wins_over_the_environment() ! {
	assert request_test_seed('7', '9')! == TestSeedRequest{
		kind:  .fixed
		value: 7
	}
	assert request_test_seed('', '9')! == TestSeedRequest{
		kind:  .fixed
		value: 9
	}
	assert request_test_seed('random', '9')!.kind == .random
	assert request_test_seed('', 'random')!.kind == .random
	assert request_test_seed('', '')!.kind == .unset
}

fn test_random_seed_resolution_is_persisted() ! {
	root := seed_test_root('random')!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, test_seed_file_name)
	request := TestSeedRequest{ kind: .random }
	first := resolve_test_seed(request, read_persisted_test_seed(path), fn () u64 {
		return 111
	})
	assert first == 111
	save_test_seed(path, first)!
	assert read_persisted_test_seed(path) == 111
	// A resumed random session reuses the kept seed instead of drawing another one.
	second := resolve_test_seed(request, read_persisted_test_seed(path), fn () u64 {
		return 222
	})
	assert second == 111, 'a resumed random session must reuse its kept seed'
	// An explicit seed always wins over the kept one.
	explicit := resolve_test_seed(TestSeedRequest{
		kind:  .fixed
		value: 5
	}, read_persisted_test_seed(path), fn () u64 {
		return 222
	})
	assert explicit == 5
	// 0 is never a concrete seed.
	assert resolve_test_seed(request, 0, fn () u64 {
		return 0
	}) == 1
	assert resolve_test_seed(TestSeedRequest{}, 7, fn () u64 {
		return 222
	}) == 0
}

fn test_setup_test_seed_exports_and_keeps_the_seed() ! {
	root := seed_test_root('setup')!
	defer {
		os.rmdir_all(root) or {}
	}
	previous := os.getenv_opt(test_seed_env)
	defer {
		restore_test_seed_env(previous)
	}
	os.unsetenv(test_seed_env)
	mut ts := TestSession{
		resume_dir: root
	}
	ts.setup_test_seed('42', '', fn () u64 {
		return 7
	})!
	assert ts.seed == 42
	assert os.getenv(test_seed_env) == '42'
	assert read_persisted_test_seed(os.join_path(root, test_seed_file_name)) == 42
	// The option wins over the variable.
	mut other := TestSession{
		resume_dir: root
	}
	other.setup_test_seed('7', '9', fn () u64 {
		return 0
	})!
	assert other.seed == 7
	assert os.getenv(test_seed_env) == '7'
}

fn test_setup_test_seed_does_nothing_when_unset() ! {
	root := seed_test_root('unset')!
	defer {
		os.rmdir_all(root) or {}
	}
	previous := os.getenv_opt(test_seed_env)
	defer {
		restore_test_seed_env(previous)
	}
	os.unsetenv(test_seed_env)
	mut ts := TestSession{
		resume_dir: root
	}
	ts.setup_test_seed('', '', fn () u64 {
		return 999
	})!
	assert ts.seed == 0, 'an unseeded session must not draw a seed'
	assert os.getenv(test_seed_env) == ''
	assert !os.exists(os.join_path(root, test_seed_file_name))
}

fn test_resume_records_keep_seeded_runs_apart() ! {
	root := seed_test_root('resume')!
	defer {
		os.rmdir_all(root) or {}
	}
	file := os.join_path(root, 'a_test.v')
	os.write_file(file, 'fn test_ok() {}\n')!
	mut ts := TestSession{
		vexe:         os.executable()
		will_compile: true
		exec_mode:    .compile_and_run
		resume_dir:   os.join_path(root, 'progress')
		seed:         111
	}
	first := ts.test_resume(file)!
	assert !first.passed
	assert first.contents.contains('seed: 111')
	first.save()!
	assert ts.test_resume(file)!.passed
	ts.seed = 222
	second := ts.test_resume(file)!
	assert !second.passed
	assert second.path != first.path
	// An unseeded session keeps the record format it had before seeds existed.
	ts.seed = 0
	unseeded := ts.test_resume(file)!
	assert !unseeded.passed
	assert !unseeded.contents.contains('seed:')
}

fn test_failure_messages_name_the_seed() {
	mut ts := TestSession{
		nmessages: chan LogMessage{cap: 10}
		seed:      123
	}
	ts.append_message(.fail, 'boom', MessageThreadContext{})
	failed := <-ts.nmessages
	assert failed.message == 'boom\nseed: 123 (rerun with -seed 123)'
	ts.append_message(.ok, 'fine', MessageThreadContext{})
	passed := <-ts.nmessages
	assert passed.message == 'fine'
	assert test_seed_message(123) == 'seed: 123 (rerun with -seed 123)'
}

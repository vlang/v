module testing

import os
import strconv

// test_seed_env is the environment variable that carries the seed of the session to every
// test process. It is also the fallback setting of the `-seed` option.
pub const test_seed_env = 'VTEST_SEED'

// test_seed_file_name is the record that keeps the seed in VTEST_RESUME_DIR, so that the
// retries and the resumed runs of a random session repeat the same seed.
const test_seed_file_name = 'seed'

// TestSeedKind is what a `-seed` or VTEST_SEED value asks for.
pub enum TestSeedKind {
	unset  // neither the option nor the variable was given
	fixed  // a concrete seed was given
	random // `random` or 0: one seed is drawn for the whole session
}

// TestSeedRequest is a parsed `-seed` or VTEST_SEED value.
pub struct TestSeedRequest {
pub:
	kind  TestSeedKind
	value u64 // the seed of a .fixed request
}

// parse_test_seed parses one `-seed`/VTEST_SEED value: a positive u64, `random`, or 0,
// which also asks for a random seed. An empty value means unset.
pub fn parse_test_seed(text string) !TestSeedRequest {
	trimmed := text.trim_space()
	if trimmed == '' {
		return TestSeedRequest{}
	}
	if trimmed == 'random' {
		return TestSeedRequest{ kind: .random }
	}
	value := strconv.atou64(trimmed) or {
		return error('invalid seed `${trimmed}`: expected a u64, `random`, or 0')
	}
	if value == 0 {
		return TestSeedRequest{ kind: .random }
	}
	return TestSeedRequest{
		kind:  .fixed
		value: value
	}
}

// request_test_seed returns the seed request of the `-seed` option, or of VTEST_SEED when
// the option is absent: the option wins. Both empty make an unset request.
pub fn request_test_seed(option string, env string) !TestSeedRequest {
	for text in [option, env] {
		if text.trim_space() != '' {
			return parse_test_seed(text)
		}
	}
	return TestSeedRequest{}
}

// resolve_test_seed returns the concrete seed of the session, or 0 when it is unset.
// A random request reuses `persisted` when it is not 0, and draws one otherwise. 0 is
// never a concrete seed, so a drawn 0 becomes 1.
pub fn resolve_test_seed(request TestSeedRequest, persisted u64, draw fn () u64) u64 {
	return match request.kind {
		.unset { u64(0) }
		.fixed { request.value }
		.random {
			if persisted != 0 {
				persisted
			} else {
				drawn := draw()
				if drawn == 0 { u64(1) } else { drawn }
			}
		}
	}
}

// test_seed_message is the line that lets a failed run be repeated with the same seed.
pub fn test_seed_message(seed u64) string {
	return 'seed: ${seed} (rerun with -seed ${seed})'
}

// test_seed_path returns the record that keeps the seed of this session, or '' without a
// resume directory.
fn (ts &TestSession) test_seed_path() string {
	if ts.resume_dir == '' {
		return ''
	}
	return os.join_path(ts.resume_dir, test_seed_file_name)
}

// read_persisted_test_seed returns the seed kept at `path`, or 0 when there is no readable
// one.
pub fn read_persisted_test_seed(path string) u64 {
	if path == '' {
		return 0
	}
	text := os.read_file(path) or { return 0 }
	return strconv.atou64(text.trim_space()) or { u64(0) }
}

// save_test_seed keeps `seed` at `path` for the resumed runs of the session. The record is
// replaced only once its new contents are complete, as the resume records are.
pub fn save_test_seed(path string, seed u64) ! {
	if path == '' || seed == 0 {
		return
	}
	os.mkdir_all(os.dir(path))!
	tmp_path := '${path}.${os.getpid()}.tmp'
	defer {
		os.rm(tmp_path) or {}
	}
	os.write_file(tmp_path, '${seed}\n')!
	replace_record(tmp_path, path)!
}

// setup_test_seed resolves `-seed`/VTEST_SEED for the session, exports the chosen seed to
// every test process, and keeps it for the retries and resumed runs of a random session.
// It does nothing when no seed was requested, so an unseeded session stays as it was.
pub fn (mut ts TestSession) setup_test_seed(option string, env string, draw fn () u64) ! {
	request := request_test_seed(option, env)!
	if request.kind == .unset {
		return
	}
	seed_path := ts.test_seed_path()
	mut persisted := u64(0)
	if request.kind == .random {
		persisted = read_persisted_test_seed(seed_path)
	}
	ts.seed = resolve_test_seed(request, persisted, draw)
	os.setenv(test_seed_env, ts.seed.str(), true)
	save_test_seed(seed_path, ts.seed)!
}

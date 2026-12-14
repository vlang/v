module verify

import os
import rand

fn C.lchmod(path &char, mode u32) i32

fn test_proof_cache_rejects_a_link_that_passes_every_other_check() ! {
	directory := os.join_path(os.temp_dir(), 'v_verify_cache_test_${rand.uuid_v4()}')
	os.mkdir(directory, mode: 0o700)!
	defer { os.rmdir_all(directory) or {} }
	cache := ProofCache{ directory: directory, key: proof_cache_key('query', 'identity', SolverConfig{}) }
	// A link's size is the length of its target, and macOS lets a link have its own mode,
	// so only the file-type check rejects this link to a valid record.
	target := 'r'.repeat(cache.record().len)
	os.write_file(os.join_path(directory, target), cache.record())!
	os.symlink(target, cache.path())!
	assert C.lchmod(&char(cache.path().str), 0o600) == 0
	link := os.lstat(cache.path())!
	assert link.get_filetype() == .symbolic_link
	assert link.size == u64(cache.record().len)
	assert link.mode & 0o777 == 0o600
	assert !cache.contains_proof()
}

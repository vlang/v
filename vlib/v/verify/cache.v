module verify

import crypto.sha256
import os
import rand

const proof_cache_schema = 'v.verify exact unsat cache v1'
const max_solver_identity_bytes = u64(1024 * 1024 * 1024)

// Cache entries are trusted local memoized solver answers, not proof certificates.
// The exact fixed record detects truncation or corruption; it is not a signature
// against a writer who controls the directory or the solver installation.
struct ProofCache {
	directory string
	key       string
	identity  string
	snapshot  os.Stat
	context   string
}

fn prepare_proof_cache(executable string, query string, config SolverConfig) !ProofCache {
	mut solver := Solver{ executable: executable, config: config }
	return solver.proof_cache(query)
}

fn (mut solver Solver) proof_cache(query string) !ProofCache {
	config := solver.config
	if solver.cache_directory == '' {
		if os.is_link(config.cache_dir) {
			return error('proof cache directory must not be a symbolic link')
		}
		os.mkdir_all(config.cache_dir, mode: 0o700)!
		solver.cache_directory = os.abs_path(config.cache_dir)
	}
	validate_proof_cache_directory(solver.cache_directory)!
	before := os.stat(solver.executable)!
	context := solver_cache_context()
	if solver.cache_identity == '' || !same_solver_snapshot(before, solver.cache_snapshot)
		|| context != solver.cache_context {
		identity := solver_cache_identity(solver.executable, config)!
		after := os.stat(solver.executable)!
		if !same_solver_snapshot(before, after) || context != solver_cache_context() {
			return error('solver installation or environment changed while computing its cache identity')
		}
		solver.cache_identity = identity
		solver.cache_snapshot = after
		solver.cache_context = context
	}
	return ProofCache{
		directory: solver.cache_directory
		key:       proof_cache_key(query, solver.cache_identity, config)
		identity:  solver.cache_identity
		snapshot:  solver.cache_snapshot
		context:   solver.cache_context
	}
}

fn validate_proof_cache_directory(directory string) ! {
	stat := os.lstat(directory)!
	if stat.get_filetype() != .directory {
		return error('proof cache path must be a directory, not a symbolic link')
	}
	$if !windows {
		if stat.uid != u32(os.geteuid()) || (stat.mode & 0o022) != 0 {
			return error('proof cache directory must be owned by the current user and not writable by other users')
		}
	}
}

fn solver_cache_identity(executable string, config SolverConfig) !string {
	path := os.real_path(executable)
	digest := solver_file_digest(path)!
	version_arguments := if config.kind == .z3 { ['-version'] } else { ['--version'] }
	version := run_solver_process(executable, version_arguments, config)!
	validate_solver_exit(version)!
	if version.stdout.trim_space() == '' || version.stdout.len > 16 * 1024 {
		return error('solver did not report a bounded version identity for the proof cache')
	}
	// Preserve the invocation path too: wrappers can use their own argv[0].
	return hash_cache_parts([os.abs_path(executable), path, digest, version.stdout,
		solver_cache_context()])
}

fn solver_cache_context() string {
	// Include the effective environment because wrappers, dynamic-library lookup,
	// and solver startup options can depend on it. Executable installations and
	// their external dependencies must still be trusted, as on an uncached run.
	environment := os.environ()
	mut names := environment.keys()
	names.sort()
	mut parts := [os.getwd()]
	for name in names {
		parts << name
		parts << environment[name]
	}
	return hash_cache_parts(parts)
}

fn same_solver_snapshot(first os.Stat, second os.Stat) bool {
	return first.dev == second.dev && first.inode == second.inode && first.size == second.size
		&& first.mtime == second.mtime && first.ctime == second.ctime && first.mode == second.mode
}

fn solver_file_digest(path string) !string {
	before := os.stat(path)!
	if before.get_filetype() != .regular || before.size == 0 || before.size > max_solver_identity_bytes {
		return error('solver executable is not a bounded regular file')
	}
	mut file := os.open(path)!
	defer { file.close() }
	mut digest := sha256.new()
	mut buffer := []u8{len: 64 * 1024}
	mut total := u64(0)
	for {
		read := file.read(mut buffer) or {
			if err is os.Eof { break }
			return err
		}
		if read <= 0 { break }
		total += u64(read)
		if total > max_solver_identity_bytes {
			return error('solver executable grew beyond the proof-cache identity limit')
		}
		digest.write(buffer[..read])!
	}
	after := os.stat(path)!
	if !same_solver_snapshot(before, after) || total != before.size {
		return error('solver executable changed while computing its cache identity')
	}
	return digest.sum([]).hex()
}

fn hash_cache_parts(parts []string) string {
	mut digest := sha256.new()
	for part in parts {
		// Length-prefixing preserves boundaries even for arbitrary query/version bytes.
		digest.write('${part.len}:'.bytes()) or { panic(err) }
		digest.write(part.bytes()) or { panic(err) }
	}
	return digest.sum([]).hex()
}

fn proof_cache_key(query string, identity string, config SolverConfig) string {
	return hash_cache_parts([proof_cache_schema, 'proof', query, config.kind.str(), identity,
		config.resource_limit.str(), config.timeout_ms.str(),
		solver_arguments('<query>', config).join('\n')])
}

fn (cache ProofCache) record() string {
	return '${proof_cache_schema}\n${cache.key}\nunsat\n'
}

fn (cache ProofCache) path() string {
	return os.join_path(cache.directory, '${cache.key}.proof')
}

fn (cache ProofCache) contains_proof() bool {
	if cache.key == '' { return false }
	validate_proof_cache_directory(cache.directory) or { return false }
	stat := os.lstat(cache.path()) or { return false }
	if stat.get_filetype() != .regular || stat.nlink != 1 || stat.size != u64(cache.record().len) {
		return false
	}
	$if !windows {
		if stat.uid != u32(os.geteuid()) || (stat.mode & 0o022) != 0 { return false }
	}
	// Read only the exact bounded record length; no parser defaults can mean proof.
	mut file := os.open_file(cache.path(), 'rb') or { return false }
	defer { file.close() }
	mut buffer := []u8{len: cache.record().len + 1}
	read := file.read(mut buffer) or { return false }
	return read == cache.record().len && buffer[..read].bytestr() == cache.record()
}

fn (cache ProofCache) store_proof(executable string) ! {
	if cache.key == '' { return }
	validate_proof_cache_directory(cache.directory)!
	if !same_solver_snapshot(os.stat(executable)!, cache.snapshot)
		|| solver_cache_context() != cache.context {
		return error('solver identity changed during proof checking; result was not cached')
	}
	if cache.contains_proof() { return }
	// The temporary file lives in the destination directory, so rename publishes
	// a complete record atomically. Concurrent identical writers are harmless.
	// Its name stays short: the cache directory can already be near the Windows
	// path length limit, and a key-sized name pushed it over.
	temporary := os.join_path(cache.directory, '${rand.uuid_v4()}.tmp')
	defer { os.rm(temporary) or {} }
	write_proof_record(temporary, cache.record())!
	// A symlink or non-regular existing entry is never followed or overwritten.
	if existing := os.lstat(cache.path()) {
		if existing.get_filetype() != .regular { return }
	}
	$if windows {
		// `os.rename` never replaces an existing file on Windows, so an invalid record
		// (such as one an older build wrote with CRLF) would block the cache for good.
		windows_replace_proof_file(temporary, cache.path())!
	} $else {
		os.rename(temporary, cache.path())!
	}
}

// write_proof_record creates `path` exclusively and writes the exact record bytes.
// Binary mode matters on Windows: text mode turns every newline into CRLF, and
// contains_proof compares both the size and the bytes.
fn write_proof_record(path string, record string) ! {
	mut file := os.open_file(path, 'wbx', 0o600)!
	defer { file.close() }
	if file.write_string(record)! != record.len {
		return error('incomplete proof cache write')
	}
}

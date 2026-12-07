module driver

import os
import crypto.sha256
import v.modulecache
import v.tempname
import v.cmdexec
import time

fn v3_shared_file_metadata_identity(metadata string) string {
	// Source-signature memoization prefixes metadata with the V build hash.
	// Object sharing identifies the C compiler file independently of that build.
	return metadata.all_after(':')
}

fn v3_shared_file_identity(path string) string {
	metadata := modulecache.file_metadata_signature(path)
	if metadata != '' { return 'metadata=' + v3_shared_file_metadata_identity(metadata) }
	content := os.read_file(path) or { return 'missing' }
	return 'content=' + sha256.hexhash(content)
}

fn v3_shared_c_compiler_identity(compiler string) string {
	mut stats := CObjectCacheStats{}
	return v3_shared_c_compiler_identity_memo(compiler, mut stats)
}

fn v3_shared_c_compiler_identity_memo(compiler string, mut stats CObjectCacheStats) string {
	path := os.real_path(os.find_abs_path_of_executable(compiler) or { compiler })
	version := c_compiler_answer(path, mut stats)
	return '${path}\t${v3_shared_file_identity(path)}\t${version.exit_code}\t${version.output.replace('\n', ' ')}'
}

// c_compiler_answer is v3_c_compiler_version, which starts a compiler, remembered in `stats`
// for the build that they belong to.
fn c_compiler_answer(path string, mut stats CObjectCacheStats) os.Result {
	if known := stats.compiler_answers[path] {
		return known
	}
	answer := v3_c_compiler_version(path, stats.vroot)
	stats.compiler_answers[path] = answer
	return answer
}

// v3_c_compiler_version is the answer of `path --version`. A compiler shim such as
// /usr/bin/cc answers for the toolchain it selects, so it is asked every time. The
// bundled TinyCC is the compiler itself: its answer is recorded with the identity of
// its file (see v3_tcc_probe_marker) and read back while the file is unchanged.
fn v3_c_compiler_version(path string, vroot string) os.Result {
	bundled_tcc := os.file_name(path) == 'tcc.exe' && os.file_name(os.dir(path)) == 'tcc'
		&& os.file_name(os.dir(os.dir(path))) == 'thirdparty'
	marker := if bundled_tcc {
		v3_tcc_probe_marker('version', path, ['--version'], vroot)
	} else {
		''
	}
	if marker.len > 0 {
		if recorded := os.read_file(marker) {
			if recorded.starts_with('0\n') {
				return os.Result{
					exit_code: 0
					output:    recorded[2..]
				}
			}
		}
	}
	version := cmdexec.run(path, ['--version'])
	if marker.len > 0 && version.exit_code == 0 {
		os.mkdir_all(os.dir(marker)) or {}
		// Readers take the record whole or not at all.
		staged := '${marker}.${os.getpid()}.tmp'
		os.write_file(staged, '0\n${version.output}') or {}
		os.mv(staged, marker) or { os.rm(staged) or {} }
	}
	return version
}

// Compiler-specific interfaces are regenerated before looking here. Sharing an
// object requires identical C, C compiler, flags, and native dependency contents.
fn v3_shared_module_object(entry modulecache.Entry, compiler V3CachedObjectCompiler, source string, compile_signature string, dependencies map[string]string) modulecache.Entry {
	return v3_shared_module_object_hashed(entry, compiler, sha256.hexhash(source), compile_signature,
		dependencies)
}

// v3_shared_module_object_hashed is v3_shared_module_object for C source whose
// SHA-256 digest is `source_hash`.
fn v3_shared_module_object_hashed(entry modulecache.Entry, compiler V3CachedObjectCompiler, source_hash string, compile_signature string, dependencies map[string]string) modulecache.Entry {
	identity := if compiler.identity != '' {
		compiler.identity
	} else {
		v3_shared_c_compiler_identity(compiler.path)
	}
	mut inputs := ['shared-module-object-v1', os.file_name(entry.c_source), source_hash, identity,
		compile_signature, os.getwd()]
	mut paths := dependencies.keys()
	paths.sort()
	for path in paths {
		// V interfaces already contributed their declarations to the generated C.
		// Their configuration directory changes when the V compiler is rebuilt.
		if path.ends_with('.vh') && os.dir(path) == os.dir(entry.object) { continue }
		inputs << [path, dependencies[path]]
	}
	key := sha256.hexhash(inputs.join('\x00'))
	base := os.join_path(os.dir(os.dir(entry.object)), '.shared_objects', key)
	return modulecache.Entry{
		object:       base + '.o'
		c_source:     base + '.c'
		object_stamp: base + '.sha256'
	}
}

// v3_restore_shared_module_object links the pooled object of the C `source`, whose
// digest is `source_hash`, into `entry`. The pooled C must be that source: the
// files are compared, and only the object is hashed.
fn v3_restore_shared_module_object(pooled modulecache.Entry, entry modulecache.Entry, source string, source_hash string) bool {
	stamp := os.read_file(pooled.object_stamp) or { return false }
	if !stamp.ends_with('\nsource=${source_hash}\n') {
		return false
	}
	c_source := os.read_file(pooled.c_source) or { return false }
	if c_source != source {
		return false
	}
	object := os.read_file(pooled.object) or { return false }
	if stamp != 'object=${sha256.hexhash(object)}\nsource=${source_hash}\n' {
		return false
	}
	v3_link_cache_artifact(pooled.c_source, entry.c_source) or { return false }
	v3_link_cache_artifact(pooled.object, entry.object) or { return false }
	v3_record_shared_module_pool(pooled, entry)
	return true
}

// v3_publish_shared_module_object pools the object of `entry`, compiled from C
// whose digest is `source_hash`. A pooled C file that is not that source, as one
// that another build replaced, does not match the stamp, and is not restored.
fn v3_publish_shared_module_object(pooled modulecache.Entry, entry modulecache.Entry, source_hash string) {
	// This secondary index is optional: a failed publication must not invalidate
	// the successfully compiled object in the current compiler's configuration.
	os.mkdir_all(os.dir(pooled.object)) or { return }
	v3_link_cache_artifact(entry.c_source, pooled.c_source) or { return }
	v3_link_cache_artifact(entry.object, pooled.object) or { return }
	object := os.read_file(pooled.object) or { return }
	tmp := '${pooled.object_stamp}.tmp.${tempname.unique_token()}'
	os.write_file(tmp, 'object=${sha256.hexhash(object)}\nsource=${source_hash}\n') or {
		os.rm(tmp) or {}
		return
	}
	os.mv(tmp, pooled.object_stamp) or {
		os.rm(tmp) or {}
		return
	}
	v3_record_shared_module_pool(pooled, entry)
}

// The per-configuration artifact can retire this optional copy once no other
// configuration links to it.
fn v3_record_shared_module_pool(pooled modulecache.Entry, entry modulecache.Entry) {
	key := os.file_name(pooled.object).all_before_last('.o')
	os.write_file(entry.object + '.pool', key) or {}
}

fn v3_link_cache_artifact(source string, destination string) ! {
	tmp := '${destination}.tmp.${tempname.unique_token()}'
	defer { os.rm(tmp) or {} }
	os.link(source, tmp) or { os.cp(source, tmp)! }
	v3_place_cache_file(tmp, destination)!
}

// v3_place_cache_file puts the `temporary` file that a build wrote in place of `destination`,
// and removes `temporary`. When that fails, a file that is already there is kept only when it
// is the same, as one that a concurrent build of the same module placed: another would belong
// to other C. On Windows, an antivirus or a linker can hold `destination` for a moment without
// sharing it, which is waited out.
fn v3_place_cache_file(temporary string, destination string) ! {
	for attempt in 0 .. 20 {
		v3_replace_cache_file(temporary, destination) or {
			if v3_same_file_contents(temporary, destination) {
				os.rm(temporary) or {}
				return
			}
			if os.user_os() != 'windows' || err.code() !in [5, 32] || attempt == 19 {
				os.rm(temporary) or {}
				return err
			}
			time.sleep(50 * time.millisecond)
			continue
		}
		return
	}
}

// v3_replace_cache_file renames `source` to `destination`, replacing the file that is there.
// Cache files can be hard links that other cache entries share, so `destination` gets another
// file, not other contents: `os.mv` copies into a file that exists on Windows.
fn v3_replace_cache_file(source string, destination string) ! {
	$if windows {
		windows_replace_file(source, destination)!
	} $else {
		os.rename(source, destination)!
	}
}

fn v3_same_file_contents(first string, second string) bool {
	first_contents := os.read_file(first) or { return false }
	second_contents := os.read_file(second) or { return false }
	return first_contents == second_contents
}

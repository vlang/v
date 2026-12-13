module modulecache

import os
import time
import v.util

fn test_file_signature_preserves_content_hash_across_partial_chunks() ! {
	root := os.join_path(os.vtmp_dir(), 'v3_file_signature_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'input.bin')
	assert file_signature(path) == ''
	os.write_file(path, '')!
	assert file_signature(path) == header_signature('')
	mut content := []u8{len: 2 * 64 * 1024 + 17, init: u8(index % 251)}
	os.write_file_array(path, content)!
	before := file_signature(path)
	assert before == header_signature(content.bytestr())
	content[content.len - 1] ^= 0xff
	os.write_file_array(path, content)!
	assert file_signature(path) == header_signature(content.bytestr())
	assert file_signature(path) != before
}

fn test_a_source_changed_during_the_build_is_not_published() ! {
	root := os.join_path(os.vtmp_dir(), 'sources_changed_during_build_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'source.v')
	os.write_file(source, 'module m\npub fn value() int { return 1 }\n')!
	time.sleep(20 * time.millisecond)
	// The build starts after the source was saved.
	enable_file_hash_memo(os.join_path(root, 'memo'))
	time.sleep(20 * time.millisecond)
	manager := new_manager(@VEXEROOT, 'sources_changed_salt', true, '', '')
	manager_at_root := Manager{
		...manager
		dir: os.join_path(root, 'cache')
	}
	dependency := os.join_path(root, 'dependency.h')
	os.write_file(dependency, '#define A 1\n')!
	entry := manager_at_root.write_header('m', [source], 'module m\n')!
	assert os.exists(entry.header_stamp)
	manager_at_root.write_stamp('m', [source], {
		dependency: file_signature(dependency)
	}, 'compile')!
	stamp := os.read_file(entry.object_stamp)!
	// The dependency changed during the build, so its metadata cannot vouch for it.
	assert stamp.contains('dependency=${dependency}\t${file_signature(dependency)}\t\n')

	// A save during the build leaves nothing that vouches for the new contents.
	os.write_file(source, 'module m\npub fn value() int { return 2 }\n')!
	again := manager_at_root.write_header('m', [source], 'module m\n')!
	assert !os.exists(again.header_stamp)
	manager_at_root.write_stamp('m', [source], map[string]string{}, 'compile')!
	assert !os.exists(entry.object_stamp)
	assert !file_changed_during_build(@FILE)
}

fn test_file_hash_memo_reuses_hashes_until_the_file_changes() {
	dir := os.join_path(os.vtmp_dir(), 'v3_modulecache_file_hashes_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	g_file_hash_memo = unsafe { nil }
	enable_file_hash_memo(os.join_path(dir, 'memo'))
	path := os.join_path(dir, 'input.h')
	os.write_file(path, 'int first;\n')!
	old := time.utc().unix() - 600
	os.utime(path, old, old)!
	first := file_signature(path)
	assert first == file_signature_uncached(path)
	digest := file_sha256(path) or { panic('no digest') }
	// The memo keeps both kinds of hashes, and a later build reads them back.
	memo_text := os.read_file(os.join_path(dir, 'memo', file_hash_memo_name, file_hash_memo_shard(path)))!
	assert memo_text.contains('fnv\t') && memo_text.contains('${first}\n')
	assert memo_text.contains('${digest}\n')
	g_file_hash_memo.loaded = map[string]int{}
	g_file_hash_memo.entries = map[string]string{}
	assert file_signature(path) == first
	// An edit changes the metadata, so the file is read again.
	time.sleep(100 * time.millisecond)
	os.write_file(path, 'int other;\n')!
	assert file_signature(path) == file_signature_uncached(path)
	assert file_signature(path) != first
	assert (file_sha256(path) or { '' }) != digest
}

fn test_file_hash_memo_skips_files_modified_during_the_build() {
	dir := os.join_path(os.vtmp_dir(), 'v3_modulecache_recent_hashes_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	g_file_hash_memo = unsafe { nil }
	enable_file_hash_memo(os.join_path(dir, 'memo'))
	path := os.join_path(dir, 'fresh.h')
	// Written after the memo started: its timestamp cannot tell a later
	// same-size edit apart, so it is hashed but not remembered.
	time.sleep(20 * time.millisecond)
	os.write_file(path, 'int fresh;\n')!
	first := file_signature(path)
	assert first == file_signature_uncached(path)
	assert 'fnv\t${path}' !in g_file_hash_memo.entries
}

fn test_build_start_time_is_one_time_for_all_threads() {
	mut threads := []thread (u64, u64){}
	for _ in 0 .. 8 {
		threads << spawn build_start_mtime()
	}
	seconds, nanoseconds := build_start_mtime()
	assert seconds > 0
	for t in threads {
		other_seconds, other_nanoseconds := t.wait()
		assert other_seconds == seconds
		assert other_nanoseconds == nanoseconds
	}
}

fn test_file_hash_memo_reads_only_the_shards_of_the_files_it_hashes() {
	dir := os.join_path(os.vtmp_dir(), 'v3_modulecache_hash_shards_${os.getpid()}')
	os.mkdir_all(os.join_path(dir, 'one'))!
	os.mkdir_all(os.join_path(dir, 'two'))!
	defer {
		os.rmdir_all(dir) or {}
	}
	g_file_hash_memo = unsafe { nil }
	enable_file_hash_memo(os.join_path(dir, 'memo'))
	g_file_hash_memo.loaded = map[string]int{}
	g_file_hash_memo.entries = map[string]string{}
	old := time.utc().unix() - 600
	mut paths := []string{}
	for name in ['one', 'two'] {
		path := os.join_path(dir, name, 'input.h')
		os.write_file(path, 'int ${name};\n')!
		os.utime(path, old, old)!
		paths << path
	}
	assert file_hash_memo_shard(os.join_path(dir, 'one', 'other.h')) == file_hash_memo_shard(paths[0])
	for path in paths {
		file_signature(path)
	}
	g_file_hash_memo.loaded = map[string]int{}
	g_file_hash_memo.entries = map[string]string{}
	// A later build that hashes the file of one directory reads that shard alone.
	assert file_signature(paths[0]) == file_signature_uncached(paths[0])
	assert g_file_hash_memo.loaded.keys() == [file_hash_memo_shard(paths[0])]
	assert 'fnv\t${paths[0]}' in g_file_hash_memo.entries
}

fn test_file_hash_memo_survives_nested_prealloc_scopes() ! {
	$if prealloc {
		dir := os.join_path(os.vtmp_dir(), 'v3_modulecache_scoped_hashes_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		g_file_hash_memo = unsafe { nil }
		enable_file_hash_memo(os.join_path(dir, 'memo'))
		path := os.join_path(dir, 'input')
		os.write_file(path, 'persistent hash')!
		old := time.utc().unix() - 600
		os.utime(path, old, old)!
		expected := file_signature_uncached(path)
		outer := unsafe { prealloc_scope_begin() }
		inner := unsafe { prealloc_scope_begin() }
		assert file_signature(path) == expected
		unsafe {
			prealloc_scope_end(inner)
			prealloc_scope_end(outer)
		}
		assert file_signature(path) == expected
		assert g_file_hash_memo.entries['fnv\t${path}'].ends_with('\t${expected}')
	}
}

fn test_file_metadata_signature_is_scoped_to_compiler_build() {
	signature := file_metadata_signature(@FILE)
	assert signature.len > 0
	assert signature.starts_with('${@VCURRENTHASH}:')
}

// A same-size edit in place keeps the file identity and size, and restoring the
// old modification time afterwards hides the edit from the write time as well.
// Only the change time still moves (restoring the time is itself a change), so
// the signature must include it.
fn test_file_metadata_signature_sees_an_edit_behind_a_restored_mtime() {
	dir := os.join_path(os.vtmp_dir(), 'v3_modulecache_restored_mtime_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'input.v')
	os.write_file(path, 'First')!
	old := time.utc().unix() - 600
	os.utime(path, old, old)!
	before := file_metadata_signature(path)
	assert before.len > 0
	// Retry only if the edit and the original change share a timestamp tick.
	watch := time.new_stopwatch()
	mut after := before
	for {
		os.write_file(path, 'Other')!
		os.utime(path, old, old)!
		after = file_metadata_signature(path)
		if after != before || watch.elapsed() >= 100 * time.millisecond {
			break
		}
		time.sleep(time.millisecond)
	}
	assert os.file_size(path) == 5
	assert os.file_last_mod_unix(path) == old
	assert after.len > 0
	assert after != before
}

// The metadata of a file that changed moments ago can stay the same through another change, within
// one step of the clock that the file system uses.
fn test_settled_file_metadata_is_only_there_for_files_that_changed_a_while_ago() {
	dir := os.join_path(os.vtmp_dir(), 'v3_modulecache_settled_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'input.h')
	assert settled_file_metadata(path) == ''
	os.write_file(path, 'First')!
	assert settled_file_metadata(path) == ''
	// An old modification time does not help: setting it was a change.
	old := time.utc().unix() - 600
	os.utime(path, old, old)!
	assert settled_file_metadata(path) == ''
	settled := settled_file_metadata(@FILE)
	assert settled in ['', file_metadata_signature(@FILE)]
	$if macos || linux || windows {
		assert settled != ''
	}
}

fn test_file_unchanged_since_compares_the_last_change() {
	dir := os.join_path(os.vtmp_dir(), 'v3_modulecache_unchanged_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'input.h')
	now := time.utc().unix()
	assert !file_unchanged_since(path, now)
	os.write_file(path, 'First')!
	assert !file_unchanged_since(path, now)
	assert !file_unchanged_since(path, now - 600)
	// An old modification time does not help: setting it was a change.
	os.utime(path, now - 600, now - 600)!
	assert !file_unchanged_since(path, now)
	assert !file_unchanged_since(@FILE, 0)
	$if macos || linux || windows {
		assert file_unchanged_since(path, now + 60)
		assert file_unchanged_since(@FILE, now + 60)
	}
}

// paths_settled_at waits until nothing on the path to any of `paths` has changed for as long as
// a build requires, and returns that time. It returns 0 if that does not happen.
fn paths_settled_at(paths []string, known map[string]string) i64 {
	for _ in 0 .. 80 {
		now := time.utc().unix()
		if paths_unchanged_since(paths, now, known) {
			return now
		}
		time.sleep(250 * time.millisecond)
	}
	return 0
}

fn test_paths_unchanged_since_sees_a_directory_or_link_that_was_replaced() {
	$if !linux && !macos {
		return
	}
	dir := os.join_path(os.real_path(os.vtmp_dir()), 'v3_modulecache_paths_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	// A directory is renamed into the place of another.
	renamed := os.join_path(dir, 'renamed', 'old', 'input.h')
	os.mkdir_all(os.dir(renamed))!
	os.mkdir_all(os.join_path(dir, 'renamed', 'new'))!
	os.write_file(renamed, 'First')!
	os.write_file(os.join_path(dir, 'renamed', 'new', 'input.h'), 'Second')!
	// A link to a directory is pointed at another.
	link := os.join_path(dir, 'linked', 'current')
	linked := os.join_path(link, 'input.h')
	os.mkdir_all(os.join_path(dir, 'linked', 'one'))!
	os.mkdir_all(os.join_path(dir, 'linked', 'two'))!
	os.write_file(os.join_path(dir, 'linked', 'one', 'input.h'), 'First')!
	os.write_file(os.join_path(dir, 'linked', 'two', 'input.h'), 'Second')!
	os.symlink(os.join_path(dir, 'linked', 'one'), link)!
	// The link is before a `..`, where the text of the path with the `..` taken out has no link.
	above := os.join_path(dir, 'above')
	turn := os.join_path(above, 'near', 'turn')
	turned := os.join_path(turn, '..', '..', 'input.h')
	os.mkdir_all(os.join_path(above, 'near', 'here'))!
	os.mkdir_all(os.join_path(above, 'far', 'away', 'there'))!
	os.write_file(os.join_path(above, 'input.h'), 'First')!
	os.write_file(os.join_path(above, 'far', 'input.h'), 'Second')!
	os.symlink(os.join_path(above, 'near', 'here'), turn)!
	// The link stays as it is, and a directory on the path to its target is replaced.
	through := os.join_path(dir, 'through', 'current')
	beyond := os.join_path(through, 'input.h')
	os.mkdir_all(os.join_path(dir, 'through'))!
	os.mkdir_all(os.join_path(dir, 'beyond', 'place', 'here'))!
	os.mkdir_all(os.join_path(dir, 'beyond', 'other', 'here'))!
	os.write_file(os.join_path(dir, 'beyond', 'place', 'here', 'input.h'), 'First')!
	os.write_file(os.join_path(dir, 'beyond', 'other', 'here', 'input.h'), 'Second')!
	os.symlink(os.join_path(dir, 'beyond', 'place', 'here'), through)!
	paths := [renamed, linked, turned, beyond]
	for path in paths {
		assert os.read_file(path)! == 'First'
	}
	nothing_known := map[string]string{}
	now := time.utc().unix()
	// What was made a moment ago changed since the moment before.
	assert !paths_unchanged_since([renamed], now, nothing_known)
	assert !paths_unchanged_since([linked], now, nothing_known)
	assert !paths_unchanged_since([os.join_path(dir, 'none.h')], now + 60, nothing_known)
	// Other tests create files in the directory of temporary files. Ask about a later time.
	assert paths_unchanged_since(paths, now + 60, nothing_known)
	// A relative path is taken from the working directory, and keeps its `..`.
	relative := [os.join_path('renamed', 'old', 'input.h'),
		os.join_path('above', 'near', 'turn', '..', '..', 'input.h')]
	working_directory := os.getwd()
	os.chdir(dir)!
	relative_unchanged := paths_unchanged_since(relative, now + 60, nothing_known)
	os.chdir(working_directory)!
	assert relative_unchanged
	// Other tests use the directories above `dir` too, so their identities are recorded. Only
	// this test changes what is in `dir`.
	known := path_identities(dir)
	started := paths_settled_at(paths, known)
	assert started != 0
	// After each swap, the file at the path is as old as the one it replaced.
	os.mv(os.join_path(dir, 'renamed', 'old'), os.join_path(dir, 'renamed', 'older'))!
	os.mv(os.join_path(dir, 'renamed', 'new'), os.join_path(dir, 'renamed', 'old'))!
	assert os.read_file(renamed)! == 'Second'
	assert !paths_unchanged_since([renamed], started, known)
	os.rm(link)!
	os.symlink(os.join_path(dir, 'linked', 'two'), link)!
	assert os.read_file(linked)! == 'Second'
	assert !paths_unchanged_since([linked], started, known)
	os.rm(turn)!
	os.symlink(os.join_path(above, 'far', 'away', 'there'), turn)!
	assert os.read_file(turned)! == 'Second'
	assert !paths_unchanged_since([turned], started, known)
	os.mv(os.join_path(dir, 'beyond', 'place'), os.join_path(dir, 'beyond', 'gone'))!
	os.mv(os.join_path(dir, 'beyond', 'other'), os.join_path(dir, 'beyond', 'place'))!
	assert os.read_file(beyond)! == 'Second'
	assert !paths_unchanged_since([beyond], started, known)
	os.chdir(dir)!
	relative_turned_unchanged := paths_unchanged_since(relative[1..], started, known)
	os.chdir(working_directory)!
	assert !relative_turned_unchanged
}

// A C compiler writes its temporary files to /tmp while it compiles a source below /tmp, and
// other programs create files above other sources.
fn test_paths_unchanged_since_accepts_a_known_directory_with_new_files() {
	$if !linux && !macos {
		return
	}
	dir := os.join_path(os.real_path(os.vtmp_dir()), 'v3_modulecache_known_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	busy := os.join_path(dir, 'busy')
	source := os.join_path(busy, 'src', 'unit.c')
	header := os.join_path(busy, 'src', 'include', 'input.h')
	for folder in ['src', 'spare'] {
		os.mkdir_all(os.join_path(busy, folder, 'include'))!
		os.write_file(os.join_path(busy, folder, 'unit.c'), folder)!
		os.write_file(os.join_path(busy, folder, 'include', 'input.h'), folder)!
	}
	known := path_identities(source)
	nothing_known := map[string]string{}
	for path in [source, os.dir(source), busy, dir] {
		assert path in known, path
	}
	started := paths_settled_at([source, header], known)
	assert started != 0
	// A file is created in a directory above the source. That directory still leads to the
	// same next directory.
	os.write_file(os.join_path(busy, 'made_meanwhile'), '')!
	assert paths_unchanged_since([source, header], started, known)
	assert !paths_unchanged_since([source, header], started, nothing_known)
	// A file is created beside the source, in the directory that leads to the directory of the
	// header. That one was not recorded, so it may have been replaced as well.
	os.write_file(os.join_path(busy, 'src', 'made_meanwhile'), '')!
	assert paths_unchanged_since([source], started, known)
	assert !paths_unchanged_since([header], started, known)
	// A different directory at the place of a recorded one is not accepted.
	os.mv(os.join_path(busy, 'src'), os.join_path(busy, 'src.away'))!
	os.mv(os.join_path(busy, 'spare'), os.join_path(busy, 'src'))!
	assert os.read_file(source)! == 'spare'
	assert !paths_unchanged_since([source], started, known)
}

// The directories on the path to a file are looked up by their full paths. On Windows the parent
// of `C:\folder` is the root `C:\`: `C:` names the working directory of the drive, which is not
// on the path to the file, and which a build writes to.
fn test_the_path_to_a_file_is_walked_by_full_paths() {
	$if windows {
		assert native_parent('C:\\folder\\file') == 'C:\\folder'
		assert native_parent('C:\\folder') == 'C:\\'
		assert native_parent('C:/folder') == 'C:\\'
		assert native_parent('C:\\') == 'C:\\'
	} $else {
		assert native_parent('/folder/file') == '/folder'
		assert native_parent('/folder') == '/'
		assert native_parent('/') == '/'
	}
	// With no time to compare with, this records every path that it looks up.
	mut asked := map[string]bool{}
	if !native_path_unchanged(os.real_path(@FILE), '', max_i64, 0, map[string]bool{}, mut asked) {
		// No metadata for a directory on the path: the file system keeps none.
		eprintln('${@FN}: no metadata on the way to ${@FILE}, the rest is skipped')
		return
	}
	assert asked.len > 2
	for path, _ in asked {
		assert os.is_abs_path(path), path
	}
	// The identities are recorded under the same paths.
	known := path_identities(os.real_path(@FILE))
	assert known.len == asked.len
	for path, _ in known {
		assert path in asked, path
	}
}

// A whole-second modification time comes from a file system with coarse
// timestamps (FAT and exFAT keep 2 second steps, HFS+ 1 second steps). While it
// is that recent, a same-size edit can keep identical metadata, so the metadata
// must not identify the file yet.
fn test_coarse_mtime_is_recent_only_within_the_timestamp_steps() {
	now := i64(1_790_000_000)
	assert coarse_mtime_is_recent(u64(now), 0, now)
	assert coarse_mtime_is_recent(u64(now - coarse_mtime_recent_seconds + 1), 0, now)
	assert !coarse_mtime_is_recent(u64(now - coarse_mtime_recent_seconds), 0, now)
	// A clock ahead of this machine's, or a future timestamp, proves nothing yet.
	assert coarse_mtime_is_recent(u64(now + 3600), 0, now)
	// A sub-second part means fine-grained timestamps, which a later edit changes.
	assert !coarse_mtime_is_recent(u64(now), 1, now)
	assert !coarse_mtime_is_recent(u64(now + 3600), 500, now)
}

fn test_file_metadata_helper_uses_generated_u64_abi() {
	helper_dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'modulecache')

	cc := os.find_abs_path_of_executable('cc') or { return }
	temp_dir := os.join_path(os.temp_dir(), 'v3_modulecache_file_metadata_${os.getpid()}')
	os.mkdir_all(temp_dir) or { panic(err) }
	defer {
		os.rmdir_all(temp_dir) or {}
	}

	aliases := ['typedef unsigned long long u64;', 'typedef uint64_t u64;']
	dispatch := os.join_path(temp_dir, 'main.c')
	os.write_file(dispatch, 'int check_0(void);\nint check_1(void);\nint main(void) {\n    int first = check_0();\n    int second = check_1();\n    return first ? first : second ? second + 2 : 0;\n}\n')!
	// Apply the fallback platform macros in a separate translation unit. The system
	// header that the fallback uses is included first, with the real platform macros.
	fallback := os.join_path(temp_dir, 'fallback.c')
	os.write_file(fallback, '#include <stdint.h>
#undef __APPLE__
#undef __linux__
#undef __FreeBSD__
#undef __OpenBSD__
#undef __NetBSD__
#undef __DragonFly__
#define v3_modulecache_file_metadata v3_modulecache_file_metadata_fallback
#include "file_metadata.c"
')!

	mut sources := []string{cap: aliases.len}
	for alias_index, alias in aliases {
		source_path := os.join_path(temp_dir, 'abi_${alias_index}.c')
		source := '#include <stdint.h>
${alias}
// Match the bodyless V binding in a separate translation unit.
typedef int metadata_reader(const char *, int, u64 *, u64 *, u64 *, u64 *,
    u64 *, u64 *, u64 *);
extern metadata_reader v3_modulecache_file_metadata;
extern metadata_reader v3_modulecache_file_metadata_fallback;

static int check_metadata(metadata_reader *read_metadata, int supported) {
	u64 device = 0;
	u64 inode = 0;
	u64 size = 0;
	u64 mtime_seconds = 0;
	u64 mtime_nanoseconds = 0;
	u64 ctime_seconds = 0;
	u64 ctime_nanoseconds = 0;
	int found = read_metadata(__FILE__, 0, &device, &inode, &size,
        &mtime_seconds, &mtime_nanoseconds, &ctime_seconds, &ctime_nanoseconds);
    return supported ? !(found == 1 && inode > 0 && size > 0) : found != 0;
}

int check_${alias_index}(void) {
#if defined(__APPLE__) || defined(__linux__) || defined(_WIN32) || defined(__FreeBSD__) \\
    || defined(__OpenBSD__) || defined(__NetBSD__) || defined(__DragonFly__)
    int native_supported = 1;
#else
    int native_supported = 0;
#endif
#ifdef _WIN32
    int fallback_supported = 1;
#else
    int fallback_supported = 0;
#endif
    int native = check_metadata(v3_modulecache_file_metadata, native_supported);
    int fallback = check_metadata(v3_modulecache_file_metadata_fallback, fallback_supported);
    return native ? 1 : fallback ? 2 : 0;
}
'
		os.write_file(source_path, source)!
		sources << source_path
	}
	executable := os.join_path(temp_dir, 'abi')
	result := os.exec([cc, '-D_DEFAULT_SOURCE', '-std=c99', '-Werror=incompatible-pointer-types',
		'-I', helper_dir, ...sources, os.join_path(helper_dir, 'file_metadata.c'), fallback, dispatch,
		'-o', executable])
	assert result.exit_code == 0, result.output
	run := os.exec([executable])
	assert run.exit_code == 0, 'metadata ABI case ${run.exit_code} failed (native then fallback for each alias)\n${run.output}'
}

fn test_native_dependency_path_walk_stops_at_the_drive_root() {
	$if windows {
		assert native_parent('C:\\folder\\file') == 'C:\\folder'
		assert native_parent('C:\\folder') == 'C:\\'
		assert native_parent('C:/folder') == 'C:\\'
		assert native_parent('C:\\') == 'C:\\'
	} $else {
		assert native_parent('/folder/file') == '/folder'
		assert native_parent('/folder') == '/'
		assert native_parent('/') == '/'
	}
	mut checked := map[string]bool{}
	if native_path_unchanged(os.real_path(@FILE), '', max_i64, 0, map[string]bool{}, mut checked) {
		assert checked.len > 2
		for path, _ in checked {
			assert os.is_abs_path(path), path
		}
	}
}

// A V checkout whose path has a space in it (`/Volumes/Data 4TB/Developer/v`) wrote
// cached headers with `#flag /Volumes/Data /Volumes/Data 4TB/.../4TB/Developer/v/...`:
// the expanded path became two arguments, and the second one was resolved again,
// relative to the directory of the header (vlang/v#30633).

const spaced_vroot = '/Volumes/Data 4TB/Developer/v'

// header_flag_args splits a cached `#flag` value into arguments the way that the
// C flag parsers do when they read the header again.
fn header_flag_args(value string) []string {
	return os.split_args(value) or { panic(err) }
}

fn spaced_flag(value string, vroot string) string {
	return cached_directive_value('flag', value, vroot, os.join_path(vroot, 'vlib', 'builtin',
		'builtin_d_gcboehm.c.v'))
}

fn test_vexeroot_path_with_spaces_stays_one_argument() {
	value := spaced_flag('@VEXEROOT/vlib/builtin/gc_boehm_helpers.o', spaced_vroot)
	assert header_flag_args(value) == ['${spaced_vroot}/vlib/builtin/gc_boehm_helpers.o']
	tokens, valid := cached_split_flag_tokens(value)
	assert valid
	assert tokens.len == 1
}

fn test_joined_include_and_library_paths_keep_their_option() {
	value := spaced_flag('-I@VEXEROOT/thirdparty/libgc/include -L@VEXEROOT/thirdparty/tcc/lib -lgc',
		spaced_vroot)
	assert header_flag_args(value) == ['-I${spaced_vroot}/thirdparty/libgc/include',
		'-L${spaced_vroot}/thirdparty/tcc/lib', '-lgc']
	// The checker finds `#insert` include directories in the tokens of the flag.
	tokens := util.tokenize_c_flag(value)
	assert tokens.len == 3
	assert tokens[0].starts_with('-I')
	assert tokens[0][2..].trim('"\'') == '${spaced_vroot}/thirdparty/libgc/include'
}

fn test_other_options_with_spaced_paths_stay_one_argument() {
	assert header_flag_args(spaced_flag('-Wl,-rpath,@VEXEROOT/thirdparty/tcc/lib', spaced_vroot)) == [
		'-Wl,-rpath,${spaced_vroot}/thirdparty/tcc/lib',
	]
	// A quoted path needs no other quotes.
	quoted := spaced_flag('-Wl,-rpath,"@VEXEROOT/thirdparty/tcc/lib"', spaced_vroot)
	assert quoted == '-Wl,-rpath,"${spaced_vroot}/thirdparty/tcc/lib"'
	assert header_flag_args(quoted) == ['-Wl,-rpath,${spaced_vroot}/thirdparty/tcc/lib']
}

fn test_quotes_and_backslashes_in_spaced_paths_survive() {
	quote_root := "/Volumes/Steve's 4TB/v"
	assert header_flag_args(spaced_flag('@VEXEROOT/vlib/builtin/gc_boehm_helpers.o', quote_root)) == [
		'${quote_root}/vlib/builtin/gc_boehm_helpers.o',
	]
	windows_object := r'C:\Users\John Doe\v\vlib\builtin\gc_boehm_helpers.o'
	assert header_flag_args(cached_quote_flag_arg(windows_object)) == [windows_object]
}

fn test_relative_and_module_root_paths_with_spaces_stay_one_argument() {
	root := os.join_path(os.vtmp_dir(), 'v3 modulecache 30633 ${os.getpid()}')
	defer {
		os.rmdir_all(root) or {}
	}
	project := os.join_path(root, 'my project')
	source_dir := os.join_path(project, 'src')
	os.mkdir_all(os.join_path(source_dir, 'lib'))!
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'spaced' }\n")!
	object := os.join_path(source_dir, 'lib', 'helper.o')
	os.write_file(object, '')!
	source_file := os.join_path(source_dir, 'main.v')
	os.write_file(source_file, 'module main\n')!
	assert header_flag_args(cached_directive_value('flag', './lib/helper.o', '', source_file)) == [
		os.real_path(object),
	]
	// The pseudo variables are replaced as text, so the rest of the path keeps the `/`
	// of the flag, also on Windows.
	assert header_flag_args(cached_directive_value('flag', '-I @VMODROOT/include', '', source_file)) == [
		'-I',
		'${os.real_path(project)}/include',
	]
	assert header_flag_args(cached_directive_value('flag', '@DIR/lib/helper.o', '', source_file)) == [
		'${os.real_path(source_dir)}/lib/helper.o',
	]
}

fn test_flags_without_spaces_keep_their_text() {
	vroot := '/opt/v'
	assert spaced_flag('@VEXEROOT/vlib/builtin/gc_boehm_helpers.o', vroot) == '/opt/v/vlib/builtin/gc_boehm_helpers.o'
	assert spaced_flag('-I@VEXEROOT/thirdparty/libgc/include  -lgc', vroot) == '-I/opt/v/thirdparty/libgc/include -lgc'
	assert spaced_flag('-DGC_THREADS=1  -lgc', vroot) == '-DGC_THREADS=1  -lgc'
	selection := r"darwin -I$when_first_existing('/opt/local/include','/opt/homebrew/include')"
	assert spaced_flag(selection, vroot) == selection
}

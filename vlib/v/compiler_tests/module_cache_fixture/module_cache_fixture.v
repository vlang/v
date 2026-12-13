module module_cache_fixture

import os
import time

// Helpers of the module_cache*_test.v files. Each of those is a test program of its own, so
// that the test runner can run them at the same time.

const module_cache_vlib_dir = os.dir(os.dir(os.dir(os.dir(@FILE))))
const fixture_mtime = time.utc().unix() - 3600

// module_cache_vtmp_path returns the temporary folder of this test program.
pub fn module_cache_vtmp_path() string {
	return os.join_path(os.temp_dir(), 'v3_module_cache_vtmp_${os.getpid()}')
}

// module_cache_compiler returns the compiler that the tests run.
pub fn module_cache_compiler() string {
	// The runner selects a freshly rebuilt current compiler. Fixtures exercise
	// that executable directly, without rebuilding another copy of the frontend.
	return @VEXE
}

// write_module_cache_file writes a fixture with a distinct timestamp that predates
// the next build marker, including when an edit keeps the file size unchanged.
pub fn write_module_cache_file(root string, relative_path string, source string) {
	path := os.join_path(root, relative_path)
	os.mkdir_all(os.dir(path)) or { panic(err) }
	previous_mtime := os.file_last_mod_unix(path)
	mtime := if previous_mtime >= fixture_mtime { previous_mtime + 1 } else { fixture_mtime }
	os.write_file(path, source) or { panic(err) }
	os.utime(path, mtime, mtime) or { panic(err) }
}

// create_module_cache_vroot makes `root` a V root whose standard library is the one of this tree.
pub fn create_module_cache_vroot(root string) {
	vlib_dir := os.join_path(root, 'vlib')
	os.mkdir_all(vlib_dir) or { panic(err) }
	entries := os.ls(module_cache_vlib_dir) or { panic(err) }
	for entry in entries {
		source := os.join_path(module_cache_vlib_dir, entry)
		destination := os.join_path(vlib_dir, entry)
		// The embed-file fixtures import os, sync and time transitively. Their
		// native headers must resolve inside this VROOT rather than through symlinks.
		if entry in ['builtin', 'os', 'sync', 'time'] {
			os.cp_all(source, destination, true) or { panic(err) }
		} else {
			os.symlink(source, destination) or { panic(err) }
		}
	}
	repo_dir := os.dir(module_cache_vlib_dir)
	os.symlink(os.join_path(repo_dir, 'thirdparty'), os.join_path(root, 'thirdparty')) or {
		panic(err)
	}
}

// create_module_cache_shipped_project makes an empty project for the test `name`.
// Explicit `-b c` retains a monolithic C file and disables the module cache.
// The fixtures use the default C backend and the system compiler (`-cc cc`).
// Native-cache fixtures must live in the shipped tree. User-supplied native
// headers deliberately bypass the cache because their dependencies are opaque.
// Windows limits paths to 260 characters, and the cache adds up to about 150 to the
// project directory, so the tree uses short names and a short hash of `name`.
pub fn create_module_cache_shipped_project(name string) string {
	vroot := os.join_path(module_cache_vtmp_path(), 'vroot')
	if !os.is_dir(os.join_path(vroot, 'vlib', 'builtin')) {
		create_module_cache_vroot(vroot)
	}
	// Keep each project's cache and any headers in its parent directory private.
	project := os.join_path(vroot, 'vlib', 'fixtures', 'f${u32(name.hash()):08x}', 'cachefixture')
	os.rmdir_all(os.dir(project)) or {}
	os.mkdir_all(project) or { panic(err) }
	return project
}

// compile_module_cache_project compiles a program with the module cache in `cache_dir`.
pub fn compile_module_cache_project(v3_bin string, cache_dir string, main_file string, output string) {
	compile_module_cache_project_with_flags(v3_bin, cache_dir, main_file, output, [])
}

// compile_module_cache_project_with_flags is compile_module_cache_project with more flags.
pub fn compile_module_cache_project_with_flags(v3_bin string, cache_dir string, main_file string, output string, flags []string) {
	mut args := ['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
		'-enable-globals']
	args << flags
	args << ['-o', output, main_file]
	result := os.exec(args)
	if result.exit_code != 0 {
		panic(result.output)
	}
}

// run_cached_module_cache_project compiles and runs a program with the module cache in
// `cache_dir`, and returns its output.
pub fn run_cached_module_cache_project(v3_bin string, cache_dir string, main_file string) string {
	result :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-silent', '-no-memory-limit', 'run', main_file])
	if result.exit_code != 0 {
		panic(result.output)
	}
	return result.output.trim_space()
}

// run_module_cache_binary runs the program at `path` and returns its output.
pub fn run_module_cache_binary(path string) string {
	result := os.exec([path])
	if result.exit_code != 0 {
		panic('${path}: ${result.output}')
	}
	return result.output.trim_space()
}

// module_cache_object_hash returns a hash of the contents of the file at `path`.
pub fn module_cache_object_hash(path string) u64 {
	bytes := os.read_bytes(path) or { panic(err) }
	mut hash := u64(1469598103934665603)
	for byte in bytes {
		hash = (hash ^ u64(byte)) * u64(1099511628211)
	}
	return hash
}

// module_cache_object_hashes returns the hashes of the module objects in `cache_dir`, by name.
pub fn module_cache_object_hashes(cache_dir string) map[string]u64 {
	mut hashes := map[string]u64{}
	for path in os.walk_ext(cache_dir, '.o') {
		name := os.file_name(path)
		if !name.starts_with('program_prefix_') && !name.starts_with('program_main_') {
			hashes[name] = module_cache_object_hash(path)
		}
	}
	return hashes
}

// module_cache_artifact returns the path of a file in `cache_dir` whose name starts with `prefix`.
pub fn module_cache_artifact(cache_dir string, prefix string, extension string) string {
	for path in os.walk_ext(cache_dir, extension) {
		if os.file_name(path).starts_with(prefix) {
			return path
		}
	}
	return ''
}

// module_cache_v_string_text spells `text` as a single-quoted V string literal of a
// cached header does: the backslashes of a Windows path are escaped too.
pub fn module_cache_v_string_text(text string) string {
	return text.replace('\\', '\\\\').replace("'", "\\'")
}

// changed_module_cache_objects returns the names of the objects that `before` and `after` do not
// have in common.
pub fn changed_module_cache_objects(before map[string]u64, after map[string]u64) []string {
	mut changed := []string{}
	for name, hash in before {
		if name !in after || after[name] != hash {
			changed << name
		}
	}
	for name in after.keys() {
		if name !in before {
			changed << name
		}
	}
	changed.sort()
	return changed
}

// begin_module_cache_tests gives the tests of a program a VTMP of their own.
pub fn begin_module_cache_tests() {
	vtmp := module_cache_vtmp_path()
	os.rmdir_all(vtmp) or {}
	os.mkdir_all(vtmp) or { panic(err) }
	os.setenv('VTMP', vtmp, true)
}

// end_module_cache_tests removes what begin_module_cache_tests made.
pub fn end_module_cache_tests() {
	os.rmdir_all(module_cache_vtmp_path()) or {}
}

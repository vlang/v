module module_cache_helpers

import os

pub struct SavedEnv {
pub:
	name    string
	value   string
	present bool
}

// save_env captures whether an environment variable was set and its value.
pub fn save_env(name string) SavedEnv {
	value := os.getenv_opt(name) or {
		return SavedEnv{
			name: name
		}
	}
	return SavedEnv{
		name:    name
		value:   value
		present: true
	}
}

// restore puts the environment variable back in its original state.
pub fn (s SavedEnv) restore() {
	if s.present {
		os.setenv(s.name, s.value, true)
	} else {
		os.unsetenv(s.name)
	}
}

// pin_module_cache points the module cache at `dir`, whatever the runner exports,
// and makes the compiler say why it does not reuse a cached module. These tests
// rebuild unchanged programs to observe the module cache, which the receipt of
// an unchanged build would skip, so they turn that receipt off.
pub fn pin_module_cache(dir string) []SavedEnv {
	saved := ['VTMP', 'V3CACHE', 'VFLAGS', 'V3_CACHE_FORCE_SOURCE', 'V3_INTERNAL_CACHE_FORCE_SOURCE',
		'V3_CACHE_TRACE', 'V3_DISABLE_UNCHANGED_BUILD_CACHE'].map(save_env(it))
	os.setenv('VTMP', dir, true)
	os.setenv('V3CACHE', dir, true)
	os.setenv('V3_CACHE_TRACE', '1', true)
	os.setenv('V3_DISABLE_UNCHANGED_BUILD_CACHE', '1', true)
	// Keep the shard's GC mode while letting each fixture select its own C compiler.
	if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
		// These isolated cache tests can reuse Ubuntu's libc choice and omit the signal handler.
		flags := $if linux { '-gc none -d glibc -d no_segfault_handler' } $else { '-gc none' }
		os.setenv('VFLAGS', flags, true)
	} else {
		os.unsetenv('VFLAGS')
	}
	os.unsetenv('V3_CACHE_FORCE_SOURCE')
	os.unsetenv('V3_INTERNAL_CACHE_FORCE_SOURCE')
	return saved
}

// module_cache_asan_runtime_flags matches the no-GC AddressSanitizer test job.
pub fn module_cache_asan_runtime_flags() []string {
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			$if glibc ? {
				return ['-gc', 'none', '-glibc']
			}
			return ['-gc', 'none']
		}
	}
	return []
}

// module_cache_no_gc_flags selects the no-GC runtime for a cache probe.
pub fn module_cache_no_gc_flags() []string {
	flags := module_cache_asan_runtime_flags()
	if flags.len > 0 {
		return flags
	}
	return ['-gc', 'none']
}

// new_project creates an isolated project for a cache probe.
pub fn new_project(name string) string {
	root := os.join_path(os.vtmp_dir(), 'v_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	return root
}

// parsed_source_files returns the final compilation pass's parsed `.v` count,
// or -1 when the stage tables have no such line. A cache restart can print two.
pub fn parsed_source_files(output string) int {
	mut parsed := -1
	for line in output.split_into_lines() {
		if line.contains('parsed .v files') {
			parsed = line.all_after('parsed .v files').trim_space().all_before(' ').int()
		}
	}
	return parsed
}

// assert_reused_modules checks that a build read every module from the cache.
pub fn assert_reused_modules(output string) {
	assert_no_module_cache_misses(output)
	assert parsed_source_files(output) == 1, output
}

// assert_no_module_cache_misses checks that the compiler reused its module cache.
pub fn assert_no_module_cache_misses(output string) {
	assert !output.contains('Caching module '), output
	assert !output.contains('V3 module cache miss'), output
	assert !output.contains('V3 module cache object miss'), output
	assert !output.contains('V3 module cache dependency miss'), output
	assert !output.contains('V3 module cache fallback'), output
}

// module_objects returns the objects of the cached modules, without those of the
// programs that were built.
pub fn module_objects(root string) []string {
	return os.walk_ext(os.join_path(root, 'cache'), '.o').filter(it.contains('v3_module_cache_')
		&& !os.file_name(it).starts_with('program_')).sorted()
}

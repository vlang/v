module driver

import os
import time
import v.cmdexec
import v.modulecache
import v.pref
import v.tempname

// compile_tinycc_object_with_depfile compiles a cold native object and gets its
// dependencies from that same invocation. TinyCC's separate -M pass costs about
// as much as compiling. A missing or unverifiable depfile keeps the completed
// object local to this build; it must not trigger a second compilation.
fn compile_tinycc_object_with_depfile(cache_dir string, obj_path string, source_file string, compiler string, args []string, target pref.Target, manifest_path string, uncached_dir string, mut stats CObjectCacheStats) !string {
	base := os.join_path(cache_dir, 'tcc.tmp.' + tempname.unique_token())
	object := base + '.o'
	depfile := base + '.d'
	defer {
		os.rm(object) or {}
		os.rm(depfile) or {}
	}
	started := time.utc()
	result := cmdexec.run(compiler, [...args, '-MD', '-MF', depfile, '-o', object,
		'-c', source_file])
	if result.exit_code != 0 {
		return error('failed to build C object ${obj_path} from ${source_file}:\n${result.output}')
	}
	stats.dependency_scans++
	listed := os.read_file(depfile) or { '' }
	reported := c_object_tinycc_depfile(listed, object, source_file, mut stats.real_paths)
	dependencies := c_object_dependencies_with_include_search(reported, compiler, true, args,
		source_file, '', cache_dir, started.unix() - 1)
	stats.dependency_files += dependencies.files.len
	if dependencies.used_fallback {
		stats.dependency_scan_fallbacks++
		trace_c_object_cache('bypass', os.base(obj_path), 'compile depfile unavailable; using build-local object',
			dependencies.files.len)
		return keep_tinycc_build_local_object(object, uncached_dir, mut stats)
	}
	// Dependencies are learned after compilation. Their identities and every path
	// component must predate its start, including symlinks and renamed directories.
	// Unlike a content hash alone, this rejects a change made and undone during -c.
	paths := dependencies.files.map(c_object_dependency_path(it))
	identities := modulecache.native_file_signatures_since(paths, started) or {
		stats.input_snapshot_races++
		return keep_tinycc_build_local_object(object, uncached_dir, mut stats)
	}
	cache_key := c_object_cache_name(obj_path, compiler, args, dependencies.files, target,
		true, mut stats)
	// Hashing can race a writer as well. Recheck identities before certifying the
	// object, and do not accept a newly created earlier include candidate.
	after := modulecache.native_file_signatures_since(paths, started) or {
		stats.input_snapshot_races++
		return keep_tinycc_build_local_object(object, uncached_dir, mut stats)
	}
	mut changed := dependencies.missing.any(os.exists(it))
	for path, signature in identities {
		if after[path] != signature {
			changed = true
			break
		}
	}
	if changed {
		stats.input_snapshot_races++
		return keep_tinycc_build_local_object(object, uncached_dir, mut stats)
	}
	cached_obj := os.join_path(cache_dir, cache_key)
	if os.exists(cached_obj) {
		stats.content_key_hits++
		trace_c_object_cache('hit', cache_key, 'compile depfile and dependency contents matched',
			dependencies.files.len)
	} else {
		stats.misses++
		trace_c_object_cache('miss', cache_key, 'compiled with dependencies in one TinyCC invocation',
			dependencies.files.len)
		if !publish_native_c_object(object, cached_obj)! {
			stats.publish_races++
		}
	}
	write_c_object_manifest(manifest_path, cached_obj, &dependencies, mut stats) or {}
	return cached_obj
}

// c_object_tinycc_depfile accepts only the rule for the output we requested.
// TinyCC writes its output argument literally before the colon, including drive
// letters and spaces; dependency paths retain its usual backslash escaping.
fn c_object_tinycc_depfile(output string, object string, source_file string, mut real_paths map[string]string) CObjectDependencies {
	marker := object + ':'
	if !output.starts_with(marker) {
		return CObjectDependencies{
			files:         [source_file]
			used_fallback: true
		}
	}
	return c_object_dependencies_from_output_memo('v3cache:' + output[marker.len..],
		source_file, mut real_paths)
}

fn keep_tinycc_build_local_object(object string, uncached_dir string, mut stats CObjectCacheStats) !string {
	output_dir := if uncached_dir != '' { uncached_dir } else { os.vtmp_dir() }
	local := os.join_path(output_dir, 'native_' + tempname.unique_token() + '.o')
	os.mv(object, local)!
	stats.temporary_objects << local
	return local
}

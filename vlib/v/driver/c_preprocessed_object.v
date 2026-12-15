module driver

import os
import time
import v.cmdexec
import v.modulecache
import v.pref
import v.tempname

// Flags with which the preprocessed text of a source and the other flags do not tell its object,
// or may not: they stand for other flags, change what the preprocessor writes, name files that
// the compiler reads or writes, or record the macros in the object.
const c_flags_of_unshared_objects = ['@', '-Wp,', '-Xpreprocessor', '-Xclang', '-include', '-imacros',
	'-iprefix', '-iwithprefix', '-fmodule', '-fpch', '-fprofile', '-fcoverage', '-ftest-coverage',
	'--coverage', '-fplugin', '-fdirectives-only', '-traditional', '-save-temps', '-specs', '--specs',
	'--config', '-M', '-E', '-S', '-P', '-C', '-d', '-x', '-g3', '-ggdb3']

// Flags of the preprocessor that have an operand, which can be joined to them.
const c_flags_of_preprocessing = ['-D', '-U', '-I', '-isystem', '-iquote', '-idirafter']

// c_flags_after_preprocessing returns the flags of `flags` that tell what a compiler makes of a
// preprocessed source: all but the macro definitions and the folders of headers. It returns none
// if they, with the preprocessed source, do not tell it.
fn c_flags_after_preprocessing(flags []string) ?[]string {
	mut result := []string{cap: flags.len}
	mut i := 0
	for i < flags.len {
		flag := flags[i]
		i++
		has_operand := i < flags.len
			&& (c_flag_consumes_next_operand(flag) || flag in c_flags_with_other_operands)
		if flag in c_flags_of_preprocessing {
			i++
			continue
		}
		if c_flags_of_preprocessing.any(flag.starts_with(it)) {
			continue
		}
		if c_flags_of_unshared_objects.any(flag.starts_with(it)) {
			return none
		}
		result << flag
		if has_operand {
			result << flags[i]
			i++
		}
	}
	return result
}

// c_preprocessed_signature returns the hash of the preprocessed C source at `path`, or none if
// it cannot be read, or has an assembler directive that reads a file: the folders of headers
// are also those of the assembler.
@[direct_array_access]
fn c_preprocessed_signature(path string) ?string {
	mut file := os.open(path) or { return none }
	defer { file.close() }
	// The text is a megabyte or more. Hash it without retaining it.
	mut buffer := [64 * 1024]u8{}
	mut hash := u64(1469598103934665603)
	mut size := u64(0)
	mut last := u64(0) // the last 8 bytes, in lower case
	for {
		read := file.read_into_ptr(&buffer[0], buffer.len) or {
			if err is os.Eof {
				break
			}
			return none
		}
		if read == 0 {
			break
		}
		for i in 0 .. read {
			hash = (hash ^ u64(buffer[i])) * u64(1099511628211)
			last = (last << 8) | u64(buffer[i] | 0x20)
			// `.incbin` and `.include`
			if last & 0xffff_ffff_ff == 0x2e69_6e63_62 || last & 0xffff_ffff_ff == 0x2e69_6e63_6c {
				return none
			}
		}
		size += u64(read)
	}
	return '${size}:${hash.hex()}'
}

// share_preprocessed_c_object returns the object of the C file `source_file` for the flags `args`,
// and records it in the manifest at `manifest_path`. The preprocessor lists the files that the
// object depends on, and its output, with the flags that remain, tells which object it is: the
// folders of headers and the macros that the modules of a program add change nothing in most of
// the C files of a library (mbedtls is 109), which programs with other modules then share.
// It returns none if the object is better built in the usual way: for a compiler or flags that
// this is not known to work with, and for files that changed while they were read.
fn share_preprocessed_c_object(cache_dir string, obj_path string, source_file string, compiler string, args []string, target pref.Target, manifest_path string, mut stats CObjectCacheStats) ?string {
	language_start := args.len - 2
	if language_start < 0 || args[language_start] != '-x' || args[language_start + 1] != 'c'
		|| !source_file.ends_with('.c') || c_object_compiler_is_tinycc(compiler, mut stats) {
		return none
	}
	flags := c_flags_after_preprocessing(args[..language_start])?
	started := time.utc().unix()
	if !modulecache.file_unchanged_since(source_file, started) {
		return none
	}
	// Record the directories above the source before the preprocessor reads through them.
	above := modulecache.path_identities(source_file)
	base := os.join_path(cache_dir, 'preprocessed.tmp.${tempname.unique_token()}')
	text, depfile, object := base + '.i', base + '.d', base + '.o' // not kept
	defer {
		for file in [text, depfile, object] {
			os.rm(file) or {}
		}
	}
	mut scan_args := args.clone()
	scan_args << ['-E', '-MD', '-MF', depfile, '-MT', 'v3cache', '-o', text, source_file]
	if cmdexec.run(compiler, scan_args).exit_code != 0 {
		return none
	}
	listed := os.read_file(depfile) or { return none }
	reported := c_object_dependencies_from_output_memo(listed, source_file, mut stats.real_paths)
	// TinyCC returned above.
	dependencies := c_object_dependencies_with_include_search(reported, compiler, false, args,
		source_file, '', cache_dir, started - 1)
	if dependencies.used_fallback {
		return none
	}
	// The manifest gets the signatures that the files have now. They are those of the text if none
	// of the files changed since before the preprocessor read them.
	mut signatures := []string{cap: dependencies.files.len}
	for file in dependencies.files {
		signature := c_object_file_signature(file, true, mut stats)
		if signature == '' || !modulecache.file_unchanged_since(file, started) {
			return none
		}
		signatures << signature
	}
	// If a directory is renamed into place or a symbolic link is pointed elsewhere, a different
	// header with old times can be at the path that the preprocessor read.
	if !modulecache.paths_unchanged_since(dependencies.files, started, above) {
		return none
	}
	mut identity := flags.clone()
	identity << ['preprocessed', c_preprocessed_signature(text)?]
	cache_key := c_object_cache_name(obj_path, compiler, identity, [], target, false, mut stats)
	cached_obj := os.join_path(cache_dir, cache_key)
	exists := os.exists(cached_obj)
	if exists {
		stats.content_key_hits++
	} else {
		// The object of the text would have other columns in its debug information.
		mut compile_args := args.clone()
		compile_args << ['-o', object, '-c', source_file]
		if cmdexec.run(compiler, compile_args).exit_code != 0 {
			return none
		}
		for i, file in dependencies.files {
			if c_object_file_signature(file, true, mut stats) != signatures[i] {
				stats.input_snapshot_races++
				return none
			}
		}
		// A header can also be swapped while the compiler runs and swapped back before the
		// signatures are compared.
		if !modulecache.paths_unchanged_since(dependencies.files, started, above) {
			stats.input_snapshot_races++
			return none
		}
		if dependencies.missing.any(os.exists(it)) {
			return none
		}
		stats.misses++
		published := publish_native_c_object(object, cached_obj) or { return none }
		if !published {
			stats.publish_races++
		}
	}
	stats.dependency_scans++
	stats.dependency_files += dependencies.files.len
	trace_c_object_cache(if exists { 'hit' } else { 'miss' }, cache_key, 'preprocessed source, compiler, target and the other flags', dependencies.files.len)
	write_c_object_manifest(manifest_path, cached_obj, &dependencies, mut stats) or {}
	return cached_obj
}

module fastc

import os
import strings
import v.flat
import v.pref
import time

// The file output cache keeps each source file's generated C between builds. A file's
// output depends only on its own source and on the declarations that every file shares
// (FastcFileGenContext), so after an edit that leaves the shared declarations unchanged,
// such as one inside a function body, only the edited file is generated again.
//
// An entry is keyed by the build (compiler and preferences), a fingerprint of the
// shared context and the file's source. Type identities are process-local interner ids,
// so both the fingerprint and the stored outputs spell types out. The files that a source
// names in `#flag` and `$embed_file` and its v.mod are part of its key; a file whose
// output depends on templates, the environment, pkg-config or the build time is never
// cached. `-nocache` and `V3_FASTC_NO_FILE_CACHE=1` turn the cache off.

const fastc_file_cache_format = 'fastc-file-cache-1'

// fastc_file_cache_uncacheable_markers are source spellings whose generated C depends on
// more than the keys cover.
const fastc_file_cache_uncacheable_markers = ['#pkgconfig', '$pkgconfig', '$env', '$tmpl', '$veb',
	'@BUILD_']

@[heap]
struct FastcFileCache {
	dir   string
	vroot string
	// key covers the build and the shared context; each entry adds its file.
	key u64
}

fn fastc_file_cache_hash(text string, seed u64) u64 {
	return fastc_unit_cache_hash(text, seed)
}

// fastc_open_build_cache returns the cache directory of this build and the key of its
// compiler and options, or none when the cache is off.
fn fastc_open_build_cache(prefs &pref.Preferences) ?&FastcFileCache {
	if '-nocache' in os.args || '--no-cache' in os.args || os.getenv('V3_FASTC_NO_FILE_CACHE') != '' {
		return none
	}
	mut build := strings.new_builder(1024)
	build.write_string(fastc_file_cache_format)
	executable := os.executable()
	build.write_string('\n${executable}\n${os.file_size(executable)}\n${os.file_last_mod_unix(executable)}\n')
	// Every preference can select what is generated. The build time changes with every
	// build; a source that reads it is not cached.
	mut preferences := '${*prefs}'
	for value in [prefs.build_timestamp, prefs.build_time, prefs.build_date] {
		if value.len > 0 {
			preferences = preferences.replace(value, '')
		}
	}
	build.write_string(preferences)
	build_text := build.str()
	build_key := fastc_file_cache_hash(build_text, 0)
	dir := os.join_path_single(os.vtmp_dir(), 'fastc_files_${build_key.hex()}')
	os.mkdir_all(dir) or { return none }
	// The time of `used` orders the caches of different builds for eviction.
	os.write_file(os.join_path_single(dir, 'used'), '') or {}
	fastc_evict_build_caches(os.vtmp_dir(), dir)
	return &FastcFileCache{
		dir:   dir
		vroot: prefs.vroot
		key:   build_key
	}
}

// fastc_kept_build_caches is how many builds keep their file caches. Every change of
// compiler or preferences (a define holding a commit hash, for one) starts a new cache.
const fastc_kept_build_caches = 8

// fastc_evict_build_caches removes the file caches of all but the most recently used
// builds. `current` is never removed.
fn fastc_evict_build_caches(root string, current string) {
	names := (os.ls(root) or { return }).filter(it.starts_with('fastc_files_'))
	if names.len <= fastc_kept_build_caches {
		return
	}
	mut used := map[string]i64{}
	for name in names {
		used[name] = os.file_last_mod_unix(os.join_path_single(os.join_path_single(root, name),
			'used'))
	}
	mut ordered := names.clone()
	ordered.sort_with_compare(fn [used] (a &string, b &string) int {
		ua := used[*a] or { 0 }
		ub := used[*b] or { 0 }
		return if ua > ub {
			-1
		} else if ua < ub {
			1
		} else {
			compare_strings(a, b)
		}
	})
	for name in ordered[fastc_kept_build_caches..] {
		path := os.join_path_single(root, name)
		if path != current {
			os.rmdir_all(path) or {}
		}
	}
}

// fastc_open_file_cache returns the cache of the files generated with ctx, or none when
// the cache is off.
fn fastc_open_file_cache(prefs &pref.Preferences, ctx &FastcFileGenContext) ?&FastcFileCache {
	build := fastc_open_build_cache(prefs)?
	fingerprint := fastc_file_context_fingerprint(ctx)
	return &FastcFileCache{
		dir:   build.dir
		vroot: build.vroot
		key:   fastc_file_cache_hash(fingerprint, build.key)
	}
}

// fastc_open_reference_cache returns the cache of the function references of files,
// which depend on the names that are looked for.
fn fastc_open_reference_cache(prefs &pref.Preferences, available_names map[string]bool) ?&FastcFileCache {
	build := fastc_open_build_cache(prefs)?
	mut w := FastcCacheWriter{
		out: strings.new_builder(available_names.len * 16)
	}
	w.text('references')
	w.int(available_names.len)
	for name, _ in available_names {
		w.text(name)
	}
	return &FastcFileCache{
		dir:   build.dir
		vroot: build.vroot
		key:   fastc_file_cache_hash(w.out.str(), build.key)
	}
}

// source_key identifies a pass's result for source, which depends only on the source and
// on the cache key, or returns none when the result cannot be cached.
fn (cache &FastcFileCache) source_key(source &FastcSourceFile) ?u64 {
	mut w := cache.source_writer(source)?
	return fastc_file_cache_hash(source.source, fastc_file_cache_hash(w.out.str(), cache.key))
}

// source_writer starts the key of source with everything but its text, which the key
// hashes in place.
fn (cache &FastcFileCache) source_writer(source &FastcSourceFile) ?FastcCacheWriter {
	external := cache.external_inputs(source)?
	mut w := FastcCacheWriter{
		out: strings.new_builder(512 + external.len)
	}
	w.text(source.path)
	w.int(source.source.len)
	w.int(source.source_offset)
	w.source_origins(source.source_origins)
	w.int(source.source_line_offset)
	w.int(source.source_column_offset)
	w.source_header(source.header, true)
	w.text(external)
	return w
}

// external_inputs spells out what processing source reads from other files: its v.mod for
// `@VMOD...`, and the files that `#flag` and `$embed_file` name, by size and time. It
// returns none when the result may depend on what no key covers.
fn (cache &FastcFileCache) external_inputs(source &FastcSourceFile) ?string {
	text := source.source
	markers := fastc_external_markers(text)
	if markers & fastc_marker_uncacheable != 0 {
		return none
	}
	has_vmod := markers & fastc_marker_vmod != 0
	has_flag := markers & fastc_marker_flag != 0
	has_embed := markers & fastc_marker_embed != 0
	if !has_vmod && !has_flag && !has_embed {
		return ''
	}
	dir := os.dir(source.path)
	vmod_root := fastc_vmod_root_for_file(source.path)
	mut out := strings.new_builder(256)
	out.writeln(vmod_root)
	if has_vmod {
		out.writeln(os.read_file(os.join_path_single(vmod_root, 'v.mod')) or { '\x00' })
	}
	if has_flag {
		for line in text.split_into_lines() {
			trimmed := line.trim_space()
			if !trimmed.starts_with('#flag') {
				continue
			}
			for field in trimmed.fields()[1..] {
				mut path := field.replace('@VMODROOT', vmod_root).replace('@VEXEROOT', cache.vroot).replace('@VROOT',
					cache.vroot).replace('@DIR', dir)
				for prefix in ['-I', '-L', '-F'] {
					if path.starts_with(prefix) {
						path = path[prefix.len..]
						break
					}
				}
				if !path.contains('/') && !path.contains('.') {
					continue
				}
				resolved := if os.is_abs_path(path) { path } else { os.join_path_single(dir, path) }
				out.writeln(fastc_recent_file_signature(resolved)?)
				if resolved.ends_with('.o') {
					out.writeln(fastc_recent_file_signature(resolved[..resolved.len - 2] + '.c')?)
				}
			}
		}
	}
	if has_embed {
		mut start := 0
		for {
			at := text.index_after('$embed_file', start) or { break }
			start = at + 11
			mut quote_at := start
			for quote_at < text.len && text[quote_at] != `'` && text[quote_at] != `"`
				&& text[quote_at] != `\n` {
				quote_at++
			}
			if quote_at >= text.len || text[quote_at] == `\n` {
				continue
			}
			quote := text[quote_at..quote_at + 1]
			end := text.index_after(quote, quote_at + 1) or { break }
			path := text[quote_at + 1..end].replace('@VMODROOT', vmod_root)
			resolved := if os.is_abs_path(path) { path } else { os.join_path_single(dir, path) }
			out.writeln(fastc_recent_file_signature(resolved)?)
			start = end + 1
		}
	}
	return out.str()
}

const fastc_marker_uncacheable = 1
const fastc_marker_vmod = 2
const fastc_marker_flag = 4
const fastc_marker_embed = 8

// fastc_external_markers finds the spellings that make a source read other files, in one
// pass over its text.
@[direct_array_access]
fn fastc_external_markers(text string) int {
	mut markers := 0
	for i in 0 .. text.len {
		c := text[i]
		if c != `$` && c != `@` && c != `#` {
			continue
		}
		if c == `@` && fastc_text_has_at(text, i, '@VMOD') {
			markers |= fastc_marker_vmod
		} else if c == `#` && fastc_text_has_at(text, i, '#flag') {
			markers |= fastc_marker_flag
		} else if c == `$` && fastc_text_has_at(text, i, '$embed_file') {
			markers |= fastc_marker_embed
		} else {
			for marker in fastc_file_cache_uncacheable_markers {
				if marker[0] == c && fastc_text_has_at(text, i, marker) {
					return fastc_marker_uncacheable
				}
			}
		}
	}
	return markers
}

@[direct_array_access; inline]
fn fastc_text_has_at(text string, at int, word string) bool {
	if at + word.len > text.len {
		return false
	}
	for j in 0 .. word.len {
		if text[at + j] != word[j] {
			return false
		}
	}
	return true
}

// fastc_recent_file_signature is fastc_file_signature for a key, or none for a file
// changed within the last two seconds: its time may not show a change that follows in the
// same second.
fn fastc_recent_file_signature(path string) ?string {
	if os.exists(path) && os.file_last_mod_unix(path) >= time.now().unix() - 2 {
		return none
	}
	return fastc_file_signature(path)
}

// fastc_file_signature identifies the state of the file at path by its size and time.
fn fastc_file_signature(path string) string {
	if !os.exists(path) {
		return '${path} -'
	}
	return '${path} ${os.file_size(path)} ${os.file_last_mod_unix(path)}'
}

// read_entry returns the payload kept for the `kind` result of source under key.
fn (cache &FastcFileCache) read_entry(kind string, source &FastcSourceFile, key u64) ?FastcCacheReader {
	data := os.read_file(cache.kind_path(kind, source)) or { return none }
	mut r := FastcCacheReader{
		data: data
	}
	if r.u64() != key || r.failed {
		return none
	}
	return r
}

fn (cache &FastcFileCache) write_entry(kind string, source &FastcSourceFile, payload string) {
	path := cache.kind_path(kind, source)
	temporary := '${path}.${os.getpid()}.tmp'
	os.write_file(temporary, payload) or { return }
	os.rename(temporary, path) or { os.rm(temporary) or {} }
}

fn (cache &FastcFileCache) kind_path(kind string, source &FastcSourceFile) string {
	name := fastc_file_cache_hash('${kind}\n${source.path}\n${source.source_offset}', 0)
	return os.join_path_single(cache.dir, '${name.hex()}.${kind}')
}

// FastcCacheTable holds the small results of one pass for every file in one cache file,
// which is read once per build instead of one file per source.
@[heap]
struct FastcCacheTable {
	path    string
	entries map[string]string
}

// open_table reads the `kind` table of the cache.
fn (cache &FastcFileCache) open_table(kind string) &FastcCacheTable {
	path := os.join_path_single(cache.dir, '${kind}.table')
	mut entries := map[string]string{}
	if data := os.read_file(path) {
		mut r := FastcCacheReader{
			data: data
		}
		count := r.count()
		for _ in 0 .. count {
			name := r.text()
			entries[name] = r.text()
		}
		if r.failed || r.pos != data.len {
			entries = map[string]string{}
		}
	}
	return &FastcCacheTable{
		path:    path
		entries: entries
	}
}

// get returns the entry of `name` that was stored under key.
fn (table &FastcCacheTable) get(name string, key u64) ?FastcCacheReader {
	data := table.entries[name] or { return none }
	mut r := FastcCacheReader{
		data: data
	}
	if r.u64() != key || r.failed {
		return none
	}
	return r
}

// fastc_save_cache_table replaces the table with the entries of this build, unless they
// are what it already holds.
fn fastc_save_cache_table(table &FastcCacheTable, entries map[string]string, changed bool) {
	if !changed && entries.len == table.entries.len {
		return
	}
	mut w := FastcCacheWriter{
		out: strings.new_builder(1024 * 1024)
	}
	w.int(entries.len)
	for name, payload in entries {
		w.text(name)
		w.text(payload)
	}
	temporary := '${table.path}.${os.getpid()}.tmp'
	os.write_file(temporary, w.out.str()) or { return }
	os.rename(temporary, table.path) or { os.rm(temporary) or {} }
}

fn fastc_cache_entry_name(source &FastcSourceFile) string {
	return '${source.path}\n${source.source_offset}'
}

// fastc_collect_file_references_cached is fastc_collect_file_references with the
// result of an unchanged file taken from the cache. It adds the file's entry to
// `entries` and reports whether the entry is new.
fn fastc_collect_file_references_cached(cache &FastcFileCache, table &FastcCacheTable, source_file FastcSourceFile, prefs &pref.Preferences, available_names map[string]bool, mut references map[string]map[string]bool, mut top_level_references map[string]bool, mut entries map[string]string) bool {
	if cache == unsafe { nil } {
		fastc_collect_file_references(source_file, prefs, available_names, mut references, mut
			top_level_references)
		return false
	}
	key := cache.source_key(&source_file) or {
		fastc_collect_file_references(source_file, prefs, available_names, mut references, mut
			top_level_references)
		return false
	}
	name := fastc_cache_entry_name(&source_file)
	if mut r := table.get(name, key) {
		functions := r.count()
		for _ in 0 .. functions {
			function_name := r.text()
			mut combined := map[string]bool{}
			if function_name in references {
				combined = references[function_name].move()
			}
			for _ in 0 .. r.count() {
				combined[r.text()] = true
			}
			references[function_name] = combined.move()
		}
		for _ in 0 .. r.count() {
			top_level_references[r.text()] = true
		}
		if !r.failed && r.pos == r.data.len {
			entries[name] = r.data
			return false
		}
	}
	mut file_references := map[string]map[string]bool{}
	mut file_top_level := map[string]bool{}
	fastc_collect_file_references(source_file, prefs, available_names, mut file_references, mut
		file_top_level)
	mut w := FastcCacheWriter{
		out: strings.new_builder(4096)
	}
	w.u64(key)
	w.int(file_references.len)
	for function_name, names in file_references {
		w.text(function_name)
		w.int(names.len)
		for referenced, _ in names {
			w.text(referenced)
		}
		mut combined := map[string]bool{}
		if function_name in references {
			combined = references[function_name].move()
		}
		for referenced, _ in names {
			combined[referenced] = true
		}
		references[function_name] = combined.move()
	}
	w.int(file_top_level.len)
	for referenced, _ in file_top_level {
		w.text(referenced)
		top_level_references[referenced] = true
	}
	entries[name] = w.out.str()
	return true
}

// entry_key identifies the output of source: the file, its position in the file it was
// cut from, and everything the generation of it reads.
fn (cache &FastcFileCache) entry_key(ctx &FastcFileGenContext, source &FastcSourceFile) ?u64 {
	mut w := cache.source_writer(source)?
	requests := ctx.constant_mono_requests[source.path] or { []FastcMonoRequest{} }
	w.int(requests.len)
	for request in requests {
		w.text(request.source_key)
		w.typ(request.concrete)
	}
	return fastc_file_cache_hash(source.source, fastc_file_cache_hash(w.out.str(), cache.key))
}

fn (cache &FastcFileCache) entry_path(source &FastcSourceFile) string {
	name := fastc_file_cache_hash('${source.path}\n${source.source_offset}', 0)
	return os.join_path_single(cache.dir, '${name.hex()}.fcf')
}

// load returns the output that a previous build generated for source with the same key.
fn (cache &FastcFileCache) load(ctx &FastcFileGenContext, source &FastcSourceFile) ?FastcFileGenOutput {
	key := cache.entry_key(ctx, source)?
	data := os.read_file(cache.entry_path(source)) or { return none }
	mut r := FastcCacheReader{
		data: data
	}
	if r.u64() != key {
		if os.getenv('FASTC_FILE_CACHE_DEBUG') != '' {
			eprintln('file cache key miss ${source.path}:${source.source_offset}')
		}
		return none
	}
	generic_count := r.count()
	mut generic_sources := []string{cap: generic_count}
	for _ in 0 .. generic_count {
		generic := r.text()
		if r.u64() != fastc_generic_source_hash(ctx, generic) {
			if os.getenv('FASTC_FILE_CACHE_DEBUG') != '' {
				eprintln('file cache generic miss ${source.path}:${source.source_offset} ${generic}')
			}
			return none
		}
		generic_sources << generic
	}
	mut output := r.file_output()
	output.generic_sources = generic_sources
	if r.failed || r.pos != data.len {
		if os.getenv('FASTC_FILE_CACHE_DEBUG') != '' {
			eprintln('file cache decode failure ${source.path}:${source.source_offset} failed=${r.failed} pos=${r.pos}/${data.len}')
		}
		return none
	}
	return output
}

// store keeps output for the next build. Failed generations are not kept.
fn (cache &FastcFileCache) store(ctx &FastcFileGenContext, source &FastcSourceFile, output &FastcFileGenOutput) {
	if output.failed {
		return
	}
	key := cache.entry_key(ctx, source) or { return }
	mut w := FastcCacheWriter{
		out: strings.new_builder(output.body.len + output.prototypes.len + 4096)
	}
	w.u64(key)
	w.int(output.generic_sources.len)
	for generic in output.generic_sources {
		w.text(generic)
		w.u64(fastc_generic_source_hash(ctx, generic))
	}
	w.file_output(output)
	path := cache.entry_path(source)
	temporary := '${path}.${os.getpid()}.tmp'
	os.write_file(temporary, w.out.str()) or { return }
	os.rename(temporary, path) or { os.rm(temporary) or {} }
}

// FastcCacheWriter encodes values with their lengths, so distinct values never encode
// alike, and spells out type identities.
struct FastcCacheWriter {
mut:
	out strings.Builder
}

fn (mut w FastcCacheWriter) u64(value u64) {
	for shift := 0; shift < 64; shift += 8 {
		w.out.write_u8(u8(value >> u64(shift)))
	}
}

fn (mut w FastcCacheWriter) int(value int) {
	w.u64(u64(i64(value)))
}

fn (mut w FastcCacheWriter) bool(value bool) {
	w.out.write_u8(if value { u8(1) } else { u8(0) })
}

fn (mut w FastcCacheWriter) text(value string) {
	w.int(value.len)
	w.out.write_string(value)
}

fn (mut w FastcCacheWriter) typ(id u32) {
	w.text(flat.source_type_name(id))
}

fn (mut w FastcCacheWriter) strs(values []string) {
	w.int(values.len)
	for value in values {
		w.text(value)
	}
}

fn (mut w FastcCacheWriter) ints(values []int) {
	w.int(values.len)
	for value in values {
		w.int(value)
	}
}

fn (mut w FastcCacheWriter) bools(values []bool) {
	w.int(values.len)
	for value in values {
		w.bool(value)
	}
}

fn (mut w FastcCacheWriter) type_list(list flat.TypeTextList) {
	w.int(list.ids.len)
	for id in list.ids {
		w.typ(id)
	}
}

fn (mut w FastcCacheWriter) string_map(values map[string]string) {
	w.int(values.len)
	for key, value in values {
		w.text(key)
		w.text(value)
	}
}

fn (mut w FastcCacheWriter) bool_map(values map[string]bool) {
	w.int(values.len)
	for key, value in values {
		w.text(key)
		w.bool(value)
	}
}

fn (mut w FastcCacheWriter) type_bindings(bindings &flat.TypeTextBindings) {
	w.int(bindings.ids.len)
	for name, id in bindings.ids {
		w.text(name)
		w.typ(id)
	}
	w.bool(bindings.base != unsafe { nil })
	if bindings.base != unsafe { nil } {
		w.type_bindings(bindings.base)
	}
}

fn (mut w FastcCacheWriter) source_origins(origins []FastcSourceOrigin) {
	w.int(origins.len)
	for origin in origins {
		w.int(origin.filtered_offset)
		w.int(origin.source_offset)
	}
}

// source_header writes a file's header. The body spans of the files that declare
// generics are left out of the fingerprint (with_body_spans false): only the declaration
// passes read them, and they move with every edit before a generic.
// origins_in_range writes how the offsets in [start, end] map to the original file: the
// origins of the rest of the file, which every field of a file carries, do not matter.
fn (mut w FastcCacheWriter) origins_in_range(origins []FastcSourceOrigin, start int, end int) {
	w.int(fastc_original_source_offset(origins, start))
	for i := fastc_source_origin_index(origins, start) + 1; i < origins.len; i++ {
		origin := origins[i]
		if origin.filtered_offset > end {
			break
		}
		w.int(origin.filtered_offset - start)
		w.int(origin.source_offset)
	}
	w.int(-1)
}

fn (mut w FastcCacheWriter) source_header(header FastcSourceHeader, with_body_spans bool) {
	w.text(header.module_name)
	w.string_map(header.imports)
	w.strs(header.import_order)
	w.strs(header.blank_imports)
	w.bool(header.has_globals)
	w.bool(header.translated)
	w.bool(header.has_constants)
	w.bool(header.has_global_declarations)
	w.bool(header.has_interfaces)
	w.bool(header.has_comptime_if)
	w.bool(header.has_type_keywords)
	w.bool(header.has_generic_fn_syntax)
	w.bool(header.has_select)
	if with_body_spans {
		w.ints(header.body_spans)
	}
}

fn (mut w FastcCacheWriter) struct_field(field &FastcStructField) {
	w.text(field.name)
	w.typ(field.typ)
	w.bool(field.is_public)
	w.bool(field.is_mutable)
	w.bool(field.is_shared)
	w.bool(field.is_required)
	w.bool(field.is_skip)
	w.bool(field.is_function)
	w.bool(field.is_optional_function)
	w.bool(field.is_declared_voidptr)
	w.bool(field.is_shared_pointer)
	w.text(field.module_name)
	w.text(field.path)
	w.string_map(field.imports)
	w.text(field.default_source)
	// Generated C depends on where source text sits in its file only through the names
	// of the function literals in it: a default without one does not read its offsets.
	if fastc_source_may_hold_function_literal(field.default_source) {
		w.int(field.default_source_offset)
		w.origins_in_range(field.default_source_origins, field.default_source_offset,
			field.default_source_offset + field.default_source.len)
	}
	w.bool(field.translated)
	w.text(field.default_value)
	w.strs(field.storage_path)
	w.typ(field.chan_element_type)
	w.typ(field.option_value_type)
	w.type_list(field.fn_parameter_types)
	w.typ(field.fn_return_type)
	w.typ(field.fn_option_value_type)
	w.typ(field.generic_argument_type)
}

// function_signature writes a signature with its declaration's rank among the functions
// of its file instead of its byte offset: generation only orders by offset, and an edit
// that moves later declarations of the file must not change the fingerprint.
fn (mut w FastcCacheWriter) function_signature(signature &FastcFunctionSignature, rank int) {
	w.type_list(signature.parameter_types)
	w.bools(signature.parameter_mutability)
	w.bools(signature.parameter_constness)
	w.bools(signature.parameter_generic_values)
	w.typ(signature.return_type)
	w.type_list(signature.return_types)
	w.typ(signature.option_type)
	w.type_list(signature.returned_fn_parameter_types)
	w.typ(signature.returned_fn_return_type)
	w.typ(signature.returned_fn_option_value_type)
	w.bool(signature.is_variadic)
	w.bool(signature.last_parameter_is_params)
	w.bool(signature.is_public)
	w.bool(signature.is_disabled)
	w.bool(signature.is_c_extern)
	w.bool(signature.is_markused)
	w.bool(signature.is_global)
	w.bool(signature.is_static_method)
	w.int(signature.callable_index_depth)
	w.text(signature.export_name)
	w.text(signature.c_symbol)
	w.text(signature.module_name)
	w.text(signature.path)
	w.int(rank)
}

// generic_method_source writes what every file may read of a generic. Its text and its
// offsets in its file, which move with every edit before it, are left to the entries of
// the files that instantiate it (generic_method_source_text).
fn (mut w FastcCacheWriter) generic_method_source(source &FastcGenericMethodSource) {
	w.text(source.name)
	w.text(source.type_param)
	w.typ(source.receiver_type)
	w.text(source.module_name)
	w.text(source.path)
	w.string_map(source.imports)
	w.source_header(source.header, false)
	w.typ(source.return_type_source)
	w.bool(source.first_param_is_type_param)
	w.int(source.type_param_parameter_index)
	w.text(source.params_source)
}

fn (mut w FastcCacheWriter) generic_method_source_text(source &FastcGenericMethodSource) {
	w.text(source.source)
	// The generic's own `fn` comes first; only literals after it read the offsets.
	start := source.source.index('fn') or { -2 } + 2
	if fastc_source_may_hold_function_literal(source.source[start..]) {
		w.origins_in_range(source.source_origins, source.source_offset, source.source_offset +
			source.source.len)
	}
}

// fastc_source_may_hold_function_literal reports whether text can contain an anonymous
// function, whose C name includes its offset in its file.
fn fastc_source_may_hold_function_literal(text string) bool {
	return text.contains('fn')
}

// fastc_generic_source_hash identifies the text of the generic `key`, or its absence.
fn fastc_generic_source_hash(ctx &FastcFileGenContext, key string) u64 {
	source := ctx.generic_method_sources[key] or { return 0 }
	mut w := FastcCacheWriter{
		out: strings.new_builder(source.source.len + 64)
	}
	w.generic_method_source_text(source)
	return fastc_file_cache_hash(w.out.str(), 1)
}

// fastc_function_ranks numbers the functions of each file in declaration order.
fn fastc_function_ranks(functions map[string]FastcFunctionSignature) map[string]int {
	mut by_path := map[string][]string{}
	for key, signature in functions {
		by_path[signature.path] << key
	}
	mut ranks := map[string]int{}
	for _, keys in by_path {
		mut ordered := keys.clone()
		ordered.sort_with_compare(fn [functions] (a &string, b &string) int {
			pa := functions[*a] or { FastcFunctionSignature{} }.position
			pb := functions[*b] or { FastcFunctionSignature{} }.position
			if pa != pb {
				return if pa < pb { -1 } else { 1 }
			}
			return compare_strings(a, b)
		})
		for index, key in ordered {
			ranks[key] = index
		}
	}
	return ranks
}

// fastc_file_context_fingerprint encodes everything that file generation reads from
// the shared context. FastcFileGenContext fields must all be written here.
fn fastc_file_context_fingerprint(ctx &FastcFileGenContext) string {
	mut w := FastcCacheWriter{
		out: strings.new_builder(16 * 1024 * 1024)
	}
	w.int(ctx.declared_types.len)
	for id, value in ctx.declared_types {
		w.typ(id)
		w.bool(value)
	}
	w.type_bindings(ctx.declared_type_c_names)
	w.int(ctx.declared_type_key_by_name.ids.len)
	for name, id in ctx.declared_type_key_by_name.ids {
		w.typ(name)
		w.typ(id)
	}
	w.strs(ctx.fastc_prefixed_c_names)
	w.bool(ctx.has_c_functions)
	w.bool(ctx.numeric_ops_are_builtin)
	w.bool(ctx.primitive_cmps_builtin)
	w.int(ctx.declared_kinds.len)
	for id, kind in ctx.declared_kinds {
		w.typ(id)
		w.int(int(kind))
	}
	w.int(ctx.enum_flags.len)
	for id, value in ctx.enum_flags {
		w.typ(id)
		w.bool(value)
	}
	w.type_bindings(ctx.enum_field_types)
	w.int(ctx.enum_field_names.len)
	for name, names in ctx.enum_field_names {
		w.text(name)
		w.strs(names)
	}
	w.int(ctx.enum_field_attrs.len)
	for name, attrs in ctx.enum_field_attrs {
		w.text(name)
		w.int(attrs.len)
		for field_attrs in attrs {
			w.strs(field_attrs)
		}
	}
	w.int(ctx.enum_attrs.len)
	for name, attrs in ctx.enum_attrs {
		w.text(name)
		w.strs(attrs)
	}
	w.type_bindings(ctx.alias_base_types)
	w.type_bindings(ctx.fn_alias_return_types)
	w.bool_map(ctx.sum_types)
	w.int(ctx.sum_type_variants.len)
	for key, value in ctx.sum_type_variants {
		w.typ(u32(key >> 32))
		w.typ(u32(key))
		w.bool(value)
	}
	w.bool_map(ctx.heap_structs)
	w.int(ctx.struct_fields.len)
	for name, bindings in ctx.struct_fields {
		w.text(name)
		w.type_bindings(bindings)
	}
	w.int(ctx.struct_field_info.len)
	for name, fields in ctx.struct_field_info {
		w.text(name)
		w.int(fields.len)
		for field in fields {
			w.struct_field(field)
		}
	}
	w.int(ctx.struct_field_lookup.len)
	for name, fields in ctx.struct_field_lookup {
		w.text(name)
		w.int(fields.len)
		for field_name, field in fields {
			w.text(field_name)
			w.struct_field(field)
		}
	}
	w.int(ctx.interface_fields.len)
	for name, field in ctx.interface_fields {
		w.text(name)
		w.text(field.name)
		w.typ(field.typ)
		w.bool(field.is_mutable)
	}
	w.int(ctx.interface_method_names.len)
	for id, names in ctx.interface_method_names {
		w.typ(id)
		w.strs(names)
	}
	w.string_map(ctx.constants)
	w.string_map(ctx.constant_values)
	w.bool_map(ctx.public_constants)
	w.string_map(ctx.globals)
	w.bool(ctx.global_suffix_index.ready)
	w.string_map(ctx.global_suffix_index.keys)
	w.string_map(ctx.global_suffix_index.type_keys)
	w.bool_map(ctx.public_globals)
	w.bool_map(ctx.used_function_names)
	w.bool(ctx.has_startup_inits)
	w.bool(ctx.has_cleanup_hooks)
	ranks := fastc_function_ranks(ctx.functions)
	w.int(ctx.functions.len)
	for key, signature in ctx.functions {
		w.text(key)
		w.function_signature(signature, ranks[key] or { -1 })
	}
	w.string_map(ctx.function_c_names)
	w.type_bindings(ctx.constant_types)
	w.type_bindings(ctx.global_option_types)
	w.type_bindings(ctx.global_channel_elements)
	w.type_bindings(ctx.global_types)
	w.type_bindings(ctx.fixed_array_types)
	w.bool_map(ctx.composite_types)
	w.int(ctx.generic_method_sources.len)
	for key, source in ctx.generic_method_sources {
		w.text(key)
		w.generic_method_source(source)
	}
	w.int(ctx.function_ids.len)
	for name, id in ctx.function_ids {
		w.text(name)
		w.int(id)
	}
	w.bool(ctx.prune_unreachable)
	w.bool_map(ctx.generic_method_names)
	w.string_map(ctx.module_aliases)
	w.int(ctx.constant_mono_requests.len)
	for path, requests in ctx.constant_mono_requests {
		w.text(path)
		w.int(requests.len)
		for request in requests {
			w.text(request.source_key)
			w.typ(request.concrete)
		}
	}
	return w.out.str()
}

fn (mut w FastcCacheWriter) file_output(output &FastcFileGenOutput) {
	w.text(output.prototypes)
	w.text(output.body)
	w.int(output.directive_lines.len)
	for line in output.directive_lines {
		w.int(line.start)
		w.int(line.end)
		w.int(line.kind)
	}
	w.ints(output.function_ids)
	w.ints(output.function_spans)
	w.ints(output.proto_spans)
	w.ints(output.ref_starts)
	w.ints(output.refs)
	w.ints(output.root_refs)
	w.bool(output.has_main_entry)
	w.strs(output.export_prototypes)
	w.type_bindings(output.fixed_array_types)
	w.bool_map(output.composite_types)
	w.string_map(output.spawn_typedefs)
	w.string_map(output.spawn_helpers)
	w.string_map(output.mono_definitions)
	w.strs(output.c_flags)
	w.strs(output.preinclude_lines)
}

// FastcCacheReader decodes what FastcCacheWriter wrote. A truncated or corrupt entry
// sets `failed` instead of reading out of bounds.
struct FastcCacheReader {
	data string
mut:
	pos    int
	failed bool
}

fn (mut r FastcCacheReader) u64() u64 {
	if r.pos + 8 > r.data.len {
		r.failed = true
		r.pos = r.data.len
		return 0
	}
	mut value := u64(0)
	for i in 0 .. 8 {
		value |= u64(r.data[r.pos + i]) << u64(8 * i)
	}
	r.pos += 8
	return value
}

fn (mut r FastcCacheReader) int() int {
	return int(i64(r.u64()))
}

// count reads a length, which cannot exceed the bytes that remain.
fn (mut r FastcCacheReader) count() int {
	n := r.int()
	if n < 0 || n > r.data.len - r.pos {
		r.failed = true
		r.pos = r.data.len
		return 0
	}
	return n
}

fn (mut r FastcCacheReader) bool() bool {
	if r.pos >= r.data.len {
		r.failed = true
		return false
	}
	value := r.data[r.pos] != 0
	r.pos++
	return value
}

fn (mut r FastcCacheReader) text() string {
	n := r.count()
	value := r.data[r.pos..r.pos + n]
	r.pos += n
	return value
}

fn (mut r FastcCacheReader) strs() []string {
	n := r.count()
	mut values := []string{cap: n}
	for _ in 0 .. n {
		values << r.text()
	}
	return values
}

fn (mut r FastcCacheReader) ints() []int {
	n := r.count()
	mut values := []int{cap: n}
	for _ in 0 .. n {
		values << r.int()
	}
	return values
}

fn (mut r FastcCacheReader) string_map() map[string]string {
	n := r.count()
	mut values := map[string]string{}
	for _ in 0 .. n {
		key := r.text()
		values[key] = r.text()
	}
	return values
}

fn (mut r FastcCacheReader) bool_map() map[string]bool {
	n := r.count()
	mut values := map[string]bool{}
	for _ in 0 .. n {
		key := r.text()
		values[key] = r.bool()
	}
	return values
}

fn (mut r FastcCacheReader) type_bindings() flat.TypeTextBindings {
	mut bindings := flat.TypeTextBindings{}
	n := r.count()
	for _ in 0 .. n {
		name := r.text()
		bindings.set(name, r.text())
	}
	if r.bool() {
		// File outputs hold their own bindings; a base is not expected.
		r.failed = true
	}
	return bindings
}

fn (mut r FastcCacheReader) file_output() FastcFileGenOutput {
	prototypes := r.text()
	body := r.text()
	lines := r.count()
	mut directive_lines := []FastcCDirectiveLine{cap: lines}
	for _ in 0 .. lines {
		start := r.int()
		end := r.int()
		directive_lines << FastcCDirectiveLine{
			start: start
			end:   end
			kind:  r.int()
		}
	}
	function_ids := r.ints()
	function_spans := r.ints()
	proto_spans := r.ints()
	ref_starts := r.ints()
	refs := r.ints()
	root_refs := r.ints()
	has_main_entry := r.bool()
	export_prototypes := r.strs()
	fixed_array_types := r.type_bindings()
	composite_types := r.bool_map()
	spawn_typedefs := r.string_map()
	spawn_helpers := r.string_map()
	mono_definitions := r.string_map()
	c_flags := r.strs()
	preinclude_lines := r.strs()
	return FastcFileGenOutput{
		prototypes:        prototypes
		body:              body
		directive_lines:   directive_lines
		function_ids:      function_ids
		function_spans:    function_spans
		proto_spans:       proto_spans
		ref_starts:        ref_starts
		refs:              refs
		root_refs:         root_refs
		has_main_entry:    has_main_entry
		export_prototypes: export_prototypes
		fixed_array_types: fixed_array_types
		composite_types:   composite_types
		spawn_typedefs:    spawn_typedefs
		spawn_helpers:     spawn_helpers
		mono_definitions:  mono_definitions
		c_flags:           c_flags
		preinclude_lines:  preinclude_lines
	}
}

// fastc_embedded_payload returns the C definition of the embedded file at `resolved`,
// kept in `cache` while the file keeps its size and time. A file changed within the last
// two seconds is not kept: its time may not show a change that follows in the same second.
fn fastc_embedded_payload(cache &FastcFileCache, resolved string, name string) !string {
	if cache == unsafe { nil } {
		content := os.read_file(resolved) or { return error('fastc cannot read embedded file `${resolved}`') }
		return fastc_embed_c_string_value(content, 'const u8 ${name}[] = ', ';\n')
	}
	signature := fastc_file_signature(resolved)
	key := fastc_file_cache_hash('${signature}\n${name}', cache.key)
	path := os.join_path_single(cache.dir, '${fastc_file_cache_hash(resolved, 0).hex()}.embed')
	if data := os.read_file(path) {
		mut r := FastcCacheReader{
			data: data
		}
		if r.u64() == key && !r.failed {
			return data[r.pos..]
		}
	}
	content := os.read_file(resolved) or { return error('fastc cannot read embedded file `${resolved}`') }
	payload := fastc_embed_c_string_value(content, 'const u8 ${name}[] = ', ';\n')
	if os.file_last_mod_unix(resolved) < time.now().unix() - 2 {
		mut w := FastcCacheWriter{
			out: strings.new_builder(payload.len + 8)
		}
		w.u64(key)
		w.out.write_string(payload)
		temporary := '${path}.${os.getpid()}.tmp'
		os.write_file(temporary, w.out.str()) or {
			os.rm(temporary) or {}
			return payload
		}
		os.rename(temporary, path) or { os.rm(temporary) or {} }
	}
	return payload
}

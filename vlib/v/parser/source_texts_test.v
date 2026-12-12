module parser

import os
import strings
import v.pref
import v.workers

fn source_texts_test_root(name string) string {
	root := os.join_path(os.vtmp_dir(), 'v3_parser_source_texts_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	return root
}

fn fn_decl_names(p &Parser) []string {
	mut names := []string{}
	for node in p.a.nodes {
		if node.kind == .fn_decl {
			names << node.value
		}
	}
	return names
}

// A parser that is asked to keep its sources records the text of each file it
// parsed under the id of that file; by default it records none.
fn test_keep_source_texts_records_the_text_of_each_parsed_file() {
	root := source_texts_test_root('keep')
	defer {
		os.rmdir_all(root) or {}
	}
	first := os.join_path(root, 'first.v')
	second := os.join_path(root, 'second.v')
	first_text := 'module main\n\nfn first() {}\n'
	second_text := 'module main\n\nfn second() {}\n'
	os.write_file(first, first_text)!
	os.write_file(second, second_text)!
	mut p := Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	p.parse_files_with_starts([first, second])
	assert p.a.source_texts.len == 2
	for file_id, file in p.a.source_files {
		expected := if file.name == first { first_text } else { second_text }
		assert p.a.source_texts[file_id] == expected, file.name
	}
	// The texts outlive the buffers that parsing drops.
	p.release_source_storage()
	assert p.a.source_texts.len == 2
	mut plain := Parser.new(pref.new_preferences())
	plain.parse_files_with_starts([first, second])
	assert plain.a.source_texts.len == 0
}

// A preloaded source is parsed instead of the contents of the file, so the
// file is not read: here it does not even exist.
fn test_preload_source_is_parsed_in_place_of_the_file() {
	root := source_texts_test_root('preload')
	defer {
		os.rmdir_all(root) or {}
	}
	on_disk := os.join_path(root, 'on_disk.v')
	os.write_file(on_disk, 'module main\n\nfn from_disk() {}\n')!
	missing := os.join_path(root, 'missing.v')
	mut p := Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	p.preload_source(missing, 'module main\n\nfn preloaded() {}\n')
	p.parse_files_with_starts([missing, on_disk])
	assert p.diagnostics.len == 0
	assert fn_decl_names(p) == ['preloaded', 'from_disk']
	mut kept := []string{}
	for file_id, file in p.a.source_files {
		kept << '${os.file_name(file.name)}:${p.a.source_texts[file_id].len}'
	}
	kept.sort()
	assert kept == ['missing.v:31', 'on_disk.v:31']
	// Once the preloaded texts are dropped, the path is read from disk again.
	p.clear_preloaded_sources()
	assert p.preloaded_sources.len == 0
	mut again := Parser.new(pref.new_preferences())
	again.parse_files_with_starts([missing])
	assert again.diagnostics.len == 1
	assert again.diagnostics[0].message.starts_with('error reading source')
}

fn test_empty_preloaded_source_and_imported_generated_types_use_the_snapshot() {
	root := source_texts_test_root('imported_generated')
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(os.join_path(root, 'generated_types'))!
	module_path := os.join_path(root, 'generated_types', 'types.v')
	os.write_file(module_path, '@[generated]\nmodule generated_types\npub struct disk_only {}\n')!
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, 'module main\nimport generated_types\nfn main() {}\n')!
	mut p := Parser.new(pref.new_preferences())
	p.preload_source(os.real_path(module_path), '@[generated]\nmodule generated_types\npub type lower_result = Good(int) | Bad(string)\n')
	p.parse_file(main_path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert p.is_imported_named_variant_owner_name('generated_types', 'lower_result')
	assert !p.is_imported_named_variant_owner_name('generated_types', 'disk_only')

	mut empty := Parser.new(pref.new_preferences())
	empty.keep_source_texts = true
	empty.preload_source(main_path, '')
	empty.parse_file(main_path)
	assert empty.diagnostics.len == 0, empty.diagnostics.str()
	assert fn_decl_names(empty) == []string{}
	assert empty.a.source_texts.len == 1
	for _, text in empty.a.source_texts {
		assert text == ''
	}
}

fn test_imported_constant_match_patterns_do_not_index_variant_declarations() {
	root := source_texts_test_root('imported_constant_pattern')
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(os.join_path(root, 'generated_types'))!
	module_path := os.join_path(root, 'generated_types', 'types.v')
	os.write_file(module_path, '@[generated]\nmodule generated_types\npub const lower_const = 1\npub type lower_result = Good(int) | Bad(string)\npub type lower_generic[T] = Good(T) | Bad(string)\n')!
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, 'module main\nimport generated_types\nfn selected(code int) {\nmatch code {\ngenerated_types.lower_const {}\nelse {}\n}\n}\n')!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(main_path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert p.named_variant_import_scans.len == 0
	assert p.is_imported_named_variant_owner_name('generated_types', 'lower_result')
	for owner in ['lower_result', 'lower_generic[int]'] {
		os.write_file(main_path, 'module main\nimport generated_types\nfn selected(code int) {\nmatch code {\ngenerated_types.${owner}.Good {}\nelse {}\n}\n}\n')!
		mut variants := Parser.new(pref.new_preferences())
		variants.parse_file(main_path)
		assert variants.diagnostics.len == 0, variants.diagnostics.str()
		assert variants.named_variant_import_scans.len == 1
	}
}

// declared_texts lists the declarations and string literals of a parsed
// program, the part of it that the selected compile-time branches decide.
fn declared_texts(p &Parser) []string {
	mut texts := []string{}
	for node in p.a.nodes {
		if node.kind in [.fn_decl, .const_field, .string_literal] {
			texts << '${node.kind}:${node.value_text()}'
		}
	}
	return texts
}

// A template in an early chunk of a parallel parse takes file ids of its own,
// so the ids of the files in the later chunks move. The kept texts have to move
// with them: each one stays the text of the file that has its id.
fn test_parallel_parse_keeps_each_text_under_the_id_of_its_file() {
	root := source_texts_test_root('parallel_ids')
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'worker.txt'), 'first\nsecond\n')!
	mut files := []string{cap: 4}
	mut texts := map[string]string{}
	// Keep four files above the parallel parse byte threshold.
	padding := '/*' + ' '.repeat(40 * 1024) + '*/\n'
	for file_index in 0 .. 4 {
		template := if file_index == 0 {
			"fn templated_action() string {\n\treturn \$tmpl('worker.txt')\n}\n\n"
		} else {
			''
		}
		path := os.join_path(root, '${file_index}.v')
		text := 'module main\n\n${template}${padding}fn kept_text_${file_index}() int { return ${file_index} }\n'
		os.write_file(path, text)!
		files << path
		texts[path] = text
	}
	mut p := Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	p.a.worker_pool = workers.new(3)
	_, was_parallel := p.parse_files_dispatch(files, true)
	assert was_parallel
	// The template took ids between those of the first file and of the others.
	assert p.a.source_files.len > files.len
	mut kept := []string{}
	for file_id, text in p.a.source_texts {
		file := p.a.source_files[file_id] or { panic('the kept text ${file_id} has no file') }
		assert text == texts[file.name], file.name
		kept << file.name
	}
	kept.sort()
	assert kept == files
	// Keep the C allocation identities before release_source_storage transfers
	// their ownership to the kept-text table and clears batch_source_buffers.
	mut owned_sources := &BatchSources{
		sources:  p.batch_source_buffers.clone()
		borrowed: []bool{len: p.batch_source_buffers.len}
	}
	p.release_source_storage()
	assert p.batch_source_buffers.len == 0
	for file_id, text in p.a.source_texts {
		file := p.a.source_files[file_id] or { panic('missing retained source ${file_id}') }
		assert text == texts[file.name], file.name
	}
	// Release only known C buffers still owned by the table, after the final
	// assertions. Borrowed/preloaded texts and V-allocated copies are not ours.
	for i, source in owned_sources.sources {
		owned_sources.borrowed[i] = true
		for _, text in p.a.source_texts {
			if text.str == source.str {
				owned_sources.borrowed[i] = false
				break
			}
		}
	}
	p.a.source_texts.clear()
	owned_sources.release(0, owned_sources.sources.len)
}

// The parallel const prepasses scan the sources before the workers parse them.
// They have to scan the text that is parsed, the preloaded one, or the workers
// start from constants that the parsed program does not declare. The file on
// the disk declares another value here, as it would after an edit.
fn test_parallel_const_prepasses_scan_the_preloaded_sources() {
	root := source_texts_test_root('parallel_prepass')
	defer {
		os.rmdir_all(root) or {}
	}
	contents := [
		"const route_has_get_method = 'GET /users'.starts_with('GET')\n",
		"\$if route_has_get_method { const chosen = 'yes' } \$else { const chosen = 'no' }\n",
		"\$if chosen == 'yes' { fn selected() string { return 'yes' } } \$else { fn selected() string { return 'no' } }\n",
		'fn main() { println(selected()) }\n',
	]
	disk_override := "module main\nconst chosen = 'no'\n"
	source_size := 40_000
	mut padded := strings.new_builder(source_size + 1)
	mut paths := []string{}
	mut sources := []string{}
	for i, content in contents {
		path := os.join_path(root, '${i}.v')
		padded.write_string2('module main\n', content)
		padded.write_repeated_rune(`\n`, source_size - padded.len)
		source := padded.str()
		if i == 1 {
			padded.write_string(disk_override)
			padded.write_repeated_rune(`\n`, source_size - padded.len)
			os.write_file(path, padded.str())!
		}
		paths << path
		sources << source
	}
	mut parsed := [][]string{}
	for parallel in [false, true] {
		mut p := Parser.new(pref.new_preferences())
		for i, path in paths {
			p.preload_source(path, sources[i])
		}
		if parallel {
			p.a.worker_pool = workers.new(3)
		}
		_, used_parallel := p.parse_files_dispatch(paths, parallel)
		assert used_parallel == parallel
		assert p.diagnostics.len == 0, p.diagnostics.str()
		p.resolve_comptime_string_declarations()
		assert p.comptime_const_values[comptime_const_value_key('main', 'chosen')] == "'yes'", p.comptime_const_values.str()
		assert p.a.nodes.filter(it.kind == .fn_decl && it.value == 'selected').len == 1
		parsed << declared_texts(p)
	}
	// Both parses select the branches of the preloaded text, not of the file.
	assert parsed[0] == ['string_literal:GET /users', 'string_literal:GET',
		'const_field:route_has_get_method', 'string_literal:yes', 'const_field:chosen',
		'string_literal:yes', 'fn_decl:selected', 'fn_decl:main']
	assert parsed[1] == parsed[0]
}

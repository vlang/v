module parser

import os
import path
import v.flat
import v.util

// EmbedDirOptions are the flags accepted after the patterns of `$embed_dir`
// and `$embed_files`.
struct EmbedDirOptions {
mut:
	include_all      bool
	compression_type string = 'none'
}

// EmbedLiveRule is one pattern a development build keeps, so that `EmbeddedFS.live`
// can rescan the source tree with the same selection the build used.
struct EmbedLiveRule {
	prefix  string
	pattern string
}

// embed_pattern_split splits a pattern into the literal directory prefix and
// the wildcard remainder, both using `/` separators.
fn embed_pattern_split(pattern string) (string, string) {
	normalized := if os.path_separator == '\\' { pattern.replace('\\', '/') } else { pattern }
	prefix := util.embed_pattern_prefix(pattern)
	if prefix.len == 0 {
		return '', normalized
	}
	if prefix.len >= normalized.len {
		return prefix.trim_right('/'), ''
	}
	return prefix, normalized[prefix.len + 1..]
}

// embed_glob_match reports whether name matches pattern, where a whole `**`
// element matches zero or more elements and other elements follow `path.match`.
fn embed_glob_match(pattern string, name string) bool {
	return embed_glob_parts_match(pattern.split('/'), 0, name.split('/'), 0)
}

fn embed_glob_parts_match(pattern []string, pi int, name []string, ni int) bool {
	if pi == pattern.len {
		return ni == name.len
	}
	if pattern[pi] == '**' {
		for skip := 0; ni + skip <= name.len; skip++ {
			if embed_glob_parts_match(pattern, pi + 1, name, ni + skip) {
				return true
			}
		}
		return false
	}
	if ni >= name.len {
		return false
	}
	if !path.match(pattern[pi], name[ni]) or { return false } {
		return false
	}
	return embed_glob_parts_match(pattern, pi + 1, name, ni + 1)
}

// embed_pattern_matches reports whether a file matches a pattern. A pattern
// that names a directory matches everything below it.
fn embed_pattern_matches(pattern string, name string) bool {
	if pattern == '' {
		return true
	}
	if embed_glob_match(pattern, name) {
		return true
	}
	return embed_glob_match(pattern + '/**', name)
}

// embed_hidden_ok reports whether every element of a matched remainder may be
// embedded. Elements starting with `.` or `_` are skipped unless `all` was given.
fn embed_hidden_ok(rest string, include_all bool) bool {
	if include_all {
		return true
	}
	for part in rest.split('/') {
		if part.starts_with('.') || part.starts_with('_') {
			return false
		}
	}
	return true
}

// embed_relative_name returns the slash-separated name of file below root.
fn embed_relative_name(root string, file string) string {
	rel := file[root.len..]
	if os.path_separator == '\\' {
		return rel.trim_left('/\\').replace('\\', '/')
	}
	return rel.trim_left('/')
}

// embed_source_path is the value stored in EmbedFileData.path: what the user
// would have written in a `$embed_file` call for this file. It keeps the paths
// of different embedded files distinct, which the production index requires.
fn embed_source_path(root string, rel string) string {
	trimmed := root.trim_right('/\\')
	if trimmed == '' || trimmed == '.' {
		return rel
	}
	return trimmed + '/' + rel
}

// embed_normalize_path turns native separators into `/`.
fn embed_normalize_path(p string) string {
	if os.path_separator == '\\' {
		return p.replace('\\', '/')
	}
	return p
}

// embed_common_prefix returns the longest common leading elements of paths.
fn embed_common_prefix(paths []string) string {
	if paths.len == 0 {
		return ''
	}
	mut common := embed_normalize_path(paths[0]).trim_right('/').split('/')
	for other in paths[1..] {
		parts := embed_normalize_path(other).trim_right('/').split('/')
		mut n := 0
		for n < common.len && n < parts.len && common[n] == parts[n] {
			n++
		}
		common = common[..n]
	}
	return common.join('/')
}

// parse_embed_dir_expr parses `$embed_dir(path, ...)` and `$embed_files(pattern, ...)`.
// Both are expanded here into an ordinary EmbeddedFS struct literal whose files
// are the same synthetic EmbedFileData literals that `$embed_file` produces, so
// the checker, codegen, payload and cache handling stay shared.
fn (mut p Parser) parse_embed_dir_expr(embed_start int, is_glob bool) flat.NodeId {
	call_name := if is_glob { 'embed_files' } else { 'embed_dir' }
	p.next() // skip the call name
	if p.tok != .lpar {
		return flat.empty_node
	}
	p.next()
	mut patterns := []string{}
	mut options := EmbedDirOptions{}
	for p.tok != .rpar && p.tok != .eof {
		if p.tok == .comma {
			p.next()
			continue
		}
		if p.tok == .string {
			patterns << strip_quotes(p.lit)
			p.next()
			continue
		}
		if p.tok == .dot {
			p.next()
			if p.tok == .name {
				options.compression_type = p.lit
				p.next()
			}
			continue
		}
		if p.tok == .name && p.lit == 'all' && p.peek() in [.comma, .rpar] {
			options.include_all = true
			p.next()
			continue
		}
		if p.tok == .name && p.lit in ['none', 'zlib', 'gzip'] && p.peek() in [.comma, .rpar] {
			options.compression_type = p.lit
			p.next()
			continue
		}
		expr := p.expr(.lowest)
		if value := p.comptime_node_value(expr) {
			patterns << comptime_cond_value(value)
		} else {
			p.record_diagnostic_span('`${call_name}` needs a compile time known path',
				embed_start, p.prev_tok_end)
		}
	}
	p.check(.rpar)
	if p.prefs.is_fmt {
		return p.embed_empty_fs(embed_start)
	}
	if patterns.len == 0 {
		p.record_diagnostic_span('`${call_name}` needs at least one path', embed_start,
			p.prev_tok_end)
		return p.embed_empty_fs(embed_start)
	}
	if is_glob {
		return p.embed_files_node(embed_start, patterns, options)
	}
	if patterns.len > 1 {
		p.record_diagnostic_span('`embed_dir` takes one directory; use `embed_files` for several patterns',
			embed_start, p.prev_tok_end)
	}
	return p.embed_dir_node(embed_start, patterns[0], options)
}

// embed_empty_fs is the valid, empty EmbeddedFS literal returned when a call
// cannot be expanded; a diagnostic has already been recorded.
fn (mut p Parser) embed_empty_fs(embed_start int) flat.NodeId {
	return p.a.add_node(flat.Node{
		kind:         .struct_init
		source_value: flat.source_type_id('embed_file.EmbeddedFS')
		typ:          flat.source_type_id('embed_file.EmbeddedFS')
		pos:          p.span_to(embed_start)
	})
}

// embed_dir_node expands one directory into an EmbeddedFS.
fn (mut p Parser) embed_dir_node(embed_start int, dir string, options EmbedDirOptions) flat.NodeId {
	display_root := dir.trim_right('/\\')
	abs_root := p.embed_file_abs_path(display_root, embed_start)
	if abs_root.len == 0 || !os.is_dir(abs_root) {
		p.record_diagnostic_span('cannot embed directory `${dir}`: not a directory', embed_start,
			p.prev_tok_end)
		return p.embed_empty_fs(embed_start)
	}
	files := util.embed_walk(abs_root, options.include_all).files
	return p.embed_fs_node(embed_start, if display_root == '' { '.' } else { display_root },
		abs_root, files, [EmbedLiveRule{ prefix: '.', pattern: '**' }], options)
}

// embed_files_node expands glob patterns into an EmbeddedFS rooted at their
// common literal prefix.
fn (mut p Parser) embed_files_node(embed_start int, patterns []string, options EmbedDirOptions) flat.NodeId {
	mut abs_prefixes := []string{}
	mut remainders := []string{}
	mut display_prefixes := []string{}
	for pattern in patterns {
		prefix, rest := embed_pattern_split(pattern)
		mut abs_prefix := if prefix == '' {
			os.real_path(os.dir(p.cur_file))
		} else {
			p.embed_file_abs_path(prefix, embed_start)
		}
		mut remainder := rest
		mut display_prefix := prefix
		if os.is_file(abs_prefix) {
			remainder = os.file_name(abs_prefix) + if remainder == '' {
				''
			} else {
				'/' + remainder
			}
			abs_prefix = os.dir(abs_prefix)
			display_prefix = os.dir(prefix)
		}
		abs_prefixes << abs_prefix
		remainders << remainder
		display_prefixes << display_prefix
	}
	common_abs := embed_common_prefix(abs_prefixes)
	if common_abs == '' || !os.is_dir(common_abs) {
		p.record_diagnostic_span('cannot embed `${patterns.join(', ')}`: no matching directory',
			embed_start, p.prev_tok_end)
		return p.embed_empty_fs(embed_start)
	}
	display_root := embed_common_prefix(display_prefixes)
	mut seen := map[string]bool{}
	mut files := []string{}
	mut matched := []bool{len: patterns.len}
	for i, abs_prefix in abs_prefixes {
		for file in util.embed_walk(abs_prefix, true).files {
			rest := embed_relative_name(abs_prefix, file)
			if !embed_hidden_ok(rest, options.include_all) {
				continue
			}
			if !embed_pattern_matches(remainders[i], rest) {
				continue
			}
			matched[i] = true
			if !seen[file] {
				seen[file] = true
				files << file
			}
		}
	}
	for i, did_match in matched {
		if !did_match {
			p.record_diagnostic_span('cannot embed `${patterns[i]}`: no files match', embed_start,
				p.prev_tok_end)
		}
	}
	files.sort()
	mut rules := []EmbedLiveRule{cap: abs_prefixes.len}
	for i, abs_prefix in abs_prefixes {
		prefix := embed_relative_name(common_abs, abs_prefix)
		rules << EmbedLiveRule{
			prefix:  if prefix == '' { '.' } else { prefix }
			pattern: remainders[i]
		}
	}
	return p.embed_fs_node(embed_start, if display_root == '' { '.' } else { display_root },
		common_abs, files, rules, options)
}

// embed_fs_node builds `EmbeddedFS{ root: ..., aroot: ..., files: [...], ... }`.
fn (mut p Parser) embed_fs_node(embed_start int, root string, abs_root string, files []string, rules []EmbedLiveRule, options EmbedDirOptions) flat.NodeId {
	// An embedded payload is never re-read from disk, so the absolute root is
	// only kept for development builds that reload from it.
	needs_runtime_path := !p.embed_file_payload_is_embedded()
	mut elements := []flat.NodeId{cap: files.len}
	for file in files {
		rel := embed_relative_name(abs_root, file)
		elements << p.embed_file_entry_node(embed_start, file, rel, embed_source_path(root,
			rel), options.compression_type, needs_runtime_path)
	}
	files_array := p.a.add_node(flat.Node{
		kind:           .array_literal
		children_start: p.add_children(elements)
		children_count: flat.child_count(elements.len)
		pos:            p.span_to(embed_start)
	})
	mut fields := [
		p.embed_file_field('root', p.add_val_id(5, root)),
		p.embed_file_field('aroot', p.add_val_id(5, if needs_runtime_path { abs_root } else { '' })),
		p.embed_file_field('files', files_array),
	]
	if needs_runtime_path {
		// The live view rescans the source tree with the same selection the
		// build used, so it has to carry that selection.
		fields << p.embed_file_field('include_all', p.add_val_id(3, options.include_all.str()))
		mut rule_nodes := []flat.NodeId{cap: rules.len}
		for rule in rules {
			rule_fields := [
				p.embed_file_field('prefix', p.add_val_id(5, rule.prefix)),
				p.embed_file_field('pattern', p.add_val_id(5, rule.pattern)),
			]
			rule_nodes << p.a.add_node(flat.Node{
				kind:           .struct_init
				source_value:   flat.source_type_id('embed_file.EmbedRule')
				typ:            flat.source_type_id('embed_file.EmbedRule')
				children_start: p.add_children(rule_fields)
				children_count: flat.child_count(rule_fields.len)
				pos:            p.span_to(embed_start)
			})
		}
		rules_array := p.a.add_node(flat.Node{
			kind:           .array_literal
			children_start: p.add_children(rule_nodes)
			children_count: flat.child_count(rule_nodes.len)
			pos:            p.span_to(embed_start)
		})
		fields << p.embed_file_field('rules', rules_array)
	}
	return p.a.add_node(flat.Node{
		kind:           .struct_init
		source_value:   flat.source_type_id('embed_file.EmbeddedFS')
		typ:            flat.source_type_id('embed_file.EmbeddedFS')
		children_start: p.add_children(fields)
		children_count: flat.child_count(fields.len)
		pos:            p.span_to(embed_start)
	})
}

// embed_file_entry_node builds one `EmbeddedFile{ name: ..., file: EmbedFileData{...} }`.
fn (mut p Parser) embed_file_entry_node(embed_start int, abs_path string, rel_name string, source_path string, compression_type string, needs_runtime_path bool) flat.NodeId {
	mut file_size := os.file_size(abs_path)
	if file_size > max_embed_file_size {
		p.record_diagnostic_span('cannot embed file "${abs_path}": file exceeds the ${max_embed_file_size} byte limit',
			embed_start, p.prev_tok_end)
		file_size = 0
	}
	size := int(file_size)
	mut hash := u64(0)
	mut data_fields := [
		p.embed_file_field('path', p.add_val_id(5, source_path)),
		p.embed_file_field('apath', p.add_val_id(5, if needs_runtime_path { abs_path } else { '' })),
		p.embed_file_field('len', p.add_val_id(1, size.str())),
	]
	if payload := p.embed_file_payload(abs_path, compression_type, embed_start) {
		hash = payload.hash
		data_fields << p.embed_payload_fields(payload)
	}
	if compression_type !in ['none', 'zlib', 'gzip'] {
		data_fields << p.a.add_node(flat.Node{
			kind:  .directive
			value: 'embed_invalid_compression:${compression_type}'
			pos:   p.span_to(embed_start)
		})
	}
	data := p.a.add_node(flat.Node{
		kind:           .struct_init
		source_value:   flat.source_type_id('embed_file.EmbedFileData')
		typ:            flat.source_type_id('embed_file.EmbedFileData')
		children_start: p.add_children(data_fields)
		children_count: flat.child_count(data_fields.len)
		pos:            p.span_to(embed_start)
	})
	mut entry_fields := [
		p.embed_file_field('name', p.add_val_id(5, rel_name)),
		p.embed_file_field('file', data),
	]
	if hash != 0 {
		entry_fields << p.embed_file_field('hash', p.add_val_id(1, hash.str()))
	}
	return p.a.add_node(flat.Node{
		kind:           .struct_init
		source_value:   flat.source_type_id('embed_file.EmbeddedFile')
		typ:            flat.source_type_id('embed_file.EmbeddedFile')
		children_start: p.add_children(entry_fields)
		children_count: flat.child_count(entry_fields.len)
		pos:            p.span_to(embed_start)
	})
}

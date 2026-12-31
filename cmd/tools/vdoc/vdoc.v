module main

import x.markdown
import os
import time
import strings
import runtime
import document as doc
import v.vmod
import v.util
import json2
import term

struct Readme {
	frontmatter map[string]string
	content     string
	path        string
}

enum OutputType {
	unset
	none
	html
	markdown
	json
	ansi // text with ANSI color escapes
	plaintext
}

@[heap]
struct VDoc {
	cfg Config @[required]
mut:
	docs                []doc.Doc
	assets              map[string]string
	manifest            vmod.Manifest
	search_index        []string
	search_data         []SearchResult
	search_module_index []string // search results are split into a module part and the rest
	search_module_data  []SearchModuleResult
	example_failures    int // how many times an example failed to compile or run with non 0 exit code; when positive, finish with exit code 1
	example_oks         int // how many ok examples were found when `-run-examples` was passed, that compiled and finished with 0 exit code.
}

//
struct Output {
mut:
	path      string
	typ       OutputType = .unset
	file_name string
}

struct ParallelDoc {
	d   doc.Doc
	out Output
}

fn (vd &VDoc) gen_json(d doc.Doc) string {
	cfg := vd.cfg
	mut jw := strings.new_builder(200)
	jw.write_string('{"module_name":"${d.head.name}",')
	if d.head.comments.len > 0 && cfg.include_comments {
		comments := if cfg.include_examples {
			d.head.merge_comments()
		} else {
			d.head.merge_comments_without_examples()
		}
		jw.write_string('"description":"${escape(comments)}",')
	}
	jw.write_string('"contents":')
	jw.write_string(json2.encode(d.contents.keys().map(d.contents[it])))
	jw.write_string(',"generator":"vdoc","time_generated":"${d.time_generated.str()}"}')
	return jw.str()
}

fn (mut vd VDoc) gen_plaintext(d doc.Doc) string {
	cfg := vd.cfg
	mut pw := strings.new_builder(200)
	if cfg.is_color && d.head.content.contains(' ') {
		content_arr := d.head.content.split(' ')
		pw.writeln('${term.bright_blue(content_arr[0])} ${term.green(content_arr[1])}')
	} else {
		pw.writeln('${d.head.content}')
	}
	if cfg.include_comments {
		comments := if cfg.include_examples {
			d.head.merge_comments()
		} else {
			d.head.merge_comments_without_examples()
		}
		if comments.trim_space().len > 0 {
			pw.writeln(indent(comments))
		}
	}
	pw.writeln('')
	vd.write_plaintext_content(d.contents.arr(), mut pw)
	return pw.str()
}

fn indent(s string) string {
	return '    ' + s.replace('\n', '\n    ')
}

fn dn_to_location(cn doc.DocNode) string {
	location := '${util.path_styled_for_error_messages(cn.file_path)}:${cn.pos.line_nr + 1:-4}'
	if location.len > 24 {
		return '${location:-38s} '
	}
	return '${location:-24s} '
}

fn write_location(cn doc.DocNode, mut pw strings.Builder) {
	pw.write_string(dn_to_location(cn))
}

// write_plaintext_declaration writes the declaration of `cn`, after the platforms that it is
// available on, as a comment, since they apply to all the declarations of a group of constants.
fn (vd &VDoc) write_plaintext_declaration(cn doc.DocNode, mut pw strings.Builder) {
	cfg := vd.cfg
	platforms := doc.platforms_note(cn.platforms, fn (name string) string {
		return name
	})
	if platforms != '' {
		pw.writeln(if cfg.is_color { color_highlight('// ${platforms}') } else { '// ${platforms}' })
	}
	if cfg.show_loc {
		write_location(cn, mut pw)
	}
	if cfg.is_color {
		pw.writeln(color_highlight(cn.content))
	} else {
		pw.writeln(cn.content)
	}
}

// write_plaintext_comments writes the doc comment of `cn`, with its examples.
fn (vd &VDoc) write_plaintext_comments(cn doc.DocNode, mut pw strings.Builder) {
	cfg := vd.cfg
	if cn.comments.len == 0 || !cfg.include_comments {
		return
	}
	comments := cn.merge_comments_without_examples()
	pw.writeln(indent(comments.trim_space()))
	if cfg.include_examples {
		examples := cn.examples()
		for ex in examples {
			pw.write_string('    Example: ')
			mut fex := ex
			if ex.index_u8(`\n`) >= 0 {
				// multi-line example
				pw.write_u8(`\n`)
				fex = indent(ex)
			}
			if cfg.is_color {
				fex = color_highlight(fex)
			}
			pw.writeln(fex)
		}
	}
}

fn (mut vd VDoc) write_plaintext_content(contents []doc.DocNode, mut pw strings.Builder) {
	cfg := vd.cfg
	for cn in contents {
		if cn.content.len > 0 {
			vd.write_plaintext_declaration(cn, mut pw)
			// The comment is shown once, after all the declarations, unless they have their own.
			comments_apart := has_variant_comments(cn)
			if comments_apart {
				vd.write_plaintext_comments(cn, mut pw)
			}
			for variant in cn.variants {
				vd.write_plaintext_declaration(variant, mut pw)
				if cfg.include_comments && has_own_comments(variant, cn) {
					pw.writeln(indent(variant.merge_comments_without_examples().trim_space()))
				}
			}
			if !comments_apart {
				vd.write_plaintext_comments(cn, mut pw)
			}
		}
		vd.write_plaintext_content(cn.children, mut pw)
	}
}

fn (mut vd VDoc) render_doc(d doc.Doc, out Output) (string, string) {
	name := vd.get_file_name(d.head.name, out)
	output := match out.typ {
		.none { '' }
		.html { vd.gen_html(d) }
		.markdown { vd.gen_markdown(d, true) }
		.json { vd.gen_json(d) }
		else { vd.gen_plaintext(d) }
	}

	contents := d.contents.arr()
	vd.process_all_examples(contents)
	return name, output
}

// matches_file_extension recognizes explicit output filenames without treating
// arbitrary dotted directory names as files.
fn (out Output) matches_file_extension() bool {
	ext := os.file_ext(out.path)
	return match out.typ {
		.html { ext in ['.html', '.htm'] }
		.markdown { ext in ['.md', '.markdown'] }
		.json { ext == '.json' }
		.plaintext { ext in ['.txt', '.text'] }
		.ansi { ext in ['.txt', '.ansi'] }
		else { false }
	}
}

// get_file_name returns the final file name from a module name
fn (vd &VDoc) get_file_name(mod string, out Output) string {
	if out.file_name != '' {
		return out.file_name
	}
	mut name := mod
	if mod == 'README' {
		name = 'index'
	}
	if name == '' {
		name = 'index'
	}
	name = name + match out.typ {
		.html { '.html' }
		.markdown { '.md' }
		.json { '.json' }
		else { '.txt' }
	}

	return name
}

fn (mut vd VDoc) work_processor(work chan ParallelDoc) {
	for {
		pdoc := <-work or { break }
		vd.vprintln('> start processing ${pdoc.d.base_path} ...')
		file_name, content := vd.render_doc(pdoc.d, pdoc.out)
		if vd.cfg.output_type != .none {
			output_path := os.join_path(pdoc.out.path, file_name)
			println('Generating ${content.len:8} bytes of ${pdoc.out.typ} in `${output_path}` ...')
			os.write_file(output_path, content) or { panic(err) }
		}
	}
}

fn (mut vd VDoc) render_parallel(out Output) {
	mut work := chan ParallelDoc{cap: vd.docs.len}
	for i in 0 .. vd.docs.len {
		work <- ParallelDoc{vd.docs[i], out}
	}
	work.close()

	vjobs := runtime.nr_jobs()
	mut worker_threads := []thread{cap: vjobs}
	for _ in 0 .. vjobs {
		worker_threads << spawn vd.work_processor(work)
	}
	worker_threads.wait()
}

fn (mut vd VDoc) render(out Output) string {
	mut docs := []string{cap: vd.docs.len}
	mut names := []string{}
	for doc in vd.docs {
		name, output := vd.render_doc(doc, out)
		if vd.cfg.is_verbose {
			names << name
		}
		docs << output.trim_space()
	}
	vd.vprintln('Rendered: ' + names.str())
	if out.typ == .none {
		return ''
	}
	if vd.cfg.is_multi && out.typ == .json {
		return '[' + docs.join(',') + ']'
	}
	return docs.join('\n\n')
}

fn (vd &VDoc) get_readme(path string) Readme {
	mut fname := ''
	for name in ['readme.md', 'README.md'] {
		if os.exists(os.join_path(path, name)) {
			fname = name
			break
		}
	}
	if fname == '' {
		if path.all_after_last(os.path_separator) == 'src' {
			next_path := path.all_before_last(os.path_separator)
			if next_path != '' && path != next_path && os.is_dir(next_path) {
				return vd.get_readme(next_path)
			}
		}
		return Readme{}
	}
	readme_path := os.join_path(path, fname)
	vd.vprintln('Reading README file from ${readme_path}')
	mut readme_contents := os.read_file(readme_path) or { '' }
	mut readme_frontmatter := map[string]string{}
	if readme_contents.starts_with('---\n') {
		if frontmatter_lines_end_idx := readme_contents.index('\n---\n') {
			front_matter_lines :=
				readme_contents#[4..frontmatter_lines_end_idx].trim_space().split_into_lines()
			for line in front_matter_lines {
				key, value := line.split_once(': ') or { continue }
				readme_frontmatter[key] = value
			}
			readme_contents = readme_contents#[5 + frontmatter_lines_end_idx..]
		}
	}
	return Readme{
		frontmatter: readme_frontmatter
		content:     readme_contents
		path:        readme_path
	}
}

fn (vd &VDoc) emit_generate_err(err IError) {
	cfg := vd.cfg
	mut err_msg := err.msg()
	if err.code() == 1 {
		mod_list := get_modules(cfg.input_path)
		println('Available modules:\n==================')
		for mod in mod_list {
			println(module_display_name(mod, cfg.input_path))
		}
		err_msg += ' Use the `-m` flag when generating docs from a directory that has multiple modules.'
	}
	eprintln(err_msg)
}

// `get_modules` hands back directories, not names. What a reader needs is where
// each one sits under the input root, read as a module path: an absolute input
// would otherwise print the whole filesystem path with dots for separators. There
// is no `modules/` to strip out of it either -- that is an ordinary directory
// now, so a module under one really is `modules.<name>`.
fn module_display_name(mod string, input_path string) string {
	normalized := mod.replace('\\', '/').trim_right('/')
	root := input_path.replace('\\', '/').trim_right('/')
	if root != '' && normalized.starts_with(root + '/') {
		return normalized[root.len + 1..].replace('/', '.')
	}
	return os.file_name(normalized)
}

fn (mut vd VDoc) generate_docs_from_file() {
	sw := time.new_stopwatch()
	defer {
		if vd.cfg.show_time {
			println('Generation took: ${sw.elapsed().milliseconds()} ms.')
		}
	}

	cfg := vd.cfg
	mut out := Output{
		path: cfg.output_path
		typ:  cfg.output_type
	}
	if out.path == '' {
		if cfg.output_type == .unset {
			out.typ = .ansi
		} else {
			vd.vprintln('No output path has detected. Using input path instead.')
			out.path = cfg.input_path
		}
	} else if out.typ == .unset {
		vd.vprintln('Output path detected. Identifying output type..')
		ext := os.file_ext(out.path)
		out.typ = set_output_type_from_str(ext.all_after('.'))
	}
	if cfg.include_readme && out.typ !in [.html, .ansi, .plaintext, .none] {
		eprintln('vdoc: Including README.md for doc generation is supported on HTML output, or when running directly in the terminal.')
		exit(1)
	}
	dir_path := if cfg.is_vlib {
		os.join_path(vroot, 'vlib')
	} else if os.is_dir(cfg.input_path) {
		cfg.input_path
	} else {
		os.dir(cfg.input_path)
	}
	manifest_path := if cfg.is_vlib {
		os.join_path(vroot, 'v.mod')
	} else {
		os.join_path(dir_path, 'v.mod')
	}
	if os.exists(manifest_path) {
		vd.vprintln('Reading v.mod info from ${manifest_path}')
		if manifest := vmod.from_file(manifest_path) {
			vd.manifest = manifest
		}
	} else if cfg.is_vlib {
		assert false, 'vdoc: manifest does not exist for vlib'
	}
	if cfg.include_readme || cfg.is_vlib {
		mut readme_name := 'README'
		readme := vd.get_readme(dir_path)
		if page := readme.frontmatter['page'] {
			readme_name = page
		}
		comment := doc.DocComment{
			is_readme:   true
			frontmatter: readme.frontmatter
			text:        readme.content
		}
		if out.typ == .ansi {
			println(readme_plaintext(readme.content))
		} else if out.typ == .html && cfg.is_multi {
			vd.docs << doc.Doc{
				head:           doc.DocNode{
					is_readme:   true
					name:        readme_name
					file_path:   readme.path
					frontmatter: readme.frontmatter
					comments:    [comment]
				}
				time_generated: time.now()
			}
		}
	}
	dirs := if cfg.is_multi { get_modules(cfg.input_path) } else { [cfg.input_path] }
	rules_root := if os.is_dir(cfg.input_path) { cfg.input_path } else { os.dir(cfg.input_path) }
	mut rules_cache := map[string]IgnoreRules{}
	for dirpath in dirs {
		vd.vprintln('Generating ${out.typ} docs for "${dirpath}"')
		keep_subdir_file := subdir_files_filter(dirpath, rules_root, mut rules_cache)
		mut dcs := doc.generate_with_subdir_filter(dirpath, keep_subdir_file, cfg.pub_only,
			true, cfg.platform, cfg.symbol_name) or {
			// TODO: use a variable like `src_path := os.join_path(dirpath, 'src')` after `https://github.com/vlang/v/issues/21504`
			if os.exists(os.join_path(dirpath, 'src')) {
				doc.generate(os.join_path(dirpath, 'src'), cfg.pub_only, true, cfg.platform, cfg.symbol_name) or {
					vd.emit_generate_err(err)
					exit(1)
				}
			} else {
				vd.emit_generate_err(err)
				exit(1)
			}
		}
		if dcs.head.name == '' && dcs.contents.len == 0 {
			// The folder had no valid V files for the target platform (e.g. the
			// `ios`/`macos` modules when generating docs on Linux), so `generate`
			// skipped it. There is nothing to document, so do not add an empty
			// `Doc` that would later be rendered (and crash on its empty head).
			continue
		}
		if cfg.is_multi || (!cfg.is_multi && cfg.include_readme) {
			readme := vd.get_readme(dirpath)
			if readme.path != '' {
				comment := doc.DocComment{
					is_readme:   true
					frontmatter: readme.frontmatter
					text:        readme.content
				}
				dcs.head.comments = [comment]
				dcs.head.file_path = readme.path
			}
		}
		if cfg.pub_only {
			for name, dc in dcs.contents {
				dcs.contents[name].content = without_pub_keyword(dc.content)
				for j, variant in dc.variants {
					dcs.contents[name].variants[j].content = without_pub_keyword(variant.content)
				}
				for i, cc in dc.children {
					dcs.contents[name].children[i].content = if cc.kind == .const_group {
						without_pub_keywords(cc.content)
					} else {
						without_pub_keyword(cc.content)
					}
					for j, variant in cc.variants {
						dcs.contents[name].children[i].variants[j].content = without_pub_keyword(variant.content)
					}
				}
			}
		}
		vd.docs << dcs
	}
	if dirs.len == 0 && cfg.is_multi {
		eprintln('vdoc: -m requires at least 1 module folder')
		exit(1)
	}
	vd.vprintln('Rendering docs...')
	if vd.docs.len == 0 {
		// Every discovered module was skipped (e.g. a tree containing only files
		// that are filtered out for the target platform), so there is nothing to
		// render. Report it and fail, regardless of the output destination, instead
		// of silently creating/cleaning an empty output directory and exiting 0.
		if dirs.len == 0 {
			eprintln('vdoc: No documentation found')
		} else {
			eprintln('vdoc: No documentation found for ${dirs[0]}')
		}
		exit(1)
	}
	if out.path == '' || out.path == 'stdout' || out.path == '-' {
		if out.typ == .html {
			vd.render_static_html(out)
		}
		println(vd.render(out))
	} else {
		if cfg.output_path != '' && !cfg.is_multi && !os.is_dir(out.path) && out.matches_file_extension() {
			out.file_name = os.file_name(out.path)
			out.path = os.dir(out.path)
		}
		if !os.exists(out.path) {
			os.mkdir_all(out.path) or { panic(err) }
		} else if !os.is_dir(out.path) {
			if out.file_name != '' {
				eprintln('vdoc: output parent is not a directory: ${out.path}')
				exit(1)
			}
			out.path = os.real_path('.')
		}
		if cfg.is_multi {
			out.path = if cfg.input_path == out.path {
				os.join_path(out.path, '_docs')
			} else {
				out.path
			}
			if !os.exists(out.path) {
				os.mkdir(out.path) or { panic(err) }
			}
		}
		if out.typ == .html {
			vd.render_static_html(out)
		}
		vd.render_parallel(out)
		if out.typ == .html {
			println('Creating search index...')
			vd.collect_search_index(out)
			vd.render_search_index(out)
			vd.copy_fonts(out)
			// move favicons to target directory
			println('Copying favicons...')
			favicons_path := os.join_path(cfg.theme_dir, 'favicons')
			favicons := os.ls(favicons_path) or { panic(err) }
			for favicon in favicons {
				favicon_path := os.join_path(favicons_path, favicon)
				destination_path := os.join_path(out.path, favicon)
				if out.file_name != '' && (os.exists(destination_path) || os.is_link(destination_path)) {
					continue
				}
				os.cp(favicon_path, destination_path) or { panic(err) }
			}
			println('Copied ${favicons.len} icons to `${out.path}` .')
		}
	}
}

fn (vd &VDoc) vprintln(str string) {
	if vd.cfg.is_verbose {
		println('vdoc: ${str}')
	}
}

// readme_plaintext keeps terminal README output free of Markdown formatting.
fn readme_plaintext(source string) string {
	mut md := markdown.Markdown.new(markdown.Options{})
	node := md.parse(source)
	mut output := strings.new_builder(source.len)
	append_readme_plaintext(node, &md, false, mut output)
	return output.str().trim_space()
}

fn append_readme_plaintext(node &markdown.Node, md &markdown.Markdown, tight_list bool, mut output strings.Builder) {
	match node.kind {
		.text, .code_span, .autolink { output.write_string(node.literal) }
		.code_block, .fenced_code { output.write_string(node.literal) }
		.hard_break, .soft_break { output.write_u8(`\n`) }
		.raw_html, .html_block, .link_ref_def, .footnote_def {}
		else {
			if node.children.len == 0 && node.literal != '' {
				for child in markdown.parse_inline(node.literal, markdown.Options{}, md.ref_map) {
					append_readme_plaintext(child, md, if node.kind == .list {
						node.is_tight
					} else {
						tight_list
					}, mut output)
				}
			} else {
				for child in node.children {
					append_readme_plaintext(child, md, if node.kind == .list {
						node.is_tight
					} else {
						tight_list
					}, mut output)
				}
			}
		}
	}
	if (node.kind == .paragraph && !tight_list) || node.kind in [.heading, .blockquote, .list,
		.list_item, .code_block, .fenced_code, .table, .table_head, .table_body, .table_row,
		.table_cell, .definition_list, .definition_term, .definition_desc] {
		output.write_u8(`\n`)
	}
}

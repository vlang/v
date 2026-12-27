module main

import os
import crypto.sha256
import arrays
import net.urllib
import encoding.base64
import encoding.html
import strings
import x.markdown
import document as doc

const css_js_assets = ['doc.css', 'normalize.css', 'doc.js', 'dark-mode.js']
const default_theme = os.join_path(@VEXEROOT, 'cmd', 'tools', 'vdoc', 'theme')
const link_svg = '<svg xmlns="http://www.w3.org/2000/svg" height="24" viewBox="0 0 24 24" width="24"><path d="M0 0h24v24H0z" fill="none"/><path d="M3.9 12c0-1.71 1.39-3.1 3.1-3.1h4V7H7c-2.76 0-5 2.24-5 5s2.24 5 5 5h4v-1.9H7c-1.71 0-3.1-1.39-3.1-3.1zM8 13h8v-2H8v2zm9-6h-4v1.9h4c1.71 0 3.1 1.39 3.1 3.1s-1.39 3.1-3.1 3.1h-4V17h4c2.76 0 5-2.24 5-5s-2.24-5-5-5z"/></svg>'

fn tabs(n int) string {
	return '\t'.repeat(n)
}

struct SearchModuleResult {
	description string
	link        string
}

struct SearchResult {
	prefix      string
	badge       string
	description string
	link        string
}

fn (vd &VDoc) render_search_index(out Output) {
	mut js_search_index := strings.new_builder(200)
	mut js_search_data := strings.new_builder(200)
	js_search_index.write_string('var searchModuleIndex = [\n')
	js_search_data.write_string('var searchModuleData = [\n')
	for i, title in vd.search_module_index {
		data := vd.search_module_data[i]
		js_search_index.write_string('"${title}",\n')
		description :=
			data.description.replace('\n', '').replace('\r', '') // fix multiline js string bug
		js_search_data.write_string('["${description}","${data.link}"],\n')
	}
	js_search_index.writeln('];\n')
	js_search_index.write_string('var searchIndex = [\n')
	js_search_data.writeln('];\n')
	js_search_data.write_string('var searchData = [\n')
	for i, title in vd.search_index {
		data := vd.search_data[i]
		js_search_index.write_string('"${title}",\n')
		// array instead of object to reduce file size
		js_search_data.write_string('["${data.badge}","${data.description}","${data.link}","${data.prefix}"],\n')
	}
	js_search_index.writeln('];\n')
	js_search_data.writeln('];\n')
	final := js_search_index.str() + js_search_data.str()
	if out.file_name != '' {
		vd.copy_theme_assets(out, final)
		return
	}
	out_file_path := os.join_path(out.path, 'search_index.js')
	println('Generating search_index.js of ${final.len:8} bytes in `${out_file_path} ...')
	os.write_file(out_file_path, final) or { panic(err) }
}

fn (mut vd VDoc) render_static_html(out Output) {
	if out.file_name == '' && !vd.cfg.inline_assets && !vd.cfg.html_no_assets && !vd.cfg.html_only_contents {
		vd.copy_theme_assets(out, '')
	}
	vd.assets = {
		'doc_css':       vd.get_resource(css_js_assets[0])
		'normalize_css': vd.get_resource(css_js_assets[1])
		'doc_js':        vd.get_resource(css_js_assets[2])
		'dark_mode_js':  vd.get_resource(css_js_assets[3])
		'light_icon':    vd.get_resource('light.svg')
		'dark_icon':     vd.get_resource('dark.svg')
		'menu_icon':     vd.get_resource('menu.svg')
		'arrow_icon':    vd.get_resource('arrow.svg')
	}
}

// Only refresh files whose contents still match the last copy made by vdoc.
// Output can be the source directory, where these names may belong to the user.
fn (vd &VDoc) copy_theme_assets(out Output, search_index string) {
	manifest := os.join_path(out.path, '.vdoc-assets')
	header := 'vdoc theme assets v1\n'
	previous := if !os.is_link(manifest) && os.is_file(manifest) {
		os.read_file(manifest) or { '' }
	} else {
		''
	}
	can_record := !os.is_link(manifest) && (!os.exists(manifest) || previous.starts_with(header))
	mut current := header
	mut names := []string{}
	if !vd.cfg.inline_assets && !vd.cfg.html_no_assets && !vd.cfg.html_only_contents {
		names << css_js_assets
	}
	if search_index != '' {
		names << 'search_index.js'
	}
	// An inline export leaves the last generated external assets in place.
	for line in previous.split_into_lines() {
		key := line.all_before(' ')
		if key !in names && (key in css_js_assets || key == 'search_index.js') {
			current += line + '\n'
		}
	}
	for name in names {
		target := os.join_path(out.path, name)
		if os.is_link(target) || (os.exists(target) && !os.is_file(target)) {
			continue
		}
		path := os.join_path(vd.cfg.theme_dir, name)
		content := if name == 'search_index.js' {
			search_index
		} else {
			os.read_file(path) or { panic('vdoc: could not read ${path}') }
		}
		mut needs_copy := true
		if os.exists(target) {
			existing := os.read_file(target) or { continue }
			if !can_record || !previous.contains('\n${name} ${sha256.hexhash(existing)}\n') {
				continue
			}
			needs_copy = existing != content
		}
		if needs_copy {
			println('Copying ${content.len:8} bytes from `${path}` to `${target}` ...')
			os.write_file(target, content) or { panic(err) }
		}
		current += '${name} ${sha256.hexhash(content)}\n'
	}
	if can_record && current != previous {
		os.write_file(manifest, current) or { panic(err) }
	}
}

fn (vd &VDoc) get_resource(name string) string {
	if !vd.cfg.inline_assets && !name.ends_with('.svg') {
		return name
	}
	path := os.join_path(vd.cfg.theme_dir, name)
	res := os.read_file(path) or { panic('vdoc: could not read ${path}') }
	return if name.ends_with('.css') { vd.embed_fonts(res) } else { res }
}

// theme_fonts returns the names of the files in the optional `fonts` folder of the theme.
fn (vd &VDoc) theme_fonts() []string {
	return os.ls(os.join_path(vd.cfg.theme_dir, 'fonts')) or { []string{} }
}

// embed_fonts replaces the links to the font files of the theme in `css` with their contents, so
// that a page with inline assets needs no other file.
fn (vd &VDoc) embed_fonts(css string) string {
	mut res := css
	for font in vd.theme_fonts() {
		link := "url('fonts/${font}')"
		if !res.contains(link) {
			continue
		}
		data := os.read_bytes(os.join_path(vd.cfg.theme_dir, 'fonts', font)) or { panic(err) }
		res = res.replace(link, 'url(data:font/woff2;base64,${base64.encode(data)})')
	}
	return res
}

// copy_fonts copies the font files of the theme, and their license, to the `fonts` folder next to
// the generated pages.
fn (vd &VDoc) copy_fonts(out Output) {
	fonts := vd.theme_fonts()
	if vd.cfg.inline_assets || fonts.len == 0 {
		return
	}
	target := os.join_path(out.path, 'fonts')
	if out.file_name != '' && (os.is_link(target) || (os.exists(target) && !os.is_dir(target))) {
		return
	}
	os.mkdir_all(target) or { panic(err) }
	for font in fonts {
		if out.file_name != '' && (os.exists(os.join_path(target, font)) || os.is_link(os.join_path(target, font))) {
			continue
		}
		os.cp(os.join_path(vd.cfg.theme_dir, 'fonts', font), os.join_path(target, font)) or {
			panic(err)
		}
	}
	println('Copied ${fonts.len} font files to `${target}` .')
}

fn (mut vd VDoc) collect_search_index(out Output) {
	cfg := vd.cfg
	for doc in vd.docs {
		mod := doc.head.name
		vd.search_module_index << mod
		comments := if cfg.include_examples {
			doc.head.merge_comments()
		} else {
			doc.head.merge_comments_without_examples()
		}
		vd.search_module_data << SearchModuleResult{
			description: trim_doc_node_description(mod, comments)
			link:        urllib.path_escape(vd.get_file_name(mod, out)).replace(':', '%3A')
		}
		for _, dn in doc.contents {
			vd.create_search_results(mod, dn, out)
		}
	}
}

fn (mut vd VDoc) create_search_results(mod string, dn doc.DocNode, out Output) {
	cfg := vd.cfg
	if dn.kind == .const_group {
		return
	}
	// A type without a declaration, like `u8` with the methods of `builtin`, has no section to
	// link to, unlike its methods.
	if dn.content == '' {
		for child in dn.children {
			vd.create_search_results(mod, child, out)
		}
		return
	}
	comments := if cfg.include_examples {
		dn.merge_comments()
	} else {
		dn.merge_comments_without_examples()
	}
	dn_description := trim_doc_node_description(dn.name, comments)
	vd.search_index << dn.name
	vd.search_data << SearchResult{
		prefix:      if dn.parent_name != '' {
			'${kind_label(dn)} (${dn.parent_name})'
		} else {
			'${kind_label(dn)} '
		}
		description: dn_description
		badge:       mod
		link:        urllib.path_escape(vd.get_file_name(mod, out)).replace(':', '%3A') + '#' + get_node_id(dn)
	}
	for child in dn.children {
		vd.create_search_results(mod, child, out)
	}
}

// links_root returns the folder that the paths in the links to the source files are relative to.
fn (vd &VDoc) links_root() string {
	input_path := os.real_path(vd.cfg.input_path)
	input_dir := if os.is_dir(input_path) { input_path } else { os.dir(input_path) }
	return vd.repo_root_for_links(input_dir)
}

// RepoFileLinks keeps the path in the links of each source file, which is the same for all
// the symbols of the file.
struct RepoFileLinks {
	root string
mut:
	paths map[string]string
}

fn (mut l RepoFileLinks) path_of(file_path string) string {
	if path := l.paths[file_path] {
		return path
	}
	path := repo_file_path_for_links(l.root, file_path)
	l.paths[file_path] = path
	return path
}

// repo_file_path_for_links returns the path of `file_path` in the links to the source files,
// relative to `base_dir` when the file is inside of it.
fn repo_file_path_for_links(base_dir string, file_path string) string {
	if file_path == '' {
		return ''
	}
	real_file := os.real_path(file_path)
	prefix := base_dir.trim_right(os.path_separator) + os.path_separator
	if real_file.starts_with(prefix) {
		return real_file[prefix.len..].replace('\\', '/')
	}
	return file_path.replace('\\', '/')
}

fn (vd &VDoc) repo_root_for_links(input_dir string) string {
	mut ancestor := input_dir
	mut manifest_root := ''
	for {
		// A module's manifest takes precedence over an unrelated enclosing checkout.
		if os.is_file(os.join_path(ancestor, 'v.mod')) {
			manifest_root = ancestor
			break
		}
		// Worktrees have a .git file instead of a directory.
		if os.exists(os.join_path(ancestor, '.git')) {
			return ancestor
		}
		parent := os.dir(ancestor)
		if parent == ancestor {
			break
		}
		ancestor = parent
	}
	mut root := if manifest_root != '' {
		manifest_root
	} else if vd.cfg.is_multi {
		os.dir(os.real_path(vd.cfg.input_path))
	} else {
		input_dir
	}
	if manifest_root != '' {
		// Include every declared source directory without relying on enclosing Git metadata.
		for source_dir in doc.module_source_dirs(module_source_root(manifest_root)) {
			root = common_ancestor(root, os.real_path(source_dir) + os.path_separator)
		}
	}
	return root
}

// write_content writes the sections of `cn` and of its members. `parent_platforms` are the ones
// of the type of `cn` when it is a static function, like `File.open`.
fn (vd &VDoc) write_content(cn &doc.DocNode, parent_platforms []doc.Platform, mut links RepoFileLinks, mut hw strings.Builder) {
	cfg := vd.cfg
	file_path_name := links.path_of(cn.file_path)
	src_link := get_src_link(vd.manifest.repo_url, vd.manifest.repo_branch, file_path_name, cn.pos.line_nr + 1)
	md_link_base := get_src_dir_link(vd.manifest.repo_url, vd.manifest.repo_branch, file_path_name)
	if cn.content.len != 0 || cn.name == 'Constants' {
		hw.write_string(vd.doc_node_html(cn, src_link, md_link_base, false, cfg.include_examples,
			parent_platforms))
		hw.write_string('\n')
	}
	for child in cn.children {
		child_file_path_name := links.path_of(child.file_path)
		child_src_link := get_src_link(vd.manifest.repo_url, vd.manifest.repo_branch, child_file_path_name, child.pos.line_nr + 1)
		child_md_link_base := get_src_dir_link(vd.manifest.repo_url, vd.manifest.repo_branch, child_file_path_name)
		hw.write_string(vd.doc_node_html(child, child_src_link, child_md_link_base, false,
			cfg.include_examples, doc.all_platforms(cn)))
		hw.write_string('\n')
	}
}

fn (vd &VDoc) gen_html(d doc.Doc) string {
	cfg := vd.cfg
	mut symbols_toc := strings.new_builder(200)
	mut contents := strings.new_builder(200)
	dcs_contents := d.contents.arr()
	mut links := RepoFileLinks{
		root: vd.links_root()
	}
	// generate toc first
	head_md_link_base := if is_module_readme(d.head) {
		readme_file_path := links.path_of(d.head.file_path)
		get_src_dir_link(vd.manifest.repo_url, vd.manifest.repo_branch, readme_file_path)
	} else {
		''
	}
	// The platform selector stays at the top of the page, so it is before the module.
	platform_selector := platform_selector_html(d)
	if platform_selector != '' {
		contents.writeln('<div class="platform-bar">${platform_selector}<script>${platform_early_js}</script></div>')
	}
	contents.writeln(without_symbol_ids(vd.doc_node_html(d.head, '', head_md_link_base, true,
		cfg.include_examples, []), dcs_contents))
	// The navigation lists the symbols of the module only on a page of one module, without `-m`.
	with_symbols_toc := !cfg.is_multi && vd.docs.len <= 1
	if with_symbols_toc && is_module_readme(d.head) {
		write_toc(d.head, mut symbols_toc)
	}
	for cn in dcs_contents {
		// A static function is only shown with the platform selector where its type is.
		type_platforms := if cn.kind == .method && cn.name.contains('.') {
			doc.all_platforms(d.contents[cn.name.all_before_last('.')] or { doc.DocNode{} })
		} else {
			[]doc.Platform{}
		}
		vd.write_content(&cn, type_platforms, mut links, mut contents)
		if with_symbols_toc {
			write_toc(cn, mut symbols_toc) // write head
		}
	}
	if cfg.html_only_contents {
		// no need for theming, styling etc, useful for testing and for external documentation generators
		return contents.str()
	}

	// write css
	header_name := if cfg.is_multi && vd.docs.len > 1 {
		os.file_name(os.real_path(cfg.input_path))
	} else {
		d.head.name
	}
	modules_toc_str := if cfg.is_multi || vd.docs.len > 1 {
		vd.gen_modules_toc(d.head.name)
	} else {
		''
	}
	symbols_toc_str := symbols_toc.str()
	mut result := os.read_file(os.join_path(cfg.theme_dir, 'index.html')) or { panic(err) }
	if cfg.html_no_vhash {
		result = result.replace('{{ version }}', 'latest')
	} else {
		mut version := if vd.manifest.version.len != 0 { vd.manifest.version } else { '' }
		version = [version, @VCURRENTHASH].join(' ')
		result = result.replace('{{ version }}', version)
	}
	result = result.replace('{{ title }}', d.head.name)
	result = result.replace('{{ head_name }}', header_name)
	mut description := d.head.merge_comments_without_examples().replace('\r\n', '\n')
		.all_before('\n').trim_space()
	if description.len > 160 {
		description = description.limit(160)
	}
	result = result.replace('{{ description }}', html.escape(description))
	result = result.replace('{{ pager_links }}', vd.gen_pager_html(d.head.name))
	result = result.replace('{{ light_icon }}', vd.assets['light_icon'])
	result = result.replace('{{ dark_icon }}', vd.assets['dark_icon'])
	result = result.replace('{{ menu_icon }}', vd.assets['menu_icon'])
	if cfg.html_no_assets {
		result = result.replace('{{ head_assets }}', '')
	} else {
		result = result.replace('{{ head_assets }}', if cfg.inline_assets {
			'<style>${vd.assets['doc_css']}</style>
${tabs(2)}<style>${vd.assets['normalize_css']}</style>
${tabs(2)}<script>${vd.assets['dark_mode_js']}</script>'
		} else {
			'<link rel="stylesheet" href="${vd.assets['doc_css']}" />
${tabs(2)}<link rel="stylesheet" href="${vd.assets['normalize_css']}" />
${tabs(2)}<script src="${vd.assets['dark_mode_js']}"></script>'
		})
	}
	if cfg.html_no_toc_urls {
		result = result.replace('{{ toc_links }}', '')
	} else {
		result = result.replace('{{ toc_links }}', if cfg.is_multi || vd.docs.len > 1 {
			modules_toc_str
		} else {
			symbols_toc_str
		})
	}
	if cfg.html_no_right {
		result = result.replace('{{ right_content }}', '')
	} else {
		result = result.replace('{{ right_content }}', if cfg.is_multi && d.head.name != 'README' {
			'<div class="doc-toc">${grouped_toc_html(d.head, dcs_contents)}</div>'
		} else {
			''
		})
	}
	if cfg.html_no_footer {
		result = result.replace('{{ footer_content }}', '')
	} else {
		result = result.replace('{{ footer_content }}', gen_footer_text(d, !cfg.no_timestamp))
	}
	if cfg.html_no_assets {
		result = result.replace('{{ footer_assets }}', '')
	} else {
		result = result.replace('{{ footer_assets }}', if cfg.inline_assets {
			'<script>${vd.assets['doc_js']}</script>'
		} else {
			'<script src="${vd.assets['doc_js']}"></script>'
		})
	}
	// The contents are the biggest part of the page, so the other replacements do not search them.
	return result.replace('{{ contents }}', contents.str())
}

fn (vd &VDoc) gen_modules_toc(active_doc string) string {
	mut modules_toc := strings.new_builder(200)
	mut used_submod_prefixes := map[string]bool{}
	doc_names := vd.docs.map(it.head.name)
	for dc in vd.docs {
		mut submod_prefix := dc.head.name.all_before('.')
		if index := dc.head.frontmatter['index'] {
			if dc.head.name == 'index' {
				submod_prefix = index
			}
		}
		if used_submod_prefixes[submod_prefix] {
			continue
		}
		used_submod_prefixes[submod_prefix] = true
		mut href_name := ''
		if dc.head.name in ['README', 'index'] {
			href_name = './index.html'
		} else if submod_prefix in doc_names {
			href_name = './${submod_prefix}.html'
		}
		submodules := vd.docs.filter(it.head.name.starts_with(submod_prefix + '.'))
		dropdown := if submodules.len > 0 { vd.assets['arrow_icon'] } else { '' }
		active_class := if dc.head.name == active_doc { ' active' } else { '' }
		menu_item := if href_name != '' {
			'<a href="${href_name}">${submod_prefix}</a>'
		} else {
			'<a>${submod_prefix}</a>'
		}
		modules_toc.write_string('<li class="open${active_class}">\n<div class="menu-row">${dropdown}${menu_item}</div>\n')
		for j, cdoc in submodules {
			if j == 0 {
				modules_toc.write_string('<ul>\n')
			}
			submod_name := cdoc.head.name.all_after(submod_prefix + '.')
			sub_selected_classes := if cdoc.head.name == active_doc {
				' class="active"'
			} else {
				''
			}
			modules_toc.write_string('<li${sub_selected_classes}><a href="./${cdoc.head.name}.html">${submod_name}</a></li>\n')
			if j == submodules.len - 1 {
				modules_toc.write_string('</ul>\n')
			}
		}
		modules_toc.write_string('</li>\n')
	}
	return modules_toc.str()
}

// html_file_name returns the name of the HTML page of a module.
fn (vd &VDoc) html_file_name(mod string) string {
	return vd.get_file_name(mod, Output{ path: vd.cfg.output_path, typ: .html })
}

// sorted_doc_names returns the names of the documented modules in a stable order. Modules with the
// same name, like several `main` programs, have one page, so their name is there once.
fn (vd &VDoc) sorted_doc_names() []string {
	mut names := arrays.distinct(vd.docs.map(it.head.name))
	if doc.should_sort {
		names.sort()
	}
	return names
}

// gen_pager_html builds the previous/next links between documented modules.
fn (vd &VDoc) gen_pager_html(active_doc string) string {
	names := vd.sorted_doc_names()
	mut idx := -1
	for i, name in names {
		if name == active_doc {
			idx = i
			break
		}
	}
	if idx == -1 {
		return ''
	}
	mut sb := strings.new_builder(120)
	if idx > 0 {
		prev := names[idx - 1]
		sb.writeln('<a class="prev" href="./${vd.html_file_name(prev)}">&larr; ${html.escape(prev)}</a>')
	}
	if idx < names.len - 1 {
		next := names[idx + 1]
		sb.writeln('<a class="next" href="./${vd.html_file_name(next)}">${html.escape(next)} &rarr;</a>')
	}
	return sb.str().trim_space()
}

fn get_repo_file_link(repo_url string, repo_branch string, file_name string) string {
	mut url := urllib.parse(repo_url) or { return '' }
	if url.path.len <= 1 || file_name == '' {
		return ''
	}
	url.path = url.path.trim_right('/') + match url.host {
		'github.com' { '/blob/${repo_branch}/${file_name}' }
		'gitlab.com' { '/-/blob/${repo_branch}/${file_name}' }
		'git.sr.ht' { '/tree/${repo_branch}/item/${file_name}' }
		else { '' }
	}

	if url.path == '/' {
		return ''
	}
	return url.str()
}

fn get_src_dir_link(repo_url string, repo_branch string, file_name string) string {
	file_url := get_repo_file_link(repo_url, repo_branch, file_name)
	if file_url == '' {
		return ''
	}
	mut parsed_file_url := urllib.parse(file_url) or { return '' }
	mut dir_path := parsed_file_url.path.all_before_last('/')
	if dir_path == '' {
		dir_path = '/'
	}
	parsed_file_url.path = if dir_path == '/' { '/' } else { dir_path + '/' }
	parsed_file_url.raw_query = ''
	parsed_file_url.fragment = ''
	return parsed_file_url.str()
}

fn get_src_link(repo_url string, repo_branch string, file_name string, line_nr int) string {
	file_url := get_repo_file_link(repo_url, repo_branch, file_name)
	if file_url == '' {
		return ''
	}
	mut parsed_file_url := urllib.parse(file_url) or { return '' }
	parsed_file_url.fragment = 'L${line_nr}'
	return parsed_file_url.str()
}

fn normalize_url_path(path string) string {
	if path == '' {
		return ''
	}
	is_absolute := path.starts_with('/')
	mut parts := []string{}
	for part in path.split('/') {
		match part {
			'', '.' {}
			'..' {
				if parts.len > 0 {
					parts.delete_last()
				}
			}
			else {
				parts << part
			}
		}
	}
	mut normalized := parts.join('/')
	if is_absolute {
		normalized = '/' + normalized
	}
	return if normalized == '' && is_absolute { '/' } else { normalized }
}

fn is_relative_markdown_link(link string) bool {
	value := link.trim_space()
	if value == '' || value.starts_with('#') || value.starts_with('//') {
		return false
	}
	if value.starts_with('/') {
		return false
	}
	if url := urllib.parse(value) {
		return url.scheme == '' && url.host == ''
	}
	return true
}

fn resolve_relative_markdown_link(base_url string, link string) string {
	if base_url == '' || !is_relative_markdown_link(link) {
		return link
	}
	mut parsed_base := urllib.parse(base_url) or { return link }
	mut relative_path := link
	mut fragment := ''
	if hash_idx := relative_path.index('#') {
		fragment = relative_path[hash_idx + 1..]
		relative_path = relative_path[..hash_idx]
	}
	mut query := ''
	if query_idx := relative_path.index('?') {
		query = relative_path[query_idx + 1..]
		relative_path = relative_path[..query_idx]
	}
	base_path := if parsed_base.path.ends_with('/') {
		parsed_base.path
	} else {
		parsed_base.path.all_before_last('/') + '/'
	}
	parsed_base.path = normalize_url_path(base_path + relative_path)
	parsed_base.raw_query = query
	parsed_base.fragment = fragment
	return parsed_base.str()
}

fn html_highlight(code string) string {
	mut buf := strings.new_builder(code.len + 64)
	mut offset := 0
	for highlighted in highlight_tokens(code) {
		if highlighted.start > offset {
			buf.write_string(escape_code(code[offset..highlighted.start]))
		}
		raw := code[highlighted.start..highlighted.end]
		if highlighted.typ == .name {
			buf.write_string(escape_code(raw))
		} else {
			buf.write_string('<span class="token ${highlighted.typ}">${escape_code(raw)}</span>')
		}
		offset = highlighted.end
	}
	if offset < code.len {
		buf.write_string(escape_code(code[offset..]))
	}
	return buf.str().trim_string_right('\n')
}

fn escape_code(text string) string {
	return text.replace('&', '&amp;').replace('<', '&lt;').replace('>', '&gt;')
}

// new_doc_markdown_renderer preserves the documentation renderer options and V highlighting.
fn new_doc_markdown_renderer(md_link_base string) markdown.HTMLRenderer {
	return markdown.HTMLRenderer{
		opts:             markdown.Options{
			parser_opts:   markdown.ParserOptions{ auto_heading_id: true }
			renderer_opts: markdown.RendererOptions{ unsafe_: true }
			tables:        true
			strikethrough: true
			linkify:       true
			task_list:     true
		}
		code_highlighter: fn (lang string, code string) string {
			if lang.to_lower() != 'v' {
				return html.escape(code)
			}
			return html_highlight(code)
		}
		link_base:        md_link_base
		link_resolver:    fn (base string, url string) string {
			return resolve_relative_markdown_link(base, url)
		}
	}
}

// render_doc_markdown retains the existing list boundary whitespace in generated docs.
fn render_doc_markdown(source string, mut renderer markdown.HTMLRenderer) string {
	return markdown.render(source, mut renderer).trim_space()
		.replace('</li>\n</ul>', '</li></ul>')
		.replace('</li>\n</ol>', '</li></ol>')
}

// doc_node_html returns the section of `dn`. A member of a type, like a method, is only shown with
// the platform selector where its type is available, given by `parent_platforms`, even when it
// is declared in a file of all of them.
fn (vd &VDoc) doc_node_html(dn doc.DocNode, link string, md_link_base string, head bool, include_examples bool, parent_platforms []doc.Platform) string {
	mut dnw := strings.new_builder(200)
	head_tag := if head { 'h1' } else { 'h2' }
	mut renderer := new_doc_markdown_renderer(md_link_base)
	only_comments_text := dn.merge_comments_without_examples()
	md_content := render_doc_markdown(prepare_markdown_for_html(only_comments_text), mut renderer)
	node_class := if dn.kind == .const_group { ' const' } else { '' }
	sym_name := get_sym_name(dn)
	mut deprecated_tags := dn.tags.filter(is_deprecated_attribute(it))
	if doc.should_sort {
		deprecated_tags.sort()
	}
	mut tags := dn.tags.filter(!is_deprecated_attribute(it))
	if doc.should_sort {
		tags.sort()
	}
	mut node_id := get_node_id(dn)
	mut hash_link := if !head { ' <a href="#${node_id}">#</a>' } else { '' }
	if head && is_module_readme(dn) {
		node_id = 'readme_${node_id}'
		hash_link = ' <a href="#${node_id}">#</a>'
	}
	section_platforms := if head {
		''
	} else {
		platforms_attr(within_platforms(doc.all_platforms(dn), parent_platforms))
	}
	dnw.writeln('${tabs(2)}<section id="${node_id}" class="doc-node${node_class}"${section_platforms}>')
	if dn.name != '' {
		if dn.kind == .const_group {
			dnw.write_string('${tabs(3)}<div class="title"><${head_tag}>${sym_name}${hash_link}</${head_tag}>')
		} else {
			dnw.write_string('${tabs(3)}<div class="title"><${head_tag}>${kind_label(dn)} ${sym_name}${hash_link}</${head_tag}>')
		}
		if link != '' {
			dnw.write_string('<a class="link" rel="noreferrer" target="_blank" href="${link}">${link_svg}</a>')
		}
		dnw.write_string('</div>\n')
	}
	// The declarations of a symbol with variants can have different attributes, so each of them
	// shows its own in its signature, instead of above all of them.
	attributes_in_signatures := dn.variants.len > 0
	if deprecated_tags.len > 0 && !attributes_in_signatures {
		attributes :=
			deprecated_tags.map('<div class="attribute attribute-deprecated">${html.escape(it)}</div>\n').join('')
		dnw.writeln('<div class="attributes">${attributes}</div>\n')
	}
	if tags.len > 0 && !attributes_in_signatures {
		attributes := tags.map('<div class="attribute">${html.escape(it)}</div>').join('')
		dnw.writeln('<div class="attributes">${attributes}</div>')
	}
	// When the declarations of a symbol have their own comments or examples, each of them is
	// shown with its declaration, so that the platform selector shows only the ones of the
	// selected platform.
	comments_apart := !head && dn.content.len > 0
		&& (has_variant_comments(dn) || dn.variants.any(it.comments.len > 0 && it.examples() != dn.examples()))
	if !head && dn.content.len > 0 {
		// Each declaration of a symbol with variants is in its own element, which the platform
		// selector of the page shows only for its platforms.
		if dn.variants.len > 0 {
			dnw.write_string('<div class="declaration"${platforms_attr(dn.platforms)}>\n')
		}
		dnw.write_string(declaration_html(dn, attributes_in_signatures))
		if comments_apart {
			dnw.writeln(md_content)
			dnw.write_string(examples_html(dn.examples(), include_examples))
		}
		if dn.variants.len > 0 {
			dnw.write_string('</div>\n')
		}
		for variant in dn.variants {
			dnw.write_string('<div class="declaration"${platforms_attr(variant.platforms)}>\n')
			dnw.write_string(declaration_html(variant, true))
			// Otherwise, the comment of the symbol is shown once, after all the declarations.
			if comments_apart && variant.comments.len > 0 {
				mut variant_renderer := new_doc_markdown_renderer(md_link_base)
				variant_comments := prepare_markdown_for_html(variant.merge_comments_without_examples())
				dnw.writeln(render_doc_markdown(variant_comments, mut variant_renderer))
				dnw.write_string(examples_html(variant.examples(), include_examples))
			}
			dnw.write_string('</div>\n')
		}
	}
	// do not mess with md_content further, its formatting is important, just output it 1:1 !
	if !comments_apart {
		dnw.writeln('${md_content}\n')
		dnw.write_string(examples_html(dn.examples(), include_examples))
	}
	dnw.writeln('</section>')
	dnw_str := dnw.str()
	return dnw_str
}

// without_symbol_ids returns the html of the module description `head_html`, whose headings,
// like `# scrypt`, have other ids than the symbols of the module in `contents`, like `fn scrypt`,
// so that the links to the symbols, like the ones of the table of contents, lead to them.
fn without_symbol_ids(head_html string, contents []doc.DocNode) string {
	mut result := head_html
	for cn in contents {
		for node in [cn, ...cn.children] {
			id := get_node_id(node)
			if id == '' {
				continue
			}
			for level in 1 .. 7 {
				result = result.replace('<h${level} id="${id}">', '<h${level} id="${id}-heading">')
			}
		}
	}
	return result
}

// kind_label returns the kind of the symbol `dn` as it is declared, like `struct` or `fn`, and
// `union` for a union, which is documented as a struct.
fn kind_label(dn doc.DocNode) string {
	if dn.kind == .struct {
		for line in dn.content.split_into_lines() {
			if line.starts_with('@[') {
				continue
			}
			if line.starts_with('union ') || line.starts_with('pub union ') {
				return 'union'
			}
			break
		}
	}
	return dn.kind.str()
}

// examples_html returns the html of the examples of a doc comment, if they are included.
fn examples_html(examples []string, include_examples bool) string {
	if !include_examples || examples.len == 0 {
		return ''
	}
	mut sb := strings.new_builder(200)
	example_title := if examples.len > 1 { 'Examples' } else { 'Example' }
	sb.writeln('<section class="doc-node examples"><h4>${example_title}</h4>')
	for example in examples {
		hl_example := html_highlight(example)
		sb.writeln('<pre>\n<code class="language-v">${hl_example}</code></pre>')
	}
	sb.writeln('</section>')
	return sb.str()
}

// within_platforms returns the platforms of `platforms` that are also in `limit`, where no
// platforms mean all of them. A symbol that would be left on none keeps its own platforms.
fn within_platforms(platforms []doc.Platform, limit []doc.Platform) []doc.Platform {
	if limit.len == 0 {
		return platforms
	}
	if platforms.len == 0 {
		return limit
	}
	common := platforms.filter(it in limit)
	return if common.len == 0 { platforms } else { common }
}

// platforms_attr returns the `data-platforms` attribute of an element that is only about
// `platforms`, or nothing when it is about all of them.
fn platforms_attr(platforms []doc.Platform) string {
	if platforms.len == 0 {
		return ''
	}
	return ' data-platforms="${platforms.map(it.str()).join(' ')}"'
}

// platform_selector_html returns a selector that shows only the symbols of one platform, for the
// documentation of `d` with `-os cross`, or nothing when no symbol of `d` is limited to some
// platforms.
fn platform_selector_html(d doc.Doc) string {
	if !d.contents.values().any(has_platforms(it)) {
		return ''
	}
	mut options := ['<option value="">All platforms</option>']
	for platform in doc.cross_platforms {
		options << '<option value="${platform}">${platform.display_name()}</option>'
	}
	return '<select class="platform-select" aria-label="Show the symbols of one platform">${options.join('')}</select>'
}

// has_platforms reports whether `dn`, one of its variants or one of its children is limited to
// some platforms.
fn has_platforms(dn doc.DocNode) bool {
	return dn.platforms.len > 0 || dn.variants.any(it.platforms.len > 0)
		|| dn.children.any(has_platforms(it))
}

// declaration_html returns the signature of `dn`, after the platforms that it is available on,
// since they apply to all the declarations of a group of constants.
fn declaration_html(dn doc.DocNode, with_attributes bool) string {
	mut result := ''
	platforms := doc.platforms_note(dn.platforms, fn (name string) string {
		return '<strong>${name}</strong>'
	})
	if platforms != '' {
		result += '<p class="platforms">${platforms}</p>\n'
	}
	// The attributes are usually shown above the signature, so they are left out of it.
	code := if with_attributes { dn.content } else { without_attribute_lines(dn.content) }
	highlighted_code := html_highlight(code)
	return result + '<pre class="signature">\n<code>${highlighted_code}</code></pre>\n'
}

fn prepare_markdown_for_html(text string) string {
	if !text.contains('\n') {
		return text
	}
	lines := text.split_into_lines()
	mut prepared := []string{cap: lines.len}
	mut is_codeblock := false
	mut admonition := ''
	mut prev_line := ''
	for i, line in lines {
		trimmed := line.trim_space()
		if trimmed.starts_with('```') {
			prepared << line
			is_codeblock = !is_codeblock
			prev_line = line
			continue
		}
		if is_codeblock {
			prepared << line
			prev_line = line
			continue
		}
		if trimmed.starts_with(':::') {
			if admonition == '' {
				spec := trimmed[3..].trim_space()
				kind := admonition_kind(spec)
				if kind != '' {
					admonition = kind
					prepared << '<div class="admonition ${kind}">'
					prepared << '<p class="admonition-title">${admonition_title(kind, spec)}</p>'
					prepared << ''
					prev_line = ''
					continue
				}
			} else if trimmed == ':::' {
				prepared << ''
				prepared << '</div>'
				admonition = ''
				prev_line = ''
				continue
			}
		}
		if admonition != '' {
			prepared << line
			prev_line = line
			continue
		}
		if line_continues_previous_block(prev_line, line) && prepared.len > 0 {
			prepared[prepared.len - 1] += ' ' + trimmed
			prev_line = line
			continue
		}
		next_line := if i + 1 < lines.len { lines[i + 1] } else { '' }
		if blockquote_line_needs_hard_break(line, next_line) {
			prepared << line + '  '
		} else {
			prepared << line
		}
		prev_line = line
	}
	return prepared.join('\n')
}

// admonition_kind returns the supported admonition name in a `::: kind` marker.
fn admonition_kind(spec string) string {
	mut kind := spec
	if idx := spec.index(' ') {
		kind = spec[..idx]
	}
	kind = kind.to_lower()
	return if kind in ['note', 'tip', 'info', 'warning', 'danger'] { kind } else { '' }
}

// admonition_title returns the escaped title of an admonition, using its kind by default.
fn admonition_title(kind string, spec string) string {
	mut title := ''
	if idx := spec.index(' ') {
		title = spec[idx + 1..].trim_space()
	}
	if title == '' {
		title = kind.to_upper()
	}
	return html.escape(title)
}

fn line_continues_previous_block(prev_line string, line string) bool {
	prev_trimmed := prev_line.trim_space()
	trimmed := line.trim_space()
	if prev_trimmed == '' || trimmed == '' {
		return false
	}
	if prev_trimmed.starts_with('>') || trimmed.starts_with('>') {
		return false
	}
	if prev_trimmed.starts_with('```') || trimmed.starts_with('```') {
		return false
	}
	if markdown_line_starts_new_block(line) {
		return false
	}
	if prev_trimmed.starts_with('#') || prev_trimmed.starts_with('|')
		|| markdown_line_is_horizontal_rule(prev_trimmed) {
		return false
	}
	return true
}

fn markdown_line_starts_new_block(line string) bool {
	trimmed := line.trim_space()
	if trimmed == '' {
		return false
	}
	if trimmed.starts_with('#') || trimmed.starts_with('>') || trimmed.starts_with('|')
		|| trimmed.starts_with('```') || markdown_line_is_horizontal_rule(trimmed) {
		return true
	}
	if markdown_indent_width(line) >= 4 {
		return true
	}
	return markdown_line_is_list_item(trimmed)
}

fn markdown_line_is_list_item(line string) bool {
	if line.len > 1 && line[1] == ` ` && line[0] in [`-`, `*`, `+`] {
		return true
	}
	return line.len > 2 && line[2] == ` ` && line[1] == `.` && line[0].is_digit()
}

fn markdown_line_is_horizontal_rule(line string) bool {
	line_no_spaces := line.replace(' ', '')
	if line_no_spaces.len < 3 {
		return false
	}
	for ch in ['-', '=', '*', '_', '~'] {
		if line_no_spaces.starts_with(ch.repeat(3))
			&& line_no_spaces.count(ch) == line_no_spaces.len {
			return true
		}
	}
	return false
}

fn markdown_indent_width(line string) int {
	mut width := 0
	for ch in line {
		if ch == ` ` {
			width++
			continue
		}
		if ch == `\t` {
			width += 4
			continue
		}
		break
	}
	return width
}

fn blockquote_line_needs_hard_break(line string, next_line string) bool {
	if line.ends_with('  ') {
		return false
	}
	payload := blockquote_payload(line) or { return false }
	if payload == '' {
		return false
	}
	next_payload := blockquote_payload(next_line) or { return false }
	if next_payload == '' {
		return false
	}
	return !blockquote_payload_starts_new_block(next_payload)
}

fn blockquote_payload(line string) ?string {
	trimmed := line.trim_space()
	if !trimmed.starts_with('>') {
		return none
	}
	return trimmed[1..].trim_space()
}

fn blockquote_payload_starts_new_block(payload string) bool {
	if payload == '' || payload.starts_with('```') || payload.starts_with('>')
		|| payload.starts_with('|') {
		return true
	}
	if payload.len > 1 && payload[1] == ` ` && payload[0] in [`-`, `*`, `+`] {
		return true
	}
	if payload.len > 2 && payload[2] == ` ` && payload[1] == `.` && payload[0].is_digit() {
		return true
	}
	if !payload.starts_with('#') {
		return false
	}
	line_before_spaces := payload.before(' ')
	return line_before_spaces.count('#') == line_before_spaces.len
}

// grouped_toc_html returns the table of contents of a module, like the one of pkg.go.dev: its
// overview, its constants, its functions, and its types, each with its methods. The functions
// and the types can be collapsed.
fn grouped_toc_html(head doc.DocNode, contents []doc.DocNode) string {
	mut types := map[string]doc.DocNode{}
	for cn in contents {
		if cn.kind in [.struct, .enum, .interface, .typedef] {
			types[cn.name] = cn
		}
	}
	mut static_fns := map[string][]doc.DocNode{}
	mut functions := []doc.DocNode{}
	mut variables := []doc.DocNode{}
	mut has_constants := false
	for cn in contents {
		match cn.kind {
			.const_group {
				has_constants = cn.children.len > 0 || cn.content != ''
			}
			.variable {
				variables << cn
			}
			.function, .method {
				// A static function, like `Mode.from`, is listed with its type.
				type_name := cn.name.all_before_last('.')
				if cn.name.contains('.') && type_name in types {
					static_fns[type_name] << cn
				} else {
					functions << cn
				}
			}
			else {}
		}
	}
	mut toc := strings.new_builder(1024)
	toc.write_string('<ul>')
	if is_module_readme(head) && head.comments.len > 0 && head.comments[0].text.len > 0 {
		toc.write_string('<li><a href="#readme_${slug(head.name)}">Overview</a></li>')
	}
	if has_constants {
		toc.write_string('<li><a href="#Constants">Constants</a></li>')
	}
	if variables.len > 0 {
		toc.write_string(toc_group_html('Variables', variables.map(toc_link_html(it.name,
			it.name, it))))
	}
	if functions.len > 0 {
		toc.write_string(toc_group_html('Functions', functions.map(toc_link_html(it.name,
			toc_call_label(it.content, it.name), it))))
	}
	mut type_entries := []string{}
	mut type_names := types.keys()
	type_names.sort()
	for type_name in type_names {
		t := types[type_name]
		mut members := (static_fns[t.name] or { []doc.DocNode{} }).map(toc_link_html(it.name,
			toc_call_label(it.content, it.name), it))
		members << t.children.map(toc_link_html('${t.name}.${it.name}', toc_call_label(it.content,
			it.name), it))
		// A type without a declaration, like a private type with public methods, has no section.
		label := '${kind_label(t)} ${t.name}'
		link := if t.content == '' {
			html.escape(label)
		} else if deprecation := deprecation_of(t) {
			'<a class="deprecated" href="#${slug(t.name)}" title="${html.escape(toc_title(label, deprecation))}"><span class="toc-label">${html.escape(label)}</span>${toc_deprecated_badge}</a>'
		} else {
			'<a href="#${slug(t.name)}">${html.escape(label)}</a>'
		}
		type_entries << if members.len == 0 {
			'<li>${link}</li>'
		} else {
			'<li><details><summary>${link}</summary><ul>${members.join('')}</ul></details></li>'
		}
	}
	if type_entries.len > 0 {
		toc.write_string(toc_group_html('Types', type_entries))
	}
	toc.write_string('</ul>')
	return toc.str()
}

// toc_group_html returns a group of the table of contents, like the functions of a module, which
// is collapsed, and shows how many entries it has.
fn toc_group_html(title string, entries []string) string {
	return '<li><details class="toc-group"><summary>${title} <span class="toc-count">(${entries.len})</span></summary><ul>${entries.join('')}</ul></details></li>'
}

const toc_deprecated_badge = '<span class="toc-badge">deprecated</span>'

// deprecation_of returns the message of the `@[deprecated]` attribute of `dn`, or of one of its
// declarations, which is empty when it has none, or `none` when `dn` is not deprecated.
fn deprecation_of(dn doc.DocNode) ?string {
	for tag in dn.tags {
		// One attribute group can have several attributes, like `@[inline; deprecated]`.
		for attribute in split_attributes(tag.trim_string_left('@[').trim_string_right(']')) {
			// `@[deprecated_after: 'date']` only comes with `@[deprecated]`.
			if attribute.all_before(':').trim_space() == 'deprecated' {
				return if attribute.contains(':') {
					attribute.all_after(':').trim_space().trim('\'"')
				} else {
					''
				}
			}
		}
	}
	for variant in dn.variants {
		if message := deprecation_of(variant) {
			return message
		}
	}
	return none
}

// split_attributes splits the attributes of an attribute group, like `inline; deprecated: 'use x'`,
// at the semicolons that are not in a string, like the one of `deprecated: 'use x; or y'`.
fn split_attributes(group string) []string {
	mut result := []string{}
	mut quote := u8(0)
	mut start := 0
	for i, c in group {
		if quote != 0 {
			if c == quote {
				quote = 0
			}
		} else if c in [`'`, `"`] {
			quote = c
		} else if c == `;` {
			result << group[start..i]
			start = i + 1
		}
	}
	result << group[start..]
	return result
}

// toc_title returns the tooltip of an entry of the table of contents, with the message of its
// deprecation, if any.
fn toc_title(label string, deprecation string) string {
	return if deprecation == '' { label } else { '${label}, deprecated: ${deprecation}' }
}

// toc_link_html returns an entry of the table of contents, which links to the symbol `dn` named
// `name`. In a label like `(mut f File) read[T](buf)`, the name stands out from the rest, which
// is dimmed. A deprecated symbol is marked as such. A function that is declared differently on
// some platforms has the label of each declaration, for the platform selector.
fn toc_link_html(name string, label string, dn doc.DocNode) string {
	deprecation := deprecation_of(dn)
	mut parts := toc_label_parts(label)
	// The tooltip is the one of the label that is shown.
	mut title := ' title="${html.escape(toc_title(label, deprecation or { '' }))}"'
	if dn.variants.len > 0 {
		short_name := toc_label_name(label)
		mut labels := []string{}
		mut platforms := [][]doc.Platform{}
		for declaration in [dn, ...dn.variants] {
			declaration_label := toc_call_label(declaration.content, short_name)
			i := labels.index(declaration_label)
			if i < 0 {
				labels << declaration_label
				platforms << declaration.platforms
			} else {
				platforms[i] = doc.cross_platforms.filter(it in platforms[i]
					|| it in declaration.platforms)
			}
		}
		if labels.len > 1 {
			parts = ''
			title = ''
			for i, l in labels {
				parts += '<span class="toc-variant"${platforms_attr(platforms[i])} title="${html.escape(toc_title(l, deprecation or { '' }))}">${toc_label_parts(l)}</span>'
			}
		}
	}
	if _ := deprecation {
		return '<li><a class="deprecated" href="#${slug(name)}"${title}><span class="toc-label">${parts}</span>${toc_deprecated_badge}</a></li>'
	}
	return '<li><a href="#${slug(name)}"${title}>${parts}</a></li>'
}

// toc_label_parts returns the html of the label of an entry of the table of contents, like
// `(mut f File) read[T](buf)`, where everything but the name is dimmed.
fn toc_label_parts(label string) string {
	receiver, rest := toc_split_receiver(label)
	name := toc_label_name(rest)
	mut parts := ''
	if receiver != '' {
		parts += '<span class="toc-detail">${html.escape(receiver)}</span>'
	}
	parts += html.escape(name)
	if name.len < rest.len {
		parts += '<span class="toc-detail">${html.escape(rest[name.len..])}</span>'
	}
	return parts
}

// toc_split_receiver returns the receiver of the method in `label`, like `(mut f File) `, and
// the rest of it.
fn toc_split_receiver(label string) (string, string) {
	if label.starts_with('(') {
		return label.all_before(') ') + ') ', label.all_after(') ')
	}
	return '', label
}

// toc_label_name returns the name of the symbol in the label `label`, without its receiver, its
// generic parameters and its parameters.
fn toc_label_name(label string) string {
	_, rest := toc_split_receiver(label)
	for i, c in rest {
		if c in [`[`, `(`] {
			return rest[..i]
		}
	}
	return rest
}

// toc_call_label returns how the function or the method declared by `content` is called, with
// the names of its parameters and the receiver of a method as it is declared, like
// `abs_path(path)`, `File.open(path)`, `map[T, U](a, f)` or `(mut f File) read(buf)`, for the
// table of contents.
// It returns `name` for anything else.
fn toc_call_label(content string, name string) string {
	lines := content.split_into_lines()
	// A long signature can continue on the next lines.
	start := fn_line_index(lines)
	if start < 0 {
		return name
	}
	mut sig := lines[start..].map(it.trim_space()).join(' ').all_after('fn ').trim_space()
	mut receiver := ''
	if sig.starts_with('(') {
		end := toc_closing_paren(sig, 0)
		if end < 0 {
			return name
		}
		receiver = '(${sig[1..end].fields().join(' ').replace(', ', ',').replace(',', ', ')}) '
		sig = sig[end + 1..].trim_space()
	}
	open := sig.index_u8(`(`)
	if open < 0 {
		return name
	}
	close := toc_closing_paren(sig, open)
	if close < 0 {
		return name
	}
	// The name includes the parameters of a generic function, like `map[T, U]`.
	fn_name := sig[..open].trim_space().replace(' ', '').replace(',', ', ')
	params := toc_split_params(sig[open + 1..close]).map(toc_param_name(it))
	return '${receiver}${fn_name}(${params.join(', ')})'
}

// fn_line_index returns the index of the line of `lines` that starts the declaration of a
// function, or -1.
fn fn_line_index(lines []string) int {
	for i, line in lines {
		if line.starts_with('fn ') || line.starts_with('pub fn ') {
			return i
		}
	}
	return -1
}

// toc_closing_paren returns the index of the `)` that closes the `(` at `open` in `s`, or -1.
fn toc_closing_paren(s string, open int) int {
	mut depth := 0
	for i := open; i < s.len; i++ {
		if s[i] in [`(`, `[`, `{`] {
			depth++
		} else if s[i] in [`)`, `]`, `}`] {
			depth--
			if depth == 0 {
				return i
			}
		}
	}
	return -1
}

// toc_split_params splits the parameters of a function at the commas that separate them, and not
// at the ones in their types, like in `f fn (int, int) int`.
fn toc_split_params(params string) []string {
	mut result := []string{}
	mut depth := 0
	mut start := 0
	for i, c in params {
		if c in [`(`, `[`, `{`] {
			depth++
		} else if c in [`)`, `]`, `}`] {
			depth--
		} else if c == `,` && depth == 0 {
			result << params[start..i]
			start = i + 1
		}
	}
	if params[start..].trim_space() != '' {
		result << params[start..]
	}
	return result
}

// toc_param_name returns the name of the parameter `param`, like `buf` for `mut buf []u8`, or its
// type when it has no name.
fn toc_param_name(param string) string {
	words := param.fields().filter(it !in ['mut', 'shared'])
	if words.len == 0 {
		return ''
	}
	return words[0].trim_left('.')
}

// platform_early_js applies the platform that was selected on another page, right after the
// platform selector and before the symbols, so that the symbols of the other platforms are not
// shown while the page loads. `doc.js` removes its style once it has hidden them.
const platform_early_js = '(function(){try{var s=document.currentScript.previousElementSibling,p=localStorage.getItem(\'vdoc-platform\');if(!p||!Array.prototype.some.call(s.options,function(o){return o.value===p}))return;s.value=p;document.documentElement.dataset.platform=p;var st=document.createElement(\'style\');st.id=\'platform-early-style\';st.textContent=\'[data-platforms]:not([data-platforms~="\'+p+\'"]){display:none!important}\';document.head.appendChild(st)}catch(e){}})();'

fn write_toc(dn doc.DocNode, mut toc strings.Builder) {
	mut toc_slug := if dn.name == '' || dn.content.len == 0 { '' } else { slug(dn.name) }
	if toc_slug == '' && dn.children.len > 0 {
		if dn.children[0].name == '' {
			toc_slug = slug(dn.name)
		} else {
			toc_slug = slug(dn.name + '.' + dn.children[0].name)
		}
	}
	if is_module_readme(dn) {
		if dn.comments.len == 0 || (dn.comments.len > 0 && dn.comments[0].text.len == 0) {
			return
		}
		toc.write_string('<li class="open"><a href="#readme_${toc_slug}">README</a>')
	} else if dn.name != 'Constants' {
		toc.write_string('<li class="open"><a href="#${toc_slug}">${kind_label(dn)} ${dn.name}</a>')
		toc.writeln('        <ul>')
		for child in dn.children {
			cname := dn.name + '.' + child.name
			toc.writeln('<li><a href="#${slug(cname)}">${kind_label(child)} ${child.name}</a></li>')
		}
		toc.writeln('</ul>')
	} else {
		toc.write_string('<li class="open"><a href="#${toc_slug}">${dn.name}</a>')
	}
	toc.writeln('</li>')
}

// MdHtmlCodeHighlighter is no longer used; code highlighting and relative-link
// resolution are now handled through the code_highlighter / link_resolver
// callbacks of x.markdown's HTMLRenderer.
